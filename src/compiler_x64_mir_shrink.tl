;; compiler_x64_mir_shrink.tl - Closed-image size passes over the committed
;; typed MIR functions of a data sink. They are planned here and carried out
;; when the functions are encoded:
;; - identical code folding: functions whose MirInstr streams, blocks, SEH
;;   shape and abort rows match (up to their own symbol and function-local
;;   label numbering) keep the first body, and the other symbol becomes an
;;   alias of it (`fn-fold`), unless the image can observe its address;
;; - outlining: repeated runs in cold functions (-O2) or non-runtime/crypto
;;   functions (-Os) call a private helper selected over MIR tokens.
;; - identical tails (`fn-tail`): a block suffix ending in `ret` or a tail `jmp`,
;;   shared across ELF functions, or intra-function on COFF / cold branches,
;;   jumps into an earlier copy.
;; - argument entries (ELF): the calls of one function that all copy the same
;;   preserved register to the same argument register take an entry that does;
;; - abort thunks: argument setups that located abort calls share move into
;;   a thunk that runs them and jumps to the handler;
;; compiler_x64_mir_object applies the fold and tail plans while encoding.
(import compiler_backend_runtime_prune as runtime_prune)
(import compiler_outline_miner as miner)
(import compiler_x64_mir_effects as fx)
(import compiler_x64_mir_object as mir_obj)
(import stdlib.hashmap)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.vector)
(import (hashmap.hashmap i64 i64) as shrink_map)
(import (hashmap.hashmap String i64) as symbol_map)
(import (vector.vector i64 core) as mir_i64s)
(import (vector.vector String core) as mir_strings)
(import (vector.vector mir_obj.MirInstr core) as mir_instrs)
(import (vector.vector mir_obj.MirAbortRow core) as mir_rows)
(import (vector.vector mir_obj.MirFunctionUnit core) as mir_fn_units)
(import (vector.vector mir_obj.MirDataItem core) as data_items)
(import (vector.vector mir_obj.MirDataUnit core) as data_units)

;; The sink vectors one pass reads.
(defstruct MirShrinkView
  (instrs mir_instrs.Vec)
  (blocks mir_i64s.Vec)
  (syms mir_strings.Vec)
  (rows mir_rows.Vec)
  (units mir_fn_units.Vec)
  (items data_items.Vec)
  (fold mir_i64s.Vec)
  (tail mir_i64s.Vec)
  (coff bool))

(define (sink-ptr [sink-address : i64]) : (MutPtr mir_obj.MirDataSinkData)
  (mir_obj.mir-data-sink-ptr (mir_obj.mir-data-sink-from-address sink-address)))

(define (shrink-view [ptr : (MutPtr mir_obj.MirDataSinkData)]) : MirShrinkView
  (mir_obj.mir-data-sink-materialize-instrs! ptr)
  (unsafe
    (MirShrinkView
      (deref ptr).fn-instrs
      (deref ptr).fn-block-starts
      (deref ptr).fn-syms
      (deref ptr).fn-rows
      (deref ptr).fn-units
      (deref ptr).items
      (deref ptr).fn-fold
      (deref ptr).fn-tail
      (deref ptr).coff)))

(define (sym-hash [name : (& str)]) : i64
  (runtime_prune.fold-symbol-hash name))

(define (mix [h : i64] [v : i64]) : i64
  (+ (* h 1099511628211) v))

(define (local-op? [op : i64]) : bool
  (or (= op mir_obj.mir-op-jcc-local) (= op mir_obj.mir-op-local)))

;; Function-local labels number from a sink-wide counter: identical bodies
;; differ by the lowest id they use.
(define (local-base
  [instrs : (& mir_instrs.Vec)]
  [fu : (& mir_obj.MirFunctionUnit)]) : i64
  (let
    [base : i64 0]
    [seen? : bool false]
    (for [k (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
      (let
        [ins : mir_obj.MirInstr (array-ref instrs.slots k)]
        (when
          (and
            (local-op? (cast ins.op : i64))
            (or (not seen?) (< ins.imm base)))
          (set! base ins.imm)
          (set! seen? true))))
    base))

;; The symbol-free part of an instruction's immediate; a symbol operand hashes
;; its name, and the function's own name is 0.
(define (instr-imm
  [syms : (& mir_strings.Vec)]
  [fu : (& mir_obj.MirFunctionUnit)]
  [lbase : i64]
  [ins : mir_obj.MirInstr]) : i64
  (let
    [sym : i64 (mir_obj.mir-instr-sym (& ins))]
    (cond
      [(>= sym 0)
        (let
          [name (& (array-ref syms.slots sym))]
          (mix
            (mir_obj.mir-instr-number (& ins))
            (if (string.eq name (& fu.symbol))
              0
              (sym-hash name))))]
      [(local-op? (cast ins.op : i64)) (- ins.imm lbase)]
      [else ins.imm])))

(define (instr-key [ins : mir_obj.MirInstr]) : i64
  (+
    (shl (cast ins.op : i64) 56)
    (+
      (shl (cast ins.width : i64) 48)
      (+
        (shl (cast ins.cc : i64) 40)
        (+
          (shl (cast ins.dst : i64) 32)
          (+
            (shl (cast ins.src1 : i64) 24)
            (+
              (shl (cast ins.src2 : i64) 16)
              (+ (shl (cast ins.scale : i64) 8) (cast ins.flags : i64)))))))))

(define (unit-shape [fu : (& mir_obj.MirFunctionUnit)]) : i64
  (mix
    (mix
      (mix
        (mix
          (mix
            (mix
              fu.align
              (+
                (if fu.function-section
                  1
                  0)
                (+
                  (if fu.local?
                    2
                    0)
                  (if fu.cold?
                    4
                    0))))
            fu.instr-len)
          fu.block-count)
        fu.seh-push-count)
      fu.seh-stack-alloc)
    (mix (mix fu.seh-prolog-end fu.seh-at) fu.row-count)))

(define (unit-hash
  [view : (& MirShrinkView)]
  [fu : (& mir_obj.MirFunctionUnit)]) : i64
  (let
    [h : i64 (unit-shape fu)]
    [lbase : i64 (local-base (& view.instrs) fu)]
    (for [b (iterator.range 0 fu.block-count)]
      (set!
        h
        (mix
          h
          (- (array-ref view.blocks.slots (+ fu.block-start b)) fu.instr-start))))
    (for [k (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
      (let
        [ins : mir_obj.MirInstr (array-ref view.instrs.slots k)]
        (set!
          h
          (mix (mix h (instr-key ins)) (instr-imm (& view.syms) fu lbase ins)))))
    (for [r (iterator.range fu.row-start (+ fu.row-start fu.row-count))]
      (let
        [row (& (array-ref view.rows.slots r))]
        (set! h (mix (mix (mix h row.kind) row.loc) (sym-hash (& row.path))))))
    h))

(define (same-imm?
  [view : (& MirShrinkView)]
  [a : (& mir_obj.MirFunctionUnit)]
  [abase : i64]
  [x : mir_obj.MirInstr]
  [b : (& mir_obj.MirFunctionUnit)]
  [bbase : i64]
  [y : mir_obj.MirInstr]) : bool
  (let
    [sx : i64 (mir_obj.mir-instr-sym (& x))]
    (cond
      ;; A function's own name stands for itself.
      [(and
          (>= sx 0)
          (string.eq (& (array-ref view.syms.slots sx)) (& a.symbol)))
        (and
          (= (mir_obj.mir-instr-number (& x)) (mir_obj.mir-instr-number (& y)))
          (string.eq
            (& (array-ref view.syms.slots (mir_obj.mir-instr-sym (& y))))
            (& b.symbol)))]
      [(local-op? (cast x.op : i64)) (= (- x.imm abase) (- y.imm bbase))]
      [else (mir_obj.mir-same-imm? (& view.syms) (& x) (& y))])))

(define (same-row? [x : (& mir_obj.MirAbortRow)] [y : (& mir_obj.MirAbortRow)]) : bool
  (and
    (= x.kind y.kind)
    (= x.loc y.loc)
    (string.eq (& x.path) (& y.path))
    (string.eq (& x.text) (& y.text))))

(define (same-unit?
  [view : (& MirShrinkView)]
  [a : (& mir_obj.MirFunctionUnit)]
  [b : (& mir_obj.MirFunctionUnit)]) : bool
  (unless
    (and
      (= a.function-section b.function-section)
      (= a.local? b.local?)
      (= a.cold? b.cold?)
      (= a.align b.align)
      (= a.instr-len b.instr-len)
      (= a.block-count b.block-count)
      (= a.seh-push-count b.seh-push-count)
      (= a.seh-stack-alloc b.seh-stack-alloc)
      (= a.seh-prolog-end b.seh-prolog-end)
      (= a.seh-at b.seh-at)
      (= a.row-count b.row-count))
    (return false))
  (for [i (iterator.range 0 a.block-count)]
    (when
      (!=
        (- (array-ref view.blocks.slots (+ a.block-start i)) a.instr-start)
        (- (array-ref view.blocks.slots (+ b.block-start i)) b.instr-start))
      (return false)))
  (let
    [abase : i64 (local-base (& view.instrs) a)]
    [bbase : i64 (local-base (& view.instrs) b)]
    (for [i (iterator.range 0 a.instr-len)]
      (let
        [x : mir_obj.MirInstr (array-ref view.instrs.slots (+ a.instr-start i))]
        [y : mir_obj.MirInstr (array-ref view.instrs.slots (+ b.instr-start i))]
        (when
          (or
            (!= (instr-key x) (instr-key y))
            (not (same-imm? view a abase x b bbase y)))
          (return false)))))
  (all? [i (iterator.range 0 a.row-count)]
    (same-row?
      (& (array-ref view.rows.slots (+ a.row-start i)))
      (& (array-ref view.rows.slots (+ b.row-start i))))))

;; Names whose address a MIR function operand or static data item can observe,
;; plus the exported names a foreign caller may compare.
(define (taken-hashes
  [view : (& MirShrinkView)]
  [items : (& data_items.Vec)]
  [export-hashes : (& (__tl_dyn-array i64))]) : shrink_map.Map
  (let
    [taken : shrink_map.Map (shrink_map.with-capacity 1024)]
    (for [i (iterator.range 0 (array-length export-hashes))]
      (shrink_map.insert-ref! (&mut taken) (array-ref export-hashes i) 1))
    (for [k (iterator.range 0 view.instrs.len)]
      (let
        [ins : mir_obj.MirInstr (array-ref view.instrs.slots k)]
        [op : i64 (cast ins.op : i64)]
        [sym : i64 (mir_obj.mir-instr-sym (& ins))]
        (when
          (and
            (>= sym 0)
            (!= op mir_obj.mir-op-call-sym)
            (!= op mir_obj.mir-op-jmp-sym))
          (shrink_map.insert-ref!
            (&mut taken)
            (sym-hash (& (array-ref view.syms.slots sym)))
            1))))
    (for [i (iterator.range 0 items.len)]
      (match (& (array-ref items.slots i))
        [(or (WordSymbol name _ _) (WordDiff name _ _))
          (shrink_map.insert-ref! (&mut taken) (sym-hash name) 1)]
        [(Alias name base _)
          (shrink_map.insert-ref! (&mut taken) (sym-hash name) 1)
          (shrink_map.insert-ref! (&mut taken) (sym-hash base) 1)]
        [_ unit]))
    taken))

;; Named labels (switch cases), ELF function sections, local (`discard`) COFF
;; COMDATs, abort thunks, and debug/backtrace units keep bodies of their own.
;; Non-local COFF `one_only` COMDATs fold into the keeper's COMDAT with an
;; adjacent `.globl` alias label so PE GC and ICF see one body and one `.pdata`.
(define (foldable?
  [view : (& MirShrinkView)]
  [fu : (& mir_obj.MirFunctionUnit)]) : bool
  (and
    (or
      (not fu.function-section)
      (and
        view.coff
        (not fu.local?)
        (< fu.debug-fn 0)
        (not (string.is-string-prefix-at (& fu.symbol) "tl_abort_thunk." 0))))
    (> fu.instr-len 0)
    (not (string.eq (& fu.symbol) "__tl$c_entry"))
    (not
      (any? [k (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
        (let
          [op : i64 (cast (array-ref view.instrs.slots k).op : i64)]
          (or (= op mir_obj.mir-op-label) (= op mir_obj.mir-op-blk-label)))))))

;; Plan the identical-function folds of the sink at `sink-address` (0: none)
;; into its `fn-fold`: per function, the index of the earlier identical
;; function whose body it shares, or -1. The closed-image caller owns the
;; policy (closed executable, no debug info).
(define (fold-identical-functions!
  [sink-address : i64]
  [export-hashes : (& (__tl_dyn-array i64))]) : unit
  (when (= sink-address 0) (return unit))
  (let
    [ptr : (MutPtr mir_obj.MirDataSinkData) (sink-ptr sink-address)]
    [view : MirShrinkView (shrink-view ptr)]
    [taken : shrink_map.Map
      (taken-hashes (& view) (& view.items) export-hashes)]
    [first : shrink_map.Map (shrink_map.with-capacity view.units.len)]
    [fold : mir_i64s.Vec
      (in-arena
        (mir_obj.mir-data-sink-home-arena ptr)
        (mir_i64s.with-capacity view.units.len))]
    [any? : bool false]
    (for [i (iterator.range 0 view.units.len)]
      (let
        [fu (& (array-ref view.units.slots i))]
        [into : i64 -1]
        (when
          (and
            (foldable? (& view) fu)
            (= (shrink_map.get-value-or (& taken) (sym-hash (& fu.symbol)) 0) 0))
          (let
            [h : i64 (unit-hash (& view) fu)]
            [k : i64 (shrink_map.get-value-or (& first) h -1)]
            (if (< k 0)
              (shrink_map.insert-ref! (&mut first) h i)
              ;; An entry runs on into its own body.
              (when
                (and
                  (= (string.string-length (& fu.entry)) 0)
                  (same-unit? (& view) (& (array-ref view.units.slots k)) fu))
                (set! into k)
                (set! any? true)))))
        (mir_i64s.push-ref! (&mut fold) into)))
    (unsafe
      (set!
        (deref ptr).fn-fold
        (if any?
          fold
          (in-arena (mir_obj.mir-data-sink-home-arena ptr) (mir_i64s.new)))))))

(define tail-max-depth : i64
  64)

;; A shared tail saves at least one byte over its 5-byte jump.
(define tail-min-bytes : i64
  6)

;; Encoded bytes of an instruction a shared tail may hold: straight-line code
;; and direct calls without an abort row (its row is keyed by return pc).
;; `code` is the pass's one scratch encoding.
(define (tail-bytes [code : (&mut mir_obj.MirCode)] [ins : mir_obj.MirInstr]) : i64
  (let
    [op : i64 (cast ins.op : i64)]
    (cond
      [(or
          (= op mir_obj.mir-op-call-sym)
          (= op mir_obj.mir-op-jmp-sym)
          (= op mir_obj.mir-op-call-helper))
        (if (= (cast ins.flags : i64) 0)
          5
          -1)]
      [(or
          (= op mir_obj.mir-op-jmp)
          (= op mir_obj.mir-op-jcc)
          (= op mir_obj.mir-op-jmp-r)
          (= op mir_obj.mir-op-label)
          (= op mir_obj.mir-op-blk-label)
          (local-op? op))
        -1]
      [else
        (mir_obj.mir-code-reset! code)
        (mir_obj.mir-encode-instr! code (& ins))
        (if code.valid
          code.len
          -1)])))

(define (tail-end? [ins : mir_obj.MirInstr]) : bool
  (let
    [op : i64 (cast ins.op : i64)]
    (or
      (= op mir_obj.mir-op-ret)
      (and (= op mir_obj.mir-op-jmp-sym) (= (cast ins.flags : i64) 0)))))

(define (token-hash [syms : (& mir_strings.Vec)] [ins : mir_obj.MirInstr]) : i64
  (let
    [sym : i64 (mir_obj.mir-instr-sym (& ins))]
    (mix
      (mix (instr-key ins) (mir_obj.mir-instr-number (& ins)))
      (if (>= sym 0)
        (sym-hash (& (array-ref syms.slots sym)))
        0))))

(define (same-token?
  [syms : (& mir_strings.Vec)]
  [x : mir_obj.MirInstr]
  [y : mir_obj.MirInstr]) : bool
  (and (= (instr-key x) (instr-key y)) (mir_obj.mir-same-imm? syms (& x) (& y))))

;; On a collision descend one byte of the exact key per edge. An immediate
;; can cost at most 16 edges, regardless of how many hashes coincide. Only
;; symbols need more, by name (not index), with 256 marking end of name.
(define (token-byte
  [syms : (& mir_strings.Vec)]
  [ins : mir_obj.MirInstr]
  [depth : i64]) : i64
  (if (< depth 16)
    (let
      [word
        (if (< depth 8)
          (instr-key ins)
          (mir_obj.mir-instr-number (& ins)))]
      (bit-and (shr word (- 56 (* 8 (% depth 8)))) 255))
    (let
      [sym (mir_obj.mir-instr-sym (& ins))]
      [i (- depth 16)]
      (if (and
        (>= sym 0)
        (< i (string.string-length (& (array-ref syms.slots sym)))))
        (cast (string.string-ref (& (array-ref syms.slots sym)) i) : i64)
        256))))

;; Dense token ids double as nodes. Nonnegative keys select bucket roots,
;; negative keys a (32-bit parent token, 9-bit edge) pair in the same map.
(define (tail-token!
  [view : (& MirShrinkView)]
  [reps : (&mut mir_i64s.Vec)]
  [tokens : (&mut shrink_map.Map)]
  [k : i64]) : i64
  (let
    [ins : mir_obj.MirInstr (array-ref view.instrs.slots k)]
    [h : i64 (bit-and (token-hash (& view.syms) ins) 0x7fffffffffffffff)]
    [found : i64 (shrink_map.get-value-or tokens h -1)]
    [depth : i64 0]
    (while (>= found 0)
      (when
        (same-token?
          (& view.syms)
          (array-ref view.instrs.slots (array-ref reps.slots found))
          ins)
        (return found))
      (set!
        h
        (bit-not (bit-or (shl found 9) (token-byte (& view.syms) ins depth))))
      (set! found (shrink_map.get-value-or tokens h -1))
      (+= depth 1))
    (shrink_map.insert-ref! tokens h reps.len)
    (mir_i64s.push-ref! reps k)
    (- reps.len 1)))

;; Trie roots of suffixes only their own function may share, above every node.
(define tail-local-root : i64
  0x40000000)

;; Block `b` of `fu`, or the first one after it that is not empty.
(define (full-block
  [blocks : (& mir_i64s.Vec)]
  [fu : (& mir_obj.MirFunctionUnit)]
  [b : i64]) : i64
  (let
    [at : i64 (+ fu.block-start b)]
    (while (and
      (< (+ at 1) (+ fu.block-start fu.block-count))
      (= (array-ref blocks.slots at) (array-ref blocks.slots (+ at 1))))
      (+= at 1))
    (- at fu.block-start)))

(define (crypto-symbol? [sym : (& str)]) : bool
  (or
    (string.is-string-prefix-at sym "_tl_stdlib_crypto_" 0)
    (string.is-string-prefix-at sym "_tl_crypto_" 0)))

(define (runtime-or-crypto-symbol? [sym : (& str)]) : bool
  (or
    (crypto-symbol? sym)
    (string.is-string-prefix-at sym "tl_" 0)
    (string.is-string-prefix-at sym "__tl_" 0)
    (string.is-string-prefix-at sym "_tl_start" 0)
    (string.is-string-prefix-at sym "_tl_stdlib_runtime_" 0)
    (string.eq sym "__tl$c_entry")))

(define (epilogue-op? [ins : mir_obj.MirInstr]) : bool
  (let
    [op : i64 (cast ins.op : i64)]
    (or
      (= op mir_obj.mir-op-pop-r)
      (= op mir_obj.mir-op-leave)
      (and
        (= op mir_obj.mir-op-alu-ri)
        (= (cast ins.cc : i64) mir_obj.mir-alu-add)
        (= (cast ins.dst : i64) rsp)))))

;; Win64 unwinds a return address or fault inside an epilogue by running the
;; rest of it, so no jump may enter or leave one after its first instruction.
(define (inside-epilogue? [instrs : (& mir_instrs.Vec)] [lo : i64] [k : i64]) : bool
  (and (> k lo) (epilogue-op? (array-ref instrs.slots (- k 1)))))

;; Cross-function identical tails (ELF only when `cross-fn?` is true): a block
;; ending in `ret` or a tail `jmp` jumps into the first earlier block with the
;; same straight-line suffix of at least `tail-min-bytes` encoded bytes. A trie
;; keyed by (parent node, token) remembers the instruction that first reached
;; each node. That instruction is always emitted: a block cuts only at nodes it
;; found, and all nodes it created lie deeper. `fn-tail` marks anchors (1) and
;; cuts (-2 - anchor instruction).
;;
;; When `cross-fn?` is false (non-closed builds) or on COFF, every tail merges
;; strictly inside its own function (and unwind range on COFF).
;;
;; At -O2 (not `size?`) a warm function shares with itself alone, and only
;; whole blocks that only jumps enter: a jump into a shared suffix is one more
;; instruction to run. An anchor marked 2 takes the labels of such blocks
;; (`mir-rebound-anchor`).
;;
;; A cold function also shares, with itself alone, the suffixes of blocks that
;; go on to one block of it. That is all a COFF function may share: %rsp stands at one
;; depth throughout its body, so either copy unwinds by the same rows.
(define (merge-tails! [sink-address : i64] [size? : bool] [cross-fn? : bool]) : unit
  (when (= sink-address 0) (return unit))
  (let
    [ptr : (MutPtr mir_obj.MirDataSinkData) (sink-ptr sink-address)]
    [view : MirShrinkView (shrink-view ptr)]
    [tokens : shrink_map.Map (shrink_map.with-capacity 4096)]
    [reps : mir_i64s.Vec (mir_i64s.with-capacity 4096)]
    [trie : shrink_map.Map (shrink_map.with-capacity 4096)]
    [coff? : bool view.coff]
    [cross? : bool (and cross-fn? (not coff?))]
    [node-instr : mir_i64s.Vec (mir_i64s.with-capacity 4096)]
    [cuts : mir_i64s.Vec (mir_i64s.new)]
    [code : mir_obj.MirCode (mir_obj.mir-code-new)]
    (for [f (iterator.range 0 view.units.len)]
      (let
        [fu (& (array-ref view.units.slots f))]
        (when
          ;; A debug function owns the line and call-frame rows of its code,
          ;; and some functions keep their own shape.
          (and
            (or (and coff? cross-fn?) (not fu.function-section))
            (< fu.debug-fn 0)
            (not fu.keep-shape?)
            (or (= view.fold.len 0) (< (array-ref view.fold.slots f) 0)))
          (for [b (iterator.range 0 fu.block-count)]
            (let
              [lo : i64 (array-ref view.blocks.slots (+ fu.block-start b))]
              [hi : i64
                (if (< (+ b 1) fu.block-count)
                  (array-ref view.blocks.slots (+ fu.block-start (+ b 1)))
                  (+ fu.instr-start fu.instr-len))]
              [k : i64 (- hi 1)]
              [end : i64
                (if (> hi lo)
                  (cast (array-ref view.instrs.slots k).op : i64)
                  -1)]
              [share? : bool (or size? fu.cold?)]
              [ud2? : bool (= end mir_obj.mir-op-ud2)]
              ;; A block with a `jmp` or fallthrough to the same target shares
              ;; its suffix inside its function in cold code and at -Os.
              ;; On COFF, stay inside the unwind range (never mix pre-prologue
              ;; blocks with framed ones).
              [next : i64
                (cond
                  [(or (not (or fu.cold? size?)) (< end 0)) -1]
                  [(and coff? (< (mir_obj.mir-seh-range fu b) 0)) -1]
                  [(= end mir_obj.mir-op-jmp)
                    (full-block
                      (& view.blocks)
                      fu
                      (array-ref view.instrs.slots k).imm)]
                  [(or
                      (tail-end? (array-ref view.instrs.slots k))
                      ud2?
                      (= (+ b 1) fu.block-count))
                    -1]
                  [else (full-block (& view.blocks) fu (+ b 1))])]
              [node : i64
                (cond
                  [(>= next 0)
                    (+ tail-local-root (* 2 (+ fu.block-start next)))]
                  [(or (not cross?) (not share?) ud2?)
                    (+
                      tail-local-root
                      (+
                        1
                        (*
                          2
                          (+
                            (* 2 f)
                            (if (>= (mir_obj.mir-seh-range fu b) 0)
                              1
                              0)))))]
                  [else 0])]
              [depth : i64 0]
              [bytes : i64
                (if (= end mir_obj.mir-op-jmp)
                  2
                  0)]
              [jumped? : bool
                (mir_obj.mir-block-jumped-to?
                  (& view.instrs)
                  (& view.blocks)
                  fu
                  b)]
              [best-at : i64 -1]
              [best-anchor : i64 -1]
              (when
                (and
                  (> hi lo)
                  (or
                    (>= next 0)
                    (and
                      (or (tail-end? (array-ref view.instrs.slots k)) ud2?)
                      ;; A COFF function keeps its own epilogue and its
                      ;; prologue block, and shares inside its unwind range.
                      (or
                        (not coff?)
                        (and (> b 0) (!= (mir_obj.mir-seh-range fu b) b))))))
                (when (= end mir_obj.mir-op-jmp) (-= k 1))
                (let
                  [min-k : i64
                    (if (and
                      coff?
                      (>= fu.seh-push-count 0)
                      (= (mir_obj.mir-seh-range fu b) b))
                      (+ lo fu.seh-prolog-end)
                      lo)]
                  (while (and (>= k min-k) (< depth tail-max-depth))
                    (let
                      [ins (array-ref view.instrs.slots k)]
                      [size : i64 (tail-bytes (&mut code) ins)]
                      (when (< size 0) (break))
                      (let
                        [tok : i64
                          (tail-token! (& view) (&mut reps) (&mut tokens) k)]
                        [key : i64 (bit-or (shl node 32) tok)]
                        [child : i64 (shrink_map.get-value-or (& trie) key 0)]
                        (+= depth 1)
                        (+= bytes size)
                        (if (= child 0)
                          (begin
                            (mir_i64s.push-ref! (&mut node-instr) k)
                            (set! node node-instr.len)
                            (shrink_map.insert-ref! (&mut trie) key node))
                          (begin
                            (set! node child)
                            (when
                              (and
                                (>= bytes tail-min-bytes)
                                (or share? ud2? (and (= k lo) jumped?))
                                (or
                                  (not coff?)
                                  (not
                                    (or
                                      (inside-epilogue? (& view.instrs) min-k k)
                                      (inside-epilogue?
                                        (& view.instrs)
                                        fu.instr-start
                                        (array-ref node-instr.slots (- child 1)))))))
                              (set! best-at k)
                              (set!
                                best-anchor
                                (array-ref node-instr.slots (- child 1))))))
                        (-= k 1)))))
                (when
                  (>= best-at 0)
                  (mir_i64s.push-ref! (&mut cuts) best-at)
                  (mir_i64s.push-ref! (&mut cuts) best-anchor))))))))
    (when
      (> cuts.len 0)
      (let
        [tail : mir_i64s.Vec
          (in-arena
            (mir_obj.mir-data-sink-home-arena ptr)
            (mir_i64s.with-capacity view.instrs.len))]
        (for [_ (iterator.range 0 view.instrs.len)]
          (mir_i64s.push-ref! (&mut tail) 0))
        (for [c (iterator.range 0 (/ cuts.len 2))]
          (let
            [at : i64 (array-ref cuts.slots (* 2 c))]
            [anchor : i64 (array-ref cuts.slots (+ (* 2 c) 1))]
            (set!
              (array-ref tail.slots anchor)
              (if size?
                1
                2))
            (set! (array-ref tail.slots at) (- -2 anchor))))
        (unsafe
          (set! (deref ptr).fn-tail tail))))))

(define rbx : i64
  3)
(define rsp : i64
  4)

;; A private helper uses no ABI entry, spills or nested calls. The call/ret
;; pair preserves flags and registers, and rebasing restores the original
;; memory alignment. Only the original instructions may clobber live state.
(define (outlinable? [ins : mir_obj.MirInstr]) : bool
  (let
    [op : i64 (cast ins.op : i64)]
    (not
      (or
        (= op mir_obj.mir-op-call-sym)
        (= op mir_obj.mir-op-call-helper)
        (= op mir_obj.mir-op-call-r)
        (= op mir_obj.mir-op-call-m)
        (= op mir_obj.mir-op-sys)
        (= op mir_obj.mir-op-rep-stosq)
        (= op mir_obj.mir-op-atomic)
        (= op mir_obj.mir-op-jmp-sym)
        (= op mir_obj.mir-op-ret)
        (= op mir_obj.mir-op-push-r)
        (= op mir_obj.mir-op-pop-r)
        (= op mir_obj.mir-op-leave)
        (= op mir_obj.mir-op-ud2)
        (and (= (cast ins.dst : i64) rsp) (fx.mir-field-gp? (& ins) 2))
        (and (= (cast ins.src2 : i64) rsp) (fx.mir-field-gp? (& ins) 0))
        (and
          (= (cast ins.src1 : i64) rsp)
          (not (fx.mir-instr-mem? (& ins)))
          (fx.mir-field-gp? (& ins) 1))))))

;; `ins` as a helper runs it: the return address lies between %rsp and the
;; caller's slots.
(define (in-helper [ins : mir_obj.MirInstr]) : mir_obj.MirInstr
  (if (and (= (cast ins.src1 : i64) rsp) (fx.mir-instr-mem? (& ins)))
    (mir_obj.mir-instr-rebase ins rsp 8)
    ins))

;; Linux >4 KiB frame prologue stack probe (`leaq -pages(%rsp), %r11` followed
;; immediately by `subq $4096, %rsp`).
(define (linux-probe-lea? [ins : mir_obj.MirInstr]) : bool
  (and
    (= (cast ins.op : i64) mir_obj.mir-op-lea-idx)
    (= (cast ins.dst : i64) 11)
    (= (cast ins.src1 : i64) rsp)
    (= (cast ins.src2 : i64) mir_obj.mir-no-reg)
    (<= ins.imm -4096)
    (= (bit-and (- 0 ins.imm) 4095) 0)))

(define (linux-probe-sub4096? [ins : mir_obj.MirInstr]) : bool
  (and
    (= (cast ins.op : i64) mir_obj.mir-op-alu-ri)
    (= (cast ins.cc : i64) mir_obj.mir-alu-sub)
    (= (cast ins.dst : i64) rsp)
    (= ins.imm 4096)))

;; A function whose frame is the red zone cannot call. `framed?` is true when
;; the caller already allocates a stack frame (or has Win64 `.seh` unwind), so
;; indexed `%rsp` accesses address local arrays inside the frame, not the red
;; zone.
(define (outline-unit-check?
  [instrs : (& mir_instrs.Vec)]
  [fu : (& mir_obj.MirFunctionUnit)]
  [framed? : bool]
  [sections? : bool]) : bool
  (let
    [end : i64 (+ fu.instr-start fu.instr-len)]
    (and
      (or sections? (not fu.function-section))
      (< fu.debug-fn 0)
      (not
        (any? [k (iterator.range fu.instr-start end)]
          (let
            [ins : mir_obj.MirInstr (array-ref instrs.slots k)]
            (and
              (= (cast ins.src1 : i64) rsp)
              (fx.mir-instr-mem? (& ins))
              (not
                (and
                  (linux-probe-lea? ins)
                  (< (+ k 1) end)
                  (linux-probe-sub4096? (array-ref instrs.slots (+ k 1)))))
              (or
                ;; A dynamic index in a frameless leaf can reach below %rsp.
                (and
                  (not framed?)
                  (!= (fx.mir-instr-index (& ins)) mir_obj.mir-no-reg))
                (< (mir_obj.mir-instr-disp ins) 0)
                (> (mir_obj.mir-instr-disp ins) 2147483639)))))))))

;; First block of an aligned ELF framed region (`(8*pushes + sub) % 16 == 8`),
;; or -1 for a frameless or unaligned leaf. `prolog-start-b` receives the block
;; where the prologue begins (for excluding probe/prologue blocks from leaf
;; wrapping) and `prolog-end` receives the instruction index immediately after
;; the prologue.
(define (elf-framed-prolog
  [view : (& MirShrinkView)]
  [fu : (& mir_obj.MirFunctionUnit)]
  [prolog-start-b : (&mut i64)]
  [prolog-end : (&mut i64)]) : i64
  (for [b (iterator.range 0 fu.block-count)]
    (let
      [blo : i64 (array-ref view.blocks.slots (+ fu.block-start b))]
      [bhi : i64
        (if (< (+ b 1) fu.block-count)
          (array-ref view.blocks.slots (+ fu.block-start (+ b 1)))
          (+ fu.instr-start fu.instr-len))]
      [k : i64 blo]
      [pushes : i64 0]
      [sub-bytes : i64 0]
      (while (and
        (< k bhi)
        (=
          (cast (array-ref view.instrs.slots k).op : i64)
          mir_obj.mir-op-push-r))
        (+= pushes 1)
        (+= k 1))
      (when
        (< k bhi)
        (let
          [ins : mir_obj.MirInstr (array-ref view.instrs.slots k)]
          (cond
            [(and
              (= (cast ins.op : i64) mir_obj.mir-op-alu-ri)
              (= (cast ins.cc : i64) mir_obj.mir-alu-sub)
              (= (cast ins.dst : i64) rsp)
              (> ins.imm 0))
              (set! sub-bytes ins.imm)
              (+= k 1)]
            [(and
                (linux-probe-lea? ins)
                (< (+ b 2) fu.block-count)
                (let
                  [b1-lo : i64
                    (array-ref view.blocks.slots (+ fu.block-start (+ b 1)))]
                  [b1-hi : i64
                    (array-ref view.blocks.slots (+ fu.block-start (+ b 2)))]
                  (and
                    (< b1-lo b1-hi)
                    (linux-probe-sub4096? (array-ref view.instrs.slots b1-lo)))))
              (let
                [pages : i64 (- 0 ins.imm)]
                [b2 : i64 (+ b 2)]
                [b2-lo : i64
                  (array-ref view.blocks.slots (+ fu.block-start b2))]
                [b2-hi : i64
                  (if (< (+ b2 1) fu.block-count)
                    (array-ref view.blocks.slots (+ fu.block-start (+ b2 1)))
                    (+ fu.instr-start fu.instr-len))]
                [k2 : i64 b2-lo]
                [tail : i64 0]
                (when
                  (< k2 b2-hi)
                  (let
                    [tins : mir_obj.MirInstr (array-ref view.instrs.slots k2)]
                    (when
                      (and
                        (= (cast tins.op : i64) mir_obj.mir-op-alu-ri)
                        (= (cast tins.cc : i64) mir_obj.mir-alu-sub)
                        (= (cast tins.dst : i64) rsp)
                        (> tins.imm 0))
                      (set! tail tins.imm)
                      (+= k2 1)
                      (when
                        (and
                          (< k2 b2-hi)
                          (=
                            (cast (array-ref view.instrs.slots k2).op : i64)
                            mir_obj.mir-op-test-mi))
                        (+= k2 1)))))
                (set! (deref prolog-start-b) b)
                (if (= (bit-and (+ (* 8 pushes) (+ pages tail)) 15) 8)
                  (begin
                    (set! (deref prolog-end) k2)
                    (return b2))
                  (return -1)))]
            [else unit])))
      (when
        (or (> pushes 0) (> sub-bytes 0))
        (set! (deref prolog-start-b) b)
        (if (= (bit-and (+ (* 8 pushes) sub-bytes) 15) 8)
          (begin
            (set! (deref prolog-end) k)
            (return b))
          (return -1)))))
  -1)

;; COFF functions may only call private helpers when they already have a `.seh`
;; unwind record and a 16-byte aligned stack frame.
(define (coff-framed-unit? [fu : (& mir_obj.MirFunctionUnit)]) : bool
  (and
    (>= fu.seh-push-count 0)
    (= (bit-and (+ (* 8 fu.seh-push-count) fu.seh-stack-alloc) 15) 8)))

;; A 7-byte push %rbx / call / pop %rbx leaf site shifts %rsp by 16 and
;; restores %rbx after returning, so its outlined run must touch neither.
(define (leaf-wrap-op? [ins : mir_obj.MirInstr]) : bool
  (and
    (outlinable? ins)
    (or (!= (cast ins.src1 : i64) rsp) (not (fx.mir-field-gp? (& ins) 1)))
    (or (!= (cast ins.dst : i64) rbx) (not (fx.mir-field-gp? (& ins) 2)))))

(define (unit-helper-count [units : (& mir_fn_units.Vec)]) : i64
  (let
    [n : i64 0]
    (for [i (iterator.range 0 units.len)]
      (when (>= (array-ref units.slots i).helper 0) (+= n 1)))
    n))

;; One outlining pass over `sink-address`:
;; - `size? = false`: cold functions at -O2 (5B direct `call`, `+8` rebase).
;; - `size? = true, wrap? = false`: framed functions at -Os, ELF and COFF (5B
;;   direct `call`, `+8` rebase).
;; - `size? = true, wrap? = true`: frameless/unaligned ELF leaf sites at -Os
;;   (7B `push %rbx; call; pop %rbx`, `%rsp`-free and `%rbx`-write-free).
(define (outline-pass! [sink-address : i64] [size? : bool] [wrap? : bool]) : bool
  (let
    [ptr : (MutPtr mir_obj.MirDataSinkData) (sink-ptr sink-address)]
    [view : MirShrinkView (shrink-view ptr)]
    [coff? : bool view.coff]
    [helper-base : i64 (unit-helper-count (& view.units))]
    [st : miner.CompilerBackendOutline (miner.compiler-backend-outline-empty)]
    [reps : mir_i64s.Vec (mir_i64s.with-capacity 4096)]
    [tokens : shrink_map.Map (shrink_map.with-capacity 4096)]
    [at : mir_i64s.Vec (mir_i64s.with-capacity 4096)]
    [code : mir_obj.MirCode (mir_obj.mir-code-new)]
    (when (and wrap? coff?) (return false))
    (when
      size?
      (set!
        st.site-bytes
        (if wrap?
          7
          5))
      (set!
        st.min-run
        (if wrap?
          3
          2)))
    (mir_i64s.push-ref! (&mut st.block-fn) 0)
    (mir_i64s.push-ref! (&mut st.fn-flags) 0)
    (for [f (iterator.range 0 view.units.len)]
      (let
        [fu (& (array-ref view.units.slots f))]
        (when
          (and
            (< fu.helper 0)
            (or (= view.fold.len 0) (< (array-ref view.fold.slots f) 0))
            (outline-unit-check?
              (& view.instrs)
              fu
              (and size? (not wrap?))
              (and coff? (not fu.local?)))
            (if size?
              (not (runtime-or-crypto-symbol? (& fu.symbol)))
              fu.cold?))
          (let
            [prolog-end : i64 fu.instr-start]
            [start-b : i64 0]
            [end-b : i64 fu.block-count]
            [admit? : bool true]
            (cond
              [(not size?)
                (if coff?
                  (if (>= fu.seh-push-count 0)
                    (begin
                      (set! start-b fu.seh-at)
                      (set!
                        prolog-end
                        (+
                          (array-ref
                            view.blocks.slots
                            (+ fu.block-start fu.seh-at))
                          fu.seh-prolog-end)))
                    (set! admit? false))
                  unit)]
              [coff?
                (if (coff-framed-unit? fu)
                  (begin
                    (set! start-b fu.seh-at)
                    (set!
                      prolog-end
                      (+
                        (array-ref
                          view.blocks.slots
                          (+ fu.block-start fu.seh-at))
                        fu.seh-prolog-end)))
                  (set! admit? false))]
              [else
                (let
                  [prolog-start-b : i64 -1]
                  [pb : i64
                    (elf-framed-prolog
                      (& view)
                      fu
                      (&mut prolog-start-b)
                      (&mut prolog-end))]
                  (if wrap?
                    (begin
                      (set! start-b 0)
                      (set!
                        end-b
                        (if (>= prolog-start-b 0)
                          prolog-start-b
                          fu.block-count))
                      (set! admit? (> end-b 0)))
                    (if (>= pb 0)
                      (set! start-b pb)
                      (set! admit? false))))])
            (when
              admit?
              (for [b (iterator.range start-b end-b)]
                (miner.compiler-backend-outline-separate! (&mut st))
                (let
                  [blo : i64 (array-ref view.blocks.slots (+ fu.block-start b))]
                  [bhi : i64
                    (if (< (+ b 1) fu.block-count)
                      (array-ref view.blocks.slots (+ fu.block-start (+ b 1)))
                      (+ fu.instr-start fu.instr-len))]
                  [klo : i64
                    (if (and (not wrap?) (= b start-b) (> prolog-end blo))
                      prolog-end
                      blo)]
                  [hi : i64 bhi]
                  ;; Leave the final straight-line return sequence of a -O2 cold
                  ;; function to ELF tail sharing.
                  (when
                    (and
                      (not size?)
                      (= (+ b 1) fu.block-count)
                      (> hi klo)
                      (tail-end? (array-ref view.instrs.slots (- hi 1))))
                    (-= hi 1)
                    (while (> hi klo)
                      (let
                        [ins (array-ref view.instrs.slots (- hi 1))]
                        (unless
                          (or
                            (= (cast ins.op : i64) mir_obj.mir-op-pop-r)
                            (outlinable? ins))
                          (break))
                        (-= hi 1))))
                  (for [k (iterator.range klo hi)]
                    ;; Do not consume an anchor or already-cut shared tail at -Os.
                    (when
                      (and
                        size?
                        (> view.tail.len 0)
                        (!= (array-ref view.tail.slots k) 0))
                      (break))
                    (let
                      [ins : mir_obj.MirInstr (array-ref view.instrs.slots k)]
                      ;; Once a framed block starts tearing down %rsp in its
                      ;; epilogue, neither COFF unwind nor framed %rsp holds.
                      (when
                        (and
                          (not wrap?)
                          (or
                            (epilogue-op? ins)
                            (inside-epilogue? (& view.instrs) klo k)))
                        (break))
                      (let
                        [ok? : bool
                          (if wrap?
                            (leaf-wrap-op? ins)
                            (outlinable? ins))]
                        [size : i64
                          (if ok?
                            (tail-bytes (&mut code) ins)
                            -1)]
                        [hsize : i64
                          (if (> size 0)
                            (tail-bytes (&mut code) (in-helper ins))
                            -1)]
                        (if (or (<= size 0) (<= hsize 0))
                          (miner.compiler-backend-outline-separate! (&mut st))
                          (let
                            [tok : i64
                              (tail-token! (& view) (&mut reps) (&mut tokens) k)]
                            (when
                              (= tok st.token-bytes.len)
                              (mir_i64s.push-ref! (&mut st.token-line) k)
                              (mir_i64s.push-ref! (&mut st.token-bytes) size)
                              (mir_i64s.push-ref! (&mut st.token-helper) hsize))
                            (mir_i64s.push-ref! (&mut st.seq) tok)
                            (mir_i64s.push-ref! (&mut st.seq-line) at.len)
                            (mir_i64s.push-ref! (&mut at) k)
                            (mir_i64s.push-ref! (&mut st.block) 0)
                            (mir_i64s.push-ref! (&mut st.edit) 0))))))))
              (miner.compiler-backend-outline-separate! (&mut st)))))))
    (miner.compiler-backend-outline-select! (&mut st))
    (if (> st.helper-pos.len 0)
      (begin
        (apply-outlines! ptr (& st) (& at) wrap? helper-base)
        true)
      false)))

;; Which plain located abort entry `tl_abort_thunk.<k>.at` (k = o, d, s, p)
;; `sym` names, or -1.
(define (abort-entry-index [sym : (& str)]) : i64
  (cond
    [(string.eq sym "tl_abort_thunk.o.at") 0]
    [(string.eq sym "tl_abort_thunk.d.at") 1]
    [(string.eq sym "tl_abort_thunk.s.at") 2]
    [(string.eq sym "tl_abort_thunk.p.at") 3]
    [else -1]))

;; The handler a plain located abort entry jumps to, or "".
(define (abort-thunk-target [sym : (& str)]) : String
  (let
    [e : i64 (abort-entry-index sym)]
    (cond
      [(= e 0) "tl_site_tl_oob_abort_at"]
      [(= e 1) "tl_site_tl_div_abort_at"]
      [(= e 2) "tl_site_tl_shift_abort_at"]
      [(= e 3) "tl_site_tl_panic_at"]
      [else ""])))

;; The COMDAT name of the thunk that runs `len` instructions of `body` from
;; `from` and then jumps to the handler of `entry`: `entry`, then for each
;; instruction `.`, its eight byte fields and its `imm` in fixed-width hex.
;; Equal names mean equal bodies in every object, and any constant spells
;; (there is no sign).
(define (abort-thunk-name
  [entry : (& str)]
  [body : (& mir_instrs.Vec)]
  [from : i64]
  [len : i64]) : String
  (let
    [out : (__tl_dyn-array u8) (__tl_make-array u8 (+ (* len 33) 1))]
    [n : i64 0]
    (for [q (iterator.range from (+ from len))]
      (let
        [ins : mir_obj.MirInstr (array-ref body.slots q)]
        [head : i64
          (bit-or
            (bit-or
              (bit-or
                (shl (cast ins.op : i64) 56)
                (shl (cast ins.width : i64) 48))
              (bit-or
                (shl (cast ins.cc : i64) 40)
                (shl (cast ins.dst : i64) 32)))
            (bit-or
              (bit-or
                (shl (cast ins.src1 : i64) 24)
                (shl (cast ins.src2 : i64) 16))
              (bit-or (shl (cast ins.scale : i64) 8) (cast ins.flags : i64))))]
        (set! (array-ref out n) 46)
        (+= n 1)
        (for [word (array head ins.imm)]
          (for [d (iterator.range 0 16)]
            (let
              [v : i64 (bit-and (shr word (* 4 (- 15 d))) 15)]
              (set!
                (array-ref out n)
                (cast
                  (if (< v 10)
                    (+ v 48)
                    (+ v 87))
                  : u8))
              (+= n 1))))))
    (str_cat.str-cat
      (string.copy entry)
      (unsafe
        (string-from-bytes (ptr-cast (__tl_array-data out) : (Ptr u8)) n)))))

;; Drop each plain `tl_abort_thunk.<k>.at` unit that no instruction of the
;; other units names any more. Its instructions go with the next
;; `drop-instrs!`. The sink's `abort-thunks` map keeps stale indices for it
;; and for the units behind it: its lookups recheck the name and fall back to
;; a scan.
(define (drop-unnamed-abort-entries!
  [instrs : (& mir_instrs.Vec)]
  [syms : (& mir_strings.Vec)]
  [units : (&mut mir_fn_units.Vec)]) : unit
  (let
    [named : (__tl_dyn-array bool) (__tl_make-array bool 4)]
    (for [f (iterator.range 0 units.len)]
      (let
        [fu (& (array-ref units.slots f))]
        (when
          (< (abort-entry-index (& fu.symbol)) 0)
          (for [k
            (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
            (let
              [si : i64 (mir_obj.mir-instr-sym (& (array-ref instrs.slots k)))]
              (when
                (and (>= si 0) (< si syms.len))
                (let
                  [e : i64 (abort-entry-index (& (array-ref syms.slots si)))]
                  (when (>= e 0) (set! (array-ref named e) true)))))))))
    (let
      [wp : i64 0]
      (for [f (iterator.range 0 units.len)]
        (let
          [e : i64 (abort-entry-index (& (array-ref units.slots f).symbol))]
          (unless
            (and (>= e 0) (not (array-ref named e)))
            (when
              (!= wp f)
              (unsafe
                (ptr-write!
                  (ptr-offset (__tl_array-data units.slots) wp)
                  (ptr-read (ptr-offset (__tl_array-data units.slots) f)))))
            (+= wp 1))))
      (set! units.len wp))))

;; Share repeated straight-line argument setups ahead of located abort calls
;; (flagged 1). Each profitable setup becomes a leaf thunk (no `.pdata`) that
;; ends in the handler jump, and each caller replaces `<setup>; call <entry>`
;; with a flagged call of the thunk, keeping the caller's return PC and abort
;; row intact. A closed -Os image does this for `.L_tl_abort_*` with private
;; `tl_mir_athunk_N` thunks. With `open?`, every compile does it for the
;; `tl_abort_thunk.<k>.at` entries of COMDAT functions (open COFF, library
;; objects, C392), with COMDAT thunks named for their bodies
;; (`abort-thunk-name`) that jump to the handler; frameless leaves take part as
;; well (their %rsp-relative operands lie above %rsp, `outline-unit-check?`),
;; crypto units and symbol operands do not, and a plain entry no call names any
;; more goes.
(define (outline-abort-thunks! [sink-address : i64] [open? : bool]) : bool
  (let
    [ptr : (MutPtr mir_obj.MirDataSinkData) (sink-ptr sink-address)]
    [view : MirShrinkView (shrink-view ptr)]
    [coff? : bool view.coff]
    [reps : mir_i64s.Vec (mir_i64s.with-capacity 1024)]
    [tokens : shrink_map.Map (shrink_map.with-capacity 1024)]
    [trie : shrink_map.Map (shrink_map.with-capacity 2048)]
    [node-count : mir_i64s.Vec (mir_i64s.with-capacity 2048)]
    [node-bytes : mir_i64s.Vec (mir_i64s.with-capacity 2048)]
    [node-hbytes : mir_i64s.Vec (mir_i64s.with-capacity 2048)]
    [node-start : mir_i64s.Vec (mir_i64s.with-capacity 2048)]
    [node-len : mir_i64s.Vec (mir_i64s.with-capacity 2048)]
    [node-handler : mir_i64s.Vec (mir_i64s.with-capacity 2048)]
    [site-call : mir_i64s.Vec (mir_i64s.with-capacity 1024)]
    [site-start : mir_i64s.Vec (mir_i64s.with-capacity 1024)]
    [code : mir_obj.MirCode (mir_obj.mir-code-new)]
    ;; Node 0 is unused so 0 in `trie` means missing.
    (mir_i64s.push-ref! (&mut node-count) 0)
    (mir_i64s.push-ref! (&mut node-bytes) 0)
    (mir_i64s.push-ref! (&mut node-hbytes) 0)
    (mir_i64s.push-ref! (&mut node-start) 0)
    (mir_i64s.push-ref! (&mut node-len) 0)
    (mir_i64s.push-ref! (&mut node-handler) 0)
    (for [f (iterator.range 0 view.units.len)]
      (let
        [fu (& (array-ref view.units.slots f))]
        (when
          (and
            (< fu.helper 0)
            (or (= view.fold.len 0) (< (array-ref view.fold.slots f) 0))
            (not fu.keep-shape?)
            (not (runtime-or-crypto-symbol? (& fu.symbol))))
          (let
            [prolog-start-b : i64 -1]
            [prolog-end : i64 fu.instr-start]
            [framed-b : i64
              (if coff?
                (if (coff-framed-unit? fu)
                  (begin
                    (set!
                      prolog-end
                      (+
                        (array-ref
                          view.blocks.slots
                          (+ fu.block-start fu.seh-at))
                        fu.seh-prolog-end))
                    fu.seh-at)
                  -1)
                (elf-framed-prolog
                  (& view)
                  fu
                  (&mut prolog-start-b)
                  (&mut prolog-end)))]
            ;; An open or closed-COFF non-local frameless leaf (no ELF prologue,
            ;; no Win64 frame).
            [comdat-ok? : bool (or open? (and coff? (not fu.local?)))]
            [start-b : i64
              (if (and
                comdat-ok?
                (< framed-b 0)
                (< prolog-start-b 0)
                (or (not coff?) (< fu.seh-push-count 0)))
                0
                framed-b)]
            (when
              (and
                (>= start-b 0)
                (outline-unit-check?
                  (& view.instrs)
                  fu
                  (>= framed-b 0)
                  comdat-ok?))
              (for [b (iterator.range start-b fu.block-count)]
                (let
                  [blo : i64 (array-ref view.blocks.slots (+ fu.block-start b))]
                  [bhi : i64
                    (if (< (+ b 1) fu.block-count)
                      (array-ref view.blocks.slots (+ fu.block-start (+ b 1)))
                      (+ fu.instr-start fu.instr-len))]
                  [klo : i64
                    (if (and (= b start-b) (> prolog-end blo))
                      prolog-end
                      blo)]
                  (for [c (iterator.range (+ klo 1) bhi)]
                    (let
                      [cins : mir_obj.MirInstr (array-ref view.instrs.slots c)]
                      (when
                        (and
                          (= (cast cins.op : i64) mir_obj.mir-op-call-sym)
                          (!= (cast cins.flags : i64) 0)
                          (or
                            (= view.tail.len 0)
                            (= (array-ref view.tail.slots c) 0))
                          (if open?
                            (>=
                              (abort-entry-index
                                (& (array-ref view.syms.slots cins.imm)))
                              0)
                            (or
                              (string.is-string-prefix-at
                                (& (array-ref view.syms.slots cins.imm))
                                ".L_tl_abort_"
                                0)
                              (and
                                coff?
                                (>=
                                  (abort-entry-index
                                    (& (array-ref view.syms.slots cins.imm)))
                                  0)))))
                        (let
                          [node : i64
                            (let
                              [htok : i64
                                (tail-token!
                                  (& view)
                                  (&mut reps)
                                  (&mut tokens)
                                  c)]
                              [hkey : i64 (bit-or (shl 0 32) htok)]
                              [child : i64
                                (shrink_map.get-value-or (& trie) hkey 0)]
                              (if (= child 0)
                                (let
                                  [nid : i64 node-count.len]
                                  (mir_i64s.push-ref! (&mut node-count) 0)
                                  (mir_i64s.push-ref! (&mut node-bytes) 0)
                                  (mir_i64s.push-ref! (&mut node-hbytes) 0)
                                  (mir_i64s.push-ref! (&mut node-start) c)
                                  (mir_i64s.push-ref! (&mut node-len) 0)
                                  (mir_i64s.push-ref!
                                    (&mut node-handler)
                                    cins.imm)
                                  (shrink_map.insert-ref! (&mut trie) hkey nid)
                                  nid)
                                child))]
                          [min-k : i64
                            (if (> (- c 8) klo)
                              (- c 8)
                              klo)]
                          [k : i64 (- c 1)]
                          [bytes : i64 0]
                          [hbytes : i64 0]
                          [s : i64 c]
                          (while (>= k min-k)
                            (when
                              (and
                                (> view.tail.len 0)
                                (!= (array-ref view.tail.slots k) 0))
                              (break))
                            (let
                              [ins : mir_obj.MirInstr
                                (array-ref view.instrs.slots k)]
                              (when
                                (or
                                  (epilogue-op? ins)
                                  (inside-epilogue? (& view.instrs) klo k)
                                  (not (outlinable? ins))
                                  ;; A COMDAT body names no object-local symbol.
                                  (and
                                    open?
                                    (>= (mir_obj.mir-instr-sym (& ins)) 0)))
                                (break))
                              (let
                                [sz : i64 (tail-bytes (&mut code) ins)]
                                [hsz : i64
                                  (if (> sz 0)
                                    (tail-bytes (&mut code) (in-helper ins))
                                    -1)]
                                (when (or (<= sz 0) (<= hsz 0)) (break))
                                (+= bytes sz)
                                (+= hbytes hsz)
                                (let
                                  [tok : i64
                                    (tail-token!
                                      (& view)
                                      (&mut reps)
                                      (&mut tokens)
                                      k)]
                                  [key : i64 (bit-or (shl node 32) tok)]
                                  [child : i64
                                    (shrink_map.get-value-or (& trie) key 0)]
                                  (if (= child 0)
                                    (let
                                      [nid : i64 node-count.len]
                                      (mir_i64s.push-ref! (&mut node-count) 1)
                                      (mir_i64s.push-ref!
                                        (&mut node-bytes)
                                        bytes)
                                      (mir_i64s.push-ref!
                                        (&mut node-hbytes)
                                        hbytes)
                                      (mir_i64s.push-ref! (&mut node-start) k)
                                      (mir_i64s.push-ref!
                                        (&mut node-len)
                                        (- c k))
                                      (mir_i64s.push-ref!
                                        (&mut node-handler)
                                        cins.imm)
                                      (shrink_map.insert-ref!
                                        (&mut trie)
                                        key
                                        nid)
                                      (set! node nid))
                                    (begin
                                      (set!
                                        (array-ref node-count.slots child)
                                        (+ (array-ref node-count.slots child) 1))
                                      (set! node child))))
                                (set! s k)
                                (-= k 1))))
                          (when
                            (< s c)
                            (mir_i64s.push-ref! (&mut site-call) c)
                            (mir_i64s.push-ref! (&mut site-start) s)))))))))))))
    (when (= site-call.len 0) (return false))
    (let
      [chosen : (__tl_dyn-array i64) (__tl_make-array i64 site-call.len)]
      [chosen-cnt : (__tl_dyn-array i64) (__tl_make-array i64 node-count.len)]
      [node-thunk : (__tl_dyn-array i64) (__tl_make-array i64 node-count.len)]
      [thunk-nodes : mir_i64s.Vec (mir_i64s.with-capacity 256)]
      (for [n (iterator.range 0 node-count.len)]
        (set! (array-ref chosen-cnt n) 0)
        (set! (array-ref node-thunk n) -1))
      ;; Pick the longest profitable suffix for each site.
      (for [i (iterator.range 0 site-call.len)]
        (let
          [c : i64 (array-ref site-call.slots i)]
          [s : i64 (array-ref site-start.slots i)]
          [htok : i64 (tail-token! (& view) (&mut reps) (&mut tokens) c)]
          [node : i64 (shrink_map.get-value-or (& trie) htok 0)]
          [best : i64 -1]
          [k : i64 (- c 1)]
          (while (and (> node 0) (>= k s))
            (let
              [tok : i64 (tail-token! (& view) (&mut reps) (&mut tokens) k)]
              [child : i64
                (shrink_map.get-value-or (& trie) (bit-or (shl node 32) tok) 0)]
              (when (= child 0) (break))
              (set! node child)
              (let
                [cnt : i64 (array-ref node-count.slots node)]
                [b : i64 (array-ref node-bytes.slots node)]
                [hb : i64 (array-ref node-hbytes.slots node)]
                (when (and (>= cnt 2) (> (* cnt b) (+ hb 5))) (set! best node)))
              (-= k 1)))
          (set! (array-ref chosen i) best)
          (when
            (>= best 0)
            (set! (array-ref chosen-cnt best) (+ (array-ref chosen-cnt best) 1)))))
      ;; Keep only thunks that stay net-profitable under actual chosen counts.
      (for [n (iterator.range 1 node-count.len)]
        (let
          [cnt : i64 (array-ref chosen-cnt n)]
          [b : i64 (array-ref node-bytes.slots n)]
          [hb : i64 (array-ref node-hbytes.slots n)]
          (when
            (and (>= cnt 2) (> (* cnt b) (+ hb 5)))
            (set! (array-ref node-thunk n) thunk-nodes.len)
            (mir_i64s.push-ref! (&mut thunk-nodes) n))))
      (when (= thunk-nodes.len 0) (return false))
      (let
        [instrs : mir_instrs.Vec view.instrs]
        [blocks : mir_i64s.Vec view.blocks]
        [syms : mir_strings.Vec view.syms]
        [units : mir_fn_units.Vec view.units]
        [fold : mir_i64s.Vec view.fold]
        [bodies : mir_instrs.Vec (mir_instrs.with-capacity 1024)]
        [thunk-sym : (__tl_dyn-array i64) (__tl_make-array i64 thunk-nodes.len)]
        [gone : (__tl_dyn-array bool) (none-gone instrs.len)]
        ;; Open thunk names and handlers, for after the write-back.
        [open-names : mir_strings.Vec (mir_strings.new)]
        [open-targets : mir_strings.Vec (mir_strings.new)]
        ;; Snapshot rebased thunk bodies before overwriting callers.
        (for [t (iterator.range 0 thunk-nodes.len)]
          (let
            [n : i64 (array-ref thunk-nodes.slots t)]
            [st : i64 (array-ref node-start.slots n)]
            [len : i64 (array-ref node-len.slots n)]
            (for [q (iterator.range 0 len)]
              (mir_instrs.push-ref!
                (&mut bodies)
                (in-helper (array-ref instrs.slots (+ st q)))))))
        (in-arena
          (mir_obj.mir-data-sink-home-arena ptr)
          (let
            [from : i64 0]
            (for [t (iterator.range 0 thunk-nodes.len)]
              (let
                [n : i64 (array-ref thunk-nodes.slots t)]
                [len : i64 (array-ref node-len.slots n)]
                (set! (array-ref thunk-sym t) syms.len)
                (mir_strings.push-ref!
                  (&mut syms)
                  (if open?
                    (abort-thunk-name
                      (&
                        (array-ref syms.slots (array-ref node-handler.slots n)))
                      (& bodies)
                      from
                      len)
                    (string.concat3-borrowed
                      "tl_mir_athunk_"
                      (& (string.int->string t))
                      "")))
                (when
                  open?
                  (mir_strings.push-ref!
                    (&mut open-names)
                    (string.copy (& (array-ref syms.slots (- syms.len 1)))))
                  (mir_strings.push-ref!
                    (&mut open-targets)
                    (abort-thunk-target
                      (&
                        (array-ref syms.slots (array-ref node-handler.slots n))))))
                (+= from len)))))
        (for [i (iterator.range 0 site-call.len)]
          (let
            [n : i64 (array-ref chosen i)]
            (when
              (>= n 0)
              (let
                [t : i64 (array-ref node-thunk n)]
                (when
                  (>= t 0)
                  (let
                    [c : i64 (array-ref site-call.slots i)]
                    [len : i64 (array-ref node-len.slots n)]
                    (for [k (iterator.range (- c len) c)]
                      (set! (array-ref gone k) true))
                    (set!
                      (array-ref instrs.slots c).imm
                      (array-ref thunk-sym t))))))))
        (when
          open?
          (drop-unnamed-abort-entries! (& instrs) (& syms) (&mut units)))
        (drop-instrs! (&mut instrs) (&mut blocks) (&mut units) (& gone))
        (unless
          open?
          (in-arena
            (mir_obj.mir-data-sink-home-arena ptr)
            (let
              [from : i64 0]
              (for [t (iterator.range 0 thunk-nodes.len)]
                (let
                  [n : i64 (array-ref thunk-nodes.slots t)]
                  [len : i64 (array-ref node-len.slots n)]
                  [raw-handler : i64 (array-ref node-handler.slots n)]
                  [handler : i64
                    (if (and
                      coff?
                      (>=
                        (abort-entry-index
                          (& (array-ref syms.slots raw-handler)))
                        0))
                      (let
                        [tid : i64 syms.len]
                        (mir_strings.push-ref!
                          (&mut syms)
                          (abort-thunk-target
                            (& (array-ref syms.slots raw-handler))))
                        tid)
                      raw-handler)]
                  (mir_i64s.push-ref! (&mut blocks) instrs.len)
                  (when (> fold.len 0) (mir_i64s.push-ref! (&mut fold) -1))
                  (mir_fn_units.push-ref!
                    (&mut units)
                    (mir_obj.MirFunctionUnit
                      (string.copy
                        (& (array-ref syms.slots (array-ref thunk-sym t))))
                      ""
                      -1
                      false
                      true
                      1
                      instrs.len
                      (+ len 1)
                      (- blocks.len 1)
                      1
                      -1
                      0
                      0
                      0
                      0
                      0
                      -1
                      ""
                      0
                      false
                      false
                      false))
                  (for [q (iterator.range from (+ from len))]
                    (mir_instrs.push-ref!
                      (&mut instrs)
                      (array-ref bodies.slots q)))
                  (+= from len)
                  (mir_instrs.push-ref!
                    (&mut instrs)
                    (mir_obj.mir-branch mir_obj.mir-op-jmp-sym 0 handler)))))))
        (unsafe
          (set! (deref ptr).fn-instrs instrs)
          (set! (deref ptr).fn-block-starts blocks)
          (set! (deref ptr).fn-syms syms)
          (set! (deref ptr).fn-units units)
          (set! (deref ptr).fn-fold fold))
        ;; Open thunks are COMDAT functions of their own, deduplicated by name.
        (when
          open?
          (let
            [from : i64 0]
            (for [t (iterator.range 0 thunk-nodes.len)]
              (let
                [n : i64 (array-ref thunk-nodes.slots t)]
                [len : i64 (array-ref node-len.slots n)]
                (mir_obj.mir-data-sink-ensure-abort-staging-thunk!
                  (mir_obj.mir-data-sink-from-address sink-address)
                  (& (array-ref open-names.slots t))
                  (& (array-ref open-targets.slots t))
                  (& bodies)
                  from
                  len)
                (+= from len)))))
        true))))

;; Outline repeated straight-line runs. Each helper is a MIR
;; function (its run, then `ret`), each occurrence a `call` to it. To Win64 a
;; helper is a leaf: it calls nothing and keeps %rsp, so it has no unwind data.
;; Its callers need some: a function that calls is no leaf. Their prologues and
;; epilogues move %rsp, which no run does.
(define (outline-runs! [sink-address : i64] [size? : bool]) : unit
  (when (= sink-address 0) (return unit))
  (let
    [ptr : (MutPtr mir_obj.MirDataSinkData) (sink-ptr sink-address)]
    [coff? : bool
      (unsafe
        (deref ptr).coff)]
    (if (not size?)
      (begin
        (outline-pass! sink-address false false)
        unit)
      (begin
        (when
          (outline-abort-thunks! sink-address false)
          (unsafe
            (set! (deref ptr).fn-tail.len 0))
          (merge-tails! sink-address true true))
        (when
          (outline-pass! sink-address true false)
          ;; Compaction moves both ends of a jump. Replan over the helpers
          ;; too, starting empty since a plan with no cuts writes nothing.
          (unsafe
            (set! (deref ptr).fn-tail.len 0))
          (merge-tails! sink-address true true))
        (when
          (and (not coff?) (outline-pass! sink-address true true))
          (unsafe
            (set! (deref ptr).fn-tail.len 0))
          (merge-tails! sink-address true true))))))

(define (apply-outlines!
  [ptr : (MutPtr mir_obj.MirDataSinkData)]
  [st : (& miner.CompilerBackendOutline)]
  [at : (& mir_i64s.Vec)]
  [wrap? : bool]
  [helper-base : i64]) : unit
  (let
    [view : MirShrinkView (shrink-view ptr)]
    [instrs : mir_instrs.Vec view.instrs]
    [blocks : mir_i64s.Vec view.blocks]
    [units : mir_fn_units.Vec view.units]
    [fold : mir_i64s.Vec view.fold]
    [helpers : i64 st.helper-pos.len]
    [keep-end : i64 0]
    ;; The helper bodies, read before their occurrences go.
    [bodies : mir_instrs.Vec (mir_instrs.with-capacity 1024)]
    [gone : (__tl_dyn-array bool) (none-gone instrs.len)]
    (for [h (iterator.range 0 helpers)]
      (for [q (iterator.range 0 (array-ref st.helper-len.slots h))]
        (mir_instrs.push-ref!
          (&mut bodies)
          (in-helper
            (array-ref
              instrs.slots
              (array-ref
                at.slots
                (array-ref
                  st.seq-line.slots
                  (+ (array-ref st.helper-pos.slots h) q))))))))
    (for [e (iterator.range 0 at.len)]
      (let
        [edit : i64 (array-ref st.edit.slots e)]
        (cond
          [(= edit 0) unit]
          [(= edit 1)
            (when
              (>= e keep-end)
              (set! (array-ref gone (array-ref at.slots e)) true))]
          [else
            (let
              [k : i64 (array-ref at.slots e)]
              [call
                (mir_obj.mir-branch
                  mir_obj.mir-op-call-helper
                  0
                  (+ helper-base (- (/ (- edit 3) 4) 1)))]
              (if wrap?
                ;; Entry %rsp is 8 mod 16. Push, call, ret and pop preserve
                ;; flags and add no register clobber to the original run.
                (begin
                  (set! keep-end (+ e 3))
                  (set!
                    (array-ref instrs.slots k)
                    (mir_obj.MirInstr
                      (cast mir_obj.mir-op-push-r : u8)
                      8
                      0
                      0
                      3
                      0
                      0
                      0
                      0))
                  (set! (array-ref instrs.slots (+ k 1)) call)
                  (set!
                    (array-ref instrs.slots (+ k 2))
                    (mir_obj.MirInstr
                      (cast mir_obj.mir-op-pop-r : u8)
                      8
                      0
                      3
                      0
                      0
                      0
                      0
                      0)))
                (set! (array-ref instrs.slots k) call)))])))
    (drop-instrs! (&mut instrs) (&mut blocks) (&mut units) (& gone))
    (in-arena
      (mir_obj.mir-data-sink-home-arena ptr)
      (let
        [from : i64 0]
        (for [h (iterator.range 0 helpers)]
          (let
            [len : i64 (array-ref st.helper-len.slots h)]
            (mir_i64s.push-ref! (&mut blocks) instrs.len)
            (when (> fold.len 0) (mir_i64s.push-ref! (&mut fold) -1))
            (mir_fn_units.push-ref!
              (&mut units)
              (mir_obj.MirFunctionUnit
                ""
                ""
                (+ helper-base h)
                false
                true
                1
                instrs.len
                (+ len 1)
                (- blocks.len 1)
                1
                -1
                0
                0
                0
                0
                0
                -1
                ""
                0
                false
                false
                false))
            (for [q (iterator.range from (+ from len))]
              (mir_instrs.push-ref! (&mut instrs) (array-ref bodies.slots q)))
            (+= from len)
            (mir_instrs.push-ref!
              (&mut instrs)
              (mir_obj.mir-branch mir_obj.mir-op-ret 0 0))))))
    (unsafe
      (set! (deref ptr).fn-instrs instrs)
      (set! (deref ptr).fn-block-starts blocks)
      (set! (deref ptr).fn-units units)
      (set! (deref ptr).fn-fold fold))))

(define (none-gone [n : i64]) : (__tl_dyn-array bool)
  (let
    [gone : (__tl_dyn-array bool) (__tl_make-array bool n)]
    (for [k (iterator.range 0 n)]
      (set! (array-ref gone k) false))
    gone))

;; Remove the instructions flagged in `gone`, in place, keeping every block
;; and function at its first instruction left.
(define (drop-instrs!
  [instrs : (&mut mir_instrs.Vec)]
  [blocks : (&mut mir_i64s.Vec)]
  [units : (&mut mir_fn_units.Vec)]
  [gone : (& (__tl_dyn-array bool))]) : unit
  (let
    [wp : i64 0]
    (for [f (iterator.range 0 units.len)]
      (let
        [lo : i64 (array-ref units.slots f).instr-start]
        [hi : i64 (+ lo (array-ref units.slots f).instr-len)]
        [b : i64 (array-ref units.slots f).block-start]
        [bhi : i64 (+ b (array-ref units.slots f).block-count)]
        (set! (array-ref units.slots f).instr-start wp)
        (for [k (iterator.range lo hi)]
          (while (and (< b bhi) (= (array-ref blocks.slots b) k))
            (set! (array-ref blocks.slots b) wp)
            (+= b 1))
          (unless
            (array-ref gone k)
            (set! (array-ref instrs.slots wp) (array-ref instrs.slots k))
            (+= wp 1)))
        (while (< b bhi)
          (set! (array-ref blocks.slots b) wp)
          (+= b 1))
        (set!
          (array-ref units.slots f).instr-len
          (- wp (array-ref units.slots f).instr-start))))
    (set! instrs.len wp)))

;; Argument entries. The image pass counts, per callee slot, the MIR calls
;; that copy a preserved register to an argument register, in 30 pairs: rows
;; rbx, r12..r15, columns rcx, rdx, rsi, rdi, r8, r9. The most frequent pair
;; of a callee, if two calls make it, moves before its body.
(define (count-arg-entry!
  [counts : (&mut counts (__tl_dyn-array u16))]
  [best : (&mut best (__tl_dyn-array i64))]
  [callee : i64]
  [pair : i64]) : unit
  (let
    [row : i64 (* callee 30)]
    [previous : u16 (array-ref counts (+ row pair))]
    ;; Saturation keeps very large programs eligible.
    [count : u16
      (if (= previous 65535)
        previous
        (+ previous 1))]
    [winner : i64 (array-ref best callee)]
    [most : u16 (array-ref counts (+ row winner))]
    (set! (array-ref counts (+ row pair)) count)
    (when
      (or (> count most) (and (= count most) (< pair winner)))
      (set! (array-ref best callee) pair))))

(define (arg-entry-source [pair : i64]) : i64
  (if (< pair 6)
    3
    (+ 11 (/ pair 6))))

(define (arg-entry-destination [pair : i64]) : i64
  (+
    (% pair 6)
    (if (< (% pair 6) 2)
      1
      4)))

;; A quoted ELF-local name contains ':' which cannot occur in the backend's
;; assembler identifiers. Keep it in the symbol table with a three-byte range
;; so the public entry's address and size still describe only the original body.
(define (arg-entry-symbol [callee : i64]) : String
  (string.concat3-borrowed
    "\"__tl_arg_entry:"
    (& (string.int->string callee))
    "\""))

;; The pair of a 64-bit register copy, or -1.
(define (arg-entry-pair [ins : mir_obj.MirInstr]) : i64
  (let
    [src : i64 (cast ins.src1 : i64)]
    [dst : i64 (cast ins.dst : i64)]
    (if (and
      (= (cast ins.op : i64) mir_obj.mir-op-mov-rr)
      (= (cast ins.width : i64) 8)
      (or (= src 3) (and (>= src 12) (< src 16)))
      (or (= dst 1) (= dst 2) (and (>= dst 6) (<= dst 9))))
      (+
        (if (= src 3)
          0
          (* 6 (- src 11)))
        (if (< dst 3)
          (- dst 1)
          (- dst 4)))
      -1)))

;; Walk back from the direct calls of each block over the instructions that
;; only set registers. Count the copies that could as well run last; or, once
;; `defined` tells which callees have an entry, drop the chosen ones and call
;; the entry.
(define (scan-arg-entries!
  [view : (&mut MirShrinkView)]
  [units : (& mir_fn_units.Vec)]
  [symbols : (& symbol_map.Map)]
  [counts : (&mut counts (__tl_dyn-array u16))]
  [best : (&mut best (__tl_dyn-array i64))]
  [defined : (& (__tl_dyn-array bool))]
  [gone : (&mut (__tl_dyn-array bool))]
  [take? : bool]) : unit
  (for [f (iterator.range 0 units.len)]
    (let
      [fu (& (array-ref units.slots f))]
      [b : i64 fu.block-start]
      [start : i64 0]
      (for [k (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
        (while (and
          (< b (+ fu.block-start fu.block-count))
          (<= (array-ref view.blocks.slots b) k))
          (set! start k)
          (+= b 1))
        (when
          (=
            (cast (array-ref view.instrs.slots k).op : i64)
            mir_obj.mir-op-call-sym)
          (let
            [callee : i64
              (symbol_map.lookup-value-or
                (symbol_map.get-borrowed
                  symbols
                  (&
                    (array-ref
                      view.syms.slots
                      (array-ref view.instrs.slots k).imm)))
                -1)]
            [j : i64 (- k 1)]
            [used : i64 0]
            [written : i64 0]
            (while (and (>= callee 0) (>= j start))
              (let
                [ins : mir_obj.MirInstr (array-ref view.instrs.slots j)]
                [op : i64 (cast ins.op : i64)]
                [writes : i64 (fx.mir-instr-writes (& ins))]
                [pair : i64 (arg-entry-pair ins)]
                (unless
                  (or
                    (= op mir_obj.mir-op-mov-rr)
                    (= op mir_obj.mir-op-mov-ri)
                    (= op mir_obj.mir-op-mov-zx)
                    (= op mir_obj.mir-op-mov-sx)
                    (= op mir_obj.mir-op-load)
                    (= op mir_obj.mir-op-lea-sym)
                    (= op mir_obj.mir-op-lea-idx)
                    (= op mir_obj.mir-op-load-sym))
                  (break))
                (when
                  (and
                    (>= pair 0)
                    (= (bit-and used writes) 0)
                    (= (bit-and written (shl 1 (cast ins.src1 : i64))) 0))
                  (cond
                    [(not take?) (count-arg-entry! counts best callee pair)]
                    [(and
                      (array-ref defined callee)
                      (= (array-ref best callee) pair)
                      (>= (array-ref counts (+ (* callee 30) pair)) 2))
                      (set! (array-ref gone j) true)
                      (set! (array-ref view.instrs.slots k).imm view.syms.len)
                      (mir_strings.push-ref!
                        (&mut view.syms)
                        (arg-entry-symbol callee))
                      (break)]
                    [else unit]))
                (set! written (bit-or written writes))
                (set! used (bit-or used (fx.mir-instr-uses (& ins))))
                (-= j 1)))
            (set! start (+ k 1))))))))

;; Join the MIR calls to the text calls counted in `counts`, give each MIR
;; callee its entry and tell the text through `defined`.
(define (take-arg-entries!
  [sink-address : i64]
  [symbols : (& symbol_map.Map)]
  [counts : (&mut counts (__tl_dyn-array u16))]
  [best : (&mut best (__tl_dyn-array i64))]
  [defined : (&mut (__tl_dyn-array bool))]) : unit
  (when (= sink-address 0) (return unit))
  (let
    [ptr : (MutPtr mir_obj.MirDataSinkData) (sink-ptr sink-address)]
    [units : mir_fn_units.Vec
      (unsafe
        (deref ptr).fn-units)]
    [view : MirShrinkView (shrink-view ptr)]
    [dunits : data_units.Vec
      (unsafe
        (deref ptr).units)]
    [gone : (__tl_dyn-array bool) (__tl_make-array bool view.instrs.len)]
    [spilled : symbol_map.Map (symbol_map.with-capacity 16)]
    [any-spilled? : bool false]
    (scan-arg-entries!
      (&mut view)
      (& units)
      symbols
      counts
      best
      (& (deref defined))
      (&mut gone)
      false)
    (in-arena
      (mir_obj.mir-data-sink-home-arena ptr)
      (for [f (iterator.range 0 units.len)]
        (let
          [callee : i64
            (symbol_map.lookup-value-or
              (symbol_map.get-borrowed
                symbols
                (& (array-ref units.slots f).symbol))
              -1)]
          (when
            (and
              (>= callee 0)
              (not (crypto-symbol? (& (array-ref units.slots f).symbol)))
              (>=
                (array-ref counts (+ (* callee 30) (array-ref best callee)))
                2)
              ;; Outside .pdata, Win64 platform nonvolatiles (rsi=6, rdi=7)
              ;; must stay intact. Never substitute a different pair.
              (or
                (not view.coff)
                (let
                  [dst : i64 (arg-entry-destination (array-ref best callee))]
                  (and (!= dst 6) (!= dst 7)))))
            (set! (array-ref defined callee) true)
            (set! (array-ref units.slots f).entry (arg-entry-symbol callee))
            (set!
              (array-ref units.slots f).entry-move
              (+
                (* 16 (arg-entry-source (array-ref best callee)))
                (arg-entry-destination (array-ref best callee))))
            ;; A COFF COMDAT selection symbol must remain at offset 0 of its
            ;; section. Move a reachable multi-caller callee that gains a
            ;; leading arg-entry stub to plain `.text` (and rewrite its
            ;; `CoffComdatText` switch table, if any).
            (when
              (and view.coff (array-ref units.slots f).function-section)
              (set! (array-ref units.slots f).function-section false)
              (symbol_map.insert-ref!
                (&mut spilled)
                (string.copy (& (array-ref units.slots f).symbol))
                1)
              (set! any-spilled? true)))))
      (when
        any-spilled?
        (coff-rewrite-spilled-switch-tables! (&mut dunits) (& spilled)))
      (scan-arg-entries!
        (&mut view)
        (& units)
        symbols
        counts
        best
        (& (deref defined))
        (&mut gone)
        true))
    (drop-instrs! (&mut view.instrs) (&mut view.blocks) (&mut units) (& gone))
    (unsafe
      (set! (deref ptr).fn-instrs view.instrs)
      (set! (deref ptr).fn-block-starts view.blocks)
      (set! (deref ptr).fn-syms view.syms)
      (set! (deref ptr).fn-units units))))

(define (coff-arg-entry-excluded? [sym : (& str)]) : bool
  (let
    [n : i64 (string.string-length sym)]
    (or
      (string.is-string-prefix-at sym "tl_" 0)
      (string.is-string-prefix-at sym "__tl_" 0)
      (string.is-string-prefix-at sym "_tl_start" 0)
      (string.is-string-prefix-at sym "_tl_stdlib_crypto_" 0)
      (string.is-string-prefix-at sym "_tl_stdlib_runtime_" 0)
      (string.is-string-prefix-at sym "_tl_crypto_" 0)
      (and (>= n 10) (string.is-string-prefix-at sym "__ipa_pack" (- n 10))))))

;; Image MIR arg-entry pass (runs after `fold-identical-functions!` in closed
;; images and on every open ELF compile). Folded aliases never get their own
;; entry. Closed Win64 images also exclude exported and runtime/crypto symbols;
;; ELF keeps exported symbols, whose public entry callers still see, and skips
;; runtime/crypto fragments so abort thunks and helpers keep their own entries.
(define (take-image-arg-entries!
  [sink-address : i64]
  [export-hashes : (& (__tl_dyn-array i64))]) : unit
  (when (= sink-address 0) (return unit))
  (let
    [ptr : (MutPtr mir_obj.MirDataSinkData) (sink-ptr sink-address)]
    [view : MirShrinkView (shrink-view ptr)]
    [n : i64 view.units.len]
    (when (= n 0) (return unit))
    (let
      [dunits : data_units.Vec
        (unsafe
          (deref ptr).units)]
      [folded : (__tl_dyn-array bool) (__tl_make-array bool n)]
      [has-coff-comdat? : bool
        (and
          view.coff
          (any? [i (iterator.range 0 n)]
            (array-ref view.units.slots i).function-section))]
      [reachable : (__tl_dyn-array bool)
        (if has-coff-comdat?
          (coff-compute-reachable (& view) (& dunits) export-hashes)
          (__tl_make-array bool 0))]
      [exported : shrink_map.Map
        (shrink_map.with-capacity
          (if view.coff
            (+ (array-length export-hashes) 1)
            0))]
      [symbols : symbol_map.Map (symbol_map.with-capacity n)]
      [slot : i64 0]
      (for [i (iterator.range 0 view.fold.len)]
        (let
          [into : i64 (array-ref view.fold.slots i)]
          (when
            (>= into 0)
            (set! (array-ref folded i) true)
            (set! (array-ref folded into) true))))
      (when
        view.coff
        (for [i (iterator.range 0 (array-length export-hashes))]
          (shrink_map.insert-ref! (&mut exported) (array-ref export-hashes i) 1)))
      (for [f (iterator.range 0 n)]
        (let
          [fu (& (array-ref view.units.slots f))]
          [sym (& fu.symbol)]
          (unless
            (or
              (array-ref folded f)
              ;; Keep dead and local (`discard`) COFF COMDATs eligible for
              ;; linker GC and COMDAT dedup; only reachable `one_only` COMDATs
              ;; may take an arg-entry stub (and move to plain `.text`).
              (and
                view.coff
                fu.function-section
                (or fu.local? (not (array-ref reachable f))))
              (and
                view.coff
                (> (shrink_map.get-value-or (& exported) (sym-hash sym) 0) 0))
              (if view.coff
                (coff-arg-entry-excluded? sym)
                (runtime-or-crypto-symbol? sym)))
            (symbol_map.insert-ref! (&mut symbols) (string.copy sym) slot)
            (+= slot 1))))
      (when
        (> slot 0)
        (let
          [counts : (__tl_dyn-array u16) (__tl_make-array u16 (* slot 30))]
          [best : (__tl_dyn-array i64) (__tl_make-array i64 slot)]
          [defined : (__tl_dyn-array bool) (__tl_make-array bool slot)]
          (take-arg-entries!
            sink-address
            (& symbols)
            (&mut counts)
            (&mut best)
            (&mut defined)))))))

(define coff-section-reserve : i64
  1024)

(define (coff-abort-thunk-sym? [sym : (& str)]) : bool
  (string.is-string-prefix-at sym "tl_abort_thunk." 0))

(define (coff-unit-section-cost [fu : (& mir_obj.MirFunctionUnit)]) : i64
  (+
    1
    (+
      (if (>= fu.seh-push-count 0)
        1
        0)
      (+
        (if (> fu.row-count 0)
          1
          0)
        (if (>= fu.debug-fn 0)
          1
          0)))))

(define (coff-prologue-start
  [view : (& MirShrinkView)]
  [fu : (& mir_obj.MirFunctionUnit)]) : i64
  (if (and (>= fu.seh-at 0) (< fu.seh-at fu.block-count))
    (array-ref view.blocks.slots (+ fu.block-start fu.seh-at))
    fu.instr-start))

(define (coff-prologue-hash
  [view : (& MirShrinkView)]
  [fu : (& mir_obj.MirFunctionUnit)]) : i64
  (let
    [lo : i64 (coff-prologue-start view fu)]
    [end : i64 (+ fu.instr-start fu.instr-len)]
    [hi : i64 (+ lo fu.seh-prolog-end)]
    [limit : i64
      (if (< hi end)
        hi
        end)]
    [h : i64 (mix (mix fu.seh-push-count fu.seh-stack-alloc) fu.seh-prolog-end)]
    (for [k (iterator.range lo limit)]
      (let
        [ins : mir_obj.MirInstr (array-ref view.instrs.slots k)]
        (set! h (mix (mix h (instr-key ins)) ins.imm))))
    h))

(define (coff-same-prologue?
  [view : (& MirShrinkView)]
  [a : (& mir_obj.MirFunctionUnit)]
  [b : (& mir_obj.MirFunctionUnit)]) : bool
  (unless
    (and
      (= a.seh-push-count b.seh-push-count)
      (= a.seh-stack-alloc b.seh-stack-alloc)
      (= a.seh-prolog-end b.seh-prolog-end))
    (return false))
  (let
    [alo : i64 (coff-prologue-start view a)]
    [blo : i64 (coff-prologue-start view b)]
    [aend : i64 (+ a.instr-start a.instr-len)]
    [bend : i64 (+ b.instr-start b.instr-len)]
    [alen : i64
      (if (< (+ alo a.seh-prolog-end) aend)
        a.seh-prolog-end
        (- aend alo))]
    [blen : i64
      (if (< (+ blo b.seh-prolog-end) bend)
        b.seh-prolog-end
        (- bend blo))]
    (when (!= alen blen) (return false))
    (for [i (iterator.range 0 alen)]
      (let
        [x : mir_obj.MirInstr (array-ref view.instrs.slots (+ alo i))]
        [y : mir_obj.MirInstr (array-ref view.instrs.slots (+ blo i))]
        (when
          (or (!= (instr-key x) (instr-key y)) (!= x.imm y.imm))
          (return false))))
    true))

(define (coff-count-unique-xdata
  [view : (& MirShrinkView)]
  [folded : (& (__tl_dyn-array bool))]) : i64
  (let
    [n : i64 view.units.len]
    [heads : shrink_map.Map (shrink_map.with-capacity 2048)]
    [chain : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [unique : i64 0]
    (for [i (iterator.range 0 n)]
      (set! (array-ref chain i) -1)
      (let
        [fu (& (array-ref view.units.slots i))]
        (when
          (and (not (array-ref folded i)) (>= fu.seh-push-count 0))
          (let
            [h : i64 (coff-prologue-hash view fu)]
            [rep : i64 (shrink_map.get-value-or (& heads) h -1)]
            [found? : bool false]
            (while (and (>= rep 0) (not found?))
              (if (coff-same-prologue?
                view
                (& (array-ref view.units.slots rep))
                fu)
                (set! found? true)
                (set! rep (array-ref chain rep))))
            (unless
              found?
              (+= unique 1)
              (set!
                (array-ref chain i)
                (shrink_map.get-value-or (& heads) h -1))
              (shrink_map.insert-ref! (&mut heads) h i))))))
    unique))

(define (coff-count-unique-abort-paths [rows : (& mir_rows.Vec)]) : i64
  (let
    [seen : symbol_map.Map (symbol_map.with-capacity 256)]
    [count : i64 0]
    (for [i (iterator.range 0 rows.len)]
      (let
        [path (& (array-ref rows.slots i).path)]
        (when
          (=
            (symbol_map.lookup-value-or
              (symbol_map.get-borrowed (& seen) path)
              0)
            0)
          (symbol_map.insert-ref! (&mut seen) (string.copy path) 1)
          (+= count 1))))
    count))

(define (coff-count-non-fn-comdat-data [units : (& data_units.Vec)]) : i64
  (let
    [count : i64 0]
    (for [i (iterator.range 0 units.len)]
      (match (& (array-ref units.slots i).section)
        [(or (CoffComdatRdata _) (CoffComdatData _) (CoffComdatBss _))
          (+= count 1)]
        [_ unit]))
    count))

(define (coff-icf-shape-key [fu : (& mir_obj.MirFunctionUnit)]) : i64
  (mix
    (mix
      (mix (mix fu.instr-len fu.block-count) fu.seh-push-count)
      fu.seh-stack-alloc)
    fu.row-count))

(define (coff-mark-unit!
  [canon : i64]
  [reachable : (&mut (__tl_dyn-array bool))]
  [work : (&mut mir_i64s.Vec)]) : unit
  (when
    (and (>= canon 0) (not (array-ref reachable canon)))
    (set! (array-ref reachable canon) true)
    (mir_i64s.push-ref! work canon)))

(define (coff-mark-sym!
  [sym-to-unit : (& symbol_map.Map)]
  [name : (& str)]
  [reachable : (&mut (__tl_dyn-array bool))]
  [work : (&mut mir_i64s.Vec)]) : unit
  (let
    [canon : i64
      (symbol_map.lookup-value-or (symbol_map.get-borrowed sym-to-unit name) -1)]
    (coff-mark-unit! canon reachable work)))

(define (coff-compute-reachable
  [view : (& MirShrinkView)]
  [dunits : (& data_units.Vec)]
  [export-hashes : (& (__tl_dyn-array i64))]) : (__tl_dyn-array bool)
  (let
    [n : i64 view.units.len]
    [sym-to-unit : symbol_map.Map (symbol_map.with-capacity (* n 2))]
    [exports : shrink_map.Map
      (shrink_map.with-capacity (+ (array-length export-hashes) 1))]
    [reachable : (__tl_dyn-array bool) (__tl_make-array bool n)]
    [work : mir_i64s.Vec (mir_i64s.with-capacity n)]
    (for [i (iterator.range 0 (array-length export-hashes))]
      (shrink_map.insert-ref! (&mut exports) (array-ref export-hashes i) 1))
    (for [i (iterator.range 0 n)]
      (let
        [fu (& (array-ref view.units.slots i))]
        [canon : i64
          (if (and (< i view.fold.len) (>= (array-ref view.fold.slots i) 0))
            (array-ref view.fold.slots i)
            i)]
        (when
          (> (string.string-length (& fu.symbol)) 0)
          (symbol_map.insert-ref!
            (&mut sym-to-unit)
            (string.copy (& fu.symbol))
            canon))))
    ;; Seed conservative roots: entry, exports, runtime/local/keep-shape
    ;; units, and root static data references.
    (coff-mark-sym! (& sym-to-unit) "_tl_start" (&mut reachable) (&mut work))
    (coff-mark-sym! (& sym-to-unit) "main" (&mut reachable) (&mut work))
    (for [i (iterator.range 0 n)]
      (let
        [fu (& (array-ref view.units.slots i))]
        [sym (& fu.symbol)]
        (when
          (or
            fu.local?
            fu.keep-shape?
            (>= fu.helper 0)
            (coff-abort-thunk-sym? sym)
            (string.is-string-prefix-at sym "tl_" 0)
            (string.is-string-prefix-at sym "__tl_" 0)
            (> (shrink_map.get-value-or (& exports) (sym-hash sym) 0) 0))
          (let
            [canon : i64
              (if (and (< i view.fold.len) (>= (array-ref view.fold.slots i) 0))
                (array-ref view.fold.slots i)
                i)]
            (coff-mark-unit! canon (&mut reachable) (&mut work))))))
    (for [u (iterator.range 0 dunits.len)]
      (let
        [du (& (array-ref dunits.slots u))]
        (when
          (<= du.optional-tier 0)
          (for [k (iterator.range du.item-start (+ du.item-start du.item-len))]
            (match (& (array-ref view.items.slots k))
              [(or (WordSymbol name _ _) (WordDiff name _ _))
                (coff-mark-sym!
                  (& sym-to-unit)
                  name
                  (&mut reachable)
                  (&mut work))]
              [(Alias name base _)
                (coff-mark-sym!
                  (& sym-to-unit)
                  name
                  (&mut reachable)
                  (&mut work))
                (coff-mark-sym!
                  (& sym-to-unit)
                  base
                  (&mut reachable)
                  (&mut work))]
              [_ unit])))))
    (let
      [head : i64 0]
      (while (< head work.len)
        (let
          [u : i64 (array-ref work.slots head)]
          [fu (& (array-ref view.units.slots u))]
          (+= head 1)
          (for [k
            (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
            (let
              [sym : i64
                (mir_obj.mir-instr-sym (& (array-ref view.instrs.slots k)))]
              (when
                (and (>= sym 0) (< sym view.syms.len))
                (coff-mark-sym!
                  (& sym-to-unit)
                  (& (array-ref view.syms.slots sym))
                  (&mut reachable)
                  (&mut work))))))))
    reachable))

(define (coff-rewrite-spilled-switch-tables!
  [dunits : (&mut data_units.Vec)]
  [spilled : (& symbol_map.Map)]) : unit
  (for [u (iterator.range 0 dunits.len)]
    (match (& (array-ref dunits.slots u).section)
      [(CoffComdatText key)
        (when
          (>
            (symbol_map.lookup-value-or (symbol_map.get-borrowed spilled key) 0)
            0)
          (set!
            (array-ref dunits.slots u).section
            (mir_obj.MirSectionSpec.Text)))]
      [_ unit])))

;; Enforce the 32767-section regular COFF object limit across per-function
;; COMDATs (`fu.function-section`). When an object fits within `section-limit`,
;; nothing changes. Otherwise prioritize COMDAT slots for local (`discard`)
;; entries, unreachable GC targets, and potential linker-ICF twins, spilling
;; excess functions (and their `CoffComdatText` switch tables) to plain `.text`
;; so direct COFF emission and printed assembly stay identical.
(define (cap-coff-function-sections-with-limit!
  [sink-address : i64]
  [export-hashes : (& (__tl_dyn-array i64))]
  [section-limit : i64]) : unit
  (when (= sink-address 0) (return unit))
  (let
    [ptr : (MutPtr mir_obj.MirDataSinkData) (sink-ptr sink-address)]
    [view : MirShrinkView (shrink-view ptr)]
    [dunits : data_units.Vec
      (unsafe
        (deref ptr).units)]
    [n : i64 view.units.len]
    (when (or (not view.coff) (= n 0)) (return unit))
    (let
      [data-comdats : i64 (coff-count-non-fn-comdat-data (& dunits))]
      [abort-thunks : i64 0]
      [cheap-total : i64 (+ coff-section-reserve data-comdats)]
      [active-count : i64 0]
      (for [i (iterator.range 0 n)]
        (let
          [fu (& (array-ref view.units.slots i))]
          [folded? : bool
            (and (< i view.fold.len) (>= (array-ref view.fold.slots i) 0))]
          (cond
            [folded? unit]
            [(>= fu.helper 0) unit]
            [(coff-abort-thunk-sym? (& fu.symbol))
              (+= abort-thunks 1)
              (+= cheap-total 1)]
            [fu.function-section
              (+= active-count 1)
              (+=
                cheap-total
                (+
                  (coff-unit-section-cost fu)
                  (if (>= fu.seh-push-count 0)
                    1
                    0)))]
            [else unit])))
      (when
        (or (= active-count 0) (<= cheap-total section-limit))
        (return unit))
      (let
        [folded : (__tl_dyn-array bool) (__tl_make-array bool n)]
        [active : (__tl_dyn-array bool) (__tl_make-array bool n)]
        [cost : (__tl_dyn-array i64) (__tl_make-array i64 n)]
        [exact-fn-cost : i64 0]
        (for [i (iterator.range 0 n)]
          (let
            [fu (& (array-ref view.units.slots i))]
            [is-folded? : bool
              (and (< i view.fold.len) (>= (array-ref view.fold.slots i) 0))]
            (set! (array-ref folded i) is-folded?)
            (when
              (and
                (not is-folded?)
                (< fu.helper 0)
                (not (coff-abort-thunk-sym? (& fu.symbol)))
                fu.function-section)
              (let
                [c : i64 (coff-unit-section-cost fu)]
                (set! (array-ref active i) true)
                (set! (array-ref cost i) c)
                (+= exact-fn-cost c)))))
        (let
          [unique-xdata : i64 (coff-count-unique-xdata (& view) (& folded))]
          [unique-paths : i64 (coff-count-unique-abort-paths (& view.rows))]
          [fixed : i64
            (+
              coff-section-reserve
              (+ data-comdats (+ abort-thunks (+ unique-xdata unique-paths))))]
          [budget : i64
            (if (> section-limit fixed)
              (- section-limit fixed)
              0)]
          (when (<= exact-fn-cost budget) (return unit))
          (let
            [reachable : (__tl_dyn-array bool)
              (coff-compute-reachable (& view) (& dunits) export-hashes)]
            [shape-counts : shrink_map.Map (shrink_map.with-capacity (* n 2))]
            [kept : (__tl_dyn-array bool) (__tl_make-array bool n)]
            [used : i64 0]
            ;; Count shape buckets over active reachable units to spot linker
            ;; ICF candidates.
            (for [i (iterator.range 0 n)]
              (when
                (and (array-ref active i) (array-ref reachable i))
                (let
                  [sk : i64
                    (coff-icf-shape-key (& (array-ref view.units.slots i)))]
                  (shrink_map.insert-ref!
                    (&mut shape-counts)
                    sk
                    (+ (shrink_map.get-value-or (& shape-counts) sk 0) 1)))))
            ;; Pass 0: local (`discard`) COMDATs; Pass 1: unreachable GC
            ;; targets; Pass 2: reachable ICF-shape duplicates; Pass 3:
            ;; remaining reachable units without abort rows (spilling unique
            ;; reachable abort-row units to plain `.text` lets
            ;; `compiler_asm_abort_rows` delta-pack their `.rdata$TLAS.*`).
            (for [tier (iterator.range 0 4)]
              (for [i (iterator.range 0 n)]
                (when
                  (and (array-ref active i) (not (array-ref kept i)))
                  (let
                    [fu (& (array-ref view.units.slots i))]
                    [take? : bool
                      (cond
                        [(= tier 0) fu.local?]
                        [(= tier 1) (not (array-ref reachable i))]
                        [(= tier 2)
                          (>
                            (shrink_map.get-value-or
                              (& shape-counts)
                              (coff-icf-shape-key fu)
                              0)
                            1)]
                        [else (= fu.row-count 0)])]
                    (when
                      (and take? (<= (+ used (array-ref cost i)) budget))
                      (set! (array-ref kept i) true)
                      (+= used (array-ref cost i)))))))
            ;; Spill every non-admitted active unit (and its folded twins and
            ;; `CoffComdatText` switch tables) to plain `.text`.
            (let
              [spilled : symbol_map.Map (symbol_map.with-capacity n)]
              (for [i (iterator.range 0 n)]
                (when
                  (and (array-ref active i) (not (array-ref kept i)))
                  (set! (array-ref view.units.slots i).function-section false)
                  (symbol_map.insert-ref!
                    (&mut spilled)
                    (string.copy (& (array-ref view.units.slots i).symbol))
                    1)))
              (for [i (iterator.range 0 n)]
                (when
                  (array-ref folded i)
                  (let
                    [k : i64 (array-ref view.fold.slots i)]
                    (when
                      (and
                        (>= k 0)
                        (not (array-ref view.units.slots k).function-section))
                      (set!
                        (array-ref view.units.slots i).function-section
                        false)))))
              (coff-rewrite-spilled-switch-tables! (&mut dunits) (& spilled)))))))))

(define (cap-coff-function-sections!
  [sink-address : i64]
  [export-hashes : (& (__tl_dyn-array i64))]) : unit
  (cap-coff-function-sections-with-limit! sink-address export-hashes 32767))