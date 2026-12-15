;; compiler_x64_mir_shrink.tl - Closed-image size passes over the committed
;; typed MIR functions of a data sink. They are encoded after the legacy text
;; closed-image passes ran, so they plan their own:
;; - identical code folding: functions whose MirInstr streams, blocks, SEH
;;   shape and abort rows match (up to their own symbol and function-local
;;   label numbering) keep the first body, and the other symbol becomes an
;;   alias of it (`fn-fold`), unless the image can observe its address;
;; - outlining: repeated runs in cold functions (-O2) or frameless ELF
;;   leaves (-Os) call a private helper selected over MIR tokens.
;; - identical tails (`fn-tail`): a block suffix ending in `ret` or a tail `jmp`,
;;   shared across ELF functions, or one of a cold function that goes on to the
;;   same block, shared only inside it, jumps into an earlier copy.
;; - argument entries (ELF): the calls of one function that all copy the same
;;   preserved register to the same argument register take an entry that does;
;; compiler_x64_mir_object applies the fold and tail plans while encoding.
(import compiler_backend_runtime_prune as runtime_prune)
(import compiler_outline_miner as miner)
(import compiler_x64_mir_object as mir_obj)
(import stdlib.hashmap)
(import stdlib.iterator)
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

;; The sink vectors one pass reads.
(defstruct MirShrinkView
  (instrs mir_instrs.Vec)
  (blocks mir_i64s.Vec)
  (syms mir_strings.Vec)
  (rows mir_rows.Vec))

(define (shrink-view [ptr : (MutPtr mir_obj.MirDataSinkData)]) : MirShrinkView
  (unsafe
    (MirShrinkView
      (deref ptr).fn-instrs
      (deref ptr).fn-block-starts
      (deref ptr).fn-syms
      (deref ptr).fn-rows)))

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
      (mix (mix (mix fu.align fu.instr-len) fu.block-count) fu.seh-push-count)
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
  (when (!= (unit-shape a) (unit-shape b)) (return false))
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
        [(WordSymbol name _ _)
          (shrink_map.insert-ref! (&mut taken) (sym-hash name) 1)]
        [(Alias name base _)
          (shrink_map.insert-ref! (&mut taken) (sym-hash name) 1)
          (shrink_map.insert-ref! (&mut taken) (sym-hash base) 1)]
        [_ unit]))
    taken))

;; Named labels (switch cases) and function sections keep a body of its own.
(define (foldable?
  [view : (& MirShrinkView)]
  [fu : (& mir_obj.MirFunctionUnit)]) : bool
  (and
    (not fu.function-section)
    (> fu.instr-len 0)
    (not
      (any? [k (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
        (let
          [op : i64 (cast (array-ref view.instrs.slots k).op : i64)]
          (or (= op mir_obj.mir-op-label) (= op mir_obj.mir-op-blk-label)))))))

;; Plan the identical-function folds of the sink at `sink-address` (0: none)
;; into its `fn-fold`: per function, the index of the earlier identical
;; function whose body it shares, or -1. The closed-image caller owns the
;; policy (closed executable, no debug info), as for the legacy text fold.
(define (fold-identical-functions!
  [sink-address : i64]
  [export-hashes : (& (__tl_dyn-array i64))]) : unit
  (when (= sink-address 0) (return unit))
  (let
    [ptr
      (mir_obj.mir-data-sink-ptr
        (mir_obj.mir-data-sink-from-address sink-address))]
    [units : mir_fn_units.Vec
      (unsafe
        (deref ptr).fn-units)]
    [items : data_items.Vec
      (unsafe
        (deref ptr).items)]
    [view : MirShrinkView (shrink-view ptr)]
    [taken : shrink_map.Map (taken-hashes (& view) (& items) export-hashes)]
    [first : shrink_map.Map (shrink_map.with-capacity units.len)]
    [fold : mir_i64s.Vec
      (in-arena
        (mir_obj.mir-data-sink-home-arena ptr)
        (mir_i64s.with-capacity units.len))]
    [any? : bool false]
    (for [i (iterator.range 0 units.len)]
      (let
        [fu (& (array-ref units.slots i))]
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
                  (same-unit? (& view) (& (array-ref units.slots k)) fu))
                (set! into k)
                (set! any? true)))))
        (mir_i64s.push-ref! (&mut fold) into)))
    (unsafe
      (set!
        (deref ptr).fn-fold
        (if any?
          fold
          (mir_i64s.new))))))

(define tail-max-depth : i64
  64)

;; A shared tail saves at least one byte over its 5-byte jump.
(define tail-min-bytes : i64
  6)

;; The same where the jump runs in warm code.
(define warm-tail-min-bytes : i64
  12)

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

;; Win64 unwinds a return address or fault inside an epilogue by running the
;; rest of it, so no jump may enter or leave one after its first instruction.
(define (inside-epilogue? [instrs : (& mir_instrs.Vec)] [lo : i64] [k : i64]) : bool
  (and
    (> k lo)
    (let
      [ins : mir_obj.MirInstr (array-ref instrs.slots (- k 1))]
      [op : i64 (cast ins.op : i64)]
      (or
        (= op mir_obj.mir-op-pop-r)
        (and (= op mir_obj.mir-op-alu-ri) (= (cast ins.dst : i64) rsp))))))

;; Cross-function identical tails (the size-mode legacy text pass
;; compiler-backend-outline-tails!, ELF only): a block ending in `ret` or a
;; tail `jmp` jumps into the first earlier block with the same straight-line
;; suffix of at least `tail-min-bytes` encoded bytes. A trie keyed by (parent
;; node, token) remembers the instruction that first reached each node. That
;; instruction is always emitted: a block cuts only at nodes it found, and all
;; nodes it created lie deeper. `fn-tail` marks anchors (1) and cuts
;; (-2 - anchor instruction).
;;
;; At -O2 (not `size?`) a warm function shares with itself alone, and only a
;; suffix that saves `warm-tail-min-bytes`: the jump to it is one more
;; instruction to run. A block only jumps enter needs none, whole: an anchor
;; marked 2 takes the labels of such blocks (`mir-rebound-anchor`).
;;
;; A cold function also shares, with itself alone, the suffixes of blocks that
;; go on to one block of it. That is all a COFF function may share: %rsp stands at one
;; depth throughout its body, so either copy unwinds by the same rows.
(define (merge-tails! [sink-address : i64] [size? : bool]) : unit
  (when (= sink-address 0) (return unit))
  (let
    [ptr
      (mir_obj.mir-data-sink-ptr
        (mir_obj.mir-data-sink-from-address sink-address))]
    [units : mir_fn_units.Vec
      (unsafe
        (deref ptr).fn-units)]
    [fold : mir_i64s.Vec
      (unsafe
        (deref ptr).fn-fold)]
    [view : MirShrinkView (shrink-view ptr)]
    [tokens : shrink_map.Map (shrink_map.with-capacity 4096)]
    [reps : mir_i64s.Vec (mir_i64s.with-capacity 4096)]
    [trie : shrink_map.Map (shrink_map.with-capacity 4096)]
    [coff? : bool
      (unsafe
        (deref ptr).coff)]
    [node-instr : mir_i64s.Vec (mir_i64s.with-capacity 4096)]
    [cuts : mir_i64s.Vec (mir_i64s.new)]
    [code : mir_obj.MirCode (mir_obj.mir-code-new)]
    (for [f (iterator.range 0 units.len)]
      (let
        [fu (& (array-ref units.slots f))]
        (when
          ;; A debug function owns the line and call-frame rows of its code.
          (and
            (not fu.function-section)
            (< fu.debug-fn 0)
            (or (= fold.len 0) (< (array-ref fold.slots f) 0)))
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
              ;; The block of its function a cold block goes on to, past empty
              ;; ones, or -1.
              [next : i64
                (cond
                  [(or (not fu.cold?) (< end 0)) -1]
                  [(= end mir_obj.mir-op-jmp)
                    (full-block
                      (& view.blocks)
                      fu
                      (array-ref view.instrs.slots k).imm)]
                  [(or
                      (tail-end? (array-ref view.instrs.slots k))
                      (= (+ b 1) fu.block-count))
                    -1]
                  [else (full-block (& view.blocks) fu (+ b 1))])]
              [node : i64
                (cond
                  [(>= next 0)
                    (+ tail-local-root (* 2 (+ fu.block-start next)))]
                  [(or coff? (not share?))
                    (+
                      tail-local-root
                      (+
                        1
                        (*
                          2
                          (+ fu.block-start (+ 1 (mir_obj.mir-seh-range fu b))))))]
                  [else 0])]
              [depth : i64 0]
              [bytes : i64
                (if (= end mir_obj.mir-op-jmp)
                  2
                  0)]
              ;; Bytes a suffix that starts past the block's first instruction
              ;; saves.
              [minimum : i64
                (if share?
                  tail-min-bytes
                  warm-tail-min-bytes)]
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
                      (tail-end? (array-ref view.instrs.slots k))
                      ;; A COFF function keeps its own epilogue and its
                      ;; prologue block, and shares inside its unwind range.
                      (or
                        (not coff?)
                        (and
                          (or fu.cold? (not size?))
                          (> b 0)
                          (!= (mir_obj.mir-seh-range fu b) b))))))
                (when (= end mir_obj.mir-op-jmp) (-= k 1))
                (while (and (>= k lo) (< depth tail-max-depth))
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
                              (>=
                                bytes
                                (if (and (= k lo) jumped?)
                                  tail-min-bytes
                                  minimum))
                              (or
                                (not coff?)
                                (not
                                  (or
                                    (inside-epilogue? (& view.instrs) lo k)
                                    (inside-epilogue?
                                      (& view.instrs)
                                      fu.instr-start
                                      (array-ref node-instr.slots (- child 1)))))))
                            (set! best-at k)
                            (set!
                              best-anchor
                              (array-ref node-instr.slots (- child 1))))))
                      (-= k 1))))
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
        (= op mir_obj.mir-op-jmp-sym)
        (= op mir_obj.mir-op-ret)
        (= op mir_obj.mir-op-push-r)
        (= op mir_obj.mir-op-pop-r)
        (= op mir_obj.mir-op-leave)
        (= op mir_obj.mir-op-ud2)
        (= (cast ins.dst : i64) rsp)
        (= (cast ins.src2 : i64) rsp)
        (and (= (cast ins.src1 : i64) rsp) (not (mir_obj.mir-op-mem? op)))))))

;; `ins` as a helper runs it: the return address lies between %rsp and the
;; caller's slots.
(define (in-helper [ins : mir_obj.MirInstr]) : mir_obj.MirInstr
  (if (and
    (= (cast ins.src1 : i64) rsp)
    (mir_obj.mir-op-mem? (cast ins.op : i64)))
    (mir_obj.mir-instr-rebase ins rsp 8)
    ins))

;; A function whose frame is the red zone cannot call.
(define (outline-unit?
  [instrs : (& mir_instrs.Vec)]
  [fu : (& mir_obj.MirFunctionUnit)]) : bool
  (and
    (not fu.function-section)
    (< fu.debug-fn 0)
    (not
      (any? [k (iterator.range fu.instr-start (+ fu.instr-start fu.instr-len))]
        (let
          [ins : mir_obj.MirInstr (array-ref instrs.slots k)]
          [op : i64 (cast ins.op : i64)]
          (and
            (= (cast ins.src1 : i64) rsp)
            (mir_obj.mir-op-mem? op)
            (or
              ;; A dynamic index can reach below %rsp even with positive disp.
              (!=
                (cast
                  (if (or
                    (= op mir_obj.mir-op-store-r)
                    (= op mir_obj.mir-op-store-i)
                    (= op mir_obj.mir-op-test-mi)
                    (= op mir_obj.mir-op-store-xmm))
                    ins.dst
                    ins.src2)
                  : i64)
                mir_obj.mir-no-reg)
              (< (mir_obj.mir-instr-disp ins) 0)
              (> (mir_obj.mir-instr-disp ins) 2147483639))))))))

;; SysV caller-saved GPRs only. This excludes every reference to the frame,
;; the red zone and the register used to align the private call.
(define (leaf-reg? [r : u8]) : bool
  (or (< r 3) (and (>= r 6) (<= r 11))))

(define (leaf-op? [ins : mir_obj.MirInstr]) : bool
  (let
    [op : i64 (cast ins.op : i64)]
    (and
      (= ins.flags 0)
      (leaf-reg? ins.dst)
      (leaf-reg? ins.src1)
      (or
        (leaf-reg? ins.src2)
        (and
          (= op mir_obj.mir-op-lea-idx)
          (= (cast ins.src2 : i64) mir_obj.mir-no-reg)))
      (or
        (= op mir_obj.mir-op-mov-rr)
        (= op mir_obj.mir-op-mov-ri)
        (= op mir_obj.mir-op-mov-zx)
        (= op mir_obj.mir-op-mov-sx)
        (= op mir_obj.mir-op-lea-idx)
        (= op mir_obj.mir-op-alu-rr)
        (= op mir_obj.mir-op-alu-ri)
        (= op mir_obj.mir-op-imul-rr)
        (= op mir_obj.mir-op-imul-ri)
        (= op mir_obj.mir-op-shift-imm)
        (= op mir_obj.mir-op-shift-cl)
        (= op mir_obj.mir-op-inc)
        (= op mir_obj.mir-op-dec)
        (= op mir_obj.mir-op-neg)
        (= op mir_obj.mir-op-not)
        (= op mir_obj.mir-op-cmp-rr)
        (= op mir_obj.mir-op-cmp-ri)
        (= op mir_obj.mir-op-test-rr)
        (= op mir_obj.mir-op-test-ri)
        (= op mir_obj.mir-op-setcc)
        (= op mir_obj.mir-op-cmovcc)))))

;; Validate the entire leaf, including instructions beyond a shared suffix.
;; No run may consume an anchor or count bytes already saved by a cut.
(define (leaf-prefix-end
  [instrs : (& mir_instrs.Vec)]
  [tail : (& mir_i64s.Vec)]
  [fu : (& mir_obj.MirFunctionUnit)]) : i64
  (let
    [lo : i64 fu.instr-start]
    [end : i64 (- (+ lo fu.instr-len) 1)]
    [hi : i64 end]
    (unless
      (and
        (= fu.block-count 1)
        (>= fu.instr-len 4)
        (< fu.helper 0)
        (< fu.debug-fn 0)
        (not fu.function-section)
        (= fu.row-count 0)
        (< fu.seh-push-count 0)
        (= fu.seh-at 0)
        (= fu.seh-prolog-end 0)
        (= fu.seh-stack-alloc 0)
        (= (string.string-length (& fu.entry)) 0)
        (= (cast (array-ref instrs.slots end).op : i64) mir_obj.mir-op-ret)
        (not (string.is-string-prefix-at (& fu.symbol) "tl_" 0))
        (not (string.is-string-prefix-at (& fu.symbol) "__tl_" 0))
        (not (string.is-string-prefix-at (& fu.symbol) "_tl_start" 0))
        (not (string.is-string-prefix-at (& fu.symbol) "_tl_crypto_" 0))
        (not (string.is-string-prefix-at (& fu.symbol) "_tl_stdlib_crypto_" 0))
        (not (string.is-string-prefix-at (& fu.symbol) "_tl_stdlib_runtime_" 0)))
      (return lo))
    (for [k (iterator.range lo end)]
      (unless (leaf-op? (array-ref instrs.slots k)) (return lo))
      (when
        (and (= hi end) (> tail.len 0) (!= (array-ref tail.slots k) 0))
        (set! hi k)))
    hi))

;; Outline repeated straight-line runs. Each helper is a MIR
;; function (its run, then `ret`), each occurrence a `call` to it. To Win64 a
;; helper is a leaf: it calls nothing and keeps %rsp, so it has no unwind data.
;; Its callers need some: a function that calls is no leaf. Their prologues and
;; epilogues move %rsp, which no run does.
(define (outline-runs! [sink-address : i64] [size? : bool]) : unit
  (when (= sink-address 0) (return unit))
  (let
    [ptr
      (mir_obj.mir-data-sink-ptr
        (mir_obj.mir-data-sink-from-address sink-address))]
    [coff? : bool
      (unsafe
        (deref ptr).coff)]
    [view : MirShrinkView (shrink-view ptr)]
    [units : mir_fn_units.Vec
      (unsafe
        (deref ptr).fn-units)]
    [fold : mir_i64s.Vec
      (unsafe
        (deref ptr).fn-fold)]
    [tail : mir_i64s.Vec
      (unsafe
        (deref ptr).fn-tail)]
    [st : miner.CompilerBackendOutline (miner.compiler-backend-outline-empty)]
    [reps : mir_i64s.Vec (mir_i64s.with-capacity 4096)]
    [tokens : shrink_map.Map (shrink_map.with-capacity 4096)]
    [at : mir_i64s.Vec (mir_i64s.with-capacity 4096)]
    [code : mir_obj.MirCode (mir_obj.mir-code-new)]
    (when
      size?
      (when coff? (return unit))
      (set! st.site-bytes 7)
      (set! st.min-run 3))
    (mir_i64s.push-ref! (&mut st.block-fn) 0)
    (mir_i64s.push-ref! (&mut st.fn-flags) 0)
    (for [f (iterator.range 0 units.len)]
      (let
        [fu (& (array-ref units.slots f))]
        (when
          (and
            (or (= fold.len 0) (< (array-ref fold.slots f) 0))
            (or
              size?
              (and
                fu.cold?
                (or (not coff?) (>= fu.seh-push-count 0))
                (outline-unit? (& view.instrs) fu))))
          (let
            [b : i64 0]
            ;; COFF code ahead of the prologue is a leaf: it must not call.
            [lo : i64
              (if coff?
                (array-ref view.blocks.slots (+ fu.block-start fu.seh-at))
                fu.instr-start)]
            [hi : i64
              (if size?
                (leaf-prefix-end (& view.instrs) (& tail) fu)
                (+ fu.instr-start fu.instr-len))]
            ;; Leave the final straight-line return sequence to ELF tail
            ;; sharing. Otherwise its one surviving copy calls a helper.
            (when
              (and
                (not size?)
                (> hi lo)
                (tail-end? (array-ref view.instrs.slots (- hi 1))))
              (-= hi 1)
              (while (> hi lo)
                (let
                  [ins (array-ref view.instrs.slots (- hi 1))]
                  (unless
                    (or
                      (= (cast ins.op : i64) mir_obj.mir-op-pop-r)
                      (outlinable? ins))
                    (break))
                  (-= hi 1))))
            (for [k (iterator.range lo hi)]
              (while (and
                (< b fu.block-count)
                (<= (array-ref view.blocks.slots (+ fu.block-start b)) k))
                (miner.compiler-backend-outline-separate! (&mut st))
                (+= b 1))
              (let
                [ins : mir_obj.MirInstr (array-ref view.instrs.slots k)]
                [size : i64
                  (if (or size? (outlinable? ins))
                    (tail-bytes (&mut code) ins)
                    -1)]
                (if (<= size 0)
                  (miner.compiler-backend-outline-separate! (&mut st))
                  (let
                    [tok : i64
                      (tail-token! (& view) (&mut reps) (&mut tokens) k)]
                    (when
                      (= tok st.token-bytes.len)
                      (mir_i64s.push-ref! (&mut st.token-line) k)
                      (mir_i64s.push-ref! (&mut st.token-bytes) size)
                      (mir_i64s.push-ref!
                        (&mut st.token-helper)
                        (if size?
                          size
                          (tail-bytes (&mut code) (in-helper ins)))))
                    (mir_i64s.push-ref! (&mut st.seq) tok)
                    (mir_i64s.push-ref! (&mut st.seq-line) at.len)
                    (mir_i64s.push-ref! (&mut at) k)
                    (mir_i64s.push-ref! (&mut st.block) 0)
                    (mir_i64s.push-ref! (&mut st.edit) 0)))))
            (miner.compiler-backend-outline-separate! (&mut st))))))
    (miner.compiler-backend-outline-select! (&mut st))
    (when
      (> st.helper-pos.len 0)
      (apply-outlines! ptr (& st) (& at) size?)
      (when
        size?
        ;; Compaction moves both ends of a jump. Replan over the helpers
        ;; too, starting empty since a plan with no cuts writes nothing.
        (unsafe
          (set! (deref ptr).fn-tail.len 0))
        (merge-tails! sink-address true)))))

(define (apply-outlines!
  [ptr : (MutPtr mir_obj.MirDataSinkData)]
  [st : (& miner.CompilerBackendOutline)]
  [at : (& mir_i64s.Vec)]
  [size? : bool]) : unit
  (let
    [instrs : mir_instrs.Vec
      (unsafe
        (deref ptr).fn-instrs)]
    [blocks : mir_i64s.Vec
      (unsafe
        (deref ptr).fn-block-starts)]
    [units : mir_fn_units.Vec
      (unsafe
        (deref ptr).fn-units)]
    [fold : mir_i64s.Vec
      (unsafe
        (deref ptr).fn-fold)]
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
                  (- (/ (- edit 3) 4) 1))]
              (if size?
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
                h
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
                0))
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

;; Argument entries. compiler-backend-arg-entry-optimize counts, per callee
;; slot, the calls that copy a preserved register to an argument register, in
;; 30 pairs: rows rbx, r12..r15, columns rcx, rdx, rsi, rdi, r8, r9. The most
;; frequent pair of a callee, if two calls make it, moves before its body.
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
                ;; A store names no register, 255.
                [dst : i64 (shl 1 (bit-and (cast ins.dst : i64) 63))]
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
                    (= (bit-and used dst) 0)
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
                (set! written (bit-or written dst))
                (set! used (bit-or used dst))
                (for [r (array ins.src1 ins.src2)]
                  (when
                    (< r 16)
                    (set! used (bit-or used (shl 1 (cast r : i64))))))
                (-= j 1)))
            (set! start (+ k 1))))))))

;; Join the MIR calls to the text calls counted in `counts`, give each cold
;; MIR callee its entry and tell the text through `defined`.
(define (take-arg-entries!
  [sink-address : i64]
  [symbols : (& symbol_map.Map)]
  [counts : (&mut counts (__tl_dyn-array u16))]
  [best : (&mut best (__tl_dyn-array i64))]
  [defined : (&mut (__tl_dyn-array bool))]) : unit
  (when (= sink-address 0) (return unit))
  (let
    [ptr
      (mir_obj.mir-data-sink-ptr
        (mir_obj.mir-data-sink-from-address sink-address))]
    [units : mir_fn_units.Vec
      (unsafe
        (deref ptr).fn-units)]
    [view : MirShrinkView (shrink-view ptr)]
    [gone : (__tl_dyn-array bool) (__tl_make-array bool view.instrs.len)]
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
              (array-ref units.slots f).cold?
              (>=
                (array-ref counts (+ (* callee 30) (array-ref best callee)))
                2))
            (set! (array-ref defined callee) true)
            (set! (array-ref units.slots f).entry (arg-entry-symbol callee))
            (set!
              (array-ref units.slots f).entry-move
              (+
                (* 16 (arg-entry-source (array-ref best callee)))
                (arg-entry-destination (array-ref best callee)))))))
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