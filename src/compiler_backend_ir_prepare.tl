;; compiler_backend_ir_prepare.tl - IR work just before typed MIR selection:
;; alloc-zero fusion, hidden-result reuse, dead switch traps, and facts about
;; shift counts and bounds records.
(import compiler_backend_operands as be_operand)
(import compiler_backend_state as be_state)
(import compiler_backend_program_facts as be_facts)
(import stdlib.iterator)
(import compiler_ir_types)
(import compiler_ast_types)
(import compiler_builtin_ids as cbi)
(import compiler_regalloc)
(import compiler_liveness)
(import compiler_optimize)
(import stdlib.io)
(import stdlib.option)
(import (option.option i64) as option_i64)

(define (compiler-backend-total-switch-trap-instrs?
  [instrs : (& instrs compiler_ir_types.CompilerIrInstrSeq)]
  [label : i64]) : bool
  (and
    (= (compiler_ir_types.compiler-ir-instr-seq-count instrs) 2)
    (match (compiler_ir_types.compiler-ir-instr-seq-borrow instrs 0)
      [(Call _ name _ _) (cbi.compiler-builtin-backend-tl-oob-abort-id? name)]
      [_ false])
    (match (compiler_ir_types.compiler-ir-instr-seq-borrow instrs 1)
      [(Jump target) (= target label)]
      [_ false])))

(define (compiler-backend-switch-cases-contain-label?
  [cases : (& cases compiler_ir_types.CompilerIrSwitchCaseSeq)]
  [label : i64]) : bool
  (let
    [count : i64 (be_facts.compiler-backend-switch-case-count cases)]
    (for [i (iterator.range 0 count)]
      (match (compiler_ir_types.compiler-ir-switch-case-seq-borrow cases i)
        [(Case _ target) (when (= target label) (return true))]))
    false))

;; A late TotalEnumSwitch trap block (`call tl_oob_abort; jmp self`) is never
;; referenced in emitted code once every switch targeting it omits the default
;; range check. Skipping it avoids emitting dead unreachable stubs and spurious
;; `tl_oob_abort` references in standalone library objects.
(define (compiler-backend-dead-total-switch-trap-block?
  [blocks : (& blocks compiler_ir_types.CompilerIrBlockSeq)]
  [block-index : i64]
  [label : i64]
  [instrs : (& instrs compiler_ir_types.CompilerIrInstrSeq)]) : bool
  (when
    (or
      (= block-index 0)
      (not (compiler-backend-total-switch-trap-instrs? instrs label)))
    (return false))
  (let
    [count : i64 (compiler_ir_types.compiler-ir-block-seq-count blocks)]
    [saw-total-switch : bool false]
    (for [p (iterator.range 0 count)]
      (when
        (!= p block-index)
        (match (compiler_ir_types.compiler-ir-block-seq-borrow blocks p)
          [(Block _ pinstrs)
            (let
              [plen : i64
                (compiler_ir_types.compiler-ir-instr-seq-count pinstrs)]
              (if (= plen 0)
                (when (= (+ p 1) block-index) (return false))
                (match (compiler_ir_types.compiler-ir-instr-seq-borrow
                  pinstrs
                  (- plen 1))
                  [(Jump target) (when (= target label) (return false))]
                  [(or (Branch _ t f) (TotalEnumBranch _ t f))
                    (when (or (= t label) (= f label)) (return false))]
                  [(Switch _ _ cases default-label _)
                    (when
                      (or
                        (= default-label label)
                        (compiler-backend-switch-cases-contain-label?
                          cases
                          label))
                      (return false))]
                  [(TotalEnumSwitch _ base cases default-label trap-label)
                    (when
                      (compiler-backend-switch-cases-contain-label? cases label)
                      (return false))
                    (when
                      (= default-label label)
                      (if (and
                        (= base 0)
                        (>
                          (be_facts.compiler-backend-switch-case-count cases)
                          0)
                        (be_facts.compiler-backend-switch-cases-contiguous-from?
                          cases
                          0)
                        (= trap-label label))
                        (set! saw-total-switch true)
                        (return false)))]
                  [(or (Return _) (TailCall _ _ _) (TailCallIndirect _ _ _))
                    unit]
                  [_ (when (= (+ p 1) block-index) (return false))])))])))
    saw-total-switch))

(define (az-size-eq?
  [a : (& compiler_ir_types.CompilerIrValue)]
  [b : (& compiler_ir_types.CompilerIrValue)]) : bool
  (match a
    [(Var x)
      (match b
        [(Var y) (= x y)]
        [_ false])]
    [(I64 x)
      (match b
        [(I64 y) (and (>= x 0) (= x y))]
        [_ false])]
    [_ false]))

(define (az-word-ty? [ty : (& compiler_ast_types.AstType)]) : bool
  (match ty
    [(or (U64) (I64) (Ptr _) (MutPtr _) (Ref _ _) (MutRef _ _)) true]
    [_ false]))

(define (az-word-ir-ty? [ty : compiler_ir_types.CompilerIrType]) : bool
  (let
    [tag : u64 (compiler_ir_types.ir-type-tag ty)]
    (and (<= tag 34) (!= (bit-and (shr (cast 25870467089 : u64) tag) 1) 0))))

(define (az-var? [v : i64] [al : (& (Array i64 4))] [n : i64]) : bool
  (when (< v 0) (return false))
  (for [i (iterator.range 0 n)]
    (when (= (array-ref al i) v) (return true)))
  false)

(define (az-val?
  [v : (& compiler_ir_types.CompilerIrValue)]
  [al : (& (Array i64 4))]
  [n : i64]) : bool
  (match v
    [(Var id) (az-var? id al n)]
    [_ false]))

;; True when `alloc` allocates a buffer and the very next instruction, `zero`,
;; zero-fills exactly that buffer for the same byte count.
(define (compiler-backend-alloc-zero-pair?
  [alloc : (& alloc compiler_ir_types.CompilerIrInstr)]
  [zero : (& zero compiler_ir_types.CompilerIrInstr)]) : bool
  (match alloc
    [(Call dst name (One size) _)
      (and
        (= name cbi.compiler-builtin-id-tl-alloc)
        (match zero
          [(Call _ zname (Two pair) ty)
            (and
              (= ty.bits 31)
              (= zname cbi.compiler-builtin-id-tl-array-zero)
              (match (& pair.first)
                [(Var buf) (= buf dst)]
                [_ false])
              (az-size-eq? size (& pair.second)))]
          [_ false]))]
    [_ false]))

;; True when `%b = tl_alloc(N)` + `tl_array_zero(%b, N)` is followed in the same
;; block by a full `tl_memcpy` / `tl_memcpy_fresh` overwriting `%b` (or a pure
;; 64-bit alias) from a disjoint source with exact `N` and no intervening
;; read/write/call/escape/alias of `%b` or mutation of `N`.
(define (az-elidable?
  [pi : be_state.CompilerBackendProgramIndex]
  [instrs : (& compiler_ir_types.CompilerIrInstrSeq)]
  [dst : i64]
  [size : (& compiler_ir_types.CompilerIrValue)]
  [start : i64]
  [n : i64]) : bool
  (let
    [sv : i64
      (match size
        [(Var v) v]
        [_ -1])]
    [al : (Array i64 4) (make-array i64 4)]
    [ac : i64 1]
    (when (or (< dst 0) (= dst sv)) (return false))
    (set! (array-ref al 0) dst)
    (for [k (iterator.range start n)]
      (let
        [ins (compiler_ir_types.compiler-ir-instr-seq-borrow instrs k)]
        [def : i64 (compiler_ir_types.compiler-ir-instr-dst-or ins -1)]
        (match ins
          [(Call _ cid args _)
            (let
              [lid
                (be_operand.compiler-backend-index-extern-link-symbol-id pi cid)]
              (return
                (and
                  (or
                    (= lid cbi.compiler-builtin-id-tl-memcpy)
                    (= lid cbi.compiler-builtin-id-tl-memcpy-fresh))
                  (match args
                    [(Array vs)
                      (and
                        (= (array-length vs) 3)
                        (az-val? (& (array-ref vs 0)) (& al) ac)
                        (not (az-val? (& (array-ref vs 1)) (& al) ac))
                        (az-size-eq? size (& (array-ref vs 2))))]
                    [_ false]))))]
          [_
            (when
              (and (>= def 0) (or (= def sv) (az-var? def (& al) ac)))
              (return false))
            (match ins
              [(Mov d v ty)
                (when
                  (az-val? v (& al) ac)
                  (when (or (>= ac 4) (not (az-word-ty? ty))) (return false))
                  (set! (array-ref al ac) d)
                  (+= ac 1))]
              [(or (Cast d v ft ty) (Bitcast d v ft ty))
                (when
                  (az-val? v (& al) ac)
                  (when
                    (or
                      (>= ac 4)
                      (not (az-word-ir-ty? ty))
                      (not (az-word-ir-ty? ft)))
                    (return false))
                  (set! (array-ref al ac) d)
                  (+= ac 1))]
              [(or (Gep _ _ _ _) (Load _ _ _) (UnOp _ _ _ _) (Word _ _ _ _)
                   (BinOp _ _ _ _ _))
                (let
                  [u (compiler_ir_types.compiler-ir-instr-short-var-uses ins)]
                  (when
                    (or
                      (< u.second -2)
                      (az-var? u.first (& al) ac)
                      (az-var? u.second (& al) ac)
                      (match ins
                        [(BinOp _ (or (Div) (Mod) (SafeDiv) (SafeMod)) _ _ _)
                          true]
                        [_ false]))
                    (return false)))]
              [_ (return false)])])))
    false))

;; Replace each adjacent allocate/zero-fill pair with either a bare `tl_alloc`
;; (when a same-block full `tl_memcpy` provably overwrites the fresh buffer
;; before any read, escape, or call) or one call to `tl_alloc_zeroed`.
(define (compiler-backend-fuse-alloc-zero-blocks
  [program-index : be_state.CompilerBackendProgramIndex]
  [blocks : compiler_ir_types.CompilerIrBlockList]) : compiler_ir_types.CompilerIrBlockList
  (match blocks
    [(Array seq)
      (let
        [block-count : i64 (compiler_ir_types.compiler-ir-block-seq-count seq)]
        [fused-counts : (__tl_dyn-array i64) (__tl_make-array i64 block-count)]
        [any-fused : bool false]
        (for [b (iterator.range 0 block-count)]
          (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
            [(Block _ instrs)
              (let
                [n : i64 instrs.len]
                [fused : i64 0]
                (for [j (iterator.range 1 n)]
                  (when
                    (compiler-backend-alloc-zero-pair?
                      (compiler_ir_types.compiler-ir-instr-seq-borrow
                        instrs
                        (- j 1))
                      (compiler_ir_types.compiler-ir-instr-seq-borrow instrs j))
                    (+= fused 1)))
                (set! (array-ref fused-counts b) fused)
                (when (> fused 0) (set! any-fused true)))]))
        (if (not any-fused)
          (Array seq)
          (begin
            (for [b (iterator.range 0 block-count)]
              (let
                [fused : i64 (array-ref fused-counts b)]
                (when
                  (> fused 0)
                  (match (compiler_ir_types.compiler-ir-block-seq-take!
                    (&mut seq)
                    b)
                    [(Block label instrs)
                      (let
                        [n : i64 instrs.len]
                        [out : (__tl_dyn-array
                          compiler_ir_types.CompilerIrInstr)
                          (__tl_make-array
                            compiler_ir_types.CompilerIrInstr
                            (- n fused))]
                        [at : i64 0]
                        [j : i64 0]
                        (while (< j n)
                          (let
                            [fuse-pair? : bool
                              (and
                                (< (+ j 1) n)
                                (compiler-backend-alloc-zero-pair?
                                  (compiler_ir_types.compiler-ir-instr-seq-borrow
                                    instrs
                                    j)
                                  (compiler_ir_types.compiler-ir-instr-seq-borrow
                                    instrs
                                    (+ j 1))))]
                            (if fuse-pair?
                              (begin
                                (match (compiler_ir_types.compiler-ir-instr-seq-borrow
                                  instrs
                                  j)
                                  [(Call dst _ (One size) _)
                                    (set!
                                      (array-ref out at)
                                      (Call
                                        dst
                                        (if (az-elidable?
                                          program-index
                                          (& instrs)
                                          dst
                                          size
                                          (+ j 2)
                                          n)
                                          cbi.compiler-builtin-id-tl-alloc
                                          cbi.compiler-builtin-id-tl-alloc-zeroed)
                                        (One size)
                                        (compiler_ir_types.CompilerIrType 9)))]
                                  [_ unit])
                                (set! j (+ j 2)))
                              (begin
                                (set!
                                  (array-ref out at)
                                  (compiler_ir_types.compiler-ir-instr-seq-take!
                                    (&mut instrs)
                                    j))
                                (set! j (+ j 1)))))
                          (set! at (+ at 1)))
                        (set!
                          (array-ref seq.slots b)
                          (Block
                            label
                            (compiler_ir_types.CompilerIrInstrSeq out at))))]))))
            (Array seq))))]))

;; --- hidden-result reuse ----------------------------------------------------
;; A hidden-result call returns the slot pointer it was passed: an internal
;; leading return-storage callee returns its hidden argument as `u64` on every
;; path (a C callee returns it in the same register by its ABI). After the
;; call, its result and the slot pointer name one address. Lowering reads the
;; result through the slot pointer, which slot forwarding and scalarization key
;; on; left that way at emission, the slot pointer stays live across the call
;; and takes a callee-saved register, while the result already sits in the
;; return register. So, before the register plan, later reads of a slot
;; pointer that exactly one call fills read that call's result instead, and
;; the slot pointer ends at the call. A call fills its marked Sret argument, or
;; the hidden argument of a direct callee the program index declares internal
;; leading. The slot pointer must have one definition, earlier in the call's
;; own block, and the result no other: that block then dominates every other
;; use, and every path to such a use runs the call after the definition. A
;; parameter is defined on entry, so one reassignment is a second definition.
;; Only reads after the call in walk order are renamed; phi inputs keep the
;; slot pointer.
;;
;; A site is `block * compiler-backend-sret-reuse-block-stride + index`; the
;; per-var tables hold `site + 1` for one definition (or fill), 0 for none and
;; -1 for more than one.
(define compiler-backend-sret-reuse-block-stride : i64
  4294967296)

(define (compiler-backend-sret-reuse-value-var
  [value : (& value compiler_ir_types.CompilerIrValue)]) : i64
  (match value
    [(Var id) id]
    [_ -1]))

;; The var at `index` of `args`, or -1.
(define (compiler-backend-sret-reuse-arg-var
  [args : (& args compiler_ir_types.CompilerIrCallArgs)]
  [index : i64]) : i64
  (match args
    [(One value)
      (if (= index 0)
        (compiler-backend-sret-reuse-value-var value)
        -1)]
    [(Two pair)
      (cond
        [(= index 0) (compiler-backend-sret-reuse-value-var (& pair.first))]
        [(= index 1) (compiler-backend-sret-reuse-value-var (& pair.second))]
        [else -1])]
    [(or (Array _) (Sret _))
      (match (compiler_ir_types.compiler-ir-call-args-slice args)
        [(Some values)
          (if (and (>= index 0) (< index (array-length values)))
            (compiler-backend-sret-reuse-value-var (& (array-ref values index)))
            -1)]
        [(None) -1])]
    [_ -1]))

;; The slot var a hidden-result call fills, or -1.
(define (compiler-backend-sret-reuse-call-slot
  [program-index : be_state.CompilerBackendProgramIndex]
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : i64
  (match instr
    [(Call dst callee args _)
      (cond
        [(< dst 0) -1]
        [else
          (match args
            [(Sret sret) (compiler-backend-sret-reuse-arg-var args sret.index)]
            [_
              (compiler-backend-sret-reuse-arg-var
                args
                (be_operand.compiler-backend-index-function-leading-sret
                  program-index
                  callee))])])]
    [(CallIndirect payload)
      (if (< payload.dst 0)
        -1
        (match (& payload.args)
          [(Sret sret)
            (compiler-backend-sret-reuse-arg-var (& payload.args) sret.index)]
          [_ -1]))]
    [_ -1]))

(define (compiler-backend-sret-reuse-note!
  [table : (&mut table (__tl_dyn-array i64))]
  [var : i64]
  [site : i64]) : unit
  (when
    (and (>= var 0) (< var (array-length table)))
    (set!
      (array-ref table var)
      (if (= (array-ref table var) 0)
        (+ site 1)
        -1))))

;; `old`'s first `len` entries in an array with room for one more.
(define (compiler-backend-sret-reuse-grown
  [old : (__tl_dyn-array i64)]
  [len : i64]) : (__tl_dyn-array i64)
  (if (< len (array-length old))
    old
    (let
      [grown : (__tl_dyn-array i64) (__tl_make-array i64 (+ (* len 2) 8))]
      (for [k (iterator.range 0 len)]
        (set! (array-ref grown k) (array-ref old k)))
      grown)))

;; One function's admitted hidden-result calls in walk order (the slot each
;; fills, its result and its site), and by var the `site + 1` of an admitted
;; slot's call, else 0.
(defstruct CompilerBackendSretReuseCalls
  (slot (__tl_dyn-array i64))
  (dst (__tl_dyn-array i64))
  (site (__tl_dyn-array i64))
  (count i64)
  (fills (__tl_dyn-array i64)))

;; Whether `var` is one of `params`.
(define (compiler-backend-sret-reuse-param?
  [params : (& params compiler_ir_types.CompilerIrParamSeq)]
  [var : i64]) : bool
  (let
    [found : bool false]
    (for [k (iterator.range 0 params.len)]
      (match (compiler_ir_types.compiler-ir-param-seq-borrow params k)
        [(Param _ _ id) (when (= id var) (set! found true))]))
    found))

;; At -Os, keep a local slot address when another call precedes its
;; first use. A spilled AddrOf can be formed again at the use, whereas
;; keeping the returned pointer across that call can cost a spill and
;; reload. Count the next call's arguments before its clobbers. Stopping
;; there also keeps the scans from successive fills disjoint.
(define (compiler-backend-sret-delayed-local?
  [seq : (& seq compiler_ir_types.CompilerIrBlockSeq)]
  [def : i64]
  [at : i64]
  [slot : i64]) : bool
  (let
    [stride : i64 compiler-backend-sret-reuse-block-stride]
    (match (compiler_ir_types.compiler-ir-block-seq-borrow seq (/ at stride))
      [(Block _ instrs)
        (match (compiler_ir_types.compiler-ir-instr-seq-borrow
          instrs
          (% def stride))
          [(or (AddrOf _ _ _ _) (Lend _ _ _))
            (for [j (iterator.range (+ (% at stride) 1) instrs.len)]
              (let
                [instr
                  (compiler_ir_types.compiler-ir-instr-seq-borrow instrs j)]
                [count : i64
                  (compiler_liveness.compiler-live-instr-use-ids-nophi! instr)]
                [ids : (__tl_dyn-array i64)
                  (compiler_liveness.compiler-live-instr-ids)]
                (when
                  (or
                    (< count 0)
                    (any? [k (iterator.range 0 count)]
                      (= (array-ref ids k) slot)))
                  (return false))
                (when
                  (compiler_regalloc.compiler-reg-call-instr? instr)
                  (return true))))]
          [_ unit])])
    false))

;; One walk records definitions and fills; then the calls that admit their
;; slot. A parameter's entry value reaches every block, so no instruction is
;; its one definition and it is never admitted.
(define (compiler-backend-sret-reuse-admit
  [program-index : be_state.CompilerBackendProgramIndex]
  [params : (& params compiler_ir_types.CompilerIrParamSeq)]
  [vars : i64]
  [seq : (& seq compiler_ir_types.CompilerIrBlockSeq)]) : CompilerBackendSretReuseCalls
  (let
    [defs : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    [fills : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
    [slot : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [dst : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [site : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [seen : i64 0]
    [admitted : i64 0]
    [size? : bool
      (be_state.compiler-backend-state-optimize-for-size?
        program-index.backend-state)]
    (for [b
      (iterator.range 0 (compiler_ir_types.compiler-ir-block-seq-count seq))]
      (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
        [(Block _ instrs)
          (let
            [base : i64 (* b compiler-backend-sret-reuse-block-stride)]
            (for [j (iterator.range 0 instrs.len)]
              (let
                [instr : (& instrs compiler_ir_types.CompilerIrInstr)
                  (compiler_ir_types.compiler-ir-instr-seq-borrow instrs j)]
                [at : i64 (+ base j)]
                [def : i64 (compiler_ir_types.compiler-ir-instr-dst instr)]
                (when
                  (and (>= def 0) (< def vars))
                  (set!
                    (array-ref defs def)
                    (if (= (array-ref defs def) 0)
                      (+ at 1)
                      -1)))
                (match instr
                  [(or (Call _ _ _ _) (CallIndirect _))
                    (let
                      [filled : i64
                        (compiler-backend-sret-reuse-call-slot
                          program-index
                          instr)]
                      (when
                        (and (>= filled 0) (< filled vars))
                        (compiler-backend-sret-reuse-note!
                          (&mut fills)
                          filled
                          at)
                        (set!
                          slot
                          (compiler-backend-sret-reuse-grown slot seen))
                        (set! dst (compiler-backend-sret-reuse-grown dst seen))
                        (set!
                          site
                          (compiler-backend-sret-reuse-grown site seen))
                        (set! (array-ref slot seen) filled)
                        (set! (array-ref dst seen) def)
                        (set! (array-ref site seen) at)
                        (+= seen 1)))]
                  [_ unit]))))]))
    (for [k (iterator.range 0 seen)]
      (let
        [s : i64 (array-ref slot k)]
        [r : i64 (array-ref dst k)]
        [at : i64 (array-ref site k)]
        [def : i64 (- (array-ref defs s) 1)]
        (if (and
          (< r vars)
          (= (array-ref fills s) (+ at 1))
          (= (array-ref defs r) (+ at 1))
          (>= def 0)
          (=
            (/ def compiler-backend-sret-reuse-block-stride)
            (/ at compiler-backend-sret-reuse-block-stride))
          (< def at)
          (not (compiler-backend-sret-reuse-param? params s))
          (not (and size? (compiler-backend-sret-delayed-local? seq def at s))))
          (begin
            (set! (array-ref slot admitted) s)
            (set! (array-ref dst admitted) r)
            (set! (array-ref site admitted) at)
            (+= admitted 1))
          ;; Only admitted slots keep a fill: a refused slot that one call
          ;; fills has no other call filling it.
          (when (> (array-ref fills s) 0) (set! (array-ref fills s) 0)))))
    (CompilerBackendSretReuseCalls slot dst site admitted fills)))

;; Whether every admitted slot `instr` reads (outside phi inputs) was filled
;; earlier in walk order than `at`, and it reads one. A read before its call
;; keeps the whole instruction unrenamed.
(define (compiler-backend-sret-reuse-renames?
  [fills : (& fills (__tl_dyn-array i64))]
  [at : i64]
  [instr : (& instr compiler_ir_types.CompilerIrInstr)]) : bool
  (let
    [ids : (__tl_dyn-array i64) (compiler_liveness.compiler-live-instr-ids)]
    [count : i64 (compiler_liveness.compiler-live-instr-use-ids-nophi! instr)]
    [after : bool false]
    [before : bool false]
    (for [k (iterator.range 0 count)]
      (let
        [v : i64 (array-ref ids k)]
        (when
          (and (>= v 0) (< v (array-length fills)) (> (array-ref fills v) 0))
          (if (<= (array-ref fills v) at)
            (set! after true)
            (set! before true)))))
    (and after (not before))))

;; Entry: the blocks with every admitted slot pointer read after its call
;; renamed, or the input list when none is.
(define (compiler-backend-sret-reuse-blocks
  [program-index : be_state.CompilerBackendProgramIndex]
  [params : (& params compiler_ir_types.CompilerIrParamSeq)]
  [vars : i64]
  [blocks : compiler_ir_types.CompilerIrBlockList]) : compiler_ir_types.CompilerIrBlockList
  (match blocks
    [(Array seq)
      (if (<= vars 0)
        (Array seq)
        (let
          [calls : CompilerBackendSretReuseCalls
            (compiler-backend-sret-reuse-admit
              program-index
              params
              vars
              (& seq))]
          (if (= calls.count 0)
            (Array seq)
            (let
              [block-count : i64
                (compiler_ir_types.compiler-ir-block-seq-count (& seq))]
              [map : (__tl_dyn-array i64) (__tl_make-array i64 vars)]
              [_unmapped : unit
                (for [v (iterator.range 0 vars)]
                  (set! (array-ref map v) -1))]
              [_mapped : unit
                (for [k (iterator.range 0 calls.count)]
                  (set!
                    (array-ref map (array-ref calls.slot k))
                    (array-ref calls.dst k)))]
              [rename : compiler_optimize.OptOperandRewrite
                (compiler_optimize.OptOperandRewrite.Rename map)]
              [rw : compiler_ir_types.CompilerIrInstrRewrite
                (compiler_ir_types.compiler-ir-instr-rewrite-new)]
              [start : i64 (array-ref calls.site 0)]
              [start-block : i64
                (/ start compiler-backend-sret-reuse-block-stride)]
              (for [b (iterator.range start-block block-count)]
                (match (compiler_ir_types.compiler-ir-block-seq-take!
                  (&mut seq)
                  b)
                  [(Block label instrs)
                    (let
                      [base : i64
                        (* b compiler-backend-sret-reuse-block-stride)]
                      [n : i64 instrs.len]
                      [start-j : i64
                        (if (= b start-block)
                          (+ (- start base) 1)
                          0)]
                      [changed? : bool false]
                      (for [j (iterator.range start-j n)]
                        (when
                          (compiler-backend-sret-reuse-renames?
                            (& calls.fills)
                            (+ base j)
                            (compiler_ir_types.compiler-ir-instr-seq-borrow
                              instrs
                              j))
                          (set! changed? true)))
                      (if (not changed?)
                        (set! (array-ref seq.slots b) (Block label instrs))
                        (let
                          [out : (__tl_dyn-array
                            compiler_ir_types.CompilerIrInstr)
                            (__tl_make-array
                              compiler_ir_types.CompilerIrInstr
                              n)]
                          (for [j (iterator.range 0 n)]
                            (let
                              [instr
                                (compiler_ir_types.compiler-ir-instr-seq-take!
                                  (&mut instrs)
                                  j)]
                              (set!
                                (array-ref out j)
                                (if (and
                                  (>= j start-j)
                                  (compiler-backend-sret-reuse-renames?
                                    (& calls.fills)
                                    (+ base j)
                                    (& instr)))
                                  (compiler_optimize.opt-rewrite-operands
                                    (&mut rw)
                                    (& rename)
                                    instr)
                                  instr))))
                          (set!
                            (array-ref seq.slots b)
                            (Block
                              label
                              (compiler_ir_types.CompilerIrInstrSeq out n))))))]))
              (Array seq)))))]))

(define (compiler-backend-shift-count-width
  [type-segment-bases : i64]
  [ty : (& compiler_ast_types.AstType)]) : i64
  (* (be_operand.compiler-backend-type-size type-segment-bases ty) 8))

(define (compiler-backend-shift-count-valid-typed?
  [type-segment-bases : i64]
  [count : i64]
  [count-ty : compiler_ast_types.AstType]
  [lhs-ty : (& compiler_ast_types.AstType)]) : bool
  (if (be_facts.compiler-backend-type-signed? type-segment-bases count-ty)
    (and
      (>= count 0)
      (< count (compiler-backend-shift-count-width type-segment-bases lhs-ty)))
    (match count-ty
      [(U64)
        (<
          (cast count : u64)
          (cast
            (compiler-backend-shift-count-width type-segment-bases lhs-ty)
            : u64))]
      [_
        (and
          (>= count 0)
          (<
            count
            (compiler-backend-shift-count-width type-segment-bases lhs-ty)))])))

;; Shift counts proven in range. `(shr x (bit-and n 63))` is the idiom for a
;; bit position, and its count can only be 0..63: a `bit_and` with a literal
;; `c >= 0` keeps no bit `c` lacks, so the result lies in [0, c]. A shift whose
;; count var is that bounded, below the shifted width, can neither abort, so its
;; guard is unreachable.
;;
;; The table is read off the blocks being EMITTED (after coloring, where one var
;; id may name several values), per var id: the largest `c` over its
;; definitions, plus one, when EVERY definition is such a `bit_and`; -1 when any
;; is not, when a parameter binds it, or when an `addr_of` takes its address (a
;; store through the address redefines it with no instruction naming it); 0 when
;; nothing defines it.
(define (compiler-backend-bit-and-literal-bound
  [lhs : (& compiler_ir_types.CompilerIrValue)]
  [rhs : (& compiler_ir_types.CompilerIrValue)]) : i64
  (match rhs
    [(I64 c) c]
    [_
      (match lhs
        [(I64 c) c]
        [_ -1])]))

(define (compiler-backend-shift-count-bounds-note!
  [bounds : (&mut bounds (__tl_dyn-array i64))]
  [var : i64]
  [bound : i64]) : unit
  (if (or (< var 0) (>= var (array-length bounds)))
    unit
    (let
      [current : i64 (array-ref bounds var)]
      (cond
        [(< current 0) unit]
        [(or (< bound 0) (>= bound 2147483647))
          (set! (array-ref bounds var) -1)]
        [(> (+ bound 1) current) (set! (array-ref bounds var) (+ bound 1))]
        [else unit]))))

(define (compiler-backend-shift-count-bounds-instr-seq!
  [bounds : (&mut bounds (__tl_dyn-array i64))]
  [cast-defined : (&mut cast-defined (__tl_dyn-array i64))]
  [instrs : (& compiler_ir_types.CompilerIrInstrSeq)]) : unit
  (for [index (iterator.range 0 instrs.len)]
    (let
      [instr (compiler_ir_types.compiler-ir-instr-seq-borrow instrs index)]
      (match instr
        [(BinOp dst (BitAnd) lhs rhs _)
          (compiler-backend-shift-count-bounds-note!
            bounds
            dst
            (compiler-backend-bit-and-literal-bound lhs rhs))]
        [(AddrOf dst src _storage-words _)
          (compiler-backend-shift-count-bounds-note! bounds dst -1)
          (compiler-backend-shift-count-bounds-note! bounds src -1)]
        [_
          (let
            [dst : i64 (compiler_ir_types.compiler-ir-instr-dst instr)]
            ;; A same-width cast takes its source's bound once every block is
            ;; seen (compiler-backend-shift-count-bounds-casts!).
            (if (and
              (>= (compiler-backend-same-width-int-cast-src instr) 0)
              (>= dst 0)
              (< dst (array-length cast-defined)))
              (set! (array-ref cast-defined dst) 1)
              (compiler-backend-shift-count-bounds-note! bounds dst -1)))]))))

;; The source var of a cast between integer types of one width (64 or 32 bits),
;; or -1. The cast changes no bit of the value, so a bound on its source bounds
;; it too, and a shift masking its count masks either one the same way.
(define (compiler-backend-same-width-int-cast-src
  [instr : (& compiler_ir_types.CompilerIrInstr)]) : i64
  (match instr
    [(Cast _ (Var src) from-ty to-ty)
      (let
        [width : i64
          (compiler-backend-shift-count-mask-width
            (& (compiler_ir_types.ir-type-unpack from-ty)))]
        (if (and
          (> width 0)
          (=
            width
            (compiler-backend-shift-count-mask-width
              (& (compiler_ir_types.ir-type-unpack to-ty)))))
          src
          -1))]
    [_ -1]))

;; Each same-width cast's destination takes its source's bound. A source that a
;; cast itself defines may not have its final bound yet, so it gives none.
(define (compiler-backend-shift-count-bounds-casts!
  [bounds : (&mut bounds (__tl_dyn-array i64))]
  [cast-defined : (& cast-defined (__tl_dyn-array i64))]
  [instrs : (& compiler_ir_types.CompilerIrInstrSeq)]) : unit
  (for [index (iterator.range 0 instrs.len)]
    (let
      [instr (compiler_ir_types.compiler-ir-instr-seq-borrow instrs index)]
      [src : i64 (compiler-backend-same-width-int-cast-src instr)]
      (when
        (>= src 0)
        (compiler-backend-shift-count-bounds-note!
          bounds
          (compiler_ir_types.compiler-ir-instr-dst instr)
          (if (and
            (< src (array-length bounds))
            (= (array-ref cast-defined src) 0)
            (> (array-ref bounds src) 0))
            (- (array-ref bounds src) 1)
            -1))))))

(define (compiler-backend-shift-count-bounds
  [vars : i64]
  [params : (& compiler_ir_types.CompilerIrParamSeq)]
  [blocks : (& compiler_ir_types.CompilerIrBlockList)]) : (__tl_dyn-array i64)
  (let
    [bounds : (__tl_dyn-array i64)
      (__tl_make-array
        i64
        (if (< vars 0)
          0
          vars))]
    [cast-defined : (__tl_dyn-array i64)
      (__tl_make-array i64 (array-length bounds))]
    (for [position (iterator.range 0 params.len)]
      (match (compiler_ir_types.compiler-ir-param-seq-borrow params position)
        [(Param _ _ id)
          (compiler-backend-shift-count-bounds-note! (&mut bounds) id -1)]))
    (match blocks
      [(Array seq)
        (for [b (iterator.range 0 seq.len)]
          (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
            [(Block _ instrs)
              (compiler-backend-shift-count-bounds-instr-seq!
                (&mut bounds)
                (&mut cast-defined)
                instrs)]))
        (for [b (iterator.range 0 seq.len)]
          (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
            [(Block _ instrs)
              (compiler-backend-shift-count-bounds-casts!
                (&mut bounds)
                (& cast-defined)
                instrs)]))])
    bounds))

;; x86 masks a 32-bit shift's `%cl` count by 31 and a 64-bit one's by 63, so a
;; count defined as `bit_and c, 31` (`63`) and read ONLY by shifts of that width
;; computes the same result from `c` itself: the `and` emits as a move. An 8- or
;; 16-bit shift also masks by 31, not by its width minus one, so its `and` stays.
;; The table keeps the count's bound (compiler-backend-shift-count-bounds), so
;; the shift guard stays elided. Per var id over the emitted blocks: 1 when its
;; single definition is that `bit_and` over a var (not one a load or gep just
;; before defines, which the fusion cluster may leave without a home) and every
;; use counted in `use-counts` is such a shift count, or its one use is a
;; same-width cast (compiler-backend-same-width-int-cast-src) defined only there
;; whose every use is such a shift count; 0 otherwise.
(define (compiler-backend-shift-count-mask-width
  [ty : (& ty compiler_ast_types.AstType)]) : i64
  (match ty
    [(or (I64) (U64)) 64]
    [(or (I32) (U32)) 32]
    [_ 0]))

(define (compiler-backend-shift-count-mask-free
  [vars : i64]
  [blocks : (& blocks compiler_ir_types.CompilerIrBlockList)]
  [use-counts : (& use-counts (__tl_dyn-array i64))]) : (__tl_dyn-array i64)
  (let
    [n : i64
      (if (< vars 0)
        0
        vars)]
    [defs : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [masks : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [reads : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    ;; Per var, one plus the source of its same-width cast definition (0 for
    ;; none), and one plus the destination of a cast reading it.
    [cast-src : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [cast-of : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [seq (compiler_liveness.compiler-live-ir-block-list-to-seq blocks)]
    ;; Pass 0 records definitions, pass 1 the shift reads: block order need
    ;; not put a definition first.
    (for [pass (iterator.range 0 2)]
      (for [b
        (iterator.range 0 (compiler_ir_types.compiler-ir-block-seq-count seq))]
        (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
          [(Block _ instrs)
            (for [index
              (iterator.range
                0
                (compiler_ir_types.compiler-ir-instr-seq-count instrs))]
              (let
                [instr
                  (compiler_ir_types.compiler-ir-instr-seq-borrow instrs index)]
                [dst : i64 (compiler_ir_types.compiler-ir-instr-dst instr)]
                (if (= pass 0)
                  (begin
                    (when
                      (and (>= dst 0) (< dst n))
                      (set! (array-ref defs dst) (+ (array-ref defs dst) 1)))
                    (match instr
                      [(BinOp d (BitAnd) (Var src) (I64 m) _)
                        (when
                          (and
                            (>= d 0)
                            (< d n)
                            (or (= m 31) (= m 63))
                            ;; A load or gep right before may be pinned to fold
                            ;; into the `and` (no home of its own); keep it.
                            (not
                              (and
                                (> index 0)
                                (match (compiler_ir_types.compiler-ir-instr-seq-borrow
                                  instrs
                                  (- index 1))
                                  [(or (Load prev _ _) (Gep prev _ _ _))
                                    (= prev src)]
                                  [_ false]))))
                          (set! (array-ref masks d) (+ m 1)))]
                      [_
                        (let
                          [src : i64
                            (compiler-backend-same-width-int-cast-src instr)]
                          (when
                            (and (>= src 0) (< src n) (>= dst 0) (< dst n))
                            (set! (array-ref cast-src dst) (+ src 1))
                            (set! (array-ref cast-of src) (+ dst 1))))]))
                  (match instr
                    [(BinOp _ op _ (Var count) ty)
                      (when
                        (and
                          (compiler-backend-binop-shift-op? op)
                          (>= count 0)
                          (< count n))
                        ;; A width mismatch poisons the count for good. A cast
                        ;; count carries its source's mask.
                        (if (=
                          (if (> (array-ref cast-src count) 0)
                            (array-ref masks (- (array-ref cast-src count) 1))
                            (array-ref masks count))
                          (compiler-backend-shift-count-mask-width
                            (& (compiler_ir_types.ir-type-unpack ty))))
                          (set!
                            (array-ref reads count)
                            (+ (array-ref reads count) 1))
                          (set! (array-ref reads count) -1099511627776)))]
                    [_ unit]))))])))
    (for [v (iterator.range 0 n)]
      (when
        (and
          (= (array-ref defs v) 1)
          (> (array-ref masks v) 0)
          (< v (array-length use-counts))
          (or
            (and
              (> (array-ref reads v) 0)
              (= (array-ref use-counts v) (array-ref reads v)))
            (let
              [c : i64 (- (array-ref cast-of v) 1)]
              (and
                (>= c 0)
                (< c (array-length use-counts))
                (= (array-ref use-counts v) 1)
                (= (array-ref defs c) 1)
                (= (array-ref cast-src c) (+ v 1))
                (> (array-ref reads c) 0)
                (= (array-ref use-counts c) (array-ref reads c))))))
        (set! (array-ref out v) 1)))
    out))

(define (compiler-backend-binop-shift-op?
  [op : (& op compiler_ir_types.CompilerIrBinOp)]) : bool
  (match op
    [(Rotr) true]
    [_ (compiler_ir_types.compiler-ir-binop-shift? op)]))

;; The success label of a check that bounds_dom moved ahead of earlier ones says
;; how many checks its record holds. This finds a lost entry, not a wrong one: a
;; record with the entries out of order or with a wrong distance would pass.
(define (compiler-backend-bounds-record-whole? [label : i64] [earlier : i64]) : bool
  (= earlier (compiler_ir_types.compiler-ir-widened-label-count label)))

;; Without its whole record the abort could name the wrong access.
(define (compiler-backend-check-bounds-record! [label : i64] [earlier : i64]) : unit
  (unless
    (compiler-backend-bounds-record-whole? label earlier)
    (io.panic
      "internal compiler error: a widened bounds check lost part of its record")))

;; The shift count for a power-of-two scale > 1, or None. Scales are small
;; positive type sizes, so the scan is bounded.
(define (compiler-backend-power-of-two-shift [scale : i64]) : option_i64.Option
  (let
    [count : i64 0]
    [value : i64 scale]
    (while (and (> value 1) (= (% value 2) 0))
      (set! value (/ value 2))
      (+= count 1))
    (if (and (= value 1) (> count 0))
      (Some count)
      (None))))