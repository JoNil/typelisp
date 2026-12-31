;; compiler_liveness_tests.tl - Liveness fixture builders and self-test checks
;; split from production compiler_liveness.tl.
;;
;; Main-less companion imported by src/tests/compiler_liveness_smoke.tl: it
;; holds the CompilerLiveI64Set/scratch -ok? checks, the IR function fixtures,
;; the analyzer -ok? assertions, and the compiler-live-self-test entry. The
;; production module keeps only the analyzer itself.
(import stdlib.iterator)
(import compiler_liveness as live)
(import compiler_dirty_arena_test_support as dirty_support)
(import compiler_ir_types as ir)
(import compiler_ir_text as irt)
(import compiler_ast_types as ast)
(import stdlib.io)
(cfg test (import stdlib.test))

(define (compiler-live-set5 [a : i64] [b : i64] [c : i64] [d : i64] [e : i64]) : live.CompilerLiveI64Set
  (let
    [words : (__tl_dyn-array i64)
      (live.compiler-live-set-builder
        (live.compiler-live-set-max
          (live.compiler-live-set-max (live.compiler-live-set-max a b) c)
          (live.compiler-live-set-max d e)))]
    (live.compiler-live-set-builder-insert! (&mut words) a)
    (live.compiler-live-set-builder-insert! (&mut words) b)
    (live.compiler-live-set-builder-insert! (&mut words) c)
    (live.compiler-live-set-builder-insert! (&mut words) d)
    (live.compiler-live-set-builder-insert! (&mut words) e)
    (live.CompilerLiveI64Set words)))

(define (compiler-live-set6
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [f : i64]) : live.CompilerLiveI64Set
  (let
    [words : (__tl_dyn-array i64)
      (live.compiler-live-set-builder
        (live.compiler-live-set-max
          (live.compiler-live-set-max (live.compiler-live-set-max a b) c)
          (live.compiler-live-set-max (live.compiler-live-set-max d e) f)))]
    (live.compiler-live-set-builder-insert! (&mut words) a)
    (live.compiler-live-set-builder-insert! (&mut words) b)
    (live.compiler-live-set-builder-insert! (&mut words) c)
    (live.compiler-live-set-builder-insert! (&mut words) d)
    (live.compiler-live-set-builder-insert! (&mut words) e)
    (live.compiler-live-set-builder-insert! (&mut words) f)
    (live.CompilerLiveI64Set words)))

(define (compiler-live-set7
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [f : i64]
  [g : i64]) : live.CompilerLiveI64Set
  (let
    [words : (__tl_dyn-array i64)
      (live.compiler-live-set-builder
        (live.compiler-live-set-max
          (live.compiler-live-set-max
            (live.compiler-live-set-max (live.compiler-live-set-max a b) c)
            (live.compiler-live-set-max d e))
          (live.compiler-live-set-max f g)))]
    (live.compiler-live-set-builder-insert! (&mut words) a)
    (live.compiler-live-set-builder-insert! (&mut words) b)
    (live.compiler-live-set-builder-insert! (&mut words) c)
    (live.compiler-live-set-builder-insert! (&mut words) d)
    (live.compiler-live-set-builder-insert! (&mut words) e)
    (live.compiler-live-set-builder-insert! (&mut words) f)
    (live.compiler-live-set-builder-insert! (&mut words) g)
    (live.CompilerLiveI64Set words)))

(define (compiler-live-set-ops-ok?) : bool
  (let
    [empty : live.CompilerLiveI64Set (live.compiler-live-set-empty)]
    [with-negative : live.CompilerLiveI64Set
      (live.compiler-live-set-insert
        (live.clone-compiler-live-i64-set (& empty))
        -4)]
    [a : live.CompilerLiveI64Set (compiler-live-set4 0 31 32 66)]
    [b : live.CompilerLiveI64Set (compiler-live-set4 66 32 31 0)]
    [removed : live.CompilerLiveI64Set
      (compiler-live-set-remove (live.clone-compiler-live-i64-set (& a)) 31)]
    [unioned : live.CompilerLiveI64Set
      (live.compiler-live-set-union
        (live.clone-compiler-live-i64-set (& removed))
        (compiler-live-set2 31 65))]
    [minus : live.CompilerLiveI64Set
      (live.compiler-live-set-minus
        (live.clone-compiler-live-i64-set (& unioned))
        (compiler-live-set2 0 65))]
    [trimmed : live.CompilerLiveI64Set
      (compiler-live-set-remove
        (compiler-live-set-remove (live.clone-compiler-live-i64-set (& a)) 66)
        32)]
    [deduplicated : live.CompilerLiveI64Set (compiler-live-set4 -1 31 31 66)]
    [high-bits : live.CompilerLiveI64Set (compiler-live-set4 0 63 64 127)]
    [ok : bool true]
    (set! ok (and ok (live.compiler-live-set-eq? empty with-negative)))
    (set! ok (and ok (= (live.compiler-live-set-count a) 4)))
    (set! ok (and ok (= (live.compiler-live-set-count high-bits) 4)))
    (set! ok (and ok (= (live.compiler-live-set-word-count high-bits) 2)))
    (set! ok (and ok (live.compiler-live-set-contains? high-bits 63)))
    (set! ok (and ok (live.compiler-live-set-contains? high-bits 64)))
    (set! ok (and ok (live.compiler-live-set-contains? high-bits 127)))
    (set! ok (and ok (not (live.compiler-live-set-contains? high-bits 62))))
    (set! ok (and ok (not (live.compiler-live-set-contains? high-bits 128))))
    (set! ok (and ok (live.compiler-live-set-contains? a 0)))
    (set! ok (and ok (live.compiler-live-set-contains? a 31)))
    (set! ok (and ok (live.compiler-live-set-contains? a 32)))
    (set! ok (and ok (live.compiler-live-set-contains? a 66)))
    (set! ok (and ok (not (live.compiler-live-set-contains? a -1))))
    (set! ok (and ok (not (live.compiler-live-set-contains? a 33))))
    (set!
      ok
      (and
        ok
        (live.compiler-live-set-eq?
          (live.clone-compiler-live-i64-set (& a))
          (live.clone-compiler-live-i64-set (& b)))))
    (set!
      ok
      (and ok (= (compiler-live-set-score a) (compiler-live-set-score b))))
    (set! ok (and ok (= (live.compiler-live-set-count removed) 3)))
    (set! ok (and ok (not (live.compiler-live-set-contains? removed 31))))
    (set! ok (and ok (= (live.compiler-live-set-count unioned) 5)))
    (set!
      ok
      (and ok (live.compiler-live-set-eq? minus (compiler-live-set3 31 32 66))))
    (set! ok (and ok (= (live.compiler-live-set-count trimmed) 2)))
    (set! ok (and ok (= (live.compiler-live-set-word-count trimmed) 1)))
    (set!
      ok
      (and
        ok
        (live.compiler-live-set-eq? deduplicated (compiler-live-set2 31 66))))
    ok))

(define (compiler-live-scratch-eq-set?
  [words : (__tl_dyn-array i64)]
  [active-count : i64]
  [set : live.CompilerLiveI64Set]) : bool
  (live.compiler-live-scratch-eq-set-from?
    (unsafe
      (__tl_array-data words))
    active-count
    (& set)
    0))

(define (compiler-live-scratch-ops-ok?) : bool
  (let
    [words : (__tl_dyn-array i64) (__tl_make-array i64 6)]
    [copied : live.CompilerLiveI64Set (compiler-live-set3 1 64 130)]
    [copy-count : i64 (live.compiler-live-scratch-copy-set! (& words) copied)]
    [copy-ok : bool
      (and
        (= copy-count (live.compiler-live-var-word-count 131))
        (compiler-live-scratch-eq-set?
          (compiler-live-test-words-copy (& words))
          copy-count
          (compiler-live-set3 1 64 130)))]
    [grown : live.CompilerLiveI64Set (compiler-live-set5 1 64 65 130 191)]
    [grown-count : i64 (live.compiler-live-scratch-copy-set! (& words) grown)]
    [grown-ok : bool
      (and
        (= grown-count (live.compiler-live-var-word-count 192))
        (compiler-live-scratch-eq-set?
          (compiler-live-test-words-copy (& words))
          grown-count
          (compiler-live-set5 1 64 65 130 191)))]
    [step-uses : live.CompilerLiveI64Set (live.compiler-live-set1 0)]
    [step-defs : live.CompilerLiveI64Set (compiler-live-set2 1 130)]
    [step-count : i64
      (live.compiler-live-scratch-step!
        (& words)
        grown-count
        step-uses
        step-defs)]
    [step-ok : bool
      (and
        (= step-count (live.compiler-live-var-word-count 192))
        (compiler-live-scratch-eq-set?
          (compiler-live-test-words-copy (& words))
          step-count
          (compiler-live-set4 0 64 65 191))
        (live.compiler-live-set-eq?
          (live.compiler-live-scratch-freeze-range (& words) 0 step-count)
          (compiler-live-set4 0 64 65 191)))]
    [short : live.CompilerLiveI64Set (live.compiler-live-set1 7)]
    [short-count : i64 (live.compiler-live-scratch-copy-set! (& words) short)]
    [short-ok : bool
      (and
        (= short-count 1)
        (compiler-live-scratch-eq-set?
          (compiler-live-test-words-copy (& words))
          short-count
          (live.compiler-live-set1 7))
        (= (live.compiler-live-set-trim-length words 6) 1))]
    [_cleared : unit (live.compiler-live-scratch-clear! (& words))]
    (and
      copy-ok
      grown-ok
      step-ok
      short-ok
      (= (live.compiler-live-set-trim-length words 6) 0))))

;; Differential proof for the direct-id API: the ids an instruction hands over
;; must describe exactly the sets the bitset decode builds. Every id-driven
;; consumer rests on this, so it is checked per instruction rather than per
;; consumer.
(define (compiler-live-instr-ids-match-set?
  [instr : (& instr ir.CompilerIrInstr)]) : bool
  (let
    [uses : live.CompilerLiveI64Set (live.compiler-live-instr-uses instr)]
    [defs : live.CompilerLiveI64Set (live.compiler-live-instr-defs instr)]
    [def-var : i64 (ir.compiler-ir-instr-dst instr)]
    [ids : (__tl_dyn-array i64) (live.compiler-live-instr-ids)]
    [id-count : i64 (live.compiler-live-instr-use-ids! instr)]
    [ok : bool (= id-count (live.compiler-live-set-count uses))]
    (for [index (iterator.range 0 id-count)]
      (if (live.compiler-live-set-contains? uses (array-ref ids index))
        unit
        (set! ok false)))
    (and
      ok
      (=
        (live.compiler-live-set-count defs)
        (if (< def-var 0)
          0
          1))
      (or (< def-var 0) (live.compiler-live-set-contains? defs def-var)))))

(define (compiler-live-instr-ids-seq-match-set-from?
  [instrs : ir.CompilerIrInstrSeq]) : bool
  (for [index (iterator.range 0 (ir.compiler-ir-instr-seq-count instrs))]
    (unless
      (compiler-live-instr-ids-match-set?
        (ir.compiler-ir-instr-seq-borrow instrs index))
      (return false))
    unit)
  true)

(define (compiler-live-instr-ids-seq-match-set?
  [instrs : ir.CompilerIrInstrSeq]) : bool
  (compiler-live-instr-ids-seq-match-set-from? instrs))

;; Instruction shapes that exercise the parts of the decode a straight
;; one-operand arm does not: a repeated operand (the set de-duplicates, so the
;; id list must too), a two-arg call, a phi input list, a packed value list, a
;; stack object that is no use, and a def-less terminator.
(define (compiler-live-ids-sample-instrs) : ir.CompilerIrInstrSeq
  (irt.instrs
    "%0 = mov %10 : i64
     %1 = add %7, %7 : i64
     %2 = addr_of %33 storage 1 : i64
     %3 = gep %40, 8 : i64
     %4 = call f(%41, %41) : i64
     %5 = pack [%42, %43] : i64
     %6 = phi [%44, a], [%44, b] : i64
     store_ptr %45, %46 : i64
     branch %47, a, b"))

;; The two id-driven scratch steps must leave the row -- and the trimmed active
;; count -- exactly where the bitset forms leave them.
(define (compiler-live-step-ids-ok?) : bool
  (let
    [set-words : (__tl_dyn-array i64) (__tl_make-array i64 6)]
    [id-words : (__tl_dyn-array i64) (__tl_make-array i64 6)]
    [ids : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    [set-use-words : (__tl_dyn-array i64) (__tl_make-array i64 6)]
    [set-def-words : (__tl_dyn-array i64) (__tl_make-array i64 6)]
    [seed : live.CompilerLiveI64Set (compiler-live-set3 1 64 130)]
    [set-active : i64 (live.compiler-live-scratch-copy-set! (& set-words) seed)]
    [id-active : i64 (live.compiler-live-scratch-copy-set! (& id-words) seed)]
    ;; `130` is used and defined here, and `1` is only defined: the def clear
    ;; must lose `1`, the use must keep `130`, and the row must grow to hold the
    ;; new use `191`.
    [_ids-fill : unit
      (begin
        (set! (array-ref ids 0) 130)
        (set! (array-ref ids 1) 191))]
    [step-uses : live.CompilerLiveI64Set (compiler-live-set2 130 191)]
    [step-defs : live.CompilerLiveI64Set (live.compiler-live-set1 1)]
    [set-count : i64
      (live.compiler-live-scratch-step!
        (& set-words)
        set-active
        step-uses
        step-defs)]
    [id-count : i64
      (live.compiler-live-scratch-step-ids! (&mut id-words) id-active ids 2 1)]
    [step-ok : bool
      (and
        (= set-count id-count)
        (live.compiler-live-set-eq?
          (live.compiler-live-scratch-freeze-range (& set-words) 0 set-count)
          (live.compiler-live-scratch-freeze-range (& id-words) 0 id-count)))]
    ;; The block use/def accumulation: `9` is already defined by an earlier
    ;; instruction, so using it here must NOT make it a block use; `70` must.
    [_seed-defs : unit
      (live.compiler-live-set-builder-insert! (&mut set-def-words) 9)]
    [instr-uses : live.CompilerLiveI64Set (compiler-live-set2 9 70)]
    [instr-defs : live.CompilerLiveI64Set (live.compiler-live-set1 130)]
    [_set-step : unit
      (live.compiler-live-block-use-def-step!
        (& set-use-words)
        (& set-def-words)
        instr-uses
        instr-defs)]
    [use-def-ok : bool
      (and
        (live.compiler-live-set-eq?
          (live.compiler-live-scratch-freeze-range (& set-use-words) 0 6)
          (live.compiler-live-set1 70))
        (live.compiler-live-set-eq?
          (live.compiler-live-scratch-freeze-range (& set-def-words) 0 6)
          (compiler-live-set2 9 130)))]
    ;; A use list wider than the buffer reports -1 so the caller can fall back.
    [narrow : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [overflow-ok : bool
      (=
        (live.compiler-live-instr-use-ids-into!
          (& (irt.instr "store_ptr %3, %4 : i64"))
          (&mut narrow))
        -1)]
    (and
      step-ok
      use-def-ok
      overflow-ok
      (compiler-live-instr-ids-seq-match-set? (compiler-live-ids-sample-instrs)))))

(define (compiler-live-i64-ty) : ast.AstType
  (I64))

(define (compiler-live-instr-seq7
  [first : ir.CompilerIrInstr]
  [second : ir.CompilerIrInstr]
  [third : ir.CompilerIrInstr]
  [fourth : ir.CompilerIrInstr]
  [fifth : ir.CompilerIrInstr]
  [sixth : ir.CompilerIrInstr]
  [seventh : ir.CompilerIrInstr]) : ir.CompilerIrInstrSeq
  (let
    [slots : (__tl_dyn-array ir.CompilerIrInstr)
      (__tl_make-array ir.CompilerIrInstr 7)]
    (set! (array-ref slots 0) first)
    (set! (array-ref slots 1) second)
    (set! (array-ref slots 2) third)
    (set! (array-ref slots 3) fourth)
    (set! (array-ref slots 4) fifth)
    (set! (array-ref slots 5) sixth)
    (set! (array-ref slots 6) seventh)
    (ir.CompilerIrInstrSeq slots 7)))

(define (compiler-live-straight-function) : ir.CompilerIrFunction
  (irt.func
    "function @straight() -> i64 vars 3 {
     entry:
       %0 = mov 1 : i64
       %1 = add %0, %2 : i64
       return %1
     }"))

(define (compiler-live-branch-function) : ir.CompilerIrFunction
  (irt.func
    "function @branch() -> i64 vars 3 {
     entry:
       branch %0, then, else
     then:
       return %1
     else:
       return %2
     }"))

(define (compiler-live-phi-function) : ir.CompilerIrFunction
  (irt.func
    "function @phi() -> i64 vars 4 {
     entry:
       branch %0, left, right
     left:
       %1 = mov 10 : i64
       jump join
     right:
       %2 = mov 20 : i64
       jump join
     join:
       %3 = phi [%1, left], [%2, right] : i64
       return %3
     }"))

(define (compiler-live-use-def-ok?) : bool
  (let
    [use-def : live.CompilerLiveUseDef
      (compiler-live-block-use-def
        (irt.instrs
          "%0 = mov %10 : i64
           %1 = add %0, %11 : i64
           %2 = neg %12 : i64
           %3 = call f(%1, %13) : i64
           store @g, %14 : i64
           branch %15, a, b
           %4 = phi [%16, a] : i64
           return %4"))]
    (and
      (live.compiler-live-set-eq?
        use-def.uses
        (compiler-live-set7 10 11 12 13 14 15 16))
      (live.compiler-live-set-eq? use-def.defs (compiler-live-set5 0 1 2 3 4)))))

;; Leading phis read in parallel. In a loop block `i = phi [.., %5]` then
;; `a = phi [.., i]`, the second phi reads the PREVIOUS iteration's `i`, so `i`
;; is upward-exposed although the phi before it defines `i`; it must stay live
;; around the back edge instead of dying at the increment `%5 = i + 1`.
(define (compiler-live-parallel-phi-use-def-ok?) : bool
  (let
    [use-def : live.CompilerLiveUseDef
      (compiler-live-block-use-def
        (ir.compiler-ir-instr-seq4
          (irt.instr "%1 = phi [%5, body] : i64")
          (irt.instr "%2 = phi [%1, body] : i64")
          (irt.instr "%5 = add %1, 1 : i64")
          (irt.instr "branch %5, body, exit")))]
    (and
      (live.compiler-live-set-contains? use-def.uses 1)
      (live.compiler-live-set-contains? use-def.uses 5)
      (not (live.compiler-live-set-contains? use-def.uses 2))
      (live.compiler-live-set-contains? use-def.defs 1)
      (live.compiler-live-set-contains? use-def.defs 2)
      (live.compiler-live-set-contains? use-def.defs 5))))

;; The object `%0` is neither used nor defined: it holds no value.
(define (compiler-live-memory-use-def-ok?) : bool
  (let
    [use-def : live.CompilerLiveUseDef
      (compiler-live-block-use-def
        (irt.instrs
          "%1 = addr_of %0 storage 1 : i64
           %2 = gep %1, %10 : i64
           %3 = load %2 : i64
           store_ptr %2, %11 : i64
           %4 = cast %3 : i64 to i32"))]
    (and
      (live.compiler-live-set-eq? use-def.uses (compiler-live-set2 10 11))
      (live.compiler-live-set-eq? use-def.defs (compiler-live-set4 1 2 3 4)))))

;; StoreOwned defines nothing and reads both its address and its value.
(define (compiler-live-store-owned-use-def-ok?) : bool
  (let
    [store : ir.CompilerIrInstr (irt.instr "store_owned %71 -> %70 : String")]
    (and
      (= (ir.compiler-ir-instr-dst store) -1)
      (live.compiler-live-set-eq?
        (live.compiler-live-instr-defs (& store))
        (live.compiler-live-set-empty))
      (live.compiler-live-set-eq?
        (live.compiler-live-instr-uses store)
        (compiler-live-set2 70 71)))))

(define (compiler-live-vector-mask-use-def-ok?) : bool
  (let
    [use-def : live.CompilerLiveUseDef
      (compiler-live-block-use-def
        (compiler-live-instr-seq7
          (LaneId 0 4 (compiler-live-i64-ty))
          (irt.instr "%1 = splat %10 lanes 4 : i64")
          (ir.ir-instr-vector-bin-op
            2
            (Add)
            (Var 0)
            (Var 1)
            4
            (compiler-live-i64-ty))
          (irt.instr "%3 = tail_mask %11, %12 lanes 4")
          (ir.ir-instr-predicated-load
            4
            (Var 13)
            (Var 11)
            (Var 3)
            4
            (compiler-live-i64-ty))
          (ir.ir-instr-predicated-store
            (Var 14)
            (Var 11)
            (Var 2)
            (Var 3)
            4
            (compiler-live-i64-ty))
          (irt.instr "%5 = mask_reduce_any %3 lanes 4")))]
    (and
      (live.compiler-live-set-eq?
        use-def.uses
        (compiler-live-set5 10 11 12 13 14))
      (live.compiler-live-set-eq? use-def.defs (compiler-live-set6 0 1 2 3 4 5)))))

(define (compiler-live-test-after
  [func : (& func ir.CompilerIrFunction)]
  [liveness : (& live.CompilerFunctionLiveness)]
  [label : i64]
  [index : i64]) : live.CompilerLiveI64Set
  (match func
    [(Function _ _ _ _ blocks _ _)
      (match blocks
        [(Array seq)
          (for [b (iterator.range 0 (ir.compiler-ir-block-seq-count seq))]
            (match (ir.compiler-ir-block-seq-borrow seq b)
              [(Block block-label instrs)
                (when
                  (= block-label label)
                  (return
                    (live.compiler-live-after-instrs
                      liveness
                      label
                      instrs
                      index)))]))
          (live.compiler-live-set-empty)])]))

(define (compiler-live-straight-ok?) : bool
  (let
    [func : ir.CompilerIrFunction (compiler-live-straight-function)]
    [liveness : live.CompilerFunctionLiveness
      (live.compiler-live-analyze-function (& func))]
    [entry-slot : i64
      (live.compiler-live-function-block-index
        (& liveness)
        (ir.compiler-ir-label "entry"))]
    (if (< entry-slot 0)
      false
      (let
        [block
          (live.compiler-live-function-block-borrow (& liveness) entry-slot)]
        (and
          (live.compiler-live-set-eq?
            (compiler-live-block-uses block)
            (live.compiler-live-set1 2))
          (live.compiler-live-set-eq?
            (live.clone-compiler-live-i64-set (& block.defs))
            (compiler-live-set2 0 1))
          (live.compiler-live-set-eq?
            (live.compiler-live-block-live-in
              (& (compiler-live-test-block-copy block)))
            (live.compiler-live-set1 2))
          (live.compiler-live-set-eq?
            (live.clone-compiler-live-i64-set (& block.live-out))
            (live.compiler-live-set-empty))
          (live.compiler-live-set-eq?
            (compiler-live-test-after
              (& func)
              (& liveness)
              (ir.compiler-ir-label "entry")
              0)
            (compiler-live-set2 0 2))
          (live.compiler-live-set-eq?
            (compiler-live-test-after
              (& func)
              (& liveness)
              (ir.compiler-ir-label "entry")
              1)
            (live.compiler-live-set1 1))
          (live.compiler-live-set-eq?
            (compiler-live-test-after
              (& func)
              (& liveness)
              (ir.compiler-ir-label "entry")
              2)
            (live.compiler-live-set-empty)))))))

(define (compiler-live-branch-ok?) : bool
  (let
    [liveness : live.CompilerFunctionLiveness
      (live.compiler-live-analyze-function (& (compiler-live-branch-function)))]
    [entry-slot : i64
      (live.compiler-live-function-block-index
        (& liveness)
        (ir.compiler-ir-label "entry"))]
    (if (< entry-slot 0)
      false
      (let
        [block
          (live.compiler-live-function-block-borrow (& liveness) entry-slot)]
        (and
          (=
            (live.compiler-live-label-set-count
              (& (compiler-live-block-successor-labels block)))
            2)
          (live.compiler-live-label-set-contains?
            (& (compiler-live-block-successor-labels block))
            (ir.compiler-ir-label "then"))
          (live.compiler-live-label-set-contains?
            (& (compiler-live-block-successor-labels block))
            (ir.compiler-ir-label "else"))
          (live.compiler-live-set-eq?
            (live.compiler-live-block-live-in block)
            (compiler-live-set3 0 1 2)))))))

(define (compiler-live-phi-ok?) : bool
  (let
    [func : ir.CompilerIrFunction (compiler-live-phi-function)]
    [liveness : live.CompilerFunctionLiveness
      (live.compiler-live-analyze-function (& func))]
    [join-slot : i64
      (live.compiler-live-function-block-index
        (& liveness)
        (ir.compiler-ir-label "join"))]
    [left-slot : i64
      (live.compiler-live-function-block-index
        (& liveness)
        (ir.compiler-ir-label "left"))]
    (if (or (< join-slot 0) (< left-slot 0))
      false
      (let
        [block
          (live.compiler-live-function-block-borrow (& liveness) join-slot)]
        [left-block
          (live.compiler-live-function-block-borrow (& liveness) left-slot)]
        (and
          (live.compiler-live-set-eq?
            (compiler-live-block-uses block)
            (compiler-live-set2 1 2))
          (live.compiler-live-set-eq?
            (live.clone-compiler-live-i64-set (& block.defs))
            (live.compiler-live-set1 3))
          (live.compiler-live-set-eq?
            (live.compiler-live-block-live-in block)
            (compiler-live-set2 1 2))
          (live.compiler-live-set-eq?
            (compiler-live-test-after
              (& func)
              (& liveness)
              (ir.compiler-ir-label "join")
              0)
            (live.compiler-live-set1 3))
          (live.compiler-live-label-set-contains?
            (& (compiler-live-block-successor-labels left-block))
            (ir.compiler-ir-label "join")))))))

(define (compiler-live-phi-edge-precise-ok?) : bool
  (let
    [baseline : live.CompilerFunctionLiveness
      (live.compiler-live-analyze-function (& (compiler-live-phi-function)))]
    [edge-precise : live.CompilerFunctionLiveness
      (live.compiler-live-analyze-function-edge-precise
        (& (compiler-live-phi-function)))]
    [baseline-join-slot : i64
      (live.compiler-live-function-block-index
        (& baseline)
        (ir.compiler-ir-label "join"))]
    [edge-precise-join-slot : i64
      (live.compiler-live-function-block-index
        (& edge-precise)
        (ir.compiler-ir-label "join"))]
    [baseline-left-slot : i64
      (live.compiler-live-function-block-index
        (& baseline)
        (ir.compiler-ir-label "left"))]
    [edge-precise-left-slot : i64
      (live.compiler-live-function-block-index
        (& edge-precise)
        (ir.compiler-ir-label "left"))]
    [edge-precise-right-slot : i64
      (live.compiler-live-function-block-index
        (& edge-precise)
        (ir.compiler-ir-label "right"))]
    (if (or
      (< baseline-join-slot 0)
      (< edge-precise-join-slot 0)
      (< baseline-left-slot 0)
      (< edge-precise-left-slot 0)
      (< edge-precise-right-slot 0))
      false
      (let
        [baseline-join
          (live.compiler-live-function-block-borrow
            (& baseline)
            baseline-join-slot)]
        [edge-precise-join
          (live.compiler-live-function-block-borrow
            (& edge-precise)
            edge-precise-join-slot)]
        [baseline-left
          (live.compiler-live-function-block-borrow
            (& baseline)
            baseline-left-slot)]
        [edge-precise-left
          (live.compiler-live-function-block-borrow
            (& edge-precise)
            edge-precise-left-slot)]
        [edge-precise-right
          (live.compiler-live-function-block-borrow
            (& edge-precise)
            edge-precise-right-slot)]
        (and
          (live.compiler-live-set-eq?
            (compiler-live-block-uses baseline-join)
            (compiler-live-set2 1 2))
          (live.compiler-live-set-eq?
            (compiler-live-block-uses edge-precise-join)
            (live.compiler-live-set-empty))
          (live.compiler-live-set-eq?
            (live.compiler-live-block-live-in edge-precise-join)
            (live.compiler-live-set-empty))
          (live.compiler-live-set-eq?
            (live.clone-compiler-live-i64-set (& baseline-left.live-out))
            (compiler-live-set2 1 2))
          (live.compiler-live-set-eq?
            (live.clone-compiler-live-i64-set (& edge-precise-left.live-out))
            (live.compiler-live-set1 1))
          (live.compiler-live-set-eq?
            (live.clone-compiler-live-i64-set (& edge-precise-right.live-out))
            (live.compiler-live-set1 2)))))))

(define (compiler-live-switch-ok?) : bool
  (let
    [instr : ir.CompilerIrInstr
      (irt.instr "switch %9 base 4 [4:four, 5:five] default other : i64")]
    [block : ir.CompilerIrBlock
      (Block (ir.compiler-ir-label "entry") (ir.compiler-ir-instr-seq1 instr))]
    [successors : live.CompilerLiveLabelSet
      (live.compiler-live-block-successors (& block))]
    [use-def : live.CompilerLiveUseDef
      (match block
        [(Block _ instrs) (compiler-live-block-use-def instrs)])]
    (and
      (live.compiler-live-set-eq? use-def.uses (live.compiler-live-set1 9))
      (live.compiler-live-set-eq? use-def.defs (live.compiler-live-set-empty))
      (= (live.compiler-live-label-set-count (& successors)) 3)
      (live.compiler-live-label-set-contains?
        (& successors)
        (ir.compiler-ir-label "four"))
      (live.compiler-live-label-set-contains?
        (& successors)
        (ir.compiler-ir-label "five"))
      (live.compiler-live-label-set-contains?
        (& successors)
        (ir.compiler-ir-label "other")))))

(define (compiler-live-ep-from-baseline-and-fill-at-ok?) : bool
  (let
    [func : ir.CompilerIrFunction (compiler-live-phi-function)]
    [baseline : live.CompilerFunctionLiveness
      (live.compiler-live-analyze-function (& func))]
    [ep-direct : live.CompilerFunctionLiveness
      (live.compiler-live-analyze-function-edge-precise (& func))]
    [ep-reused : live.CompilerFunctionLiveness
      (live.compiler-live-analyze-function-edge-precise-from-baseline
        (& func)
        (& baseline))]
    [labels : (Array i64 4)
      (array
        (ir.compiler-ir-label "entry")
        (ir.compiler-ir-label "left")
        (ir.compiler-ir-label "right")
        (ir.compiler-ir-label "join"))]
    [ep-ok : bool true]
    (for [i (iterator.range 0 4)]
      (let
        [lbl : i64 (array-ref labels i)]
        [ds : i64 (live.compiler-live-function-block-index (& ep-direct) lbl)]
        [rs : i64 (live.compiler-live-function-block-index (& ep-reused) lbl)]
        (if (or (< ds 0) (< rs 0))
          (set! ep-ok false)
          (unless
            (and
              (live.compiler-live-set-eq?
                (live.clone-compiler-live-i64-set
                  (live.compiler-live-function-block-live-in-borrow
                    (& ep-direct)
                    ds))
                (live.clone-compiler-live-i64-set
                  (live.compiler-live-function-block-live-in-borrow
                    (& ep-reused)
                    rs)))
              (live.compiler-live-set-eq?
                (live.clone-compiler-live-i64-set
                  (live.compiler-live-function-block-live-out-borrow
                    (& ep-direct)
                    ds))
                (live.clone-compiler-live-i64-set
                  (live.compiler-live-function-block-live-out-borrow
                    (& ep-reused)
                    rs)))
              (live.compiler-live-set-eq?
                (compiler-live-test-after (& func) (& ep-direct) lbl 0)
                (compiler-live-test-after (& func) (& ep-reused) lbl 0)))
            (set! ep-ok false)))))
    (let
      [instrs : ir.CompilerIrInstrSeq
        (compiler-live-instr-seq7
          (irt.instr "%0 = mov 1 : i64")
          (irt.instr "%1 = mov 2 : i64")
          (irt.instr "%2 = add %0, %1 : i64")
          (irt.instr "%3 = add %2, %0 : i64")
          (irt.instr "%4 = mov %3 : i64")
          (irt.instr "%5 = add %4, %1 : i64")
          (irt.instr "return %5"))]
      [all-pos : (__tl_dyn-array i64) (__tl_make-array i64 7)]
      [full : (__tl_dyn-array live.CompilerLiveI64Set)
        (__tl_make-array live.CompilerLiveI64Set 7)]
      [words-full : (__tl_dyn-array i64) (__tl_make-array i64 2)]
      [words-at : (__tl_dyn-array i64) (__tl_make-array i64 2)]
      [pos : (__tl_dyn-array i64) (__tl_make-array i64 3)]
      [sparse : (__tl_dyn-array live.CompilerLiveI64Set)
        (__tl_make-array live.CompilerLiveI64Set 3)]
      [live-out : live.CompilerLiveI64Set (live.compiler-live-set-empty)]
      [expect-1 : live.CompilerLiveI64Set
        (live.compiler-live-set-insert
          (live.compiler-live-set-insert (live.compiler-live-set-empty) 0)
          1)]
      [expect-4 : live.CompilerLiveI64Set
        (live.compiler-live-set-insert
          (live.compiler-live-set-insert (live.compiler-live-set-empty) 1)
          4)]
      (for [i (iterator.range 0 7)]
        (set! (array-ref all-pos i) i))
      (set! (array-ref pos 0) 1)
      (set! (array-ref pos 1) 4)
      (set! (array-ref pos 2) 6)
      (live.compiler-live-instr-seq-fill-after-at!
        (& instrs)
        (& live-out)
        (& all-pos)
        7
        (&mut full)
        (&mut words-full)
        false)
      (live.compiler-live-instr-seq-fill-after-at!
        (& instrs)
        (& live-out)
        (& pos)
        3
        (&mut sparse)
        (&mut words-at)
        false)
      (and
        ep-ok
        (live.compiler-live-set-eq?
          (live.clone-compiler-live-i64-set (& (array-ref sparse 0)))
          expect-1)
        (live.compiler-live-set-eq?
          (live.clone-compiler-live-i64-set (& (array-ref sparse 1)))
          expect-4)
        (live.compiler-live-set-eq?
          (live.clone-compiler-live-i64-set (& (array-ref sparse 2)))
          (live.compiler-live-set-empty))
        (live.compiler-live-set-eq?
          (live.clone-compiler-live-i64-set (& (array-ref full 1)))
          (live.clone-compiler-live-i64-set (& (array-ref sparse 0))))
        (live.compiler-live-set-eq?
          (live.clone-compiler-live-i64-set (& (array-ref full 4)))
          (live.clone-compiler-live-i64-set (& (array-ref sparse 1))))
        (live.compiler-live-set-eq?
          (live.clone-compiler-live-i64-set (& (array-ref full 6)))
          (live.clone-compiler-live-i64-set (& (array-ref sparse 2))))))))

(define (compiler-live-float-mul-add-use-def-ok?) : bool
  (let
    [instr : ir.CompilerIrInstr
      (irt.instr "%9 = float_mul_add %2, %5, %7 : f64")]
    [uses : live.CompilerLiveI64Set (live.compiler-live-instr-uses (& instr))]
    [defs : live.CompilerLiveI64Set (live.compiler-live-instr-defs (& instr))]
    [ids : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    [count : i64 (live.compiler-live-instr-use-ids-into! (& instr) (&mut ids))]
    (and
      (live.compiler-live-set-eq? defs (live.compiler-live-set1 9))
      (= count 3)
      (live.compiler-live-set-contains? uses 2)
      (live.compiler-live-set-contains? uses 5)
      (live.compiler-live-set-contains? uses 7)
      (not (live.compiler-live-set-contains? uses 9)))))

(define (compiler-live-test-initialized-label-map [count : i64]) : live.CompilerLiveLabelMap
  (let
    [need : i64 (* count 2)]
    [cap : i64 2]
    (while (< cap need)
      (set! cap (shl cap 1)))
    (live.CompilerLiveLabelMap
      (__tl_make-array i64 cap)
      (__tl_make-array i32 cap)
      (- cap 1))))

(define (compiler-live-test-label-map-keys-contained?
  [span : (& span dirty_support.TestDirtyArenaSpan)]
  [map : (& map live.CompilerLiveLabelMap)]) : bool
  (dirty_support.test-dirty-arena-contains?
    span
    (unsafe
      (ptr->int (__tl_array-data map.keys)))
    (* (array-length map.keys) (comptime (size-of (type i64))))))

(define (compiler-live-test-label-map-vals-clear?
  [map : (& map live.CompilerLiveLabelMap)]) : bool
  (let
    [vals : (__tl_dyn-array i32) map.vals]
    [length : i64 (array-length vals)]
    [ok : bool true]
    (for [index (iterator.range 0 length)]
      (let
        [checked : i64 (dirty_support.test-checked-slot-index index length)]
        (when
          (or (< checked 0) (!= (array-ref vals checked) (cast 0 : i32)))
          (set! ok false))))
    ok))

(define (compiler-live-label-map-dirty-pattern-ok? [pattern : u8]) : bool
  (let
    [count : i64 3]
    [ref : live.CompilerLiveLabelMap
      (compiler-live-test-initialized-label-map count)]
    [_r0 : unit (live.compiler-live-label-map-insert! (&mut ref) 100 0 true)]
    [_r1 : unit (live.compiler-live-label-map-insert! (&mut ref) -7 1 true)]
    [_r2 : unit (live.compiler-live-label-map-insert! (&mut ref) 1000 2 true)]
    [span : dirty_support.TestDirtyArenaSpan
      (dirty_support.test-dirty-arena-span 32768 pattern)]
    [actual : live.CompilerLiveLabelMap
      (live.compiler-live-label-map-new count)]
    [keys-contained? : bool
      (compiler-live-test-label-map-keys-contained? (& span) (& actual))]
    [mask-ok? : bool (= actual.mask ref.mask)]
    [metadata-ok? : bool
      (and
        mask-ok?
        (= (array-length actual.vals) (array-length ref.vals))
        (compiler-live-test-label-map-vals-clear? (& actual)))]
    [inserted : bool
      (if (and keys-contained? metadata-ok?)
        (begin
          (live.compiler-live-label-map-insert! (&mut actual) 1000 2 true)
          (live.compiler-live-label-map-insert! (&mut actual) 100 0 true)
          (live.compiler-live-label-map-insert! (&mut actual) -7 1 true)
          true)
        false)]
    [lookups-ok? : bool
      (and
        inserted
        (= (live.compiler-live-label-id-map-get (& actual) 100) 0)
        (= (live.compiler-live-label-id-map-get (& actual) -7) 1)
        (= (live.compiler-live-label-id-map-get (& actual) 1000) 2)
        (= (live.compiler-live-label-id-map-get (& actual) 424242) -1)
        (= (live.compiler-live-label-id-map-get (& actual) 999999) -1)
        (= (live.compiler-live-label-id-map-get (& ref) 100) 0)
        (= (live.compiler-live-label-id-map-get (& ref) -7) 1)
        (= (live.compiler-live-label-id-map-get (& ref) 1000) 2))]
    [ok? : bool (and keys-contained? metadata-ok? lookups-ok?)]
    (dirty_support.test-dirty-arena-release (& span))
    ok?))

(define (compiler-live-label-map-dirty-ok?) : bool
  (and
    (compiler-live-label-map-dirty-pattern-ok? (cast 0xA5 : u8))
    (compiler-live-label-map-dirty-pattern-ok? (cast 0x01 : u8))))

(define (compiler-live-self-test) : i64
  (if (and
    (compiler-live-set-ops-ok?)
    (compiler-live-scratch-ops-ok?)
    (compiler-live-step-ids-ok?)
    (compiler-live-use-def-ok?)
    (compiler-live-parallel-phi-use-def-ok?)
    (compiler-live-memory-use-def-ok?)
    (compiler-live-store-owned-use-def-ok?)
    (compiler-live-vector-mask-use-def-ok?)
    (compiler-live-float-mul-add-use-def-ok?)
    (compiler-live-straight-ok?)
    (compiler-live-branch-ok?)
    (compiler-live-phi-ok?)
    (compiler-live-phi-edge-precise-ok?)
    (compiler-live-switch-ok?)
    (compiler-live-ep-from-baseline-and-fill-at-ok?)
    (compiler-live-label-map-dirty-ok?))
    42
    (io.panic "liveness: smoke mismatch")))

(cfg
  test
  (test
    compiler-live-label-map-dirty-reuse
    (test.assert-true
      (compiler-live-label-map-dirty-ok?)
      "label map new/insert/get ignore dirty key storage and keep zero metadata")))

;; `%0` is defined in `body` and used two blocks on: the jump at the end of `body`
;; is what keeps it live out of that block.
(cfg
  test
  (test
    compiler-live-value-crosses-a-jump
    (let
      [func : ir.CompilerIrFunction
        (irt.func
          "function @loop() -> i64 vars 1 {
           entry:
             jump header
           header:
             branch false, body, exit
           body:
             %0 = mov 1 : i64
             jump tail
           tail:
             store @g, %0 : i64
             jump latch
           latch:
             jump header
           exit:
             return 0
           }")]
      [live-in-body : live.CompilerFunctionLiveness
        (live.compiler-live-analyze-function (& func))]
      (for [index (iterator.range 0 6)]
        (test.assert-true
          (live.compiler-live-set-eq?
            (live.clone-compiler-live-i64-set
              (live.compiler-live-function-block-live-out-borrow
                (& live-in-body)
                index))
            (if (= index 2)
              (live.compiler-live-set1 0)
              (live.compiler-live-set-empty)))
          "only `body` has a live-out value")))))

(define (compiler-live-set-remove [set : live.CompilerLiveI64Set] [value : i64]) : live.CompilerLiveI64Set
  (if (< value 0)
    set
    (let
      [word-index : i64 (live.compiler-live-set-word-index value)]
      [capacity : i64 (live.compiler-live-set-word-count set)]
      [mask : i64 (live.compiler-live-set-bit-mask value)]
      (if (>= word-index capacity)
        set
        (let
          [old-bits : i64
            (live.compiler-live-set-word-at-bounded set word-index)]
          (if (= (bit-and old-bits mask) 0)
            set
            (let
              [out : (__tl_dyn-array i64)
                (live.compiler-live-set-copy-with-capacity set capacity)]
              (set!
                (array-ref out word-index)
                (bit-and old-bits (bit-xor mask -1)))
              (live.compiler-live-set-from-words-trimmed out capacity))))))))

(define (compiler-live-set-score-word-desc
  [bits : i64]
  [base : i64]
  [bit : i64]
  [acc : i64]) : i64
  (if (< bit 0)
    acc
    (compiler-live-set-score-word-desc
      bits
      base
      (- bit 1)
      (if (= (bit-and bits (shl 1 bit)) 0)
        acc
        (+ (+ base (+ bit 1)) (* 17 acc))))))

(define (compiler-live-set-score [set : (& set live.CompilerLiveI64Set)]) : i64
  (let
    [index : i64 (- (live.compiler-live-set-word-count set) 1)]
    [score : i64 0]
    (while (>= index 0)
      (set!
        score
        (compiler-live-set-score-word-desc
          (live.compiler-live-set-word-at-bounded set index)
          (* index (live.compiler-live-set-word-bits))
          (- (live.compiler-live-set-word-bits) 1)
          score))
      (-= index 1))
    score))

(define (compiler-live-set2 [a : i64] [b : i64]) : live.CompilerLiveI64Set
  (let
    [words : (__tl_dyn-array i64)
      (live.compiler-live-set-builder (live.compiler-live-set-max a b))]
    (live.compiler-live-set-builder-insert! (&mut words) a)
    (live.compiler-live-set-builder-insert! (&mut words) b)
    (live.CompilerLiveI64Set words)))

(define (compiler-live-set3 [a : i64] [b : i64] [c : i64]) : live.CompilerLiveI64Set
  (let
    [words : (__tl_dyn-array i64)
      (live.compiler-live-set-builder
        (live.compiler-live-set-max (live.compiler-live-set-max a b) c))]
    (live.compiler-live-set-builder-insert! (&mut words) a)
    (live.compiler-live-set-builder-insert! (&mut words) b)
    (live.compiler-live-set-builder-insert! (&mut words) c)
    (live.CompilerLiveI64Set words)))

(define (compiler-live-set4 [a : i64] [b : i64] [c : i64] [d : i64]) : live.CompilerLiveI64Set
  (let
    [words : (__tl_dyn-array i64)
      (live.compiler-live-set-builder
        (live.compiler-live-set-max
          (live.compiler-live-set-max a b)
          (live.compiler-live-set-max c d)))]
    (live.compiler-live-set-builder-insert! (&mut words) a)
    (live.compiler-live-set-builder-insert! (&mut words) b)
    (live.compiler-live-set-builder-insert! (&mut words) c)
    (live.compiler-live-set-builder-insert! (&mut words) d)
    (live.CompilerLiveI64Set words)))

(define (compiler-live-block-use-def-instrs
  [instrs : ir.CompilerIrInstrSeq]
  [index : i64]
  [uses : live.CompilerLiveI64Set]
  [defs : live.CompilerLiveI64Set]) : live.CompilerLiveUseDef
  (let
    [count : i64 (ir.compiler-ir-instr-seq-count instrs)]
    ;; Leading phis read in parallel (see compiler-live-leading-phi-count).
    [phi-end : i64
      (if (= index 0)
        (live.compiler-live-leading-phi-count (& instrs))
        0)]
    [out-uses : live.CompilerLiveI64Set uses]
    [out-defs : live.CompilerLiveI64Set defs]
    (for [cursor (iterator.range index count)]
      (let
        [instr (ir.compiler-ir-instr-seq-borrow instrs cursor)]
        [instr-uses : live.CompilerLiveI64Set
          (live.compiler-live-instr-uses instr)]
        [instr-defs : live.CompilerLiveI64Set
          (if (< cursor phi-end)
            (live.compiler-live-set-empty)
            (live.compiler-live-instr-defs instr))]
        (set!
          out-uses
          (live.compiler-live-set-union
            out-uses
            (live.compiler-live-set-minus
              instr-uses
              (live.clone-compiler-live-i64-set (& out-defs)))))
        (set! out-defs (live.compiler-live-set-union out-defs instr-defs))
        (when
          (= (+ cursor 1) phi-end)
          (for [j (iterator.range 0 phi-end)]
            (set!
              out-defs
              (live.compiler-live-set-union
                out-defs
                (live.compiler-live-instr-defs
                  (ir.compiler-ir-instr-seq-borrow instrs j))))))))
    (live.CompilerLiveUseDef out-uses out-defs)))

(define (compiler-live-block-use-def [instrs : ir.CompilerIrInstrSeq]) : live.CompilerLiveUseDef
  (compiler-live-block-use-def-instrs
    instrs
    0
    (live.compiler-live-set-empty)
    (live.compiler-live-set-empty)))

(define (compiler-live-block-uses [block : (& block live.CompilerLiveBlock)]) : live.CompilerLiveI64Set
  (live.clone-compiler-live-i64-set (& block.uses)))

(define (compiler-live-block-successor-labels
  [block : (& block live.CompilerLiveBlock)]) : live.CompilerLiveLabelSet
  (live.compiler-live-clone-label-set (& block.successors)))

(define (compiler-live-test-block-copy [block : (& live.CompilerLiveBlock)]) : live.CompilerLiveBlock
  (live.CompilerLiveBlock
    block.label
    (live.clone-compiler-live-i64-set (& block.uses))
    (live.clone-compiler-live-i64-set (& block.defs))
    (live.clone-compiler-live-i64-set (& block.live-in))
    (live.clone-compiler-live-i64-set (& block.live-out))
    (live.compiler-live-clone-label-set (& block.successors))
    block.word-count
    block.edge-precise?
    block.uses-start
    block.defs-start
    block.live-in-start
    block.live-out-start))

(define (compiler-live-test-words-copy [words : (& (__tl_dyn-array i64))]) : (__tl_dyn-array
    i64)
  (let
    [count : i64 (array-length words)]
    [copy : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    (for [index (iterator.range 0 count)]
      (set! (array-ref copy index) (array-ref words index)))
    copy))