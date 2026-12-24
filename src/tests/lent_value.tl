;; A lent value is an ordinary value: lending it stops no transform, and one
;; that copies a loop or renames a value renames the operand of a `lend` too.
;; Every fixture comes plain and with a `lend`; both must be rewritten the same
;; way, and what comes out must pass the verifier.
(import compiler_optimize as opt)
(import compiler_ir_types as ir)
(import compiler_ir_text as irt)
(import compiler_ast_types as ast)
(import stdlib.hashmap)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as cat)
(import stdlib.string)
(import stdlib.test)
(import (hashmap.hashmap i64 i64) as imap)

(define (bases) : i64
  (ast.ast-node-pool-reader-type-segment-bases))

(define (reset!) : unit
  (opt.opt-function-addr-taken-install! 0 (& (irt.blocks "empty:\nreturn"))))

(define (valid! [func : (& ir.CompilerIrFunction)] [what : String]) : unit
  (match (opt.opt-verify-function func)
    [(Ok) unit]
    [(Err reason) (test.assert-true false (cat.str-cat what ": " reason))]))

;; What the final slot leaves: only the final verifier accepts a marked divide.
(define (finished! [func : (& ir.CompilerIrFunction)] [what : String]) : unit
  (match (opt.opt-verify-final-function func)
    [(Ok) unit]
    [(Err reason) (test.assert-true false (cat.str-cat what ": " reason))]))

;; `lend <var>` as an instruction that defines `dst`, or nothing.
(define (lend [lent? : bool] [dst : i64] [var : i64]) : String
  (if lent?
    (cat.str-cat
      "%"
      (string.int->string dst)
      " = lend %"
      (string.int->string var)
      " : i64\n")
    ""))

;; The var a `lend` in block `label` names, or -1.
(define (lent-in [func : (& ir.CompilerIrFunction)] [label : (& str)]) : i64
  (for [block (ir.compiler-ir-block-list-view (opt.opt-function-blocks func))]
    (match block
      [(Block id instrs)
        (when
          (= id (ir.compiler-ir-label label))
          (for [at (iterator.range 0 instrs.len)]
            (match (ir.compiler-ir-instr-seq-borrow instrs at)
              [(Lend _ (Var var) _) (return var)]
              [_ unit])))]))
  -1)

;; Whether block `from` jumps to block `to`.
(define (jumps?
  [func : (& ir.CompilerIrFunction)]
  [from : (& str)]
  [to : (& str)]) : bool
  (for [block (ir.compiler-ir-block-list-view (opt.opt-function-blocks func))]
    (match block
      [(Block id instrs)
        (when
          (= id (ir.compiler-ir-label from))
          (for [at (iterator.range 0 instrs.len)]
            (match (ir.compiler-ir-instr-seq-borrow instrs at)
              [(Jump target) (return (= target (ir.compiler-ir-label to)))]
              [_ unit])))]))
  false)

(define (count [func : (& ir.CompilerIrFunction)] [kind : i64]) : i64
  (let
    [total : i64 0]
    (for [block (ir.compiler-ir-block-list-view (opt.opt-function-blocks func))]
      (match block
        [(Block _ instrs)
          (for [at (iterator.range 0 instrs.len)]
            (when
              (match (ir.compiler-ir-instr-seq-borrow instrs at)
                [(BinOp _ (Div) _ _ _) (= kind 0)]
                [(BinOp _ (SafeDiv) _ _ _) (= kind 1)]
                [(BinOp _ (ShlI64) _ _ _) (= kind 2)]
                [(Call _ _ _ _) (= kind 3)]
                [(BinOp _ (Mul) _ _ _) (= kind 4)]
                [(Lend _ _ _) (= kind 5)]
                [_ false])
              (+= total 1)))]))
    total))

;; --- loops that are copied -------------------------------------------------
;; A counted loop. `lent` 1 lends its bound before it, 2 the sum it leaves behind
;; after it.
(define (unroll-function [lent : i64]) : ir.CompilerIrFunction
  (irt.func
    (cat.str-cat
      "function @counted(n=%0:i64, data=%2:u64) -> i64 vars 16 {
       entry:
       %3 = mov %0 : i64\n"
      (lend (= lent 1) 5 3)
      "jump loop
       loop:
       %7 = phi [0, entry], [%8, loop] : i64
       %12 = phi [0, entry], [%13, loop] : i64
       %9 = gep %2, %7 : i64
       %10 = load %9 : i64
       %13 = add %12, %10 : i64
       %8 = add %7, 1 : i64
       %11 = lt %8, %3 : bool
       branch %11, loop, done
       done:\n"
      (lend (= lent 2) 5 13)
      "return %13
       }")))

(test
  lent-value-unroll
  (for [lent (iterator.range 0 3)]
    (reset!)
    (let
      [func (unroll-function lent)]
      [_valid (valid! (& func) "input")]
      [out
        (opt.opt-unroll-function
          (bases)
          (& func)
          (& (ir.compiler-ir-representation-index-empty)))]
      (valid! (& out) "an unrolled loop")
      (test.assert-true
        (> (opt.opt-function-frame (& out)) 100)
        "the loop is unrolled"))))

;; A loop with a checked access, which gets a copy without the check. `lent` 1
;; lends its bound, 2 the length, 3 the sum it leaves behind: the exit joins the
;; sums of both loops, and the lend has to name what it joins.
(define (counted-function [lent : i64]) : ir.CompilerIrFunction
  (irt.func
    (cat.str-cat
      "function @checked(n=%0:i64, len=%1:i64, data=%2:u64) -> i64 vars 16 {
       entry:\n"
      (lend (= lent 1) 5 0)
      (lend (= lent 2) 5 1)
      "jump loop
       loop:
       %7 = phi [0, entry], [%8, loop] : i64
       %12 = phi [0, entry], [%13, loop] : i64
       bounds_check %7, %1 message \"checked\"
       %9 = gep %2, %7 : i64
       %10 = load %9 : i64
       %13 = add %12, %10 : i64
       %8 = add %7, 1 : i64
       %11 = lt %8, %0 : i64
       branch %11, loop, done
       done:
       %14 = phi [%13, loop] : i64\n"
      (lend (= lent 3) 5 14)
      "return %14
       }")))

(test
  lent-value-counted-version
  (for [lent (iterator.range 0 4)]
    (reset!)
    (let
      [func (counted-function lent)]
      [_valid (valid! (& func) "input")]
      [out
        (match (opt.opt-counted-version-function
          (&mut (opt.opt-clone-spans-empty))
          0
          (opt.opt-cfg-context-build (opt.opt-function-blocks (& func)))
          true
          (&mut (opt.opt-use-cache-new))
          (ir.clone-compiler-ir-function (& func)))
          [(Result next _) next])]
      (valid! (& out) "a loop with an unchecked copy")
      (test.assert-true
        (> (opt.opt-function-frame (& out)) 16)
        "the loop gets a copy without its check"))))

;; `head` tests the counter it joins with the lent parameter, and `done` lends
;; the value of the last trip.
(define (rotate-function) : ir.CompilerIrFunction
  (irt.func
    "function @rotate(x=%0:i64, n=%1:i64) -> i64 vars 16 {
     entry:
     jump head
     head:
     %2 = phi [%0, entry], [%5, body] : i64
     %3 = phi [%1, entry], [%6, body] : i64
     %4 = gt %3, 0 : i64
     branch %4, body, done
     body:
     %5 = add %2, %3 : i64
     %6 = sub %3, 1 : i64
     jump head
     done:
     %7 = lend %2 : i64
     %8 = load %7 : i64
     return %8
     }"))

(test
  lent-value-rotate
  (reset!)
  (let
    [func (rotate-function)]
    [_valid (valid! (& func) "input")]
    [context (opt.opt-cfg-context-build (opt.opt-function-blocks (& func)))]
    (match (opt.opt-rotate-ssa-function-with-context-result context false func)
      [(Result out _)
        (valid! (& out) "a rotated loop")
        (test.assert-true
          (> (opt.opt-function-frame (& out)) 16)
          "the loop is rotated")
        (test.assert-true
          (!= (lent-in (& out) "done") 2)
          "the exit lends its own phi, not that of the header")])))

;; --- loops that are strength-reduced ----------------------------------------
(define (lftr-function [lent : i64]) : ir.CompilerIrFunction
  (irt.func
    (cat.str-cat
      "function @lftr(n=%0:i64, seed=%1:i64, data=%2:u64) -> i64 vars 16 {
       entry:\n"
      (lend (= lent 1) 5 0)
      "%12 = add %1, 5 : i64\n"
      (lend (= lent 2) 5 12)
      "%13 = lt 0, %0 : i64
       branch %13, pre, exit
       pre:
       jump loop
       loop:
       %3 = phi [0, pre], [%7, body] : i64
       %9 = phi [%12, pre], [%8, body] : i64
       %10 = gep %2, %9 : i64
       jump body
       body:
       store_ptr %2, 4 : i64
       %6 = add %3, 1 : i64
       %7 = mov %6 : i64
       %8 = add %9, 3 : i64
       %11 = lt %6, %0 : i64
       branch %11, loop, exit
       exit:
       return %12
       }")))

(test
  lent-value-lftr
  (for [lent (iterator.range 0 3)]
    (reset!)
    (let
      [func (lftr-function lent)]
      [_valid (valid! (& func) "input")]
      (match (opt.opt-lftr-function-with-context-result
        (bases)
        (& (opt.opt-cfg-context-build (opt.opt-function-blocks (& func))))
        false
        (&mut (opt.opt-use-cache-new))
        (& func)
        (& (ir.compiler-ir-representation-index-empty)))
        [(Result out _)
          (valid! (& out) "a loop with a replaced test")
          (test.assert-i64-eq
            (opt.opt-function-frame (& out))
            19
            "the counter's test is replaced")]))))

;; Without `pre?` the loop has no preheader, and gep_offset adds one.
(define (offset-function [lent : i64] [scaled? : bool] [pre? : bool]) : ir.CompilerIrFunction
  (irt.func
    (cat.str-cat
      "function @offset(n=%0:i64, start=%1:i64, p=%2:u64, q=%4:u64) -> i64 vars 24 {
       entry:\n"
      (lend (= lent 1) 3 1)
      (lend (= lent 2) 3 0)
      "%21 = gt %0, 0 : i64\n"
      (if pre?
        "branch %21, pre, exit\npre:\njump loop\nloop:\n%5 = phi [0, pre]"
        "branch %21, loop, exit\nloop:\n%5 = phi [0, entry]")
      ", [%6, body] : i64
       %7 = lt %5, 6 : i64
       branch %7, body, exit
       body:
       %8 = mul %5, 3 : i64
       %9 = add %1, "
      (if scaled?
        "%8"
        "%5")
      " : i64
       %10 = gep %2, %9 : i64
       %11 = load %10 : i64
       store_ptr %4, 4 : i64
       %6 = add %5, 1 : i64
       jump loop
       exit:
       return 0
       }")))

(test
  lent-value-induction-and-gep-offset
  (for [shape (iterator.range 0 3)]
    (for [lent (iterator.range 0 3)]
      (reset!)
      (let
        [scaled : i64 (bit-and shape 1)]
        [func (offset-function lent (= scaled 1) (< shape 2))]
        [_valid (valid! (& func) "input")]
        [context (opt.opt-cfg-context-build (opt.opt-function-blocks (& func)))]
        [out
          (if (= scaled 1)
            (match (opt.opt-induction-function-with-context-result
              (bases)
              (& context)
              false
              (& func))
              [(Result next _) next])
            (match (opt.opt-gep-offset-function-with-context-result
              (bases)
              (& context)
              false
              (&mut (opt.opt-use-cache-new))
              (& func))
              [(Result next _) next]))]
        (valid! (& out) "a loop with a derived address")
        (test.assert-i64-eq
          (opt.opt-function-frame (& out))
          (if (= scaled 1)
            28
            25)
          "the loop gets its derived address")))))

;; The exit reads the address the loop forms, so the derived one is made ahead of the
;; loop from a base only the exit uses. `lent` 1 lends that base, 2 another var.
(define (outside-gep-function [lent : i64]) : ir.CompilerIrFunction
  (irt.func
    (cat.str-cat
      "function @outside(n=%0:i64, start=%1:i64, p=%2:u64, q=%4:u64) -> i64 vars 24 {
       entry:
       %13 = mov %2 : u64
       %14 = mov %4 : u64\n"
      (lend (= lent 1) 3 13)
      (lend (= lent 2) 3 14)
      "%21 = gt %0, 0 : i64
       branch %21, pre, done
       pre:
       jump loop
       loop:
       %5 = phi [0, pre], [%6, loop] : i64
       %9 = add %1, %5 : i64
       store_ptr %14, %4 : u64
       %6 = add %5, 1 : i64
       %7 = lt %6, %0 : i64
       branch %7, loop, exit
       exit:
       %10 = gep %13, %9 : i64
       %11 = load %10 : i64
       return %11
       done:
       return 0
       }")))

(test
  lent-value-gep-outside-the-loop
  (for [lent (iterator.range 0 3)]
    (reset!)
    (let
      [func (outside-gep-function lent)]
      [_valid (valid! (& func) "input")]
      [context (opt.opt-cfg-context-build (opt.opt-function-blocks (& func)))]
      [out
        (match (opt.opt-gep-offset-function-with-context-result
          (bases)
          (& context)
          false
          (&mut (opt.opt-use-cache-new))
          (& func))
          [(Result next _) next])]
      (valid! (& out) "a derived address used after the loop")
      (test.assert-i64-eq
        (opt.opt-function-frame (& out))
        25
        "the address is formed ahead of the loop"))))

(define (ubound-function [lent? : bool]) : ir.CompilerIrFunction
  (irt.func
    (cat.str-cat
      "function @ubound(n=%0:i64, buf=%1:i64) -> i64 vars 16 {
       entry:\n"
      (lend lent? 13 0)
      "%2 = lt 0, %0 : i64
       branch %2, pre, exit
       pre:
       %3 = gep %1, 1 : i64
       %4 = load %3 : i64
       jump head
       head:
       %5 = phi [0, pre], [%9, latch] : i64
       bounds_check %5, %4 message \"head_ok\"
       %6 = eq %5, 3 : i64
       branch %6, arm_a, arm_b
       arm_a:
       %7 = add %5, 1 : i64
       jump latch
       arm_b:
       %8 = add %5, 5 : i64
       jump latch
       latch:
       %9 = phi [%7, arm_a], [%8, arm_b] : i64
       %10 = lt %9, %0 : i64
       branch %10, head, exit
       exit:
       %12 = phi [0, entry], [%9, latch] : i64
       return %12
       }")))

(test
  lent-value-bounds-narrow
  (for [lent (iterator.range 0 2)]
    (reset!)
    (let
      [func (ubound-function (= lent 1))]
      [_valid (valid! (& func) "input")]
      (match (opt.opt-bounds-narrow-function-pass
        (&mut (opt.opt-clone-spans-empty))
        0
        (&mut (opt.opt-use-cache-new))
        func)
        [(Result out changed)
          (valid! (& out) "a loop with a narrowed bound")
          (test.assert-true changed "the loop's bound is narrowed")]))))

;; --- facts about values -----------------------------------------------------
(define (div-function [lent? : bool]) : ir.CompilerIrFunction
  (irt.func
    (cat.str-cat
      "function @divide(d=%0:i64, p=%1:u64) -> i64 vars 8 {
       entry:
       %2 = ne %0, 0 : i64
       branch %2, body, exit
       body:\n"
      (lend lent? 4 0)
      "store_ptr %1, 0 : i64
       %3 = div 10, %0 : i64
       return %3
       exit:
       return 7
       }")))

(define (div-run [func : ir.CompilerIrFunction]) : ir.CompilerIrFunction
  (match func
    [(Function name params ret frame blocks abi cold?)
      (let
        [_addr-taken : unit
          (opt.opt-function-addr-taken-install! frame (& blocks))]
        [marked : ir.CompilerIrBlockList
          (opt.opt-divide-proofs-blocks
            (bases)
            false
            (& params)
            frame
            (& (opt.opt-sym-map-empty))
            0
            blocks)]
        (Function name params ret frame marked abi cold?))]))

(define (symbol-table [instr : ir.CompilerIrInstr] [fact : i64]) : opt.OptSymMap
  (let
    [table (imap.with-capacity 1)]
    (match instr
      [(or (Load _ (GlobalAddr name) _) (Call _ name _ _))
        (imap.insert-ref! (&mut table) (ir.compiler-ir-symbol-id name) fact)]
      [_ unit])
    (opt.opt-sym-map-from-map (& table))))

(define (mul-function [lent? : bool]) : ir.CompilerIrFunction
  (irt.func
    (cat.str-cat
      "function @multiply(n=%0:i64, p=%2:u64) -> i64 vars 8 {
       entry:
       %1 = load &@wide_power : i64\n"
      (lend lent? 4 1)
      "store_ptr %2, 3 : i64
       %3 = mul %0, %1 : i64
       return %3
       }")))

;; `alias?` calls with the lent address twice, else with the value and a copy.
(define (call-function [lent? : bool] [alias? : bool]) : ir.CompilerIrFunction
  (irt.func
    (cat.str-cat
      "function @call(x=%0:i64, p=%1:u64) -> i64 vars 8 {
       entry:
       %2 = mov %0 : i64\n"
      (lend lent? 6 0)
      "store_ptr %1, 3 : i64\n"
      (if alias?
        "%3 = call sink(%6) : i64\n%4 = call sink(%6) : i64\n"
        "%3 = call sink(%2) : i64\n%4 = call sink(%0) : i64\n")
      "%5 = add %3, %4 : i64
       return %5
       }")))

(define (call-run [func : (& ir.CompilerIrFunction)]) : ir.CompilerIrFunction
  (opt.opt-pure-call-dedupe-function-sites
    (& (symbol-table (irt.instr "%0 = call sink(1) : i64") 0))
    (& (opt.opt-pure-call-table-empty))
    (ir.clone-compiler-ir-function func)))

(test
  lent-value-facts
  (for [lent (iterator.range 0 2)]
    (reset!)
    (let
      [func (div-function (= lent 1))]
      [_valid (valid! (& func) "input")]
      [out (div-run func)]
      (finished! (& out) "a division")
      (test.assert-i64-eq (count (& out) 1) 1 "the divisor is known nonzero"))
    (reset!)
    (let
      [func (mul-function (= lent 1))]
      [_valid (valid! (& func) "input")]
      [out
        (opt.opt-const-global-mul-shift-final
          (&
            (symbol-table (irt.instr "%0 = load &@wide_power : i64") 4294967296))
          func)]
      (valid! (& out) "a multiplication")
      (test.assert-i64-eq (count (& out) 2) 1 "the multiply becomes a shift"))
    (reset!)
    (let
      [func (call-function (= lent 1) false)]
      [_valid (valid! (& func) "input")]
      [out (call-run (& func))]
      (valid! (& out) "calls")
      (test.assert-i64-eq (count (& out) 3) 1 "one call is left")))
  (test.assert-i64-eq
    (count (& (call-run (& (call-function true true)))) 3)
    1
    "two calls with one lent address read the same value"))

;; A lent operand, a lent result and storage beside them, all at once: `lent` is the
;; var the function lends, or -1. Neither turns off a rewrite.
(define (mixed-function [lent : i64]) : ir.CompilerIrFunction
  (irt.func
    (cat.str-cat
      "function @mixed(n=%0:i64) -> i64 vars 20 {
       entry:
       %1 = alloc i64
       %2 = addr_of %1 storage 1
       store_ptr %2, 5 : i64
       %3 = load &@wide_power : i64
       %4 = mul %0, %3 : i64
       %11 = bit_and %0, 7 : i64
       %12 = add %11, 1 : i64
       %5 = div %0, %12 : i64
       %6 = call sink(%0) : i64
       %7 = call sink(%0) : i64
       %8 = add %4, %5 : i64
       %9 = add %6, %7 : i64
       %10 = add %8, %9 : i64\n"
      (lend (>= lent 0) 13 lent)
      "return %10
       }")))

(test
  lent-value-operands-and-results
  (for [at (iterator.range 0 8)]
    (reset!)
    (let
      [vars : (Array i64 8) (array -1 0 3 4 5 6 7 12)]
      [lent (array-ref vars at)]
      [func (mixed-function lent)]
      [_valid (valid! (& func) "input")]
      [_installed
        (opt.opt-function-addr-taken-install!
          (opt.opt-function-frame (& func))
          (opt.opt-function-blocks (& func)))]
      [mul
        (opt.opt-const-global-mul-shift-final
          (&
            (symbol-table (irt.instr "%0 = load &@wide_power : i64") 4294967296))
          func)]
      [div (div-run mul)]
      [out (call-run (& div))]
      (finished! (& out) "three rewrites")
      (test.assert-i64-eq (count (& out) 2) 1 "the multiply becomes a shift")
      (test.assert-i64-eq (count (& out) 1) 1 "the divide needs no check")
      (test.assert-i64-eq (count (& out) 3) 1 "one call is left"))))

;; --- which value a lend may name --------------------------------------------
;; Copy propagation runs before SSA, where the source of a copy can get another
;; value while the address of the copy lives.
(test
  lent-value-copy-keeps-its-operand
  (reset!)
  (let
    [instrs
      (irt.instrs
        "%1 = mov 1 : i64
         %2 = mov %1 : i64
         %3 = lend %2 : i64
         %4 = add %2, %0 : i64
         %1 = mov 7 : i64
         %5 = load %3 : i64")]
    [rewrite (ir.compiler-ir-instr-rewrite-new)]
    [env (opt.opt-copy-env-empty)]
    (for [at (iterator.range 0 instrs.len)]
      (opt.opt-copy-instr!
        (&mut rewrite)
        (&mut env)
        (&mut (array-ref instrs.slots at))))
    (test.assert-true
      (match (& (array-ref instrs.slots 2))
        [(Lend 3 (Var 2) _) true]
        [_ false])
      "the lend names the copy, which keeps its value")
    (test.assert-true
      (match (& (array-ref instrs.slots 3))
        [(BinOp _ _ (Var 2) _ _) false]
        [_ true])
      "an ordinary reader names the source")))

;; LICM moves a lend only where its operand does not change.
(define (licm-function [inside? : bool]) : ir.CompilerIrFunction
  (irt.func
    (cat.str-cat
      "function @hoist(x=%0:i64, n=%1:i64) -> i64 vars 16 {
       entry:
       %2 = add %0, 3 : i64
       jump loop
       loop:
       %3 = phi [0, entry], [%4, loop] : i64
       %5 = phi [0, entry], [%9, loop] : i64
       %6 = mul %3, 5 : i64
       %7 = lend "
      (if inside?
        "%6"
        "%2")
      " : i64
       %8 = load %7 : i64
       %9 = add %5, %8 : i64
       %4 = add %3, 1 : i64
       %10 = lt %4, %1 : i64
       branch %10, loop, done
       done:
       return %9
       }")))

(test
  lent-value-licm
  (for [inside (iterator.range 0 2)]
    (reset!)
    (let
      [func (licm-function (= inside 1))]
      [_valid (valid! (& func) "input")]
      [out
        (match (opt.opt-licm-function-with-context-result-and-direct-call-clean
          (bases)
          (& (opt.opt-cfg-context-build (opt.opt-function-blocks (& func))))
          false
          (& (opt.opt-sym-map-empty))
          (& (opt.opt-sym-map-empty))
          (& (opt.opt-global-cell-summary-empty))
          false
          (&mut (opt.opt-use-cache-new))
          (& func)
          (& (ir.compiler-ir-representation-index-empty)))
          [(Result next _) next])]
      (valid! (& out) "a hoist")
      (test.assert-i64-eq
        (lent-in (& out) "loop")
        (if (= inside 1)
          6
          -1)
        "a value of the trip stays with its lend, another is lent once"))))

;; --- jump threading --------------------------------------------------------
;; `a` knows the branch in the merge block and jumps past it. The merge block also
;; defines %3, which both arms read and only `yes` lends: `a` brings its own 9 to `no`,
;; and the `lend` keeps naming the var it named.
(define (thread-function [lent? : bool]) : ir.CompilerIrFunction
  (irt.func
    (cat.str-cat
      "function @thread(c=%0:bool, d=%1:bool) -> i64 vars 16 {
       entry:
       branch %0, a, b
       a:
       jump merge
       b:
       jump merge
       merge:
       %5 = phi [false, a], [%1, b] : bool
       %3 = mov 9 : i64
       branch %5, yes, no
       yes:\n"
      (lend lent? 4 3)
      (if lent?
        "%6 = load %4 : i64\n"
        "%6 = mov %3 : i64\n")
      "return %6
       no:
       return %3
       }")))

(test
  lent-value-jump-threading
  (for [lent (iterator.range 0 2)]
    (reset!)
    (let
      [func (thread-function (= lent 1))]
      [_valid (valid! (& func) "input")]
      [out
        (match (opt.opt-thread-const-branch-final-pass
          (bases)
          (&mut (opt.opt-use-cache-new))
          func
          false)
          [(Result next _) next])]
      (valid! (& out) "a threaded edge")
      (test.assert-true (not (jumps? (& out) "a" "merge")) "a skips the branch")
      (test.assert-i64-eq
        (lent-in (& out) "yes")
        (if (= lent 1)
          3
          -1)
        "the lend names the merge block's var"))))

;; The address stands for the var. Two vars of one value are two owners, which `=`
;; tells apart by address, so a pass that finds the values equal may not let the
;; two lends name one var, or a constant.
(define (equal-values) : ir.CompilerIrBlockList
  (irt.blocks
    "entry:
     %1 = mov 5 : i64
     %2 = mov 5 : i64
     %3 = add %0, 1 : i64
     %4 = add %0, 1 : i64
     %5 = lend %1 : i64
     %6 = lend %2 : i64
     %7 = lend %3 : i64
     %8 = lend %4 : i64
     %9 = call far(%5, %6, %7, %8) : i64
     %10 = add %1, %3 : i64
     %11 = add %10, %4 : i64
     return %11"))

(define (names-own-vars! [blocks : ir.CompilerIrBlockList] [what : String]) : unit
  (let
    [next : i64 1]
    (for [block (ir.compiler-ir-block-list-view (& blocks))]
      (match block
        [(Block _ instrs)
          (for [at (iterator.range 0 instrs.len)]
            (match (ir.compiler-ir-instr-seq-borrow instrs at)
              [(Lend dst value _)
                (test.assert-true
                  (match value
                    [(Var var) (= var (- dst 4))]
                    [_ false])
                  (string.copy (& what)))
                (+= next 1)]
              [_ unit]))]))
    (test.assert-i64-eq next 5 what)))

(test
  lent-value-is-not-replaced-by-an-equal-one
  (reset!)
  (names-own-vars!
    (opt.opt-sccp-blocks (bases) (& (irt.params "x=%0:i64")) (equal-values))
    "sccp")
  (match (irt.func
    "function @copies(x=%0:i64) -> i64 vars 8 {
     entry:
     return %0
     }")
    [(Function name params ret _ _ abi cold?)
      (match (opt.opt-licm-function-with-context-result-and-direct-call-clean
        (bases)
        (& (opt.opt-cfg-context-build (& (equal-values))))
        false
        (& (opt.opt-sym-map-empty))
        (& (opt.opt-sym-map-empty))
        (& (opt.opt-global-cell-summary-empty))
        false
        (&mut (opt.opt-use-cache-new))
        (& (Function name params ret 12 (equal-values) abi cold?))
        (& (ir.compiler-ir-representation-index-empty)))
        [(Result (Function _ _ _ _ blocks _ _) _)
          (names-own-vars! blocks "licm")])]))

;; A replacement leaves the operand alone, a new name does not.
(test
  lent-value-rename-and-replace
  (let
    [rewrite (ir.compiler-ir-instr-rewrite-new)]
    [env
      (opt.opt-copy-env-push
        (opt.opt-copy-env-empty)
        (opt.OptCopyEntry.Copy 2 (Var 7)))]
    (test.assert-true
      (match (opt.opt-copy-subst-instr
        (&mut rewrite)
        (& env)
        (irt.instr "%3 = lend %2 : i64"))
        [(Lend 3 (Var 2) _) true]
        [_ false])
      "an equal value does not replace it")
    (test.assert-true
      (match (opt.opt-copy-rename-instr
        (&mut rewrite)
        (& env)
        (irt.instr "%3 = lend %2 : i64"))
        [(Lend 3 (Var 7) _) true]
        [_ false])
      "a new name does")))