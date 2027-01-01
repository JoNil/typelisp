;; compiler_backend_tests.tl - Selfhost backend test helpers split from production backend.
(import compiler_backend_ir_prepare as be_prepare)
(import compiler_backend_copy_thunks as be_copy)
(import compiler_backend_operands as be_operand)
(import compiler_backend_program_facts as be_facts)
(import compiler_backend_state as be_state)
(import stdlib.iterator)
(import stdlib.test)
(import compiler_x64_mir_object as mir_obj)
(import stdlib.io)
(import stdlib.arena)
(import compiler_object as cobj)
(import compiler_object_elf as elf)
(import compiler_object_layout as layout)
(import compiler_assemble_windows_x64 as windows_asm)
(import compiler_backend as backend)
(import tests.backend_mir_text as mir_text)
(import compiler_x64_mir_print as mir_print)
(import compiler_backend_debug_tables as be_debug)
(import compiler_backend_win64_unwind as be_unwind)
(import compiler_backend_simd as be_simd)
(import compiler_backend_program_data as be_data)
(import compiler_lower as lower)
(import compiler_abi as cabi)
(import compiler_abi_tests as cabi_tests)
(import compiler_regalloc as regalloc)
(import compiler_ir_types as ir)
(import compiler_ir_text as irt)
(import compiler_ast_types as ast)
(import compiler_diagnostic as cdiag)
(import compiler_optimize as opt)
(import compiler_lower_tests as lower_tests)
(import compiler_load)
(import compiler_regalloc_tests as reg_tests)
(import compiler_backend_source_tests as source_tests)
(import compiler_backend_final_tests as final_tests)
(import compiler_backend_runtime_common as runtime_common)
(import compiler_backend_runtime_linux as runtime_linux)
(import compiler_backend_runtime_windows as runtime_windows)
(import compiler_backend_test_support as test_support)
(import compiler_builtin_ids as cbi)
(import compiler_float as cfloat)
(import compiler_intern as ci)
(import compiler_owned_view as owned_view)
(import compiler_profile_state as profile_state)
(import stdlib.byte_buf_core)
(import stdlib.string)
(import compiler_str_cat as str_cat)
(import stdlib.text_buf)
(import stdlib.hashmap)
(import (hashmap.hashmap i64 i64) as backend_i64_i64_map)
(import stdlib.arena)
(import stdlib.comptime)

(define compiler-object-elf-relocation-size : i64
  24)

(define (compiler-object-elf-section-field
  [object : (& str)]
  [index : i64]
  [field : i64]) : i64
  (layout.compiler-object-layout-u32-at
    object
    (+
      (layout.compiler-object-layout-u32-at object 40)
      (+ (* index elf.compiler-object-elf-section-header-size) field))))

(define (compiler-object-data-record-end-offset
  [record : (& cobj.CompilerObjectDataRecord)]
  [offset : i64]) : i64
  (match record
    [(Label _) offset]
    [(Align align)
      (if (<= align 1)
        offset
        (let
          [rem : i64 (% offset align)]
          (if (= rem 0)
            offset
            (+ offset (- align rem)))))]
    [(Bytes bytes) (+ offset (string.string-length bytes))]
    [(String text) (+ offset (+ (string.string-length text) 1))]
    [(or (F64 _) (I64 _) (SymbolAddress _)) (+ offset 8)]
    [(Zero count) (+ offset count)]
    [(or (F32 _) (SymbolRva32 _)) (+ offset 4)]))

(unsafe
  (extern (compiler-backend-test-runtime-alloc [bytes : i64]) : i64 (:symbol "tl_alloc")))

;; Emitted-text assertions. `(asm-has? text s ...)` holds when `text` contains
;; every `s` and `(asm-lacks? text s ...)` when it contains none of them; each
;; check is one `compiler-backend-string-contains?` call, in order.
(defmacro (asm-has? [text : comptime.Expr] [needles : comptime.Expr ...]) : bool
  (let
    [checks : comptime.ExprList (comptime.expr-list-empty)]
    [i : i64 (comptime.expr-list-length needles)]
    (while (> i 0)
      (set! i (- i 1))
      (set!
        checks
        (comptime.expr-list-cons
          `(be_operand.compiler-backend-string-contains?
            ,text
            ,(comptime.expr-list-nth needles i))
          checks)))
    `(and ,@checks)))

(defmacro (asm-lacks? [text : comptime.Expr] [needles : comptime.Expr ...]) : bool
  (let
    [checks : comptime.ExprList (comptime.expr-list-empty)]
    [i : i64 (comptime.expr-list-length needles)]
    (while (> i 0)
      (set! i (- i 1))
      (set!
        checks
        (comptime.expr-list-cons
          `(not
            (be_operand.compiler-backend-string-contains?
              ,text
              ,(comptime.expr-list-nth needles i)))
          checks)))
    `(and ,@checks)))

;; `(asm-ok? result (has s ...) (lacks s ...) ...)` holds when `result` is Ok
;; and its text passes every clause in order: a `has` clause as asm-has?, a
;; `lacks` clause as asm-lacks?. An Err result fails.
(defmacro (asm-ok? [result : comptime.Expr] [clauses : comptime.Expr ...]) : bool
  (let
    [text : String (comptime.syntax-name-fresh "asm")]
    [checks : comptime.ExprList (comptime.expr-list-empty)]
    [i : i64 (comptime.expr-list-length clauses)]
    (while (> i 0)
      (set! i (- i 1))
      (match (comptime.expr-list-nth clauses i)
        [(comptime.Expr.Call head needles)
          (let
            [lacks : bool
              (match head
                [(comptime.Expr.Var name)
                  (if (string-eq name "lacks")
                    true
                    (if (string-eq name "has")
                      false
                      (comptime.comptime-error
                        "asm-ok? clauses are (has s ...) or (lacks s ...)")))]
                [_
                  (comptime.comptime-error
                    "asm-ok? clauses are (has s ...) or (lacks s ...)")])]
            [j : i64 (comptime.expr-list-length needles)]
            (while (> j 0)
              (set! j (- j 1))
              (let
                [check : comptime.Expr
                  `(be_operand.compiler-backend-string-contains?
                    ,(comptime.expr-var text)
                    ,(comptime.expr-list-nth needles j))]
                (set!
                  checks
                  (comptime.expr-list-cons
                    (if lacks
                      (comptime.expr-not check)
                      check)
                    checks)))))]
        [_
          (comptime.comptime-error
            "asm-ok? clauses are (has s ...) or (lacks s ...)")]))
    (comptime.expr-match
      result
      (comptime.match-arm-list-cons
        (comptime.match-arm
          (comptime.pattern-variant
            "be_state.ResultCompilerBackend.Ok"
            (comptime.pattern-list-cons
              (comptime.pattern-binding text)
              (comptime.pattern-list-empty)))
          (comptime.expr-list-fold-if
            checks
            (comptime.expr-bool true)
            (comptime.expr-bool false)
            true))
        (comptime.match-arm-list-cons
          (comptime.match-arm
            (comptime.pattern-variant
              "be_state.ResultCompilerBackend.Err"
              (comptime.pattern-list-cons
                (comptime.pattern-wildcard)
                (comptime.pattern-list-empty)))
            (comptime.expr-bool false))
          (comptime.match-arm-list-empty))))))

(define (compiler-backend-resetting-entry-live-session-guard-ok?) : bool
  (let
    [live-state : compiler_load.CompilerLoadSessionState
      (compiler_load.compiler-load-session-state-new)]
    [generation-before : i64 (ci.intern-generation)]
    [_select-live : unit
      (compiler_load.compiler-load-session-state-use! live-state)]
    [result : lower.ResultCompilerLower
      (test_support.compiler-backend-lower-source-for-target
        "(define (main) : i64 0)"
        (be_state.CompilerBackendTarget.Linux))]
    [generation-after : i64 (ci.intern-generation)]
    [_restore : unit (compiler_load.compiler-load-default-session-use!)]
    (and
      (= generation-before generation-after)
      (match result
        [(Err diag)
          (string.eq
            (cdiag.compiler-diagnostic-message (__tl-box-place diag))
            "compiler-backend-lower-source-for-target: standalone resetting compiler entry cannot run inside an active compiler load session")]
        [(Ok _ _ lower-owner)
          (let
            [result : bool false]
            (lower.compiler-lower-arena-state-release!
              (lower.compiler-lower-state-arenas lower-owner))
            result)]))))

(define (compiler-backend-test-emit-program-with-state
  [backend-state : be_state.CompilerBackendState]
  [target : be_state.CompilerBackendTarget]
  [program : (& program ir.CompilerIrProgram)]
  [spans : (& spans ir.CompilerSourceSpans)]
  [emit-entry : bool]) : be_state.ResultCompilerBackend
  (let
    [program : ir.CompilerIrProgram (ir.clone-compiler-ir-program program)]
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-escape spans)]
    [buf
      (try
        (mir_text.emit-program-with-state
          backend-state
          (ast.ast-node-pool-reader-type-segment-bases)
          program
          target
          (Scalar)
          spans
          emit-entry
          false
          (profile_state.compiler-profile-state-new)))]
    (Ok (text_buf.render buf))))

;; Fixture-side dense prepend. Each result owns fresh backing storage, so
;; independently built fixtures never share mutable instruction slots.
(define (compiler-backend-test-instr-seq-prepend
  [instr : ir.CompilerIrInstr]
  [rest : ir.CompilerIrInstrSeq]) : ir.CompilerIrInstrSeq
  (let
    [builder : ir.CompilerIrInstrBuilder
      (ir.compiler-ir-instr-builder-with-capacity (+ rest.len 1))]
    (ir.compiler-ir-instr-builder-push! (&mut builder) instr)
    (ir.compiler-ir-instr-builder-append-seq-range!
      (&mut builder)
      (&mut rest)
      0
      rest.len)
    (ir.compiler-ir-instr-builder-to-seq builder)))

(define (compiler-backend-test-f64-bits [text : String]) : u64
  (match (cfloat.compiler-float-parse-f64-bits text)
    [(CompilerFloatSomeBits bits) bits]
    [(CompilerFloatNoBits) 0]))

(define (compiler-backend-test-float-type-eq?
  [a : (& a ast.AstType)]
  [b : (& b ast.AstType)]) : bool
  (match a
    [(F32)
      (match b
        [(F32) true]
        [_ false])]
    [_
      (match b
        [(F32) false]
        [_ true])]))

(define (compiler-backend-test-float-seq-contains?
  [items : (& items be_state.BackendFloatSeq)]
  [ty : ast.AstType]
  [bits : u64]) : bool
  (let
    [count : i64 items.len]
    (for [index (iterator.range 0 count)]
      (let
        [entry : (& items be_state.BackendFloatEntry)
          (& (array-ref items.slots index))]
        (when
          (and
            (compiler-backend-test-float-type-eq? (& entry.ty) (& ty))
            (= entry.bits bits))
          (return true))))
    false))

(define (compiler-backend-smoke-source) : String
  "(define answer : i64 40)
(define (inc [x : i64]) : i64 (+ x 1))
(define (main) : i64
  (let
    [x : i64 (inc answer)]
    (begin
      (set! x (+ x 1))
      (while (< x 45)
        (set! x (+ x 1)))
      (if (> x 44) x 0))))")

;; SysV call with more than six integer args: args 7+ spill to the
;; stack. `add8` reads its last two (stack-passed) params, exercising both the
;; outgoing stack stores at the call and the incoming stack reads in the callee.
(define (compiler-backend-stack-int-args-source) : String
  "(define (add8
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [f : i64]
  [g : i64]
  [h : i64]) : i64
  (+ g h))
(define (main) : i64
  (+ 0 (add8 1 2 3 4 5 6 7 8)))")

;; SysV call with more than eight f64 args: xmm0..xmm7 then stack.
(define (compiler-backend-stack-f64-args-source) : String
  "(define (sum10
  [a : f64]
  [b : f64]
  [c : f64]
  [d : f64]
  [e : f64]
  [f : f64]
  [g : f64]
  [h : f64]
  [i : f64]
  [j : f64]) : f64
  (+ i j))
(define (main) : i64
  (if (< (sum10 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9.0 10.0) 20.0) 1 0))")

;; Mixed int/f64 call that exhausts both banks and spills: the integer
;; and float register indexes advance independently under System V. There are 7
;; integer args (rdi..r9 then one stacked) and 9 f64 args (xmm0..xmm7 then one
;; stacked); `mix` returns the sum of the two stack-passed args.
(define (compiler-backend-stack-mixed-args-source) : String
  "(define (mix
  [i0 : i64]
  [i1 : i64]
  [i2 : i64]
  [i3 : i64]
  [i4 : i64]
  [i5 : i64]
  [i6 : i64]
  [f0 : f64]
  [f1 : f64]
  [f2 : f64]
  [f3 : f64]
  [f4 : f64]
  [f5 : f64]
  [f6 : f64]
  [f7 : f64]
  [f8 : f64]) : i64
  (+ i6 (if (< f8 100.0) 1 0)))
(define (main) : i64
  (+ 0 (mix 1 2 3 4 5 6 7 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9.0)))")

;; RUN-LEVEL witness source: a self-contained program that exercises all
;; three spill paths (integer, f64, and mixed) and returns 96 only when every
;; stack-passed argument arrives with the correct value and ordering. Emitted by
;; the stack-args fixture, then assembled, linked, and run by the integration
;; suite. `add8` returns g*10+h (78) so a swapped/wrong-offset int stack arg
;; changes the result; `f10check` checks the two spilled xmm-overflow floats
;; (1); `mixcheck` keeps the integer and float banks independent and returns the
;; spilled integer (17) only when the spilled float carries its value. 78+1+17.
(define (compiler-backend-stack-args-fixture-source) : String
  "(define (add8
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [f : i64]
  [g : i64]
  [h : i64]) : i64
  (+ (* g 10) h))
(define (f10check
  [a : f64]
  [b : f64]
  [c : f64]
  [d : f64]
  [e : f64]
  [f : f64]
  [g : f64]
  [h : f64]
  [i : f64]
  [j : f64]) : i64
  (if
    (if (< 8.5 i)
      (if (< i 9.5)
        (if (< 9.5 j) (< j 10.5) false)
        false)
      false)
    1
    0))
(define (mixcheck
  [i0 : i64]
  [i1 : i64]
  [i2 : i64]
  [i3 : i64]
  [i4 : i64]
  [i5 : i64]
  [i6 : i64]
  [f0 : f64]
  [f1 : f64]
  [f2 : f64]
  [f3 : f64]
  [f4 : f64]
  [f5 : f64]
  [f6 : f64]
  [f7 : f64]
  [f8 : f64]) : i64
  (if (if (< 8.5 f8) (< f8 9.5) false) i6 0))
(define (main) : i64
  (+
    (add8 1 2 3 4 5 6 7 8)
    (+
      (f10check 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9.0 10.0)
      (mixcheck 11 12 13 14 15 16 17 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9.0))))")

(define (compiler-backend-stack-args-fixture-emit
  [target : be_state.CompilerBackendTarget]) : be_state.ResultCompilerBackend
  (mir_text.emit-source-for-target
    (compiler-backend-stack-args-fixture-source)
    target))

(define (compiler-backend-direct-tail-call-source) : String
  "(define (finish [x : i64] [y : i64]) : i64 (+ x y))
(define (step [x : i64] [y : i64]) : i64
  (finish x y))
(define (main) : i64
  (step 20 22))")

(define (compiler-backend-direct-tail-call-reordered-source) : String
  "(define (finish [x : i64] [y : i64]) : i64 (+ x y))
(define (step [x : i64] [y : i64]) : i64
  (finish y x))
(define (main) : i64
  (step 20 22))")

(define (compiler-backend-direct-tail-call-duplicated-source) : String
  "(define (finish [x : i64] [y : i64]) : i64 (+ x y))
(define (step [x : i64] [y : i64]) : i64
  (finish x x))
(define (main) : i64
  (step 20 22))")

(define (compiler-backend-direct-tail-call-nontrivial-source) : String
  "(define (finish [x : i64] [y : i64]) : i64 (+ x y))
(define (step [x : i64] [y : i64]) : i64
  (let [z : i64 (+ x 1)]
    (finish z y)))
(define (main) : i64
  (step 19 22))")

(define (compiler-backend-direct-tail-call-f64-source) : String
  "(define (finishf [x : f64] [y : f64]) : f64 (+ x y))
(define (stepf [x : f64] [y : f64]) : f64
  (finishf x y))
(define (main) : i64
  (if (< (stepf 20.0 22.0) 43.0) 42 1))")

(define (compiler-backend-direct-tail-call-stack-source) : String
  "(define (finishstack
  [n : i64]
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [f : i64]
  [acc : i64]) : i64
  (+ n (+ a (+ b (+ c (+ d (+ e (+ f acc))))))))
(define (stepstack
  [n : i64]
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [f : i64]
  [acc : i64]) : i64
  (finishstack n a b c d e acc f))
(define (main) : i64
  (stepstack 1 2 3 4 5 6 7 14))")

(define (compiler-backend-direct-tail-call-mixed-source) : String
  "(define (finishmixed
  [i0 : i64]
  [i1 : i64]
  [i2 : i64]
  [i3 : i64]
  [i4 : i64]
  [i5 : i64]
  [i6 : i64]
  [f0 : f64]
  [f1 : f64]
  [f2 : f64]
  [f3 : f64]
  [f4 : f64]
  [f5 : f64]
  [f6 : f64]
  [f7 : f64]
  [f8 : f64]) : i64
  (if (< f8 9.5) i6 0))
(define (stepmixed
  [i0 : i64]
  [i1 : i64]
  [i2 : i64]
  [i3 : i64]
  [i4 : i64]
  [i5 : i64]
  [i6 : i64]
  [f0 : f64]
  [f1 : f64]
  [f2 : f64]
  [f3 : f64]
  [f4 : f64]
  [f5 : f64]
  [f6 : f64]
  [f7 : f64]
  [f8 : f64]) : i64
  (finishmixed i0 i1 i2 i3 i4 i5 i6 f0 f1 f2 f3 f4 f5 f6 f7 f8))
(define (main) : i64
  (stepmixed 1 2 3 4 5 6 42 1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9.0))")

(define (compiler-backend-indirect-tail-call-source) : String
  "(define (finish [x : i64]) : i64 x)
(define (step [f : (-> i64 i64)] [x : i64]) : i64
  (f x))
(define (main) : i64
  (step finish 42))")

(define (compiler-backend-indirect-tail-call-stack-source) : String
  "(define (finish6
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [f : i64]) : i64
  (+ a (+ b (+ c (+ d (+ e f))))))
(define (step6
  [fn : (-> i64 i64 i64 i64 i64 i64 i64)]
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [f : i64]) : i64
  (fn a b c d e f))
(define (main) : i64
  (step6 finish6 1 2 3 4 5 27))")

(define (compiler-backend-raw-pointer-fixture-source) : String
  "(unsafe (extern (tl_alloc [arg0 : i64]) : (MutPtr u8)))

(define (write-i64 [p : (MutPtr i64)] [offset : i64] [value : i64]) : unit
  (unsafe
    (ptr-write! (ptr-offset p offset) value)))

(define (read-i64 [p : (MutPtr i64)] [offset : i64]) : i64
  (unsafe
    (ptr-read (ptr-offset (ptr-cast p : (Ptr i64)) offset))))

(define (zero-address-ok?) : bool
  (unsafe
    (= (ptr->int (ptr-null : (Ptr u8))) (cast 0 : u64))))

(define (zero-roundtrip-ok?) : bool
  (ptr-null? (unsafe (int->ptr 0 : (Ptr u8)))))

(define (main) : i64
  (let
    [keep : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (let
      [bytes : (MutPtr u8) (unsafe (tl_alloc 24))]
      (let
        [items : (MutPtr i64) (unsafe (ptr-cast bytes : (MutPtr i64)))]
        (begin
          (set! (array-ref keep 0) 0)
          (write-i64 items 0 7)
          (write-i64 items 1 35)
          (write-i64 items 2 100)
          (if (ptr-null? items)
            1
            (if (zero-roundtrip-ok?)
              (if (zero-address-ok?)
                (if (= (read-i64 items 2) 100)
                  (+ (+ (read-i64 items 0) (read-i64 items 1)) (array-ref keep 0))
                  2)
                3)
              4)))))))")

(define (compiler-backend-raw-pointer-fixture-emit
  [target : be_state.CompilerBackendTarget]) : be_state.ResultCompilerBackend
  (mir_text.emit-source-for-target
    (compiler-backend-raw-pointer-fixture-source)
    target))

(define (compiler-backend-atomic-intrinsic-source) : String
  "(define (load64 [p : (MutPtr i64)]) : i64
  (unsafe (atomic-load p)))

(define (store64 [p : (MutPtr i64)] [value : i64]) : unit
  (unsafe (atomic-store! p value)))

(define (add64 [p : (MutPtr i64)] [value : i64]) : unit
  (unsafe (atomic-add! p value)))

(define (fetch64 [p : (MutPtr i64)] [value : i64]) : i64
  (unsafe (atomic-fetch-add! p value)))

(define (cas64 [p : (MutPtr i64)] [expected : i64] [value : i64]) : i64
  (unsafe (atomic-cas! p expected value)))

(define (load32 [p : (MutPtr u32)]) : u32
  (unsafe (atomic-load p)))

(define (store32 [p : (MutPtr u32)] [value : u32]) : unit
  (unsafe (atomic-store! p value)))

(define (add32 [p : (MutPtr u32)] [value : u32]) : unit
  (unsafe (atomic-add! p value)))

(define (fetch32 [p : (MutPtr u32)] [value : u32]) : u32
  (unsafe (atomic-fetch-add! p value)))

(define (cas32 [p : (MutPtr u32)] [expected : u32] [value : u32]) : u32
  (unsafe (atomic-cas! p expected value)))

(define (main) : i64
  (let
    [cell64 : i64 0]
    [cell32 : u32 (cast 0 : u32)]
    [p64 : (MutPtr i64) (unsafe (ptr-addr-of cell64))]
    [p32 : (MutPtr u32) (unsafe (ptr-addr-of cell32))]
    (begin
      (store64 p64 1)
      (add64 p64 2)
      (fetch64 p64 3)
      (cas64 p64 6 7)
      (load64 p64)
      (store32 p32 (cast 1 : u32))
      (add32 p32 (cast 2 : u32))
      (fetch32 p32 (cast 3 : u32))
      (cas32 p32 (cast 6 : u32) (cast 7 : u32))
      (load32 p32)
      0)))")

(define (compiler-backend-atomic-no-helper-calls? [asm : (& asm str)]) : bool
  (asm-lacks?
    asm
    "    call tl_atomic_i64_load_ptr\n"
    "    call tl_atomic_i64_store_ptr\n"
    "    call tl_atomic_i64_add_ptr\n"
    "    call tl_atomic_i64_fetch_add_ptr\n"
    "    call tl_atomic_i64_cas_ptr\n"
    "    call tl_atomic_i32_load_ptr\n"
    "    call tl_atomic_i32_store_ptr\n"
    "    call tl_atomic_i32_add_ptr\n"
    "    call tl_atomic_i32_fetch_add_ptr\n"
    "    call tl_atomic_i32_cas_ptr\n"))

(define (compiler-backend-atomic-count-at-least?
  [asm : (& asm str)]
  [needle : String]
  [want : i64]) : bool
  (>= (test_support.compiler-backend-string-count asm needle) want))

(define (compiler-backend-atomic-intrinsic-linux-asm-ok? [asm : String]) : bool
  (and
    (compiler-backend-atomic-no-helper-calls? asm)
    (compiler-backend-atomic-count-at-least? asm "    movq (%rdi), %rax\n" 1)
    (compiler-backend-atomic-count-at-least? asm "    xchgq %rsi, (%rdi)\n" 1)
    (compiler-backend-atomic-count-at-least?
      asm
      "    lock addq %rsi, (%rdi)\n"
      1)
    (compiler-backend-atomic-count-at-least?
      asm
      "    lock xaddq %rax, (%rdi)\n"
      1)
    (compiler-backend-atomic-count-at-least?
      asm
      "    lock cmpxchgq %rdx, (%rdi)\n"
      1)
    (compiler-backend-atomic-count-at-least? asm "    movl (%rdi), %eax\n" 1)
    (compiler-backend-atomic-count-at-least? asm "    xchgl %esi, (%rdi)\n" 1)
    (compiler-backend-atomic-count-at-least?
      asm
      "    lock addl %esi, (%rdi)\n"
      1)
    (compiler-backend-atomic-count-at-least?
      asm
      "    lock xaddl %eax, (%rdi)\n"
      1)
    (compiler-backend-atomic-count-at-least?
      asm
      "    lock cmpxchgl %edx, (%rdi)\n"
      1)))

(define (compiler-backend-atomic-intrinsic-windows-asm-ok? [asm : String]) : bool
  (and
    (compiler-backend-atomic-no-helper-calls? asm)
    (compiler-backend-atomic-count-at-least? asm "    movq (%rcx), %rax\n" 1)
    (compiler-backend-atomic-count-at-least? asm "    xchgq %rdx, (%rcx)\n" 1)
    (compiler-backend-atomic-count-at-least?
      asm
      "    lock addq %rdx, (%rcx)\n"
      1)
    (compiler-backend-atomic-count-at-least?
      asm
      "    lock xaddq %rax, (%rcx)\n"
      1)
    (compiler-backend-atomic-count-at-least?
      asm
      "    lock cmpxchgq %r8, (%rcx)\n"
      1)
    (compiler-backend-atomic-count-at-least? asm "    movl (%rcx), %eax\n" 1)
    (compiler-backend-atomic-count-at-least? asm "    xchgl %edx, (%rcx)\n" 1)
    (compiler-backend-atomic-count-at-least?
      asm
      "    lock addl %edx, (%rcx)\n"
      1)
    (compiler-backend-atomic-count-at-least?
      asm
      "    lock xaddl %eax, (%rcx)\n"
      1)
    (compiler-backend-atomic-count-at-least?
      asm
      "    lock cmpxchgl %r8d, (%rcx)\n"
      1)))

(define (compiler-backend-atomic-intrinsic-shape-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-atomic-intrinsic-source)
    (be_state.CompilerBackendTarget.Linux))
    [(Ok linux-asm)
      (match (mir_text.emit-source-for-target
        (compiler-backend-atomic-intrinsic-source)
        (be_state.CompilerBackendTarget.Windows))
        [(Ok windows-asm)
          (and
            (compiler-backend-atomic-intrinsic-linux-asm-ok? linux-asm)
            (compiler-backend-atomic-intrinsic-windows-asm-ok? windows-asm))]
        [(Err _) false])]
    [(Err _) false]))

(define (compiler-backend-volatile-intrinsic-source) : String
  "(define (load64 [p : (Ptr i64)]) : i64
  (unsafe
    (begin
      (volatile-load p)
      (volatile-load p))))

(define (store64 [p : (MutPtr i64)] [value : i64]) : unit
  (unsafe (volatile-store! p value)))

(define (load32 [p : (Ptr u32)]) : u32
  (unsafe
    (begin
      (volatile-load p)
      (volatile-load p))))

(define (store32 [p : (MutPtr u32)] [value : u32]) : unit
  (unsafe (volatile-store! p value)))

(define (main) : i64
  (let
    [cell64 : i64 0]
    [cell32 : u32 (cast 0 : u32)]
    [p64 : (MutPtr i64) (unsafe (ptr-addr-of cell64))]
    [p32 : (MutPtr u32) (unsafe (ptr-addr-of cell32))]
    (begin
      (store64 p64 1)
      (load64 (unsafe (ptr-cast p64 : (Ptr i64))))
      (store32 p32 (cast 1 : u32))
      (load32 (unsafe (ptr-cast p32 : (Ptr u32))))
      0)))")

(define (compiler-backend-volatile-no-helper-calls? [asm : (& asm str)]) : bool
  (asm-lacks?
    asm
    "    call tl_volatile_i64_load_ptr\n"
    "    call tl_volatile_i64_store_ptr\n"
    "    call tl_volatile_i32_load_ptr\n"
    "    call tl_volatile_i32_store_ptr\n"))

;; The runtime itself uses `xchgq`, so only the program's functions are searched.
(define (compiler-backend-volatile-function-ok?
  [asm : (& asm str)]
  [symbol : String]
  [instr : (& str)]) : bool
  (let
    [body : String (compiler-backend-asm-function-body asm symbol)]
    (and (asm-has? body instr) (asm-lacks? body "    xchgq " "    xchgl "))))

(define (compiler-backend-volatile-intrinsic-linux-asm-ok? [asm : String]) : bool
  (and
    (compiler-backend-volatile-no-helper-calls? asm)
    (compiler-backend-atomic-count-at-least? asm "    movq (%rdi), %rax\n" 2)
    (compiler-backend-atomic-count-at-least? asm "    movq %rsi, (%rdi)\n" 1)
    (compiler-backend-atomic-count-at-least? asm "    movl (%rdi), %eax\n" 2)
    (compiler-backend-atomic-count-at-least? asm "    movl %esi, (%rdi)\n" 1)
    (compiler-backend-volatile-function-ok?
      asm
      "_tl_store64"
      "    movq %rsi, (%rdi)\n")
    (compiler-backend-volatile-function-ok?
      asm
      "_tl_store32"
      "    movl %esi, (%rdi)\n")
    (compiler-backend-volatile-function-ok?
      asm
      "_tl_load64"
      "    movq (%rdi), %rax\n")
    (compiler-backend-volatile-function-ok?
      asm
      "_tl_load32"
      "    movl (%rdi), %eax\n")
    (compiler-backend-volatile-function-ok? asm "main" "    ret\n")))

(define (compiler-backend-volatile-intrinsic-windows-asm-ok? [asm : String]) : bool
  (and
    (compiler-backend-volatile-no-helper-calls? asm)
    (compiler-backend-atomic-count-at-least? asm "    movq (%rcx), %rax\n" 2)
    (compiler-backend-atomic-count-at-least? asm "    movq %rdx, (%rcx)\n" 1)
    (compiler-backend-atomic-count-at-least? asm "    movl (%rcx), %eax\n" 2)
    (compiler-backend-atomic-count-at-least? asm "    movl %edx, (%rcx)\n" 1)
    (compiler-backend-volatile-function-ok?
      asm
      "_tl_store64"
      "    movq %rdx, (%rcx)\n")
    (compiler-backend-volatile-function-ok?
      asm
      "_tl_store32"
      "    movl %edx, (%rcx)\n")
    (compiler-backend-volatile-function-ok?
      asm
      "_tl_load64"
      "    movq (%rcx), %rax\n")
    (compiler-backend-volatile-function-ok?
      asm
      "_tl_load32"
      "    movl (%rcx), %eax\n")
    (compiler-backend-volatile-function-ok? asm "main" "    ret\n")))

(define (compiler-backend-volatile-intrinsic-shape-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-volatile-intrinsic-source)
    (be_state.CompilerBackendTarget.Linux))
    [(Ok linux-asm)
      (match (mir_text.emit-source-for-target
        (compiler-backend-volatile-intrinsic-source)
        (be_state.CompilerBackendTarget.Windows))
        [(Ok windows-asm)
          (and
            (compiler-backend-volatile-intrinsic-linux-asm-ok? linux-asm)
            (compiler-backend-volatile-intrinsic-windows-asm-ok? windows-asm))]
        [(Err _) false])]
    [(Err _) false]))

(define (compiler-backend-runtime-atomic-wrapper-source) : String
  "(module stdlib.runtime)

(unsafe
  (define (atomic-i64-load-ptr [ptr : (Ptr i64)])
    : i64
    (unsafe (atomic-load ptr))))

(unsafe
  (define (atomic-i64-store-ptr! [ptr : (MutPtr i64)] [value : i64])
    : unit
    (unsafe (atomic-store! ptr value))))

(unsafe
  (define (atomic-i64-add-ptr! [ptr : (MutPtr i64)] [delta : i64])
    : unit
    (unsafe (atomic-add! ptr delta))))

(unsafe
  (define (atomic-i64-fetch-add-ptr!
    [ptr : (MutPtr i64)]
    [delta : i64])
    : i64
    (unsafe (atomic-fetch-add! ptr delta))))

(unsafe
  (define (atomic-i64-cas-ptr!
    [ptr : (MutPtr i64)]
    [expected : i64]
    [new-value : i64])
    : i64
    (unsafe (atomic-cas! ptr expected new-value))))

(unsafe
  (define (atomic-i32-load-ptr [ptr : (Ptr i32)])
    : i32
    (unsafe (atomic-load ptr))))

(unsafe
  (define (atomic-i32-store-ptr! [ptr : (MutPtr i32)] [value : i32])
    : unit
    (unsafe (atomic-store! ptr value))))

(unsafe
  (define (atomic-i32-add-ptr! [ptr : (MutPtr i32)] [delta : i32])
    : unit
    (unsafe (atomic-add! ptr delta))))

(unsafe
  (define (atomic-i32-fetch-add-ptr!
    [ptr : (MutPtr i32)]
    [delta : i32])
    : i32
    (unsafe (atomic-fetch-add! ptr delta))))

(unsafe
  (define (atomic-i32-cas-ptr!
    [ptr : (MutPtr i32)]
    [expected : i32]
    [new-value : i32])
    : i32
    (unsafe (atomic-cas! ptr expected new-value))))

(define (atomic-wrapper-root
  [p64 : (MutPtr i64)]
  [p32 : (MutPtr i32)])
  : i64
  (unsafe
    (begin
      (atomic-i64-load-ptr (ptr-cast p64 : (Ptr i64)))
      (atomic-i64-store-ptr! p64 0)
      (atomic-i64-add-ptr! p64 1)
      (atomic-i64-fetch-add-ptr! p64 1)
      (atomic-i64-cas-ptr! p64 1 2)
      (atomic-i32-load-ptr (ptr-cast p32 : (Ptr i32)))
      (atomic-i32-store-ptr! p32 (cast 0 : i32))
      (atomic-i32-add-ptr! p32 (cast 1 : i32))
      (atomic-i32-fetch-add-ptr! p32 (cast 1 : i32))
      (atomic-i32-cas-ptr! p32 (cast 1 : i32) (cast 2 : i32))
      42)))

(define (main) : i64
  (let
    [items64 : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [items32 : (__tl_dyn-array i32) (__tl_make-array i32 1)]
    (atomic-wrapper-root
      (unsafe (__tl_array-data items64))
      (unsafe (__tl_array-data items32)))))")

(define (compiler-backend-emit-runtime-atomic-wrapper-source
  [target : be_state.CompilerBackendTarget]) : be_state.ResultCompilerBackend
  (match (lower_tests.lower-compiler-stdlib-source-with-mode
    "stdlib/runtime.tl"
    (& (compiler-backend-runtime-atomic-wrapper-source))
    (backend.compiler-backend-lower-mode-for-target target (Scalar)))
    [(Ok program spans lower-owner)
      (let
        [result : be_state.ResultCompilerBackend
          (compiler-backend-emit-program-with-spans-for-target-and-entry
            program
            spans
            target
            false)]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        result)]
    [(Err diag) (Err diag)]))

(define (compiler-backend-runtime-atomic-linux-wrapper-asm-ok? [asm : String]) : bool
  (asm-has?
    asm
    "tl_atomic_i64_load_ptr:\n    movq (%rdi), %rax\n    ret\n"
    "tl_atomic_i64_store_ptr:\n    xchgq %rsi, (%rdi)\n    ret\n"
    "tl_atomic_i64_add_ptr:\n    lock addq %rsi, (%rdi)\n    ret\n"
    "tl_atomic_i64_fetch_add_ptr:\n    movq %rsi, %rax\n    lock xaddq %rax, (%rdi)\n    ret\n"
    "tl_atomic_i64_cas_ptr:\n    movq %rsi, %rax\n    lock cmpxchgq %rdx, (%rdi)\n    ret\n"
    "tl_atomic_i32_load_ptr:\n    movl (%rdi), %eax\n    movslq %eax, %rax\n    ret\n"
    "tl_atomic_i32_store_ptr:\n    xchgl %esi, (%rdi)\n    ret\n"
    "tl_atomic_i32_add_ptr:\n    lock addl %esi, (%rdi)\n    ret\n"
    "tl_atomic_i32_fetch_add_ptr:\n    movl %esi, %eax\n    lock xaddl %eax, (%rdi)\n    movslq %eax, %rax\n    ret\n"
    "tl_atomic_i32_cas_ptr:\n    movl %esi, %eax\n    lock cmpxchgl %edx, (%rdi)\n    movslq %eax, %rax\n    ret\n"))

(define (compiler-backend-runtime-atomic-windows-wrapper-asm-ok? [asm : String]) : bool
  (asm-has?
    asm
    "tl_atomic_i64_load_ptr:\n    movq (%rcx), %rax\n    ret\n"
    "tl_atomic_i64_store_ptr:\n    xchgq %rdx, (%rcx)\n    ret\n"
    "tl_atomic_i64_add_ptr:\n    lock addq %rdx, (%rcx)\n    ret\n"
    "tl_atomic_i64_fetch_add_ptr:\n    movq %rdx, %rax\n    lock xaddq %rax, (%rcx)\n    ret\n"
    "tl_atomic_i64_cas_ptr:\n    movq %rdx, %rax\n    lock cmpxchgq %r8, (%rcx)\n    ret\n"
    "tl_atomic_i32_load_ptr:\n    movl (%rcx), %eax\n    movslq %eax, %rax\n    ret\n"
    "tl_atomic_i32_store_ptr:\n    xchgl %edx, (%rcx)\n    ret\n"
    "tl_atomic_i32_add_ptr:\n    lock addl %edx, (%rcx)\n    ret\n"
    "tl_atomic_i32_fetch_add_ptr:\n    movl %edx, %eax\n    lock xaddl %eax, (%rcx)\n    movslq %eax, %rax\n    ret\n"
    "tl_atomic_i32_cas_ptr:\n    movl %edx, %eax\n    lock cmpxchgl %r8d, (%rcx)\n    movslq %eax, %rax\n    ret\n"))

(define (compiler-backend-runtime-atomic-wrapper-asm-ok?) : bool
  (match (compiler-backend-emit-runtime-atomic-wrapper-source
    (be_state.CompilerBackendTarget.Linux))
    [(Ok linux-asm)
      (match (compiler-backend-emit-runtime-atomic-wrapper-source
        (be_state.CompilerBackendTarget.Windows))
        [(Ok windows-asm)
          (and
            (compiler-backend-runtime-atomic-linux-wrapper-asm-ok? linux-asm)
            (compiler-backend-runtime-atomic-windows-wrapper-asm-ok?
              windows-asm))]
        [(Err _) false])]
    [(Err _) false]))

(define (compiler-backend-runtime-tls-wrapper-source) : String
  "(define (runtime-tls-current-arena) : i64
  (tls-current-arena))

(unsafe
  (define (runtime-tls-current-arena-set! [arena : i64]) : unit
    (unsafe
      (tls-current-arena-set! arena))))

(define (main) : i64
  (let
    [home : i64 (runtime-tls-current-arena)]
    (begin
      (unsafe (runtime-tls-current-arena-set! home))
      home)))")

(define (compiler-backend-emit-runtime-tls-wrapper-source
  [target : be_state.CompilerBackendTarget]
  [emit-entry : bool]) : be_state.ResultCompilerBackend
  (match (lower.lower-compiler-source-with-path-mode
    "stdlib/runtime.tl"
    (compiler-backend-runtime-tls-wrapper-source)
    (backend.compiler-backend-lower-mode-for-target target (Scalar)))
    [(Ok program spans lower-owner)
      (let
        [result : be_state.ResultCompilerBackend
          (compiler-backend-emit-program-with-spans-for-target-and-entry
            program
            spans
            target
            emit-entry)]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        result)]
    [(Err diag) (Err diag)]))

(define (compiler-backend-runtime-tls-wrapper-asm-ok?) : bool
  (and
    (asm-ok?
      (compiler-backend-emit-runtime-tls-wrapper-source
        (be_state.CompilerBackendTarget.Linux)
        false)
      (has
        "    movq %fs:tl_current_arena@tpoff, %rax\n"
        "    movq %rdi, %fs:tl_current_arena@tpoff\n")
      (lacks
        "    call tl_tls_current_arena_load\n"
        "    call tl_tls_current_arena_store\n"))
    (asm-ok?
      (compiler-backend-emit-runtime-tls-wrapper-source
        (be_state.CompilerBackendTarget.Windows)
        true)
      (has "    movq %gs:0x28, %rax\n" "    movq %rcx, %gs:0x28\n")
      (lacks
        "    call tl_tls_current_arena_load\n"
        "    call tl_tls_current_arena_store\n"
        "    call tl_arena_current\n"
        "    call tl_arena_set\n"))
    (asm-ok?
      (compiler-backend-emit-runtime-tls-wrapper-source
        (be_state.CompilerBackendTarget.Windows)
        false)
      (has "    call tl_arena_current\n" "    call tl_arena_set\n")
      (lacks
        "%gs:0x28"
        "    call tl_tls_current_arena_load\n"
        "    call tl_tls_current_arena_store\n"))))

(define (compiler-backend-string-source) : String
  "(define greeting : String \"hi\")
(define (greet) : String \"hi\")
(define (main) : i64 (length (greet)))")

(define (compiler-backend-aggregate-source) : String
  "(defstruct Point (x i64) (y i64))
(defenum Shape (Nothing) (Circle i64) (Pair Point))
(define (make-point [x : i64] [y : i64]) : Point
  (Point x y))
(define (get-y [p : Point]) : i64
  p.y)
(define (make-none) : Shape
  Nothing)
(define (make-none-call) : Shape
  (Nothing))
(define (make-circle [r : i64]) : Shape
  (Circle r))
(define (make-pair [x : i64]) : Shape
  (Pair (Point x (+ x 1))))
(define (main) : i64
  (get-y (make-point 20 22)))")

(define (compiler-backend-enum-match-source) : String
  "(defenum Maybe (None) (Some i64))
(define (score [m : Maybe]) : i64
  (match m
    [None 0]
    [(Some v) v]))
(define (main) : i64
  (score (Some 42)))")

(define (compiler-backend-never-branch-register-group-source) : String
  "(unsafe (extern (fail) : never))
(defenum Token (TInt i64) (TPlus) (TEnd))
(define (single [c : char]) : Token
  (if (= c '+')
    TPlus
    (begin
      (unsafe (fail))
      TEnd)))
(define (main) : i64
  (match (single '+')
    [TPlus 42]
    [_ 0]))")

(define (compiler-backend-regalloc-source) : String
  "(define (calc [a : i64] [b : i64]) : i64
  (let
    [x : i64 (+ a b)]
    [y : i64 (* x 2)]
    (+ y x)))
(define (main) : i64
  (calc 10 5))")

(define (compiler-backend-callee-save-source) : String
  "(define (heavy
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [f : i64]) : i64
  (let
    [v0 : i64 (+ a 1)]
    [v1 : i64 (+ b 2)]
    [v2 : i64 (+ c 3)]
    [v3 : i64 (+ d 4)]
    [v4 : i64 (+ e 5)]
    [v5 : i64 (+ f 6)]
    (+ v0 (+ v1 (+ v2 (+ v3 (+ v4 v5)))))))
(define (main) : i64
  (heavy 1 2 3 4 5 6))")

(define (compiler-backend-regalloc-f64-source) : String
  "(define (sum) : f64
  (let
    [a : f64 1.5]
    [b : f64 2.5]
    (+ a b)))
(define (main) : i64 (cast (sum) : i64))")

(define (compiler-backend-smoke-function-symbol-ok? [asm : (& asm str)]) : bool
  (or (asm-has? asm ".globl _tl_inc") (asm-has? asm ".globl _tl_f")))

(define (compiler-backend-smoke-function-call-ok? [asm : (& asm str)]) : bool
  (or (asm-has? asm "    call _tl_inc") (asm-has? asm "    call _tl_f")))

(define (compiler-backend-call-or-jmp-ok? [asm : (& asm str)] [symbol : String]) : bool
  (or
    (let
      [needle (str_cat.str-cat "    call " symbol "\n")]
      (asm-has? asm needle))
    (let
      [needle (str_cat.str-cat "    jmp " symbol "\n")]
      (asm-has? asm needle))))

(define (compiler-backend-asm-ok? [asm : String]) : bool
  (and
    (and
      (asm-has? asm ".data\n")
      (asm-has? asm ".text\n")
      (asm-has? asm ".globl _tl_start\n")
      (asm-has? asm "_tl_start:\n")
      (asm-has? asm "main:\n")
      (compiler-backend-smoke-function-symbol-ok? asm)
      (or (asm-has? asm "_tl_inc") (asm-has? asm "_tl_f"))
      (compiler-backend-smoke-function-call-ok? asm))
    (and
      (asm-has? asm "    jg .Lf2_while_body.1\n")
      ;; Either arm of the `if` may follow its test.
      (or
        (asm-has? asm "    jge .Lf2_if_else.4\n")
        (asm-has? asm "    jl .Lf2_if_then.3\n"))
      (asm-has? asm "    jmp .Lf2_while_header.0\n")
      true)))

(define (compiler-backend-alloc-generic-call-text [size : i64] [reg : String]) : String
  (str_cat.str-cat
    "    movq $"
    (string.int->string size)
    ", "
    reg
    "\n    call tl_alloc\n"
    ""))

(define (compiler-backend-alloc-fixed-call-text [size : i64]) : String
  (str_cat.str-cat "    call .L_tl_alloc" (string.int->string size) "\n"))

(define (compiler-backend-string-contains-inline-alloc-size?
  [asm : (& asm str)]
  [size : i64]) : bool
  (if (and (> size 0) (<= size 64) (= (% size 8) 0))
    (and
      (let
        [needle
          (str_cat.str-cat "    leaq " (string.int->string size) "(%rax), ")]
        (asm-has? asm needle))
      (let
        [needle
          (str_cat.str-cat
            "_slow:\n    call .L_tl_alloc"
            (string.int->string size)
            "\n")]
        (asm-has? asm needle)))
    false))

(define (compiler-backend-string-contains-alloc-size?
  [asm : (& asm str)]
  [size : i64]) : bool
  (or
    (let
      [needle (compiler-backend-alloc-generic-call-text size "%rdi")]
      (asm-has? asm needle))
    (let
      [needle (compiler-backend-alloc-generic-call-text size "%rcx")]
      (asm-has? asm needle))
    (let
      [needle (compiler-backend-alloc-fixed-call-text size)]
      (asm-has? asm needle))
    (compiler-backend-string-contains-inline-alloc-size? asm size)))

;; `tl_alloc` calls of the program: the slow path of the Linux runtime's
;; `tl_alloc_zeroed` has one of its own.
(define (compiler-backend-tl-alloc-call-count [asm : (& asm str)]) : i64
  (-
    (test_support.compiler-backend-string-count asm "    call tl_alloc\n")
    (test_support.compiler-backend-string-count
      asm
      ".L_tl_alloc_zeroed_slow:\n    pushq %rdx\n    call tl_alloc\n")))

(define (compiler-backend-alloc-call-count [asm : (& asm str)]) : i64
  (+
    (+
      (compiler-backend-tl-alloc-call-count asm)
      (test_support.compiler-backend-string-count
        asm
        "    call tl_alloc_zeroed\n"))
    (+
      (test_support.compiler-backend-string-count asm "    call .L_tl_alloc8\n")
      (+
        (test_support.compiler-backend-string-count
          asm
          "    call .L_tl_alloc16\n")
        (+
          (test_support.compiler-backend-string-count
            asm
            "    call .L_tl_alloc24\n")
          (+
            (test_support.compiler-backend-string-count
              asm
              "    call .L_tl_alloc32\n")
            (+
              (test_support.compiler-backend-string-count
                asm
                "    call .L_tl_alloc40\n")
              (+
                (test_support.compiler-backend-string-count
                  asm
                  "    call .L_tl_alloc48\n")
                (+
                  (test_support.compiler-backend-string-count
                    asm
                    "    call .L_tl_alloc56\n")
                  (test_support.compiler-backend-string-count
                    asm
                    "    call .L_tl_alloc64\n"))))))))))

(define (compiler-backend-source-ok? [src : String]) : bool
  (match (mir_text.emit-source src)
    [(Ok asm) (compiler-backend-asm-ok? asm)]
    [(Err _) false]))

(define (compiler-backend-final-buffer-object
  [result : (& be_state.ResultCompilerBackendBuffer)]
  [target : be_state.CompilerBackendTarget]) : source_tests.ResultAssembly
  (match result
    [(Ok buffer)
      (let
        [asm (text_buf.render (text_buf.clone-text-buf buffer))]
        (source_tests.assemble-for-target (& asm) target))]
    [(Err diagnostic)
      (Err (cdiag.compiler-diagnostic-message (& (deref diagnostic))))]))

(define (compiler-backend-final-program-assembles?
  [program : ir.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-program-for-target program target)
    [(Ok asm)
      (match (source_tests.assemble-for-target (& asm) target)
        [(Ok _) true]
        [(Err _) false])]
    [(Err _) false]))

(define (compiler-backend-final-source-assembles?
  [source : String]
  [target : be_state.CompilerBackendTarget]) : bool
  (match (source_tests.assemble-source-for-target source target)
    [(Ok obj) (> (string.string-length (& obj)) 0)]
    [(Err _) false]))

(define (compiler-backend-lower-stdlib-source-for-target
  [path : String]
  [src : String]
  [target : be_state.CompilerBackendTarget]) : lower.ResultCompilerLower
  (let
    [request : lower.CompilerLowerRequest
      (lower.compiler-lower-request
        (backend.compiler-backend-lower-mode-for-target target (Scalar)))]
    (set! request.executable true)
    (lower_tests.lower-compiler-stdlib-source-with-request path src (& request))))

(define (compiler-backend-emit-stdlib-source [path : String] [src : String]) : be_state.ResultCompilerBackend
  (match (lower_tests.lower-compiler-stdlib-source path (& src))
    [(Ok program spans lower-owner)
      (let
        [result : be_state.ResultCompilerBackend
          (compiler-backend-emit-program-with-spans-for-target-and-entry
            program
            spans
            (be_state.CompilerBackendTarget.Linux)
            true)]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        result)]
    [(Err diag) (Err diag)]))

(define (compiler-backend-emit-stdlib-source-for-target
  [path : String]
  [src : String]
  [target : be_state.CompilerBackendTarget]
  [emit-entry : bool]) : be_state.ResultCompilerBackend
  (match (compiler-backend-lower-stdlib-source-for-target path src target)
    [(Ok program spans lower-owner)
      (let
        [result : be_state.ResultCompilerBackend
          (compiler-backend-emit-program-with-spans-for-target-and-entry
            program
            spans
            target
            emit-entry)]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        result)]
    [(Err diag) (Err diag)]))

(define (compiler-backend-emit-stdlib-source-opt2-for-target-and-entry
  [path : String]
  [source : String]
  [target : be_state.CompilerBackendTarget]
  [emit-entry : bool]) : be_state.ResultCompilerBackend
  (match (compiler-backend-lower-stdlib-source-for-target path source target)
    [(Ok program spans lower-owner)
      (let
        [result : be_state.ResultCompilerBackend
          (match (opt.optimize-program-with-spans-and-level (& program) spans 2)
            [(Program optimized optimized-spans)
              (let
                [backend-state : be_state.CompilerBackendState
                  (be_state.compiler-backend-state-new
                    (ci.intern-compat-state-capture-active))]
                (be_state.compiler-backend-state-set-scalar-registers-enabled!
                  backend-state
                  true)
                (be_state.compiler-backend-state-set-optimize-for-size!
                  backend-state
                  false)
                (compiler-backend-test-emit-program-with-state
                  backend-state
                  target
                  optimized
                  optimized-spans
                  emit-entry))])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        result)]
    [(Err diag) (Err diag)]))

(define (compiler-backend-final-stdlib-source-assembles?
  [path : String]
  [source : String]
  [target : be_state.CompilerBackendTarget]) : bool
  (match (compiler-backend-emit-stdlib-source-for-target
    path
    source
    target
    true)
    [(Ok asm)
      (match (source_tests.assemble-for-target (& asm) target)
        [(Ok obj) (> (string.string-length (& obj)) 0)]
        [(Err _) false])]
    [(Err _) false]))

(define (compiler-backend-final-scalar-coverage-ok?) : bool
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [source
      "(define (wide [x : i64]) : i64 (+ (+ x -2147483648) 2147483648))
(define (negf [x : f64]) : f64 (neg (__tl_float_sqrt x)))
(define (negs [x : f32]) : f32 (neg (__tl_float_sqrt x)))
(define (bitflip [x : u64]) : u64 (bit-not x))
(define (invert [x : bool]) : bool (not x))
(define n : i64 (wide 42))
(define (answer [n : i64]) : i64
  (let [xs : (Array i64 2) (array 1 2)]
    (set! (array-ref xs n) (- n 1))
    (if (invert (= (array-ref xs n) 0)) (wide n) (wide 42))))
(define (main) : i64 (answer 0))"]
    (and
      (match (mir_text.emit-program-target-with-mode
        (irt.program "")
        (Linux)
        (Scalar)
        (ir.compiler-source-spans-empty)
        false)
        [(Ok text)
          (match (source_tests.assemble-for-target (& text) (Linux))
            [(Ok _) true]
            [(Err _) false])]
        [(Err _) false])
      (compiler-backend-final-stdlib-source-assembles?
        "stdlib/math.tl"
        (string.copy (& source))
        (Linux))
      (compiler-backend-final-stdlib-source-assembles?
        "stdlib/math.tl"
        source
        (Windows)))))

(define (compiler-backend-final-call-abis-ok?) : bool
  (let
    [linux : be_state.CompilerBackendTarget
      (be_state.CompilerBackendTarget.Linux)]
    [windows : be_state.CompilerBackendTarget
      (be_state.CompilerBackendTarget.Windows)]
    [seven-parameter-source : String
      "(define (seven [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64]) : i64 g)
(define (main) : i64
  (let [result : i64 (seven 1 2 3 4 5 6 42)]
    (+ result 0)))"]
    [seven-argument-extern-source : String
      "(unsafe (extern (wide [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64]) : i64 (:symbol \"wide\")))
(define (main) : i64
  (let [result : i64 (unsafe (wide 1 2 3 4 5 6 42))]
    (+ result 0)))"]
    [float-argument-source : String
      "(unsafe (extern (take-float [value : f64]) : i64 (:symbol \"take_float\")))
(define (main) : i64 (unsafe (take-float 1.0)))"]
    [mixed-argument-source : String
      "(unsafe (extern (take-mixed [left : i64] [middle : f64] [right : i64]) : i64 (:symbol \"take_mixed\")))
(define (main) : i64 (unsafe (take-mixed 1 2.0 3)))"]
    [float-result-source : String
      "(unsafe (extern (give-float) : f64 (:symbol \"give_float\")))
(define (main) : i64 (let [ignored : f64 (unsafe (give-float))] 42))"]
    [float-return-source : String
      "(define (give-float) : f64 1.0)
(define (main) : i64 42)"]
    [unit-return-source : String
      "(define (do-nothing) : unit unit)
(define (main) : i64 42)"]
    [six-gp-source : String
      "(unsafe (extern (six [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64]) : i64 (:symbol \"six\")))
(define (main) : i64 (unsafe (six 1 2 3 4 5 42)))"]
    [eleven-gp-source : String
      "(unsafe (extern (eleven [a0 : i64] [a1 : i64] [a2 : i64] [a3 : i64] [a4 : i64] [a5 : i64] [a6 : i64] [a7 : i64] [a8 : i64] [a9 : i64] [a10 : i64]) : i64 (:symbol \"eleven\")))
(define (main) : i64 (unsafe (eleven 0 1 2 3 4 5 6 7 8 9 42)))"]
    (and
      (compiler-backend-final-source-assembles? seven-parameter-source linux)
      (compiler-backend-final-source-assembles?
        seven-argument-extern-source
        linux)
      (compiler-backend-final-source-assembles?
        (string.copy (& float-argument-source))
        linux)
      (compiler-backend-final-source-assembles? mixed-argument-source linux)
      (compiler-backend-final-source-assembles? float-argument-source windows)
      (compiler-backend-final-source-assembles? float-result-source linux)
      (compiler-backend-final-source-assembles? float-return-source linux)
      (compiler-backend-final-source-assembles? unit-return-source linux)
      (compiler-backend-final-source-assembles? six-gp-source linux)
      (compiler-backend-final-source-assembles? eleven-gp-source windows))))

(test
  backend-final-call-source-diagnostics
  (let
    [sources : (Array String 5)
      (array
        "(define (main) : i64 (missing))"
        "(define (accept [v : bool]) : i64 (if v 42 0))
(define (main) : i64 (accept 1))"
        "(define (accept [v : bool]) : i64 (if v 42 0))
(define (main) : i64 (accept))"
        "(define (give) : bool true)
(define (main) : i64 (give))"
        "(define (give) : bool true)
(define (main) : i64 (let [v : i64 (give)] v))")]
    [codes : (Array String 5) (array "E0201" "E0206" "E0202" "E0206" "E0206")]
    (for [i (iterator.range 0 5)]
      (for [target-index (iterator.range 0 2)]
        (let
          [target : be_state.CompilerBackendTarget
            (if (= target-index 0)
              (Linux)
              (Windows))]
          (match (mir_text.emit-source-for-target
            (string.copy (& (array-ref sources i)))
            target)
            [(Ok _) (io.panic "ill-typed direct call reached final emission")]
            [(Err error)
              (test.assert-true
                (string.eq
                  (cdiag.compiler-diagnostic-code-or-empty (& (deref error)))
                  (& (array-ref codes i)))
                "malformed source calls are diagnosed before emitting assembly")]))))))

(define (compiler-backend-object-image-source) : String
  "(unsafe (extern (foreign-call [arg0 : i64]) : i64 (:abi c) (:symbol \"foreign_exact\")))
(unsafe (extern (unused-foreign-call [arg0 : i64]) : i64 (:symbol \"unused_foreign_exact\")))
(unsafe (extern unused-foreign-data (:symbol \"unused_foreign_data\") : i64))
(unsafe (extern unused-foreign-fn (:symbol \"unused_foreign_fn\") : (CFunc non-null (-> i64 i64))))
(unsafe (extern foreign-data (:symbol \"foreign_data_exact\") : i64))
(unsafe (extern foreign-fn (:symbol \"foreign_fn_exact\") : (CFunc non-null (-> i64 i64))))
(define answer : i64 40)
(define greeting : String \"hi\")
(define pi : f64 3.5)
(define small : f32 2.5)
(define (inc [x : i64]) : i64 (+ x 1))
(define (float-ok) : i64
  (if (< pi 4.0) 1 0))
(define (float32-ok) : i64
  (if (< small 3.0) 1 0))
(define (main) : i64
  (let
    [items : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (+
      (unsafe foreign-data)
      (+
        ((unsafe foreign-fn) 1)
        (+
          (let [arg0 : i64 (inc (+ answer (array-length items)))] (unsafe (foreign-call arg0)))
          (+ (float-ok) (float32-ok)))))))")

(define (compiler-backend-coff-real-text-source) : String
  "(unsafe (extern (foreign-call [arg0 : i64]) : i64 (:abi c) (:symbol \"foreign_exact\")))
(define answer : i64 40)
(define (inc [x : i64]) : i64 (+ x 1))
(define (main) : i64
  (+ (let [arg0 : i64 (inc answer)] (unsafe (foreign-call arg0))) 1))")

(define (compiler-backend-final-image-shape-ok?) : bool
  (match (source_tests.assemble-source-for-target
    (compiler-backend-object-image-source)
    (Linux))
    [(Ok obj)
      (let
        [text (final_tests.elf-section (& obj) ".text")]
        [relocs (final_tests.elf-section (& obj) ".rela.text")]
        (and
          (>= text 0)
          (>= relocs 0)
          (> (compiler-object-elf-section-field (& obj) text 32) 0)
          (> (compiler-object-elf-section-field (& obj) relocs 32) 0)
          (string.contains (& obj) "_tl_start")
          (string.contains (& obj) "_tl_inc")
          (string.contains (& obj) "foreign_exact")
          (string.contains (& obj) "foreign_data_exact")
          (string.contains (& obj) "foreign_fn_exact")
          (string.contains (& obj) "_tl_answer")
          (not (string.contains (& obj) "unused_foreign_exact"))
          (not (string.contains (& obj) "unused_foreign_data"))
          (not (string.contains (& obj) "unused_foreign_fn"))))]
    [(Err _) false]))

(define (compiler-backend-final-tlci-macro-entry-gate-ok?) : bool
  (let
    [enabled (final_tests.startup-text (Linux) true false true)]
    [disabled (final_tests.startup-text (Linux) true false false)]
    (and
      (asm-has? enabled "tl_tlci_call_image_entry:" "tl_tlci_call_macro_entry:")
      (asm-lacks? disabled "tl_tlci_call_macro_entry:"))))

;; Let-bound if-merges whose phi destination differs from both inputs: the
;; object emitter must copy each edge value into the phi destination slot
;; before jumping to the merge (refs #5596; the tlci native image path reads
;; garbage otherwise). The call results keep the phi inputs opaque so the merge
;; is not folded away. The inner merge's two edges each carry one copy, which
;; moves straight into the destination slot: no stack staging, and the
;; instruction before each edge into the merge is a lone `mov %rax, disp(%rbp)`.
;; An edge is a jump to the merge, or the fall-through into its label when the
;; merge is the next block. The outer `if` is in tail position, so its arms
;; return directly.
(define (compiler-backend-object-phi-edge-copy-source) : String
  "(unsafe (extern (f [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [g : i64]) : i64 (:symbol \"f\")))
(define (chain [x : i64]) : i64
  (let [s0 : i64
    (let [q0 : i64 (unsafe (f x 0 0 0 0 0))]
      (if (not (= q0 0)) q0 (unsafe (f 0 0 0 0 0 0))))]
    (if (not (= s0 0)) s0 0)))
(define (main) : i64
  (chain 0))")

;; `mov %rax, disp(%rbp)` and nothing else: REX.W 89 /r with a disp8 or disp32
;; frame slot.
;; The number of edges into an if-merge -- jumps to it, and the fall-through
;; into its label -- or -1 when a jump to it does not follow a lone frame-slot
;; store.
(define (compiler-backend-final-phi-edge-copy-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-object-phi-edge-copy-source))
    [(Ok text)
      (let
        [body (compiler-backend-asm-function-body text "_tl_chain")]
        (and
          (=
            (test_support.compiler-backend-string-count (& body) "    call f")
            2)
          (asm-has? body "if_merge")
          (match (source_tests.assemble-for-target (& text) (Linux))
            [(Ok _) true]
            [(Err _) false])))]
    [(Err _) false]))

;; The PIC output of LEGACY text and one unit of DATA items in SECTION.
(define (compiler-backend-test-pic-unit
  [target : be_state.CompilerBackendTarget]
  [legacy : String]
  [section : mir_obj.MirSectionSpec]
  [data : (& (Slice mir_obj.MirDataItem))]) : be_state.ResultCompilerBackendPic
  (let
    [sink
      (mir_obj.mir-data-sink-new
        (be_state.compiler-backend-target-coff? target)
        false)]
    [start (mir_obj.mir-data-sink-begin-unit sink)]
    (for [i (iterator.range 0 (array-length data))]
      (match (& (array-ref data i))
        [(Align size) (mir_obj.mir-data-sink-push-align! sink size)]
        [(Label name) (mir_obj.mir-data-sink-push-label! sink name)]
        [(Zero size) (mir_obj.mir-data-sink-push-zero! sink size)]
        [(WordConst value width)
          (mir_obj.mir-data-sink-push-word-const! sink value width)]
        [(WordSymbol name addend width)
          (mir_obj.mir-data-sink-push-word-symbol! sink name addend width)]
        [(WordDiff name base width)
          (mir_obj.mir-data-sink-push-word-diff! sink name base width)]
        [_ (io.panic "no such item in a PIC test")]))
    (mir_obj.mir-data-sink-end-unit! sink (& section) 0 start)
    (let
      [unit-out
        (mir_obj.mir-data-sink-finish
          sink
          (text_buf.append (text_buf.empty) legacy))]
      (backend.compiler-backend-print-mir-pic (&mut unit-out)))))

(define (compiler-backend-pic-final-layout-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (compiler-backend-test-pic-unit
    target
    ".text\n.L_target:\n    ret\n"
    (Rodata)
    (&
      (array
        (mir_obj.MirDataItem.WordConst 0 1)
        (mir_obj.MirDataItem.Align 8)
        (mir_obj.MirDataItem.Label ".L_slot")
        (mir_obj.MirDataItem.WordSymbol ".L_target" 0 8)
        (mir_obj.MirDataItem.Label ".L_second_slot")
        (mir_obj.MirDataItem.WordSymbol ".L_target" 0 8)
        (mir_obj.MirDataItem.Label ".L_end")
        (mir_obj.MirDataItem.WordDiff ".L_end" ".L_slot" 4))))
    [(Ok output)
      (and
        (string.eq
          (& output.fixups)
          "typelisp-pic-fixups v1\nrodata 8 .L_slot .L_target\nrodata 16 .L_second_slot .L_target\n")
        (string.is-string-prefix-at
          (& output.asm)
          ".text\n.L_tl_pic_image_base:\n"
          0)
        (asm-has?
          output.asm
          ".L_slot:\n    .quad 0\n.L_second_slot:\n    .quad 0\n"
          ".L_end:\n    .long .L_end - .L_slot\n"))]
    [(Err _) false]))

;; One label's run holds several slots, with other words and bytes between them.
(define (compiler-backend-pic-shared-label-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (compiler-backend-test-pic-unit
    target
    ""
    (Data)
    (&
      (array
        (mir_obj.MirDataItem.Label ".L_a")
        (mir_obj.MirDataItem.WordConst 1 1)
        (mir_obj.MirDataItem.Label ".L_b")
        (mir_obj.MirDataItem.WordConst 2 1)
        (mir_obj.MirDataItem.Align 8)
        (mir_obj.MirDataItem.Label ".L_slots")
        (mir_obj.MirDataItem.WordSymbol ".L_a" 0 8)
        (mir_obj.MirDataItem.WordConst 1 8)
        (mir_obj.MirDataItem.WordSymbol ".L_b" 0 8)
        (mir_obj.MirDataItem.WordConst 9 4)
        (mir_obj.MirDataItem.WordConst 0 4)
        (mir_obj.MirDataItem.WordSymbol ".L_a" 0 8)
        (mir_obj.MirDataItem.Align 8)
        (mir_obj.MirDataItem.Label ".L_next")
        (mir_obj.MirDataItem.Zero 16)
        (mir_obj.MirDataItem.WordSymbol ".L_b" 0 8))))
    [(Ok output)
      (and
        (string.eq
          (& output.fixups)
          "typelisp-pic-fixups v1\ndata 8 .L_slots .L_a\ndata 24 .L_slots .L_b\ndata 40 .L_slots .L_a\ndata 64 .L_next .L_b\n")
        (asm-has?
          output.asm
          ".L_slots:\n    .quad 0\n    .quad 1\n    .quad 0\n    .long 9\n    .long 0\n    .quad 0\n"
          ".L_next:\n    .zero 16\n    .quad 0\n"))]
    [(Err _) false]))

(define (compiler-backend-pic-invalid-slot-rejected?
  [target : be_state.CompilerBackendTarget]
  [legacy : String]
  [data : (& (Slice mir_obj.MirDataItem))]) : bool
  (match (compiler-backend-test-pic-unit target legacy (Data) data)
    [(Ok _) false]
    [(Err diag)
      (asm-has?
        (cdiag.compiler-diagnostic-render (deref diag))
        "backend: --pic could not map every absolute pointer fixup to an 8-byte data slot")]))

(define (compiler-backend-pic-ok-for-target?
  [target : be_state.CompilerBackendTarget]) : bool
  (and
    (compiler-backend-pic-final-layout-ok? target)
    (compiler-backend-pic-shared-label-ok? target)
    ;; Not aligned.
    (compiler-backend-pic-invalid-slot-rejected?
      target
      ""
      (&
        (array
          (mir_obj.MirDataItem.Label ".L_target")
          (mir_obj.MirDataItem.WordConst 0 1)
          (mir_obj.MirDataItem.Label ".L_slot")
          (mir_obj.MirDataItem.WordSymbol ".L_target" 0 8))))
    ;; An addend.
    (compiler-backend-pic-invalid-slot-rejected?
      target
      ""
      (&
        (array
          (mir_obj.MirDataItem.Label ".L_target")
          (mir_obj.MirDataItem.WordConst 0 8)
          (mir_obj.MirDataItem.Label ".L_slot")
          (mir_obj.MirDataItem.WordSymbol ".L_target" 8 8))))
    ;; Too narrow.
    (compiler-backend-pic-invalid-slot-rejected?
      target
      ""
      (&
        (array
          (mir_obj.MirDataItem.Label ".L_target")
          (mir_obj.MirDataItem.WordConst 0 8)
          (mir_obj.MirDataItem.Label ".L_slot")
          (mir_obj.MirDataItem.WordSymbol ".L_target" 0 4))))
    ;; No label of its own.
    (compiler-backend-pic-invalid-slot-rejected?
      target
      ""
      (&
        (array
          (mir_obj.MirDataItem.Label ".L_target")
          (mir_obj.MirDataItem.WordConst 0 8)
          (mir_obj.MirDataItem.Align 8)
          (mir_obj.MirDataItem.WordSymbol ".L_target" 0 8))))
    ;; Assembly text has no items to patch.
    (compiler-backend-pic-invalid-slot-rejected?
      target
      ".data\n.L_slot:\n    .quad .L_target\n"
      (&
        (array
          (mir_obj.MirDataItem.Label ".L_target")
          (mir_obj.MirDataItem.WordConst 0 8))))
    ;; In code.
    (compiler-backend-pic-invalid-slot-rejected?
      target
      ".text\n.L_target:\n    .quad .L_target\n"
      (&
        (array
          (mir_obj.MirDataItem.Label ".L_slot")
          (mir_obj.MirDataItem.WordConst 0 8))))))

(define (compiler-backend-pic-ok?) : bool
  (and
    (compiler-backend-pic-ok-for-target? (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-pic-ok-for-target?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-coff-renders-real-text-ok?) : bool
  (match (source_tests.assemble-source-for-target
    (compiler-backend-coff-real-text-source)
    (Windows))
    [(Ok obj)
      (let
        [header (final_tests.coff-section (& obj) ".text")]
        (and
          (>= header 0)
          (> (layout.compiler-object-layout-u32-at (& obj) (+ header 16)) 0)
          (final_tests.coff-text-relocation-to? (& obj) "foreign_exact")))]
    [(Err _) false]))

(define (compiler-backend-elf-renders-real-text-ok?) : bool
  (match (source_tests.assemble-source-for-target
    (compiler-backend-coff-real-text-source)
    (Linux))
    [(Ok obj)
      (let
        [text (final_tests.elf-section (& obj) ".text")]
        [relocs (final_tests.elf-section (& obj) ".rela.text")]
        (and
          (>= text 0)
          (>= relocs 0)
          (> (compiler-object-elf-section-field (& obj) text 32) 0)
          (> (compiler-object-elf-section-field (& obj) relocs 32) 0)
          (=
            (%
              (compiler-object-elf-section-field (& obj) relocs 32)
              compiler-object-elf-relocation-size)
            0)
          (string.contains (& obj) "foreign_exact")))]
    [(Err _) false]))

;; A branch right after the compare that produced its condition jumps on the
;; compare's flags, and the object walk emits blocks in order, so the arm that
;; follows is reached by falling through. `(< x y)` with the then-arm next is a
;; single `jge` to the else-arm: no reload and test of the stored result, no
;; two-way `Branch`, and no jump to the label right after it.
(define (compiler-backend-object-branch-flags-source
  [op : String]
  [zero? : bool]) : String
  (str_cat.str-cat
    "(unsafe (extern (f [a : i64]) : i64 (:symbol \"f\")))\n"
    "(define (pick [x : i64] [y : i64]) : i64\n  (if ("
    op
    " x "
    (if zero?
      "0"
      "y")
    ") (unsafe (f x)) (unsafe (f y))))\n(define (main) : i64 (pick -1 2))"))

(define (compiler-backend-final-branch-flags-ok?) : bool
  (let
    [ops : (Array String 6) (array "=" "!=" "<" "<=" ">" ">=")]
    [inverse : (Array String 6) (array "jne" "je" "jge" "jg" "jle" "jl")]
    ;; Against 0 the compare is `cmpq a, zero-slot`: its operands are swapped.
    [swapped : (Array String 6) (array "jne" "je" "jle" "jl" "jge" "jg")]
    (for [index (iterator.range 0 24)]
      (let
        [op (% index 6)]
        ;; The operator that holds when `op` does not: either arm may follow.
        [other : i64
          (if (< op 2)
            (- 1 op)
            (- 7 op))]
        [target : be_state.CompilerBackendTarget
          (if (< index 12)
            (Linux)
            (Windows))]
        [zero? (>= (% index 12) 6)]
        [f : String
          (if (< index 12)
            " .Lf1"
            " .Lf0")]
        (match (mir_text.emit-source-for-target
          (compiler-backend-object-branch-flags-source
            (string.copy (& (array-ref ops op)))
            zero?)
          target)
          [(Err _) (return false)]
          [(Ok text)
            (let
              [body (compiler-backend-asm-function-body text "_tl_pick")]
              (unless
                (and
                  (=
                    (test_support.compiler-backend-string-count
                      (& body)
                      "    cmpq ")
                    1)
                  (or
                    (asm-has?
                      body
                      (str_cat.str-cat
                        "    "
                        (if zero?
                          (string.copy (& (array-ref swapped op)))
                          (string.copy (& (array-ref inverse op))))
                        (string.copy (& f))
                        "_if_else.1\n"))
                    (asm-has?
                      body
                      (str_cat.str-cat
                        "    "
                        (if zero?
                          (string.copy (& (array-ref swapped other)))
                          (string.copy (& (array-ref inverse other))))
                        (string.copy (& f))
                        "_if_then.0\n")))
                  (asm-lacks? body "    set" "    movzb"))
                (return false)))])))
    true))

;; A branch fused to an unsigned compare jumps on that compare's condition.
(define (compiler-backend-object-compare-source) : String
  "(define (ult [a : u64] [b : u64]) : bool (< a b))
(define (nle [a : u32] [b : u32]) : bool (<= a b))
(define (main) : i64 0)")

;; Windows execution is not available in every lane; this pins the same object
;; bytes on both targets.
(define (compiler-backend-final-compare-target-bytes-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-object-compare-source)
    target)
    [(Ok text)
      (let
        [ult (compiler-backend-asm-function-body text "_tl_ult")]
        [nle (compiler-backend-asm-function-body text "_tl_nle")]
        (and
          (asm-has? ult "    cmpq ")
          (asm-has? ult "    setb %al")
          (asm-has? nle "    cmpl ")
          (asm-has? nle "    setbe %al")
          (match (source_tests.assemble-for-target (& text) target)
            [(Ok obj)
              (and
                (string.contains (& obj) (final_tests.bytes-from-hex "0f92"))
                (string.contains (& obj) (final_tests.bytes-from-hex "0f96")))]
            [(Err _) false])))]
    [(Err _) false]))

(test
  backend-final-compare-uses-operand-type
  (unless
    (and
      (compiler-backend-final-compare-target-bytes-ok? Linux)
      (compiler-backend-final-compare-target-bytes-ok? Windows))
    (io.panic "an assembled compare ignored its operand type")))

;; The absent-next-block sentinel must never erase an invalid target. Include
;; a valid backward jump and check that malformed edges stay unresolved.
(define (compiler-backend-object-terminal-label-case-ok?
  [case-index : i64]
  [flags : bool]
  [target : be_state.CompilerBackendTarget]) : bool
  (let
    [entry : i64 (ir.compiler-ir-label "entry")]
    [terminator : ir.CompilerIrInstr
      (if (< case-index 2)
        (Jump
          (if (= case-index 0)
            entry
            -1))
        (Branch
          (if flags
            (Var 1)
            (Var 0))
          (if (= case-index 2)
            -1
            entry)
          (if (= case-index 3)
            -1
            entry)))]
    [tail : ir.CompilerIrInstrSeq
      (compiler-backend-test-instr-seq-prepend
        terminator
        (ir.compiler-ir-instr-seq-empty))]
    [instrs : ir.CompilerIrInstrSeq
      (if flags
        (compiler-backend-test-instr-seq-prepend
          (ir.ir-binop 1 (Eq) (Var 0) (I64 1) (I64))
          tail)
        tail)]
    [blocks : ir.CompilerIrBlockList
      (ir.compiler-ir-blocks (ir.CompilerIrBlock.Block entry instrs))]
    [program : ir.CompilerIrProgram
      (Program
        (ir.compiler-ir-global-seq-empty)
        (ir.compiler-ir-function-seq-prepend
          (Function
            (ci.intern "main")
            (ir.compiler-ir-param-seq-prepend
              (Param "tag" (I64) 0)
              (ir.compiler-ir-param-seq-empty))
            (I64)
            2
            blocks
            (Ordinary)
            false)
          (ir.compiler-ir-function-seq-empty))
        (ir.compiler-ir-extern-seq-empty)
        (ir.CompilerIrReturnStorageAuthority.None))]
    ;; Its parameter only gives the branch a value, so emit no entry for it.
    [result
      (mir_text.emit-program-target-with-mode
        program
        target
        (Scalar)
        (ir.compiler-source-spans-empty)
        false)]
    (match result
      ;; Label -1 names no block, so the program is malformed.
      [(Err _) (!= case-index 0)]
      [(Ok text)
        (let
          [body (compiler-backend-asm-function-body text "main")]
          (and
            (= case-index 0)
            (asm-has? body "    jmp .Lf0_entry")
            (asm-lacks? body " .Lf0_\n")
            (match (source_tests.assemble-for-target (& text) target)
              [(Ok bytes) (not (string.contains (& bytes) ".Lf0_"))]
              [(Err _) false])))])))

(define (compiler-backend-object-terminal-labels-ok?) : bool
  (let
    [index : i64 0]
    [ok : bool true]
    (while (and ok (< index 16))
      (set!
        ok
        (compiler-backend-object-terminal-label-case-ok?
          (% index 4)
          (= (% (/ index 4) 2) 1)
          (if (< index 8)
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendTarget.Windows))))
      (+= index 1))
    ok))

(define (compiler-backend-windows-object-unit-main-zero-ok?) : bool
  (match (mir_text.emit-source-for-target
    "(define (main) : unit unit)"
    (be_state.CompilerBackendTarget.Windows))
    [(Ok text)
      (let
        [body (compiler-backend-asm-function-body text "main")]
        (and
          (or
            (asm-has? body "    xorl %eax, %eax")
            (asm-has? body "    xorq %rax, %rax"))
          (asm-has? body "    ret")
          (match (source_tests.assemble-for-target (& text) (Windows))
            [(Ok _) true]
            [(Err _) false])))]
    [(Err _) false]))

(define (compiler-backend-windows-object-load-stores-dst-ok?) : bool
  (match (mir_text.emit-source-for-target
    "(define (read_ref [r : (& r i64)]) : i64
  (deref r))
(define (main) : i64
  (let [x : i64 7]
    (read_ref (& x))))"
    (be_state.CompilerBackendTarget.Windows))
    [(Ok text)
      (let
        [body (compiler-backend-asm-function-body text "_tl_read_ref")]
        (and
          (asm-has? body "    movq (%rcx), %rdx\n    movq %rdx, %rax\n")
          (asm-has? body "    ret")
          (match (source_tests.assemble-for-target (& text) (Windows))
            [(Ok _) true]
            [(Err _) false])))]
    [(Err _) false]))

(define (compiler-backend-windows-object-stack-param-spill-ok?) : bool
  (match (mir_text.emit-source-for-target
    "(define (sum7 [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64]) : i64
  g)
(define (main) : i64
  (sum7 1 2 3 4 5 6 7))"
    (be_state.CompilerBackendTarget.Windows))
    [(Ok text)
      (let
        [body (compiler-backend-asm-function-body text "_tl_sum7")]
        (and
          (asm-has? body "    movq 8(%rsp), %rax\n")
          (asm-lacks? body ", 8(%rsp)\n")
          (asm-has? body "    ret")
          (match (source_tests.assemble-for-target (& text) (Windows))
            [(Ok _) true]
            [(Err _) false])))]
    [(Err _) false]))

;; Nothing synthesizes `main` (#7071): an executable entry emission of a
;; program without one is rejected, while no-entry (library) emission of the
;; same program still succeeds and exports no entry symbol.
(define (compiler-backend-missing-main-source) : String
  "(define token-value : i64 7)")

;; No entry code passes `main` arguments, so parameters are rejected the same
;; way (#12594), even ones that take no register.
(define (compiler-backend-main-parameters-source) : String
  "(define (main [count : i64] [values : (Ptr u8)]) : i64 count)")

(define (compiler-backend-main-unit-parameter-source) : String
  "(define (main [_nothing : unit]) : i64 7)")

;; Nor does it read any result but an exit code, or pass storage for one that
;; is returned through memory (#12620).
(define (compiler-backend-main-struct-result-source) : String
  "(defstruct Big (a i64) (b i64) (c i64) (d i64) (e i64))
(define (main) : Big (Big 1 2 3 4 5))")

(define (compiler-backend-main-string-result-source) : String
  "(define (main) : String \"hi\")")

(define (compiler-backend-main-bool-result-source) : String
  "(define (main) : bool true)")

(define (compiler-backend-entry-rejected?
  [result : be_state.ResultCompilerBackend]
  [message : (& str)]) : bool
  (match result
    [(Ok _) false]
    [(Err diag)
      (string.contains
        (cdiag.compiler-diagnostic-message (__tl-box-place diag))
        message)]))

(define (compiler-backend-entry-rejection-ok?
  [source : (& str)]
  [message : (& str)]) : bool
  (match (lower.lower-compiler-source (string.copy source))
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (and
            (compiler-backend-entry-rejected?
              (compiler-backend-emit-program-with-spans-for-target-and-entry
                (ir.clone-compiler-ir-program (& program))
                (ir.compiler-source-spans-escape (& spans))
                (be_state.CompilerBackendTarget.Linux)
                true)
              message)
            (compiler-backend-entry-rejected?
              (compiler-backend-emit-program-with-spans-for-target-and-entry
                (ir.clone-compiler-ir-program (& program))
                (ir.compiler-source-spans-escape (& spans))
                (be_state.CompilerBackendTarget.Windows)
                true)
              message)
            (match (compiler-backend-emit-program-with-spans-for-target-and-entry
              program
              spans
              (be_state.CompilerBackendTarget.Linux)
              false)
              [(Ok asm)
                (and
                  (asm-lacks? asm ".globl _tl_start\n" "_tl_start:\n")
                  (if (string.contains source "(main")
                    (asm-has? asm ".section \".text.")
                    (asm-lacks? asm "main:\n")))]
              [(Err _) false]))]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

(define (compiler-backend-string-ok?) : bool
  (asm-ok?
    (mir_text.emit-source (compiler-backend-string-source))
    (has
      ".L_tl_str_data_l2_13861_13991:"
      "    .ascii \"hi\"\n"
      "_tl_greeting:\n    .quad .L_tl_str_data_l2_13861_13991\n    .quad 2\n"
      "    leaq .L_tl_str_data_l2_13861_13991(%rip),")))

;; Backend-owned replacement for the string runtime helper emission tests:
;; non-allocating string parsing/equality still use backend
;; runtime helpers, while migrated allocating public helpers stay as ordinary
;; source-level calls instead of pulling in legacy helper bodies.
(define (compiler-backend-string-runtime-source) : String
  "(define (string.int->string [value : i64]) : String
  \"42\")
(define (string.substring [s : (& s str)] [start : i64] [len : i64]) : String
  (let
    [probe : char (__tl_string_ref s start)]
    \"x\"))
(define (string.concat [left : (& left str)] [right : (& right str)]) : String
  \"x\")
(define (io.emit-string [text : (& text str)]) : unit
  unit)
(define (io.emit-str [text : (& text str)]) : unit
  (io.emit-string text))
(define (parse-and-render [s : (& s str)]) : i64
  (+
    (if (__tl_string_eq s \"42\") 1 0)
    (+
      (__tl_string_to_int s)
      (+
        (length (string.int->string 42))
        (+
          (length (string.substring s 0 1))
          (length (string.concat s \"!\")))))))
(define (emit-stdout [s : (& s str)]) : unit
  (begin
    (io.emit-string s)
    (io.emit-str s)))
(define (main) : i64
  (begin
    (emit-stdout \"42\")
    (parse-and-render \"42\")))")

(define (compiler-backend-string-runtime-ok?) : bool
  (match (compiler-backend-emit-stdlib-source
    "stdlib/string.tl"
    (compiler-backend-string-runtime-source))
    [(Ok asm)
      (let
        [ok : bool true]
        (if (asm-has? asm ".globl tl_string_eq\n")
          (set! ok false)
          unit)
        (if (asm-has? asm "    call tl_string_eq\n")
          (set! ok false)
          unit)
        (if (asm-has? asm ".extern tl_string_eq\n")
          (set! ok false)
          unit)
        (if (asm-has? asm ".globl tl_string_to_int\n")
          (set! ok false)
          unit)
        (if (asm-has? asm "tl_string_to_int:\n")
          (set! ok false)
          unit)
        (if (asm-has? asm "    call tl_string_to_int\n")
          (set! ok false)
          unit)
        (if (asm-has? asm ".extern tl_string_to_int\n")
          (set! ok false)
          unit)
        (if (asm-has? asm ".globl tl_int_to_string\n")
          (set! ok false)
          unit)
        (if (asm-has? asm "    call tl_int_to_string\n")
          (set! ok false)
          unit)
        (if (asm-has? asm ".extern tl_int_to_string\n")
          (set! ok false)
          unit)
        (if (asm-has? asm ".globl tl_substring\n")
          (set! ok false)
          unit)
        (if (asm-has? asm "    call tl_substring\n")
          (set! ok false)
          unit)
        (if (asm-has? asm ".extern tl_substring\n")
          (set! ok false)
          unit)
        (if (asm-has? asm ".globl tl_string_concat\n")
          (set! ok false)
          unit)
        (if (asm-has? asm "    call tl_string_concat\n")
          (set! ok false)
          unit)
        (if (asm-has? asm ".extern tl_string_concat\n")
          (set! ok false)
          unit)
        (if (let
          [needle (compiler-backend-todo-marker)]
          (asm-has? asm needle))
          (set! ok false)
          unit)
        ok)]
    [(Err _) false]))

(define (compiler-backend-shadowed-string-helpers-source) : String
  "(define (string.char-eq [a : char] [b : char]) : bool
  (= (cast a : i64) (cast b : i64)))
(define (string.eq [left : String] [right : String]) : bool
  (let
    [left-len : i64 (length left)]
    [right-len : i64 (length right)]
    (if (not (= left-len right-len))
      false
      (let
        [i : i64 0]
        [same : bool true]
        (begin
          (while (if same (< i left-len) false)
            (if (string.char-eq (__tl_string_ref left i) (__tl_string_ref right i))
              (set! i (+ i 1))
              (set! same false)))
          same)))))
(define (string.string=? [left : String] [right : String]) : bool
  (string.eq left right))
(define (string.append [left : String] [right : String]) : String
  left)
(define (string.>int [text : String]) : i64
  (let
    [n : i64 (length text)]
    [i : i64 0]
    [negative : bool false]
    [value : i64 0]
    (begin
      (if (if (> n 0) (string.char-eq (__tl_string_ref text 0) '-') false)
        (begin
          (set! negative true)
          (set! i 1))
        unit)
      (while (< i n)
        (begin
          (set!
            value
            (+ (* value 10) (- (cast (__tl_string_ref text i) : i64) 48)))
          (set! i (+ i 1))))
      (if negative
        (- 0 value)
        value))))
(define (main) : i64
  (if (if
    (string.eq \"same\" (string.append \"sa\" \"me\"))
    (if
      (not (string.string=? \"same\" \"different\"))
      (= (string.>int \"-42\") -42)
      false)
    false)
    42
    0))")

(define (compiler-backend-shadowed-string-helpers-ok?) : bool
  (match (compiler-backend-emit-stdlib-source
    "stdlib/string.tl"
    (compiler-backend-shadowed-string-helpers-source))
    [(Ok asm)
      (and
        (and
          (asm-lacks? asm ".globl tl_string_eq\n")
          (asm-lacks? asm "    call tl_string_eq\n")
          (asm-lacks? asm ".extern tl_string_eq\n")
          (asm-lacks? asm ".globl tl_string_to_int\n"))
        (asm-lacks?
          asm
          "    call tl_string_to_int\n"
          ".extern tl_string_to_int\n")
        (asm-has? asm "    call _tl_string_append\n" "_tl_string_append\n")
        (asm-lacks? asm "    call tl_string_concat\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-windows-external-call-source) : String
  "(define (string.int->string [value : i64]) : String
  \"3\")
(unsafe (extern (runtime-emit-string [arg0 : String]) : unit (:symbol \"external_emit_string\")))
(define (io.emit-string [text : String]) : unit
  (unsafe (runtime-emit-string text)))
(define (emit-newline) : unit
  (io.emit-string \"\\n\"))
(define (io.emit-int [value : i64]) : unit
  (begin
    (io.emit-string (string.int->string value))
    (emit-newline)))
(define (main) : i64
  (begin
    (io.emit-int 3)
    0))")

(define (compiler-backend-windows-external-call-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-windows-external-call-source)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (and
        (asm-has? asm ".extern external_emit_string\n")
        (asm-has? asm "    call external_emit_string\n")
        (asm-lacks? asm ".globl external_emit_string\n")
        (asm-lacks? asm "\nexternal_emit_string:\n")
        true
        true
        (asm-lacks? asm ".extern _write\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-varargs-ffi-common-source [symbol : String]) : String
  (str_cat.str-cat
    "(unsafe (extern (tl_alloc [arg0 : i64]) : (MutPtr u8)))
(unsafe (extern (snprintf [buf : (MutPtr u8)] [len : i64] [fmt : (Ptr u8)] [value : ...f64]) : i32 (:symbol \""
    symbol
    "\")))

(define (write-byte! [p : (MutPtr u8)] [offset : i64] [value : i64]) : unit
  (unsafe
    (ptr-write! (ptr-offset p offset) (cast value : u8))))

(define (snprintf-format) : (Ptr u8)
  (let
    [fmt : (MutPtr u8) (unsafe (tl_alloc 3))]
    (begin
      (write-byte! fmt 0 37)
      (write-byte! fmt 1 103)
      (write-byte! fmt 2 0)
      (unsafe (ptr-cast fmt : (Ptr u8))))))

(define (main) : i64
  (let
    [buf : (MutPtr u8) (unsafe (tl_alloc 64))]
    [fmt : (Ptr u8) (snprintf-format)]
    [n : i32 (unsafe (snprintf buf 64 fmt 1.5))]
    (cast n : i64)))"))

(define (compiler-backend-varargs-ffi-linux-source) : String
  (compiler-backend-varargs-ffi-common-source "snprintf"))

(define (compiler-backend-varargs-ffi-windows-source) : String
  (compiler-backend-varargs-ffi-common-source "_snprintf"))

(define (compiler-backend-c-abi-aggregate-source) : String
  "(defstruct Color (r u8) (g u8) (b u8) (a u8))
(unsafe (extern (color-make [arg0 : u8] [arg1 : u8] [arg2 : u8] [arg3 : u8]) : Color (:symbol \"tl_cabi_color_make\")))
(unsafe (extern (color-use [arg0 : Color]) : i64 (:symbol \"tl_cabi_color_use\")))
(define (main) : i64
  (let
    [c : Color
      (let [arg0 : u8 (cast 5 : u8)] [arg1 : u8 (cast 7 : u8)] [arg2 : u8 (cast 11 : u8)] [arg3 : u8 (cast 13 : u8)] (unsafe (color-make arg0 arg1 arg2 arg3)))]
    [weighted : i64 (unsafe (color-use c))]
    [sum : i64
      (+
        (cast c.r : i64)
        (+
          (cast c.g : i64)
          (+
            (cast c.b : i64)
            (cast c.a : i64))))]
    (if (= weighted 104)
      (if (= sum 36) 42 2)
      1)))")

(define (compiler-backend-c-abi-aggregate-linux-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-c-abi-aggregate-source)
    (be_state.CompilerBackendTarget.Linux))
    [(Ok asm)
      (and
        (asm-has? asm ".extern tl_cabi_color_make\n")
        (asm-has? asm ".extern tl_cabi_color_use\n")
        (asm-has? asm "    call tl_cabi_color_make\n")
        ;; `Color` comes back in EAX but TypeLisp keeps it in memory: a
        ;; frame slot, written and read in place, not an arena allocation
        ;; (#7990).
        (= (compiler-backend-alloc-call-count asm) 0)
        (not (compiler-backend-string-contains-alloc-size? asm 8))
        (asm-has? asm "    movl %eax, 128(%rsp)\n")
        (asm-has? asm "    movl 128(%rsp), %eax\n")
        (asm-has? asm "    call tl_cabi_color_use\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle)))
        (asm-lacks? asm "    movl %eax, (%r10)\n" "    movl (%r10), %eax\n"))]
    [(Err _) false]))

(define (compiler-backend-c-abi-aggregate-windows-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-c-abi-aggregate-source)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (and
        (asm-has? asm ".extern tl_cabi_color_make\n")
        (asm-has? asm ".extern tl_cabi_color_use\n")
        (asm-has? asm "    call tl_cabi_color_make\n")
        ;; `Color` comes back in EAX but TypeLisp keeps it in memory: a
        ;; frame slot, written and read in place, not an arena allocation
        ;; (#7990).
        (= (compiler-backend-alloc-call-count asm) 0)
        (not (compiler-backend-string-contains-alloc-size? asm 8))
        (asm-has? asm "    movl %eax, 128(%rsp)\n")
        (asm-has? asm "    movl 128(%rsp), %eax\n")
        (asm-has? asm "    call tl_cabi_color_use\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle)))
        (asm-lacks? asm "    movl %eax, (%r10)\n" "    movl (%r10), %eax\n"))]
    [(Err _) false]))

(define (compiler-backend-c-abi-aggregate-ok?) : bool
  (and
    (compiler-backend-c-abi-aggregate-linux-ok?)
    (compiler-backend-c-abi-aggregate-windows-ok?)))

(define (compiler-backend-c-abi-sret-aggregate-source) : String
  "(defstruct Wide
  (:repr c)
  (a u64)
  (b u64))
(unsafe (extern (wide-make [a : u32] [b : u32] [c : u32] [d : u32] [tag : u64]) : Wide (:symbol \"tl_cabi_wide_make\")))
(unsafe (extern wide-maker (:symbol \"tl_cabi_wide_make_ptr\") : (CFunc non-null (-> u32 u32 u32 u32 u64 Wide))))
(define (wide-score [value : Wide]) : i64
  (+ (cast value.a : i64) (cast value.b : i64)))
(define (main) : i64
  (let
    [direct : Wide
      (let [a : u32 (cast 1 : u32)] [b : u32 (cast 2 : u32)] [c : u32 (cast 3 : u32)] [d : u32 (cast 4 : u32)] [tag : u64 (cast 10 : u64)] (unsafe (wide-make a b c d tag)))]
    [via-ptr : Wide
      ((unsafe wide-maker)
        (cast 5 : u32)
        (cast 6 : u32)
        (cast 7 : u32)
        (cast 8 : u32)
        (cast 2 : u64))]
    (if (= (wide-score direct) 120)
      (if (= (wide-score via-ptr) 52) 42 2)
      1)))")

(define (compiler-backend-register-indirect-call? [asm : (& asm str)]) : bool
  (asm-has? asm "    call *%"))

;; The Win64 sret aggregate-RETURN path: returning a 9-16B register-group from
;; a C function reserves a caller sret buffer in the frame (passed as a
;; scalar-pointer hidden first arg; #7990) and materializes the result back
;; into the 2-word register group (see lower-c-abi-finish-call-result). Assert
;; the sret codegen IS emitted -- both the direct call and the indirect
;; register call site -- that neither buffer allocates, and that nothing is
;; rejected as unsupported.
(define (compiler-backend-c-abi-sret-aggregate-windows-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-c-abi-sret-aggregate-source)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (and
        (and
          (asm-has? asm ".extern tl_cabi_wide_make\n")
          (asm-has? asm ".extern tl_cabi_wide_make_ptr\n")
          (asm-has? asm "    call tl_cabi_wide_make\n")
          (compiler-backend-register-indirect-call? asm))
        (asm-lacks? asm "unsupported windows-x86_64 C aggregate ABI")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle)))
        (and
          (= (compiler-backend-alloc-call-count asm) 0)
          (not (compiler-backend-string-contains-alloc-size? asm 16))))]
    [(Err _) false]))

(define (compiler-backend-c-abi-byref-aggregate-arg-source) : String
  "(defstruct WideArg
  (:repr c)
  (a u64)
  (b f64))
(unsafe (extern (wide-arg-score [arg : WideArg] [tag : u64]) : i64 (:symbol \"tl_cabi_wide_arg_score\")))
(unsafe (extern wide-arg-scorer (:symbol \"tl_cabi_wide_arg_score_ptr\") : (CFunc non-null (-> WideArg u64 i64))))
(define (main) : i64
  (let
    [direct-arg : WideArg (WideArg (cast 10 : u64) 1.5)]
    [ptr-arg : WideArg (WideArg (cast 20 : u64) 2.5)]
    [direct : i64 (let [tag : u64 (cast 7 : u64)] (unsafe (wide-arg-score direct-arg tag)))]
    [via-ptr : i64 ((unsafe wide-arg-scorer) ptr-arg (cast 5 : u64))]
    (if (= direct 32)
      (if (= via-ptr 75) 42 2)
      1)))")

(define (compiler-backend-c-abi-byref-aggregate-arg-windows-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-c-abi-byref-aggregate-arg-source)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (and
        (asm-has? asm ".extern tl_cabi_wide_arg_score\n")
        (asm-has? asm ".extern tl_cabi_wide_arg_score_ptr\n")
        (asm-has? asm "    call tl_cabi_wide_arg_score\n")
        (compiler-backend-register-indirect-call? asm)
        ;; A WideArg construction is built in inline storage, and the
        ;; by-reference copy the Win64 ABI requires at each of the two call
        ;; sites is a frame temporary (#7885), so nothing here allocates: no
        ;; allocator call and no inline 16-byte arena bump.
        (= (compiler-backend-alloc-call-count asm) 0)
        (not (compiler-backend-string-contains-alloc-size? asm 16))
        (asm-lacks? asm "lower: unsupported windows-x86_64 C aggregate ABI")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-c-abi-win64-enum-aggregate-source) : String
  "(defenum Status (Ready) (Done) (Failed))
(defenum SmallChoice (None) (Some i64))
(defenum WideChoice (None) (Some u64 f64))
(defenum ReturnChoice (None) (Pair u64 u64))
(unsafe (extern (status-pick [arg0 : Status] [arg1 : Status] [choose-second : i64]) : Status (:symbol \"tl_win64_status_pick\")))
(unsafe (extern status-pick-ptr (:symbol \"tl_win64_status_pick_ptr\") : (CFunc non-null (->
  Status
  Status
  i64
  Status))))
(unsafe (extern (small-score [arg : SmallChoice] [bias : i64]) : i64 (:symbol \"tl_win64_small_score\")))
(unsafe (extern small-scorer (:symbol \"tl_win64_small_score_ptr\") : (CFunc non-null (->
  SmallChoice
  i64
  i64))))
(unsafe (extern (wide-score [arg : WideChoice] [tag : u64]) : i64 (:symbol \"tl_win64_wide_score\")))
(unsafe (extern wide-scorer (:symbol \"tl_win64_wide_score_ptr\") : (CFunc non-null (->
  WideChoice
  u64
  i64))))
(unsafe (extern (return-choice-make [a : u32] [b : u32] [tag : u64]) : ReturnChoice (:symbol \"tl_win64_return_choice_make\")))
(unsafe (extern return-choice-maker (:symbol \"tl_win64_return_choice_make_ptr\") : (CFunc non-null (->
  u32
  u32
  u64
  ReturnChoice))))
(define (return-score [r : ReturnChoice]) : i64
  (match r
    [ReturnChoice.None 0]
    [(ReturnChoice.Pair lo hi) (+ (cast lo : i64) (cast hi : i64))]))
(define (main) : i64
  (let
    [status-copy : (CFunc non-null (-> Status Status i64 Status)) (unsafe status-pick-ptr)]
    [small-copy : (CFunc non-null (-> SmallChoice i64 i64)) (unsafe small-scorer)]
    [wide-copy : (CFunc non-null (-> WideChoice u64 i64)) (unsafe wide-scorer)]
    [return-copy : (CFunc non-null (-> u32 u32 u64 ReturnChoice)) (unsafe return-choice-maker)]
    [picked : Status (let [arg0 (Ready)] [arg1 (Done)] (unsafe (status-pick arg0 arg1 1)))]
    [picked-via-ptr : Status (status-copy (Ready) (Failed) 1)]
    [small-direct : i64 (let [arg (SmallChoice.Some 11)] (unsafe (small-score arg 5)))]
    [small-via-ptr : i64 (small-copy SmallChoice.None 7)]
    [wide-direct : i64 (let [arg (WideChoice.Some (cast 20 : u64) 2.5)] [tag : u64 (cast 3 : u64)] (unsafe (wide-score arg tag)))]
    [wide-via-ptr : i64 (wide-copy WideChoice.None (cast 4 : u64))]
    [made : ReturnChoice
      (let [a : u32 (cast 3 : u32)] [b : u32 (cast 4 : u32)] [tag : u64 (cast 10 : u64)] (unsafe (return-choice-make a b tag)))]
    [made-via-ptr : ReturnChoice
      (return-copy (cast 5 : u32) (cast 6 : u32) (cast 2 : u64))]
    (+ small-direct
      (+ small-via-ptr
        (+ wide-direct
          (+ wide-via-ptr
            (+ (return-score made) (return-score made-via-ptr))))))))")

(define (compiler-backend-c-abi-win64-enum-aggregate-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-c-abi-win64-enum-aggregate-source)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (and
        (asm-has? asm ".extern tl_win64_status_pick\n")
        (asm-has? asm ".extern tl_win64_small_score\n")
        (asm-has? asm ".extern tl_win64_wide_score\n")
        (asm-has? asm ".extern tl_win64_return_choice_make\n")
        (asm-has? asm "    call tl_win64_status_pick\n")
        (asm-has? asm "    call tl_win64_small_score\n")
        (and
          (asm-has? asm "    call tl_win64_wide_score\n")
          (asm-has? asm "    call tl_win64_return_choice_make\n")
          (compiler-backend-register-indirect-call? asm)
          ;; The by-reference `SmallChoice` (16 bytes) and `WideChoice` (24
          ;; bytes) arguments are frame temporaries (#7885), and so are the
          ;; 24-byte hidden-sret buffers for the `ReturnChoice` results
          ;; (#7990): nothing allocates.
          (not (compiler-backend-string-contains-alloc-size? asm 16))
          (not (compiler-backend-string-contains-alloc-size? asm 24))
          (asm-lacks? asm "unsupported windows-x86_64 C aggregate ABI")
          (not
            (let
              [needle (compiler-backend-todo-marker)]
              (asm-has? asm needle)))
          (= (compiler-backend-alloc-call-count asm) 0))
        true)]
    [(Err _) false]))

(define (compiler-backend-c-abi-sysv-register-aggregate-arg-source) : String
  "(defstruct Inner (lo i64))
(defstruct Outer (inner Inner) (hi i64))
(defstruct Mixed (tag u64) (value f64))
(defstruct Vec2 (x f32) (y f32))
(unsafe (extern (outer-use [arg0 : Outer]) : i64 (:symbol \"tl_cabi_outer_use\")))
(unsafe (extern (mixed-use [arg0 : Mixed]) : i64 (:symbol \"tl_cabi_mixed_use\")))
(unsafe (extern (vec2-use [arg0 : Vec2]) : i64 (:symbol \"tl_cabi_vec2_use\")))
(unsafe (extern (vec2-make [seed : i64]) : Vec2 (:symbol \"tl_cabi_vec2_make\")))
(define (main) : i64
  (let
    [outer : Outer (Outer (Inner 10) 20)]
    [mixed : Mixed (Mixed (cast 7 : u64) 2.5)]
    [vec : Vec2 (Vec2 1.5 2.25)]
    [made : Vec2 (unsafe (vec2-make 5))]
    (+ (unsafe (outer-use outer))
       (+ (unsafe (mixed-use mixed))
          (+ (unsafe (vec2-use vec)) (cast made.x : i64))))))")

(define (compiler-backend-c-abi-sysv-register-aggregate-arg-linux-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-c-abi-sysv-register-aggregate-arg-source)
    (be_state.CompilerBackendTarget.Linux))
    [(Ok asm)
      (and
        (asm-has? asm ".extern tl_cabi_outer_use\n")
        (asm-has? asm ".extern tl_cabi_mixed_use\n")
        (asm-has? asm ".extern tl_cabi_vec2_use\n")
        (asm-has? asm ".extern tl_cabi_vec2_make\n")
        (asm-has? asm "    call tl_cabi_outer_use\n")
        (asm-has? asm "    call tl_cabi_mixed_use\n")
        (asm-has? asm "    call tl_cabi_vec2_use\n")
        (and
          (asm-has? asm "    call tl_cabi_vec2_make\n")
          (asm-has? asm "%xmm")
          (asm-lacks? asm "unsupported linux-x86_64 C aggregate ABI")
          (and
            (asm-lacks? asm "two-register aggregate return ABI")
            (not
              (let
                [needle (compiler-backend-todo-marker)]
                (asm-has? asm needle))))))]
    [(Err _) false]))

(define (compiler-backend-c-abi-sysv-memory-aggregate-source) : String
  "(defstruct WideMem
  (:repr c)
  (a u64)
  (b u64)
  (c u64))
(defstruct InnerMem
  (:repr c)
  (lo u64)
  (hi u64))
(defstruct NestedMem
  (:repr c)
  (inner InnerMem)
  (tail u64))
(unsafe (extern (wide-mem-score [arg0 : WideMem] [salt : u64]) : i64 (:symbol \"tl_cabi_wide_mem_score\")))
(unsafe (extern wide-mem-scorer (:symbol \"tl_cabi_wide_mem_score_ptr\") : (CFunc non-null (->
  WideMem
  u64
  i64))))
(unsafe (extern (wide-mem-make [seed : u64]) : WideMem (:symbol \"tl_cabi_wide_mem_make\")))
(unsafe (extern (nested-mem-score [arg0 : NestedMem]) : i64 (:symbol \"tl_cabi_nested_mem_score\")))
(define (main) : i64
  (let
    [wide : WideMem
      (WideMem (cast 1 : u64) (cast 2 : u64) (cast 3 : u64))]
    [nested : NestedMem
      (NestedMem
        (InnerMem (cast 4 : u64) (cast 5 : u64))
        (cast 6 : u64))]
    [score-copy : (CFunc non-null (-> WideMem u64 i64)) (unsafe wide-mem-scorer)]
    [direct : i64 (let [salt : u64 (cast 7 : u64)] (unsafe (wide-mem-score wide salt)))]
    [via-ptr : i64 (score-copy wide (cast 8 : u64))]
    [made : WideMem (let [seed : u64 (cast 9 : u64)] (unsafe (wide-mem-make seed)))]
    (+ direct
      (+ via-ptr
        (+ (unsafe (nested-mem-score nested)) (cast made.a : i64))))))")

(define (compiler-backend-c-abi-sysv-memory-aggregate-arg-linux-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-c-abi-sysv-memory-aggregate-source)
    (be_state.CompilerBackendTarget.Linux))
    [(Ok asm)
      (let
        [body : String (compiler-backend-asm-function-body asm "main")]
        (and
          (asm-has? asm ".extern tl_cabi_wide_mem_score\n")
          (asm-has? asm ".extern tl_cabi_wide_mem_score_ptr\n")
          (asm-has? asm ".extern tl_cabi_wide_mem_make\n")
          (asm-has? asm ".extern tl_cabi_nested_mem_score\n")
          (asm-has? asm "    call tl_cabi_wide_mem_score\n")
          (compiler-backend-register-indirect-call? asm)
          (asm-has? asm "    call tl_cabi_wide_mem_make\n")
          (asm-has? asm "    call tl_cabi_nested_mem_score\n")
          (asm-has? body "    movups 128(%rsp), %xmm15\n")
          (asm-has? body "    movups %xmm15, (%rsp)\n")
          (asm-has? body "    movq %rax, 16(%rsp)\n")
          (asm-lacks?
            body
            "    leaq 0(%rsp), %r10\n"
            "16(%r11)"
            "    subq $32, %rsp\n"
            "    addq $32, %rsp\n")
          (asm-lacks? asm "unsupported linux-x86_64 C aggregate ABI")
          (not
            (let
              [needle (compiler-backend-todo-marker)]
              (asm-has? asm needle)))))]
    [(Err _) false]))

(define (compiler-backend-c-abi-sysv-two-register-return-source) : String
  "(defstruct PairI64 (:repr c) (lo i64) (hi i64))
(defstruct MixIF (:repr c) (tag u64) (value f64))
(defstruct PairF64 (:repr c) (x f64) (y f64))
(unsafe (extern (pair-i64-make [seed : i64]) : PairI64 (:symbol \"tl_cabi_pair_i64_make\")))
(unsafe (extern pair-i64-maker (:symbol \"tl_cabi_pair_i64_make_ptr\") : (CFunc non-null (-> i64 PairI64))))
(unsafe (extern (mix-if-make [seed : i64]) : MixIF (:symbol \"tl_cabi_mix_if_make\")))
(unsafe (extern (pair-f64-make [seed : i64]) : PairF64 (:symbol \"tl_cabi_pair_f64_make\")))
(define (main) : i64
  (let
    [pair : PairI64 (unsafe (pair-i64-make 1))]
    [pair2 : PairI64 ((unsafe pair-i64-maker) 4)]
    [mixed : MixIF (unsafe (mix-if-make 2))]
    [floats : PairF64 (unsafe (pair-f64-make 3))]
    (+ pair.lo
      (+ pair.hi
        (+ pair2.lo
          (+ pair2.hi
            (+ (cast mixed.tag : i64)
              (+ (cast mixed.value : i64)
                (+ (cast floats.x : i64)
                   (cast floats.y : i64))))))))))")

(define (compiler-backend-c-abi-sysv-two-register-return-linux-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-c-abi-sysv-two-register-return-source)
    (be_state.CompilerBackendTarget.Linux))
    [(Ok asm)
      (and
        (asm-has? asm ".extern tl_cabi_pair_i64_make\n")
        (asm-has? asm ".extern tl_cabi_pair_i64_make_ptr\n")
        (asm-has? asm ".extern tl_cabi_mix_if_make\n")
        (asm-has? asm ".extern tl_cabi_pair_f64_make\n")
        (asm-has? asm "    call tl_cabi_pair_i64_make\n")
        (compiler-backend-register-indirect-call? asm)
        (and
          (asm-has? asm "    movq %rdx, 8(%r11)\n")
          (asm-has? asm "    movsd %xmm0, 8(%r11)\n")
          (asm-has? asm "    movsd %xmm1, 8(%r11)\n")
          (asm-lacks? asm "two-register aggregate return ABI")
          (not
            (let
              [needle (compiler-backend-todo-marker)]
              (asm-has? asm needle)))
          true
          true
          true)
        true)]
    [(Err _) false]))

(define (compiler-backend-varargs-ffi-ok?) : bool
  (and
    (match (mir_text.emit-source-for-target
      (compiler-backend-varargs-ffi-linux-source)
      (be_state.CompilerBackendTarget.Linux))
      [(Ok asm)
        (and
          (asm-has? asm ".extern snprintf\n")
          (asm-has? asm "    movl $1, %eax\n    call snprintf\n")
          true)]
      [(Err _) false])
    (match (mir_text.emit-source-for-target
      (compiler-backend-varargs-ffi-windows-source)
      (be_state.CompilerBackendTarget.Windows))
      [(Ok asm)
        (and
          (asm-has? asm ".extern _snprintf\n")
          (asm-has? asm "    movq %xmm3, %r9\n")
          (asm-has? asm "    call _snprintf\n")
          true)]
      [(Err _) false])))

(define (compiler-backend-c-abi-bool-return-source) : String
  "(unsafe (extern (foreign-bool) : bool (:symbol \"tl_cabi_bool_return\")))
(define (main) : i64
  (if (unsafe (foreign-bool)) 42 1))")

(define (compiler-backend-c-abi-direct-bool-return-ok?) : bool
  (asm-ok?
    (mir_text.emit-source-for-target
      (compiler-backend-c-abi-bool-return-source)
      (be_state.CompilerBackendTarget.Linux))
    (has
      ".extern tl_cabi_bool_return\n"
      "    call tl_cabi_bool_return\n"
      "    movzbl %al, %eax\n")))

(define (compiler-backend-c-abi-bool-return-ok?) : bool
  (compiler-backend-c-abi-direct-bool-return-ok?))

(define (compiler-backend-extern-value-fnptr-source) : String
  "(unsafe (extern raw-value (:symbol \"tl_test_raw_value\") : i64))
(unsafe (extern raw-fn (:symbol \"tl_test_raw_fn\") : (CFunc non-null (-> i64 i64))))
(unsafe (extern (direct-fn [x : i64]) : i64 (:symbol \"tl_test_direct_fn\")))
(define (main) : i64
  (+ (unsafe raw-value) (+ ((unsafe raw-fn) 41) (unsafe (direct-fn 1)))))")

(define (compiler-backend-extern-value-fnptr-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-extern-value-fnptr-source)
    target)
    [(Ok asm)
      (and
        (asm-has? asm ".extern tl_test_raw_value\n")
        (asm-has? asm ".extern tl_test_raw_fn\n")
        (asm-has? asm ".extern tl_test_direct_fn\n")
        (compiler-backend-register-indirect-call? asm)
        (asm-has? asm "    call tl_test_direct_fn\n")
        (asm-has? asm "tl_test_raw_fn(%rip)")
        (asm-lacks? asm "    call tl_test_raw_fn\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-extern-value-fnptr-ok?) : bool
  (and
    (compiler-backend-extern-value-fnptr-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-extern-value-fnptr-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-mutable-global-function-value-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (lower_tests.compiler-lower-mutable-global-function-value-source)
    target)
    [(Ok asm)
      (let
        [body : String (compiler-backend-asm-function-body asm "_tl_invoke")]
        (and
          (asm-has? body "_tl_callback(%rip)")
          (asm-has? body "    call *(")
          (asm-lacks? body "    call _tl_callback\n")
          ;; Ordinary named function definitions remain direct-call targets.
          (asm-has? asm "    call _tl_invoke\n")))]
    [(Err _) false]))

(define (compiler-backend-mutable-global-function-value-ok?) : bool
  (and
    (compiler-backend-mutable-global-function-value-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-mutable-global-function-value-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-program-argv-entry-capture-source) : String
  "(unsafe (extern (fixture-strlen [arg0 : (Ptr u8)]) : i64 (:symbol \"strlen\")))
(define (main) : i64
  (let
    [argv : (Ptr (Ptr u8)) (unsafe (program-argv))]
    [raw : (Ptr u8) (unsafe (ptr-read (ptr-offset argv 1)))]
    (unsafe (fixture-strlen raw))))")

(define (compiler-backend-program-argv-entry-capture-ok?) : bool
  (match (mir_text.emit-source
    (compiler-backend-program-argv-entry-capture-source))
    [(Ok asm)
      (and
        (and
          (asm-has? asm "_tl_start:\n")
          (asm-has? asm "    movq 0(%rsp), %rax\n")
          (asm-has? asm "    movq %rax, .L_tl_argc(%rip)\n")
          (asm-has? asm "    leaq 8(%rsp), %rax\n")
          (asm-has? asm "    movq %rax, .L_tl_argv(%rip)\n")
          (asm-has? asm "    call strlen\n")
          (asm-lacks? asm ".L_tl_arg_count:\n")
          (asm-lacks? asm ".L_tl_arg:\n"))
        (asm-has?
          asm
          "    movq %rax, .L_tl_argc(%rip)\n    leaq 16(%rsp,%rax,8), %rax\n"))]
    [(Err _) false]))

(define (compiler-backend-arg-runtime-source) : String
  "(unsafe (extern (runtime-arg [arg0 : i64]) : String (:symbol \".L_tl_arg\")))
(define (io.arg [index : i64]) : String
  (unsafe (runtime-arg index)))
(define (main) : i64
  (length (io.arg 0)))")

(define (compiler-backend-arg-runtime-abort-ok?) : bool
  (and
    (match (mir_text.emit-source-for-target
      (compiler-backend-arg-runtime-source)
      (be_state.CompilerBackendTarget.Linux))
      [(Ok asm)
        (and
          (and
            (asm-has? asm ".extern _u2eL_tl_arg\n")
            (asm-has? asm "    call _u2eL_tl_arg\n")
            (asm-lacks? asm ".L_tl_arg:\n")
            (asm-lacks? asm ".L_tl_abort:\n")
            (asm-lacks? asm ".L_tl_arg_oob_msg:\n")
            (asm-lacks? asm "    call .L_tl_abort\n")
            (asm-lacks? asm "tl_alloc:\n")
            (asm-has? asm ".L_tl_argc:\n"))
          (asm-has? asm ".L_tl_argv:\n")
          (asm-lacks? asm ".extern .L_tl_abort\n"))]
      [(Err _) false])
    (match (mir_text.emit-source-for-target
      (compiler-backend-arg-runtime-source)
      (be_state.CompilerBackendTarget.Windows))
      [(Ok asm)
        (and
          (asm-has? asm ".extern _u2eL_tl_arg\n")
          (asm-has? asm "    call _u2eL_tl_arg\n")
          (asm-lacks? asm ".L_tl_arg:\n")
          (asm-lacks? asm ".L_tl_abort:\n")
          (asm-lacks? asm ".L_tl_arg_oob_msg:\n")
          (asm-lacks? asm "    call .L_tl_abort\n")
          (asm-lacks? asm ".extern _write\n")
          (asm-lacks? asm ".extern .L_tl_abort\n"))]
      [(Err _) false])))

;; Backend-owned replacement for the Rust `string.string-ref` emit-shape checks:
;; source-level string indexing should keep literal string data, use an
;; unsigned bounds check, call the out-of-bounds helper, and zero-extend the
;; selected byte into the char result.
(define (compiler-backend-string-ref-source) : String
  "(define sample : String \"az\")
(define (pick [i : i64]) : char (__tl_string_ref sample i))
(define (main) : i64 0)")

(define (compiler-backend-string-ref-shape-ok?) : bool
  (match (compiler-backend-emit-stdlib-source
    "stdlib/string.tl"
    (compiler-backend-string-ref-source))
    [(Ok asm)
      (and
        (asm-has? asm ".L_tl_str_data_l2_12961_16211:")
        (asm-lacks? asm ".L_tl_str_l2_12961_16211:")
        (asm-has? asm "    .ascii \"az\"\n")
        (asm-has? asm "    .quad .L_tl_str_data_l2_12961_16211\n")
        (asm-lacks? asm "    cmpq %r11, %rax\n")
        ;; The passing check falls through; the abort call is cold.
        (asm-has?
          asm
          "    cmpq %r12, %rbx\n    jae .Lf1_str_bounds_ok.0.cold\n"
          ".Lf1_str_bounds_ok.0.cold:\n    movq %r12, %rdx\n    movq %rbx, %rsi\n    xorl %ecx, %ecx\n    call .L_tl_abort_tl_oob_abort_at\n.L_tl_abort_site_1_bounds:\n    .tl_abort_row _tl_pick, .L_tl_abort_site_1_bounds, .L_tl_abort_path_l16_54620537_2012834829, \"stdlib/string.tl\", 8226, tl_oob_abort_at\n")
        (asm-has? asm "    call .L_tl_abort_tl_oob_abort_at\n")
        (asm-lacks? asm "tl_oob_abort:\n")
        (asm-has? asm "    .quad 2\n")
        (asm-has? asm "movzbl")
        (asm-lacks? asm "movsbq (%r10)")
        (asm-lacks? asm "    movq 8(%r10), %rax\n" "    jge .Lf1_str_bounds_ok")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-aggregate-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-aggregate-source))
    [(Ok asm)
      (and
        ;; sret ABI: aggregate returns write the caller's sret slot
        ;; instead of arena-allocating a 16-byte object.
        (not (compiler-backend-string-contains-alloc-size? asm 16))
        ;; A payload-free variant is its inline tag, not a data object.
        (asm-lacks? asm "_tl___enum_obj_Shape_Nothing")
        (asm-has? asm "    movq $1, (%rdi)\n")
        (asm-has? asm "    movq $2, (%rdi)\n")
        (asm-lacks? asm "    call _tl_Point\n")
        (asm-lacks? asm "    call _tl_Nothing\n")
        (asm-lacks? asm "    call _tl_Circle\n")
        (asm-lacks? asm "    call _tl_Pair\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

;; Backend-owned replacement for representative aggregate storage emit-shape checks.
(define (compiler-backend-aggregate-return-source) : String
  "(defenum Shape (Circle i64) (Square i64) (Nothing))
(defstruct Point (x i64) (y i64))
(define (mk-shape) : Shape (Circle 7))
(define (mk-point) : Point (Point 1 2))
(define (mk-string) : String \"hi\")
(define (main) : i64
  (let [point : Point (mk-point)]
    (+ (match (mk-shape) [(Circle r) r] [(Square s) s] [Nothing 0])
      (+ point.y (length (mk-string))))))")

(define (compiler-backend-aggregate-return-shape-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-aggregate-return-source))
    [(Ok asm)
      (and
        ;; sret ABI: struct/enum returns write the result through the
        ;; caller-provided sret slot -- no per-return arena allocation.
        (= (compiler-backend-alloc-call-count asm) 0)
        (not (compiler-backend-string-contains-alloc-size? asm 16))
        (asm-has? asm "    movl $7, %eax\n")
        (asm-has? asm "    movl $1, %eax\n")
        (asm-has? asm "    movl $2, %")
        (asm-has? asm ".L_tl_str_data_l2_13861_13991:")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-aggregate-global-init-source) : String
  "(defenum LocalMaybe (Some i64) (None))
(defstruct Pair (x i64) (y i64))
(defstruct Nested (label String) (choice LocalMaybe))
(define (string.concat [left : String] [right : String]) : String
  left)

(define greeting : String (string.concat \"he\" \"llo\"))
(define choice : LocalMaybe (Some 8))
(define pair : Pair (Pair 10 11))
(define cells : (__tl_dyn-array i64) (__tl_make-array i64 3))
(define nested : Nested (Nested (string.concat \"o\" \"k\") (Some 3)))

(define (main) : i64
  (+ (+ (+ (length greeting) (length cells))
        (+ pair.x pair.y))
     (+ (match choice [(Some n) n] [None 0])
        (+ (length nested.label)
           (match nested.choice [(Some n) n] [None 0])))))")

(define (compiler-backend-runtime-global-shape-ok?
  [asm : (& asm str)]
  [name : String]) : bool
  (let
    [symbol : String (str_cat.str-cat "_tl_" name)]
    [init-symbol : String (str_cat.str-cat "_tl___global_init_" name)]
    (and
      ;; A register-group global (e.g. `pair`) reserves 16 inline bytes; an
      ;; inline aggregate global (e.g. `nested`) reserves its own byte size;
      ;; an 8-byte handle/scalar global reserves 8. Accept any of them.
      (or
        (let
          [needle (str_cat.str-cat ".comm " symbol ", 8, 8\n")]
          (asm-has? asm needle))
        (let
          [needle (str_cat.str-cat ".comm " symbol ", 16, 8\n")]
          (asm-has? asm needle))
        (let
          [needle (str_cat.str-cat ".comm " symbol ", 24, 8\n")]
          (asm-has? asm needle))
        (let
          [needle (str_cat.str-cat ".comm " symbol ", 32, 8\n")]
          (asm-has? asm needle)))
      (let
        [needle (str_cat.str-cat "    call " init-symbol "\n")]
        (asm-has? asm needle))
      ;; The startup sequence installs the initializer result: a word store
      ;; for a word cell, or the inline cell passed as the hidden result
      ;; pointer for an inline aggregate.
      (or
        (let
          [needle (str_cat.str-cat "    movq %rax, " symbol "(%rip)\n")]
          (asm-has? asm needle))
        (let
          [needle
            (str_cat.str-cat
              "    leaq "
              symbol
              "(%rip), %rdi\n    call "
              init-symbol
              "\n")]
          (asm-has? asm needle)))
      (let
        [needle (str_cat.str-cat init-symbol ":\n" "")]
        (asm-has? asm needle))
      (or
        (let
          [needle (str_cat.str-cat "    movq " symbol "(%rip), %rax\n")]
          (asm-has? asm needle))
        (let
          [needle (str_cat.str-cat "    movq " symbol "(%rip), %r10\n")]
          (asm-has? asm needle))
        ;; A register-group or inline aggregate global is read via its
        ;; address, or one field at a constant offset from it.
        (let
          [needle (str_cat.str-cat "    leaq " symbol "(%rip), %r" "")]
          (asm-has? asm needle))
        (let
          [needle (str_cat.str-cat "    movq " symbol "+" "")]
          (asm-has? asm needle))))))

(define (compiler-backend-aggregate-global-init-shape-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-aggregate-global-init-source))
    [(Ok asm)
      (and
        (and
          (compiler-backend-runtime-global-shape-ok? asm "greeting")
          (compiler-backend-runtime-global-shape-ok? asm "choice")
          (compiler-backend-runtime-global-shape-ok? asm "pair")
          (compiler-backend-runtime-global-shape-ok? asm "cells")
          (compiler-backend-runtime-global-shape-ok? asm "nested")
          (asm-has? asm "_tl_start:\n")
          (asm-has?
            asm
            ".L_tl_main_stack_mmap_error:\n"
            "    movl $1, %eax\n    movl $2, %edi\n    leaq .L_tl_main_stack_mmap_error(%rip), %rsi\n    movl $34, %edx\n    syscall\n    movl $231, %eax\n    movl $134, %edi\n    syscall\n")
          (not
            (let
              [needle (compiler-backend-todo-marker)]
              (asm-has? asm needle)))))]
    [(Err _) false]))

(define (compiler-backend-aggregate-storage-shape-ok?) : bool
  (and
    (compiler-backend-aggregate-return-shape-ok?)
    (compiler-backend-aggregate-global-init-shape-ok?)))

;; Backend-owned replacement for closure/lambda emit-shape checks.
;; The source uses synthetic lambda lowered names because AstExpr.Lambda lowering
;; is tracked separately; this pins the backend descriptor, adapter, and
;; indirect-call shape produced by the same IR names.
;; The closure entry adapter forwards its argument registers and tail-jumps to
;; the target (`jmp _tl_f...`) rather than calling it from a frame.
(define (compiler-backend-closure-literal-source) : String
  "(define (__tl_lambda_main_0 [x : i64]) : i64 (+ x 1))
(define (main) : i64
  (let [f : (-> i64 i64) __tl_lambda_main_0]
    (f 41)))")

(define (compiler-backend-closure-inferred-source) : String
  "(define (__tl_lambda_main_0 [x : i64]) : i64
  (let [y : i64 (+ x 1)]
    y))
(define (main) : i64
  (let [f : (-> i64 i64) __tl_lambda_main_0]
    (f 41)))")

(define (compiler-backend-closure-aggregate-return-source) : String
  "(defenum Box (BoxI i64))
(defstruct Pair (x i64) (y i64))

(define (__tl_lambda_main_0) : String \"hello\")
(define (__tl_lambda_main_1) : Box (BoxI 11))
(define (__tl_lambda_main_2) : (__tl_dyn-array i64) (__tl_make-array i64 13))
(define (__tl_lambda_main_3) : Pair (Pair 1 13))

(define (main) : i64
  (let [mk-string : (-> String) __tl_lambda_main_0]
        [mk-enum : (-> Box) __tl_lambda_main_1]
        [mk-array : (-> (__tl_dyn-array i64)) __tl_lambda_main_2]
        [mk-struct : (-> Pair) __tl_lambda_main_3]
        [pair : Pair (mk-struct)]
    (+ (length (mk-string))
      (+ (match (mk-enum) [(BoxI n) n])
        (+ (array-length (mk-array)) pair.y)))))")

(define (compiler-backend-closure-literal-shape-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-closure-literal-source))
    [(Ok asm)
      (and
        (asm-has? asm "_tl_f")
        (asm-has? asm ".L_tl_fn_desc___tl_lambda_main_0:\n")
        (asm-has? asm "    .quad .L_tl_fn_entry___tl_lambda_main_0\n")
        (asm-has? asm ".L_tl_fn_entry___tl_lambda_main_0:\n")
        (asm-has? asm "    jmp _tl_f")
        (asm-has? asm "    leaq .L_tl_fn_desc___tl_lambda_main_0(%rip), ")
        (asm-has? asm "    jmp *%rax\n")
        (asm-has? asm "    movq 8(%r11), %rdi\n    movq (%r11), %rax\n")
        (asm-lacks?
          (compiler-backend-asm-function-body asm "main")
          "    call *")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-closure-inferred-shape-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-closure-inferred-source))
    [(Ok asm)
      (and
        (asm-has? asm "_tl_f")
        (asm-has? asm "    jmp _tl_f")
        (asm-has?
          asm
          "    movq 8(%r11), %rdi\n    movq (%r11), %rax\n    jmp *%rax\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-closure-aggregate-return-shape-ok?) : bool
  (match (mir_text.emit-source
    (compiler-backend-closure-aggregate-return-source))
    [(Ok asm)
      (and
        (>= (test_support.compiler-backend-string-count asm ".globl _tl_f") 4)
        (asm-has? asm "_tl_f")
        (asm-has? asm "    jmp _tl_f")
        (asm-has? asm "main:\n")
        (asm-has? asm ".L_tl_fn_desc___tl_lambda_main_0:\n")
        (asm-has? asm ".L_tl_fn_desc___tl_lambda_main_1:\n")
        (asm-has? asm ".L_tl_fn_desc___tl_lambda_main_2:\n")
        (asm-has? asm ".L_tl_fn_desc___tl_lambda_main_3:\n")
        (asm-has? asm ".L_tl_fn_entry___tl_lambda_main_0:\n")
        (asm-has? asm ".L_tl_fn_entry___tl_lambda_main_1:\n")
        (asm-has? asm ".L_tl_fn_entry___tl_lambda_main_2:\n")
        (asm-has? asm ".L_tl_fn_entry___tl_lambda_main_3:\n")
        (asm-has? asm "    .quad .L_tl_fn_entry___tl_lambda_main_0\n")
        (asm-has? asm "    .quad .L_tl_fn_entry___tl_lambda_main_1\n")
        (asm-has? asm "    .quad .L_tl_fn_entry___tl_lambda_main_2\n")
        (asm-has? asm "    .quad .L_tl_fn_entry___tl_lambda_main_3\n")
        (asm-has? asm "tl_alloc:\n")
        ;; sret ABI: only the heap-backed (Array) closure return
        ;; still allocates; Box/Pair/String returns use sret/static data.
        (>= (compiler-backend-alloc-call-count asm) 1)
        (>=
          (test_support.compiler-backend-string-count
            asm
            "    movq 8(%r11), %rdi\n    call *(%r11)\n")
          4)
        (asm-lacks? asm "    movq (%r11), %rax\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-test-emit-debug-source
  [src : String]
  [target : be_state.CompilerBackendTarget]) : be_state.ResultCompilerBackend
  (let
    [request : lower.CompilerLowerRequest
      (lower.compiler-lower-request
        (backend.compiler-backend-lower-mode-for-target target (Scalar)))]
    (set! request.executable true)
    (set! request.debug-info true)
    (match (lower.lower-compiler-source-with-request "<source>" src (& request))
      [(Ok program spans owner)
        (let
          [result : be_state.ResultCompilerBackend
            (mir_text.emit-program-target-with-mode
              program
              target
              (Scalar)
              spans
              true)]
          (lower.compiler-lower-arena-state-release!
            (lower.compiler-lower-state-arenas owner))
          result)]
      [(Err diag) (Err diag)])))

(define (compiler-backend-closure-debug-cfi-balanced-ok?) : bool
  (let
    [result : be_state.ResultCompilerBackend
      (compiler-backend-test-emit-debug-source
        (compiler-backend-closure-literal-source)
        (Linux))]
    (match result
      [(Ok asm)
        (and
          (>
            (test_support.compiler-backend-string-count asm ".cfi_startproc")
            1)
          (=
            (test_support.compiler-backend-string-count asm ".cfi_startproc")
            (test_support.compiler-backend-string-count asm ".cfi_endproc")))]
      [(Err _) false])))

(define (compiler-backend-closure-emit-shape-ok?) : bool
  (and
    (compiler-backend-closure-literal-shape-ok?)
    (compiler-backend-closure-inferred-shape-ok?)
    (compiler-backend-closure-aggregate-return-shape-ok?)
    (compiler-backend-closure-debug-cfi-balanced-ok?)))

(define (compiler-backend-enum-match-ok?) : bool
  ;; `Maybe (None) (Some i64)` is a 16-byte register-resident enum, so the
  ;; tag is matched on a register-held word (no `cmpq $0, (%r10)` heap deref) and
  ;; the payload is read from word1 rather than `8(%r10)`. Those memory-shape
  ;; assertions are obsolete; what remains representation-agnostic is that the
  ;; match lowers to comparison arms and neither variant is built via a runtime
  ;; constructor call (None is an immediate tag, Some is an CompilerIrInstr.Pack).
  (match (mir_text.emit-source (compiler-backend-enum-match-source))
    [(Ok asm)
      (and
        (or (asm-has? asm "_tl_score") (asm-has? asm "_tl_f"))
        (asm-has? asm "_match_arm.")
        (asm-lacks? asm "    call _tl_None\n")
        (asm-lacks? asm "    call _tl_Some\n"))]
    [(Err _) false]))

(define (compiler-backend-never-branch-register-group-ok?) : bool
  (asm-ok?
    (mir_text.emit-source (compiler-backend-never-branch-register-group-source))
    (has "main:\n")
    (lacks "register-group")))

;; Scalar backend emission intentionally uses the stack-only plan by default for
;; cold compile speed; allocator behavior is still covered in compiler_regalloc.tl
;; and by AVX/vector backend smoke paths.
(define (compiler-backend-regalloc-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-regalloc-source))
    [(Ok asm)
      (and
        (or (asm-has? asm "_tl_calc") (asm-has? asm "_tl_f"))
        ;; Every value of this call-free leaf has a register: no frame.
        (asm-lacks?
          (compiler-backend-asm-function-body asm "_tl_calc")
          "(%rsp)"
          "    pushq ")
        (asm-has? asm "    imulq ")
        (asm-lacks? asm "    movq %r12, -")
        true)]
    [(Err _) false]))

(define (compiler-backend-regalloc-f64-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-regalloc-f64-source))
    [(Ok asm)
      (and
        ;; Red-zone frame slots: the two literals are copied to their named
        ;; slots, and the sum reads the right one from memory.
        (asm-has? asm "_tl_sum:\n")
        (asm-has?
          asm
          "    movsd -32(%rsp), %xmm0\n    addsd -16(%rsp), %xmm0\n    movsd %xmm0, -8(%rsp)\n    movsd -8(%rsp), %xmm0\n    ret\n")
        (asm-lacks? asm "    addsd %xmm1, %xmm0\n")
        (not
          (let
            [text (compiler-backend-asm-function-body asm "_tl_sum")]
            (asm-has? text "%xmm1"))))]
    [(Err _) false]))

(define (compiler-backend-test-global-builder-push!
  [builder : (&mut builder ir.CompilerIrGlobalBuilder)]
  [name : String]
  [ty : ast.AstType]
  [value : ir.CompilerIrValue]) : unit
  (ir.compiler-ir-global-builder-push!
    builder
    (ir.CompilerIrGlobal.Global
      (ci.intern name)
      ty
      (Const value)
      (ir.CompilerIrGlobalStorage.Word))))

(define (compiler-backend-test-global-seq-single
  [name : String]
  [ty : ast.AstType]
  [value : ir.CompilerIrValue]) : ir.CompilerIrGlobalSeq
  (let
    [builder : ir.CompilerIrGlobalBuilder
      (ir.compiler-ir-global-builder-with-capacity 1)]
    (compiler-backend-test-global-builder-push! (&mut builder) name ty value)
    (ir.compiler-ir-global-builder-to-seq builder)))

(define (compiler-backend-test-two-i64-globals
  [first-name : String]
  [first-value : i64]
  [second-name : String]
  [second-value : i64]) : ir.CompilerIrGlobalSeq
  (let
    [builder : ir.CompilerIrGlobalBuilder
      (ir.compiler-ir-global-builder-with-capacity 2)]
    (compiler-backend-test-global-builder-push!
      (&mut builder)
      first-name
      (I64)
      (I64 first-value))
    (compiler-backend-test-global-builder-push!
      (&mut builder)
      second-name
      (I64)
      (I64 second-value))
    (ir.compiler-ir-global-builder-to-seq builder)))

(define (compiler-backend-call-save-test-globals) : ir.CompilerIrGlobalSeq
  (let
    [globals : ir.CompilerIrGlobalBuilder
      (ir.compiler-ir-global-builder-with-capacity 9)]
    (compiler-backend-test-global-builder-push!
      (&mut globals)
      "g0"
      (I64)
      (I64 0))
    (compiler-backend-test-global-builder-push!
      (&mut globals)
      "g1"
      (I64)
      (I64 0))
    (compiler-backend-test-global-builder-push!
      (&mut globals)
      "g2"
      (I64)
      (I64 0))
    (compiler-backend-test-global-builder-push!
      (&mut globals)
      "g3"
      (I64)
      (I64 0))
    (compiler-backend-test-global-builder-push!
      (&mut globals)
      "g4"
      (I64)
      (I64 0))
    (compiler-backend-test-global-builder-push!
      (&mut globals)
      "g5"
      (I64)
      (I64 0))
    (compiler-backend-test-global-builder-push!
      (&mut globals)
      "g6"
      (I64)
      (I64 0))
    (compiler-backend-test-global-builder-push!
      (&mut globals)
      "g5b"
      (I64)
      (I64 0))
    (compiler-backend-test-global-builder-push!
      (&mut globals)
      "g5c"
      (I64)
      (I64 0))
    (ir.compiler-ir-global-builder-to-seq globals)))

(define (compiler-backend-call-save-main-instrs) : ir.CompilerIrInstrSeq
  (let
    [instrs : ir.CompilerIrInstrSeq (ir.compiler-ir-instr-seq-empty)]
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend (irt.instr "return 0") instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (Store (ci.intern "g5c") (Var 5) (I64))
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (Store (ci.intern "g5b") (Var 5) (I64))
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (Store (ci.intern "g6") (Var 6) (I64))
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (Store (ci.intern "g5") (Var 5) (I64))
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (Store (ci.intern "g4") (Var 4) (I64))
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (Store (ci.intern "g3") (Var 3) (I64))
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (Store (ci.intern "g2") (Var 2) (I64))
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (Store (ci.intern "g1") (Var 1) (I64))
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (Store (ci.intern "g0") (Var 0) (I64))
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (ir.ir-call 7 (ci.intern "side_effect") (Nil) (Unit))
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (irt.instr "%6 = mov 6 : i64")
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (irt.instr "%5 = mov 5 : i64")
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (irt.instr "%4 = mov 4 : i64")
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (irt.instr "%3 = mov 3 : i64")
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (irt.instr "%2 = mov 2 : i64")
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (irt.instr "%1 = mov 1 : i64")
        instrs))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (irt.instr "%0 = mov 0 : i64")
        instrs))
    instrs))

(define (compiler-backend-call-save-program) : ir.CompilerIrProgram
  (Program
    (compiler-backend-call-save-test-globals)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (ci.intern "side_effect")
        (ir.compiler-ir-param-seq-empty)
        (Unit)
        1
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "entry")
            (compiler-backend-test-instr-seq-prepend
              (ir.CompilerIrInstr.Xgetbv 0 (ir.CompilerIrValue.I64 0))
              (compiler-backend-test-instr-seq-prepend
                (Return No)
                (ir.compiler-ir-instr-seq-empty)))))
        Ordinary
        false)
      (ir.compiler-ir-function-seq-prepend
        (Function
          (ci.intern "main")
          (ir.compiler-ir-param-seq-empty)
          (I64)
          8
          (ir.compiler-ir-blocks
            (ir.CompilerIrBlock.Block
              (ir.compiler-ir-label "entry")
              (compiler-backend-call-save-main-instrs)))
          Ordinary
          false)
        (ir.compiler-ir-function-seq-empty)))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-call-save-r9-wrap-ok?) : bool
  (let
    ;; Construct the fixture (and intern every symbol it uses) before taking
    ;; the two exact job capabilities.  The A/B/A/B sequence below must not
    ;; rely on the active compatibility table or a process-global option.
    [program : ir.CompilerIrProgram (compiler-backend-call-save-program)]
    [intern-state : ci.InternCompatState
      (ci.intern-compat-state-capture-active)]
    [state-a : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [state-b : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new intern-state)]
    [_set-a : unit
      (be_state.compiler-backend-state-set-scalar-registers-enabled!
        state-a
        true)]
    [_set-b : unit
      (be_state.compiler-backend-state-set-scalar-registers-enabled!
        state-b
        false)]
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
    [a1-result : be_state.ResultCompilerBackend
      (compiler-backend-test-emit-program-with-state
        state-a
        (be_state.CompilerBackendTarget.Linux)
        program
        spans
        true)]
    [b1-result : be_state.ResultCompilerBackend
      (compiler-backend-test-emit-program-with-state
        state-b
        (be_state.CompilerBackendTarget.Linux)
        program
        spans
        true)]
    [a2-result : be_state.ResultCompilerBackend
      (compiler-backend-test-emit-program-with-state
        state-a
        (be_state.CompilerBackendTarget.Linux)
        program
        spans
        true)]
    [b2-result : be_state.ResultCompilerBackend
      (compiler-backend-test-emit-program-with-state
        state-b
        (be_state.CompilerBackendTarget.Linux)
        program
        spans
        true)]
    [a1 : String
      (match (& a1-result)
        [(Ok asm) (string.copy asm)]
        [(Err _) ""])]
    [b1 : String
      (match (& b1-result)
        [(Ok asm) (string.copy asm)]
        [(Err _) ""])]
    [a2 : String
      (match (& a2-result)
        [(Ok asm) (string.copy asm)]
        [(Err _) ""])]
    [b2 : String
      (match (& b2-result)
        [(Ok asm) (string.copy asm)]
        [(Err _) ""])]
    [a-shape-ok : bool
      (and
        (asm-has? a1 "    call _tl_side_effect\n")
        ;; The callee clobbers only %rax, %rcx and %rdx, so %r8 to %r11 hold
        ;; their values across the call and need no save and restore around it.
        (asm-lacks? a1 "    movq %r9, %rax\n    movq %rax, -")
        (asm-lacks? a1 "(%rbp), %r9\n")
        (asm-has? a1 "    movq %r8, _tl_g5(%rip)\n")
        (asm-has? a1 "    movq %r8, _tl_g5b(%rip)\n")
        (asm-has?
          a1
          "    movq %r9, _tl_g2(%rip)\n"
          "    movq %rsi, _tl_g4(%rip)\n")
        ;; Only the seventh value needs a callee-saved register.
        (asm-has? a1 "    movl $6, %r15d\n" "    movq %r15, _tl_g6(%rip)\n")
        (= (test_support.compiler-backend-string-count a1 "    pushq ") 1))]
    (and
      (match a1-result
        [(Ok _) true]
        [(Err _) false])
      (match b1-result
        [(Ok _) true]
        [(Err _) false])
      (match a2-result
        [(Ok _) true]
        [(Err _) false])
      (match b2-result
        [(Ok _) true]
        [(Err _) false])
      (string.eq a1 a2)
      (string.eq b1 b2)
      (not (string.eq a1 b1))
      (be_state.compiler-backend-state-scalar-registers-enabled? state-a)
      (not (be_state.compiler-backend-state-scalar-registers-enabled? state-b))
      a-shape-ok)))

;; #4720: an outlined shifted loop bound becomes `0 < word-count` after loop
;; rotation. On Win64, word-count may be homed in %r9; materialising the
;; immediate LHS into that same register would silently turn the pre-test into
;; a self-compare. Keep the function address-taken so opt2 cannot inline away the
;; allocation shape, then emit the full lower -> opt2 -> scalar-regalloc path.
;;
;; The address-take is a GLOBAL initialised with the function, and every fixture
;; below that needs one spells it the same way. A wrapper such as
;; `(define (keep [f : T]) : i64 0)` called from `main` does not hold anything:
;; a wrapper whose body ignores its parameter is inlined at its site (a tail
;; call site included, via opt-inline-try-with-spans's TailCall arm), the
;; argument goes with it, and the subject is then unreferenced and pruned
;; before it is ever emitted. A global holding the address is not a call at
;; all, so nothing can dissolve it: the census reads it as address-taken (so the
;; subject is never inlined) and the pruner reads it as a root (so the subject
;; is always emitted).
(define compiler-backend-shifted-loop-bound-source : String
  "(define (array-zero-count [buf : (MutPtr u8)] [byte-count : i64]) : i64
  (let
    [word-count : i64 (shr byte-count 3)]
    [tail-start : i64 (* word-count 8)]
    [slots : (MutPtr u64) (unsafe (ptr-cast buf : (MutPtr u64)))]
    [w : i64 0]
    [i : i64 tail-start]
    (begin
      (while (< w word-count)
        (begin
          (unsafe (ptr-write! (ptr-offset slots w) (cast 0 : u64)))
          (set! w (+ w 1))))
      (while (< i byte-count)
        (begin
          (unsafe (ptr-write! (ptr-offset buf i) (cast 0 : u8)))
          (set! i (+ i 1))))
      w)))
(define keep : (-> (MutPtr u8) i64 i64) array-zero-count)
(define (main) : i64 0)")

(define (compiler-backend-emit-source-opt2-for-target
  [source : String]
  [target : be_state.CompilerBackendTarget]) : be_state.ResultCompilerBackend
  (compiler-backend-emit-source-opt2-for-target-and-entry source target true))

(define (compiler-backend-emit-source-opt2-for-target-and-entry
  [source : String]
  [target : be_state.CompilerBackendTarget]
  [emit-entry : bool]) : be_state.ResultCompilerBackend
  (compiler-backend-emit-source-opt2-sized source target emit-entry false))

;; The opt2 IR emitted as `-O2` or, with `size?`, as `-Os`.
(define (compiler-backend-emit-source-opt2-sized
  [source : String]
  [target : be_state.CompilerBackendTarget]
  [emit-entry : bool]
  [size? : bool]) : be_state.ResultCompilerBackend
  (match (test_support.compiler-backend-lower-source-for-target source target)
    [(Ok program spans lower-owner)
      (let
        [result : be_state.ResultCompilerBackend
          (match (opt.optimize-program-with-spans-and-level (& program) spans 2)
            [(Program optimized optimized-spans)
              (let
                [backend-state : be_state.CompilerBackendState
                  (be_state.compiler-backend-state-new
                    (ci.intern-compat-state-capture-active))]
                (be_state.compiler-backend-state-set-scalar-registers-enabled!
                  backend-state
                  true)
                (be_state.compiler-backend-state-set-optimize-for-size!
                  backend-state
                  size?)
                (compiler-backend-test-emit-program-with-state
                  backend-state
                  target
                  optimized
                  optimized-spans
                  emit-entry))])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        result)]
    [(Err diag) (Err diag)]))

;; A `stdlib.*` module fixture is library code: its module-qualified `main` is
;; an ordinary function, not the program entry, so it emits without an entry
;; point (#7071).
(define (compiler-backend-emit-library-source-for-target
  [source : String]
  [target : be_state.CompilerBackendTarget]) : be_state.ResultCompilerBackend
  (match (test_support.compiler-backend-lower-source-for-target source target)
    [(Ok program spans lower-owner)
      (let
        [result : be_state.ResultCompilerBackend
          (compiler-backend-emit-program-with-spans-for-target-and-entry
            program
            spans
            target
            false)]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        result)]
    [(Err diag) (Err diag)]))

;; Emit the scalar stack-only path used by opt0/opt1. Keeping this helper
;; separate from the opt2 helper above makes the no-register-allocation policy
;; explicit at the test boundary.
(define (compiler-backend-emit-source-stack-only-for-target-and-level
  [source : String]
  [target : be_state.CompilerBackendTarget]
  [level : i64]) : be_state.ResultCompilerBackend
  (match (test_support.compiler-backend-lower-source-for-target source target)
    [(Ok program spans lower-owner)
      (let
        [result : be_state.ResultCompilerBackend
          (match (opt.optimize-program-with-spans-and-level
            (& program)
            spans
            level)
            [(Program optimized optimized-spans)
              (let
                [backend-state : be_state.CompilerBackendState
                  (be_state.compiler-backend-state-new
                    (ci.intern-compat-state-capture-active))]
                (be_state.compiler-backend-state-set-scalar-registers-enabled!
                  backend-state
                  false)
                (compiler-backend-test-emit-program-with-state
                  backend-state
                  target
                  optimized
                  optimized-spans
                  true))])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        result)]
    [(Err diag) (Err diag)]))

(define compiler-backend-stack-only-frame-color-source : String
  "(unsafe (extern (opaque [value : i64]) : i64 (:symbol \"opaque\")))
(define (stack-only-branch-storage [condition : bool]) : i64
  (if condition
    (let
      [items : (Array i64 8) (array 1 2 3 4 5 6 7 8)]
      (let [value : i64 (array-ref items 7)] (unsafe (opaque value))))
    (let
      [items : (Array i64 8) (array 11 12 13 14 15 16 17 18)]
      (let [value : i64 (array-ref items 6)] (unsafe (opaque value))))))
(define keep-stack-only-branch-storage : (-> bool i64)
  stack-only-branch-storage)
(define (main) : i64
  (stack-only-branch-storage (= (unsafe (opaque 0)) 0)))")

(define (compiler-backend-stack-only-frame-color-target-level-ok?
  [target : be_state.CompilerBackendTarget]
  [level : i64]) : bool
  (match (compiler-backend-emit-source-stack-only-for-target-and-level
    (string.copy (& compiler-backend-stack-only-frame-color-source))
    target
    level)
    [(Ok asm)
      (let
        [body : String (compiler-backend-asm-function-body asm "_tl_f0")]
        [windows? : bool (be_facts.compiler-backend-target-windows? target)]
        [frame : String
          (if windows?
            (if (= level 0)
              "    subq $384, %rsp\n"
              "    subq $192, %rsp\n")
            (if (= level 0)
              "    subq $352, %rsp\n"
              "    subq $160, %rsp\n"))]
        (and
          (asm-has? asm "#t _tl_f0 _tl_stack_only_branch_storage\n")
          ;; Each branch's `let` adopts its literal's storage as its only home
          ;; at every level: the exact frame pins one private home per branch
          ;; and no second copy of an element.
          (asm-has? body frame)
          (or (not windows?) (asm-lacks? body "%rbp"))
          ;; The stack-only policy is unchanged: compaction must not smuggle
          ;; scalar allocation or callee-saved homes into opt0/opt1.
          (asm-lacks? body "%r12")
          (asm-lacks? body "%r13")))]
    [(Err _) false]))

;; Stack-only frames still color where the uncolored frame passes the
;; size bound, and stdlib crypto functions color at any size (the scrub
;; windows are sized against their colored frames). Sources are the branch
;; storage shape above: one at 48 elements per branch, and one at 8 under a
;; `stdlib-crypto-` name short enough to keep its full link symbol.
(define compiler-backend-stack-only-frame-color-large-source : String
  "(unsafe (extern (opaque [value : i64]) : i64 (:symbol \"opaque\")))
(define (big-branch-storage [condition : bool]) : i64
  (if condition
    (let
      [items : (Array i64 48)
        (array 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40 41 42 43 44 45 46 47 48)]
      (let [value : i64 (array-ref items 47)] (unsafe (opaque value))))
    (let
      [items : (Array i64 48)
        (array 1001 1002 1003 1004 1005 1006 1007 1008 1009 1010 1011 1012 1013 1014 1015 1016 1017 1018 1019 1020 1021 1022 1023 1024 1025 1026 1027 1028 1029 1030 1031 1032 1033 1034 1035 1036 1037 1038 1039 1040 1041 1042 1043 1044 1045 1046 1047 1048)]
      (let [value : i64 (array-ref items 46)] (unsafe (opaque value))))))
(define keep-big-branch-storage : (-> bool i64)
  big-branch-storage)
(define (main) : i64
  (big-branch-storage (= (unsafe (opaque 0)) 0)))")
(define compiler-backend-stack-only-frame-color-crypto-source : String
  "(unsafe (extern (opaque [value : i64]) : i64 (:symbol \"opaque\")))
(define (stdlib-crypto-bs [condition : bool]) : i64
  (if condition
    (let
      [items : (Array i64 8) (array 1 2 3 4 5 6 7 8)]
      (let [value : i64 (array-ref items 7)] (unsafe (opaque value))))
    (let
      [items : (Array i64 8) (array 11 12 13 14 15 16 17 18)]
      (let [value : i64 (array-ref items 6)] (unsafe (opaque value))))))
(define keep-stdlib-crypto-bs : (-> bool i64)
  stdlib-crypto-bs)
(define (main) : i64
  (stdlib-crypto-bs (= (unsafe (opaque 0)) 0)))")

;; Opt1 stack-only emission of `source`; `symbol` is the function's label.
;; `colored` is the exact frame; `uncolored` is the size measured with one slot
;; for every value.
(define (compiler-backend-stack-only-colored-frame-target-ok?
  [source : (& source str)]
  [symbol : String]
  [target : be_state.CompilerBackendTarget]
  [colored : i64]
  [uncolored : i64]) : bool
  (match (compiler-backend-emit-source-stack-only-for-target-and-level
    (string.copy source)
    target
    1)
    [(Ok asm)
      (let
        [body : String
          (compiler-backend-asm-function-body asm (string.copy (& symbol)))]
        [windows? : bool (be_facts.compiler-backend-target-windows? target)]
        [size : String (string.int->string colored)]
        [frame : String (str_cat.str-cat "    subq $" size ", %rsp\n")]
        ;; The unwind row counts the frame in units of eight bytes.
        [record : String
          (str_cat.str-cat
            "    .byte 1, 8, 3, 0\n    .byte 8, 1, "
            (string.int->string (/ colored 8))
            ", 0    # UWOP_ALLOC_LARGE "
            size
            "\n    .byte 1, 48    # UWOP_PUSH_NONVOL %rbx\n")]
        [uncolored-frame : String
          (str_cat.str-cat
            "    subq $"
            (string.int->string uncolored)
            ", %rsp\n")]
        (and
          (asm-has? body frame)
          (asm-lacks? body uncolored-frame)
          (or
            (not windows?)
            (and
              (compiler-backend-win64-row-describes? (& asm) symbol record)
              (asm-lacks? body "%rbp")))
          (asm-lacks? body "%r12")
          (asm-lacks? body "%r13")))]
    [(Err _) false]))

(define (compiler-backend-stack-only-colored-frame-ok?) : bool
  (and
    (compiler-backend-stack-only-colored-frame-target-ok?
      (& compiler-backend-stack-only-frame-color-large-source)
      "_tl_f0"
      (be_state.CompilerBackendTarget.Linux)
      800
      2440)
    (compiler-backend-stack-only-colored-frame-target-ok?
      (& compiler-backend-stack-only-frame-color-large-source)
      "_tl_f0"
      (be_state.CompilerBackendTarget.Windows)
      832
      2472)
    (compiler-backend-stack-only-colored-frame-target-ok?
      (& compiler-backend-stack-only-frame-color-crypto-source)
      "_tl_stdlib_crypto_bs"
      (be_state.CompilerBackendTarget.Linux)
      160
      520)
    (compiler-backend-stack-only-colored-frame-target-ok?
      (& compiler-backend-stack-only-frame-color-crypto-source)
      "_tl_stdlib_crypto_bs"
      (be_state.CompilerBackendTarget.Windows)
      176
      552)))

(define (compiler-backend-stack-only-frame-color-ok?) : bool
  (and
    (compiler-backend-stack-only-colored-frame-ok?)
    (compiler-backend-stack-only-frame-color-target-level-ok?
      (be_state.CompilerBackendTarget.Linux)
      0)
    (compiler-backend-stack-only-frame-color-target-level-ok?
      (be_state.CompilerBackendTarget.Linux)
      1)
    (compiler-backend-stack-only-frame-color-target-level-ok?
      (be_state.CompilerBackendTarget.Windows)
      0)
    (compiler-backend-stack-only-frame-color-target-level-ok?
      (be_state.CompilerBackendTarget.Windows)
      1)))

(define (compiler-backend-compare-self-operand?
  [body : (& body str)]
  [reg : String]) : bool
  (let
    [needle (str_cat.str-cat "    cmpq " reg ", " reg "\n")]
    (asm-has? body needle)))

;; Tail-call dispatcher shape. A multi-arm dispatch whose every arm is a TAIL
;; CALL contains no instruction control ever returns from, so no value in it has
;; to survive anything: the four parameters must keep their incoming argument
;; registers and the function must save NO callee-saved register at all. Tail
;; calls stay out of the allocator's clobber-point set (kind 6,
;; compiler-reg-clobber-instr-kind?); otherwise each parameter's coarse interval
;; hull would cover the sibling arms' tail calls and home all four in
;; callee-saved registers, with a push, an entry copy and a pop per invocation.
;;
;; Arm 1 marshals (k, y, x): %rdi keeps k while %rsi and %rdx must SWAP. That is
;; a true 2-cycle for the argument parallel move
;; (compiler-backend-emit-arg-move-list), which only exists once the parameters
;; live in argument registers -- so this fixture is also the cycle-break
;; regression test. `keep4` is the address-taking global described above; it
;; holds the dispatcher as a value so the optimizer cannot inline the whole
;; thing away.
;; The arms carry a guard so each one is more than a single block. Without it
;; they are exactly the shape the single-block inliner takes at a tail-call site
;; (opt-inline-try-with-spans's TailCall arm), the dispatcher's three `jmp`s
;; become three spliced bodies, and the tail-jump tail this fixture exists to
;; check is not emitted at all. The guard costs the fixture nothing that it
;; measures: every assertion below reads `_tl_tc_dispatch`, whose own shape --
;; the empty CSR set, the incoming argument registers, the 2-cycle break and the
;; three tail jumps -- is unchanged by what the arms contain.
(define compiler-backend-tail-dispatch-source : String
  "(define (tc-arm-a [a : i64] [b : i64] [c : i64]) : i64
  (if (< a 0)
    (- 0 a)
    (+ (* a 3) (+ (* b 5) (* c 7)))))
(define (tc-arm-b [a : i64] [b : i64] [c : i64]) : i64
  (if (< b 0)
    (- 0 b)
    (- (* a 11) (+ (* b 13) (* c 17)))))
(define (tc-arm-c [a : i64] [b : i64] [c : i64]) : i64
  (if (< c 0)
    (- 0 c)
    (+ (* a 19) (- (* b 23) (* c 29)))))
(define (tc-dispatch [k : i64] [x : i64] [y : i64] [z : i64]) : i64
  (if (= k 0)
    (tc-arm-a x y z)
    (if (= k 1)
      (tc-arm-b k y x)
      (if (= k 2)
        (tc-arm-c z x y)
        (tc-arm-a z y x)))))
(define keep4 : (-> i64 i64 i64 i64 i64) tc-dispatch)
(define (main) : i64 0)")

;; A classifier chain inside a loop, spelled with nested `if`s because the raw
;; source path lowers without the prelude that defines `or`. Its constants span
;; a window whose 64-bit mask -- bits {0,4,9,10,12,14,33,37} above base 33,
;; i.e. 146028910097 -- lands outside imm32, so no instruction operand can
;; encode it.
;;
;; The bit_test rewrite converts the chain, the mask is loop-invariant, LICM
;; hoists its `Mov` into the preheader, and the wide-literal operand rule
;; (opt-global-copy-keep-wide-left) keeps it there instead of folding the
;; literal back into the shift. Emitted, that is a `movq $imm` once in the
;; preheader plus a bare `btq` per iteration, and NO `movabsq` of the mask
;; anywhere -- `movabsq` is the emitter's operand-materialization spelling, so
;; its absence is a precise witness that the constant is not being rebuilt at
;; the test.
(define compiler-backend-wide-bit-test-mask-source : String
  "(define (wbt-classify [c : i64]) : bool
  (if (= c 33)
    true
    (if (= c 37)
      true
      (if (= c 42)
        true
        (if (= c 43)
          true
          (if (= c 45)
            true
            (if (= c 47)
              true
              (if (= c 66)
                true
                (= c 70)))))))))
(define (wbt-count [n : i64] [seed : i64]) : i64
  (let
    [i : i64 0]
    [c : i64 seed]
    [hits : i64 0]
    (begin
      (while (< i n)
        (begin
          (if (wbt-classify c)
            (set! hits (+ hits 1))
            unit)
          (set! c (+ c 1))
          (set! i (+ i 1))))
      hits)))
(define keep2 : (-> i64 i64 i64) wbt-count)
(define (main) : i64 0)")

(define (compiler-backend-wide-bit-test-mask-ok?) : bool
  (match (compiler-backend-emit-source-opt2-for-target
    (string.copy (& compiler-backend-wide-bit-test-mask-source))
    (be_state.CompilerBackendTarget.Linux))
    [(Ok asm)
      (and
        ;; The chain became one bit test.
        (asm-has? asm "    btq ")
        ;; The mask is built once, before the loop, never at the test itself.
        ;; The loop may be entered at its first block or by a `jmp` to it.
        (or
          (asm-has?
            asm
            "    movabsq $146028910097, %r10\n    xorl %eax, %eax\n.Lf1_while_body.1:\n")
          (asm-has?
            asm
            "    movabsq $146028910097, %r10\n    xorl %eax, %eax\n    jmp .Lf1_while_body.1\n"))
        (= (test_support.compiler-backend-string-count asm "$146028910097") 1))]
    [(Err _) false]))

;; Regression from #6875: a wide literal in a loop with an array allocation in
;; the preheader must rematerialize at the loop use rather than appear as a
;; preheader `movabsq`, so the later subtraction loop is not clobbered.
(define compiler-backend-callful-preheader-wide-literal-source : String
  "(defstruct BigNum
  (limbs (__tl_dyn-array u64))
  (len i64))
(define (bn-norm-len [limbs : (& (__tl_dyn-array u64))] [len : i64]) : i64
  (let
    [out : i64 len]
    [done : bool false]
    (begin
      (while (not done)
        (if (> out 0)
          (if (= (array-ref limbs (- out 1)) (cast 0 : u64))
            (set! out (- out 1))
            (set! done true))
          (set! done true)))
      out)))
(define (bn-sub [a : BigNum] [b : BigNum]) : BigNum
  (let
    [r : (__tl_dyn-array u64) (__tl_make-array u64 (array-length a.limbs))]
    [borrow : u64 (cast 0 : u64)]
    [i : i64 0]
    (begin
      (while (< i a.len)
        (let
          [av : u64 (array-ref a.limbs i)]
          [bv : u64
            (if (< i b.len)
              (array-ref b.limbs i)
              (cast 0 : u64))]
          [subtrahend : u64 (+ bv borrow)]
          (begin
            (if (>= av subtrahend)
              (begin
                (set! (array-ref r i) (- av subtrahend))
                (set! borrow (cast 0 : u64)))
              (begin
                (set!
                  (array-ref r i)
                  (- (+ av (cast 0x100000000 : u64)) subtrahend))
                (set! borrow (cast 1 : u64))))
            (set! i (+ i 1)))))
      (let
        [norm-len : i64 (bn-norm-len (& r) a.len)]
        (BigNum r norm-len)))))
(define keep2 : (-> BigNum BigNum BigNum) bn-sub)
(define (main) : i64 0)")

(define (compiler-backend-callful-preheader-wide-literal-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (compiler-backend-emit-source-opt2-for-target
    (string.copy (& compiler-backend-callful-preheader-wide-literal-source))
    target)
    [(Ok asm)
      (let
        [body : String (compiler-backend-asm-function-body asm "_tl_bn_sub")]
        (and
          (asm-has? body "    call tl_alloc_zeroed\n")
          ;; The literal stays at its use in the loop, read from a constant; no
          ;; register holds it across the allocation.
          (asm-has? body "    addq .L_tl_lit_0000000100000000(%rip), ")
          (asm-lacks? body "$4294967296")))]
    [(Err _) false]))

(define (compiler-backend-callful-preheader-wide-literal-ok?) : bool
  (and
    (compiler-backend-callful-preheader-wide-literal-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-callful-preheader-wide-literal-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

;; The AVX2 program's assembly after optimizing at `level`.
(define (compiler-backend-emit-source-avx2-for-target-and-level
  [source : String]
  [target : be_state.CompilerBackendTarget]
  [level : i64]) : be_state.ResultCompilerBackend
  (match (lower.lower-compiler-source-with-mode
    source
    (backend.compiler-backend-lower-mode-for-target target (Avx2)))
    [(Ok program spans lower-owner)
      (let
        [result : be_state.ResultCompilerBackend
          (match (opt.optimize-program-with-spans-and-level
            (& program)
            spans
            level)
            [(Program optimized optimized-spans)
              (mir_text.emit-program-target-with-mode
                optimized
                target
                (Avx2)
                optimized-spans
                true)])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        result)]
    [(Err diag) (Err diag)]))

;; In `fill` the `while` loop's only returning call is the `SpmdCall` of its
;; `foreach`. That call clobbers the caller-saved registers like any other, so
;; the loop is not a leaf region and the constant hoister must not carry the
;; `% 3` magic across it in %r8 (#8198). A declined hoist rematerializes the
;; magic at its use; `movabsq` then sits right before the unsigned `mulq`
;; (since `cvp_range` proves `k >= 0`), never at the preheader label. `while` in `leaf`
;; keeps `leaf` out of the gangs, so that the loop calls it.
(define compiler-backend-spmd-call-loop-divmod-source : String
  "(define (leaf [x : i64] [k : i64]) : i64
  (begin
    (while (< x 0) unit)
    (+ (+ (+ (+ (+ (+ (+ x k) 1) 2) 3) 4) 5) (* x 2))))
(define (fill [out : (&mut out (__tl_dyn-array i64))] [n : i64]) : unit
  (let
    [k : i64 0]
    (while (< k n)
      (foreach ([i : i64 0 n]) (set! (array-ref out i) (leaf i (% k 3))))
      (set! k (+ k 1)))))
(define (main) : i64
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 13)]
    (begin
      (fill (&mut out) 13)
      (array-ref out 3))))")

(define (compiler-backend-spmd-call-loop-divmod-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (compiler-backend-emit-source-avx2-for-target-and-level
    (string.copy (& compiler-backend-spmd-call-loop-divmod-source))
    target
    2)
    [(Ok asm)
      (and
        (asm-has? asm "    call _tl_f0\n")
        (asm-has? asm "    movabsq $-6148914691236517205, %rax\n    mulq %r")
        (asm-lacks? asm "__preheader:\n    movabsq $-6148914691236517205"))]
    [(Err _) false]))

(define (compiler-backend-spmd-call-loop-divmod-ok?) : bool
  (and
    (compiler-backend-spmd-call-loop-divmod-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-spmd-call-loop-divmod-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-tail-dispatch-no-csr-ok?) : bool
  (match (compiler-backend-emit-source-opt2-for-target
    (string.copy (& compiler-backend-tail-dispatch-source))
    (be_state.CompilerBackendTarget.Linux))
    [(Ok asm)
      (let
        [body : String
          (compiler-backend-asm-function-body asm "_tl_tc_dispatch")]
        (and
          (not (string.eq body ""))
          ;; No callee-saved register is saved OR restored: the plan's CSR set is
          ;; empty, so the tail-jump tail (which derives its restores from that
          ;; same plan) emits none either.
          (asm-lacks? body "    pushq ")
          (asm-lacks? body "    popq ")
          ;; The parameters are read straight out of their incoming ABI registers
          ;; instead of being copied to callee-saved homes in the prologue.
          (asm-has? body "    testq %rdi, %rdi\n")
          (asm-lacks? body "    movq %rdi, %r12\n")
          ;; Arm 1's %rsi/%rdx 2-cycle is broken through a scratch register
          ;; instead of being emitted as two moves that overwrite a source
          ;; before it is read: %rdx is staged into %rax, %rsi lands in %rdx, and
          ;; the staged copy lands in %rsi.
          (asm-has?
            body
            "    movq %rdx, %rax\n    movq %rsi, %rdx\n    movq %rax, %rsi\n    jmp _tl_tc_arm_b\n")
          ;; Every arm still leaves through a jmp, not a call/ret pair.
          (asm-has? body "    jmp _tl_tc_arm_a\n")
          (asm-has? body "    jmp _tl_tc_arm_b\n")
          (asm-has? body "    jmp _tl_tc_arm_c\n")))]
    [(Err _) false]))

;; M9: both `if`s test the same comparison, so GVN leaves ONE compare with two
;; branch readers. The backend fuses a compare into `cmp`/`jcc` only when every
;; reader is a branch fed by its own adjacent compare, so a shared boolean is
;; materialised (`cmp`/`setl`/`movzbq`) and tested at each site. The late
;; duplication pass gives each branch its own copy. The address-taking global
;; keeps opt2 from inlining the shape away.
(define compiler-backend-shared-compare-source : String
  "(define (cd-two-branch [a : i64] [b : i64] [c : i64]) : i64
  (let
    [t : i64 0]
    (begin
      (if (< a b)
        (set! t 1)
        (set! t 2))
      (if (< a b)
        (set! t (+ t (* c 3)))
        (set! t (+ t (* c 5))))
      t)))
(define cd-keep : (-> i64 i64 i64 i64) cd-two-branch)
(define (main) : i64 0)")

(define (compiler-backend-shared-compare-duplication-ok?) : bool
  (match (compiler-backend-emit-source-opt2-for-target
    (string.copy (& compiler-backend-shared-compare-source))
    (be_state.CompilerBackendTarget.Linux))
    [(Ok asm)
      (let
        [body : String
          (compiler-backend-asm-function-body asm "_tl_cd_two_branch")]
        (and
          (not (string.eq body ""))
          ;; Each branch owns a compare, and each of those fuses.
          (>= (test_support.compiler-backend-string-count body "    cmpq ") 2)
          ;; The boolean is never materialised, so neither half of the
          ;; `setcc`/`movzbq` pair survives and no site spends a `test`.
          (asm-lacks? body "    setl ")
          (asm-lacks? body "    movzbq " "    movzbl ")
          (asm-lacks? body "    testq ")))]
    [(Err _) false]))

;; Runtime parity for the same peephole, in the compiler's own binary rather
;; than in inspected text: `compiler-backend-flags-reuse-arg` is mutable, so
;; these calls cannot fold away and the rewritten shape actually EXECUTES here.
;; The guard case is the sharp one -- it divides only on the taken edge, so a
;; mis-derived condition would trap on the zero divisor instead of returning 0.
(define compiler-backend-flags-reuse-arg : i64
  1)
(define compiler-backend-flags-reuse-flag : bool
  false)

(define (compiler-backend-flags-reuse-lt [a : i64] [b : i64]) : i64
  (let
    [flag : bool (< a b)]
    [t : i64 0]
    (if flag
      (set! t (* a 3))
      (set! t (+ b 7)))
    (set! compiler-backend-flags-reuse-flag flag)
    t))

(define (compiler-backend-flags-reuse-neg [a : i64] [b : i64]) : i64
  (let
    [flag : bool (< a b)]
    [t : i64 0]
    (if (not flag)
      (set! t (* a 5))
      (set! t (+ b 11)))
    (set! compiler-backend-flags-reuse-flag flag)
    t))

(define (compiler-backend-flags-reuse-guard [a : i64] [b : i64]) : i64
  (let
    [flag : bool (< a b)]
    [t : i64 0]
    (if flag
      (set! t (/ 100 a))
      (set! t 0))
    (set! compiler-backend-flags-reuse-flag flag)
    t))

(define (compiler-backend-flags-reuse-runtime-ok?) : bool
  (let
    [one : i64 compiler-backend-flags-reuse-arg]
    (and
      (= (compiler-backend-flags-reuse-lt one (+ one 1)) 3)
      compiler-backend-flags-reuse-flag
      (= (compiler-backend-flags-reuse-lt (+ one 4) (+ one 1)) 9)
      (not compiler-backend-flags-reuse-flag)
      (= (compiler-backend-flags-reuse-neg one (+ one 1)) 13)
      compiler-backend-flags-reuse-flag
      (= (compiler-backend-flags-reuse-neg (+ one 4) (+ one 1)) 25)
      (not compiler-backend-flags-reuse-flag)
      (= (compiler-backend-flags-reuse-guard (+ one 4) (+ one 8)) 20)
      (= (compiler-backend-flags-reuse-guard (- one 1) (- one 2)) 0))))

(test
  backend-bool-call-condition-width
  ;; A raw Bool annotation need not describe the bits actually returned.
  ;; A low-word test of 2^32 would take the false branch or select 11, so
  ;; every call result is tested as a whole word, and a `bool` function that
  ;; returns 2^32 returns 1.
  (let
    [program
      (irt.program
        "function @pred(x=%0:i64) -> bool vars 2 {
entry:
  %1 = ne %0, 0 : i64
  return %1
}
function @wide() -> i64 vars 0 {
entry:
  return 4294967296
}
function @raw() -> bool vars 0 {
entry:
  return 4294967296
}
function @choose(x=%0:i64) -> i64 vars 3 {
entry:
  %1 = call pred(%0) : bool
  %2 = select %1, 44, 11 lanes 0 : i64
  return %2
}
function @choose_wide() -> i64 vars 2 {
entry:
  %0 = call wide() : i64
  %1 = select %0, 44, 11 lanes 0 : i64
  return %1
}
function @check(x=%0:i64) -> i64 vars 4 {
entry:
  %1 = call pred(%0) : bool
  branch %1, next, no
next:
  %2 = call raw() : bool
  branch %2, last, no
last:
  %3 = call wide() : i64
  branch %3, yes, no
yes:
  return 44
no:
  return 11
}")]
    [spans (ir.compiler-source-spans-empty)]
    (for [t (iterator.range 0 2)]
      (let
        [state
          (be_state.compiler-backend-state-new
            (ci.intern-compat-state-capture-active))]
        [target : be_state.CompilerBackendTarget
          (if (= t 0)
            (Linux)
            (Windows))]
        (be_state.compiler-backend-state-set-scalar-registers-enabled!
          state
          true)
        (test.assert-true
          (asm-ok?
            (compiler-backend-test-emit-program-with-state
              state
              target
              (& program)
              (& spans)
              false)
            (has
              "_tl_raw:\n.Lf2_entry:\n    movl $1, %eax\n    ret\n"
              "call _tl_pred\n    testq %rax, %rax\n    j"
              ;; Win64 passes the first argument in %rcx, so 44 waits in %rdx.
              (if (= t 0)
                "call _tl_pred\n    movl $44, %ecx\n    testq %rax, %rax\n    movl $11, %eax\n    cmovne %rcx, %rax\n"
                "call _tl_pred\n    movl $44, %edx\n    testq %rax, %rax\n    movl $11, %eax\n    cmovne %rdx, %rax\n")
              "call _tl_raw\n    testq %rax, %rax\n    j"
              "call _tl_wide\n    testq %rax, %rax\n    j"
              "call _tl_wide\n    movl $44, %ecx\n    testq %rax, %rax\n    movl $11, %eax\n    cmovne %rcx, %rax\n"))
          "a call result is tested as a whole word")))))

;; The backend replaces this literal-returning body and both calls with a
;; qword load. A value of 2^32 must still take the true arm.
(define (inline-load-condition-ok? [caller : (& str)] [condition : (& str)]) : bool
  (let
    [program
      (irt.program
        "function @stdlib.runtime/atomic-i64-load-ptr(ptr=%0:(Ptr i64)) -> bool vars 1 {
entry:
  return true
}
function @load_branch(ptr=%0:(Ptr i64)) -> i64 vars 2 {
entry:
  %1 = call stdlib.runtime/atomic-i64-load-ptr(%0) : bool
  branch %1, yes, no
yes:
  return 44
no:
  return 11
}
function @load_select(ptr=%0:(Ptr i64)) -> i64 vars 3 {
entry:
  %1 = call stdlib.runtime/atomic-i64-load-ptr(%0) : bool
  %2 = select %1, 44, 11 lanes 0 : i64
  return %2
}")]
    [spans (ir.compiler-source-spans-empty)]
    (for [t (iterator.range 0 2)]
      (let
        [state
          (be_state.compiler-backend-state-new
            (ci.intern-compat-state-capture-active))]
        [target : be_state.CompilerBackendTarget
          (if (= t 0)
            (Linux)
            (Windows))]
        (be_state.compiler-backend-state-set-scalar-registers-enabled!
          state
          true)
        (match (compiler-backend-test-emit-program-with-state
          state
          target
          (& program)
          (& spans)
          false)
          [(Err _) (return false)]
          [(Ok asm)
            (let
              [body
                (compiler-backend-asm-function-body asm (string.copy caller))]
              (unless
                (asm-has?
                  body
                  (if (= t 0)
                    "movq (%rdi), %rax"
                    "movq (%rcx), %rax")
                  condition)
                (return false)))])))
    true))

(test
  backend-bool-call-inline-load-branch
  (test.assert-true
    (inline-load-condition-ok? "_tl_load_branch" "testq %rax, %rax\n    j")
    "branch must test all bits of the inline load"))

(test
  backend-bool-call-inline-load-select
  (test.assert-true
    (inline-load-condition-ok?
      "_tl_load_select"
      "testq %rax, %rax\n    movl $11, %eax\n    cmovne %r")
    "select must test all bits of the inline load"))

(define (compiler-backend-shifted-loop-bound-win64-ok?) : bool
  (let
    [ok : bool
      (match (compiler-backend-emit-source-opt2-for-target
        (string.copy (& compiler-backend-shifted-loop-bound-source))
        (be_state.CompilerBackendTarget.Windows))
        [(Ok asm)
          (let
            [body : String
              (compiler-backend-asm-function-body asm "_tl_array_zero_count")]
            (and
              (not (string.eq body ""))
              (asm-has? body "    sarq $3,")
              ;; The full regalloc path may spill either compare operand, so
              ;; its exact register choice is intentionally not asserted
              ;; here. No emitted compare may instead test a register against
              ;; itself, which was the original zero-trip-loop corruption.
              (not (compiler-backend-compare-self-operand? body "%rax"))
              (not (compiler-backend-compare-self-operand? body "%rcx"))
              (not (compiler-backend-compare-self-operand? body "%rdx"))
              (not (compiler-backend-compare-self-operand? body "%r8"))
              (not (compiler-backend-compare-self-operand? body "%r9"))
              (not (compiler-backend-compare-self-operand? body "%r10"))
              (not (compiler-backend-compare-self-operand? body "%r11"))))]
        [(Err _) false])]
    ok))

;; Three loops over four shared global arrays. LICM hoists a data pointer and a
;; length per array, so the descriptors are live across every loop and the
;; register pool is exhausted at the unrolled clear loop -- exactly the shape
;; that makes the allocator spill the clear loop's single-use address temps.
;; Were slot coloring to merge all of those spilled temps onto ONE id, its use
;; count (recomputed on the remapped blocks) would be in the dozens, which turns
;; off `compiler-backend-var-single-use?` and drops every store onto the
;; generic staged emitter: two scratch registers saved to and restored from
;; their homes around a leaq, plus a home round-trip for the address, where one
;; indexed move does the job.
(define compiler-backend-fusion-pin-pressure-source : String
  "(define g-seed : (__tl_dyn-array i64)
  (__tl_make-array i64 4))
(define g-reachable : (__tl_dyn-array i64)
  (__tl_make-array i64 1))
(define g-postorder : (__tl_dyn-array i64)
  (__tl_make-array i64 1))
(define g-rpo : (__tl_dyn-array i64)
  (__tl_make-array i64 1))
(define g-rpo-num : (__tl_dyn-array i64)
  (__tl_make-array i64 1))
(define g-blocks : i64
  0)
(define g-reach-count : i64
  0)

(define (kernel) : i64
  (let
    [count : i64 g-blocks]
    [i : i64 0]
    [post : i64 0]
    (begin
      (while (< i count)
        (begin
          (set! (array-ref g-reachable i) 0)
          (set! (array-ref g-postorder i) -1)
          (set! (array-ref g-rpo i) -1)
          (set! (array-ref g-rpo-num i) -1)
          (set! i (+ i 1))))
      (set! post g-reach-count)
      (set! i 0)
      (while (< i post)
        (begin
          (set! (array-ref g-rpo i) (array-ref g-postorder (- (- post 1) i)))
          (set! i (+ i 1))))
      (set! i 0)
      (while (< i post)
        (begin
          (set! (array-ref g-rpo-num (array-ref g-rpo i)) i)
          (set! i (+ i 1))))
      post)))

(define (main) : i64
  (let
    [n : i64 (array-ref g-seed 0)]
    (begin
      (set! g-blocks n)
      (set! g-reachable (__tl_make-array i64 (+ n 1)))
      (set! g-postorder (__tl_make-array i64 (+ n 1)))
      (set! g-rpo (__tl_make-array i64 (+ n 1)))
      (set! g-rpo-num (__tl_make-array i64 (+ n 1)))
      (kernel))))")

;; The unrolled loop, over all its blocks.
(define (compiler-backend-fusion-pin-unroll-body [asm : String]) : String
  (let
    [body : String (compiler-backend-asm-function-body asm "_tl_kernel")]
    [start : i64
      (backend.compiler-backend-string-find-from body "__unroll_body:\n" 0)]
    [end : i64
      (backend.compiler-backend-string-find-from body "__unroll_done:\n" 0)]
    (if (or (< start 0) (< end start))
      ""
      (string.substring body start (- end start)))))

(define (compiler-backend-fusion-pin-store-fusion-ok?) : bool
  (let
    [ok : bool
      (match (compiler-backend-emit-source-opt2-for-target
        (string.copy (& compiler-backend-fusion-pin-pressure-source))
        (be_state.CompilerBackendTarget.Linux))
        [(Ok asm)
          (let
            [block : String (compiler-backend-fusion-pin-unroll-body asm)]
            (and
              (not (string.eq block ""))
              ;; Every unrolled clear store folds its address into an indexed
              ;; addressing mode: one instruction, no address temp at all.
              (= (test_support.compiler-backend-string-count block ",8)\n") 64)
              ;; No address is materialised, and no scratch register or gep
              ;; result takes the round trip through a frame slot.
              (= (test_support.compiler-backend-string-count block "leaq") 0)
              (= (test_support.compiler-backend-string-count block ",8), ") 0)
              (= (test_support.compiler-backend-string-count block "(%rsp)") 0)))]
        [(Err _) false])]
    ok))

;; Each caller has its own COMDAT. Check every relocated call in that section.
;; Read its pushes and subq from .text and follow its .pdata relocations to
;; the actual unwind codes, which may be shared with another function.
(define (check-win64-push-frame
  [obj : (& str)]
  [name : String]
  [saved : (& (Slice i64))]
  [expected : i64]
  [callees : (& (Slice String))]) : unit
  (let
    [pushes (length saved)]
    [code (final_tests.coff-symbol-section obj (& name))]
    (when (< code 0) (io.panic "missing caller"))
    (let
      [start (layout.compiler-object-layout-u32-at obj (+ code 20))]
      [rel (layout.compiler-object-layout-u32-at obj (+ code 24))]
      [symbols (layout.compiler-object-layout-u32-at obj 8)]
      [strtab (+ symbols (* 18 (layout.compiler-object-layout-u32-at obj 12)))]
      ;; A push of %r8 to %r15 has a REX prefix, one of a lower register not.
      [push-bytes
        (let
          [n : i64 0]
          (for [i (iterator.range 0 pushes)]
            (+=
              n
              (if (< (array-ref saved i) 8)
                1
                2)))
          n)]
      [sub (+ start push-bytes)]
      [alloc (layout.compiler-object-layout-u8-at obj (+ sub 3))]
      [depth (+ (* pushes 8) alloc)]
      (test.assert-i64-eq
        (layout.compiler-object-layout-u16-at obj (+ code 32))
        (length callees)
        "call count")
      (test.assert-i64-eq
        (bit-and (layout.compiler-object-layout-u32-at obj sub) 0xffffff)
        0xec8348
        "subq imm8, %rsp")
      (for [i (iterator.range 0 (layout.compiler-object-layout-u16-at obj 2))]
        (let
          [pdata (+ 20 (* 40 i))]
          [r (layout.compiler-object-layout-u32-at obj (+ pdata 24))]
          (when
            (and
              (string.is-string-prefix-at obj ".pdata" pdata)
              (= (final_tests.coff-relocated-offset obj pdata 0 r code) 0))
            (let
              [end
                (final_tests.coff-relocated-offset obj pdata 4 (+ r 10) code)]
              [row (final_tests.coff-relocated-xdata obj pdata 8 (+ r 20))]
              [prologue (+ push-bytes 4)]
              ;; The first abort call starts the cold part, after the `ret`.
              [hot-end end]
              [off : i64 0]
              (when (< row 0) (io.panic "missing unwind codes"))
              (for [j (iterator.range 0 (length callees))]
                (let
                  [at (+ rel (* j 10))]
                  [pc (+ 4 (layout.compiler-object-layout-u32-at obj at))]
                  [target
                    (+
                      symbols
                      (* 18 (layout.compiler-object-layout-u32-at obj (+ at 4))))]
                  (test.assert-true
                    (and (<= prologue (- pc 5)) (< pc end))
                    "SEH covers return PC")
                  (test.assert-true
                    (and
                      (= (layout.compiler-object-layout-u16-at obj (+ at 8)) 4)
                      (=
                        (layout.compiler-object-layout-u8-at
                          obj
                          (+ start (- pc 5)))
                        0xe8)
                      (final_tests.coff-symbol-name-matches?
                        obj
                        target
                        strtab
                        (& (array-ref callees j))))
                    "call rel32 targets the expected symbol")
                  (when
                    (string.is-string-prefix-at
                      (& (array-ref callees j))
                      "tl_"
                      0)
                    (when (< (- pc 5) hot-end) (set! hot-end (- pc 5)))
                    (test.assert-i64-eq
                      (layout.compiler-object-layout-u16-at obj (+ start pc))
                      0x0b0f
                      "abort return PC points at ud2"))))
              (test.assert-i64-eq
                (layout.compiler-object-layout-u8-at obj (+ row 1))
                prologue
                "prologue length")
              (test.assert-i64-eq
                (layout.compiler-object-layout-u8-at obj (+ row 2))
                (+ pushes 1)
                "unwind code count")
              (for [k (iterator.range 0 pushes)]
                (let
                  [reg (array-ref saved k)]
                  [bytes : i64
                    (if (< reg 8)
                      1
                      2)]
                  [at (+ row (+ 4 (* 2 (- pushes k))))]
                  (when
                    (= bytes 2)
                    (test.assert-i64-eq
                      (layout.compiler-object-layout-u8-at obj (+ start off))
                      0x41
                      "REX prefix of the push")
                    (test.assert-i64-eq
                      (layout.compiler-object-layout-u8-at
                        obj
                        (+ start (- hot-end (+ 3 off))))
                      0x41
                      "REX prefix of the pop"))
                  (+= off bytes)
                  (test.assert-i64-eq
                    (layout.compiler-object-layout-u8-at
                      obj
                      (+ start (- off 1)))
                    (+ 0x50 (bit-and reg 7))
                    "push in physical save order")
                  (test.assert-i64-eq
                    (layout.compiler-object-layout-u8-at
                      obj
                      (+ start (- hot-end (+ 2 (- off bytes)))))
                    (+ 0x58 (bit-and reg 7))
                    "pop in reverse order before ret")
                  (test.assert-i64-eq
                    (layout.compiler-object-layout-u16-at obj at)
                    (+ off (* reg 4096))
                    "PUSH_NONVOL in reverse order")))
              (let
                [op (layout.compiler-object-layout-u8-at obj (+ row 5))]
                (test.assert-i64-eq
                  (layout.compiler-object-layout-u8-at obj (+ row 4))
                  prologue
                  "allocation ends the prologue")
                (test.assert-i64-eq (bit-and op 15) 2 "ALLOC_SMALL")
                (test.assert-i64-eq
                  depth
                  (* 8 (+ pushes 1 (shr op 4)))
                  "live caller depth vs SEH")
                (test.assert-i64-eq depth expected name)
                (return unit))))))
      (io.panic "missing caller unwind record"))))

(test
  backend-win64-push-outgoing-frame
  (let
    [program
      (irt.program
        "extern @foreign symbol \"foreign\" : (-> i64 i64) abi c
extern @many symbol \"many\" : (-> i64 i64 i64 i64 i64 i64 i64) abi c
extern @sink symbol \"sink\" : (-> (MutPtr i64) i64) abi c
function @keep(x=%0:i64, y=%1:i64) -> i64 vars 4 {
entry:
  %2 = call foreign(%0) : i64
  %3 = add %2, %1 : i64
  return %3
}
function @send(x=%0:i64, y=%1:i64) -> i64 vars 9 {
entry:
  %7 = call many(%0, 2, 3, 4, 5, 6) : i64
  %8 = add %7, %1 : i64
  return %8
}
function @stack(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64, g=%6:i64, h=%7:i64, i=%8:i64) -> i64 vars 18 {
entry:
  %9 = add %0, %1 : i64
  %10 = add %9, %2 : i64
  %11 = add %10, %3 : i64
  %12 = add %11, %4 : i64
  %13 = call foreign(%12) : i64
  %14 = add %13, %5 : i64
  %15 = add %14, %6 : i64
  %16 = add %7, %8 : i64
  %17 = add %15, %16 : i64
  return %17
}
function @local(x=%0:i64, y=%1:i64) -> i64 vars 5 {
entry:
  %2 = lend %0 : i64
  %3 = call sink(%2) : i64
  %4 = add %3, %1 : i64
  return %4
}
function @pressure(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64) -> i64 vars 16 {
entry:
  %6 = mul %0, %5 : i64
  %8 = call foreign(%6) : i64
  %9 = add %8, %0 : i64
  %10 = add %9, %1 : i64
  %11 = add %10, %2 : i64
  %12 = add %11, %3 : i64
  %13 = add %12, %4 : i64
  %14 = add %13, %5 : i64
  %15 = add %14, %6 : i64
  return %15
}")]
    [state
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [_
      (be_state.compiler-backend-state-set-scalar-registers-enabled! state true)]
    [text
      (match (compiler-backend-test-emit-program-with-state
        state
        (Windows)
        (& program)
        (& (ir.compiler-source-spans-empty))
        false)
        [(Ok asm) asm]
        [(Err diag)
          (io.panic (cdiag.compiler-diagnostic-message (& (deref diag))))])]
    [obj
      (match (windows_asm.assemble-windows-x64 (& text))
        [(Ok bytes) bytes]
        [(Err message) (io.panic message)])]
    (check-win64-push-frame
      (& obj)
      "_tl_keep"
      (& (array 15))
      40
      (& (array "foreign")))
    (check-win64-push-frame
      (& obj)
      "_tl_send"
      (& (array 15))
      56
      (& (array "many")))
    (check-win64-push-frame
      (& obj)
      "_tl_stack"
      (& (array 12 13 14 15))
      72
      (& (array "foreign")))
    (check-win64-push-frame
      (& obj)
      "_tl_local"
      (& (array 15))
      56
      (& (array "sink")))
    (test.assert-true
      (asm-has?
        (compiler-backend-asm-function-body text "_tl_send")
        "movq $5, 32(%rsp)"
        "movq $6, 40(%rsp)"
        "addq $48, %rsp")
      "arguments five and six follow the home area")
    (test.assert-true
      (asm-has?
        (compiler-backend-asm-function-body text "_tl_stack")
        " 80(%rsp),"
        " 88(%rsp),"
        " 96(%rsp),"
        "addq $40, %rsp")
      "incoming arguments follow four pushes, the aligned allocation and return address")
    (test.assert-true
      (asm-has?
        (compiler-backend-asm-function-body text "_tl_local")
        "movq %rcx, 32(%rsp)"
        "leaq 32(%rsp), %rcx")
      "address-taken parameter stays above home space")
    (test.assert-true
      (asm-has?
        (compiler-backend-asm-function-body text "_tl_pressure")
        "subq $48, %rsp"
        "movq %rsi, 32(%rsp)"
        "addq 32(%rsp), %rax")
      "seven live values keep a real spill across the call")
    (backend.compiler-backend-state-release-final-arenas! state)))

(define (compiler-backend-register-group-test-type) : ast.AstType
  (Struct (ci.intern "BackendGroupTest")))

;; Packet-2 transport contracts: encoded names must be exact, signature-only
;; groups must seed their physical metadata, and private MEMORY calls/params
;; must copy bytes/address objects rather than loading word zero.
(define (compiler-backend-private-abi-decoding-ok?) : bool
  (let
    [bases : i64 (ast.ast-node-pool-reader-type-segment-bases)]
    [group0 : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_group_m0__g0"))]
    [group1 : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_group_m1__g1"))]
    [group2 : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_group_m2__g2"))]
    [group3 : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_group_m3__g3"))]
    [bad-group : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_group_m4__bad"))]
    [double-mask-group : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_group_m01__bad"))]
    [empty-group-key : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_group_m0__"))]
    [memory24 : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_mem_s24__m24"))]
    [memory9 : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_mem_s9__m9"))]
    [bad-memory : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_mem_s0__bad"))]
    [overflow-memory : ast.AstType
      (Struct
        (ir.compiler-ir-symbol
          "__tl_internal_abi_mem_s9223372036854775808__overflow"))]
    [ordinary : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_mem_s24_bad"))]
    [empty-memory-key : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_mem_s24__"))]
    [nondigit-memory : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_mem_sx__bad"))]
    [negative-memory : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_mem_s-1__bad"))]
    [source-group-name : String "__tl_internal_abi_group_m2__source_collision"]
    [source-memory-name : String "__tl_internal_abi_mem_s24__source_collision"]
    [source-group : ast.AstType
      (Struct (ci.intern (string.copy (& source-group-name))))]
    [source-memory : ast.AstType
      (Struct (ci.intern (string.copy (& source-memory-name))))]
    (and
      (= (ir.compiler-ir-representation-abi-group-mask bases (& group0)) 0)
      (= (ir.compiler-ir-representation-abi-group-mask bases (& group1)) 1)
      (= (ir.compiler-ir-representation-abi-group-mask bases (& group2)) 2)
      (= (ir.compiler-ir-representation-abi-group-mask bases (& group3)) 3)
      (= (ir.compiler-ir-representation-abi-group-mask bases (& bad-group)) -1)
      (=
        (ir.compiler-ir-representation-abi-group-mask
          bases
          (& double-mask-group))
        -1)
      (=
        (ir.compiler-ir-representation-abi-group-mask bases (& empty-group-key))
        -1)
      (= (be_facts.compiler-backend-abi-memory-size-ref bases (& memory24)) 24)
      (= (be_facts.compiler-backend-abi-memory-size-ref bases (& memory9)) 9)
      (= (be_facts.compiler-backend-abi-memory-size-ref bases (& bad-memory)) 0)
      (=
        (be_facts.compiler-backend-abi-memory-size-ref
          bases
          (& overflow-memory))
        0)
      (= (be_facts.compiler-backend-abi-memory-size-ref bases (& ordinary)) 0)
      (=
        (be_facts.compiler-backend-abi-memory-size-ref
          bases
          (& empty-memory-key))
        0)
      (=
        (be_facts.compiler-backend-abi-memory-size-ref
          bases
          (& nondigit-memory))
        0)
      (=
        (be_facts.compiler-backend-abi-memory-size-ref
          bases
          (& negative-memory))
        0)
      (=
        (ir.compiler-ir-representation-abi-group-mask bases (& source-group))
        -1)
      (=
        (be_facts.compiler-backend-abi-memory-size-ref bases (& source-memory))
        0)
      (not
        (reg_tests.compiler-reg-private-memory-type?
          bases
          (deref (& source-memory))))
      (string.eq
        (be_facts.compiler-backend-aggregate-type-name bases source-group)
        source-group-name)
      (string.eq
        (be_facts.compiler-backend-aggregate-type-name bases source-memory)
        source-memory-name))))

(define (compiler-backend-ir-owned-private-abi-ok?) : bool
  (let
    [bases : i64 (ast.ast-node-pool-reader-type-segment-bases)]
    [group0-name : String "__tl_internal_abi_group_m0__ir_owned_6219_group0"]
    [group2-name : String "__tl_internal_abi_group_m2__ir_owned_6219_group2"]
    [memory24-name : String "__tl_internal_abi_mem_s24__ir_owned_6219_memory24"]
    [group0-id : i64 (ir.compiler-ir-symbol (string.copy (& group0-name)))]
    [group2-id : i64 (ir.compiler-ir-symbol (string.copy (& group2-name)))]
    [memory24-id : i64 (ir.compiler-ir-symbol (string.copy (& memory24-name)))]
    [group0 : ast.AstType (Struct group0-id)]
    [group2 : ast.AstType (Struct group2-id)]
    [memory24 : ast.AstType (Struct memory24-id)]
    [ordinary-id : i64 (ci.intern "Issue6219OrdinaryFallback")]
    [composite-id : i64
      (ci.intern-composite-pair-id
        (ci.intern "Issue6219CompositeLeft")
        (ci.intern "Issue6219CompositeRight"))]
    [ordinary : ast.AstType (Struct ordinary-id)]
    [composite : ast.AstType (Struct composite-id)]
    [words0 : ir.CompilerIrValueSeq
      (ir.compiler-ir-value-seq-prepend
        (& (I64 1))
        (&
          (ir.compiler-ir-value-seq-prepend
            (& (I64 2))
            (& (ir.compiler-ir-value-seq-empty)))))]
    [words2 : ir.CompilerIrValueSeq
      (ir.compiler-ir-value-seq-prepend
        (& (I64 3))
        (&
          (ir.compiler-ir-value-seq-prepend
            (& (F64 (compiler-backend-test-f64-bits "2.5")))
            (& (ir.compiler-ir-value-seq-empty)))))]
    [instrs : ir.CompilerIrInstrSeq
      (compiler-backend-test-instr-seq-prepend
        (Pack 0 words0 (deref (& group0)))
        (compiler-backend-test-instr-seq-prepend
          (Pack 1 words2 (deref (& group2)))
          (ir.compiler-ir-instr-seq-empty)))]
    [blocks : ir.CompilerIrBlockList
      (ir.compiler-ir-blocks
        (ir.CompilerIrBlock.Block (ir.compiler-ir-label "entry") instrs))]
    [functions : ir.CompilerIrFunctionSeq
      (ir.compiler-ir-function-seq-prepend
        (Function
          (ir.compiler-ir-symbol "__tl_internal_abi_ir_owned_6219_fixture")
          (ir.compiler-ir-param-seq-empty)
          (I64)
          2
          blocks
          Ordinary
          false)
        (ir.compiler-ir-function-seq-empty))]
    [index : be_state.CompilerBackendProgramIndex
      (compiler-backend-program-index-build
        bases
        functions
        (ir.compiler-ir-extern-seq-empty))]
    (and
      (ir.compiler-ir-symbol-owned? group0-id)
      (ir.compiler-ir-symbol-owned? group2-id)
      (ir.compiler-ir-symbol-owned? memory24-id)
      (not (= group0-id group2-id))
      (string.eq
        (be_facts.compiler-backend-aggregate-type-name bases group0)
        group0-name)
      (string.eq
        (be_facts.compiler-backend-aggregate-type-name bases group2)
        group2-name)
      (string.eq
        (be_facts.compiler-backend-aggregate-type-name bases memory24)
        memory24-name)
      (= (ir.compiler-ir-representation-abi-group-mask bases (& group0)) 0)
      (= (ir.compiler-ir-representation-abi-group-mask bases (& group2)) 2)
      (= (be_facts.compiler-backend-abi-memory-size-ref bases (& memory24)) 24)
      (be_facts.compiler-backend-group-type? bases index group0)
      (be_facts.compiler-backend-group-type? bases index group2)
      (= (compiler-backend-group-word-count bases index (deref (& group0))) 2)
      (= (compiler-backend-group-word-count bases index (deref (& group2))) 2)
      (=
        (compiler-backend-group-word-class-mask bases index (deref (& group0)))
        0)
      (=
        (compiler-backend-group-word-class-mask bases index (deref (& group2)))
        2)
      (reg_tests.compiler-reg-private-memory-type? bases memory24)
      (match (ast.ast-aggregate-type-key bases (& group0))
        [(Some key) (= key group0-id)]
        [(None) false])
      (match (ast.ast-aggregate-type-key bases (& group2))
        [(Some key) (= key group2-id)]
        [(None) false])
      (string.eq
        (be_facts.compiler-backend-aggregate-type-name bases ordinary)
        "Issue6219OrdinaryFallback")
      (string.eq
        (be_facts.compiler-backend-aggregate-type-name bases composite)
        "Issue6219CompositeLeft/Issue6219CompositeRight")
      (match (ast.ast-aggregate-type-key bases (& composite))
        [(Some key) (= key composite-id)]
        [(None) false]))))

(define (compiler-backend-private-abi-signature-seeding-ok?) : bool
  (let
    [bases : i64 (ast.ast-node-pool-reader-type-segment-bases)]
    [type0 : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_group_m0__sig0"))]
    [type1 : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_group_m1__sig1"))]
    [type2 : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_group_m2__sig2"))]
    [type3 : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_group_m3__sig3"))]
    [params : ir.CompilerIrParamSeq
      (ir.compiler-ir-param-seq-prepend
        (Param "p0" (deref (& type0)) 0)
        (ir.compiler-ir-param-seq-prepend
          (Param "p1" (deref (& type1)) 1)
          (ir.compiler-ir-param-seq-prepend
            (Param "p2" (deref (& type2)) 2)
            (ir.compiler-ir-param-seq-prepend
              (Param "p3" (deref (& type3)) 3)
              (ir.compiler-ir-param-seq-empty)))))]
    [functions : ir.CompilerIrFunctionSeq
      (ir.compiler-ir-function-seq-prepend
        (Function
          (ci.intern "private_group_signature")
          params
          (deref (& type3))
          4
          (ir.compiler-ir-block-list-empty)
          Ordinary
          false)
        (ir.compiler-ir-function-seq-empty))]
    [index : be_state.CompilerBackendProgramIndex
      (compiler-backend-program-index-build
        bases
        functions
        (ir.compiler-ir-extern-seq-empty))]
    (and
      (= (compiler-backend-group-word-count bases index (deref (& type0))) 2)
      (= (compiler-backend-group-word-class-mask bases index type0) 0)
      (=
        (compiler-backend-group-word-class-mask bases index (deref (& type1)))
        1)
      (=
        (compiler-backend-group-word-class-mask bases index (deref (& type2)))
        2)
      (= (compiler-backend-group-word-class-mask bases index type3) 3)
      (be_facts.compiler-backend-group-word-sse? bases index type1 0)
      (not (be_facts.compiler-backend-group-word-sse? bases index type1 1))
      (not (be_facts.compiler-backend-group-word-sse? bases index type2 0))
      (be_facts.compiler-backend-group-word-sse? bases index type2 1))))

;; Structural borrowed-slice ABI classification must not depend on a nominal
;; aggregate map entry.  The private type pool below has no Pack-producing
;; function, so the empty program index exercises the structural short-circuit
;; in both the backend and register allocator classifiers.
(define (compiler-backend-slice-reference-abi-classifiers-ok?) : bool
  (let
    [pools : ast.AstNodePoolContext
      (ast.ast-node-pool-context-new-with-capacities 4 16)]
    [elem-id : i64 (ast.ast-node-pool-context-type-push pools (I64))]
    [slice-id : i64 (ast.ast-node-pool-context-type-push pools (Slice elem-id))]
    [region-slice-id : i64
      (ast.ast-node-pool-context-type-push pools (Region 9 slice-id))]
    [ordinary-id : i64 (ast.ast-node-pool-context-type-push pools (I64))]
    [ref : ast.AstType (Ref 1 slice-id)]
    [mut-ref : ast.AstType (MutRef 1 region-slice-id)]
    [ordinary-ref : ast.AstType (Ref 1 ordinary-id)]
    [bare-slice : ast.AstType (Slice elem-id)]
    [bases : i64 (ast.ast-node-pool-context-type-segment-bases pools)]
    [index : be_state.CompilerBackendProgramIndex
      (compiler-backend-program-index-build
        bases
        (ir.compiler-ir-function-seq-empty)
        (ir.compiler-ir-extern-seq-empty))]
    (and
      (= (be_operand.compiler-backend-type-size bases ref) 16)
      (= (be_operand.compiler-backend-type-size bases mut-ref) 16)
      (= (be_operand.compiler-backend-type-size bases ordinary-ref) 8)
      (= (be_operand.compiler-backend-type-size bases bare-slice) 0)
      (= (compiler-backend-group-word-count bases index (deref (& ref))) 2)
      (= (compiler-backend-group-word-count bases index (deref (& mut-ref))) 2)
      (=
        (compiler-backend-group-word-count bases index (deref (& ordinary-ref)))
        1)
      (=
        (compiler-backend-group-word-count bases index (deref (& bare-slice)))
        1)
      (be_facts.compiler-backend-group-type? bases index ref)
      (be_facts.compiler-backend-group-type? bases index mut-ref)
      (not (be_facts.compiler-backend-group-type? bases index ordinary-ref))
      (= (compiler-backend-group-word-class-mask bases index (deref (& ref))) 0)
      (=
        (compiler-backend-group-word-class-mask bases index (deref (& mut-ref)))
        0)
      (regalloc.compiler-reg-type-register-group?
        bases
        (& (be_state.compiler-backend-program-index-representations index))
        (& ref))
      (regalloc.compiler-reg-type-register-group?
        bases
        (& (be_state.compiler-backend-program-index-representations index))
        (& mut-ref))
      (not
        (regalloc.compiler-reg-type-register-group?
          bases
          (& (be_state.compiler-backend-program-index-representations index))
          (& ordinary-ref)))
      (not
        (regalloc.compiler-reg-type-register-group?
          bases
          (& (be_state.compiler-backend-program-index-representations index))
          (& bare-slice)))
      (not
        (regalloc.compiler-reg-type-register-group-has-sse?
          bases
          (& (be_state.compiler-backend-program-index-representations index))
          (& ref)))
      (not
        (reg_tests.compiler-reg-type-register-group-word-sse?
          bases
          (be_state.compiler-backend-program-index-representations index)
          (deref (& ref))
          0))
      (not
        (reg_tests.compiler-reg-type-register-group-word-sse?
          bases
          (be_state.compiler-backend-program-index-representations index)
          ref
          1)))))

;; Arena's optional checker brand is a phantom nominal argument. Pin the
;; backend's bare and branded nominal arms to the same one-word ABI.
(define (compiler-backend-branded-arena-abi-ok?) : bool
  (let
    [lifetimes : ast.AstLifetimeList (ast.ast-lifetime-list-new)]
    (ast.ast-lifetime-list-push
      (&mut lifetimes)
      (ci.intern-generated-canonical-name "arena-brand/test#1"))
    (and
      (=
        (let
          [ty (ast.AstType.Struct cbi.compiler-builtin-id-arena-type)]
          (be_operand.compiler-backend-type-size 0 ty))
        8)
      (=
        (let
          [ty
            (ast.AstType.StructArgs
              cbi.compiler-builtin-id-arena-type
              (ast.ast-id-list-intern (& lifetimes.slots) lifetimes.len))]
          (be_operand.compiler-backend-type-size 0 ty))
        8))))

;; Emitted-source witness for the internal borrowed-slice ABI.  A borrowed
;; Slice reference is two integer words (data pointer then signed length), so
;; the identity function must capture both incoming words and return both in
;; the target's integer return registers.  Keep this at opt0: the stable
;; spill/reload shape makes an accidental one-word ordinary-reference lowering
;; fail the check instead of merely matching a register name somewhere else.
(define (compiler-backend-slice-reference-abi-source) : String
  "(define (slice-abi-id [view : (& abi (Slice i64))]) : (& abi (Slice i64))
  view)
(define (main) : i64
  (let
    [items : (Array i64 3) (array 10 20 3)]
    (if (= (length (slice-abi-id (& items))) 3)
      42
      1)))")

(define (compiler-backend-slice-reference-abi-linux-body-ok? [body : String]) : bool
  ;; Each word goes from its argument register to its result register.
  (asm-has? body "entry:\n    movq %rdi, %rax\n    movq %rsi, %rdx\n    ret\n"))

(define (compiler-backend-slice-reference-abi-windows-body-ok? [body : String]) : bool
  ;; Both words arrive in %rcx and %rdx and leave in %rax and %rdx: one move.
  (asm-has? body "entry:\n    movq %rcx, %rax\n    ret\n"))

(define (compiler-backend-slice-reference-abi-registers-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-slice-reference-abi-source)
    target)
    [(Ok asm)
      (let
        [body : String
          (compiler-backend-asm-function-body asm "_tl_slice_abi_id")]
        (if (be_facts.compiler-backend-target-windows? target)
          (compiler-backend-slice-reference-abi-windows-body-ok? body)
          (compiler-backend-slice-reference-abi-linux-body-ok? body)))]
    [(Err _) false]))

(define (compiler-backend-slice-reference-abi-registers-ok?) : bool
  (and
    (compiler-backend-slice-reference-abi-registers-target-ok?
      be_state.CompilerBackendTarget.Linux)
    (compiler-backend-slice-reference-abi-registers-target-ok?
      be_state.CompilerBackendTarget.Windows)))

(define (compiler-backend-descriptor-pair-consumer) : ir.CompilerIrFunction
  (Function
    (ci.intern "descriptor_pair_consume")
    (ir.compiler-ir-param-seq-prepend
      (Param "handle" (String) 0)
      (ir.compiler-ir-param-seq-empty))
    (I64)
    2
    (ir.compiler-ir-blocks
      (ir.CompilerIrBlock.Block
        (ir.compiler-ir-label "entry")
        (compiler-backend-test-instr-seq-prepend
          (ir.ir-instr-descriptor-pair-length 1 (Var 0))
          (compiler-backend-test-instr-seq-prepend
            (Return (Some (Var 1)))
            (ir.compiler-ir-instr-seq-empty)))))
    Ordinary
    false))

(define (compiler-backend-descriptor-pair-main) : ir.CompilerIrFunction
  (let
    [kind : ir.CompilerIrDescriptorPairKind (OwnedString)]
    (Function
      (ci.intern "main")
      (ir.compiler-ir-param-seq-empty)
      (I64)
      14
      (ir.compiler-ir-blocks
        (ir.CompilerIrBlock.Block
          (ir.compiler-ir-label "entry")
          (compiler-backend-test-instr-seq-prepend
            (AddrOf 2 1 2 (U64))
            (compiler-backend-test-instr-seq-prepend
              (irt.instr "store_ptr %2, 123 : u64")
              (compiler-backend-test-instr-seq-prepend
                (irt.instr "%3 = gep %2, 8 : u8")
                (compiler-backend-test-instr-seq-prepend
                  (irt.instr "store_ptr %3, 42 : i64")
                  (compiler-backend-test-instr-seq-prepend
                    (irt.instr "%4 = mov %2 : (Ptr u8)")
                    (compiler-backend-test-instr-seq-prepend
                      (irt.instr "%5 = load %4 : u64")
                      (compiler-backend-test-instr-seq-prepend
                        (irt.instr "%6 = gep %4, 8 : u8")
                        (compiler-backend-test-instr-seq-prepend
                          (irt.instr "%7 = load %6 : i64")
                          (compiler-backend-test-instr-seq-prepend
                            (ir.ir-instr-descriptor-pair-pack
                              8
                              (& (Var 5))
                              (& (Var 7))
                              kind)
                            (compiler-backend-test-instr-seq-prepend
                              (irt.instr "%9 = mov %8 : String")
                              (compiler-backend-test-instr-seq-prepend
                                (ir.ir-instr-descriptor-pair-data 10 (Var 9))
                                (compiler-backend-test-instr-seq-prepend
                                  (ir.ir-instr-descriptor-pair-length
                                    11
                                    (Var 9))
                                  (compiler-backend-test-instr-seq-prepend
                                    (ir.ir-instr-descriptor-pair-pack
                                      12
                                      (& (Var 10))
                                      (& (Var 11))
                                      kind)
                                    (compiler-backend-test-instr-seq-prepend
                                      (ir.ir-call
                                        13
                                        (ci.intern "descriptor_pair_consume")
                                        (One (Var 12))
                                        (I64))
                                      (compiler-backend-test-instr-seq-prepend
                                        (Return (Some (Var 13)))
                                        (ir.compiler-ir-instr-seq-empty))))))))))))))))))
      Ordinary
      false)))

(define (compiler-backend-descriptor-pair-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (compiler-backend-descriptor-pair-main)
      (ir.compiler-ir-function-seq-prepend
        (compiler-backend-descriptor-pair-consumer)
        (ir.compiler-ir-function-seq-empty)))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-descriptor-pair-object-main) : ir.CompilerIrFunction
  (let
    [kind : ir.CompilerIrDescriptorPairKind (OwnedString)]
    (Function
      (ci.intern "main")
      (ir.compiler-ir-param-seq-empty)
      (I64)
      4
      (ir.compiler-ir-blocks
        (ir.CompilerIrBlock.Block
          (ir.compiler-ir-label "entry")
          (compiler-backend-test-instr-seq-prepend
            (ir.ir-instr-descriptor-pair-pack 0 (& (I64 123)) (& (I64 42)) kind)
            (compiler-backend-test-instr-seq-prepend
              (irt.instr "%1 = mov %0 : String")
              (compiler-backend-test-instr-seq-prepend
                (ir.ir-instr-descriptor-pair-data 2 (Var 1))
                (compiler-backend-test-instr-seq-prepend
                  (ir.ir-instr-descriptor-pair-length 3 (Var 1))
                  (irt.instrs "return %3")))))))
      Ordinary
      false)))

(define (compiler-backend-descriptor-pair-object-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (compiler-backend-descriptor-pair-object-main)
      (ir.compiler-ir-function-seq-empty))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-descriptor-pair-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (let
    [program : ir.CompilerIrProgram (compiler-backend-descriptor-pair-program)]
    [program-index : be_state.CompilerBackendProgramIndex
      (match (ir.clone-compiler-ir-program (& program))
        [(Program _ functions externs _authority)
          (compiler-backend-program-index-build
            (ast.ast-node-pool-reader-type-segment-bases)
            functions
            externs)])]
    (and
      ;; Owned String is an inline 2-word register-group descriptor pair.
      (=
        (compiler-backend-group-word-count
          (ast.ast-node-pool-reader-type-segment-bases)
          program-index
          (String))
        2)
      (let
        [type-segment-bases (ast.ast-node-pool-reader-type-segment-bases)]
        [ty (ast.AstType.String)]
        (be_facts.compiler-backend-group-type?
          type-segment-bases
          program-index
          ty))
      (asm-ok?
        (mir_text.emit-program-for-target
          (ir.clone-compiler-ir-program (& program))
          target)
        (has "    call _tl_f1\n"))
      (compiler-backend-final-program-assembles?
        (compiler-backend-descriptor-pair-object-program)
        target))))

(define (compiler-backend-descriptor-pair-ok?) : bool
  (and
    (compiler-backend-descriptor-pair-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-descriptor-pair-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-final-windows-stack-probe-ok?) : bool
  (match (mir_obj.mir-object-unit-assemble
    (&
      (runtime_windows.compiler-backend-runtime-windows-stack-probe-unit false))
    false)
    [(Err message) (io.panic message)]
    [(Ok object)
      (string.contains
        (& object.bytes)
        (&
          (final_tests.bytes-from-hex
            "51504889c1488d4424184881f9001000007212482d00100000c600004881e900100000ebe54829c8c600005859c3")))]))

(define (compiler-backend-final-scalar-encoding-ok?) : bool
  (let
    [text
      ".text\nmovq $2147483647, %rax\nmovabsq $2147483648, %rax\nmovabsq $-2147483649, %r9\nleaq -64(%rbp), %rax\nxorl %edx, %edx\ndivq %r8\nxorl %edx, %edx\ndivq %r8\nmovq %rdx, %rax\ncqto\nidivq %r8\ncqto\nidivq %r8\nmovq %rdx, %rax\n"]
    [expected
      (final_tests.bytes-from-hex
        "48c7c0ffffff7f48b8000000800000000049b9ffffff7fffffffff488d45c031d249f7f031d249f7f04889d0489949f7f8489949f7f84889d0")]
    (and
      (string.eq (final_tests.assembled-text (& text) (Linux)) (& expected))
      (string.eq (final_tests.assembled-text (& text) (Windows)) (& expected)))))

(define (compiler-backend-ir-walker-collections-ok?) : bool
  (let
    [ty : ast.AstType (compiler-backend-register-group-test-type)]
    [values : ir.CompilerIrValueSeq
      (ir.compiler-ir-value-seq-prepend
        (& (Function (ci.intern "walked_fn")))
        (&
          (ir.compiler-ir-value-seq-prepend
            (& (String (ir.compiler-ir-payload "walked-string")))
            (&
              (ir.compiler-ir-value-seq-prepend
                (& (F64 (compiler-backend-test-f64-bits "2.5")))
                (& (ir.compiler-ir-value-seq-empty)))))))]
    [packed : be_state.CompilerBackendProgramCollections
      (test_support.compiler-backend-collect-instr-collections
        (compiler-backend-program-collections-new)
        (Pack 0 values (deref (& ty))))]
    [worded : be_state.CompilerBackendProgramCollections
      (test_support.compiler-backend-collect-instr-collections
        packed
        (Word 1 (String (ir.compiler-ir-payload "word-string")) 0 ty))]
    (and
      (let
        [items (& worded.functions.items)]
        (be_state.compiler-backend-symbol-list-contains-id?
          items
          (ci.intern "walked_fn")))
      (compiler-backend-string-list-contains?
        (& worded.strings.items)
        "walked-string")
      (compiler-backend-string-list-contains?
        (& worded.strings.items)
        "word-string")
      (compiler-backend-test-float-seq-contains?
        (& worded.floats.items)
        (F64)
        (compiler-backend-test-f64-bits "2.5")))))

(define (compiler-backend-ir-walker-program-collections-ok?) : bool
  (let
    [call-array : (__tl_dyn-array ir.CompilerIrValue)
      (__tl_make-array ir.CompilerIrValue 2)]
    (set!
      (array-ref call-array 0)
      (ir.CompilerIrValue.F64 (compiler-backend-test-f64-bits "8.5")))
    (set!
      (array-ref call-array 1)
      (ir.CompilerIrValue.Bytes (ir.compiler-ir-payload "arg-bytes")))
    (let
      [instrs : ir.CompilerIrInstrSeq
        (compiler-backend-test-instr-seq-prepend
          (ir.ir-call
            0
            (ci.intern "direct")
            (ir.compiler-ir-call-args-two
              (Function (ci.intern "call_fn"))
              (String (ir.compiler-ir-payload "call-string")))
            (I64))
          (compiler-backend-test-instr-seq-prepend
            (ir.ir-instr-call-indirect
              1
              (Function (ci.intern "indirect_fn"))
              (Array call-array)
              (I64)
              (Unit))
            (compiler-backend-test-instr-seq-prepend
              (Phi
                2
                (ir.compiler-ir-phi-input-seq-prepend
                  (String (ir.compiler-ir-payload "phi-string"))
                  (ir.compiler-ir-label "entry")
                  (& (ir.compiler-ir-phi-input-seq-empty)))
                (String))
              (compiler-backend-test-instr-seq-prepend
                (Return (Some (Bytes (ir.compiler-ir-payload "return-bytes"))))
                (ir.compiler-ir-instr-seq-empty)))))]
      [blocks : ir.CompilerIrBlockList
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block (ir.compiler-ir-label "entry") instrs))]
      [functions : ir.CompilerIrFunctionSeq
        (ir.compiler-ir-function-seq-prepend
          (Function
            (ci.intern "main")
            (ir.compiler-ir-param-seq-empty)
            (I64)
            3
            blocks
            Ordinary
            false)
          (ir.compiler-ir-function-seq-empty))]
      [globals : ir.CompilerIrGlobalSeq
        (compiler-backend-test-global-seq-single
          "global_text"
          (String)
          (String (ir.compiler-ir-payload "global-string")))]
      [collections : be_state.CompilerBackendProgramCollections
        (compiler-backend-collect-program-collections
          (Program
            globals
            functions
            (ir.compiler-ir-extern-seq-empty)
            (ir.CompilerIrReturnStorageAuthority.None)))]
      (and
        (let
          [items (& collections.functions.items)]
          (be_state.compiler-backend-symbol-list-contains-id?
            items
            (ci.intern "call_fn")))
        (let
          [items (& collections.functions.items)]
          (be_state.compiler-backend-symbol-list-contains-id?
            items
            (ci.intern "indirect_fn")))
        (compiler-backend-string-list-contains?
          (& collections.strings.items)
          "global-string")
        (compiler-backend-string-list-contains?
          (& collections.strings.items)
          "call-string")
        (compiler-backend-string-list-contains?
          (& collections.strings.items)
          "phi-string")
        (compiler-backend-test-float-seq-contains?
          (& collections.floats.items)
          (F64)
          (compiler-backend-test-f64-bits "8.5"))
        (compiler-backend-string-list-contains?
          (& collections.bytes.items)
          "arg-bytes")
        (compiler-backend-string-list-contains?
          (& collections.bytes.items)
          "return-bytes")))))

;; A global of bytes holds the address and the length in its own cell, so only bytes
;; that an instruction names get a descriptor beside the data.
(test
  bytes-descriptor-only-for-an-operand
  (let
    [collections : be_state.CompilerBackendProgramCollections
      (compiler-backend-collect-program-collections
        (Program
          (compiler-backend-test-global-seq-single
            "global_bytes"
            (DynArray 0)
            (Bytes (ir.compiler-ir-payload "cell-bytes")))
          (ir.compiler-ir-function-seq-prepend
            (Function
              (ci.intern "main")
              (ir.compiler-ir-param-seq-empty)
              (I64)
              0
              (ir.compiler-ir-blocks
                (ir.CompilerIrBlock.Block
                  (ir.compiler-ir-label "entry")
                  (compiler-backend-test-instr-seq-prepend
                    (Return
                      (Some (Bytes (ir.compiler-ir-payload "used-bytes"))))
                    (ir.compiler-ir-instr-seq-empty))))
              Ordinary
              false)
            (ir.compiler-ir-function-seq-empty))
          (ir.compiler-ir-extern-seq-empty)
          (ir.CompilerIrReturnStorageAuthority.None)))]
    [text : String
      (test_support.compiler-backend-bytes-data-text
        (& collections.bytes.items)
        (& collections.bytes-descs))]
    (for [name (array "cell-bytes" "used-bytes")]
      (test.assert-true
        (string.contains
          (& text)
          (str_cat.str-cat
            (be_facts.compiler-backend-bytes-data-label name)
            ":"))
        "both have their data")
      (test.assert-true
        (=
          (string.contains
            (& text)
            (str_cat.str-cat
              (be_operand.compiler-backend-bytes-fat-label name)
              ":"))
          (string.eq name "used-bytes"))
        "only the operand has a descriptor"))))

(define (compiler-backend-ir-walker-group-metadata-array-ok?) : bool
  (let
    [plain-id : i64 (ci.intern "Issue5838Rooted")]
    [root-qualified-id : i64 (ci.intern "/Issue5838Rooted")]
    [qualified-id : i64 (ci.intern "issue5838/Collision")]
    [opaque-id : i64 (ci.intern-generated-canonical-name "issue5838/Collision")]
    [plain-key : i64 (ast.ast-nominal-name-id-key plain-id)]
    [root-key : i64 (ast.ast-nominal-name-id-key root-qualified-id)]
    [qualified-key : i64 (ast.ast-nominal-name-id-key qualified-id)]
    [opaque-key : i64 (ast.ast-nominal-name-id-key opaque-id)]
    [lifetimes : ast.AstLifetimeList (ast.ast-lifetime-list-new)]
    [struct-plain : ast.AstType (Struct plain-id)]
    [struct-args-root : ast.AstType
      (StructArgs
        root-qualified-id
        (ast.ast-id-list-intern (& lifetimes.slots) lifetimes.len))]
    [enum-qualified : ast.AstType (Enum qualified-id)]
    [enum-args-qualified : ast.AstType
      (EnumArgs
        qualified-id
        (ast.ast-id-list-intern (& lifetimes.slots) lifetimes.len))]
    [opaque-struct : ast.AstType (Struct opaque-id)]
    [qualified-type-id : i64
      (ast.ast-node-pool-reader-type-push (& enum-qualified))]
    [region-qualified : ast.AstType
      (Region (ci.intern "issue5838-region") qualified-type-id)]
    [bases : i64 (ast.ast-node-pool-reader-type-segment-bases)]
    [words-mask2 : ir.CompilerIrValueSeq
      (ir.compiler-ir-value-seq-prepend
        (& (I64 1))
        (&
          (ir.compiler-ir-value-seq-prepend
            (& (F64 (compiler-backend-test-f64-bits "3.5")))
            (& (ir.compiler-ir-value-seq-empty)))))]
    [words-opaque : ir.CompilerIrValueSeq
      (ir.compiler-ir-value-seq-prepend
        (& (F64 (compiler-backend-test-f64-bits "5.5")))
        (& (ir.compiler-ir-value-seq-empty)))]
    [instrs : ir.CompilerIrInstrSeq
      (compiler-backend-test-instr-seq-prepend
        (Pack
          0
          (ir.clone-compiler-ir-value-seq (& words-mask2))
          (deref (& struct-plain)))
        (compiler-backend-test-instr-seq-prepend
          (Pack
            1
            (ir.clone-compiler-ir-value-seq (& words-mask2))
            (deref (& struct-args-root)))
          (compiler-backend-test-instr-seq-prepend
            (Pack
              2
              (ir.clone-compiler-ir-value-seq (& words-mask2))
              (deref (& enum-qualified)))
            (compiler-backend-test-instr-seq-prepend
              (Pack 3 words-mask2 (deref (& enum-args-qualified)))
              (compiler-backend-test-instr-seq-prepend
                (Pack 4 words-opaque (deref (& opaque-struct)))
                (ir.compiler-ir-instr-seq-empty))))))]
    [blocks : ir.CompilerIrBlockList
      (ir.compiler-ir-blocks
        (ir.CompilerIrBlock.Block (ir.compiler-ir-label "entry") instrs))]
    [functions : ir.CompilerIrFunctionSeq
      (ir.compiler-ir-function-seq-prepend
        (Function
          (ci.intern "main")
          (ir.compiler-ir-param-seq-empty)
          (I64)
          5
          blocks
          Ordinary
          false)
        (ir.compiler-ir-function-seq-empty))]
    [index : be_state.CompilerBackendProgramIndex
      (compiler-backend-program-index-build
        bases
        functions
        (ir.compiler-ir-extern-seq-empty))]
    [representations : ir.CompilerIrRepresentationIndex
      (be_state.compiler-backend-program-index-representations index)]
    (and
      (= plain-key root-key)
      (not (= qualified-key opaque-key))
      (string.eq
        (be_facts.compiler-backend-aggregate-type-name bases enum-qualified)
        (be_facts.compiler-backend-aggregate-type-name bases opaque-struct))
      (match (ast.ast-aggregate-type-key bases (& struct-plain))
        [(Some key) (= key plain-key)]
        [(None) false])
      (match (ast.ast-aggregate-type-key bases (& struct-args-root))
        [(Some key) (= key plain-key)]
        [(None) false])
      (match (ast.ast-aggregate-type-key bases (& enum-qualified))
        [(Some key) (= key qualified-key)]
        [(None) false])
      (match (ast.ast-aggregate-type-key bases (& enum-args-qualified))
        [(Some key) (= key qualified-key)]
        [(None) false])
      (match (ast.ast-aggregate-type-key bases (& region-qualified))
        [(Some key) (= key qualified-key)]
        [(None) false])
      (match (ast.ast-aggregate-type-key bases (& (I64)))
        [(Some _) false]
        [(None) true])
      (match (ir.compiler-ir-representation-index-kind-for-key
        representations
        plain-key)
        [(RegisterGroup count mask) (and (= count 2) (= mask 2))]
        [_ false])
      (match (ir.compiler-ir-representation-index-kind-for-key
        representations
        qualified-key)
        [(RegisterGroup count mask) (and (= count 2) (= mask 2))]
        [_ false])
      (match (ir.compiler-ir-representation-index-kind-for-key
        representations
        opaque-key)
        [(Unknown) true]
        [_ false])
      (=
        (compiler-backend-group-word-count bases index (deref (& struct-plain)))
        2)
      (=
        (compiler-backend-group-word-count
          bases
          index
          (deref (& struct-args-root)))
        2)
      (=
        (compiler-backend-group-word-count
          bases
          index
          (deref (& enum-qualified)))
        2)
      (=
        (compiler-backend-group-word-count
          bases
          index
          (deref (& enum-args-qualified)))
        2)
      (=
        (compiler-backend-group-word-count
          bases
          index
          (deref (& region-qualified)))
        2)
      (=
        (compiler-backend-group-word-count
          bases
          index
          (deref (& opaque-struct)))
        1)
      (= (compiler-backend-group-word-count bases index (I64)) 1)
      (=
        (compiler-backend-group-word-class-mask
          bases
          index
          (deref (& struct-plain)))
        2)
      (=
        (compiler-backend-group-word-class-mask
          bases
          index
          (deref (& struct-args-root)))
        2)
      (=
        (compiler-backend-group-word-class-mask
          bases
          index
          (deref (& enum-qualified)))
        2)
      (=
        (compiler-backend-group-word-class-mask
          bases
          index
          (deref (& enum-args-qualified)))
        2)
      (=
        (compiler-backend-group-word-class-mask
          bases
          index
          (deref (& region-qualified)))
        2)
      (=
        (compiler-backend-group-word-class-mask
          bases
          index
          (deref (& opaque-struct)))
        0)
      (regalloc.compiler-reg-type-register-group?
        bases
        (& (be_state.compiler-backend-program-index-representations index))
        (& struct-plain))
      (regalloc.compiler-reg-type-register-group?
        bases
        (& (be_state.compiler-backend-program-index-representations index))
        (& struct-args-root))
      (regalloc.compiler-reg-type-register-group?
        bases
        (& (be_state.compiler-backend-program-index-representations index))
        (& enum-qualified))
      (regalloc.compiler-reg-type-register-group?
        bases
        (& (be_state.compiler-backend-program-index-representations index))
        (& enum-args-qualified))
      (regalloc.compiler-reg-type-register-group?
        bases
        (& (be_state.compiler-backend-program-index-representations index))
        (& region-qualified))
      (not
        (regalloc.compiler-reg-type-register-group?
          bases
          (& (be_state.compiler-backend-program-index-representations index))
          (& opaque-struct)))
      (reg_tests.compiler-reg-type-register-group-word-sse?
        bases
        (be_state.compiler-backend-program-index-representations index)
        struct-plain
        1)
      (reg_tests.compiler-reg-type-register-group-word-sse?
        bases
        (be_state.compiler-backend-program-index-representations index)
        struct-args-root
        1)
      (reg_tests.compiler-reg-type-register-group-word-sse?
        bases
        (be_state.compiler-backend-program-index-representations index)
        (deref (& enum-qualified))
        1)
      (not
        (reg_tests.compiler-reg-type-register-group-word-sse?
          bases
          (be_state.compiler-backend-program-index-representations index)
          enum-qualified
          0))
      (not
        (reg_tests.compiler-reg-type-register-group-word-sse?
          bases
          (be_state.compiler-backend-program-index-representations index)
          (deref (& opaque-struct))
          0))
      (not
        (reg_tests.compiler-reg-type-register-group-word-sse?
          bases
          (be_state.compiler-backend-program-index-representations index)
          opaque-struct
          1)))))

(define (compiler-backend-ir-walker-final-refs-ok?) : bool
  (let
    [source
      "(defstruct Pair (a String) (b f64))
(define (fixture) : Pair (Pair \"object-walked\" 6.25))
(define (main) : i64 (cast (fixture).b : i64))
(define keep : (-> Pair) fixture)"]
    (match (mir_text.emit-source source)
      [(Err _) false]
      [(Ok text)
        (and
          (asm-has?
            text
            (be_operand.compiler-backend-string-data-label "object-walked")
            (be_operand.compiler-backend-float-label
              (& (ast.AstType.F64))
              (compiler-backend-test-f64-bits "6.25"))
            (be_operand.compiler-backend-closure-descriptor-label "fixture"))
          (match (source_tests.assemble-for-target (& text) (Linux))
            [(Ok _) true]
            [(Err _) false]))])))

(define (compiler-backend-ir-walkers-fail-closed-ok?) : bool
  (and
    (compiler-backend-ir-walker-collections-ok?)
    (compiler-backend-ir-walker-program-collections-ok?)
    (compiler-backend-ir-walker-group-metadata-array-ok?)
    (compiler-backend-ir-walker-final-refs-ok?)))

;; Functions are planned in batches of 32. Each of 65 functions keeps its own body.
(define (compiler-backend-batched-function-bodies-ok?) : bool
  (let
    [buf : text_buf.TextBuf (text_buf.empty)]
    (for [i (iterator.range 0 65)]
      (set!
        buf
        (text_buf.append
          buf
          (str_cat.str-cat
            "(define (f"
            (string.int->string i)
            ") : i64 "
            (string.int->string (+ i 100))
            ")\n"))))
    (match (test_support.compiler-backend-lower-source-for-target
      (text_buf.render
        (text_buf.append buf "(define (main) : i64 (+ (f0) (f64)))\n"))
      (Linux))
      [(Err _) false]
      [(Ok program spans lower-owner)
        (let
          [state : be_state.CompilerBackendState
            (be_state.compiler-backend-state-new
              (ci.intern-compat-state-capture-active))]
          [ok : bool true]
          (be_state.compiler-backend-state-set-scalar-registers-enabled!
            state
            true)
          (match (compiler-backend-test-emit-program-with-state
            state
            (Linux)
            program
            spans
            true)
            [(Err _) (set! ok false)]
            [(Ok asm)
              (for [i (iterator.range 0 65)]
                (let
                  [body
                    (compiler-backend-asm-function-body
                      asm
                      (str_cat.str-cat "_tl_f" (string.int->string i)))]
                  (unless
                    (asm-has?
                      body
                      (str_cat.str-cat
                        "_entry:\n    movl $"
                        (string.int->string (+ i 100))
                        ", %eax\n    ret\n"))
                    (set! ok false))))])
          (lower.compiler-lower-arena-state-release!
            (lower.compiler-lower-state-arenas lower-owner))
          ok)])))

(define (compiler-backend-emit-shapes-ok?) : bool
  (and
    (compiler-backend-batched-function-bodies-ok?)
    (compiler-backend-fallthrough-jump-ok?)
    (compiler-backend-call-return-ok?)))

(define (compiler-backend-fallthrough-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (ci.intern "main")
        (ir.compiler-ir-param-seq-empty)
        (I64)
        0
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "entry")
            (compiler-backend-test-instr-seq-prepend
              (Jump (ir.compiler-ir-label "done"))
              (ir.compiler-ir-instr-seq-empty)))
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "done")
            (compiler-backend-test-instr-seq-prepend
              (Return (Some (I64 7)))
              (ir.compiler-ir-instr-seq-empty))))
        Ordinary
        false)
      (ir.compiler-ir-function-seq-empty))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-fallthrough-jump-ok?) : bool
  (asm-ok?
    (mir_text.emit-program-linux (compiler-backend-fallthrough-program))
    (has ".Lf1_done:\n")
    (lacks "    jmp .Lf1_done\n")))

(define (compiler-backend-tail-stack-forward-program) : ir.CompilerIrProgram
  (irt.program
    "function @leaf(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64, g=%6:i64) -> i64 vars 7 {
     entry:
       return %6
     }
     function @tail(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64) -> i64 vars 6 {
     entry:
       tailcall leaf(%0, %1, %2, %3, %4, %5, %0) : i64
     }
     function @jumper(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64, g=%6:i64) -> i64 vars 7 {
     entry:
       tailcall leaf(%1, %0, %3, %2, %5, %4, %0) : i64
     }
     function @plain(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64) -> i64 vars 7 {
     entry:
       %6 = call leaf(%0, %1, %2, %3, %4, %5, %0) : i64
       return %6
     }"))

(test
  backend-tail-stack-forward-registers
  (for [abi (iterator.range 0 2)]
    (let
      [state
        (be_state.compiler-backend-state-new
          (ci.intern-compat-state-capture-active))]
      [program (compiler-backend-tail-stack-forward-program)]
      [spans (ir.compiler-source-spans-empty)]
      [target : be_state.CompilerBackendTarget
        (if (= abi 0)
          (Linux)
          (Windows))]
      (be_state.compiler-backend-state-set-scalar-registers-enabled! state true)
      (test.assert-true
        (match (compiler-backend-test-emit-program-with-state
          state
          target
          (& program)
          (& spans)
          false)
          [(Ok asm)
            (let
              [tail (compiler-backend-asm-function-body asm "_tl_tail")]
              [plain (compiler-backend-asm-function-body asm "_tl_plain")]
              [jumper (compiler-backend-asm-function-body asm "_tl_jumper")]
              (and
                (not (string.eq tail ""))
                (not (string.eq plain ""))
                (asm-has? tail "    call _tl_leaf\n")
                (asm-has? jumper "    jmp _tl_leaf\n")
                (asm-lacks? jumper "    call ")
                (<=
                  (test_support.compiler-backend-string-count tail "    movq ")
                  (test_support.compiler-backend-string-count plain "    movq "))))]
          [(Err _) false])
        "a stack tail fallback needs no more argument moves than an ordinary call"))))

(define (compiler-backend-call-return-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (ci.intern "callee")
        (ir.compiler-ir-param-seq-empty)
        (I64)
        0
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "entry")
            (compiler-backend-test-instr-seq-prepend
              (Return (Some (I64 7)))
              (ir.compiler-ir-instr-seq-empty))))
        Ordinary
        false)
      (ir.compiler-ir-function-seq-prepend
        (Function
          (ci.intern "main")
          (ir.compiler-ir-param-seq-empty)
          (I64)
          1
          (ir.compiler-ir-blocks
            (ir.CompilerIrBlock.Block
              (ir.compiler-ir-label "entry")
              (compiler-backend-test-instr-seq-prepend
                (ir.ir-call 0 (ci.intern "callee") (Nil) (I64))
                (compiler-backend-test-instr-seq-prepend
                  (Return (Some (Var 0)))
                  (ir.compiler-ir-instr-seq-empty)))))
          Ordinary
          false)
        (ir.compiler-ir-function-seq-empty)))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-call-return-ok?) : bool
  (match (mir_text.emit-program-linux (compiler-backend-call-return-program))
    [(Ok asm)
      (and
        (or
          (asm-has? asm "    call _tl_callee")
          (asm-has? asm "    call _tl_f"))
        (not
          (or
            (asm-has? asm "    call _tl_callee\n    movq %rax,")
            (asm-has? asm "    call _tl_f\n    movq %rax,"))))]
    [(Err _) false]))

;; One type per letter: `f` is f64, anything else i64.
(define (compiler-backend-type-list-of [classes : (& classes str)]) : ast.AstTypeList
  (let
    [count : i64 (string.string-length classes)]
    [out : ast.AstTypeList (ast.ast-type-list-with-capacity count)]
    [i : i64 0]
    (while (< i count)
      (ast.ast-type-list-push
        (&mut out)
        (ast.ast-node-pool-reader-type-push
          (&
            (if (= (string.index-of-byte classes i (cast 'f' : u8)) i)
              (F64)
              (I64)))))
      (set! i (+ i 1)))
    out))

;; The target model: per-target arg registers / shadow space /
;; entry symbol; the Linux path is byte-identical to the default emitter and the
;; Windows path emits ABI-shaped user-function assembly and runtime helpers
;; without Linux syscalls.
(define (compiler-backend-target-model-ok? [src : String]) : bool
  (and
    (=
      (cabi.compiler-abi-gp-arg-register-id (Linux) (Platform) 0)
      cabi.compiler-reg-id-rdi)
    (=
      (cabi.compiler-abi-gp-arg-register-id (Windows) (Platform) 0)
      cabi.compiler-reg-id-rcx)
    (=
      (cabi.compiler-abi-gp-arg-register-id (Windows) (Platform) 3)
      cabi.compiler-reg-id-r9)
    (=
      (cabi.compiler-abi-gp-arg-register-id (Windows) (Platform) 4)
      cabi.compiler-reg-id-invalid)
    (=
      (be_facts.compiler-backend-outgoing-shadow-space
        (be_state.CompilerBackendTarget.Linux)
        (Platform))
      0)
    (=
      (be_facts.compiler-backend-outgoing-shadow-space
        (be_state.CompilerBackendTarget.Windows)
        (Platform))
      32)
    (=
      (be_facts.compiler-backend-outgoing-shadow-space
        (be_state.CompilerBackendTarget.Windows)
        (Internal))
      0)
    (compiler-backend-target-linux-no-entry-ok? (string.copy (& src)))
    (compiler-backend-target-linux-crt-entry-ok?)
    (compiler-backend-target-linux-matches-default? src)
    (compiler-backend-target-windows-abi-ok?)
    (compiler-backend-target-windows-callee-save-ok?)
    (compiler-backend-target-windows-runtime-ok?)))

(define (compiler-backend-target-linux-matches-default? [src : String]) : bool
  (match (mir_text.emit-source-for-target
    (string.copy (& src))
    (be_state.CompilerBackendTarget.Linux))
    [(Ok linux-asm)
      (match (mir_text.emit-source src)
        [(Ok default-asm) (string.eq linux-asm default-asm)]
        [(Err _) false])]
    [(Err _) false]))

(define (compiler-backend-target-linux-no-entry-ok? [src : String]) : bool
  (match (lower.lower-compiler-source src)
    [(Ok program spans lower-owner)
      (let
        [result : bool
          (asm-ok?
            (compiler-backend-emit-program-with-spans-for-target-and-entry
              program
              spans
              (be_state.CompilerBackendTarget.Linux)
              false)
            (has ".section \".text." "main:\n")
            (lacks ".globl _tl_start\n" "_tl_start:\n"))]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        result)]
    [(Err _) false]))

(define (compiler-backend-target-linux-crt-entry-source) : String
  "(unsafe (extern (arg-count) : i64 (:symbol \"tl_arg_count\")))
(define (seed) : i64 41)
(define value
  (seed))
(define (main) : i64
  (+ value (unsafe (arg-count))))")

(define (compiler-backend-target-linux-crt-entry-ok?) : bool
  (match (lower.lower-compiler-source
    (compiler-backend-target-linux-crt-entry-source))
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (match (mir_text.emit-program-with-state
            (be_state.compiler-backend-state-new
              (ci.intern-compat-state-capture-active))
            (ast.ast-node-pool-reader-type-segment-bases)
            program
            (be_state.CompilerBackendTarget.Linux)
            (Scalar)
            spans
            true
            true
            (profile_state.compiler-profile-state-new))
            [(Ok buf)
              (let
                [asm : String (text_buf.render buf)]
                (and
                  (asm-has?
                    asm
                    ".globl main\n"
                    "main:\n"
                    "    movq %rdi, .L_tl_argc(%rip)\n"
                    "    call _tl___global_init_")
                  (asm-lacks? asm ".globl _tl_start\n" "_tl_start:\n")))]
            [(Err _) false])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

(test
  win64-unwind-lowering-shares-records-and-drops-leaves
  (let
    [state
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [stream (be_state.compiler-backend-state-stream-state state)]
    [push-alloc : String
      "    pushq %r12\n    .seh_pushreg %r12\n    subq $128, %rsp\n    .seh_stackalloc 128\n    .seh_endprologue\n"]
    [text : String
      (str_cat.str-cat
        ".seh_proc f1\nf1:\n"
        push-alloc
        "    call g\n    addq $128, %rsp\n    popq %r12\n    ret\n    .seh_endproc\n\n.seh_proc f2\nf2:\n"
        push-alloc
        "    addq $128, %rsp\n    popq %r12\n    ret\n    .seh_endproc\n\n"
        ".seh_proc leaf\nleaf:\n    .seh_endprologue\n    movq %rcx, %rax\n    ret\n    .seh_endproc\n\n"
        ".seh_proc calls\ncalls:\n    .seh_endprologue\n    call g\n    ret\n    .seh_endproc\n\n"
        ".seh_proc big\nbig:\n    movl $8192, %eax\n    callq __chkstk\n    subq %rax, %rsp\n    .seh_stackalloc 8192\n    .seh_endprologue\n    ret\n    .seh_endproc\n\n"
        ".seh_proc huge\nhuge:\n    subq $1048576, %rsp\n    .seh_stackalloc 1048576\n    .seh_endprologue\n    ret\n    .seh_endproc\n\n"
        ".seh_proc framed\nframed:\n    pushq %rbp\n    .seh_pushreg %rbp\n    movq %rsp, %rbp\n    .seh_setframe %rbp, 0\n    .seh_endprologue\n    leave\n    ret\n    .seh_endproc\n\n"
        ".seh_proc savereg\nsavereg:\n    subq $40, %rsp\n    .seh_stackalloc 40\n    movq %rbx, 16(%rsp)\n    .seh_savereg %rbx, 16\n    .seh_endprologue\n    movq 16(%rsp), %rbx\n    addq $40, %rsp\n    ret\n    .seh_endproc\n")]
    [lowered : String
      (be_unwind.compiler-backend-win64-lower-unwind
        stream
        text
        (arena.current))]
    (test.assert-owned-string-eq
      lowered
      (str_cat.str-cat
        "f1:\n    pushq %r12\n    subq $128, %rsp\n    call g\n    addq $128, %rsp\n    popq %r12\n    ret\n"
        ".L_tl_seh_end_0:\n    .pushsection .xdata,\"dr\"\n    .p2align 2\n.L_tl_xdata_0:\n    .byte 1, 9, 2, 0\n    .byte 9, 242    # UWOP_ALLOC_SMALL 128\n    .byte 2, 192    # UWOP_PUSH_NONVOL %r12\n    .popsection\n"
        "    .pushsection .pdata,\"dr\"\n    .rva f1, .L_tl_seh_end_0, .L_tl_xdata_0\n    .popsection\n\n"
        "f2:\n    pushq %r12\n    subq $128, %rsp\n    addq $128, %rsp\n    popq %r12\n    ret\n"
        ".L_tl_seh_end_1:\n    .pushsection .pdata,\"dr\"\n    .rva f2, .L_tl_seh_end_1, .L_tl_xdata_0\n    .popsection\n\n"
        "leaf:\n    movq %rcx, %rax\n    ret\n\n"
        "calls:\n    call g\n    ret\n"
        ".L_tl_seh_end_2:\n    .pushsection .xdata,\"dr\"\n    .p2align 2\n.L_tl_xdata_1:\n    .byte 1, 0, 0, 0\n    .byte 0, 0, 0, 0\n    .popsection\n"
        "    .pushsection .pdata,\"dr\"\n    .rva calls, .L_tl_seh_end_2, .L_tl_xdata_1\n    .popsection\n\n"
        "big:\n    movl $8192, %eax\n    callq __chkstk\n    subq %rax, %rsp\n    ret\n"
        ".L_tl_seh_end_3:\n    .pushsection .xdata,\"dr\"\n    .p2align 2\n.L_tl_xdata_2:\n    .byte 1, 13, 2, 0\n    .byte 13, 1, 0, 4    # UWOP_ALLOC_LARGE 8192\n    .popsection\n"
        "    .pushsection .pdata,\"dr\"\n    .rva big, .L_tl_seh_end_3, .L_tl_xdata_2\n    .popsection\n\n"
        "huge:\n    subq $1048576, %rsp\n    ret\n"
        ".L_tl_seh_end_4:\n    .pushsection .xdata,\"dr\"\n    .p2align 2\n.L_tl_xdata_3:\n    .byte 1, 7, 3, 0\n    .byte 7, 17, 0, 0, 16, 0    # UWOP_ALLOC_LARGE 1048576\n    .byte 0, 0\n    .popsection\n"
        "    .pushsection .pdata,\"dr\"\n    .rva huge, .L_tl_seh_end_4, .L_tl_xdata_3\n    .popsection\n\n"
        "framed:\n    pushq %rbp\n    movq %rsp, %rbp\n    leave\n    ret\n"
        ".L_tl_seh_end_5:\n    .pushsection .xdata,\"dr\"\n    .p2align 2\n.L_tl_xdata_4:\n    .byte 1, 4, 2, 5\n    .byte 4, 3    # UWOP_SET_FPREG %rbp, 0\n    .byte 1, 80    # UWOP_PUSH_NONVOL %rbp\n    .popsection\n"
        "    .pushsection .pdata,\"dr\"\n    .rva framed, .L_tl_seh_end_5, .L_tl_xdata_4\n    .popsection\n\n"
        "savereg:\n    subq $40, %rsp\n    movq %rbx, 16(%rsp)\n    movq 16(%rsp), %rbx\n    addq $40, %rsp\n    ret\n"
        ".L_tl_seh_end_6:\n    .pushsection .xdata,\"dr\"\n    .p2align 2\n.L_tl_xdata_5:\n    .byte 1, 9, 3, 0\n    .byte 9, 52, 2, 0    # UWOP_SAVE_NONVOL %rbx, 16\n    .byte 4, 66    # UWOP_ALLOC_SMALL 40\n    .byte 0, 0\n    .popsection\n"
        "    .pushsection .pdata,\"dr\"\n    .rva savereg, .L_tl_seh_end_6, .L_tl_xdata_5\n    .popsection\n")
      "push/alloc/probe/setframe/savereg prologues share interned records and leaves drop")
    (backend.compiler-backend-state-release-final-arenas! state)))

(test
  win64-unwind-lowering-trailing-call-gets-ud2
  (let
    [state
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [stream (be_state.compiler-backend-state-stream-state state)]
    ;; The last instruction is the call; a label and a comment line between it
    ;; and `.seh_endproc` do not hide it, and a body ending in `ret` gets no
    ;; `ud2`.
    [text : String
      ".seh_proc f\nf:\n    subq $40, %rsp\n    .seh_stackalloc 40\n    .seh_endprologue\n    call ExitProcess\n.L_after:\n    # noreturn\n    .seh_endproc\n\n.seh_proc g\ng:\n    subq $40, %rsp\n    .seh_stackalloc 40\n    .seh_endprologue\n    call h\n    addq $40, %rsp\n    ret\n    .seh_endproc\n"]
    [lowered : String
      (be_unwind.compiler-backend-win64-lower-unwind
        stream
        text
        (arena.current))]
    (test.assert-true
      (string.contains
        (& lowered)
        "    call ExitProcess\n.L_after:\n    # noreturn\n    ud2\n.L_tl_seh_end_0:\n")
      "a body ending in a call is closed by ud2 inside its .pdata range")
    (test.assert-true
      (string.contains (& lowered) "    ret\n.L_tl_seh_end_1:\n")
      "a body ending in ret gets no ud2")
    (backend.compiler-backend-state-release-final-arenas! state)))

(test
  win64-unwind-lowering-associates-comdat-pdata
  (let
    [state
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [stream (be_state.compiler-backend-state-stream-state state)]
    [body : String
      "    subq $40, %rsp\n    .seh_stackalloc 40\n    .seh_endprologue\n    call g\n    addq $40, %rsp\n    ret\n    .seh_endproc\n"]
    [text : String
      (str_cat.str-cat
        ".section .text,\"xr\",one_only,a\n.globl a\n.seh_proc a\na:\n"
        body
        ".section .text,\"xr\",one_only,b\n.globl b\n.seh_proc b\nb:\n"
        body
        "    .text\n.seh_proc c\nc:\n"
        body)]
    [lowered : String
      (be_unwind.compiler-backend-win64-lower-unwind
        stream
        text
        (arena.current))]
    [plain-body : String
      "    subq $40, %rsp\n    call g\n    addq $40, %rsp\n    ret\n"]
    (test.assert-owned-string-eq
      lowered
      (str_cat.str-cat
        ".section .text,\"xr\",one_only,a\n.globl a\na:\n"
        plain-body
        ".L_tl_seh_end_0:\n    .pushsection .xdata,\"dr\",discard,__tl_xdata_0104010004420000\n    .globl __tl_xdata_0104010004420000\n    .p2align 2\n__tl_xdata_0104010004420000:\n    .byte 1, 4, 1, 0\n    .byte 4, 66    # UWOP_ALLOC_SMALL 40\n    .byte 0, 0\n    .popsection\n"
        "    .pushsection .pdata,\"dr\",associative,a\n    .rva a, .L_tl_seh_end_0, __tl_xdata_0104010004420000\n    .popsection\n"
        ".section .text,\"xr\",one_only,b\n.globl b\nb:\n"
        plain-body
        ".L_tl_seh_end_1:\n    .pushsection .pdata,\"dr\",associative,b\n    .rva b, .L_tl_seh_end_1, __tl_xdata_0104010004420000\n    .popsection\n"
        "    .text\nc:\n"
        plain-body
        ".L_tl_seh_end_2:\n    .pushsection .pdata,\"dr\"\n    .rva c, .L_tl_seh_end_2, __tl_xdata_0104010004420000\n    .popsection\n")
      "COMDAT functions get associative .pdata rows and a record named by its bytes; plain .text keeps a plain row")
    (backend.compiler-backend-state-release-final-arenas! state)))

(test
  coff-function-section-budget
  (let
    [limit : i64 be_state.compiler-backend-coff-function-section-limit]
    [windows : be_state.CompilerBackendTarget
      (be_state.CompilerBackendTarget.Windows)]
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    ;; Every function and its closure entry at their worst case, with the
    ;; reserve, fit one regular COFF object.
    (test.assert-true
      (<=
        (+
          1024
          (*
            limit
            (+
              be_state.compiler-backend-coff-sections-per-function
              be_state.compiler-backend-coff-sections-per-closure-entry)))
        32767)
      "the budget's worst case fits a regular COFF object")
    (be_state.compiler-backend-state-set-function-sections! state limit)
    (test.assert-true
      (be_state.compiler-backend-state-function-sections? state windows)
      "a program at the budget gets per-function COMDATs")
    (test.assert-false
      (be_state.compiler-backend-state-function-sections?
        state
        (be_state.CompilerBackendTarget.Linux))
      "an ELF program keeps one .text")
    (be_state.compiler-backend-state-set-function-sections! state (+ limit 1))
    (test.assert-false
      (be_state.compiler-backend-state-function-sections? state windows)
      "a program over the budget keeps one .text")
    (be_state.compiler-backend-state-set-closed-link! state true)
    (be_state.compiler-backend-state-set-function-sections! state 1)
    (test.assert-false
      (be_state.compiler-backend-state-function-sections? state windows)
      "a closed image keeps one .text")
    (backend.compiler-backend-state-release-final-arenas! state)))

(test
  win64-unwind-lowering-shares-the-record-of-a-discard-comdat
  (let
    [state
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [stream (be_state.compiler-backend-state-stream-state state)]
    [pro : String
      "    pushq %rbp\n    .seh_pushreg %rbp\n    subq $64, %rsp\n    .seh_stackalloc 64\n    leaq 64(%rsp), %rbp\n    .seh_setframe %rbp, 64\n    .seh_endprologue\n    ud2\n    .seh_endproc\n"]
    [plain-pro : String
      "    pushq %rbp\n    subq $64, %rsp\n    leaq 64(%rsp), %rbp\n    ud2\n"]
    [text : String
      (str_cat.str-cat
        "    .section .text,\"xr\",discard,tl_abort_lookup\n"
        "    .globl tl_abort_lookup\n"
        "    .seh_proc tl_abort_lookup\n"
        "tl_abort_lookup:\n"
        pro
        "    .text\n"
        "    .seh_proc after_lookup\n"
        "after_lookup:\n"
        pro)]
    [lowered : String
      (be_unwind.compiler-backend-win64-lower-unwind
        stream
        text
        (arena.current))]
    (test.assert-owned-string-eq
      lowered
      (str_cat.str-cat
        "    .section .text,\"xr\",discard,tl_abort_lookup\n"
        "    .globl tl_abort_lookup\n"
        "tl_abort_lookup:\n"
        plain-pro
        ".L_tl_seh_end_0:\n    .pushsection .xdata,\"dr\",discard,__tl_xdata_010a03450a03057201500000\n    .globl __tl_xdata_010a03450a03057201500000\n    .p2align 2\n__tl_xdata_010a03450a03057201500000:\n    .byte 1, 10, 3, 69\n    .byte 10, 3    # UWOP_SET_FPREG %rbp, 64\n    .byte 5, 114    # UWOP_ALLOC_SMALL 64\n    .byte 1, 80    # UWOP_PUSH_NONVOL %rbp\n    .byte 0, 0\n    .popsection\n"
        "    .pushsection .pdata,\"dr\",associative,tl_abort_lookup\n    .rva tl_abort_lookup, .L_tl_seh_end_0, __tl_xdata_010a03450a03057201500000\n    .popsection\n"
        "    .text\n"
        "after_lookup:\n"
        plain-pro
        ".L_tl_seh_end_1:\n"
        "    .pushsection .pdata,\"dr\"\n    .rva after_lookup, .L_tl_seh_end_1, __tl_xdata_010a03450a03057201500000\n    .popsection\n")
      "a discard COMDAT gets associative .pdata, and a later function reuses its record")
    (backend.compiler-backend-state-release-final-arenas! state)))

(test
  win64-unwind-lowering-savereg-savexmm-and-prologue-movq
  (let
    [state
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [stream (be_state.compiler-backend-state-stream-state state)]
    [text : String
      (str_cat.str-cat
        ".seh_proc f_savereg_far\nf_savereg_far:\n"
        "    pushq %rbp\n    .seh_pushreg %rbp\n    movq %rsp, %rbp\n"
        "    movl $600000, %eax\n    callq __chkstk\n    subq %rax, %rsp\n    .seh_stackalloc 600000\n"
        "    movq %r12, -32(%rbp)\n    .seh_savereg %r12, 599968\n"
        "    movq %r13, -40(%rbp)\n    .seh_savereg %r13, 599960\n"
        "    .seh_endprologue\n    leave\n    ret\n    .seh_endproc\n\n"
        ".seh_proc f_xmm_mixed\nf_xmm_mixed:\n"
        "    pushq %rbp\n    .seh_pushreg %rbp\n    movq %rsp, %rbp\n"
        "    subq $224, %rsp\n    .seh_stackalloc 224\n"
        "    movdqu %xmm6, -96(%rbp)\n    .seh_savexmm %xmm6, 128\n"
        "    movdqu %xmm15, -224(%rbp)\n    .seh_savexmm %xmm15, 0\n"
        "    movq %rbx, 0(%rsp)\n    .seh_savereg %rbx, 0\n"
        "    .seh_endprologue\n    leave\n    ret\n    .seh_endproc\n\n"
        ".seh_proc f_xmm_far_and_movq\nf_xmm_far_and_movq:\n"
        "    movq %rcx, %rax\n    movq %rdx, %rcx\n    movq %r8, %rdx\n"
        "    subq $40, %rsp\n    .seh_stackalloc 40\n"
        "    movdqu %xmm14, 1048576(%rsp)\n    .seh_savexmm %xmm14, 1048576\n"
        "    .seh_endprologue\n    call *%rax\n    addq $40, %rsp\n    ret\n    .seh_endproc\n")]
    [lowered : String
      (be_unwind.compiler-backend-win64-lower-unwind
        stream
        text
        (arena.current))]
    (test.assert-false
      (string.contains (& lowered) ".seh_proc")
      "all savereg, savexmm, and prologue movq functions lower with 0 surviving .seh_proc")
    (test.assert-owned-string-eq
      lowered
      (str_cat.str-cat
        "f_savereg_far:\n"
        "    pushq %rbp\n    movq %rsp, %rbp\n"
        "    movl $600000, %eax\n    callq __chkstk\n    subq %rax, %rsp\n"
        "    movq %r12, -32(%rbp)\n    movq %r13, -40(%rbp)\n"
        "    leave\n    ret\n"
        ".L_tl_seh_end_0:\n    .pushsection .xdata,\"dr\"\n    .p2align 2\n.L_tl_xdata_0:\n"
        "    .byte 1, 25, 10, 0\n"
        "    .byte 25, 213, 152, 39, 9, 0    # UWOP_SAVE_NONVOL_FAR %r13, 599960\n"
        "    .byte 21, 197, 160, 39, 9, 0    # UWOP_SAVE_NONVOL_FAR %r12, 599968\n"
        "    .byte 17, 17, 192, 39, 9, 0    # UWOP_ALLOC_LARGE 600000\n"
        "    .byte 1, 80    # UWOP_PUSH_NONVOL %rbp\n"
        "    .popsection\n"
        "    .pushsection .pdata,\"dr\"\n    .rva f_savereg_far, .L_tl_seh_end_0, .L_tl_xdata_0\n    .popsection\n\n"
        "f_xmm_mixed:\n"
        "    pushq %rbp\n    movq %rsp, %rbp\n"
        "    subq $224, %rsp\n"
        "    movdqu %xmm6, -96(%rbp)\n    movdqu %xmm15, -224(%rbp)\n    movq %rbx, 0(%rsp)\n"
        "    leave\n    ret\n"
        ".L_tl_seh_end_1:\n    .pushsection .xdata,\"dr\"\n    .p2align 2\n.L_tl_xdata_1:\n"
        "    .byte 1, 29, 9, 0\n"
        "    .byte 29, 52, 0, 0    # UWOP_SAVE_NONVOL %rbx, 0\n"
        "    .byte 25, 248, 0, 0    # UWOP_SAVE_XMM128 %xmm15, 0\n"
        "    .byte 16, 104, 8, 0    # UWOP_SAVE_XMM128 %xmm6, 128\n"
        "    .byte 11, 1, 28, 0    # UWOP_ALLOC_LARGE 224\n"
        "    .byte 1, 80    # UWOP_PUSH_NONVOL %rbp\n"
        "    .byte 0, 0\n"
        "    .popsection\n"
        "    .pushsection .pdata,\"dr\"\n    .rva f_xmm_mixed, .L_tl_seh_end_1, .L_tl_xdata_1\n    .popsection\n\n"
        "f_xmm_far_and_movq:\n"
        "    movq %rcx, %rax\n    movq %rdx, %rcx\n    movq %r8, %rdx\n"
        "    subq $40, %rsp\n    movdqu %xmm14, 1048576(%rsp)\n"
        "    call *%rax\n    addq $40, %rsp\n    ret\n"
        ".L_tl_seh_end_2:\n    .pushsection .xdata,\"dr\"\n    .p2align 2\n.L_tl_xdata_2:\n"
        "    .byte 1, 23, 4, 0\n"
        "    .byte 23, 233, 0, 0, 16, 0    # UWOP_SAVE_XMM128_FAR %xmm14, 1048576\n"
        "    .byte 13, 66    # UWOP_ALLOC_SMALL 40\n"
        "    .popsection\n"
        "    .pushsection .pdata,\"dr\"\n    .rva f_xmm_far_and_movq, .L_tl_seh_end_2, .L_tl_xdata_2\n    .popsection\n")
      "savereg near/far, savexmm near/far, and prologue movq lower to exact Win64 UNWIND_INFO bytes")
    (backend.compiler-backend-state-release-final-arenas! state)))

(test
  win64-unwind-lowering-pdata-begin-address-strictly-ascending
  (let
    [state
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [stream (be_state.compiler-backend-state-stream-state state)]
    [raw : String
      (str_cat.str-cat
        "    .text\n"
        "    .seh_proc first_movq\nfirst_movq:\n"
        "    movq %rcx, %rax\n    movq %rdx, %rcx\n    movq %r8, %rdx\n"
        "    subq $40, %rsp\n    .seh_stackalloc 40\n    .seh_endprologue\n"
        "    call *%rax\n    addq $40, %rsp\n    ret\n    .seh_endproc\n\n"
        "    .seh_proc second_savereg\nsecond_savereg:\n"
        "    pushq %rbp\n    .seh_pushreg %rbp\n    movq %rsp, %rbp\n"
        "    subq $128, %rsp\n    .seh_stackalloc 128\n"
        "    movq %r12, 32(%rsp)\n    .seh_savereg %r12, 32\n"
        "    movq %rbx, 0(%rsp)\n    .seh_savereg %rbx, 0\n"
        "    .seh_endprologue\n    leave\n    ret\n    .seh_endproc\n\n"
        "    .seh_proc third_savexmm\nthird_savexmm:\n"
        "    pushq %r12\n    .seh_pushreg %r12\n"
        "    subq $80, %rsp\n    .seh_stackalloc 80\n"
        "    movdqu %xmm6, 0(%rsp)\n    .seh_savexmm %xmm6, 0\n"
        "    .seh_endprologue\n    addq $80, %rsp\n    popq %r12\n    ret\n    .seh_endproc\n\n"
        "    .seh_proc fourth_plain\nfourth_plain:\n"
        "    pushq %rsi\n    .seh_pushreg %rsi\n"
        "    subq $40, %rsp\n    .seh_stackalloc 40\n    .seh_endprologue\n"
        "    addq $40, %rsp\n    popq %rsi\n    ret\n    .seh_endproc\n")]
    [lowered : String
      (be_unwind.compiler-backend-win64-lower-unwind
        stream
        (string.copy (& raw))
        (arena.current))]
    (test.assert-false
      (string.contains (& lowered) ".seh_proc")
      "lowered Win64 sequence must have 0 surviving .seh_proc directives")
    (let
      [obj-lowered : String
        (match (windows_asm.assemble-windows-x64 (& lowered))
          [(Ok bytes) bytes]
          [(Err msg) (io.panic msg)])]
      [obj-raw : String
        (match (windows_asm.assemble-windows-x64 (& raw))
          [(Ok bytes) bytes]
          [(Err msg) (io.panic msg)])]
      [pdata-hdr : i64 -1]
      [xdata-lowered-hdr : i64 -1]
      [xdata-raw-hdr : i64 -1]
      (for [i
        (iterator.range
          0
          (layout.compiler-object-layout-u16-at (& obj-lowered) 2))]
        (let
          [at (+ 20 (* i 40))]
          (when
            (string.is-string-prefix-at (& obj-lowered) ".pdata" at)
            (set! pdata-hdr at))
          (when
            (string.is-string-prefix-at (& obj-lowered) ".xdata" at)
            (set! xdata-lowered-hdr at))))
      (for [i
        (iterator.range 0 (layout.compiler-object-layout-u16-at (& obj-raw) 2))]
        (let
          [at (+ 20 (* i 40))]
          (when
            (string.is-string-prefix-at (& obj-raw) ".xdata" at)
            (set! xdata-raw-hdr at))))
      (test.assert-true (>= pdata-hdr 0) "lowered object has .pdata section")
      (test.assert-true
        (and (>= xdata-lowered-hdr 0) (>= xdata-raw-hdr 0))
        "both objects have .xdata section")
      (let
        [pdata-size
          (layout.compiler-object-layout-u32-at
            (& obj-lowered)
            (+ pdata-hdr 16))]
        [pdata-raw
          (layout.compiler-object-layout-u32-at
            (& obj-lowered)
            (+ pdata-hdr 20))]
        [pdata-relocs
          (layout.compiler-object-layout-u32-at
            (& obj-lowered)
            (+ pdata-hdr 24))]
        [pdata-reloc-count
          (layout.compiler-object-layout-u16-at
            (& obj-lowered)
            (+ pdata-hdr 32))]
        [symtab (layout.compiler-object-layout-u32-at (& obj-lowered) 8)]
        [rows (/ pdata-size 12)]
        [prev-begin : i64 -1]
        (test.assert-i64-eq rows 4 "four .pdata rows emitted")
        (for [r (iterator.range 0 rows)]
          (let
            [row-off (* r 12)]
            [inline-val
              (layout.compiler-object-layout-u32-at
                (& obj-lowered)
                (+ pdata-raw row-off))]
            [sym-val : i64 -1]
            (for [k (iterator.range 0 pdata-reloc-count)]
              (let
                [rel (+ pdata-relocs (* k 10))]
                (when
                  (=
                    (layout.compiler-object-layout-u32-at (& obj-lowered) rel)
                    row-off)
                  (let
                    [sym-idx
                      (layout.compiler-object-layout-u32-at
                        (& obj-lowered)
                        (+ rel 4))]
                    (set!
                      sym-val
                      (layout.compiler-object-layout-u32-at
                        (& obj-lowered)
                        (+ symtab (* sym-idx 18) 8)))))))
            (test.assert-true (>= sym-val 0) "found BeginAddress relocation")
            (let
              [begin (+ sym-val inline-val)]
              (test.assert-true
                (> begin prev-begin)
                ".pdata BeginAddress rows must be strictly ascending")
              (set! prev-begin begin))))
        ;; Verify lowered .xdata bytes match assembler-encoded .seh_* .xdata bytes.
        (let
          [x-l-size
            (layout.compiler-object-layout-u32-at
              (& obj-lowered)
              (+ xdata-lowered-hdr 16))]
          [x-l-raw
            (layout.compiler-object-layout-u32-at
              (& obj-lowered)
              (+ xdata-lowered-hdr 20))]
          [x-r-size
            (layout.compiler-object-layout-u32-at
              (& obj-raw)
              (+ xdata-raw-hdr 16))]
          [x-r-raw
            (layout.compiler-object-layout-u32-at
              (& obj-raw)
              (+ xdata-raw-hdr 20))]
          (test.assert-i64-eq
            x-l-size
            x-r-size
            "lowered .xdata size matches COFF assembler .seh_* .xdata size")
          (for [b (iterator.range 0 x-l-size)]
            (test.assert-i64-eq
              (layout.compiler-object-layout-u8-at
                (& obj-lowered)
                (+ x-l-raw b))
              (layout.compiler-object-layout-u8-at (& obj-raw) (+ x-r-raw b))
              "lowered .xdata byte matches COFF assembler .seh_* byte")))))
    (backend.compiler-backend-state-release-final-arenas! state)))

(test
  win64-final-unwind-shares-identical-records
  (let
    [text (final_tests.startup-text (Windows) true false true)]
    (match (source_tests.assemble-for-target (& text) (Windows))
      [(Ok obj)
        (test.assert-true
          (final_tests.startup-ranges-ok? (& text) (& obj))
          "startup and callback ranges point to one shared unwind record")]
      [(Err message) (io.panic message)])))

(define (compiler-backend-target-windows-abi-source) : String
  "(unsafe (extern (ext [arg0 : i64] [arg1 : i64] [arg2 : i64] [arg3 : i64] [arg4 : i64]) : i64))
(define (call5 [a : i64] [b : i64] [c : i64] [d : i64] [e : i64]) : i64
  (unsafe (ext a b c d e)))
(define (main) : i64
  (call5 1 2 3 4 5))")

(define (compiler-backend-target-windows-abi-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-target-windows-abi-source)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (and
        (asm-has? asm ".globl main\n")
        (asm-lacks? asm "\n_start:\n")
        (asm-lacks? asm "syscall\n")
        ;; The Internal entry captures its fifth word from RSI; forwarding
        ;; to the C extern still writes that word after the Win64 home area.
        (asm-has?
          asm
          "    movq %rcx, %rbx\n    movq %rdx, %r12\n    movq %r8, %r13\n    movq %r9, %r14\n    movq %rsi, %r15\n"
          "    movq %rbx, %rcx\n    movq %r12, %rdx\n    movq %r13, %r8\n    movq %r14, %r9\n    movq %r15, 32(%rsp)\n    call ext\n")
        (asm-lacks? asm "    movq %r11, 32(%rsp)\n")
        (asm-has? asm "    call ext\n"))]
    [(Err _) false]))

(define (compiler-backend-target-windows-callee-save-ok?) : bool
  (let
    [ok : bool
      (match (test_support.compiler-backend-lower-source-for-target
        ;; Keep every value live across a call so this remains an allocated
        ;; frame/SEH control when six register arguments need no local slots.
        (str_cat.str-cat
          "(unsafe (extern (callee-save-sink) : unit))\n"
          (string.replace
            (compiler-backend-callee-save-source)
            "[v5 : i64 (+ f 6)]"
            "[v5 : i64 (+ f 6)]\n    (unsafe (callee-save-sink))"))
        (be_state.CompilerBackendTarget.Windows))
        [(Ok program spans lower-owner)
          (let
            [result : bool
              (let
                [backend-state : be_state.CompilerBackendState
                  (be_state.compiler-backend-state-new
                    (ci.intern-compat-state-capture-active))]
                (be_state.compiler-backend-state-set-scalar-registers-enabled!
                  backend-state
                  true)
                (match (compiler-backend-test-emit-program-with-state
                  backend-state
                  (be_state.CompilerBackendTarget.Windows)
                  program
                  spans
                  true)
                  [(Ok asm)
                    (let
                      [body : String
                        (compiler-backend-asm-function-body asm "_tl_heavy")]
                      (and
                        (not (string.eq body ""))
                        (asm-has? body "    pushq %rbp\n    subq $40, %rsp\n")
                        ;; The unwind row: 14 prologue bytes, no frame
                        ;; register, 40 bytes under six pushes.
                        (asm-has?
                          asm
                          "    .rva _tl_heavy, .L_tl_seh_end_5, __tl_xdata_010e07000e420a5009f007e005d003c001300000\n")
                        (asm-lacks? body ".seh_" "movq %rsp, %rbp")))]
                  [(Err _) false]))]
            (lower.compiler-lower-arena-state-release!
              (lower.compiler-lower-state-arenas lower-owner))
            result)]
        [(Err _) false])]
    ok))

(define (compiler-backend-windows-driver-runtime-source) : String
  "(unsafe (extern (arg-count) : i64 (:symbol \"tl_arg_count\")))
(unsafe (extern (io.arg [arg0 : i64]) : String (:symbol \"tl_arg\")))
(unsafe (extern (raw-read-file [arg0 : String]) : String (:symbol \"tl_read_file\")))
(unsafe (extern (raw-write-file [arg0 : String] [arg1 : String]) : unit (:symbol \"tl_write_file\")))
(unsafe (extern (io.file-exists? [arg0 : String]) : bool (:symbol \"tl_file_exists\")))
(unsafe (extern (io.print-error [arg0 : String]) : unit (:symbol \"tl_print_err\")))
(unsafe (extern (string.eq [arg0 : String] [arg1 : String]) : bool (:symbol \"tl_string_eq\")))
(unsafe (extern (string.>int [arg0 : String]) : i64 (:symbol \"tl_string_to_int\")))
(unsafe (extern (string.int->string [arg0 : i64]) : String (:symbol \"tl_int_to_string\")))
(define (main) : i64
  (if (< (unsafe (arg-count)) 3)
    (begin
      (unsafe (io.print-error \"runtime driver: expected input and output paths\"))
      2)
    (let [input : String (unsafe (io.arg 1))]
      [output : String (unsafe (io.arg 2))]
      (let [content : String (let [arg0 : String (unsafe (io.arg 1))] (unsafe (raw-read-file arg0)))]
        (if (unsafe (io.file-exists? input))
          (let [n : i64 (unsafe (string.>int content))]
            (let [rendered : String (let [arg0 : i64 (+ n 1)] (unsafe (string.int->string arg0)))]
              (begin
                (if (let [arg0 : String (let [arg0 : String (unsafe (io.arg 1))] (unsafe (raw-read-file arg0)))] (unsafe (string.eq arg0 \"41\")))
                  (unsafe (io.print-error \"ok\"))
                  (unsafe (io.print-error \"mismatch\")))
                (unsafe (raw-write-file output rendered))
                42)))
          3)))))")

(define (compiler-backend-windows-driver-runtime-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-windows-driver-runtime-source)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (and
        (asm-has? asm ".extern tl_arg_count\n")
        (asm-has? asm ".extern tl_arg\n")
        (asm-has? asm ".extern tl_read_file\n")
        (asm-has? asm ".extern tl_write_file\n")
        (asm-has? asm ".extern tl_file_exists\n")
        (asm-has? asm ".extern tl_print_err\n")
        (asm-has? asm ".extern tl_string_eq\n")
        (asm-has? asm ".extern tl_string_to_int\n")
        (asm-has? asm "    call tl_int_to_string\n")
        (asm-lacks? asm "tl_int_to_string:\n")
        (asm-has? asm ".extern tl_int_to_string\n")
        (asm-has? asm "    movq %rcx, .L_tl_argc(%rip)\n")
        (asm-lacks? asm ".L_tl_arg_count:\n")
        (asm-lacks? asm ".L_tl_arg:\n")
        (asm-lacks? asm "tl_print_err:\n")
        (asm-lacks? asm ".L_tl_read_file:\n")
        (asm-lacks? asm ".L_tl_write_file:\n")
        (asm-lacks? asm ".L_tl_file_exists:\n")
        (asm-lacks? asm "tl_string_eq:\n")
        (asm-lacks? asm "tl_string_to_int:\n")
        (asm-lacks? asm "    call _open\n")
        (asm-lacks? asm "syscall\n"))]
    [(Err _) false]))

(define (compiler-backend-extern-metadata-symbol-ok?) : bool
  (let
    [target-ok?
      (lambda ([target : be_state.CompilerBackendTarget]) : bool
        (match (mir_text.emit-source-for-target
          (str_cat.str-cat
            "(unsafe (extern (local-call [arg0 : i64]) : i64 (:abi c) (:symbol \"foreign_exact\")))\n"
            "(define (normal) : i64 1)\n"
            "(define (main) : i64 (+ (unsafe (local-call 7)) (normal)))")
          target)
          [(Ok asm)
            (and
              (asm-has? asm ".extern foreign_exact\n")
              (asm-has? asm "    call foreign_exact\n")
              (or
                (asm-has? asm "    call _tl_normal")
                (asm-has? asm "    call _tl_f"))
              (asm-lacks? asm ".extern local-call\n")
              (asm-lacks? asm "    call local-call\n"))]
          [(Err _) false]))]
    (and
      (target-ok? (be_state.CompilerBackendTarget.Linux))
      (target-ok? (be_state.CompilerBackendTarget.Windows)))))

(define (compiler-backend-target-windows-runtime-ok?) : bool
  (match (mir_text.emit-program-for-target
    (test_support.compiler-backend-runtime-helper-program)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (let
        [kernel-io
          : bool
          ;; tl_alloc obtains memory via VirtualAlloc and, on exhaustion,
          ;; tail-jumps to the `tl_oom_abort` runtime-prelude handler —
          ;; it does not inline a kernel32 WriteFile for the OOM message.
          (and
            (asm-has? asm ".globl tl_alloc\n")
            (asm-has? asm "    call VirtualAlloc\n")
            (asm-has?
              asm
              ".L_tl_alloc_abort:\n    sub $32, %rsp\n    call tl_oom_abort\n")
            (asm-lacks? asm "    call _write\n"))]
        [no-process-runtime : bool
          (and
            (asm-lacks? asm "    call _lseeki64\n")
            (asm-lacks? asm "    call _read\n")
            (asm-lacks? asm "tl_process_output:\n")
            (asm-lacks? asm "tmpfile:\n"))]
        [string-runtime : bool
          (and
            (asm-has? asm "    call tl_substring\n")
            (asm-has? asm "    call tl_string_concat\n")
            (asm-lacks?
              asm
              "tl_substring:\n"
              "tl_string_concat:\n"
              "tl_int_to_string:\n")
            (asm-lacks? asm "tl_string_eq:\n" "tl_string_to_int:\n")
            (asm-lacks?
              asm
              ".extern tl_substring\n"
              ".extern tl_string_concat\n"
              ".extern tl_int_to_string\n")
            (asm-lacks? asm "tl_random_system_seed:\n")
            (asm-lacks? asm ".extern tl_random_system_seed\n")
            (compiler-backend-no-stdlib-forwarding-labels?
              (string.copy (& asm))))]
        [entry-shape : bool
          (and
            (asm-has? asm "    movq %rcx, .L_tl_argc(%rip)\n")
            (asm-has? asm ".extern VirtualAlloc\n")
            (asm-lacks? asm "syscall\n")
            (asm-lacks? asm ".globl _start\n"))]
        [private-file-handles : bool
          (asm-lacks? asm ".L_tl_file_handle_next:\n")]
        [driver-runtime : bool (compiler-backend-windows-driver-runtime-ok?)]
        [no-advapi-random : bool (asm-lacks? asm "SystemFunction036")]
        (and
          kernel-io
          true
          no-process-runtime
          string-runtime
          entry-shape
          private-file-handles
          driver-runtime
          no-advapi-random))]
    [(Err message) false]))

(define (compiler-backend-windows-runtime-guard-source) : String
  "(unsafe (extern (tl_alloc [arg0 : u64]) : u64))
(unsafe (extern (tl_region_reset [arg0 : u64]) : unit))
(define (main) : i64
  (begin
    (let [arg0 : u64 (cast 0 : u64)] (unsafe (tl_region_reset arg0)))
    (cast (let [arg0 : u64 (cast 0 : u64)] (unsafe (tl_alloc arg0))) : i64)))")

(define (compiler-backend-windows-runtime-guard-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-windows-runtime-guard-source)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (and
        (and
          ;; Only a zero size becomes a slot: a size with the sign bit set
          ;; is above the guard, not below one.
          (asm-has?
            asm
            "tl_alloc:\n    cmpq $0x7fffffff, %rcx\n    ja .L_tl_alloc_win_large\n    cmpq $1, %rcx\n    adcq $7, %rcx\n    andq $-8, %rcx\n"
            ".L_tl_alloc_win_large:\n    addq $7, %rcx\n    jc .L_tl_alloc_enter_abort\n")
          (asm-has? asm "    jc .L_tl_alloc_enter_abort\n")
          (asm-has?
            asm
            ".L_tl_region_reset_win_invalid:\n"
            "    sub $32, %rsp\n    call tl_region_abort\n")
          ;; The allocator still delegates to the `tl_oom_abort`
          ;; runtime-prelude handler. The direct GetStdHandle/WriteFile paths
          ;; left in the backend runtime report main-fiber reservation failure
          ;; before user code starts and an unhandled stack overflow.
          (and
            (asm-has?
              asm
              ".L_tl_alloc_abort:\n    sub $32, %rsp\n    call tl_oom_abort\n")
            (asm-lacks? asm ".L_tl_win_write_abort")
            (asm-has?
              asm
              ".L_tl_main_stack_reservation_failed:\n    movl $-12, %ecx\n    call GetStdHandle\n")
            (asm-has?
              asm
              "    call WriteFile\n    movl $134, %ecx\n    call ExitProcess\n")
            (=
              (test_support.compiler-backend-string-count
                asm
                "    call WriteFile\n")
              2)
            (asm-lacks? asm "TlsAlloc"))
          (asm-has? asm "    push %r14\n    movq %rcx, %r12\n")
          (asm-lacks?
            asm
            "    push %r14\n    sub $8, %rsp\n    movq %rcx, %r12\n"))
        (asm-lacks? asm "syscall\n" ".extern _write\n" ".extern exit\n"))]
    [(Err _) false]))

(define (compiler-backend-syscall-source) : String
  "(define (ptr-i64 [p : (Ptr u8)]) : i64
  (cast (unsafe (ptr->int p)) : i64))

(define (main) : i64
  (let
    [message : String \"syscall-ok\\n\"]
    [addr : i64 (ptr-i64 (unsafe (string-data message)))]
    [wrote : i64 (unsafe (syscall 1 1 addr (length message)))]
    [bad-read : i64 (unsafe (syscall 0 -1 addr 1))]
    (if (if (= wrote (length message)) (= bad-read -9) false)
      (begin
        (unsafe (syscall 231 42))
        1)
      2)))")

(define (compiler-backend-syscall-source-linux-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-syscall-source))
    [(Ok asm)
      (and
        (and
          (asm-has? asm "    syscall\n")
          (asm-has? asm ", %rax\n")
          (asm-has? asm ", %rdi\n")
          (asm-has? asm ", %rsi\n")
          (asm-has? asm ", %rdx\n")
          (asm-has? asm "    movq $231,")
          (asm-has? asm "    movq $42,")
          true)
        (asm-lacks? asm ".extern syscall\n")
        (asm-lacks?
          (compiler-backend-asm-function-body asm "main")
          "    pushq %rax\n"
          "    popq %rax\n"))]
    [(Err _) false]))

(define (compiler-backend-syscall-source-windows-guard-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-syscall-source)
    (be_state.CompilerBackendTarget.Windows))
    [(Err diag)
      (string.eq
        (cdiag.compiler-diagnostic-message (__tl-box-place diag))
        "backend: syscall is only supported on the linux-x86_64 target")]
    [(Ok _) false]))

(define (compiler-backend-syscall-source-ok?) : bool
  (and
    (compiler-backend-syscall-source-linux-ok?)
    (compiler-backend-syscall-source-windows-guard-ok?)))

(define (compiler-backend-deterministic-ok? [src : String]) : bool
  (match (mir_text.emit-source (string.copy (& src)))
    [(Ok first)
      (match (mir_text.emit-source src)
        [(Ok second) (string.eq first second)]
        [(Err _) false])]
    [(Err _) false]))

(define (compiler-backend-error-ok? [src : String] [want : String]) : bool
  (match (mir_text.emit-source src)
    [(Err message)
      (string.eq
        (cdiag.compiler-diagnostic-message (__tl-box-place message))
        want)]
    [(Ok _) false]))

(define (compiler-backend-source-contains? [src : String] [needle : String]) : bool
  (asm-ok? (mir_text.emit-source src) (has needle)))

(define (compiler-backend-source-not-contains? [src : String] [needle : String]) : bool
  (asm-ok? (mir_text.emit-source src) (lacks needle)))

(define (compiler-backend-test-span [line : i64] [col : i64]) : ast.AstSourceSpan
  (ast.ast-source-span line col line col))

;; Span symbols are one-word handles, the instruction key remains three words,
;; and identical spellings from different provenance stay distinct. The
;; `size-of` checks live here rather than beside `CompilerIrSymbolId` because
;; `size-of` needs a `(type T)` literal, and a literal anywhere in a compiled
;; program forces the tens-of-MB CTFE reflection/layout metadata build for that
;; compile (#5872, #5875). This module is outside `main.tl`'s closure, so the
;; assertions cost the self-compile nothing.
(define (compiler-backend-source-span-symbol-provenance-ok?) : bool
  (let
    [symbol-id-bytes : i64 (ir.compiler-ir-symbol-id-size)]
    [instr-key-bytes : i64 (ir.compiler-source-spans-instr-key-size)]
    [source-name : ir.CompilerIrSymbolId
      (ir.compiler-ir-symbol-typed-id (ci.intern "same-span-name"))]
    [generated-name : ir.CompilerIrSymbolId
      (ir.compiler-ir-symbol-typed-id
        (ci.intern-generated-name "same-span-name"))]
    [spans : ir.CompilerSourceSpans
      (ir.compiler-source-spans-insert
        (ir.compiler-source-spans-insert
          (ir.compiler-source-spans-empty)
          source-name
          (compiler-backend-test-span 12 3))
        generated-name
        (compiler-backend-test-span 34 5))]
    (and
      (= symbol-id-bytes 8)
      (= instr-key-bytes 24)
      (not (ir.compiler-ir-symbol-id-eq? source-name generated-name))
      (string.eq
        (ir.compiler-ir-symbol-id-text source-name)
        (ir.compiler-ir-symbol-id-text generated-name))
      (match (ir.compiler-source-spans-lookup-location (& spans) source-name)
        [(Some (ir.CompilerSourceLocation _ span))
          (and
            (= (ast.ast-source-span-start-line span) 12)
            (= (ast.ast-source-span-start-col span) 3))]
        [(No) false])
      (match (ir.compiler-source-spans-lookup-location (& spans) generated-name)
        [(Some (ir.CompilerSourceLocation _ span))
          (and
            (= (ast.ast-source-span-start-line span) 34)
            (= (ast.ast-source-span-start-col span) 5))]
        [(No) false]))))

;; A record of two checks under the label `lose__run2`, and how many of them the
;; emitters find after the first KEEP entries.
(define (compiler-backend-short-record-count [keep : i64]) : i64
  (let
    [name : i64 (ci.intern "lose-record")]
    [label : i64 (ir.compiler-ir-label "lose__run2")]
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
    (for [at (iterator.range 0 keep)]
      (set!
        spans
        (ir.compiler-source-spans-insert-earlier
          spans
          (ir.compiler-ir-symbol-typed-id name)
          label
          (- at 2)
          (Some
            (ir.CompilerSourceLocation 4 (compiler-backend-test-span 11 at))))))
    (match (& spans)
      [(Spans _ entries _ _)
        (ir.compiler-source-spans-record entries name label).len])))

;; #12658: both emitters ask this about every bounds check. A record that lost
;; one of its entries stops the compile, like one that is gone.
(test
  backend-refuses-a-bounds-record-that-lost-an-entry
  (for [found (iterator.range 0 4)]
    (test.assert-true
      (=
        (be_prepare.compiler-backend-bounds-record-whole?
          (ir.compiler-ir-label "lose__run2")
          (compiler-backend-short-record-count found))
        (= found 2))
      "only the two checks the label counts"))
  (test.assert-true
    (be_prepare.compiler-backend-bounds-record-whole?
      (ir.compiler-ir-label "plain")
      0)
    "a check that did not move has no record"))

;; Debug file numbering is a sparse, state-owned path map.  Disabled debug
;; info must stay allocation-free (`No`), while enabled info preserves exact
;; source-span lookups and assigns deterministic one-based numbers even for a
;; high generated path ID.
(define (compiler-backend-debug-disabled-sparse-paths-ok?) : bool
  (let
    [intern-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [function-a : i64
      (ci.intern-compat-state-intern (&mut intern-state) "debug_sparse_a")]
    [function-b : i64
      (ci.intern-compat-state-intern (&mut intern-state) "debug_sparse_b")]
    [path-a : i64
      (ci.intern-compat-state-intern (&mut intern-state) "src/debug_a.tl")]
    [path-b : i64
      (ci.intern-compat-state-generated-name
        (&mut intern-state)
        "src/debug_high.tl")]
    [backend-state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new intern-state)]
    [symbol-a : ir.CompilerIrSymbolId
      (ir.compiler-ir-symbol-typed-id function-a)]
    [symbol-b : ir.CompilerIrSymbolId
      (ir.compiler-ir-symbol-typed-id function-b)]
    [spans : ir.CompilerSourceSpans
      (ir.compiler-source-spans-insert-located
        (ir.compiler-source-spans-insert-located
          (ir.compiler-source-spans-empty)
          symbol-a
          path-a
          (compiler-backend-test-span 12 3))
        symbol-b
        path-b
        (compiler-backend-test-span 34 5))]
    [debug-spans : ir.CompilerSourceSpans
      (ir.compiler-source-spans-insert-located
        (ir.compiler-source-spans-insert-located
          (ir.compiler-source-spans-empty-with-debug true)
          symbol-a
          path-a
          (compiler-backend-test-span 12 3))
        symbol-b
        path-b
        (compiler-backend-test-span 34 5))]
    [disabled-index : be_state.CompilerBackendSourceSpanIndex
      (be_state.compiler-backend-source-span-index-build-with-backend-state
        backend-state
        (& spans))]
    [enabled-index : be_state.CompilerBackendSourceSpanIndex
      (be_state.compiler-backend-source-span-index-build-with-backend-state
        backend-state
        (& debug-spans))]
    [disabled-ok : bool
      (and
        (match disabled-index.debug-files
          [(No) true]
          [_ false])
        (=
          (be_state.compiler-backend-debug-file-number
            (& disabled-index)
            path-a)
          0))]
    [enabled-ok : bool
      (and
        (match enabled-index.debug-files
          [(Files _ _ count) (= count 2)]
          [(No) false])
        (=
          (be_state.compiler-backend-debug-file-number (& enabled-index) path-a)
          1)
        (=
          (be_state.compiler-backend-debug-file-number (& enabled-index) path-b)
          2)
        (=
          (be_state.compiler-backend-debug-file-number
            (& enabled-index)
            (- 0 99))
          0))]
    (and disabled-ok enabled-ok)))

;; User-symbol cache lanes stay in the backend-state owner, but each epoch's
;; mangled String follows the explicit outer emission owner.  A nested emitter
;; arena may be rewound or destroyed while the cache hit remains valid.
(define (compiler-backend-user-symbol-cache-emission-arena-ok?) : bool
  (let
    [caller : arena.Arena (arena.current)]
    [intern-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [name-id : i64
      (ci.intern-compat-state-intern (&mut intern-state) "emission_arena_6274")]
    [backend-state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new intern-state)]
    [owner-symbol : String
      (be_state.compiler-backend-state-user-symbol-id backend-state name-id)]
    [_reset-owner-cache : unit
      (be_state.compiler-backend-state-user-symbol-cache-reset! backend-state)]
    [emission : arena.Arena (arena.make)]
    [nested : arena.Arena (arena.make)]
    [owner-mark-before : arena.ArenaMark (arena.mark)]
    [_set-emission : unit
      (be_state.compiler-backend-state-set-emission-arena!
        backend-state
        emission)]
    [_set-nested : unit
      (unsafe
        (arena.set! nested))]
    [emission-symbol-first : String
      (be_state.compiler-backend-state-user-symbol-id backend-state name-id)]
    [emission-count-first : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    [first-ok : bool
      (and
        (string.eq emission-symbol-first "_tl_emission_arena_6274")
        (= emission-count-first 1))]
    [_restore-caller : unit
      (unsafe
        (arena.set! caller))]
    [_destroy-nested : unit
      (unsafe
        (arena.destroy nested))]
    [emission-symbol-hit : String
      (be_state.compiler-backend-state-user-symbol-id backend-state name-id)]
    [emission-count-hit : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    [hit-ok : bool
      (and
        (string.eq emission-symbol-hit emission-symbol-first)
        (string.eq emission-symbol-hit "_tl_emission_arena_6274")
        (= emission-count-hit emission-count-first))]
    [_reset-emission-cache : unit
      (be_state.compiler-backend-state-user-symbol-cache-reset! backend-state)]
    [_clear-emission : unit
      (be_state.compiler-backend-state-clear-emission-arena! backend-state)]
    [owner-mark-after : arena.ArenaMark (arena.mark)]
    [owner-capacity : i64
      (test_support.compiler-backend-state-user-symbol-cache-capacity
        backend-state)]
    [owner-count : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    [_destroy-emission : unit
      (unsafe
        (arena.destroy emission))]
    (and
      (string.eq owner-symbol "_tl_emission_arena_6274")
      first-ok
      hit-ok
      (= owner-capacity 16)
      (= owner-count 0)
      (arena.mark-eq? owner-mark-before owner-mark-after)
      (arena.eq? (arena.current) caller))))

(define (compiler-backend-debug-path-remap-ok?) : bool
  (let
    [invalid : ir.CompilerDebugPathRemap
      (ir.compiler-debug-path-remap-parse "missing-equals")]
    [mapping : ir.CompilerDebugPathRemap
      (ir.compiler-debug-path-remap-parse "/private/build=WORKSPACE")]
    [relative-map (ir.compiler-debug-path-remap-parse "src=REMAPPED")]
    (and
      (string.eq
        (ir.compiler-debug-path-remap (& invalid) "/private/build/src/main.tl")
        "/private/build/src/main.tl")
      (string.eq
        (ir.compiler-debug-path-remap (& mapping) "/private/build/src/main.tl")
        "WORKSPACE/src/main.tl")
      (string.eq
        (ir.compiler-debug-path-remap (& mapping) "/other/src/main.tl")
        "/other/src/main.tl")
      (string.eq
        (be_debug.compiler-backend-elf-debug-path
          (& mapping)
          "src/main.tl"
          "/private/build")
        "WORKSPACE/src/main.tl")
      (string.eq
        (be_debug.compiler-backend-elf-debug-path
          (& relative-map)
          "src/main.tl"
          "/private/build")
        "REMAPPED/main.tl"))))

(define (compiler-backend-backtrace-metadata-shape-ok?) : bool
  (let
    [bridge-source : String
      "(define (small) (:export-symbol \"tl_bt_small\") : i64 1)
(define (six [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64])
  (:export-symbol \"tl_bt_six\") : i64 (+ a b c d e f))
(define (main) : i64 (small))"]
    [disabled-ok : bool
      (asm-ok?
        (mir_text.emit-source "(define (main) : i64 0)")
        (lacks "tl_backtrace_map_data_begin" "tl_backtrace_map_begin:"))]
    [bridge-disabled-ok : bool
      (asm-ok?
        (mir_text.emit-source-for-target
          (string.copy (& bridge-source))
          (Windows))
        (lacks "__tl$c_entry\n    .quad" ".quad tl_bt_six"))]
    [linux-ok : bool
      (asm-ok?
        (compiler-backend-test-emit-debug-source
          "(define (main) : i64 0)"
          (Linux))
        (has
          ".section tl_backtrace_map_data,\"ao\",@progbits,.text"
          "tl_backtrace_string_data_begin:"
          "leaq __stop_tl_backtrace_map_data(%rip), %rax"
          ".quad main"))]
    [windows-ok : bool
      (asm-ok?
        (compiler-backend-test-emit-debug-source
          "(define (main) : i64 0)"
          (be_state.CompilerBackendTarget.Windows))
        (has
          ".section .rdata$TLBTM,\"dr\""
          ".section .rdata$TLBSM,\"dr\""
          "tl_backtrace_map_begin:"))]
    [bridge-ok : bool
      (asm-ok?
        (compiler-backend-test-emit-debug-source bridge-source (Windows))
        (has
          ;; An entry without a source function has an empty name, path and
          ;; location.
          "    .quad __tl$c_entry\n    .quad .Lmir_fn_end_0\n    .quad .Lmir_bt_name_0\n    .quad 0\n    .quad .Lmir_bt_path_0\n    .quad 0\n    .quad 0\n    .quad 0\n"
          "    .quad tl_bt_six\n    .quad .Lmir_fn_end_"))]
    ;; A two-form body has no `begin` node of its own. Its row still names the
    ;; first form's location (line 2, column 3), not an empty path at 0:0, so
    ;; the frame renders with a location and the runtime-path filter can match
    ;; it (#8651).
    [multi-form-ok : bool
      (asm-ok?
        (compiler-backend-test-emit-debug-source
          "(define (two-forms [x : i64]) : i64\n  (+ x 1)\n  (+ x 2))\n(define (main) : i64 (two-forms 1))"
          (Linux))
        (has
          ".Lmir_bt_name_1:\n    .ascii \"two-forms\"\n.Lmir_bt_path_1:\n    .ascii \"<source>\"\n"
          "    .quad .Lmir_bt_path_1\n    .quad 8\n    .quad 2\n    .quad 3\n"))]
    (and
      disabled-ok
      bridge-disabled-ok
      linux-ok
      windows-ok
      bridge-ok
      multi-form-ok)))

;; Representation facts are per compile entry even when the explicit backend
;; state is reused by a batch. Rebuilding them must rewind their dedicated
;; arena rather than extending the persistent state owner on every entry.
(define (compiler-backend-representation-arena-reuse-ok?) : bool
  (let
    [caller : arena.Arena (arena.current)]
    [backend-state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new (ci.intern-compat-state-new))]
    [owner-mark-before : arena.ArenaMark (arena.mark)]
    [first-owner : arena.Arena
      (backend.compiler-backend-state-prepare-representation-arena!
        backend-state)]
    [first-index : ir.CompilerIrRepresentationIndex
      (in-arena first-owner (ir.compiler-ir-representation-index-empty))]
    [_install-first : unit
      (set-state-representations! backend-state first-index)]
    [second-owner : arena.Arena
      (backend.compiler-backend-state-prepare-representation-arena!
        backend-state)]
    [second-index : ir.CompilerIrRepresentationIndex
      (in-arena second-owner (ir.compiler-ir-representation-index-empty))]
    [_install-second : unit
      (set-state-representations! backend-state second-index)]
    [owner-mark-after : arena.ArenaMark (arena.mark)]
    (and
      (arena.eq? first-owner second-owner)
      (arena.mark-eq? owner-mark-before owner-mark-after)
      (arena.eq? (arena.current) caller))))

;; Debug file-index working storage is an emission result, not persistent
;; backend state.  Build it in the explicit emission owner while a nested arena
;; is active, then validate the retained index after that nested arena dies.
(define (compiler-backend-debug-file-index-emission-arena-ok?) : bool
  (let
    [caller : arena.Arena (arena.current)]
    [intern-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [function-a : i64
      (ci.intern-compat-state-intern (&mut intern-state) "debug_owner_a")]
    [function-b : i64
      (ci.intern-compat-state-intern (&mut intern-state) "debug_owner_b")]
    [path-a : i64
      (ci.intern-compat-state-intern (&mut intern-state) "src/debug_owner_a.tl")]
    [path-b : i64
      (ci.intern-compat-state-generated-name
        (&mut intern-state)
        "src/debug_owner_high.tl")]
    [backend-state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new intern-state)]
    [symbol-a : ir.CompilerIrSymbolId
      (ir.compiler-ir-symbol-typed-id function-a)]
    [symbol-b : ir.CompilerIrSymbolId
      (ir.compiler-ir-symbol-typed-id function-b)]
    [spans : ir.CompilerSourceSpans
      (ir.compiler-source-spans-insert-located
        (ir.compiler-source-spans-insert-located
          (ir.compiler-source-spans-empty-with-debug true)
          symbol-a
          path-a
          (compiler-backend-test-span 17 2))
        symbol-b
        path-b
        (compiler-backend-test-span 29 4))]
    [emission : arena.Arena (arena.make)]
    [nested : arena.Arena (arena.make)]
    [owner-mark-before : arena.ArenaMark (arena.mark)]
    [_set-emission : unit
      (be_state.compiler-backend-state-set-emission-arena!
        backend-state
        emission)]
    [_set-nested : unit
      (unsafe
        (arena.set! nested))]
    [enabled-index : be_state.CompilerBackendSourceSpanIndex
      (be_state.compiler-backend-source-span-index-build-with-backend-state
        backend-state
        (& spans))]
    [_restore-caller : unit
      (unsafe
        (arena.set! caller))]
    [_destroy-nested : unit
      (unsafe
        (arena.destroy nested))]
    [debug-ok : bool
      (and
        (match enabled-index.debug-files
          [(Files _ _ count) (= count 2)]
          [(No) false])
        (=
          (be_state.compiler-backend-debug-file-number (& enabled-index) path-a)
          1)
        (=
          (be_state.compiler-backend-debug-file-number (& enabled-index) path-b)
          2))]
    [_clear-emission : unit
      (be_state.compiler-backend-state-clear-emission-arena! backend-state)]
    [owner-mark-after : arena.ArenaMark (arena.mark)]
    [_destroy-emission : unit
      (unsafe
        (arena.destroy emission))]
    (and
      debug-ok
      (arena.mark-eq? owner-mark-before owner-mark-after)
      (arena.eq? (arena.current) caller))))

;; Build a tiny backend program directly from an exact intern-state id.  The
;; route-isolation checks below deliberately build two structurally identical
;; programs from different intern tables; both tables hand out the same
;; numeric id, but each id renders to a different user symbol.
(define (compiler-backend-explicit-state-minimal-program [name-id : i64]) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (Function
        name-id
        (ir.compiler-ir-param-seq-empty)
        (I64)
        0
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block
            0
            (compiler-backend-test-instr-seq-prepend
              (Return (Some (I64 0)))
              (ir.compiler-ir-instr-seq-empty))))
        Ordinary
        false)
      (ir.compiler-ir-function-seq-empty))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-explicit-state-duplicate-function-program
  [name-id : i64]) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (Function
        name-id
        (ir.compiler-ir-param-seq-empty)
        (I64)
        0
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block
            0
            (compiler-backend-test-instr-seq-prepend
              (Return (Some (I64 0)))
              (ir.compiler-ir-instr-seq-empty))))
        Ordinary
        false)
      (ir.compiler-ir-function-seq-prepend
        (Function
          name-id
          (ir.compiler-ir-param-seq-empty)
          (I64)
          0
          (ir.compiler-ir-blocks
            (ir.CompilerIrBlock.Block
              0
              (compiler-backend-test-instr-seq-prepend
                (Return (Some (I64 0)))
                (ir.compiler-ir-instr-seq-empty))))
          Ordinary
          false)
        (ir.compiler-ir-function-seq-empty)))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-explicit-state-buffer-result-ok?
  [result : (& result be_state.ResultCompilerBackendBuffer)]) : bool
  (match result
    [(Ok _) true]
    [(Err _) false]))

(define (compiler-backend-explicit-state-buffer-result-text
  [result : (& result be_state.ResultCompilerBackendBuffer)]) : String
  (match result
    [(Ok buf) (text_buf.render (text_buf.clone-text-buf buf))]
    [(Err _) ""]))

(define (compiler-backend-explicit-state-object-result-text
  [result : (& source_tests.ResultAssembly)]) : String
  (match result
    [(Ok bytes) (string.copy bytes)]
    [(Err _) ""]))

(define (compiler-backend-explicit-state-object-result-ok?
  [result : (& source_tests.ResultAssembly)]) : bool
  (match result
    [(Ok _) true]
    [(Err _) false]))

;; PIC output as `compile --pic` makes it.
(define (compiler-backend-test-emit-mir-pic
  [state : be_state.CompilerBackendState]
  [program : ir.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]
  [spans : ir.CompilerSourceSpans]) : be_state.ResultCompilerBackendPic
  (match (backend.compiler-backend-emit-program-mir-object-pic-with-pools-and-crt-and-profile-state-backend-state
    state
    (ast.ast-node-pool-context-capture-active)
    program
    target
    mode
    spans
    false
    false
    (profile_state.compiler-profile-state-new))
    [(Ok unit-out) (backend.compiler-backend-print-mir-pic (&mut unit-out))]
    [(Err diag) (Err diag)]))

(define (compiler-backend-explicit-state-pic-result-ok?
  [result : (& result be_state.ResultCompilerBackendPic)]) : bool
  (match result
    [(Ok _) true]
    [(Err _) false]))

(define (compiler-backend-explicit-state-pic-result-text
  [result : (& result be_state.ResultCompilerBackendPic)]) : String
  (match result
    [(Ok output)
      (str_cat.str-cat
        (string.copy (& output.asm))
        (string.copy (& output.fixups)))]
    [(Err _) ""]))

(define (compiler-backend-explicit-state-own-symbols-ok?
  [text : String]
  [own : (& own str)]
  [other : (& other str)]) : bool
  (and (asm-has? text own) (asm-lacks? text other)))

(define (compiler-backend-explicit-state-install!
  [backend-state : (& backend-state be_state.CompilerBackendState)]
  [builtin-state : (& builtin-state cbi.CompilerBuiltinIdsState)]) : unit
  (ci.intern-compat-state-install!
    (be_state.compiler-backend-state-intern-ref backend-state))
  (cbi.state-install! builtin-state))

;; Every explicit route must use the intern capability carried by its backend
;; state, even when the process-global compatibility table is the other job's
;; table.  Repeat A after B for each route and compare only within that route;
;; streamed final output and PIC rewriting intentionally have different text.
(define (compiler-backend-explicit-state-routes-serial-parity-ok?) : bool
  (let
    [active-before : ci.InternCompatState
      (ci.intern-compat-state-capture-active)]
    [builtin-before : cbi.CompilerBuiltinIdsState (cbi.state-capture)]
    [intern-a : ci.InternCompatState (ci.intern-compat-state-new)]
    [_install-a : unit (ci.intern-compat-state-install! intern-a)]
    [_reset-a : unit (cbi.compiler-builtin-reset!)]
    [_init-a : unit (cbi.compiler-builtin-initialize-for-parse!)]
    [_capture-a : unit
      (ci.intern-compat-state-capture-from-globals! (&mut intern-a))]
    [name-a : i64 (ci.intern-compat-state-intern (&mut intern-a) "route_a")]
    [builtin-a : cbi.CompilerBuiltinIdsState (cbi.state-capture)]
    [intern-b : ci.InternCompatState (ci.intern-compat-state-new)]
    [_install-b : unit (ci.intern-compat-state-install! intern-b)]
    [_reset-b : unit (cbi.compiler-builtin-reset!)]
    [_init-b : unit (cbi.compiler-builtin-initialize-for-parse!)]
    [_capture-b : unit
      (ci.intern-compat-state-capture-from-globals! (&mut intern-b))]
    [name-b : i64 (ci.intern-compat-state-intern (&mut intern-b) "route_b")]
    [builtin-b : cbi.CompilerBuiltinIdsState (cbi.state-capture)]
    [state-a : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new intern-a)]
    [state-b : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new intern-b)]
    [program-a : ir.CompilerIrProgram
      (compiler-backend-explicit-state-minimal-program name-a)]
    [program-b : ir.CompilerIrProgram
      (compiler-backend-explicit-state-minimal-program name-b)]
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
    [symbol-a : String "_tl_route_a"]
    [symbol-b : String "_tl_route_b"]
    [final-a1 : be_state.ResultCompilerBackendBuffer
      (begin
        (compiler-backend-explicit-state-install! state-b builtin-b)
        (mir_text.emit-program-with-state
          state-a
          0
          (ir.clone-compiler-ir-program (& program-a))
          (be_state.CompilerBackendTarget.Linux)
          (Scalar)
          (ir.compiler-source-spans-escape (& spans))
          false
          false
          (profile_state.compiler-profile-state-new)))]
    [final-b1 : be_state.ResultCompilerBackendBuffer
      (begin
        (compiler-backend-explicit-state-install! state-a builtin-a)
        (mir_text.emit-program-with-state
          state-b
          0
          (ir.clone-compiler-ir-program (& program-b))
          (be_state.CompilerBackendTarget.Linux)
          (Scalar)
          (ir.compiler-source-spans-escape (& spans))
          false
          false
          (profile_state.compiler-profile-state-new)))]
    [final-a2 : be_state.ResultCompilerBackendBuffer
      (begin
        (compiler-backend-explicit-state-install! state-b builtin-b)
        (mir_text.emit-program-with-state
          state-a
          0
          (ir.clone-compiler-ir-program (& program-a))
          (be_state.CompilerBackendTarget.Linux)
          (Scalar)
          (ir.compiler-source-spans-escape (& spans))
          false
          false
          (profile_state.compiler-profile-state-new)))]
    [final-b2 : be_state.ResultCompilerBackendBuffer
      (begin
        (compiler-backend-explicit-state-install! state-a builtin-a)
        (mir_text.emit-program-with-state
          state-b
          0
          (ir.clone-compiler-ir-program (& program-b))
          (be_state.CompilerBackendTarget.Linux)
          (Scalar)
          (ir.compiler-source-spans-escape (& spans))
          false
          false
          (profile_state.compiler-profile-state-new)))]
    [object-a1 (compiler-backend-final-buffer-object (& final-a1) (Linux))]
    [object-b1 (compiler-backend-final-buffer-object (& final-b1) (Linux))]
    [object-a2 (compiler-backend-final-buffer-object (& final-a2) (Linux))]
    [object-b2 (compiler-backend-final-buffer-object (& final-b2) (Linux))]
    [pic-a1 : be_state.ResultCompilerBackendPic
      (begin
        (compiler-backend-explicit-state-install! state-b builtin-b)
        (compiler-backend-test-emit-mir-pic
          state-a
          (ir.clone-compiler-ir-program (& program-a))
          (be_state.CompilerBackendTarget.Linux)
          (Scalar)
          (ir.compiler-source-spans-escape (& spans))))]
    [pic-b1 : be_state.ResultCompilerBackendPic
      (begin
        (compiler-backend-explicit-state-install! state-a builtin-a)
        (compiler-backend-test-emit-mir-pic
          state-b
          (ir.clone-compiler-ir-program (& program-b))
          (be_state.CompilerBackendTarget.Linux)
          (Scalar)
          (ir.compiler-source-spans-escape (& spans))))]
    [pic-a2 : be_state.ResultCompilerBackendPic
      (begin
        (compiler-backend-explicit-state-install! state-b builtin-b)
        (compiler-backend-test-emit-mir-pic
          state-a
          program-a
          (be_state.CompilerBackendTarget.Linux)
          (Scalar)
          (ir.compiler-source-spans-escape (& spans))))]
    [pic-b2 : be_state.ResultCompilerBackendPic
      (begin
        (compiler-backend-explicit-state-install! state-a builtin-a)
        (compiler-backend-test-emit-mir-pic
          state-b
          program-b
          (be_state.CompilerBackendTarget.Linux)
          (Scalar)
          spans))]
    [ok : bool
      (and
        (= name-a name-b)
        (compiler-backend-explicit-state-buffer-result-ok? final-a1)
        (compiler-backend-explicit-state-buffer-result-ok? final-b1)
        (compiler-backend-explicit-state-buffer-result-ok? final-a2)
        (compiler-backend-explicit-state-buffer-result-ok? final-b2)
        (compiler-backend-explicit-state-own-symbols-ok?
          (compiler-backend-explicit-state-buffer-result-text final-a1)
          symbol-a
          symbol-b)
        (compiler-backend-explicit-state-own-symbols-ok?
          (compiler-backend-explicit-state-buffer-result-text final-b1)
          symbol-b
          symbol-a)
        (string.eq
          (compiler-backend-explicit-state-buffer-result-text final-a1)
          (compiler-backend-explicit-state-buffer-result-text final-a2))
        (string.eq
          (compiler-backend-explicit-state-buffer-result-text final-b1)
          (compiler-backend-explicit-state-buffer-result-text final-b2))
        (compiler-backend-explicit-state-object-result-ok? (& object-a1))
        (compiler-backend-explicit-state-object-result-ok? (& object-b1))
        (compiler-backend-explicit-state-object-result-ok? (& object-a2))
        (compiler-backend-explicit-state-object-result-ok? (& object-b2))
        (compiler-backend-explicit-state-own-symbols-ok?
          (compiler-backend-explicit-state-object-result-text (& object-a1))
          symbol-a
          symbol-b)
        (compiler-backend-explicit-state-own-symbols-ok?
          (compiler-backend-explicit-state-object-result-text (& object-b1))
          symbol-b
          symbol-a)
        (string.eq
          (compiler-backend-explicit-state-object-result-text (& object-a1))
          (compiler-backend-explicit-state-object-result-text (& object-a2)))
        (string.eq
          (compiler-backend-explicit-state-object-result-text (& object-b1))
          (compiler-backend-explicit-state-object-result-text (& object-b2)))
        (compiler-backend-explicit-state-pic-result-ok? pic-a1)
        (compiler-backend-explicit-state-pic-result-ok? pic-b1)
        (compiler-backend-explicit-state-pic-result-ok? pic-a2)
        (compiler-backend-explicit-state-pic-result-ok? pic-b2)
        (compiler-backend-explicit-state-own-symbols-ok?
          (compiler-backend-explicit-state-pic-result-text pic-a1)
          symbol-a
          symbol-b)
        (compiler-backend-explicit-state-own-symbols-ok?
          (compiler-backend-explicit-state-pic-result-text pic-b1)
          symbol-b
          symbol-a)
        (string.eq
          (compiler-backend-explicit-state-pic-result-text pic-a1)
          (compiler-backend-explicit-state-pic-result-text pic-a2))
        (string.eq
          (compiler-backend-explicit-state-pic-result-text pic-b1)
          (compiler-backend-explicit-state-pic-result-text pic-b2)))]
    (ci.intern-compat-state-install! active-before)
    (cbi.state-install! builtin-before)
    ok))

(define (compiler-backend-explicit-state-target-pic-policy-ok?) : bool
  (let
    [program : ir.CompilerIrProgram (irt.program "")]
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
    [linux-state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new (ci.intern-compat-state-new))]
    [windows-state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new (ci.intern-compat-state-new))]
    [pic-state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new (ci.intern-compat-state-new))]
    [_linux-result : be_state.ResultCompilerBackendBuffer
      (mir_text.emit-program-with-state
        linux-state
        0
        (ir.clone-compiler-ir-program (& program))
        (be_state.CompilerBackendTarget.Linux)
        (Scalar)
        (ir.compiler-source-spans-escape (& spans))
        false
        false
        (profile_state.compiler-profile-state-new))]
    [_windows-result : be_state.ResultCompilerBackendBuffer
      (mir_text.emit-program-with-state
        windows-state
        0
        (ir.clone-compiler-ir-program (& program))
        (be_state.CompilerBackendTarget.Windows)
        (Avx2)
        (ir.compiler-source-spans-escape (& spans))
        false
        false
        (profile_state.compiler-profile-state-new))]
    [_pic-result : be_state.ResultCompilerBackendPic
      (compiler-backend-test-emit-mir-pic
        pic-state
        program
        (be_state.CompilerBackendTarget.Linux)
        (Avx512)
        spans)]
    [linux-policy : be_state.CompilerBackendTargetPolicy
      (be_state.compiler-backend-state-emission-target-policy linux-state)]
    [windows-policy : be_state.CompilerBackendTargetPolicy
      (be_state.compiler-backend-state-emission-target-policy windows-state)]
    [pic-policy : be_state.CompilerBackendTargetPolicy
      (be_state.compiler-backend-state-emission-target-policy pic-state)]
    (and
      linux-policy.linux
      (not linux-policy.windows)
      windows-policy.windows
      (not windows-policy.linux)
      pic-policy.linux
      (not pic-policy.windows)
      (be_state.compiler-backend-state-absolute-switch-ok? linux-state)
      (not (be_state.compiler-backend-state-absolute-switch-ok? windows-state))
      (not (be_state.compiler-backend-state-absolute-switch-ok? pic-state)))))

(define (compiler-backend-duplicate-failure-reset-ok?) : bool
  (let
    [active-before : ci.InternCompatState
      (ci.intern-compat-state-capture-active)]
    [builtin-before : cbi.CompilerBuiltinIdsState (cbi.state-capture)]
    [intern-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [_install-state : unit (ci.intern-compat-state-install! intern-state)]
    [_reset-state : unit (cbi.compiler-builtin-reset!)]
    [_init-state : unit (cbi.compiler-builtin-initialize-for-parse!)]
    [_capture-state : unit
      (ci.intern-compat-state-capture-from-globals! (&mut intern-state))]
    [name-id : i64
      (ci.intern-compat-state-intern (&mut intern-state) "dup_abort")]
    [_restore-active : unit
      (begin
        (ci.intern-compat-state-install! active-before)
        (cbi.state-install! builtin-before))]
    [failure-state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new intern-state)]
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
    [failure-stream : be_state.CompilerBackendStreamState
      (be_state.compiler-backend-state-stream-state failure-state)]
    [duplicate-result : be_state.ResultCompilerBackendBuffer
      (mir_text.emit-program-with-state
        failure-state
        0
        (compiler-backend-explicit-state-duplicate-function-program name-id)
        (be_state.CompilerBackendTarget.Linux)
        (Scalar)
        (ir.compiler-source-spans-escape (& spans))
        false
        false
        (profile_state.compiler-profile-state-new))]
    [duplicate-failed : bool
      (match duplicate-result
        [(Err diag)
          (let
            [text (cdiag.compiler-diagnostic-message (__tl-box-place diag))]
            (asm-has? text "duplicate emitted function symbol"))]
        [(Ok _) false])]
    [duplicate-stream-retired : bool
      (and
        (not (be_facts.compiler-backend-assembly-stream-active? failure-stream))
        (=
          (be_state.compiler-backend-assembly-stream-home-arena-handle-value
            failure-stream)
          0))]
    [valid-result : be_state.ResultCompilerBackendBuffer
      (mir_text.emit-program-with-state
        failure-state
        0
        (compiler-backend-explicit-state-minimal-program name-id)
        (be_state.CompilerBackendTarget.Linux)
        (Scalar)
        spans
        false
        false
        (profile_state.compiler-profile-state-new))]
    [valid-ok : bool
      (match valid-result
        [(Ok buf)
          (let
            [text (text_buf.render buf)]
            (asm-has? text "_tl_dup_abort"))]
        [(Err _) false])]
    (ci.intern-compat-state-install! active-before)
    (cbi.state-install! builtin-before)
    (and duplicate-failed duplicate-stream-retired valid-ok)))

;; Whether `diag` is the error for `main` refused with `reason` because of the
;; instruction printed as `instr`.
(define (compiler-backend-refused?
  [diag : (& cdiag.CompilerDiagnostic)]
  [reason : (& str)]
  [instr : (& str)]) : bool
  (let
    [text : String (cdiag.compiler-diagnostic-render diag)]
    (and
      (string.eq (cdiag.compiler-diagnostic-code-or-empty diag) "E0726")
      (string.contains
        (& text)
        (&
          (str_cat.str-cat
            "internal compiler error: no machine code for function `main` ("
            (string.copy reason)
            ")")))
      (string.contains
        (& text)
        (& (str_cat.str-cat "refused instruction: " (string.copy instr)))))))

;; Typed MIR refuses `instr` in `main` with `reason` and names it as `want-instr`,
;; at the position of the function.
(define (compiler-backend-instr-diagnostic-case-ok?
  [instr : ir.CompilerIrInstr]
  [want-reason : (& str)]
  [want-instr : (& str)]) : bool
  (let
    [spans : ir.CompilerSourceSpans
      (ir.compiler-source-spans-insert
        (ir.compiler-source-spans-empty-with-debug true)
        (ir.compiler-ir-symbol-typed-id (ci.intern "main"))
        (compiler-backend-test-span 10 2))]
    [program : ir.CompilerIrProgram
      (Program
        (ir.compiler-ir-global-seq-empty)
        (ir.compiler-ir-function-seq-prepend
          (Function
            (ci.intern "main")
            (ir.compiler-ir-param-seq-empty)
            (I64)
            4
            (ir.compiler-ir-blocks
              (ir.CompilerIrBlock.Block
                (ir.compiler-ir-label "entry")
                (compiler-backend-test-instr-seq-prepend
                  instr
                  (ir.compiler-ir-instr-seq-empty))))
            Ordinary
            false)
          (ir.compiler-ir-function-seq-empty))
        (ir.compiler-ir-extern-seq-empty)
        (ir.CompilerIrReturnStorageAuthority.None))]
    (match (mir_text.emit-program-target-with-mode
      program
      (be_state.CompilerBackendTarget.Linux)
      (Scalar)
      spans
      true)
      [(Err diag)
        (and
          (compiler-backend-refused? (& (deref diag)) want-reason want-instr)
          (= (cdiag.compiler-diagnostic-line (__tl-box-place diag)) 10)
          (= (cdiag.compiler-diagnostic-col (__tl-box-place diag)) 2))]
      [(Ok _) false])))

(define (compiler-backend-switch-test-blocks) : ir.CompilerIrBlockList
  (irt.blocks
    "entry:
       switch %0 base 0 [0:zero, 1:one, 2:two] default other : i64
     zero:
       return 0
     one:
       return 1
     two:
       return 2
     other:
       return 42"))

(define (compiler-backend-switch-test-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (ci.intern "main")
        (ir.compiler-ir-param-seq-empty)
        (I64)
        1
        (compiler-backend-switch-test-blocks)
        Ordinary
        false)
      (ir.compiler-ir-function-seq-empty))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-total-switch-test-cases) : ir.CompilerIrSwitchCaseSeq
  (let
    [builder : ir.CompilerIrSwitchCaseBuilder
      (ir.compiler-ir-switch-case-builder-with-capacity 6)]
    (ir.compiler-ir-switch-case-builder-push!
      (&mut builder)
      (ir.CompilerIrSwitchCase.Case 0 (ir.compiler-ir-label "zero")))
    (ir.compiler-ir-switch-case-builder-push!
      (&mut builder)
      (ir.CompilerIrSwitchCase.Case 1 (ir.compiler-ir-label "one")))
    (ir.compiler-ir-switch-case-builder-push!
      (&mut builder)
      (ir.CompilerIrSwitchCase.Case 2 (ir.compiler-ir-label "two")))
    (ir.compiler-ir-switch-case-builder-push!
      (&mut builder)
      (ir.CompilerIrSwitchCase.Case 3 (ir.compiler-ir-label "three")))
    (ir.compiler-ir-switch-case-builder-push!
      (&mut builder)
      (ir.CompilerIrSwitchCase.Case 4 (ir.compiler-ir-label "four")))
    (ir.compiler-ir-switch-case-builder-push!
      (&mut builder)
      (ir.CompilerIrSwitchCase.Case 5 (ir.compiler-ir-label "five")))
    (ir.compiler-ir-switch-case-builder-to-seq builder)))

(define (compiler-backend-total-switch-return-block
  [label : i64]
  [value : i64]
  [rest : ir.CompilerIrBlockList]) : ir.CompilerIrBlockList
  (ir.compiler-ir-blocks-with-tail
    rest
    (ir.CompilerIrBlock.Block
      label
      (compiler-backend-test-instr-seq-prepend
        (Return (Some (I64 value)))
        (ir.compiler-ir-instr-seq-empty)))))

(define (compiler-backend-total-switch-trap-test-block) : ir.CompilerIrBlock
  (Block
    (ir.compiler-ir-label "match_total_trap")
    (compiler-backend-test-instr-seq-prepend
      (ir.ir-call 1 cbi.compiler-builtin-id-tl-oob-abort (Nil) (Unit))
      (compiler-backend-test-instr-seq-prepend
        (Jump (ir.compiler-ir-label "match_total_trap"))
        (ir.compiler-ir-instr-seq-empty)))))

(define (compiler-backend-total-switch-test-blocks [explicit-total? : bool]) : ir.CompilerIrBlockList
  (ir.compiler-ir-blocks-with-tail
    (compiler-backend-total-switch-return-block
      (ir.compiler-ir-label "zero")
      0
      (compiler-backend-total-switch-return-block
        (ir.compiler-ir-label "one")
        1
        (compiler-backend-total-switch-return-block
          (ir.compiler-ir-label "two")
          2
          (compiler-backend-total-switch-return-block
            (ir.compiler-ir-label "three")
            3
            (compiler-backend-total-switch-return-block
              (ir.compiler-ir-label "four")
              4
              (compiler-backend-total-switch-return-block
                (ir.compiler-ir-label "five")
                5
                (ir.compiler-ir-blocks
                  (compiler-backend-total-switch-trap-test-block))))))))
    (ir.CompilerIrBlock.Block
      (ir.compiler-ir-label "entry")
      (compiler-backend-test-instr-seq-prepend
        (if explicit-total?
          (TotalEnumSwitch
            (Var 0)
            0
            (compiler-backend-total-switch-test-cases)
            (ir.compiler-ir-label "match_total_trap")
            (ir.compiler-ir-label "match_total_trap"))
          ;; The old display spelling must not authorize unchecked dispatch.
          (irt.instr
            "switch %0 base 0 [0:zero, 1:one, 2:two, 3:three, 4:four, 5:five] default match_total_trap : i64"))
        (ir.compiler-ir-instr-seq-empty)))))

(define (compiler-backend-total-switch-test-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (ci.intern "main")
        (ir.compiler-ir-param-seq-empty)
        (I64)
        2
        (compiler-backend-total-switch-test-blocks true)
        Ordinary
        false)
      (ir.compiler-ir-function-seq-empty))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-forwarded-total-switch-test-blocks) : ir.CompilerIrBlockList
  (ir.compiler-ir-blocks-with-tail
    (compiler-backend-total-switch-return-block
      (ir.compiler-ir-label "zero")
      0
      (compiler-backend-total-switch-return-block
        (ir.compiler-ir-label "one")
        1
        (compiler-backend-total-switch-return-block
          (ir.compiler-ir-label "two")
          2
          (compiler-backend-total-switch-return-block
            (ir.compiler-ir-label "three")
            3
            (compiler-backend-total-switch-return-block
              (ir.compiler-ir-label "four")
              4
              (compiler-backend-total-switch-return-block
                (ir.compiler-ir-label "five")
                5
                (ir.compiler-ir-blocks
                  (ir.CompilerIrBlock.Block
                    (ir.compiler-ir-label "plain_preheader")
                    (compiler-backend-test-instr-seq-prepend
                      (Jump (ir.compiler-ir-label "plain_abort"))
                      (ir.compiler-ir-instr-seq-empty)))
                  (ir.CompilerIrBlock.Block
                    (ir.compiler-ir-label "plain_abort")
                    (compiler-backend-test-instr-seq-prepend
                      (ir.ir-call
                        1
                        cbi.compiler-builtin-id-tl-oob-abort
                        (Nil)
                        (Unit))
                      (compiler-backend-test-instr-seq-prepend
                        (Jump (ir.compiler-ir-label "plain_abort"))
                        (ir.compiler-ir-instr-seq-empty)))))))))))
    (ir.CompilerIrBlock.Block
      (ir.compiler-ir-label "entry")
      (compiler-backend-test-instr-seq-prepend
        (TotalEnumSwitch
          (Var 0)
          0
          (compiler-backend-total-switch-test-cases)
          (ir.compiler-ir-label "plain_preheader")
          (ir.compiler-ir-label "plain_abort"))
        (ir.compiler-ir-instr-seq-empty)))))

(define (compiler-backend-forwarded-total-switch-test-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (ci.intern "main")
        (ir.compiler-ir-param-seq-empty)
        (I64)
        2
        (compiler-backend-forwarded-total-switch-test-blocks)
        Ordinary
        false)
      (ir.compiler-ir-function-seq-empty))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-spoofed-total-switch-test-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (ci.intern "main")
        (ir.compiler-ir-param-seq-empty)
        (I64)
        2
        (compiler-backend-total-switch-test-blocks false)
        Ordinary
        false)
      (ir.compiler-ir-function-seq-empty))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-total-switch-source) : String
  "(defenum TotalSwitchValue
  (Zero)
  (One)
  (Two)
  (Three)
  (Four)
  (Five))
(define (total-switch-score [value : TotalSwitchValue]) : i64
  (match value
    [(TotalSwitchValue.Zero) 1]
    [(TotalSwitchValue.One) 2]
    [(TotalSwitchValue.Two) 3]
    [(TotalSwitchValue.Three) 4]
    [(TotalSwitchValue.Four) 5]
    [(TotalSwitchValue.Five) 6]))
(define keep-total-switch : (-> TotalSwitchValue i64) total-switch-score)
(define (main) : i64 0)")

(define (compiler-backend-total-switch-lowered-opt2-asm-ok?) : bool
  (match (compiler-backend-emit-source-opt2-for-target
    (compiler-backend-total-switch-source)
    (be_state.CompilerBackendTarget.Linux))
    [(Ok asm)
      ;; Inspect the dispatch function: unrelated runtime helpers can have
      ;; unsigned range checks of their own.
      (let
        [body : String (compiler-backend-asm-function-body asm "_tl_f0")]
        (and
          (asm-has? body "_switch_table")
          (asm-lacks? body "    cmpq $5" "    ja " "match_total_trap(%rip)")))]
    [(Err _) false]))

(define (compiler-backend-total-switch-asm-ok?) : bool
  (match (mir_text.emit-program-linux
    (compiler-backend-total-switch-test-program))
    [(Ok asm)
      (let
        [body : String (compiler-backend-asm-function-body asm "main")]
        (and
          ;; A non-PIC image reads the case address itself out of the table and
          ;; transfers through the register it landed in.
          (asm-has? body "    movl .Lf0_entry_switch_table(,%rax,4), %eax\n")
          (asm-has? body "    jmp *%rax\n")
          (asm-lacks? body "    cmpq $5" "    ja " "leaq .Lf0_match_total_trap")
          (asm-lacks? body "    movslq (")
          (=
            (test_support.compiler-backend-string-count asm "    .long .Lf0_")
            6)
          (asm-has?
            asm
            ".section .rodata\n    .balign 4\n.Lf0_entry_switch_table:\n"
            "    .long .Lf0_zero\n"
            "    .long .Lf0_five\n")))]
    [(Err _) false]))

;; A switch index that dies at the dispatch is rebased and replaced by the
;; target address in its own register home; one that is live into a switch
;; target (here the default arm reads `x`) must keep the scratch copy.
(define (compiler-backend-switch-index-home-source) : String
  "(define (sw-dies [x : i64] [a : i64] [b : i64]) : i64
  (if (= x 3)
    (+ a 1)
    (if (= x 4)
      (* a b)
      (if (= x 5)
        (- b a)
        (if (= x 6)
          (+ b 7)
          (if (= x 7) (bit-xor a b) 0))))))
(define (sw-live [x : i64] [a : i64] [b : i64]) : i64
  (if (= x 3)
    (+ a 1)
    (if (= x 4)
      (* a b)
      (if (= x 5)
        (- b a)
        (if (= x 6)
          (+ b 7)
          (if (= x 7) (bit-xor a b) (* x a)))))))
(define keep-dies : (-> i64 i64 i64 i64) sw-dies)
(define keep-live : (-> i64 i64 i64 i64) sw-live)
(define (main) : i64 0)")

(define (compiler-backend-switch-index-home-reuse-ok?) : bool
  (match (compiler-backend-emit-source-opt2-for-target
    (compiler-backend-switch-index-home-source)
    (be_state.CompilerBackendTarget.Linux))
    [(Ok asm)
      (let
        [dies : String (compiler-backend-asm-function-body asm "_tl_sw_dies")]
        [live : String (compiler-backend-asm-function-body asm "_tl_sw_live")]
        (and
          (asm-has?
            dies
            "    subq $3, %rdi\n"
            "    cmpq $4, %rdi\n"
            "_switch_table(,%rdi,4), %edi\n"
            "    jmp *%rdi\n")
          (asm-lacks? dies "    movq %rdi, ")
          ;; `x` is live into the default target: the home is not reused.
          (asm-has? live "    movq %rdi, %rax\n    subq $3, %rax\n")
          (asm-lacks? live "    subq $3, %rdi\n" "    jmp *%rdi\n")))]
    [(Err _) false]))

(define (compiler-backend-switch-index-home-reuse-win64-ok?) : bool
  (match (compiler-backend-emit-source-opt2-for-target
    (compiler-backend-switch-index-home-source)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (let
        [dies : String (compiler-backend-asm-function-body asm "_tl_sw_dies")]
        [live : String (compiler-backend-asm-function-body asm "_tl_sw_live")]
        (and
          (asm-has? dies "    subq $3, %rcx\n" "    jmp *%rcx\n")
          (asm-lacks? dies "    movq %rcx, ")
          (asm-has? live "    movq %rcx, %rax\n    subq $3, %rax\n")
          (asm-lacks? live "    subq $3, %rcx\n" "    jmp *%rcx\n")))]
    [(Err _) false]))

(define (compiler-backend-forwarded-total-switch-asm-ok?) : bool
  (match (mir_text.emit-program-linux
    (compiler-backend-forwarded-total-switch-test-program))
    [(Ok asm)
      (let
        [body : String (compiler-backend-asm-function-body asm "main")]
        (and
          (asm-has? body "    movl .Lf0_entry_switch_table(,%rax,4), %eax\n")
          (asm-has? body "    jmp *%rax\n")
          (asm-lacks? body "    cmpq $5" "    ja ")))]
    [(Err _) false]))

(define (compiler-backend-total-switch-compact-os-asm-ok?) : bool
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [program : ir.CompilerIrProgram
      (compiler-backend-total-switch-test-program)]
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (be_state.compiler-backend-state-set-optimize-for-size! state true)
    (match (mir_text.emit-program-with-pools
      state
      (ast.ast-node-pool-context-capture-active)
      program
      (be_state.CompilerBackendTarget.Linux)
      (Scalar)
      (ir.compiler-source-spans-empty)
      true
      false
      (profile_state.compiler-profile-state-new))
      [(Ok asm)
        (let
          [body : String (compiler-backend-asm-function-body asm "main")]
          (and
            (asm-has? body "    movswq .Lf0_entry_switch_table(,%r" ",2), %r")
            (asm-has?
              body
              ".Lf0_entry_switch_base:\n    leaq .Lf0_entry_switch_base(%rip), "
              "    addq "
              "    jmp *%r")
            (=
              (test_support.compiler-backend-string-count
                asm
                "    .short .Lf0_")
              6)
            (asm-has?
              asm
              ".section .rodata\n    .balign 2\n.Lf0_entry_switch_table:\n"
              "    .short .Lf0_zero - .Lf0_entry_switch_base\n"
              "    .short .Lf0_five - .Lf0_entry_switch_base\n")))]
      [(Err _) false])))

(test
  backend-total-switch-compact-os
  (test.assert-true
    (compiler-backend-total-switch-compact-os-asm-ok?)
    "-Os emits 2-byte intra-function relative switch tables for small functions"))

;; Copies of the largest size lowering leaves in line, enough of them to put the
;; other cases out of reach of a 16-bit offset.
(define (compiler-backend-compact-os-large-copy-instrs) : ir.CompilerIrInstrSeq
  (let
    [instrs : ir.CompilerIrInstrSeq (irt.instrs "return 0")]
    (for [_i (iterator.range 0 80)]
      (set!
        instrs
        (compiler-backend-test-instr-seq-prepend
          (CopyBytes (Var 1) (Var 2) 216)
          instrs)))
    (set!
      instrs
      (compiler-backend-test-instr-seq-prepend
        (irt.instr "%2 = mov 8192 : i64")
        instrs))
    (compiler-backend-test-instr-seq-prepend
      (irt.instr "%1 = mov 4096 : i64")
      instrs)))

(define (compiler-backend-compact-os-large-copy-fallback-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (ci.intern "main")
        (ir.compiler-ir-param-seq-empty)
        (I64)
        4
        (ir.compiler-ir-blocks-with-tail
          (compiler-backend-total-switch-return-block
            (ir.compiler-ir-label "one")
            1
            (compiler-backend-total-switch-return-block
              (ir.compiler-ir-label "two")
              2
              (compiler-backend-total-switch-return-block
                (ir.compiler-ir-label "three")
                3
                (compiler-backend-total-switch-return-block
                  (ir.compiler-ir-label "four")
                  4
                  (compiler-backend-total-switch-return-block
                    (ir.compiler-ir-label "five")
                    5
                    (ir.compiler-ir-blocks
                      (ir.CompilerIrBlock.Block
                        (ir.compiler-ir-label "zero")
                        (compiler-backend-compact-os-large-copy-instrs))
                      (compiler-backend-total-switch-trap-test-block)))))))
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "entry")
            (compiler-backend-test-instr-seq-prepend
              (TotalEnumSwitch
                (Var 0)
                0
                (compiler-backend-total-switch-test-cases)
                (ir.compiler-ir-label "match_total_trap")
                (ir.compiler-ir-label "match_total_trap"))
              (ir.compiler-ir-instr-seq-empty))))
        Ordinary
        false)
      (ir.compiler-ir-function-seq-empty))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-compact-os-switch-phi-fallback-program) : ir.CompilerIrProgram
  (let
    [case-builder : ir.CompilerIrSwitchCaseBuilder
      (ir.compiler-ir-switch-case-builder-with-capacity 50)]
    [join-label : i64 (ir.compiler-ir-label "join")]
    [entry-label : i64 (ir.compiler-ir-label "entry")]
    (for [i (iterator.range 0 50)]
      (ir.compiler-ir-switch-case-builder-push!
        (&mut case-builder)
        (ir.CompilerIrSwitchCase.Case i join-label)))
    (let
      [join-instrs : ir.CompilerIrInstrSeq
        (compiler-backend-test-instr-seq-prepend
          (Return (Some (Var 1)))
          (ir.compiler-ir-instr-seq-empty))]
      (for [i (iterator.range 0 20)]
        (set!
          join-instrs
          (compiler-backend-test-instr-seq-prepend
            (Phi
              (+ i 1)
              (ir.compiler-ir-phi-input-seq-prepend
                (I64 (+ i 1))
                entry-label
                (& (ir.compiler-ir-phi-input-seq-empty)))
              (I64))
            join-instrs)))
      (Program
        (ir.compiler-ir-global-seq-empty)
        (ir.compiler-ir-function-seq-prepend
          (Function
            (ci.intern "main")
            (ir.compiler-ir-param-seq-empty)
            (I64)
            22
            (ir.compiler-ir-blocks
              (ir.CompilerIrBlock.Block
                entry-label
                (compiler-backend-test-instr-seq-prepend
                  (Switch
                    (Var 0)
                    0
                    (ir.compiler-ir-switch-case-builder-to-seq case-builder)
                    join-label
                    (ir.ir-type-pack (I64)))
                  (ir.compiler-ir-instr-seq-empty)))
              (ir.CompilerIrBlock.Block join-label join-instrs))
            Ordinary
            false)
          (ir.compiler-ir-function-seq-empty))
        (ir.compiler-ir-extern-seq-empty)
        (ir.CompilerIrReturnStorageAuthority.None)))))

(define (compiler-backend-total-switch-compact-os-fallback-asm-ok?) : bool
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [state-copy : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [state-phi : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (be_state.compiler-backend-state-set-optimize-for-size! state-copy true)
    (be_state.compiler-backend-state-set-optimize-for-size! state-phi true)
    (let
      [copy-ok : bool
        (match (mir_text.emit-program-with-pools
          state-copy
          (ast.ast-node-pool-context-capture-active)
          (compiler-backend-compact-os-large-copy-fallback-program)
          (be_state.CompilerBackendTarget.Linux)
          (Scalar)
          (ir.compiler-source-spans-empty)
          true
          false
          (profile_state.compiler-profile-state-new))
          [(Ok asm)
            (and
              (=
                (test_support.compiler-backend-string-count
                  asm
                  "    .long .Lf0_")
                6)
              (=
                (test_support.compiler-backend-string-count
                  asm
                  "    .short .Lf0_")
                0)
              (asm-has?
                asm
                ".section .rodata\n    .balign 4\n.Lf0_entry_switch_table:\n")
              (asm-lacks? asm "_switch_base"))]
          [(Err _) false])]
      [phi-ok : bool
        (match (mir_text.emit-program-with-pools
          state-phi
          (ast.ast-node-pool-context-capture-active)
          (compiler-backend-compact-os-switch-phi-fallback-program)
          (be_state.CompilerBackendTarget.Linux)
          (Scalar)
          (ir.compiler-source-spans-empty)
          true
          false
          (profile_state.compiler-profile-state-new))
          [(Ok asm)
            (and
              (=
                (test_support.compiler-backend-string-count
                  asm
                  "    .long .Lf0_entry_switch_case_")
                50)
              (=
                (test_support.compiler-backend-string-count
                  asm
                  "    .short .Lf0_")
                0)
              (asm-has?
                asm
                ".section .rodata\n    .balign 4\n.Lf0_entry_switch_table:\n")
              (asm-lacks? asm "_switch_base"))]
          [(Err _) false])]
      (and copy-ok phi-ok))))

(test
  backend-total-switch-compact-os-fallback
  (test.assert-true
    (compiler-backend-total-switch-compact-os-fallback-asm-ok?)
    "-Os falls back to 4-byte switch tables when CopyBytes or switch+phi worst-case byte bound exceeds 16-bit headroom"))

(define (compiler-backend-total-switch-object-image-ok?) : bool
  (match (mir_text.emit-program-linux
    (compiler-backend-total-switch-test-program))
    [(Ok text)
      (let
        [body (compiler-backend-asm-function-body text "main")]
        (and
          (asm-lacks? body "    cmpq $5" "    ja ")
          (asm-has? text ".Lf0_entry_switch_table:")
          (asm-has? body "    jmp *")
          (match (source_tests.assemble-for-target (& text) (Linux))
            [(Ok _) true]
            [(Err _) false])))]
    [(Err _) false]))

(define (compiler-backend-spoofed-total-switch-stays-checked?) : bool
  (match (mir_text.emit-program-linux
    (compiler-backend-spoofed-total-switch-test-program))
    [(Ok text)
      (and
        (asm-has? text "    cmpq $5" "    ja ")
        (match (source_tests.assemble-for-target (& text) (Linux))
          [(Ok _) true]
          [(Err _) false]))]
    [(Err _) false]))

(define (compiler-backend-switch-asm-ok?) : bool
  (match (mir_text.emit-program-linux (compiler-backend-switch-test-program))
    [(Ok asm)
      (and
        ;; The scrutinee stays in its register.
        (asm-has? asm "    cmpq $2, %rax\n    ja .Lf2_other\n")
        ;; Non-PIC Linux reads the case address itself out of a 4-byte-entry
        ;; table and transfers through the register it landed in.
        (asm-has? asm "    movl .Lf0_entry_switch_table(,%rax,4), %eax\n")
        (asm-has? asm "    jmp *%rax\n")
        (asm-lacks? asm "    movslq (")
        ;; The table is read-only, 4-byte aligned, and holds 32-bit absolute
        ;; case addresses, not 64-bit pointers or differences.
        (asm-has?
          asm
          ".section .rodata\n    .balign 4\n.Lf0_entry_switch_table:\n")
        (asm-has? asm "    .long .Lf0_zero\n")
        (asm-has? asm "    .long .Lf0_one\n")
        (asm-has? asm "    .long .Lf0_two\n")
        (asm-lacks? asm "    .quad .Lf0_")
        (asm-lacks? asm "    .long .Lf0_zero - .Lf0_entry_switch_table\n"))]
    [(Err _) false]))

(define (compiler-backend-switch-base-test-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (ci.intern "main")
        (ir.compiler-ir-param-seq-empty)
        (I64)
        1
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "entry")
            (compiler-backend-test-instr-seq-prepend
              (Switch
                (Var 0)
                4
                (ir.compiler-ir-switch-case-seq2
                  (Case 4 (ir.compiler-ir-label "four"))
                  (Case 5 (ir.compiler-ir-label "five")))
                (ir.compiler-ir-label "other")
                (ir.ir-type-pack (I64)))
              (ir.compiler-ir-instr-seq-empty)))
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "four")
            (compiler-backend-test-instr-seq-prepend
              (Return (Some (I64 4)))
              (ir.compiler-ir-instr-seq-empty)))
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "five")
            (compiler-backend-test-instr-seq-prepend
              (Return (Some (I64 5)))
              (ir.compiler-ir-instr-seq-empty)))
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "other")
            (compiler-backend-test-instr-seq-prepend
              (Return (Some (I64 0)))
              (ir.compiler-ir-instr-seq-empty))))
        Ordinary
        false)
      (ir.compiler-ir-function-seq-empty))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-switch-base-asm-ok?) : bool
  (match (mir_text.emit-program-linux
    (compiler-backend-switch-base-test-program))
    [(Ok asm)
      (and
        ;; The scrutinee stays in its register.
        (asm-has?
          asm
          "    subq $4, %rax\n    cmpq $1, %rax\n    ja .Lf2_other\n")
        ;; The base subtraction leaves the entry index, and the dispatch reads
        ;; the 4-byte absolute case address out of the table.
        (asm-has? asm "    movl .Lf0_entry_switch_table(,%rax,4), %eax\n")
        (asm-has? asm "    jmp *%rax\n"))]
    [(Err _) false]))

(define (compiler-backend-switch-bad-shape-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (ci.intern "main")
        (ir.compiler-ir-param-seq-empty)
        (I64)
        1
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "entry")
            (compiler-backend-test-instr-seq-prepend
              (Switch
                (Var 0)
                0
                (ir.compiler-ir-switch-case-seq2
                  (Case 0 (ir.compiler-ir-label "zero"))
                  (Case 2 (ir.compiler-ir-label "two")))
                (ir.compiler-ir-label "other")
                (ir.ir-type-pack (I64)))
              (ir.compiler-ir-instr-seq-empty))))
        Ordinary
        false)
      (ir.compiler-ir-function-seq-empty))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-switch-shape-diagnostic-ok?) : bool
  (match (mir_text.emit-program-linux
    (compiler-backend-switch-bad-shape-program))
    [(Err diag)
      (compiler-backend-refused?
        (& (deref diag))
        "lower:scratch-guard"
        "switch %0")]
    [(Ok _) false]))

(define (compiler-backend-switch-phi-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (ci.intern "main")
        (ir.compiler-ir-param-seq-empty)
        (I64)
        2
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "entry")
            (compiler-backend-test-instr-seq-prepend
              (Switch
                (Var 0)
                0
                (ir.compiler-ir-switch-case-seq2
                  (Case 0 (ir.compiler-ir-label "join"))
                  (Case 1 (ir.compiler-ir-label "join")))
                (ir.compiler-ir-label "join")
                (ir.ir-type-pack (I64)))
              (ir.compiler-ir-instr-seq-empty)))
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "join")
            (compiler-backend-test-instr-seq-prepend
              (Phi
                1
                (ir.compiler-ir-phi-input-seq-prepend
                  (I64 1)
                  (ir.compiler-ir-label "entry")
                  (& (ir.compiler-ir-phi-input-seq-empty)))
                (I64))
              (compiler-backend-test-instr-seq-prepend
                (Return (Some (Var 1)))
                (ir.compiler-ir-instr-seq-empty)))))
        Ordinary
        false)
      (ir.compiler-ir-function-seq-empty))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-switch-phi-edge-copy-ok?) : bool
  (asm-ok?
    (mir_text.emit-program-linux (compiler-backend-switch-phi-program))
    (has
      "    ja .Lmir_f1_b2\n"
      "    .balign 4\n.Lf0_entry_switch_table:\n"
      "    .long .Lf0_entry_switch_case_0\n"
      "    .long .Lf0_entry_switch_case_1\n"
      ;; Each edge block copies the phi's operand; the short join is
      ;; repeated there instead of jumped to.
      ".Lf0_entry_switch_case_0:\n    movl $1, %edx\n    movq %rdx, %rax\n    ret\n"
      ".Lf0_entry_switch_case_1:\n    movl $1, %edx\n    movq %rdx, %rax\n    ret\n"
      ".Lmir_f1_b2:\n    movl $1, %edx\n    movq %rdx, %rax\n    ret\n")))

;; --- negative dense-switch case keys (#6570) ---------------------------------
;;
;; A dense switch is built from whatever integers its arms carry, so its lowest
;; case may be below zero; the emitted dispatch then subtracts a negative base.
;; The per-case edge blocks a phi target needs spell the case VALUE into their
;; label, and `-` is an operator in the assembler's expression grammar, not a
;; symbol character: `.Lf0_entry_switch_case_-1:` is not read as a label at all.
;; GNU as sees a line starting with `.` and reports `unknown pseudo-op`.
;;
;; Base -1 with cases -1, 0, and 1 puts every relevant spelling in one
;; emission: the negative key must appear as `m1`, zero as `0`, and the
;; same-magnitude positive key as `1` so the signed mapping stays injective.
(define (compiler-backend-switch-negative-case-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (ci.intern "main")
        (ir.compiler-ir-param-seq-empty)
        (I64)
        2
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "entry")
            (compiler-backend-test-instr-seq-prepend
              (Switch
                (Var 0)
                (- 0 1)
                (ir.compiler-ir-switch-case-seq3
                  (Case (- 0 1) (ir.compiler-ir-label "join"))
                  (Case 0 (ir.compiler-ir-label "join"))
                  (Case 1 (ir.compiler-ir-label "join")))
                (ir.compiler-ir-label "join")
                (ir.ir-type-pack (I64)))
              (ir.compiler-ir-instr-seq-empty)))
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "join")
            (compiler-backend-test-instr-seq-prepend
              (Phi
                1
                (ir.compiler-ir-phi-input-seq-prepend
                  (I64 1)
                  (ir.compiler-ir-label "entry")
                  (& (ir.compiler-ir-phi-input-seq-empty)))
                (I64))
              (compiler-backend-test-instr-seq-prepend
                (Return (Some (Var 1)))
                (ir.compiler-ir-instr-seq-empty)))))
        Ordinary
        false)
      (ir.compiler-ir-function-seq-empty))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-switch-negative-case-label-ok?) : bool
  (match (mir_text.emit-program-linux
    (compiler-backend-switch-negative-case-program))
    [(Ok asm)
      (and
        (asm-has? asm ".Lf0_entry_switch_table:\n")
        ;; The negative key spells with `m`, in the table and at the block.
        (asm-has? asm "    .long .Lf0_entry_switch_case_m1\n")
        (asm-has? asm ".Lf0_entry_switch_case_m1:\n")
        ;; A non-negative key is spelled exactly as it always was.
        (asm-has? asm "    .long .Lf0_entry_switch_case_0\n")
        (asm-has? asm ".Lf0_entry_switch_case_0:\n")
        ;; Equal-magnitude signed keys remain distinct.
        (asm-has? asm "    .long .Lf0_entry_switch_case_1\n")
        (asm-has? asm ".Lf0_entry_switch_case_1:\n")
        ;; No `-` reaches a symbol name anywhere in the emission.
        (asm-lacks? asm "switch_case_-")
        (asm-has?
          asm
          ".Lf0_entry_switch_case_m1:\n    movl $1, %edx\n    movq %rdx, %rax\n    ret\n"))]
    [(Err _) false]))

(define (compiler-backend-switch-object-image-ok?) : bool
  (and
    (compiler-backend-switch-asm-ok?)
    (compiler-backend-final-program-assembles?
      (compiler-backend-switch-test-program)
      (Linux))
    (compiler-backend-final-program-assembles?
      (compiler-backend-switch-test-program)
      (Windows))))

(define (compiler-backend-switch-base-object-image-ok?) : bool
  (match (mir_text.emit-program-linux
    (compiler-backend-switch-base-test-program))
    [(Ok text)
      (and
        (asm-has? text "    subq $4" "    cmpq $1")
        (match (source_tests.assemble-for-target (& text) (Linux))
          [(Ok _) true]
          [(Err _) false]))]
    [(Err _) false]))

(define (compiler-backend-switch-object-shape-diagnostic-ok?) : bool
  (match (mir_text.emit-program-linux
    (compiler-backend-switch-bad-shape-program))
    [(Err diag)
      (compiler-backend-refused?
        (& (deref diag))
        "lower:scratch-guard"
        "switch %0")]
    [(Ok _) false]))

(define (compiler-backend-switch-phi-object-ok?) : bool
  (and
    (compiler-backend-switch-phi-edge-copy-ok?)
    (compiler-backend-final-program-assembles?
      (compiler-backend-switch-phi-program)
      (Linux))
    (compiler-backend-final-program-assembles?
      (compiler-backend-switch-phi-program)
      (Windows))))

(define (compiler-backend-instr-diagnostics-ok?) : bool
  (and
    (compiler-backend-instr-diagnostic-case-ok?
      (Mov 0 (F64 (compiler-backend-test-f64-bits "1.0")) (I64))
      "precheck:instr-shape"
      "%0 = mov float-bits:4607182418800017408 : i64")
    (compiler-backend-instr-diagnostic-case-ok?
      (ir.ir-binop
        1
        (Mod)
        (F64 (compiler-backend-test-f64-bits "1.0"))
        (F64 (compiler-backend-test-f64-bits "2.0"))
        (F64))
      "precheck:instr-shape"
      "%1 = mod float-bits:4607182418800017408")
    ;; An unsupported f64 unary op is rejected. Neg and Sqrt have f64 lowering.
    (compiler-backend-instr-diagnostic-case-ok?
      (UnOp 2 (Not) (F64 (compiler-backend-test-f64-bits "1.0")) (F64))
      "precheck:instr-shape"
      "%2 = not float-bits:4607182418800017408")
    (compiler-backend-switch-asm-ok?)
    (compiler-backend-total-switch-asm-ok?)
    (compiler-backend-forwarded-total-switch-asm-ok?)
    (compiler-backend-total-switch-object-image-ok?)
    (compiler-backend-spoofed-total-switch-stays-checked?)
    (compiler-backend-total-switch-lowered-opt2-asm-ok?)
    (compiler-backend-switch-index-home-reuse-ok?)
    (compiler-backend-switch-index-home-reuse-win64-ok?)
    (compiler-backend-switch-base-asm-ok?)
    (compiler-backend-switch-shape-diagnostic-ok?)
    (compiler-backend-switch-phi-edge-copy-ok?)
    (compiler-backend-switch-negative-case-label-ok?)
    (compiler-backend-switch-object-image-ok?)
    (compiler-backend-switch-base-object-image-ok?)
    (compiler-backend-switch-object-shape-diagnostic-ok?)
    (compiler-backend-switch-phi-object-ok?)
    (compiler-backend-instr-diagnostic-case-ok?
      (ir.ir-instr-vector-bin-op 3 (Mod) (Var 0) (Var 1) 8 (I64))
      "precheck:instr-shape"
      "%3 = vector_mod %0, %1 lanes 8")))

(define (compiler-backend-avx2-map-source [elem : String]) : String
  (str_cat.str-cat
    "(define (main) : i64 0)
(define (fill [a : (__tl_dyn-array "
    elem
    ")] [b : (__tl_dyn-array "
    elem
    ")] [out : (__tl_dyn-array "
    elem
    ")] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (+ (array-ref a i) (array-ref b i)))))"))

(define (compiler-backend-uniform-map-source [elem : String]) : String
  (str_cat.str-cat
    "(define (main) : i64 0)
(define (fill [a : (__tl_dyn-array "
    elem
    ")] [b : (__tl_dyn-array "
    elem
    ")] [out : (__tl_dyn-array "
    elem
    ")] [n : i64] [r : "
    elem
    "]) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (+ (+ (array-ref a i) (array-ref b i)) r))))"))

(define (compiler-backend-uniform-zip-source) : String
  "(define (main) : i64 0)
(define (fill [a : (__tl_dyn-array i64)] [b : (__tl_dyn-array i64)] [c : (__tl_dyn-array i64)] [out : (__tl_dyn-array i64)] [n : i64] [r : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (+ (+ (* (array-ref a i) (array-ref b i)) (array-ref c i)) r))))")

(define (compiler-backend-lane-id-rodata-source) : String
  "(define (main) : i64 0)
(define (fill [out : (__tl_dyn-array i64)] [other : (__tl_dyn-array i64)] [n : i64]) : unit
  (begin
    (foreach
      ([i : i64 0 n])
      (set! (array-ref out i) (program-index)))
    (foreach
      ([j : i64 0 n])
      (set! (array-ref other j) (program-index)))))")

(define (compiler-backend-lane-id-rodata-shape-ok?
  [lower-mode : lower.CompilerLowerMode]
  [backend-mode : be_state.CompilerBackendMode]
  [label : String]
  [align : String]
  [load : String]) : bool
  (match (lower.lower-compiler-source-with-mode
    (compiler-backend-lane-id-rodata-source)
    lower-mode)
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (match (mir_text.emit-program-target-with-mode
            program
            (be_state.CompilerBackendTarget.Linux)
            backend-mode
            spans
            true)
            [(Ok asm)
              (and
                (and
                  (let
                    [needle
                      (str_cat.str-cat ".section .rodata\n" align label ":\n")]
                    (asm-has? asm needle))
                  (=
                    (let
                      [needle (str_cat.str-cat label ":\n")]
                      (test_support.compiler-backend-string-count asm needle))
                    1)
                  (>=
                    (let
                      [needle (str_cat.str-cat load " " label "(%rip), ")]
                      (test_support.compiler-backend-string-count asm needle))
                    2)
                  (not
                    (let
                      [needle (str_cat.str-cat label ":\n" load)]
                      (asm-has? asm needle))))
                (asm-lacks? asm "vector/mask IR emission is not implemented"))]
            [(Err _) false])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

(define (compiler-backend-lane-id-rodata-ok?) : bool
  (and
    (compiler-backend-lane-id-rodata-shape-ok?
      (lower.CompilerLowerMode.Avx2)
      (Avx2)
      (be_facts.compiler-backend-avx2-i64-lane-id-label)
      "    .balign 32\n"
      "    vmovdqu")
    (compiler-backend-lane-id-rodata-shape-ok?
      (lower.CompilerLowerMode.Avx512)
      (Avx512)
      (be_facts.compiler-backend-avx512-i64-lane-id-label)
      "    .balign 64\n"
      "    vmovdqu64")
    (match (lower.lower-compiler-source-with-mode
      (compiler-backend-lane-id-rodata-source)
      (lower.CompilerLowerMode.Avx2))
      [(Ok program spans lower-owner)
        (let
          [ok : bool
            (match (mir_text.emit-program-target-with-mode
              program
              (be_state.CompilerBackendTarget.Linux)
              (Avx2)
              spans
              true)
              [(Ok asm)
                (let
                  [body : String
                    (compiler-backend-asm-function-body asm "_tl_fill")]
                  [loop : String (compiler-backend-avx2-loop-body body)]
                  (and
                    (not (string.eq loop ""))
                    (=
                      (let
                        [needle
                          (be_facts.compiler-backend-avx2-i64-lane-id-label)]
                        (test_support.compiler-backend-string-count loop needle))
                      0)))]
              [(Err _) false])]
          (lower.compiler-lower-arena-state-release!
            (lower.compiler-lower-state-arenas lower-owner))
          ok)]
      [(Err _) false])))

(define (compiler-backend-avx2-map-asm-contains?
  [elem : String]
  [move : String]
  [op : String]) : bool
  (match (lower.lower-compiler-source-with-mode
    (compiler-backend-avx2-map-source elem)
    (lower.CompilerLowerMode.Avx2))
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (match (mir_text.emit-program-target-with-mode
            program
            (be_state.CompilerBackendTarget.Linux)
            (Avx2)
            spans
            true)
            [(Ok asm)
              (and
                (and
                  (asm-has? asm "    vzeroupper\n")
                  (asm-has? asm move)
                  (asm-has? asm op)
                  (asm-has? asm "%ymm"))
                (asm-lacks? asm "vector/mask IR emission is not implemented"))]
            [(Err _) false])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

(define (compiler-backend-avx2-vector-map-ok?) : bool
  (and
    (compiler-backend-avx2-map-asm-contains? "i64" "    vmovdqu " "    vpaddq ")
    (compiler-backend-avx2-map-asm-contains? "i32" "    vmovdqu " "    vpaddd ")
    (compiler-backend-avx2-map-asm-contains? "i16" "    vmovdqu " "    vpaddw ")
    (compiler-backend-avx2-map-asm-contains? "u16" "    vmovdqu " "    vpaddw ")
    (compiler-backend-avx2-map-asm-contains? "f64" "    vmovups " "    vaddpd ")
    (compiler-backend-avx2-map-asm-contains? "f32" "    vmovups " "    vaddps ")
    (compiler-backend-avx2-map-asm-contains? "i8" "    vmovdqu " "    vpaddb ")
    (compiler-backend-avx2-map-asm-contains? "u8" "    vmovdqu " "    vpaddb ")))

(define (compiler-backend-avx2-uniform-map-asm-contains?
  [elem : String]
  [move : String]
  [op : String]
  [broadcast : String]) : bool
  (match (lower.lower-compiler-source-with-mode
    (compiler-backend-uniform-map-source elem)
    (lower.CompilerLowerMode.Avx2))
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (match (mir_text.emit-program-target-with-mode
            program
            (be_state.CompilerBackendTarget.Linux)
            (Avx2)
            spans
            true)
            [(Ok asm)
              (let
                [body : String
                  (compiler-backend-asm-function-body asm "_tl_fill")]
                [loop : String (compiler-backend-avx2-loop-body body)]
                (and
                  (and
                    (asm-has? asm "    vzeroupper\n")
                    (asm-has? asm move)
                    (asm-has? asm op)
                    (asm-has? asm broadcast)
                    (asm-has? asm "%ymm")
                    (asm-lacks?
                      asm
                      "vector/mask IR emission is not implemented")
                    (=
                      (test_support.compiler-backend-string-count
                        loop
                        broadcast)
                      0)
                    true)
                  true))]
            [(Err _) false])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

(define (compiler-backend-avx2-uniform-zip-ok?) : bool
  (match (lower.lower-compiler-source-with-mode
    (compiler-backend-uniform-zip-source)
    (lower.CompilerLowerMode.Avx2))
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (match (mir_text.emit-program-target-with-mode
            program
            (be_state.CompilerBackendTarget.Linux)
            (Avx2)
            spans
            true)
            [(Ok asm)
              (and
                (and
                  (asm-has? asm "    vpbroadcastq ")
                  (asm-has? asm "    vpmuludq ")
                  (asm-has? asm "    vpsllq $32, ")
                  (asm-has? asm "    vpaddq ")
                  (asm-has? asm "    vmovdqu ")
                  (asm-has? asm "%ymm")
                  (asm-lacks? asm "vector/mask IR emission is not implemented")
                  true)
                true)]
            [(Err _) false])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

;; The uniform value may move when preheader caches change register pressure;
;; these checks care that its broadcast is emitted, not which spill owns it.
(define (compiler-backend-avx2-uniform-vector-map-ok?) : bool
  (and
    (compiler-backend-avx2-uniform-map-asm-contains?
      "i64"
      "    vmovdqu "
      "    vpaddq "
      "    vpbroadcastq ")
    (compiler-backend-avx2-uniform-map-asm-contains?
      "i32"
      "    vmovdqu "
      "    vpaddd "
      "    vpbroadcastd ")
    (compiler-backend-avx2-uniform-map-asm-contains?
      "i16"
      "    vmovdqu "
      "    vpaddw "
      "    vpbroadcastw ")
    (compiler-backend-avx2-uniform-map-asm-contains?
      "u16"
      "    vmovdqu "
      "    vpaddw "
      "    vpbroadcastw ")
    (compiler-backend-avx2-uniform-map-asm-contains?
      "f64"
      "    vmovups "
      "    vaddpd "
      "    vbroadcastsd ")
    (compiler-backend-avx2-uniform-map-asm-contains?
      "f32"
      "    vmovups "
      "    vaddps "
      "    vbroadcastss ")
    (compiler-backend-avx2-uniform-map-asm-contains?
      "i8"
      "    vmovdqu "
      "    vpaddb "
      "    vpbroadcastb ")
    (compiler-backend-avx2-uniform-map-asm-contains?
      "u8"
      "    vmovdqu "
      "    vpaddb "
      "    vpbroadcastb ")
    (compiler-backend-avx2-uniform-zip-ok?)))

(define (compiler-backend-vector-spill-pressure-source) : String
  "(define (main) : i64 0)
(define (fill
  [a0 : (__tl_dyn-array i64)]
  [a1 : (__tl_dyn-array i64)]
  [a2 : (__tl_dyn-array i64)]
  [a3 : (__tl_dyn-array i64)]
  [a4 : (__tl_dyn-array i64)]
  [a5 : (__tl_dyn-array i64)]
  [a6 : (__tl_dyn-array i64)]
  [a7 : (__tl_dyn-array i64)]
  [a8 : (__tl_dyn-array i64)]
  [a9 : (__tl_dyn-array i64)]
  [a10 : (__tl_dyn-array i64)]
  [a11 : (__tl_dyn-array i64)]
  [a12 : (__tl_dyn-array i64)]
  [a13 : (__tl_dyn-array i64)]
  [a14 : (__tl_dyn-array i64)]
  [a15 : (__tl_dyn-array i64)]
  [out : (__tl_dyn-array i64)]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (+ (array-ref a0 i)
        (+ (array-ref a1 i)
          (+ (array-ref a2 i)
            (+ (array-ref a3 i)
              (+ (array-ref a4 i)
                (+ (array-ref a5 i)
                  (+ (array-ref a6 i)
                    (+ (array-ref a7 i)
                      (+ (array-ref a8 i)
                        (+ (array-ref a9 i)
                          (+ (array-ref a10 i)
                            (+ (array-ref a11 i)
                              (+ (array-ref a12 i)
                                (+ (array-ref a13 i)
                                  (+ (array-ref a14 i)
                                    (array-ref a15 i)))))))))))))))))))")

(define (compiler-backend-vector-spill-pressure-mode-ok?
  [lower-mode : lower.CompilerLowerMode]
  [backend-mode : be_state.CompilerBackendMode]
  [scratch : String]) : bool
  (match (lower.lower-compiler-source-with-mode
    (compiler-backend-vector-spill-pressure-source)
    lower-mode)
    [(Ok program spans lower-owner)
      (let
        [result : bool
          (asm-ok?
            (mir_text.emit-program-target-with-mode
              program
              (be_state.CompilerBackendTarget.Linux)
              backend-mode
              spans
              true)
            (has scratch)
            (lacks
              "vector spills are not implemented"
              "vector register home unavailable"))]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        result)]
    [(Err _) false]))

(define (compiler-backend-vector-spill-pressure-ok?) : bool
  (and
    (compiler-backend-vector-spill-pressure-mode-ok?
      (lower.CompilerLowerMode.Avx2)
      (Avx2)
      "%ymm14")
    (compiler-backend-vector-spill-pressure-mode-ok?
      (lower.CompilerLowerMode.Avx512)
      (Avx512)
      "%zmm14")))

(define (compiler-backend-avx512-masked-if-source) : String
  "(define (main) : i64 0)
(define (fill [xs : (__tl_dyn-array i64)] [out : (__tl_dyn-array i64)] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (if (< (array-ref xs i) 0)
      (set! (array-ref out i) 0)
      (set! (array-ref out i) (+ (array-ref xs i) 1)))))")

(define (compiler-backend-avx512-masked-if-offset-source) : String
  "(define (main) : i64 0)
(define (fill [xs : (__tl_dyn-array i64)] [out : (__tl_dyn-array i64)] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (if (< (array-ref xs (+ i 1)) 0)
      (set! (array-ref out (+ i 1)) 0)
      (set! (array-ref out (+ i 1)) (+ (array-ref xs (+ i 1)) 1)))))")

(define (compiler-backend-avx512-masked-if-index-value-source) : String
  "(define (main) : i64 0)
(define (fill [out : (__tl_dyn-array i64)] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i 6)
      (set! (array-ref out i) i)
      (set! (array-ref out i) (+ i 1)))))")

(define (compiler-backend-avx512-masked-if-index-mod-source) : String
  "(define (main) : i64 0)
(define (fill [out : (__tl_dyn-array i64)] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (if (= (% i 2) 0)
      (set! (array-ref out i) (+ i 10))
      (set! (array-ref out i) (+ i 100)))))")

(define (compiler-backend-avx512-masked-if-value-source) : String
  "(define (main) : i64 0)
(define (fill [xs : (__tl_dyn-array i64)] [out : (__tl_dyn-array i64)] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (if (< (array-ref xs i) 0)
        0
        (+ (array-ref xs i) 1)))))")

(define (compiler-backend-avx512-map-asm-contains?
  [elem : String]
  [move : String]
  [op : String]
  [mask-load : String]) : bool
  (match (lower.lower-compiler-source-with-mode
    (compiler-backend-avx2-map-source elem)
    (lower.CompilerLowerMode.Avx512))
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (match (mir_text.emit-program-target-with-mode
            program
            (be_state.CompilerBackendTarget.Linux)
            (Avx512)
            spans
            true)
            [(Ok asm)
              (and
                (asm-has? asm move)
                (asm-has? asm op)
                (asm-has? asm "%zmm")
                (asm-has? asm "%k")
                (asm-has? asm "tail_mask_")
                (asm-has? asm "}{z}")
                ;; The tail mask is read from a table at the lane count.
                (asm-has? asm "    leaq .L_tl_tail_mask_bytes(%rip), ")
                (asm-has? asm mask-load)
                (asm-lacks? asm "vector/mask IR emission is not implemented"))]
            [(Err _) false])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

(define (compiler-backend-avx512-masked-if-source-ok? [src : String]) : bool
  (match (lower.lower-compiler-source-with-mode
    src
    (lower.CompilerLowerMode.Avx512))
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (match (mir_text.emit-program-target-with-mode
            program
            (be_state.CompilerBackendTarget.Linux)
            (Avx512)
            spans
            true)
            [(Ok asm)
              (and
                (asm-has? asm "    vpcmpq $1,")
                (asm-has? asm "    kandq ")
                (asm-has? asm "    knotb ")
                (asm-has? asm "    vpbroadcastq ")
                (asm-has? asm "}{z}")
                (asm-has? asm "tail_mask_")
                (asm-has? asm "%k")
                (asm-has? asm "    vmovdqu64 ")
                (asm-lacks? asm "vector/mask IR emission is not implemented"))]
            [(Err _) false])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

(define (compiler-backend-avx512-masked-if-index-value-ok?) : bool
  (match (lower.lower-compiler-source-with-mode
    (compiler-backend-avx512-masked-if-index-value-source)
    (lower.CompilerLowerMode.Avx512))
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (match (mir_text.emit-program-target-with-mode
            program
            (be_state.CompilerBackendTarget.Linux)
            (Avx512)
            spans
            true)
            [(Ok asm)
              (and
                (and
                  (asm-has? asm "    vpcmpq $1,")
                  (asm-has? asm "    kandq ")
                  (asm-has? asm "    knotb ")
                  (asm-has? asm "    vpbroadcastq ")
                  (asm-has? asm "tail_mask_")
                  (asm-has? asm "lane_id_")
                  (asm-has? asm "    vpaddq ")
                  (let
                    [needle
                      (str_cat.str-cat
                        "    vmovdqu64 "
                        (be_facts.compiler-backend-avx512-i64-lane-id-label)
                        "(%rip), ")]
                    (asm-has? asm needle)))
                (asm-lacks? asm "vector/mask IR emission is not implemented"))]
            [(Err _) false])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

(define (compiler-backend-avx512-masked-if-index-mod-ok?) : bool
  (match (lower.lower-compiler-source-with-mode
    (compiler-backend-avx512-masked-if-index-mod-source)
    (lower.CompilerLowerMode.Avx512))
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (match (mir_text.emit-program-target-with-mode
            program
            (be_state.CompilerBackendTarget.Linux)
            (Avx512)
            spans
            true)
            [(Ok asm)
              (and
                (and
                  (asm-has? asm "    vpcmpq $0,")
                  (asm-has? asm "    kandq ")
                  (asm-has? asm "    knotb ")
                  (asm-has? asm "    vpbroadcastq ")
                  (asm-has? asm "tail_mask_")
                  (asm-has? asm "lane_id_")
                  (asm-has? asm "    vpandq ")
                  (let
                    [needle
                      (str_cat.str-cat
                        "    vmovdqu64 "
                        (be_facts.compiler-backend-avx512-i64-lane-id-label)
                        "(%rip), ")]
                    (asm-has? asm needle)))
                (asm-lacks? asm "vector/mask IR emission is not implemented"))]
            [(Err _) false])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

(define (compiler-backend-avx512-masked-if-value-ok?) : bool
  (match (lower.lower-compiler-source-with-mode
    (compiler-backend-avx512-masked-if-value-source)
    (lower.CompilerLowerMode.Avx512))
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (match (mir_text.emit-program-target-with-mode
            program
            (be_state.CompilerBackendTarget.Linux)
            (Avx512)
            spans
            true)
            [(Ok asm)
              (and
                (asm-has? asm "    vpcmpq $1,")
                (asm-has? asm "    kandq ")
                (asm-has? asm "    knotb ")
                (asm-has? asm "    vpbroadcastq ")
                (asm-has? asm "    vmovdqu64 %zmm")
                (asm-has? asm "{%k")
                (asm-has? asm "tail_mask_")
                (asm-has? asm "%k")
                (asm-lacks? asm "vector/mask IR emission is not implemented"))]
            [(Err _) false])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

(define (compiler-backend-avx512-masked-if-ok?) : bool
  (and
    (compiler-backend-avx512-masked-if-source-ok?
      (compiler-backend-avx512-masked-if-source))
    (compiler-backend-avx512-masked-if-source-ok?
      (compiler-backend-avx512-masked-if-offset-source))
    (compiler-backend-avx512-masked-if-index-value-ok?)
    (compiler-backend-avx512-masked-if-index-mod-ok?)
    (compiler-backend-avx512-masked-if-value-ok?)
    (compiler-backend-avx512-select-false-home-asm-ok?)))

(define (compiler-backend-avx512-vector-map-ok?) : bool
  (and
    (compiler-backend-avx512-map-asm-contains?
      "i64"
      "    vmovdqu64 "
      "    vpaddq "
      "    vpmovmskb %xmm0, %esi\n    kmovw %esi, %k1\n")
    (compiler-backend-avx512-map-asm-contains?
      "i32"
      "    vmovups "
      "    vpaddd "
      "    vpmovmskb %xmm0, %esi\n    kmovw %esi, %k1\n")
    (compiler-backend-avx512-map-asm-contains?
      "i16"
      "    vmovdqu16 "
      "    vpaddw "
      "    vpcmpub $4, %zmm1, %zmm0, %k1\n")
    (compiler-backend-avx512-map-asm-contains?
      "u16"
      "    vmovdqu16 "
      "    vpaddw "
      "    vpcmpub $4, %zmm1, %zmm0, %k1\n")
    (compiler-backend-avx512-map-asm-contains?
      "f64"
      "    vmovdqu64 "
      "    vaddpd "
      "    vpmovmskb %xmm0, %esi\n    kmovw %esi, %k1\n")
    (compiler-backend-avx512-map-asm-contains?
      "f32"
      "    vmovups "
      "    vaddps "
      "    vpmovmskb %xmm0, %esi\n    kmovw %esi, %k1\n")
    (compiler-backend-avx512-map-asm-contains?
      "i8"
      "    vmovdqu8 "
      "    vpaddb "
      "    vpcmpub $4, %zmm1, %zmm0, %k1\n")
    (compiler-backend-avx512-map-asm-contains?
      "u8"
      "    vmovdqu8 "
      "    vpaddb "
      "    vpcmpub $4, %zmm1, %zmm0, %k1\n")))

(define (compiler-backend-avx512-uniform-map-asm-contains?
  [elem : String]
  [move : String]
  [op : String]
  [broadcast : String]) : bool
  (match (lower.lower-compiler-source-with-mode
    (compiler-backend-uniform-map-source elem)
    (lower.CompilerLowerMode.Avx512))
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (match (mir_text.emit-program-target-with-mode
            program
            (be_state.CompilerBackendTarget.Linux)
            (Avx512)
            spans
            true)
            [(Ok asm)
              (and
                (and
                  (asm-has? asm move)
                  (asm-has? asm op)
                  (asm-has? asm broadcast)
                  (asm-has? asm "%zmm")
                  (asm-has? asm "%k")
                  (asm-has? asm "tail_mask_")
                  (asm-has? asm "}{z}")
                  (asm-lacks? asm "vector/mask IR emission is not implemented"))
                true)]
            [(Err _) false])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

(define (compiler-backend-avx512-uniform-zip-ok?) : bool
  (match (lower.lower-compiler-source-with-mode
    (compiler-backend-uniform-zip-source)
    (lower.CompilerLowerMode.Avx512))
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (match (mir_text.emit-program-target-with-mode
            program
            (be_state.CompilerBackendTarget.Linux)
            (Avx512)
            spans
            true)
            [(Ok asm)
              (and
                (and
                  (asm-has? asm "    vpbroadcastq ")
                  (asm-has? asm "    vpmullq ")
                  (asm-has? asm "    vpaddq ")
                  (asm-has? asm "    vmovdqu64 ")
                  (asm-has? asm "%zmm")
                  (asm-has? asm "%k")
                  (asm-lacks? asm "vector/mask IR emission is not implemented")
                  true)
                true)]
            [(Err _) false])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

(define (compiler-backend-avx512-uniform-vector-map-ok?) : bool
  (and
    (compiler-backend-avx512-uniform-map-asm-contains?
      "i64"
      "    vmovdqu64 "
      "    vpaddq "
      "    vpbroadcastq ")
    (compiler-backend-avx512-uniform-map-asm-contains?
      "i32"
      "    vmovups "
      "    vpaddd "
      "    vpbroadcastd ")
    (compiler-backend-avx512-uniform-map-asm-contains?
      "i16"
      "    vmovdqu16 "
      "    vpaddw "
      "    vpbroadcastw ")
    (compiler-backend-avx512-uniform-map-asm-contains?
      "u16"
      "    vmovdqu16 "
      "    vpaddw "
      "    vpbroadcastw ")
    (compiler-backend-avx512-uniform-map-asm-contains?
      "f64"
      "    vmovdqu64 "
      "    vaddpd "
      "    vbroadcastsd ")
    (compiler-backend-avx512-uniform-map-asm-contains?
      "f32"
      "    vmovups "
      "    vaddps "
      "    vbroadcastss ")
    (compiler-backend-avx512-uniform-map-asm-contains?
      "i8"
      "    vmovdqu8 "
      "    vpaddb "
      "    vpbroadcastb ")
    (compiler-backend-avx512-uniform-map-asm-contains?
      "u8"
      "    vmovdqu8 "
      "    vpaddb "
      "    vpbroadcastb ")
    (compiler-backend-avx512-uniform-zip-ok?)))

(define (compiler-backend-avx2-reduce-asm-contains?
  [src : String]
  [op : String]
  [extract : String]
  [horizontal : String]
  [store : String]) : bool
  (match (lower.lower-compiler-source-with-mode
    src
    (lower.CompilerLowerMode.Avx2))
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (match (mir_text.emit-program-target-with-mode
            program
            (be_state.CompilerBackendTarget.Linux)
            (Avx2)
            spans
            true)
            [(Ok asm)
              (and
                (and
                  (asm-has? asm "    vzeroupper\n")
                  (asm-has? asm extract)
                  (asm-has? asm horizontal)
                  (asm-has? asm op)
                  (asm-has? asm store)
                  (asm-has? asm "%ymm")
                  (asm-has? asm "spmd_reduce_avx2")
                  (asm-has? asm "spmd_reduce_tail"))
                (asm-lacks? asm "vector/mask IR emission is not implemented"))]
            [(Err _) false])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

(define (compiler-backend-bool-reduce-asm-contains?
  [src : String]
  [lower-mode : lower.CompilerLowerMode]
  [backend-mode : be_state.CompilerBackendMode]
  [reduce-op : String]
  [result-op : String]
  [register : String]) : bool
  (match (lower.lower-compiler-source-with-mode src lower-mode)
    [(Ok program spans lower-owner)
      (let
        [result : bool
          (asm-ok?
            (mir_text.emit-program-target-with-mode
              program
              (be_state.CompilerBackendTarget.Linux)
              backend-mode
              spans
              true)
            (has
              "spmd_reduce_avx2_body"
              reduce-op
              result-op
              register
              "spmd_reduce_tail"))]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        result)]
    [(Err _) false]))

(define (compiler-backend-shuffle-asm-function-body
  [src : String]
  [lower-mode : lower.CompilerLowerMode]
  [backend-mode : be_state.CompilerBackendMode]) : String
  (match (lower.lower-compiler-source-with-mode src lower-mode)
    [(Ok program spans lower-owner)
      (let
        [result : String
          (match (mir_text.emit-program-target-with-mode
            program
            (be_state.CompilerBackendTarget.Linux)
            backend-mode
            spans
            true)
            [(Ok asm) (compiler-backend-asm-function-body asm "_tl_f")]
            [(Err _) ""])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        result)]
    [(Err _) ""]))

(define (compiler-backend-identity-shuffle-eliminated?
  [src : String]
  [lower-mode : lower.CompilerLowerMode]
  [backend-mode : be_state.CompilerBackendMode]
  [loop-label : String]) : bool
  (let
    [body : String
      (compiler-backend-shuffle-asm-function-body src lower-mode backend-mode)]
    (and
      (asm-has? body loop-label)
      (asm-lacks? body "vector_shuffle_" "vpermd" "vpermq"))))

(define (compiler-backend-varying-shuffle-vector-check?
  [src : String]
  [lower-mode : lower.CompilerLowerMode]
  [backend-mode : be_state.CompilerBackendMode]
  [opcode : String]
  [compare-op : String]
  [reduce-op : String]
  [extra : String]) : bool
  (let
    [body : String
      (compiler-backend-shuffle-asm-function-body src lower-mode backend-mode)]
    (and
      (asm-has? body opcode)
      (asm-has? body compare-op)
      (asm-has? body reduce-op)
      (asm-has? body extra)
      (asm-has? body "    call tl_oob_abort\n    ud2\n")
      ;; Both the guard and the abort's jump into the cold part.
      (asm-has? body "    jne .Lf2_foreach_avx2_body.1.cold\n")
      (asm-lacks? body "_skip_")
      (> (string.string-length body) 0))))

(define (compiler-backend-vector-shuffle-ok?) : bool
  (and
    (compiler-backend-identity-shuffle-eliminated?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i64)] [out : (__tl_dyn-array i64)] [n : i64]) : unit (foreach ([i : i64 0 n]) (set! (array-ref out i) (spmd-shuffle (array-ref xs i) (program-index)))))"
      (lower.CompilerLowerMode.Avx2)
      (Avx2)
      "foreach_avx2_body")
    (compiler-backend-identity-shuffle-eliminated?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i32)] [out : (__tl_dyn-array i32)] [n : i64]) : unit (foreach ([i : i64 0 n]) (set! (array-ref out i) (spmd-shuffle (array-ref xs i) (program-index)))))"
      (lower.CompilerLowerMode.Avx2)
      (Avx2)
      "foreach_avx2_body")
    (compiler-backend-identity-shuffle-eliminated?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array f64)] [out : (__tl_dyn-array f64)] [n : i64]) : unit (foreach ([i : i64 0 n]) (set! (array-ref out i) (spmd-shuffle (array-ref xs i) (program-index)))))"
      (lower.CompilerLowerMode.Avx512)
      (Avx512)
      "foreach_avx2_body")
    (compiler-backend-identity-shuffle-eliminated?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array f32)] [out : (__tl_dyn-array f32)] [n : i64]) : unit (foreach ([i : i64 0 n]) (set! (array-ref out i) (spmd-shuffle (array-ref xs i) (program-index)))))"
      (lower.CompilerLowerMode.Avx512)
      (Avx512)
      "foreach_avx2_body")
    (compiler-backend-varying-shuffle-vector-check?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i64)] [selectors : (__tl_dyn-array i64)] [out : (__tl_dyn-array i64)] [n : i64]) : unit (foreach ([i : i64 0 n]) (set! (array-ref out i) (spmd-shuffle (array-ref xs i) (array-ref selectors i)))))"
      (lower.CompilerLowerMode.Avx2)
      (Avx2)
      "    vpermd "
      "    vpsubq "
      "    vpmovmskb "
      "    testl $-2139062144, ")
    (compiler-backend-varying-shuffle-vector-check?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i32)] [selectors : (__tl_dyn-array i64)] [out : (__tl_dyn-array i32)] [n : i64]) : unit (foreach ([i : i64 0 n]) (set! (array-ref out i) (spmd-shuffle (array-ref xs i) (array-ref selectors i)))))"
      (lower.CompilerLowerMode.Avx2)
      (Avx2)
      "    vpermd "
      "    vpsubq "
      "    vpmovmskb "
      "    testl $-2139062144, ")
    (compiler-backend-varying-shuffle-vector-check?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array f64)] [selectors : (__tl_dyn-array i64)] [out : (__tl_dyn-array f64)] [n : i64]) : unit (foreach ([i : i64 0 n]) (set! (array-ref out i) (spmd-shuffle (array-ref xs i) (array-ref selectors i)))))"
      (lower.CompilerLowerMode.Avx512)
      (Avx512)
      "    vpermq "
      "    vpcmpuq $6, "
      "    kortestb "
      "%zmm")
    (compiler-backend-varying-shuffle-vector-check?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array f32)] [selectors : (__tl_dyn-array i64)] [out : (__tl_dyn-array f32)] [n : i64]) : unit (foreach ([i : i64 0 n]) (set! (array-ref out i) (spmd-shuffle (array-ref xs i) (array-ref selectors i)))))"
      (lower.CompilerLowerMode.Avx512)
      (Avx512)
      "    vpermd "
      "    vpcmpuq $6, "
      "    kortestb "
      "%zmm")))

(define (compiler-backend-avx2-vector-reduce-ok?) : bool
  (and
    (compiler-backend-avx2-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i64)] [n : i64]) : i64 (spmd-reduce sum ([i : i64 0 n]) 0 (array-ref xs i)))"
      "    vpaddq "
      "    vextracti128 $1, "
      "    vpsrldq $8, "
      "    vmovq %xmm1, ")
    (compiler-backend-avx2-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i32)] [n : i64]) : i32 (spmd-reduce sum ([i : i64 0 n]) (cast 0 : i32) (array-ref xs i)))"
      "    vpaddd "
      "    vextracti128 $1, "
      "    vpsrldq $8, "
      "    vmovd %xmm0, %")
    (compiler-backend-avx2-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i32)] [n : i64] [seed : i32]) : i32 (spmd-reduce min ([i : i64 0 n]) seed (array-ref xs i)))"
      "    vpminsd "
      "    vextracti128 $1, "
      "    vpsrldq $8, "
      "    vmovd %xmm0, %")
    (compiler-backend-avx2-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i32)] [n : i64] [seed : i32]) : i32 (spmd-reduce max ([i : i64 0 n]) seed (array-ref xs i)))"
      "    vpmaxsd "
      "    vextracti128 $1, "
      "    vpsrldq $8, "
      "    vmovd %xmm0, %")
    (compiler-backend-avx2-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array f64)] [n : i64]) : f64 (spmd-reduce sum ([i : i64 0 n]) 0.0 (array-ref xs i)))"
      "    vaddpd "
      "    vextracti128 $1, "
      "    vpsrldq $8, "
      "    vaddsd %xmm3, %xmm2, %xmm2\n")
    (compiler-backend-avx2-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array f32)] [n : i64]) : f32 (spmd-reduce sum ([i : i64 0 n]) (cast 0.0 : f32) (array-ref xs i)))"
      "    vaddps "
      "    vextracti128 $1, "
      "    vpsrldq $4, "
      "    vaddss %xmm3, %xmm2, %xmm2\n")
    (compiler-backend-avx2-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i64)] [n : i64] [seed : i64]) : i64 (spmd-reduce min ([i : i64 0 n]) seed (array-ref xs i)))"
      "    vpcmpgtq "
      "    vextracti128 $1, "
      "    vpblendvb "
      "    vmovq %xmm1, ")
    (compiler-backend-avx2-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i64)] [n : i64] [seed : i64]) : i64 (spmd-reduce max ([i : i64 0 n]) seed (array-ref xs i)))"
      "    vpcmpgtq "
      "    vextracti128 $1, "
      "    vpblendvb "
      "    vmovq %xmm1, ")
    (compiler-backend-bool-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array bool)] [n : i64]) : bool (spmd-reduce all ([i : i64 0 n]) true (array-ref xs i)))"
      (lower.CompilerLowerMode.Avx2)
      (Avx2)
      "    vpmovmskb "
      "    sete %al\n"
      "%ymm")
    (compiler-backend-bool-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array bool)] [n : i64]) : bool (spmd-reduce any ([i : i64 0 n]) false (array-ref xs i)))"
      (lower.CompilerLowerMode.Avx2)
      (Avx2)
      "    vpmovmskb "
      "    setne %al\n"
      "%ymm")))

(define (compiler-backend-avx512-reduce-asm-contains?
  [src : String]
  [op : String]
  [extract : String]
  [horizontal : String]
  [store : String]) : bool
  (match (lower.lower-compiler-source-with-mode
    src
    (lower.CompilerLowerMode.Avx512))
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (match (mir_text.emit-program-target-with-mode
            program
            (be_state.CompilerBackendTarget.Linux)
            (Avx512)
            spans
            true)
            [(Ok asm)
              (and
                (and
                  (asm-has? asm extract)
                  (asm-has? asm horizontal)
                  (asm-has? asm op)
                  (asm-has? asm store)
                  (asm-has? asm "%zmm")
                  (asm-has? asm "%ymm")
                  (asm-has? asm "spmd_reduce_avx2")
                  true)
                (asm-lacks? asm "vector/mask IR emission is not implemented"))]
            [(Err _) false])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

(define (compiler-backend-avx512-vector-reduce-i64-minmax-ok?) : bool
  (and
    (compiler-backend-avx512-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i64)] [n : i64] [seed : i64]) : i64 (spmd-reduce min ([i : i64 0 n]) seed (array-ref xs i)))"
      "    vpminsq "
      "    vextracti64x4 $1, "
      "    vpsrldq $8, "
      "    vmovq %xmm0, ")
    (compiler-backend-avx512-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i64)] [n : i64] [seed : i64]) : i64 (spmd-reduce max ([i : i64 0 n]) seed (array-ref xs i)))"
      "    vpmaxsq "
      "    vextracti64x4 $1, "
      "    vpsrldq $8, "
      "    vmovq %xmm0, ")))

(define (compiler-backend-avx512-vector-reduce-ok?) : bool
  (and
    (compiler-backend-avx512-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i64)] [n : i64]) : i64 (spmd-reduce sum ([i : i64 0 n]) 0 (array-ref xs i)))"
      "    vpaddq "
      "    vextracti64x4 $1, "
      "    vpsrldq $8, "
      "    vmovq %xmm0, ")
    (compiler-backend-avx512-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i32)] [n : i64]) : i32 (spmd-reduce sum ([i : i64 0 n]) (cast 0 : i32) (array-ref xs i)))"
      "    vpaddd "
      "    vextracti64x4 $1, "
      "    vpsrldq $8, "
      "    vmovd %xmm1, %")
    (compiler-backend-avx512-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i32)] [n : i64] [seed : i32]) : i32 (spmd-reduce min ([i : i64 0 n]) seed (array-ref xs i)))"
      "    vpminsd "
      "    vextracti64x4 $1, "
      "    vpsrldq $8, "
      "    vmovd %xmm1, %")
    (compiler-backend-avx512-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array i32)] [n : i64] [seed : i32]) : i32 (spmd-reduce max ([i : i64 0 n]) seed (array-ref xs i)))"
      "    vpmaxsd "
      "    vextracti64x4 $1, "
      "    vpsrldq $8, "
      "    vmovd %xmm1, %")
    (compiler-backend-avx512-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array f64)] [n : i64]) : f64 (spmd-reduce sum ([i : i64 0 n]) 0.0 (array-ref xs i)))"
      "    vaddpd "
      "    vextracti64x4 $1, "
      "    vpsrldq $8, "
      "    vaddsd %xmm3, %xmm2, %xmm2\n")
    (compiler-backend-avx512-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array f32)] [n : i64]) : f32 (spmd-reduce sum ([i : i64 0 n]) (cast 0.0 : f32) (array-ref xs i)))"
      "    vaddps "
      "    vextracti64x4 $1, "
      "    vpsrldq $4, "
      "    vaddss %xmm3, %xmm2, %xmm2\n")
    (compiler-backend-avx512-vector-reduce-i64-minmax-ok?)))

(define (compiler-backend-avx512-bool-vector-reduce-ok?) : bool
  (and
    (compiler-backend-bool-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array bool)] [n : i64]) : bool (spmd-reduce all ([i : i64 0 n]) true (array-ref xs i)))"
      (lower.CompilerLowerMode.Avx512)
      (Avx512)
      "    kortestq "
      "    setb %al\n"
      "%k")
    (compiler-backend-bool-reduce-asm-contains?
      "(define (main) : i64 0)
(define (f [xs : (__tl_dyn-array bool)] [n : i64]) : bool (spmd-reduce any ([i : i64 0 n]) false (array-ref xs i)))"
      (lower.CompilerLowerMode.Avx512)
      (Avx512)
      "    kortestq "
      "    setne %al\n"
      "%k")))

(define (compiler-backend-vector-home-program [func : ir.CompilerIrFunction]) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (compiler-backend-test-main-function)
      (ir.compiler-ir-function-seq-prepend
        func
        (ir.compiler-ir-function-seq-empty)))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-test-spmd-private-program
  [name : String]
  [vars : i64]
  [body : String]) : ir.CompilerIrProgram
  ;; An SPMD helper as lowering makes it: its private convention, which has no
  ;; form in IR text, takes the active mask and one varying i64.
  (let
    [symbol (irt.ir-text-symbol name)]
    [slots (__tl_make-array ir.CompilerIrSpmdPrivateParam 2)]
    (set! (array-ref slots 0) (Param 0 (ActiveMask) (Bool)))
    (set! (array-ref slots 1) (Param 1 (Source 0 (Varying) (I64)) (I64)))
    (Program
      (compiler-backend-test-global-seq-single "spmd_sink" (I64) (I64 0))
      (ir.compiler-ir-function-seq1
        (Function
          symbol
          (irt.params
            "__tl_spmd_active_mask_avx2=%0:bool, __tl_spmd_varying_arg_avx2_0=%1:i64")
          (Unit)
          vars
          (irt.blocks body)
          (ir.compiler-ir-function-abi-private
            (ir.CompilerIrSpmdPrivateAbi
              (ir.CompilerIrSpmdPrivateAbiSchema.V1)
              symbol
              (ir.CompilerIrSpmdBackend.Avx2)
              4
              (ir.CompilerIrSpmdPrivateParamSeq slots 2)
              (ir.CompilerIrSpmdPrivateIndex.None)
              (ir.CompilerIrSpmdPrivateResult.Unit)))
          false))
      (ir.compiler-ir-extern-seq-empty)
      (ir.CompilerIrReturnStorageAuthority.None))))

(define (compiler-backend-empty-private-param-homes-ok?
  [target : be_state.CompilerBackendTarget]
  [debug? : bool]) : bool
  (let
    [result : be_state.ResultCompilerBackend
      (mir_text.emit-program-target-with-mode
        (compiler-backend-test-spmd-private-program
          "__tl_spmd_ret_varying_empty_private"
          2
          "entry:
             return")
        target
        (Avx2)
        (ir.compiler-source-spans-empty-with-debug debug?)
        false)]
    (match result
      [(Ok asm)
        ;; An unused parameter gets no home: nothing is stored on entry and
        ;; there is no frame a store could leave.
        (and
          (asm-has?
            asm
            "_tl___tl_spmd_ret_varying_empty_private:\n"
            ".Lf0_entry:\n    vzeroupper\n")
          (asm-lacks? asm "    vmovdq" "    subq $")
          (=
            (asm-has? asm "    .cfi_def_cfa_register %rbp\n")
            (and
              debug?
              (match target
                [(Linux) true]
                [(Windows) false]))))]
      [(Err _) false])))

(test
  backend-windows-inline-memory-codeview-range
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [name : ir.CompilerIrSymbolId
      (ir.compiler-ir-symbol-typed-id
        (ir.compiler-ir-test-symbol "stdlib.runtime/atomic-i64-load-ptr"))]
    [spans : ir.CompilerSourceSpans
      (ir.compiler-source-spans-insert-located
        (ir.compiler-source-spans-empty-with-debug true)
        name
        (ci.intern "stdlib/runtime.tl")
        (compiler-backend-test-span 119 3))]
    [result : be_state.ResultCompilerBackend
      (mir_text.emit-program-target-with-mode
        (irt.program
          "typelisp-ir v1
function @stdlib.runtime/atomic-i64-load-ptr(ptr=%0:(Ptr i64)) -> i64 vars 1 {
entry:
  return 0
}")
        (Windows)
        (Scalar)
        spans
        false)]
    (match result
      [(Ok asm)
        (unless
          (asm-has?
            asm
            ".globl tl_atomic_i64_load_ptr\ntl_atomic_i64_load_ptr:\n    .cv_loc 0 1 119 3\n    movq (%rcx), %rax\n    ret\n.Lmir_fn_end_0:\n.pushsection .debug$S,\"dr\"\n.cv_linetable 0, tl_atomic_i64_load_ptr, .Lmir_fn_end_0\n.popsection\n")
          (io.panic
            "CodeView line table must cover the inline memory helper body"))]
      [(Err _) (io.panic "failed to emit the inline memory helper fixture")])))

(define (compiler-backend-debug-private-param-provenance-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (let
    [_initialize : unit (cbi.compiler-builtin-initialize-for-parse!)]
    [name : ir.CompilerIrSymbolId
      (ir.compiler-ir-symbol-typed-id
        (ir.compiler-ir-test-symbol "__tl_spmd_ret_varying_debug_private"))]
    [path : i64 (ci.intern "debug_private.tl")]
    ;; Instruction locations must follow their destination IDs through remapping.
    [spans : ir.CompilerSourceSpans
      (ir.compiler-source-spans-insert-instr-located
        (ir.compiler-source-spans-insert-instr-located
          (ir.compiler-source-spans-insert-located
            (ir.compiler-source-spans-empty-with-debug true)
            name
            path
            (compiler-backend-test-span 11 1))
          name
          (& (irt.instr "%2 = add 1, 2 : i64"))
          path
          (compiler-backend-test-span 37 3))
        name
        (& (irt.instr "%3 = add %2, 4 : i64"))
        path
        (compiler-backend-test-span 53 5))]
    [result : be_state.ResultCompilerBackend
      (mir_text.emit-program-target-with-mode
        (compiler-backend-test-spmd-private-program
          "__tl_spmd_ret_varying_debug_private"
          4
          "entry:
             %2 = add 1, 2 : i64
             %3 = add %2, 4 : i64
             store @spmd_sink, %3 : i64
             return")
        target
        (Avx2)
        spans
        false)]
    (match result
      [(Ok asm)
        (match target
          [(Linux) (asm-has? asm "    .loc 1 37 3\n" "    .loc 1 53 5\n")]
          [(Windows)
            (asm-has? asm "    .cv_loc 0 1 37 3\n" "    .cv_loc 0 1 53 5\n")])]
      [(Err _) false])))

(define (compiler-backend-private-param-homes-and-provenance-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (and
    ;; Run provenance first so the fixture also covers fresh-process setup.
    (compiler-backend-debug-private-param-provenance-ok? target)
    (compiler-backend-empty-private-param-homes-ok? target false)
    (compiler-backend-empty-private-param-homes-ok? target true)))

(test
  backend-empty-private-body-keeps-entry-stores-inside-frame
  (unless
    (and
      (compiler-backend-private-param-homes-and-provenance-ok?
        (be_state.CompilerBackendTarget.Linux))
      (compiler-backend-private-param-homes-and-provenance-ok?
        (be_state.CompilerBackendTarget.Windows)))
    (io.panic "prologue-only AVX2 parameter stores escaped their frame")))

(define (compiler-backend-debug-caller-provenance-ok?
  [target : be_state.CompilerBackendTarget]
  [mode : be_state.CompilerBackendMode]) : bool
  (let
    [_initialize : unit (cbi.compiler-builtin-initialize-for-parse!)]
    [name : ir.CompilerIrSymbolId
      (ir.compiler-ir-symbol-typed-id
        (ir.compiler-ir-test-symbol "debug_caller"))]
    [other : ir.CompilerIrSymbolId
      (ir.compiler-ir-symbol-typed-id
        (ir.compiler-ir-test-symbol "debug_other"))]
    [path : i64 (ci.intern "debug_caller.tl")]
    [first : ir.CompilerIrInstr (irt.instr "%0 = add 1, 2 : i64")]
    [second : ir.CompilerIrInstr (irt.instr "%1 = add 3, 4 : i64")]
    [bounds : ir.CompilerIrInstr
      (irt.instr "bounds_check %0, 10 message \"debug_ok\"")]
    [spans : ir.CompilerSourceSpans
      (ir.compiler-source-spans-insert-instr-located
        (ir.compiler-source-spans-insert-instr-located
          (ir.compiler-source-spans-insert-instr-located
            (ir.compiler-source-spans-insert-instr-located
              (ir.compiler-source-spans-empty-with-debug true)
              name
              (& first)
              path
              (compiler-backend-test-span 17 1))
            other
            (& first)
            path
            (compiler-backend-test-span 71 7))
          name
          (& second)
          path
          (compiler-backend-test-span 53 5))
        name
        (& first)
        path
        (compiler-backend-test-span 37 3))]
    ;; Interleaved functions and a duplicate key must keep newest-entry wins.
    [located : ir.CompilerSourceSpans
      (ir.compiler-source-spans-insert-instr-located
        spans
        name
        (& bounds)
        path
        (compiler-backend-test-span 61 6))]
    ;; Bounds keys remain unchanged while value keys follow coloring.
    [result : be_state.ResultCompilerBackend
      (mir_text.emit-program-target-with-mode
        (irt.program
          "typelisp-ir v1
function @debug_caller() -> i64 vars 2 {
entry:
  %0 = add 1, 2 : i64
  %1 = add 3, 4 : i64
  bounds_check %0, 10 message \"debug_ok\"
  return %1
}
function @debug_other() -> i64 vars 1 {
entry:
  %0 = add 1, 2 : i64
  return %0
}")
        target
        mode
        located
        false)]
    (match result
      [(Ok asm)
        (match target
          [(Linux)
            (and
              (asm-has?
                asm
                "    .loc 1 37 3\n"
                "    .loc 1 53 5\n"
                "    .loc 1 61 6\n"
                "    .loc 1 71 7\n")
              (asm-lacks? asm "    .loc 1 17 1\n"))]
          [(Windows)
            (and
              (asm-has?
                asm
                "    .cv_loc 0 1 37 3\n"
                "    .cv_loc 0 1 53 5\n"
                "    .cv_loc 0 1 61 6\n"
                "    .cv_loc 1 1 71 7\n")
              (asm-lacks? asm "    .cv_loc 0 1 17 1\n"))])]
      [(Err _) false])))

(define (compiler-backend-debug-caller-provenance-targets-ok?) : bool
  (and
    (compiler-backend-debug-caller-provenance-ok?
      be_state.CompilerBackendTarget.Linux
      (Avx2))
    (compiler-backend-debug-caller-provenance-ok?
      be_state.CompilerBackendTarget.Windows
      (Avx2))
    (compiler-backend-debug-caller-provenance-ok?
      be_state.CompilerBackendTarget.Linux
      (Avx512))
    (compiler-backend-debug-caller-provenance-ok?
      be_state.CompilerBackendTarget.Windows
      (Avx512))))

(test
  backend-debug-simd-caller-provenance
  (unless
    (compiler-backend-debug-caller-provenance-targets-ok?)
    (io.panic
      "debug SIMD caller locations lost function ownership or remapping")))

(define (compiler-backend-vector-call-lifetime-function) : ir.CompilerIrFunction
  (Function
    (ci.intern "vector_call_lifetime")
    (ir.compiler-ir-param-seq-empty)
    (Unit)
    3
    (ir.compiler-ir-blocks
      (ir.CompilerIrBlock.Block
        (ir.compiler-ir-label "entry")
        (compiler-backend-test-instr-seq-prepend
          (irt.instr "%0 = vector_load 0, 0 lanes 4 : i64")
          (compiler-backend-test-instr-seq-prepend
            (ir.ir-call 1 (ci.intern "side_effect") (Nil) (Unit))
            (compiler-backend-test-instr-seq-prepend
              (ir.ir-instr-vector-bin-op 2 (Add) (Var 0) (Var 0) 4 (I64))
              (irt.instrs "return"))))))
    Ordinary
    false))

(define (compiler-backend-avx2-vector-homes-ok?) : bool
  (asm-ok?
    (mir_text.emit-program-target-with-mode
      (compiler-backend-vector-home-program
        (reg_tests.compiler-reg-vector-home-function))
      (be_state.CompilerBackendTarget.Linux)
      (Avx2)
      (ir.compiler-source-spans-empty)
      true)
    (has
      "    vmovdqu "
      "    vpaddq (%rax), %ymm6, %ymm7\n"
      "    vpaddq %ymm7, %ymm6, %ymm6\n")
    (lacks "register home unavailable")))

(define (compiler-backend-avx512-select-false-home-asm-ok?) : bool
  (asm-ok?
    (mir_text.emit-program-target-with-mode
      (compiler-backend-vector-home-program
        (reg_tests.compiler-reg-vector-select-false-home-function))
      (be_state.CompilerBackendTarget.Linux)
      (Avx512)
      (ir.compiler-source-spans-empty)
      true)
    (has "    vmovdqu64 %zmm8, %zmm7{%k1}\n")
    (lacks "    vmovdqu64 %zmm7, %zmm7\n" "register home unavailable")))

(define (compiler-backend-avx512-mask-homes-ok?) : bool
  (asm-ok?
    (mir_text.emit-program-target-with-mode
      (compiler-backend-vector-home-program
        (reg_tests.compiler-reg-mask-home-function))
      (be_state.CompilerBackendTarget.Linux)
      (Avx512)
      (ir.compiler-source-spans-empty)
      true)
    (has "    kandq %k2, %k1, %k1\n    knotb %k1, %k1\n")
    (lacks "register home unavailable")))

(define (compiler-backend-avx512-mask-spill-sums) : ir.CompilerIrInstrSeq
  (irt.instrs
    "%14 = add %7, %8 : i64
     %15 = add %14, %9 : i64
     %16 = add %15, %10 : i64
     %17 = add %16, %11 : i64
     %18 = add %17, %12 : i64
     %19 = add %18, %13 : i64
     return %19"))

(define (compiler-backend-avx512-mask-spill-reduces
  [i : i64]
  [rest : ir.CompilerIrInstrSeq]) : ir.CompilerIrInstrSeq
  (if (> i 6)
    rest
    (compiler-backend-test-instr-seq-prepend
      (MaskReduce (+ 7 i) (Any) (Var i) 8)
      (compiler-backend-avx512-mask-spill-reduces (+ i 1) rest))))

(define (compiler-backend-avx512-mask-spill-tails
  [i : i64]
  [rest : ir.CompilerIrInstrSeq]) : ir.CompilerIrInstrSeq
  (if (> i 6)
    rest
    (compiler-backend-test-instr-seq-prepend
      (TailMask i (I64 i) (I64 8) 8)
      (compiler-backend-avx512-mask-spill-tails (+ i 1) rest))))

(define (compiler-backend-avx512-mask-spill-function) : ir.CompilerIrFunction
  (Function
    (ci.intern "mask_spill")
    (ir.compiler-ir-param-seq-empty)
    (I64)
    20
    (ir.compiler-ir-blocks
      (ir.CompilerIrBlock.Block
        (ir.compiler-ir-label "entry")
        (compiler-backend-avx512-mask-spill-tails
          0
          (compiler-backend-avx512-mask-spill-reduces
            0
            (compiler-backend-avx512-mask-spill-sums)))))
    Ordinary
    false))

(define (compiler-backend-maybe-location-mask-stack?
  [location : regalloc.CompilerRegMaybeLocation]) : bool
  (match location
    [(Some found)
      (match found
        [(Spill _) true]
        [_ false])]
    [(No) true]))

(define (compiler-backend-avx512-mask-spill-assignment?
  [assignments : regalloc.CompilerRegAssignmentTable]) : bool
  (for [var (iterator.range 0 (+ 6 1))]
    (when
      (compiler-backend-maybe-location-mask-stack?
        (regalloc.compiler-reg-assignment-lookup assignments var))
      (return true))
    unit)
  false)

(define (compiler-backend-avx512-mask-spill-plan-ok?) : bool
  (match (reg_tests.compiler-reg-plan-function
    (compiler-backend-avx512-mask-spill-function))
    [(Plan assignments _ _ _ _ _)
      (compiler-backend-avx512-mask-spill-assignment? assignments)]))

(define (compiler-backend-avx512-mask-spill-compile-ok?) : bool
  (match (mir_text.emit-program-target-with-mode
    (compiler-backend-vector-home-program
      (compiler-backend-avx512-mask-spill-function))
    (be_state.CompilerBackendTarget.Linux)
    (Avx512)
    (ir.compiler-source-spans-empty)
    true)
    [(Ok asm)
      (and
        (compiler-backend-avx512-mask-spill-plan-ok?)
        (asm-has? asm "kmovw")
        (asm-lacks? asm "mask spills are not implemented"))]
    [(Err _) false]))

(define (compiler-backend-avx512-mask-spill-ok?) : bool
  (and
    (compiler-backend-avx512-mask-spill-plan-ok?)
    (compiler-backend-avx512-mask-spill-compile-ok?)))

(define (compiler-backend-vector-call-lifetime-spill-ok?) : bool
  (asm-ok?
    (mir_text.emit-program-target-with-mode
      (compiler-backend-vector-home-program
        (compiler-backend-vector-call-lifetime-function))
      (be_state.CompilerBackendTarget.Linux)
      (Avx2)
      (ir.compiler-source-spans-empty)
      true)
    (has
      "    vzeroupper\n    call _tl_side_effect\n"
      "    vmovdqu %ymm14, 0(%rsp)\n"
      "    vmovdqu 0(%rsp), %ymm14\n"
      "    vpaddq 0(%rsp), %ymm14, %ymm6\n")))

(define (compiler-backend-colored-vector-extent-case?
  [lanes : i64]
  [target : be_state.CompilerBackendTarget]) : bool
  (let
    [body : text_buf.TextBuf
      (text_buf.append
        (text_buf.empty)
        "function @colored_vector_extent() -> f64 vars 10 {\nentry:\n")]
    ;; Nine independent full-width values remain live across an ordinary
    ;; call. Their final homes exceed the raw ten-variable ID domain.
    (for [index (iterator.range 0 9)]
      (set!
        body
        (text_buf.append
          body
          (str_cat.str-cat
            "%"
            (string.int->string index)
            " = vector_load 0, "
            (string.int->string index)
            " lanes "
            (string.int->string lanes)
            " : i64\n"))))
    (set! body (text_buf.append body "%9 = call side_effect() : f64\n"))
    (for [index (iterator.range 0 9)]
      (set!
        body
        (text_buf.append
          body
          (str_cat.str-cat
            "vector_store 0, "
            (string.int->string index)
            ", %"
            (string.int->string index)
            " lanes "
            (string.int->string lanes)
            " : i64\n"))))
    (set! body (text_buf.append body "return %9\n}"))
    (match (mir_text.emit-program-target-with-mode
      (compiler-backend-vector-home-program (irt.func (text_buf.render body)))
      target
      (if (= lanes 4)
        (Avx2)
        (Avx512))
      (ir.compiler-source-spans-empty)
      false)
      [(Ok asm)
        (and
          (asm-has? asm "    call _tl_side_effect\n")
          (>=
            (test_support.compiler-backend-string-count
              asm
              (if (= lanes 4)
                "vmovdqu "
                "vmovdqu64 "))
            18)
          (asm-lacks? asm "register home unavailable"))]
      [(Err _) false])))

(define (compiler-backend-colored-vector-extent-ok?) : bool
  (and
    (compiler-backend-colored-vector-extent-case?
      4
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-colored-vector-extent-case?
      8
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-colored-vector-extent-case?
      4
      (be_state.CompilerBackendTarget.Windows))
    (compiler-backend-colored-vector-extent-case?
      8
      (be_state.CompilerBackendTarget.Windows))))

(test
  backend-colored-vector-id-extent
  (unless
    (compiler-backend-colored-vector-extent-ok?)
    (io.panic "wide homes beyond the raw ID count lost final emission facts")))

(define (compiler-backend-vector-load-binop-fold-function
  [name : String]
  [op : ir.CompilerIrBinOp]
  [load-on-lhs : bool]) : ir.CompilerIrFunction
  (let
    [lhs : ir.CompilerIrValue
      (if load-on-lhs
        (Var 1)
        (Var 0))]
    [rhs : ir.CompilerIrValue
      (if load-on-lhs
        (Var 0)
        (Var 1))]
    (Function
      (ci.intern name)
      (ir.compiler-ir-param-seq-empty)
      (Unit)
      3
      (ir.compiler-ir-blocks
        (ir.CompilerIrBlock.Block
          (ir.compiler-ir-label "entry")
          (compiler-backend-test-instr-seq-prepend
            (irt.instr "%0 = splat 7 lanes 4 : i64")
            (compiler-backend-test-instr-seq-prepend
              (irt.instr "%1 = vector_load 0, 0 lanes 4 : i64")
              (compiler-backend-test-instr-seq-prepend
                (ir.ir-instr-vector-bin-op 2 op lhs rhs 4 (I64))
                (irt.instrs "return"))))))
      Ordinary
      false)))

(define (compiler-backend-vector-load-binop-fold-program
  [op : ir.CompilerIrBinOp]
  [load-on-lhs : bool]) : ir.CompilerIrProgram
  (compiler-backend-vector-home-program
    (compiler-backend-vector-load-binop-fold-function
      "vector_load_binop_fold"
      op
      load-on-lhs)))

(define (compiler-backend-vector-load-binop-folds?
  [op : ir.CompilerIrBinOp]
  [load-on-lhs : bool]
  [mnemonic : String]) : bool
  (match (mir_text.emit-program-target-with-mode
    (compiler-backend-vector-load-binop-fold-program op load-on-lhs)
    (be_state.CompilerBackendTarget.Linux)
    (Avx2)
    (ir.compiler-source-spans-empty)
    true)
    [(Ok asm)
      (and
        (let
          [needle (str_cat.str-cat "    " mnemonic " (%rax), ")]
          (asm-has? asm needle))
        (asm-lacks? asm "    vmovdqu (%rax), "))]
    [(Err _) false]))

(define (compiler-backend-vector-load-binop-does-not-fold?
  [op : ir.CompilerIrBinOp]
  [load-on-lhs : bool]
  [mnemonic : String]) : bool
  (match (mir_text.emit-program-target-with-mode
    (compiler-backend-vector-load-binop-fold-program op load-on-lhs)
    (be_state.CompilerBackendTarget.Linux)
    (Avx2)
    (ir.compiler-source-spans-empty)
    true)
    [(Ok asm)
      (and
        (asm-has? asm "    vmovdqu (%rax), ")
        (not
          (let
            [needle (str_cat.str-cat "    " mnemonic " (%rax), ")]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-vector-load-binop-folding-ok?) : bool
  (and
    (compiler-backend-vector-load-binop-folds? (Add) true "vpaddq")
    (compiler-backend-vector-load-binop-folds? (Sub) false "vpsubq")
    (compiler-backend-vector-load-binop-does-not-fold? (Sub) true "vpsubq")))

(define (compiler-backend-avx2-data-pointer-cse-source) : String
  "(define (fill [a : (__tl_dyn-array i64)] [out : (__tl_dyn-array i64)] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (+ (array-ref a i) (array-ref a i)))))")

(define (compiler-backend-avx2-loop-body [body : (& body str)]) : String
  (let
    [start : i64
      (backend.compiler-backend-string-find-from body "foreach_avx2_body" 0)]
    (if (< start 0)
      ""
      (let
        [tail : i64
          (backend.compiler-backend-string-find-from body "foreach_tail" start)]
        (if (< tail 0)
          (string.substring body start (- (string.string-length body) start))
          (string.substring body start (- tail start)))))))

;; The optimizer drops functions a `main` cannot reach, so this mainless
;; kernel emits as library code (#7071).
(define (compiler-backend-avx2-data-pointer-cse-ok?) : bool
  (match (lower.lower-compiler-source-with-mode
    (compiler-backend-avx2-data-pointer-cse-source)
    (lower.CompilerLowerMode.Avx2))
    [(Ok program spans lower-owner)
      (let
        [ok : bool
          (match (opt.optimize-program-with-spans-and-level
            (& program)
            spans
            (opt.compiler-optimize-default-level))
            [(Program optimized optimized-spans)
              (match (mir_text.emit-program-target-with-mode
                optimized
                (be_state.CompilerBackendTarget.Linux)
                (Avx2)
                optimized-spans
                false)
                [(Ok asm)
                  (let
                    [body : String
                      (compiler-backend-asm-function-body asm "_tl_fill")]
                    [loop : String (compiler-backend-avx2-loop-body body)]
                    (and
                      (and
                        (=
                          (test_support.compiler-backend-string-count
                            loop
                            "    movq 0(")
                          0)
                        (=
                          (test_support.compiler-backend-string-count
                            loop
                            "    movq (%")
                          0)
                        (=
                          (test_support.compiler-backend-string-count
                            loop
                            "    vmovdqu (")
                          1)
                        (=
                          (test_support.compiler-backend-string-count
                            loop
                            "    vpaddq (")
                          0)
                        (=
                          (test_support.compiler-backend-string-count
                            loop
                            "    vmovdqu %ymm6")
                          1)
                        (asm-has? body "foreach_avx2_body")
                        (asm-has? body "foreach_tail")
                        (=
                          (test_support.compiler-backend-string-count
                            loop
                            "    vpaddq %ymm6, %ymm6, %ymm6")
                          1))
                      (asm-lacks?
                        loop
                        "vector/mask IR emission is not implemented")))]
                [(Err _) false])])]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        ok)]
    [(Err _) false]))

(define (compiler-backend-simd-vector-ok?) : bool
  (and
    (compiler-backend-avx2-vector-map-ok?)
    (compiler-backend-avx512-vector-map-ok?)
    (compiler-backend-lane-id-rodata-ok?)
    (compiler-backend-avx2-uniform-vector-map-ok?)
    (compiler-backend-avx512-uniform-vector-map-ok?)
    (compiler-backend-avx512-masked-if-ok?)
    (compiler-backend-avx2-vector-reduce-ok?)
    (compiler-backend-avx512-vector-reduce-ok?)
    (compiler-backend-avx512-bool-vector-reduce-ok?)
    (compiler-backend-vector-shuffle-ok?)
    (compiler-backend-avx2-vector-homes-ok?)
    (compiler-backend-avx512-mask-homes-ok?)
    (compiler-backend-avx512-mask-spill-ok?)
    (compiler-backend-vector-load-binop-folding-ok?)
    (compiler-backend-avx2-data-pointer-cse-ok?)
    (compiler-backend-vector-spill-pressure-ok?)
    (compiler-backend-private-param-homes-and-provenance-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-private-param-homes-and-provenance-ok?
      (be_state.CompilerBackendTarget.Windows))
    (compiler-backend-debug-caller-provenance-targets-ok?)
    (compiler-backend-vector-call-lifetime-spill-ok?)
    (compiler-backend-colored-vector-extent-ok?)))

(define (compiler-backend-optimizer-rewrite-diagnostic-ok?) : bool
  (let
    [phi : ir.CompilerIrInstr
      (Phi
        0
        (ir.compiler-ir-phi-input-seq-prepend
          (F64 (compiler-backend-test-f64-bits "1.0"))
          (ir.compiler-ir-label "entry")
          (& (ir.compiler-ir-phi-input-seq-empty)))
        (I64))]
    [program : ir.CompilerIrProgram
      (Program
        (ir.compiler-ir-global-seq-empty)
        (ir.compiler-ir-function-seq-prepend
          (Function
            (ci.intern "main")
            (ir.compiler-ir-param-seq-empty)
            (I64)
            4
            (ir.compiler-ir-blocks
              (irt.block "entry:
                   jump join")
              (ir.CompilerIrBlock.Block
                (ir.compiler-ir-label "join")
                (compiler-backend-test-instr-seq-prepend
                  (ir.clone-compiler-ir-instr (& phi))
                  (irt.instrs "return %0"))))
            Ordinary
            false)
          (ir.compiler-ir-function-seq-empty))
        (ir.compiler-ir-extern-seq-empty)
        (ir.CompilerIrReturnStorageAuthority.None))]
    [spans : ir.CompilerSourceSpans
      (ir.compiler-source-spans-insert
        (ir.compiler-source-spans-empty-with-debug true)
        (ir.compiler-ir-symbol-typed-id (ci.intern "main"))
        (compiler-backend-test-span 10 2))]
    (match (opt.optimize-program-with-spans-and-level
      (& program)
      spans
      (opt.compiler-optimize-default-level))
      [(Program optimized optimized-spans)
        (match (mir_text.emit-program-target-with-mode
          optimized
          (be_state.CompilerBackendTarget.Linux)
          (Scalar)
          optimized-spans
          true)
          [(Err diag)
            (and
              (compiler-backend-refused?
                (& (deref diag))
                "lower:scratch-guard"
                "%0 = mov float-bits:4607182418800017408")
              (= (cdiag.compiler-diagnostic-line (__tl-box-place diag)) 10)
              (= (cdiag.compiler-diagnostic-col (__tl-box-place diag)) 2))]
          [(Ok _) false])])))

(define (compiler-backend-runtime-helper-full-plan) : be_state.CompilerBackendRuntimePlan
  (Plan
    true
    true
    true
    true
    true
    true
    true
    (be_state.CompilerBackendRuntimeTailPlan true true false true)))

;; Test fixtures start from readable spellings, then exercise only the backend's
;; ID-native runtime inventory. Production never performs this conversion.
(define (compiler-backend-test-runtime-name-id [name : String]) : i64
  (ci.intern name))

(define (compiler-backend-test-runtime-helper-owner [name : String]) : be_state.CompilerBackendRuntimeHelperOwner
  (cond
    [(string.eq name "tl_memcpy") (Core)]
    [(string.eq name "tl_memcpy_fresh") (Core)]
    [(string.eq name "tl_memchr") (Core)]
    [(string.eq name "tl_tlci_call_image_entry") (Core)]
    [(string.eq name "tl_tlci_call_macro_entry") (Core)]
    [(string.eq name "__chkstk") (Core)]
    [(string.eq name "tl_setup_argv") (Core)]
    [(string.eq name "_tl_start") (Core)]
    [else
      (be_facts.compiler-backend-runtime-helper-owner-id
        (compiler-backend-test-runtime-name-id name))]))

(define (compiler-backend-test-runtime-helper-known? [name : String]) : bool
  (match (compiler-backend-test-runtime-helper-owner name)
    [(Unknown) false]
    [_ true]))

(define (compiler-backend-test-plan-provides?
  [plan : be_state.CompilerBackendRuntimePlan]
  [name : String]) : bool
  (if (string.eq name "tl_tlci_call_macro_entry")
    (be_state.compiler-backend-runtime-tail-tlci-macro-entry?
      (be_state.compiler-backend-runtime-plan-tail plan))
    (be_operand.compiler-backend-plan-provides-id?
      plan
      (compiler-backend-test-runtime-name-id name))))

(define (compiler-backend-runtime-helper-inventory-symbol-ok?
  [plan : be_state.CompilerBackendRuntimePlan]
  [name : String]) : bool
  (and
    (compiler-backend-test-runtime-helper-known? (string.copy (& name)))
    (compiler-backend-test-plan-provides? plan name)))

(define (compiler-backend-runtime-helper-owner-core-ok? [name : String]) : bool
  (match (compiler-backend-test-runtime-helper-owner name)
    [(Core) true]
    [_ false]))

(define (compiler-backend-runtime-helper-inventory-core-symbol-ok?
  [plan : be_state.CompilerBackendRuntimePlan]
  [name : String]) : bool
  (and
    (compiler-backend-runtime-helper-inventory-symbol-ok?
      plan
      (string.copy (& name)))
    (compiler-backend-runtime-helper-owner-core-ok? name)))

(define (compiler-backend-runtime-helper-inventory-stdlib-ffi-symbol-ok?
  [plan : be_state.CompilerBackendRuntimePlan]
  [name : String]) : bool
  (and
    (compiler-backend-runtime-helper-inventory-symbol-ok?
      plan
      (string.copy (& name)))
    (match (compiler-backend-test-runtime-helper-owner name)
      [(StdlibFfi) true]
      [_ false])))

(define (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
  [plan : be_state.CompilerBackendRuntimePlan]
  [name : String]) : bool
  (and
    (compiler-backend-runtime-helper-inventory-symbol-ok?
      plan
      (string.copy (& name)))
    (match (compiler-backend-test-runtime-helper-owner name)
      [(StdlibTypeLisp) true]
      [_ false])))

(define (compiler-backend-runtime-helper-inventory-core-ok?
  [plan : be_state.CompilerBackendRuntimePlan]) : bool
  (and
    (and
      (compiler-backend-runtime-helper-inventory-core-symbol-ok?
        plan
        "tl_alloc")
      (not (compiler-backend-test-runtime-helper-known? "tl_oob_abort"))
      (not (compiler-backend-test-runtime-helper-known? "tl_div_abort"))
      (not (compiler-backend-test-runtime-helper-known? "tl_shift_abort"))
      (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
        plan
        ".L_tl_abort")
      (compiler-backend-runtime-helper-inventory-core-symbol-ok?
        plan
        "tl_region_mark")
      (compiler-backend-runtime-helper-inventory-core-symbol-ok?
        plan
        "tl_region_reset")
      (compiler-backend-runtime-helper-inventory-core-symbol-ok?
        plan
        "tl_arena_make"))
    (compiler-backend-runtime-helper-inventory-core-symbol-ok?
      plan
      "tl_arena_make_small")
    (and
      (compiler-backend-runtime-helper-inventory-core-symbol-ok?
        plan
        "tl_arena_current")
      (compiler-backend-runtime-helper-inventory-core-symbol-ok?
        plan
        "tl_arena_set")
      (compiler-backend-runtime-helper-inventory-core-symbol-ok?
        plan
        "tl_arena_destroy")
      (compiler-backend-runtime-helper-inventory-core-symbol-ok?
        plan
        "tl_arena_make_atomic"))
    (compiler-backend-runtime-helper-inventory-core-symbol-ok?
      plan
      "tl_arena_poison_enable")
    (compiler-backend-runtime-helper-inventory-core-symbol-ok?
      plan
      "tl_alloc_aligned")
    (compiler-backend-runtime-helper-inventory-core-symbol-ok?
      plan
      "tl_thread_init")
    (compiler-backend-runtime-helper-inventory-core-symbol-ok?
      plan
      "tl_thread_entry_ptr")
    (compiler-backend-runtime-helper-owner-core-ok? "tl_memcpy")
    (compiler-backend-runtime-helper-owner-core-ok? "tl_memcpy_fresh")
    (compiler-backend-runtime-helper-owner-core-ok? "tl_memchr")
    (compiler-backend-runtime-helper-owner-core-ok? "tl_tlci_call_image_entry")
    (compiler-backend-runtime-helper-owner-core-ok? "tl_tlci_call_macro_entry")
    (compiler-backend-runtime-helper-owner-core-ok? "__chkstk")
    (compiler-backend-runtime-helper-owner-core-ok? "tl_setup_argv")
    (compiler-backend-runtime-helper-owner-core-ok? "_tl_start")))

(define (compiler-backend-runtime-helper-inventory-stdlib-ffi-ok?
  [plan : be_state.CompilerBackendRuntimePlan]) : bool
  (and
    (compiler-backend-runtime-helper-inventory-stdlib-ffi-symbol-ok?
      plan
      "tl_profile_alloc_total")
    (compiler-backend-runtime-helper-inventory-stdlib-ffi-symbol-ok?
      plan
      "tl_profile_alloc_live")
    (compiler-backend-runtime-helper-inventory-stdlib-ffi-symbol-ok?
      plan
      "tl_profile_alloc_peak")
    (compiler-backend-runtime-helper-inventory-stdlib-ffi-symbol-ok?
      plan
      "tl_profile_alloc_reset_peak")))

(define (compiler-backend-runtime-helper-inventory-stdlib-string-ok?
  [plan : be_state.CompilerBackendRuntimePlan]) : bool
  (and
    (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
      plan
      "tl_substring")
    (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
      plan
      "tl_string_concat")
    (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
      plan
      "tl_string_concat3")
    (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
      plan
      "tl_string_concat4")
    (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
      plan
      "tl_string_concat5")
    (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
      plan
      "tl_int_to_string")))

(define (compiler-backend-runtime-helper-inventory-stdlib-atomic-ok?
  [plan : be_state.CompilerBackendRuntimePlan]) : bool
  (and
    (and
      (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
        plan
        "tl_atomic_i64_load_ptr")
      (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
        plan
        "tl_atomic_i64_store_ptr")
      (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
        plan
        "tl_atomic_i64_add_ptr")
      (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
        plan
        "tl_atomic_i64_fetch_add_ptr")
      (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
        plan
        "tl_atomic_i64_cas_ptr")
      (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
        plan
        "tl_atomic_i32_load_ptr")
      (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
        plan
        "tl_atomic_i32_store_ptr")
      (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
        plan
        "tl_atomic_i32_add_ptr"))
    (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
      plan
      "tl_atomic_i32_fetch_add_ptr")
    (compiler-backend-runtime-helper-inventory-stdlib-type-lisp-symbol-ok?
      plan
      "tl_atomic_i32_cas_ptr")))

(define (compiler-backend-runtime-helper-inventory-retired-string-ok?
  [plan : be_state.CompilerBackendRuntimePlan]) : bool
  (and
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      "tl_string_eq")
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      "tl_string_to_int")
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      "tl_hash_string")
    true))

(define (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
  [plan : be_state.CompilerBackendRuntimePlan]
  [name : String]) : bool
  (and
    (not (compiler-backend-test-runtime-helper-known? (string.copy (& name))))
    (not (compiler-backend-test-plan-provides? plan name))))

(define (compiler-backend-runtime-helper-inventory-retired-file-ok?
  [plan : be_state.CompilerBackendRuntimePlan]) : bool
  (and
    (and
      (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
        plan
        ".L_tl_read_file")
      (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
        plan
        ".L_tl_write_file")
      (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
        plan
        ".L_tl_file_exists")
      (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
        plan
        ".L_tl_read_file_status")
      (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
        plan
        ".L_tl_write_file_status")
      (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
        plan
        ".L_tl_append_file_status")
      (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
        plan
        ".L_tl_file_exists_status")
      (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
        plan
        ".L_tl_file_open_status"))
    (and
      (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
        plan
        ".L_tl_file_close_status")
      (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
        plan
        ".L_tl_file_read_chunk_status")
      (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
        plan
        ".L_tl_file_write_status")
      (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
        plan
        ".L_tl_file_flush_status")
      (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
        plan
        ".L_tl_file_read_chunk_bytes")
      (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
        plan
        ".L_tl_file_read_chunk_eof")
      true
      true)))

(define (compiler-backend-runtime-helper-inventory-retired-process-ok?
  [plan : be_state.CompilerBackendRuntimePlan]) : bool
  (and
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      "tl_process_output")
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      "tl_process_start")
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      "tl_process_wait")
    true))

(define (compiler-backend-runtime-helper-inventory-retired-fs-metadata-ok?
  [plan : be_state.CompilerBackendRuntimePlan]) : bool
  (and
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      ".L_tl_fs_file_kind_status")
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      ".L_tl_fs_file_size_status")
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      ".L_tl_fs_file_size")
    true))

(define (compiler-backend-runtime-helper-inventory-retired-io-ok?
  [plan : be_state.CompilerBackendRuntimePlan]) : bool
  (and
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      ".L_tl_read_stdin_line")
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      ".L_tl_read_stdin_bytes")
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      ".L_tl_stdin_eof")
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      ".L_tl_flush_stdout")
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      "tl_print_err")
    true
    true
    true))

(define (compiler-backend-runtime-helper-inventory-retired-compat-ok?
  [plan : be_state.CompilerBackendRuntimePlan]) : bool
  (and
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      ".L_tl_arg_count")
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      "tl_arg_count")
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok?
      plan
      ".L_tl_arg")
    (compiler-backend-runtime-helper-inventory-retired-symbol-ok? plan "tl_arg")
    true
    true
    true
    true))

(define (compiler-backend-runtime-helper-inventory-negative-ok?
  [plan : be_state.CompilerBackendRuntimePlan]) : bool
  (and
    (not (compiler-backend-test-runtime-helper-known? "tl_profile_now_ms"))
    (not (compiler-backend-test-plan-provides? plan "tl_profile_now_ms"))
    (not (compiler-backend-test-runtime-helper-known? "tl_random_system_seed"))
    (not (compiler-backend-test-plan-provides? plan "tl_random_system_seed"))
    (not (compiler-backend-test-runtime-helper-known? "tl_cpuid_eax"))
    (not (compiler-backend-test-plan-provides? plan "tl_cpuid_eax"))
    (not (compiler-backend-test-runtime-helper-known? ".L_tl_fs_mkdir_status"))
    (not (compiler-backend-test-plan-provides? plan ".L_tl_fs_mkdir_status"))))

(define (compiler-backend-runtime-helper-owner-id-ok?) : bool
  (cbi.compiler-builtin-refresh!)
  (let
    [core-id : i64 (compiler-backend-test-runtime-name-id "tl_alloc")]
    [aligned-core-id : i64
      (compiler-backend-test-runtime-name-id "tl_alloc_aligned")]
    [profile-id : i64
      (compiler-backend-test-runtime-name-id "tl_profile_alloc_total")]
    [stdlib-id : i64 (compiler-backend-test-runtime-name-id "tl_string_concat")]
    [atomic-id : i64
      (compiler-backend-test-runtime-name-id "tl_atomic_i64_cas_ptr")]
    [retired-env-id : i64
      (compiler-backend-test-runtime-name-id "path-separator")]
    [retired-id : i64 (compiler-backend-test-runtime-name-id "tl_oob_abort")]
    (and
      (and
        (be_facts.compiler-backend-runtime-helper-core-id? core-id)
        (be_facts.compiler-backend-runtime-helper-stdlib-ffi-id? profile-id)
        (be_facts.compiler-backend-runtime-helper-stdlib-type-lisp-id?
          stdlib-id)
        (not
          (be_facts.compiler-backend-runtime-helper-known-id? retired-env-id)))
      (be_facts.compiler-backend-runtime-helper-stdlib-type-lisp-id? atomic-id)
      (be_facts.compiler-backend-runtime-helper-core-id? aligned-core-id)
      (not (be_facts.compiler-backend-runtime-helper-known-id? retired-id))
      (cbi.compiler-builtin-backend-runtime-concat-id? stdlib-id)
      (cbi.compiler-builtin-backend-runtime-profile-id? profile-id))))

(define (compiler-backend-runtime-plan-id-lookup-only-ok?) : bool
  (let
    [plan : be_state.CompilerBackendRuntimePlan
      (compiler-backend-runtime-helper-full-plan)]
    (cbi.compiler-builtin-refresh!)
    (let
      [generation : i64 (ci.intern-generation)]
      [unknown-id : i64
        (ci.intern-generated-name "tl_issue_2464_unknown_runtime_probe")]
      (and
        (be_operand.compiler-backend-plan-provides-id?
          plan
          cbi.compiler-builtin-id-tl-alloc)
        (be_operand.compiler-backend-plan-provides-id?
          plan
          cbi.compiler-builtin-id-tl-alloc-aligned)
        (be_operand.compiler-backend-plan-provides-id?
          plan
          cbi.compiler-builtin-id-tl-profile-alloc-total)
        (not
          (be_operand.compiler-backend-plan-provides-id?
            plan
            cbi.compiler-builtin-id-env-path-separator))
        (not (be_facts.compiler-backend-runtime-helper-known-id? unknown-id))
        (match (be_facts.compiler-backend-runtime-helper-owner-id unknown-id)
          [(Unknown) true]
          [_ false])
        (not (be_operand.compiler-backend-plan-provides-id? plan unknown-id))
        (= (ci.intern-generation) generation)))))

(define (compiler-backend-aligned-alloc-runtime-plan-ok?) : bool
  (let
    [functions : ir.CompilerIrFunctionSeq
      (ir.compiler-ir-function-seq-prepend
        (Function
          (ci.intern "aligned-alloc-plan-test")
          (ir.compiler-ir-param-seq-empty)
          (I64)
          1
          (ir.compiler-ir-blocks
            (ir.CompilerIrBlock.Block
              (ir.compiler-ir-label "entry")
              (compiler-backend-test-instr-seq-prepend
                (ir.ir-call
                  0
                  cbi.compiler-builtin-id-tl-alloc-aligned
                  (ir.compiler-ir-call-args-two (I64 17) (I64 64))
                  (I64))
                (compiler-backend-test-instr-seq-prepend
                  (Return (Some (Var 0)))
                  (ir.compiler-ir-instr-seq-empty)))))
          Ordinary
          false)
        (ir.compiler-ir-function-seq-empty))]
    (match (compiler-backend-runtime-plan-for
      functions
      (ir.compiler-ir-extern-seq-empty))
      [(Ok plan)
        (let
          [features : runtime_common.CompilerBackendRuntimeFeatures
            (be_data.compiler-backend-runtime-features plan false)]
          (and
            (be_operand.compiler-backend-plan-provides-id?
              plan
              cbi.compiler-builtin-id-tl-alloc)
            (be_operand.compiler-backend-plan-provides-id?
              plan
              cbi.compiler-builtin-id-tl-alloc-aligned)
            features.alloc))]
      [(Err _) false])))

(define (compiler-backend-region-extern-runtime-plan-ok?) : bool
  (let
    [externs : ir.CompilerIrExternSeq
      (ir.compiler-ir-extern-seq2
        (ir.compiler-ir-extern-default-id
          cbi.compiler-builtin-id-tl-region-mark
          "tl_region_mark"
          (I64))
        (ir.compiler-ir-extern-default-id
          cbi.compiler-builtin-id-tl-region-reset
          "tl_region_reset"
          (Unit)))]
    (match (compiler-backend-runtime-plan-for
      (ir.compiler-ir-function-seq-empty)
      externs)
      [(Ok plan)
        (and
          (compiler-backend-test-plan-provides? plan "tl_region_mark")
          (compiler-backend-test-plan-provides? plan "tl_region_reset"))]
      [(Err _) false])))

(define (compiler-backend-startup-profile-runtime-plan-ok?) : bool
  (let
    [local-id : i64 (ci.intern "compiler-startup-profile-process-entry-probe")]
    [link-id : i64 (ci.intern "tl_startup_profile_process_entry_tick")]
    [externs : ir.CompilerIrExternSeq
      (ir.compiler-ir-extern-seq1
        (Extern
          local-id
          local-id
          "compiler-startup-profile-process-entry-probe"
          (ast.ast-ty-func (ast.ast-type-list-new) (& (I64)))
          (C)
          link-id
          (ast.ast-extern-link-input-list-new)
          true
          (ir.CompilerIrReturnStorage.None)
          false
          (ir.CompilerIrGlobalStorage.Word)
          false))]
    (match (compiler-backend-runtime-plan-for
      (ir.compiler-ir-function-seq-empty)
      externs)
      [(Ok plan)
        (let
          [features : runtime_common.CompilerBackendRuntimeFeatures
            (be_data.compiler-backend-runtime-features plan false)]
          (and
            (be_state.compiler-backend-runtime-tail-startup-profile?
              (be_state.compiler-backend-runtime-plan-tail plan))
            features.startup-profile
            (match (compiler-backend-runtime-plan-for
              (ir.compiler-ir-function-seq-empty)
              (ir.compiler-ir-extern-seq-empty))
              [(Ok empty-plan)
                (not
                  (be_state.compiler-backend-runtime-tail-startup-profile?
                    (be_state.compiler-backend-runtime-plan-tail empty-plan)))]
              [(Err _) false])))]
      [(Err _) false])))

(define (compiler-backend-arena-debug-runtime-plan-for-id-ok? [debug-id : i64]) : bool
  (let
    [local-debug-id : i64
      (ci.intern "compiler-arena-debug-plan-local-operation")]
    [functions : ir.CompilerIrFunctionSeq
      (ir.compiler-ir-function-seq-prepend
        (Function
          (ci.intern "arena-debug-plan-test")
          (ir.compiler-ir-param-seq-empty)
          (Unit)
          1
          (ir.compiler-ir-blocks
            (ir.CompilerIrBlock.Block
              (ir.compiler-ir-label "entry")
              (compiler-backend-test-instr-seq-prepend
                (ir.ir-call 0 local-debug-id (One (I64 1)) (Unit))
                (compiler-backend-test-instr-seq-prepend
                  (Return No)
                  (ir.compiler-ir-instr-seq-empty)))))
          Ordinary
          false)
        (ir.compiler-ir-function-seq-empty))]
    [externs : ir.CompilerIrExternSeq
      (ir.compiler-ir-extern-seq1
        (Extern
          local-debug-id
          local-debug-id
          "compiler-arena-debug-plan-local-operation"
          (ast.ast-ty-func
            (ast.ast-type-cons (& (I64)) (& (ast.ast-type-list-new)))
            (& (Unit)))
          (C)
          debug-id
          (ast.ast-extern-link-input-list-new)
          false
          (ir.CompilerIrReturnStorage.None)
          false
          (ir.CompilerIrGlobalStorage.Word)
          false))]
    (match (compiler-backend-runtime-plan-for functions externs)
      [(Ok plan)
        (let
          [features : runtime_common.CompilerBackendRuntimeFeatures
            (be_data.compiler-backend-runtime-features plan false)]
          (and
            (be_state.compiler-backend-runtime-tail-arena-debug?
              (be_state.compiler-backend-runtime-plan-tail plan))
            features.arena-debug
            (be_operand.compiler-backend-plan-provides-id? plan debug-id)
            (be_operand.compiler-backend-plan-provides-id?
              plan
              cbi.compiler-builtin-id-tl-arena-debug-assert-pool-install)
            (be_facts.compiler-backend-runtime-helper-core-id? debug-id)))]
      [(Err _) false])))

(define (compiler-backend-arena-debug-runtime-plan-ok?) : bool
  (and
    (compiler-backend-arena-debug-runtime-plan-for-id-ok?
      cbi.compiler-builtin-id-tl-arena-debug-protect-never-reset)
    (compiler-backend-arena-debug-runtime-plan-for-id-ok?
      cbi.compiler-builtin-id-tl-arena-debug-assert-pool-install)
    (compiler-backend-arena-debug-runtime-plan-for-id-ok?
      cbi.compiler-builtin-id-tl-arena-debug-retire-protected)))

(define (compiler-backend-runtime-prelude-test-function [name : String]) : ir.CompilerIrFunction
  (Function
    (ci.intern name)
    (ir.compiler-ir-param-seq-empty)
    (Unit)
    0
    (ir.compiler-ir-block-list-empty)
    Ordinary
    false))

(define (compiler-backend-test-runtime-helper? [prefix : String]) : bool
  (string.eq
    (be_operand.compiler-backend-runtime-prelude-string-helper-symbol
      (str_cat.str-cat prefix "atomic-i64-load-ptr"))
    "tl_atomic_i64_load_ptr"))

;; The runtime is the module `stdlib.runtime`, however its file is spelled.
(test
  backend-runtime-function-name-is-exact-module
  (test.assert-true
    (and
      (compiler-backend-test-runtime-helper? "stdlib.runtime/")
      (compiler-backend-test-runtime-helper?
        "stdlib/runtime.tl::stdlib.runtime/")
      (compiler-backend-test-runtime-helper? "runtime.tl::stdlib.runtime/")
      (compiler-backend-test-runtime-helper?
        "C:\\sdk\\stdlib\\runtime.tl::stdlib.runtime/"))
    "a spelling of stdlib.runtime is not recognized")
  (test.assert-true
    (not
      (or
        (compiler-backend-test-runtime-helper? "")
        (compiler-backend-test-runtime-helper? "mystdlib.runtime/")
        (compiler-backend-test-runtime-helper?
          "mystdlib/runtime.tl::mystdlib.runtime/")
        (compiler-backend-test-runtime-helper?
          "a/stdlib/runtime.tl::a.stdlib.runtime/")
        (compiler-backend-test-runtime-helper?
          "C:\\a\\stdlib\\runtime.tl::a.stdlib.runtime/")
        (compiler-backend-test-runtime-helper? "stdlib/runtime.tl::app/")))
    "another module is taken for stdlib.runtime"))

(define (compiler-backend-runtime-prelude-validation-plan-ok?) : bool
  (let
    [functions : ir.CompilerIrFunctionSeq
      (ir.compiler-ir-function-seq-prepend
        (compiler-backend-runtime-prelude-test-function
          "stdlib/runtime.tl::stdlib.runtime/substring")
        (ir.compiler-ir-function-seq-prepend
          (compiler-backend-runtime-prelude-test-function
            "stdlib/runtime.tl::stdlib.runtime/str-view")
          (ir.compiler-ir-function-seq-prepend
            (compiler-backend-runtime-prelude-test-function
              "stdlib/runtime.tl::stdlib.runtime/string-concat")
            (ir.compiler-ir-function-seq-prepend
              (compiler-backend-runtime-prelude-test-function
                "stdlib/runtime.tl::stdlib.runtime/int-to-string")
              (ir.compiler-ir-function-seq-empty)))))]
    (match (compiler-backend-runtime-plan-for
      functions
      (ir.compiler-ir-extern-seq-empty))
      [(Ok plan)
        (and
          (compiler-backend-test-plan-provides? plan "tl_substring")
          (compiler-backend-test-plan-provides? plan "tl_str_view")
          (compiler-backend-test-plan-provides? plan "tl_string_concat")
          (compiler-backend-test-plan-provides? plan "tl_int_to_string")
          (not (compiler-backend-test-plan-provides? plan "tl_alloc"))
          (not (compiler-backend-test-plan-provides? plan "tl_env_var_exists"))
          (not (compiler-backend-test-plan-provides? plan "tl_env_var_value"))
          (not (compiler-backend-test-plan-provides? plan "path-separator")))]
      [(Err _) false])))

(define (compiler-backend-runtime-helper-inventory-ok?) : bool
  (let
    [plan : be_state.CompilerBackendRuntimePlan
      (compiler-backend-runtime-helper-full-plan)]
    (and
      (compiler-backend-runtime-helper-inventory-core-ok? plan)
      (compiler-backend-runtime-helper-inventory-stdlib-ffi-ok? plan)
      (compiler-backend-runtime-helper-inventory-stdlib-string-ok? plan)
      (compiler-backend-runtime-helper-inventory-stdlib-atomic-ok? plan)
      (compiler-backend-runtime-helper-inventory-retired-file-ok? plan)
      (compiler-backend-runtime-helper-inventory-retired-io-ok? plan)
      (compiler-backend-runtime-helper-inventory-retired-compat-ok? plan)
      (compiler-backend-runtime-helper-inventory-retired-process-ok? plan)
      (compiler-backend-runtime-helper-inventory-retired-fs-metadata-ok? plan)
      (compiler-backend-runtime-helper-inventory-retired-string-ok? plan)
      (compiler-backend-runtime-helper-inventory-negative-ok? plan)
      (compiler-backend-runtime-helper-owner-id-ok?)
      (compiler-backend-runtime-plan-id-lookup-only-ok?)
      (compiler-backend-aligned-alloc-runtime-plan-ok?)
      (compiler-backend-runtime-prelude-validation-plan-ok?)
      (compiler-backend-region-extern-runtime-plan-ok?)
      (compiler-backend-startup-profile-runtime-plan-ok?)
      (compiler-backend-arena-debug-runtime-plan-ok?))))

(define (compiler-backend-runtime-memchr-functions-ok?) : bool
  (let
    [linux : String (runtime_linux.compiler-backend-runtime-memchr-functions)]
    [windows : String
      (runtime_windows.compiler-backend-runtime-memchr-functions)]
    (and
      (and
        (asm-has? linux "    .globl tl_memchr\n")
        (asm-has? linux "tl_memchr:\n")
        (asm-has? linux "    cmpb %dl, (%rdi,%rax)\n")
        (asm-has? linux "    movq $-1, %rax\n"))
      (and
        (asm-has? windows "    .globl tl_memchr\n")
        (asm-has? windows "tl_memchr:\n")
        (asm-has? windows "    cmpb %r8b, (%rcx,%rax)\n")
        (asm-has? windows "    movq $-1, %rax\n")))))

(define (compiler-backend-runtime-global-symbol-ok?
  [asm : (& asm str)]
  [name : String]) : bool
  (let
    [needle (str_cat.str-cat ".globl " name "\n")]
    (asm-has? asm needle)))

(define (compiler-backend-runtime-common-global-symbols-ok? [asm : (& asm str)]) : bool
  (and
    (and
      (compiler-backend-runtime-global-symbol-ok? asm "tl_memcpy")
      (compiler-backend-runtime-global-symbol-ok? asm "tl_memchr")
      (compiler-backend-runtime-global-symbol-ok? asm "tl_array_zero")
      (compiler-backend-runtime-global-symbol-ok? asm "tl_arena_current")
      (compiler-backend-runtime-global-symbol-ok? asm "tl_arena_set")
      (compiler-backend-runtime-global-symbol-ok? asm "tl_arena_poison_enable")
      (compiler-backend-runtime-global-symbol-ok? asm "tl_arena_make")
      (compiler-backend-runtime-global-symbol-ok? asm "tl_arena_make_atomic"))
    (compiler-backend-runtime-global-symbol-ok? asm "tl_memcpy_fresh")
    (compiler-backend-runtime-global-symbol-ok? asm "tl_alloc_zeroed")
    (compiler-backend-runtime-global-symbol-ok? asm "tl_alloc_tail")
    (compiler-backend-runtime-global-symbol-ok? asm "tl_arena_make_small")
    (and
      (compiler-backend-runtime-global-symbol-ok? asm "tl_arena_destroy")
      (compiler-backend-runtime-global-symbol-ok? asm "tl_profile_alloc_total")
      (compiler-backend-runtime-global-symbol-ok? asm "tl_profile_alloc_live")
      (compiler-backend-runtime-global-symbol-ok? asm "tl_profile_alloc_peak")
      (compiler-backend-runtime-global-symbol-ok?
        asm
        "tl_profile_alloc_reset_peak")
      (compiler-backend-runtime-global-symbol-ok? asm "tl_alloc")
      (compiler-backend-runtime-global-symbol-ok? asm "tl_region_mark")
      (compiler-backend-runtime-global-symbol-ok? asm "tl_region_reset"))
    (compiler-backend-runtime-global-symbol-ok? asm "tl_alloc_aligned")
    (compiler-backend-runtime-global-symbol-ok? asm "tl_mem_fill8")
    (compiler-backend-runtime-global-symbol-ok? asm "tl_mem_copy_fwd")
    (compiler-backend-runtime-global-symbol-ok? asm "tl_mem_copy8_fwd")
    (compiler-backend-runtime-global-symbol-ok? asm "tl_tlci_call_image_entry")
    (compiler-backend-runtime-global-symbol-ok? asm "tl_tlci_call_macro_entry")
    (compiler-backend-runtime-global-symbol-ok?
      asm
      "tl_startup_profile_process_entry_tick")))

(define (compiler-backend-runtime-linux-global-symbols-ok? [asm : String]) : bool
  (and
    (= (test_support.compiler-backend-string-count asm ".globl ") 30)
    (compiler-backend-runtime-common-global-symbols-ok? asm)
    (compiler-backend-runtime-global-symbol-ok? asm "tl_thread_init")
    (compiler-backend-runtime-global-symbol-ok? asm "tl_thread_local_word_addr")
    (compiler-backend-runtime-global-symbol-ok? asm "tl_linux_clone")
    (not (compiler-backend-runtime-global-symbol-ok? asm "__chkstk"))
    (not (compiler-backend-runtime-global-symbol-ok? asm "tl_setup_argv"))
    (not (compiler-backend-runtime-global-symbol-ok? asm "_tl_start"))))

(define (compiler-backend-runtime-windows-global-symbols-ok? [asm : String]) : bool
  (and
    (= (test_support.compiler-backend-string-count asm ".globl ") 30)
    (compiler-backend-runtime-common-global-symbols-ok? asm)
    (compiler-backend-runtime-global-symbol-ok? asm "tl_thread_entry_ptr")
    (compiler-backend-runtime-global-symbol-ok? asm "tl_setup_argv")
    (compiler-backend-runtime-global-symbol-ok? asm "_tl_start")
    (not (compiler-backend-runtime-global-symbol-ok? asm "tl_thread_init"))
    (not (compiler-backend-runtime-global-symbol-ok? asm "tl_linux_clone"))))

(define (compiler-backend-runtime-sensitive-instrs-ok?
  [target : be_state.CompilerBackendTarget]
  [asm : (& asm str)]) : bool
  (and
    ;; Every bump entry and tl_alloc_tail have one CAS on each target. Linux
    ;; tl_alloc/tl_alloc_aligned share one more and one spinlock.
    (=
      (test_support.compiler-backend-string-count asm "    lock ")
      (if (be_facts.compiler-backend-target-windows? target)
        15
        12))
    (if (be_facts.compiler-backend-target-windows? target)
      (and
        ;; tl_array_zero, tl_alloc_zeroed's bump and tl_alloc_tail each read
        ;; the current arena once; the remaining reads are the allocator/region
        ;; paths.
        (= (test_support.compiler-backend-string-count asm "%gs:0x28") 26)
        (=
          (test_support.compiler-backend-string-count
            asm
            "%fs:tl_current_arena@tpoff")
          0))
      (and
        (=
          (test_support.compiler-backend-string-count
            asm
            "%fs:tl_current_arena@tpoff")
          ;; tl_alloc_zeroed reads it for its bump and again after its slow path,
          ;; tl_alloc twice, and tl_alloc_tail once.
          24)
        (= (test_support.compiler-backend-string-count asm "%gs:0x28") 0)))))

(define (compiler-backend-test-runtime-functions-for-target
  [target : be_state.CompilerBackendTarget]) : String
  (let
    [plan : be_state.CompilerBackendRuntimePlan
      (compiler-backend-runtime-helper-full-plan)]
    [features : runtime_common.CompilerBackendRuntimeFeatures
      (be_data.compiler-backend-runtime-features plan false)]
    (str_cat.str-cat
      (be_data.compiler-backend-runtime-functions-for-target
        target
        features
        false
        false
        false
        true)
      (if (be_facts.compiler-backend-target-windows? target)
        ""
        (test_support.compiler-backend-test-linux-mir-runtime (& features))))))

(define (compiler-backend-runtime-global-inventory-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (let
    [asm : String (compiler-backend-test-runtime-functions-for-target target)]
    (and
      (compiler-backend-runtime-sensitive-instrs-ok? target asm)
      (if (be_facts.compiler-backend-target-windows? target)
        (compiler-backend-runtime-windows-global-symbols-ok? asm)
        (compiler-backend-runtime-linux-global-symbols-ok? asm)))))

(define (compiler-backend-runtime-global-inventory-ok?) : bool
  (and
    (compiler-backend-runtime-global-inventory-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-runtime-global-inventory-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-runtime-page-call-inventory-linux-ok?) : bool
  (let
    [asm : String
      (compiler-backend-test-runtime-functions-for-target
        (be_state.CompilerBackendTarget.Linux))]
    (and
      (and
        (asm-has? asm "tl_alloc:\n")
        (asm-has? asm "tl_region_mark:\n")
        (asm-has? asm "tl_region_reset:\n")
        (asm-has? asm "tl_arena_make:\n")
        (asm-has? asm "tl_arena_current:\n")
        (asm-has? asm "tl_arena_set:\n")
        (asm-has? asm "tl_arena_destroy:\n")
        (asm-has? asm "tl_arena_poison_enable:\n"))
      (asm-has?
        asm
        "tl_alloc_aligned:\n"
        "tl_arena_make_atomic:\n"
        "tl_linux_clone:\n")
      (and
        (=
          (+
            (test_support.compiler-backend-string-count
              asm
              "    movq $9, %rax\n    syscall\n")
            (test_support.compiler-backend-string-count
              asm
              "    movl $9, %eax\n    syscall\n"))
          4)
        (=
          (test_support.compiler-backend-string-count
            asm
            "    movq $11, %rax\n    syscall\n")
          5)
        (= (test_support.compiler-backend-string-count asm "    syscall\n") 16)
        (=
          (+
            (test_support.compiler-backend-string-count
              asm
              "    movq $231, %rax\n    movq $134, %rdi\n    syscall\n")
            (test_support.compiler-backend-string-count
              asm
              "    movl $231, %eax\n    movl $134, %edi\n    syscall\n"))
          3))
      (=
        (test_support.compiler-backend-string-count
          asm
          ".L_tl_arena_map_chunk:\n")
        1)
      (asm-has?
        asm
        "    testq $-0x200000, %rsi\n    jz .L_tl_arena_map_done\n    movq %rax, %rdi\n    movl $15, %edx\n    movl $28, %eax\n    syscall\n    movq %rdi, %rax\n")
      (asm-has?
        asm
        "    movl $158, %eax\n    syscall\n"
        "    movl $56, %eax\n    syscall\n")
      (asm-lacks? asm "VirtualAlloc" "VirtualFree"))))

(define (compiler-backend-runtime-page-call-inventory-windows-ok?) : bool
  (let
    [asm : String
      (compiler-backend-test-runtime-functions-for-target
        (be_state.CompilerBackendTarget.Windows))]
    (and
      (and
        (asm-has? asm "tl_alloc:\n")
        (asm-has? asm "tl_region_mark:\n")
        (asm-has? asm "tl_region_reset:\n")
        (asm-has? asm "tl_arena_make:\n")
        (asm-has? asm "tl_arena_current:\n")
        (asm-has? asm "tl_arena_set:\n")
        (asm-has? asm "tl_arena_destroy:\n")
        (asm-has? asm "tl_arena_poison_enable:\n"))
      (asm-has? asm "tl_alloc_aligned:\n" "tl_arena_make_atomic:\n")
      (and
        (and
          (=
            (test_support.compiler-backend-string-count
              asm
              "    call VirtualAlloc\n")
            13)
          (=
            (test_support.compiler-backend-string-count
              asm
              "    call GetLastError\n")
            13))
        (and
          (=
            (test_support.compiler-backend-string-count
              asm
              "    call VirtualFree\n")
            12)
          (=
            (test_support.compiler-backend-string-count
              asm
              "    call tl_windows_allocation_abort\n")
            13))
        (asm-lacks? asm "    syscall\n")
        (and
          (=
            (test_support.compiler-backend-string-count
              asm
              "    call WriteFile\n")
            3)
          (=
            (test_support.compiler-backend-string-count
              asm
              "    call TlsAlloc\n")
            1)
          (asm-lacks? asm "    ud2\n")))
      (asm-has?
        asm
        ".L_tl_alloc_win_commit_to:\n"
        "    movq $0x2000, %r8\n"
        "    movq $0x1000, %r8\n"
        "    movq $0x4000, %r8\n"
        "tl_arena_poison_enable:\n    movq $1, .L_tl_arena_poison_enabled(%rip)\n"
        "    cmpq 64(%r8), %r10\n"
        "    movq %gs:0x28, %r8\n")
      (asm-lacks? asm "    call _write\n" "SystemFunction036"))))

(define (compiler-backend-runtime-windows-allocation-provenance-ok?) : bool
  (let
    [windows : String
      (compiler-backend-test-runtime-functions-for-target
        (be_state.CompilerBackendTarget.Windows))]
    [linux : String
      (compiler-backend-test-runtime-functions-for-target
        (be_state.CompilerBackendTarget.Linux))]
    (and
      (and
        (asm-has?
          windows
          ".L_tl_arena_make_win_reserve_os_fail:\n    call GetLastError\n")
        (asm-has?
          windows
          ".L_tl_arena_make_win_initial_commit_os_fail:\n    call GetLastError\n")
        (asm-has?
          windows
          ".L_tl_arena_make_atomic_win_reserve_os_fail:\n    call GetLastError\n")
        (asm-has?
          windows
          ".L_tl_arena_make_atomic_win_initial_commit_os_fail:\n    call GetLastError\n")
        (asm-has?
          windows
          ".L_tl_alloc_win_commit_os_fail:\n    call GetLastError\n")
        (asm-has?
          windows
          ".L_tl_alloc_atomic_reserve_os_fail:\n    call GetLastError\n")
        (asm-has?
          windows
          ".L_tl_alloc_atomic_initial_commit_os_fail:\n    call GetLastError\n")
        (asm-has?
          windows
          ".L_tl_alloc_reserve_os_fail:\n    call GetLastError\n"
          ".L_tl_alloc_initial_commit_os_fail:\n    call GetLastError\n"))
      (and
        (and
          (=
            (test_support.compiler-backend-string-count
              windows
              "    call VirtualFree\n    movq %rsi, 40(%rsp)\n")
            1)
          (=
            (test_support.compiler-backend-string-count
              windows
              "    call VirtualFree\n    movq -48(%rbp), %rax\n    movq -40(%rbp), %r8\n    movq %rax, 40(%rsp)\n")
            2)
          (asm-has?
            windows
            ".L_tl_arena_make_win_initial_commit_os_fail:\n    call GetLastError\n    movl %eax, %eax\n    movq %rax, 40(%rsp)\n    movq %rbx, %rcx\n    xorq %rdx, %rdx\n    movq $0x8000, %r8\n    call VirtualFree\n    movq $0, 32(%rsp)\n    xorq %rcx, %rcx\n    movq $1, %rdx\n    movq $0x400000, %r8\n    movq %rsi, %r9\n    call tl_windows_allocation_abort\n"))
        (asm-has?
          windows
          ".L_tl_alloc_win_commit_os_fail:\n    call GetLastError\n    movl %eax, %eax\n    movq %rax, 40(%rsp)\n")
        (asm-has?
          windows
          "    movq $2, %rdx\n    call tl_windows_allocation_abort\n")
        (and
          (asm-lacks? windows "    ud2\n")
          (asm-lacks? linux "tl_windows_allocation_abort"))))))

(define (compiler-backend-runtime-page-call-inventory-ok?) : bool
  (and
    (compiler-backend-runtime-page-call-inventory-linux-ok?)
    (compiler-backend-runtime-page-call-inventory-windows-ok?)
    (compiler-backend-runtime-windows-allocation-provenance-ok?)))

(define (compiler-backend-runtime-arena-root-current-linux-ok?) : bool
  (let
    [asm : String
      (compiler-backend-test-runtime-functions-for-target
        (be_state.CompilerBackendTarget.Linux))]
    (and
      (asm-has?
        asm
        "    movq 56(%r8), %r9\n    movq %r9, 0(%rax)\n    movq %r8, 40(%rax)\n"
        "    movq %rax, 56(%r8)\n    andb $-3, 48(%r8)\n"
        "    movq 56(%r12), %rbx\n    movq 32(%r12), %r12\n"
        "    movq %rbx, 16(%r8)\n    movq %r8, 56(%r12)\n")
      (asm-lacks?
        asm
        "    movq %r9, %fs:tl_current_arena@tpoff\n    movq %r9, %rax\n")
      (asm-has?
        asm
        "    movq 40(%r8), %r10\n    movq 56(%r10), %r8\n    movq 32(%r10), %rbx\n"))))

(define (compiler-backend-runtime-arena-root-current-windows-ok?) : bool
  (let
    [asm : String
      (compiler-backend-test-runtime-functions-for-target
        (be_state.CompilerBackendTarget.Windows))]
    (and
      (asm-has?
        asm
        "    movq %r10, 0(%rax)\n    movq %r8, 40(%rax)\n    movq $0, 48(%rax)\n    movq %rax, 56(%r8)\n    movq %r8, %gs:0x28\n    movq -40(%rbp), %rdx\n    addq %rax, %rdx\n    movq %rdx, 64(%rax)\n    movq %rdx, 24(%rax)\n    leaq 72(%rax), %r8\n"
        "    movq 56(%r12), %rsi\n    movq 32(%r12), %r12\n"
        "    movq %r12, 16(%r13)\n    movq %r13, 56(%r11)\n")
      (asm-lacks? asm "    movq %r13, %gs:0x28\n")
      (asm-has?
        asm
        "    movq 40(%r14), %r12\n    movq 56(%r12), %r14\n    movq 32(%r12), %r12\n"))))

(define (compiler-backend-runtime-small-arena-linux-ok?) : bool
  (let
    [asm : String
      (compiler-backend-test-runtime-functions-for-target
        (be_state.CompilerBackendTarget.Linux))]
    (asm-has?
      asm
      "tl_arena_make:\n    movq $0x40000, %rsi\n"
      "tl_arena_make_small:\n    movq $0x40000, %rsi\n.L_tl_arena_make_sized:\n"
      "tl_arena_make_atomic:\n    movq $0x40000, %rsi\n"
      "    movq %rax, 40(%rax)\n    movq %rax, 56(%rax)\n"
      "    leaq (%rax,%rsi), %rcx\n    movq %rcx, 8(%rax)\n    movq %rcx, 24(%rax)\n"
      "    movq %rcx, 8(%rax)\n    movq $-1, 24(%rax)\n")))

(define (compiler-backend-runtime-small-arena-windows-ok?) : bool
  (let
    [asm : String
      (compiler-backend-test-runtime-functions-for-target
        (be_state.CompilerBackendTarget.Windows))]
    (asm-has?
      asm
      "tl_arena_make_small:\n    push %rbp\n    mov %rsp, %rbp\n    push %rbx\n    push %rsi\n    sub $48, %rsp\n    movq $0x1000000, %rsi\n"
      "    movq %rsi, 40(%rsp)\n    xorq %rcx, %rcx\n    movq %rsi, %rdx\n"
      "    movq %rsi, 64(%rbx)\n    movq %rsi, 24(%rbx)\n    movq %rbx, %rcx\n    addq 40(%rsp), %rcx\n    movq %rcx, 8(%rbx)\n")))

(define (compiler-backend-runtime-small-arena-ok?) : bool
  (and
    (compiler-backend-runtime-small-arena-linux-ok?)
    (compiler-backend-runtime-small-arena-windows-ok?)))

(define (compiler-backend-runtime-arena-root-current-ok?) : bool
  (and
    (compiler-backend-runtime-arena-root-current-linux-ok?)
    (compiler-backend-runtime-arena-root-current-windows-ok?)
    (compiler-backend-runtime-small-arena-ok?)))

;; This is final optimizer IR: both branch loads produce 1 and the two phis
;; add them. The separate source-level stale-load issue does not affect its
;; expected value of 2.
(define (compiler-backend-forwarded-address-join-program) : ir.CompilerIrProgram
  (irt.program
    "function @join(flag=%0:bool) -> i64 vars 15 {
     entry:
       %2 = mov 1 : i64
       %3 = addr_of %2 storage 1 : i64
       %4 = mov %3 : (MutPtr i64)
       branch %0, then, else
     then:
       %5 = load %4 : i64
       %6 = mov %5 : i64
       %2 = mov 3 : i64
       jump merge
     else:
       %8 = load %4 : i64
       %9 = mov %8 : i64
       %2 = mov 3 : i64
       jump merge
     merge:
       %10 = phi [%5, then], [%8, else] : i64
       %11 = phi [%6, then], [%9, else] : i64
       %14 = add %11, %10 : i64
       return %14
     }
     function @loop() -> i64 vars 9 {
     entry:
       %0 = mov 41 : i64
       %1 = mov 1 : i64
       %2 = lend %1 : i64
       jump header
     header:
       %3 = phi [%2, entry], [%4, body] : (MutPtr i64)
       %6 = phi [0, entry], [%7, body] : i64
       %8 = load %3 : i64
       %5 = lt %6, 1 : i64
       branch %5, body, exit
     body:
       %4 = lend %0 : i64
       %7 = add %6, 1 : i64
       jump header
     exit:
       return %8
     }
     function @main() -> i64 vars 6 {
     entry:
       %0 = call join(false) : i64
       %1 = call join(true) : i64
       %2 = eq %0, 2 : i64
       branch %2, check, fail
     check:
       %3 = eq %1, 2 : i64
       branch %3, loop_check, fail
     loop_check:
       %4 = call loop() : i64
       %5 = eq %4, 41 : i64
       branch %5, pass, fail
     pass:
       return 2
     fail:
       return 1
     }"))

(test
  backend-forwarded-address-join-storage
  (for [abi (iterator.range 0 2)]
    (let
      [state
        (be_state.compiler-backend-state-new
          (ci.intern-compat-state-capture-active))]
      [program (compiler-backend-forwarded-address-join-program)]
      [spans (ir.compiler-source-spans-empty)]
      [target : be_state.CompilerBackendTarget
        (if (= abi 0)
          (Linux)
          (Windows))]
      (be_state.compiler-backend-state-set-scalar-registers-enabled! state true)
      (test.assert-true
        (match (compiler-backend-test-emit-program-with-state
          state
          target
          (& program)
          (& spans)
          false)
          [(Ok asm)
            (let
              [join (compiler-backend-asm-function-body asm "_tl_join")]
              [loop (compiler-backend-asm-function-body asm "_tl_loop")]
              (and
                (asm-has? join "movq $1," "movq $3,")
                ;; One address formation and a 2-addr final integer addition.
                (=
                  (test_support.compiler-backend-string-count join "    leaq ")
                  1)
                (asm-has? join "    addq ")
                (asm-has? loop "movq $41," "movq $1,")
                ;; The entry and backedge each materialize their own address.
                (=
                  (test_support.compiler-backend-string-count loop "    leaq ")
                  2)))]
          [(Err _) false])
        "each function retains its backing storage and address setup"))))

(define (compiler-backend-address-mode-fusion-ok?) : bool
  (and (compiler-backend-cmp-mem-fold-shapes-ok?)))

;; M6-E must read scratch registers from the Branch's real plan slot when the
;; narrow fold consumes a widening Cast. The merge value forces a phi-edge copy
;; (`xorl %esi, %esi` on the false edge); without the +4 lookup M6-C declines
;; and leaves a separate `movzbq` plus `cmpq`.
(define compiler-backend-cmp-mem-narrow-phi-copy-source : String
  "(define (probe [p : (Ptr u8)] [i : i64]) : i64
  (let
    [value : i64
      (if
        (=
          (cast (unsafe (ptr-read (ptr-offset p i))) : i64)
          10)
        i
        0)]
    (+ value 1)))
(define (main) : i64
  (probe (ptr-null : (Ptr u8)) 0))")

(define (compiler-backend-cmp-mem-narrow-phi-copy-fold-ok?) : bool
  (match (compiler-backend-emit-source-opt2-for-target
    (string.copy (& compiler-backend-cmp-mem-narrow-phi-copy-source))
    (be_state.CompilerBackendTarget.Linux))
    [(Ok asm)
      (let
        [body : String (compiler-backend-asm-function-body asm "_tl_probe")]
        (and
          (asm-has? body "    cmpb $10, (")
          (asm-has? body "    xorl %esi, %esi\n")
          (asm-lacks? body "    movzbq " "    movzbl ")
          (asm-lacks? body "    cmpq ")))]
    [(Err _) false]))

(define (compiler-backend-cmp-mem-fold-shapes-ok?) : bool
  (compiler-backend-cmp-mem-narrow-phi-copy-fold-ok?))

(define (compiler-backend-float-to-u64-threshold-collection-ok?) : bool
  (let
    [f64 : be_state.CompilerBackendProgramCollections
      (test_support.compiler-backend-collect-instr-collections
        (compiler-backend-program-collections-new)
        (irt.instr "%1 = cast %0 : f64 to u64"))]
    [both : be_state.CompilerBackendProgramCollections
      (test_support.compiler-backend-collect-instr-collections
        f64
        (irt.instr "%2 = cast %0 : f32 to u64"))]
    [floats : be_state.BackendFloatSeq both.floats.items]
    (and
      (= floats.len 2)
      (match (__tl-project-field
        (owned_view.compiler-owned-element-view floats.slots 0)
        ty)
        [(F64) true]
        [_ false])
      (=
        (__tl-project-field (array-ref floats.slots 0) bits)
        4890909195324358656)
      (match (__tl-project-field
        (owned_view.compiler-owned-element-view floats.slots 1)
        ty)
        [(F32) true]
        [_ false])
      (= (__tl-project-field (array-ref floats.slots 1) bits) 1593835520))))

;; A source exercising `array-ref`, used to confirm the lowerer's bounds-check
;; trap reaches the backend as a location-aware `call .L_tl_abort_tl_oob_abort_at`.
(define (compiler-backend-array-access-source) : String
  "(define (get [a : (__tl_dyn-array i64)] [i : i64]) : i64 (array-ref a i))
(define (main) : i64 0)")

(define (compiler-backend-array-access-asm-ok?) : bool
  (asm-ok?
    (mir_text.emit-source (compiler-backend-array-access-source))
    (has "call .L_tl_abort_tl_oob_abort_at")))

;; Fixed-size array set/ref emit-shape coverage. The source takes the
;; fixed array as a parameter; a separate literal source below covers the
;; stack/local fixed-array storage path.
(define (compiler-backend-fixed-array-source) : String
  "(define (use-fixed [a : (Array i64 3)]) : i64
  (begin
    (set! (array-ref a 0) 42)
    (array-ref a 0)))
(define (main) : i64 0)")

(define (compiler-backend-fixed-array-shape-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-fixed-array-source))
    [(Ok asm)
      (and
        (or (asm-has? asm "_tl_use_fixed") (asm-has? asm "_tl_f"))
        ;; The bounds check compares the 64-bit index with the length.
        (asm-has? asm "    cmpq $3, %rdx\n    jae .Lf1_bounds_ok.0.cold\n")
        (asm-lacks? asm "    movl $3, %r11d\n")
        ;; Both aborts are out of line and set their operands up directly.
        (asm-has?
          asm
          ".Lf1_bounds_ok.0.cold:\n    movq %rdx, %rsi\n    movl $3, %edx\n    xorl %ecx, %ecx\n    call .L_tl_abort_tl_oob_abort_at\n"
          ".Lf1_bounds_ok.1.cold:\n    movq %r9, %rsi\n    movl $3, %edx\n    xorl %ecx, %ecx\n    call .L_tl_abort_tl_oob_abort_at\n")
        (asm-lacks? asm "tl_abort_thunk.")
        ;; The index is checked before the value; the scalar element's
        ;; address is formed at the store, inside its operand.
        (asm-has? asm "    movq %r11, (%rax,%r10,8)\n")
        (asm-has? asm "    movq (%rax,%rsi,8), %r12\n")
        (asm-lacks? asm "    leaq (%rax,%r10,8), " "    leaq (%rax,%rsi,8), ")
        (asm-lacks? asm "tl_oob_abort:\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-fixed-array-literal-source) : String
  "(define (main) : i64
  (let
    [a : (Array i64 3) (array 1 2 3)]
    (array-ref a 2)))")

(define (compiler-backend-fixed-array-literal-shape-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-fixed-array-literal-source))
    [(Ok asm)
      (and
        (asm-has? asm "main:\n")
        (=
          (test_support.compiler-backend-string-count asm "    call tl_alloc\n")
          0)
        ;; The located abort is out of line and sets its operands up directly.
        (asm-has?
          asm
          "    jae .Lf1_bounds_ok.0.cold\n"
          ".Lf1_bounds_ok.0.cold:\n    movq %r12, %rsi\n    movl $3, %edx\n    xorl %ecx, %ecx\n    call .L_tl_abort_tl_oob_abort_at\n")
        (asm-lacks? asm "tl_abort_thunk.")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-make-array-source) : String
  "(define (make_u32 [n : u32]) : i64
  (array-length (__tl_make-array i64 n)))
(define (at_i32_max) : i64 (make_u32 2147483647))
(define (past_i32_max) : i64 (make_u32 2147483648))
(define (main) : i64 (make_u32 2))")

(define (compiler-backend-make-array-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-make-array-source))
    [(Ok asm)
      (let
        [body : String (compiler-backend-asm-function-body asm "_tl_make_u32")]
        (and
          (asm-has? asm "main:\n")
          (asm-has?
            body
            "    call tl_alloc_zeroed\n"
            "call tl_oob_abort"
            "make_array_len_ok")
          (>= (test_support.compiler-backend-string-count body "    cmpq ") 2)
          (= (test_support.compiler-backend-string-count body "    cmpl ") 0)))]
    [(Err _) false]))

(define (compiler-backend-region-source) : String
  "(define (string.int->string [value : i64]) : String
  \"41\")
(define (main) : i64
  (with-arena r
    (let
      [s : String (string.int->string 41)]
      (length s))))")

(define (compiler-backend-region-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-region-source))
    [(Ok asm)
      (let
        [calls : bool
          (asm-has?
            asm
            "    call tl_region_mark\n"
            "    call tl_region_reset\n")]
        [runtime : bool
          (and
            (asm-has? asm "tl_region_mark:\n")
            (asm-has? asm "tl_region_reset:\n")
            (asm-has? asm ".L_tl_region_reset_msg:")
            (asm-has? asm "tl_current_arena:\n"))]
        [poison : bool
          (and
            (asm-has? asm ".L_tl_arena_poison_enabled:\n")
            (asm-has? asm "tl_arena_poison_enable:\n")
            (asm-has? asm "    movq $1, .L_tl_arena_poison_enabled(%rip)\n")
            (asm-has? asm ".L_tl_region_reset_drop_newer_retire:\n")
            (asm-has? asm ".L_tl_region_reset_restore_set:\n")
            (asm-has? asm ".L_tl_region_reset_all_unmap:\n")
            (asm-has? asm "    movb $0xA5, %al\n")
            (>=
              (test_support.compiler-backend-string-count asm "    rep stosb\n")
              4))]
        [no-externs : bool
          (asm-lacks?
            asm
            ".extern tl_region_mark\n"
            ".extern tl_region_reset\n")]
        (and calls runtime poison no-externs))]
    [(Err _) false]))

(define (compiler-backend-process-output-source) : String
  "(unsafe (extern (tl_process_output [arg0 : i64]) : i64))
(define (main) : i64 (unsafe (tl_process_output 0)))")

(define (compiler-backend-process-async-source) : String
  "(unsafe (extern (tl_process_start [arg0 : i64]) : i64))
(unsafe (extern (tl_process_wait [arg0 : i64]) : i64))
(define (main) : i64 (+ (unsafe (tl_process_start 0)) (unsafe (tl_process_wait 0))))")

(define (compiler-backend-process-fallback-labels-absent? [asm : (& asm str)]) : bool
  (and
    (and
      (asm-lacks? asm "tl_process_output:\n")
      (asm-lacks? asm "tl_process_start:\n")
      (asm-lacks? asm "tl_process_wait:\n")
      (asm-lacks? asm ".L_tl_process_read_all:\n")
      (asm-lacks? asm ".L_tl_process_exec_marker:")
      (asm-lacks? asm "tmpfile:\n")
      (asm-lacks? asm "_fileno:\n")
      (asm-lacks? asm "_get_osfhandle:\n"))
    (and
      (asm-lacks? asm "fclose:\n")
      (asm-lacks? asm "__p__environ:\n")
      (asm-lacks? asm "    call _lseeki64\n")
      (asm-lacks? asm "    call _read\n"))))

(define (compiler-backend-process-output-fallback-absent-asm-ok? [asm : String]) : bool
  (and
    (compiler-backend-process-fallback-labels-absent? asm)
    (asm-has? asm ".extern tl_process_output\n" "    call tl_process_output\n")
    (asm-lacks? asm "_tl_tl_process_output")))

(define (compiler-backend-process-async-fallback-absent-asm-ok? [asm : String]) : bool
  (and
    (compiler-backend-process-fallback-labels-absent? asm)
    (and
      (asm-has? asm ".extern tl_process_start\n")
      (asm-has? asm ".extern tl_process_wait\n")
      (asm-has? asm "    call tl_process_start\n")
      (asm-has? asm "    call tl_process_wait\n"))
    (asm-lacks? asm "_tl_tl_process_start" "_tl_tl_process_wait")))

(define (compiler-backend-process-fallback-absent-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-process-output-source))
    [(Ok output-asm)
      (match (mir_text.emit-source (compiler-backend-process-async-source))
        [(Ok async-asm)
          (and
            (compiler-backend-process-output-fallback-absent-asm-ok? output-asm)
            (compiler-backend-process-async-fallback-absent-asm-ok? async-asm))]
        [(Err _) false])]
    [(Err _) false]))

(define (compiler-backend-windows-process-fallback-absent-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-process-output-source)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok output-asm)
      (match (mir_text.emit-source-for-target
        (compiler-backend-process-async-source)
        (be_state.CompilerBackendTarget.Windows))
        [(Ok async-asm)
          (and
            (compiler-backend-process-output-fallback-absent-asm-ok? output-asm)
            (compiler-backend-process-async-fallback-absent-asm-ok? async-asm))]
        [(Err _) false])]
    [(Err _) false]))

(define (compiler-backend-env-runtime-source) : String
  "(unsafe (extern (var-exists? [arg0 : String]) : bool (:symbol \"tl_env_var_exists\")))
(unsafe (extern (var-value [arg0 : String]) : String (:symbol \"tl_env_var_value\")))
(unsafe (extern (path-separator) : String))
(define (main) : i64
  (if (unsafe (var-exists? \"TYPELISP_TEST_ENV\"))
    (length (unsafe (var-value \"TYPELISP_TEST_ENV\")))
    (length (unsafe (path-separator)))))")

;; Environment helpers are not emitted as backend asm — `stdlib/env.tl`
;; implements them in TypeLisp. A program that externs the legacy symbols sees
;; them as plain undefined externs, with no backend-emitted allocator or helper
;; definitions and no `getenv`/`strlen` shim calls.
(define (compiler-backend-env-runtime-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-env-runtime-source))
    [(Ok asm)
      (and
        (and
          (asm-has? asm ".extern tl_env_var_exists\n")
          (asm-has? asm ".extern tl_env_var_value\n")
          (asm-has? asm ".extern path_separator\n")
          (asm-lacks? asm "\ntl_alloc:\n"))
        (and
          (asm-lacks? asm "\ntl_env_var_exists:\n")
          (asm-lacks? asm "\ntl_env_var_value:\n")
          (asm-lacks? asm "\npath_separator:\n")
          true))]
    [(Err _) false]))

(define (compiler-backend-windows-env-runtime-ok?) : bool
  (asm-ok?
    (mir_text.emit-source-for-target
      (compiler-backend-env-runtime-source)
      (be_state.CompilerBackendTarget.Windows))
    (has "_tl_start:\n")
    (lacks
      "\ntl_env_var_exists:\n"
      "\ntl_env_var_value:\n"
      "    call getenv\n"
      "    call strlen\n")))

(define (compiler-backend-stdlib-env-runtime-source) : String
  "(module env.test)
(unsafe (extern (env-ffi-getenv [arg0 : (Ptr u8)]) : (Ptr u8) (:symbol \"getenv\")))
(unsafe (extern (env-ffi-strlen [arg0 : (Ptr u8)]) : i64 (:symbol \"strlen\")))
(define (var-exists? [name : (& name str)]) : bool
  (let
    [_ : i64 (length name)]
    (not (ptr-null? (unsafe (env-ffi-getenv (ptr-null : (Ptr u8))))))))
(define (var-value [name : (& name str)]) : String
  (let
    [_ : i64 (length name)]
    (let
      [_ : i64 (unsafe (env-ffi-strlen (ptr-null : (Ptr u8))))]
      \"\")))
(define (path-separator) : String
  (cfg windows \";\" \":\"))
(define (main) : i64
  (let
    [name : String \"TYPELISP_TEST_ENV\"]
    (if (var-exists? name)
      (length (var-value name))
      (length (path-separator)))))")

(define (compiler-backend-stdlib-env-runtime-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (asm-ok?
    (compiler-backend-emit-library-source-for-target
      (compiler-backend-stdlib-env-runtime-source)
      target)
    (has ".extern getenv\n" ".extern strlen\n")
    (lacks
      "\ntl_env_var_exists:\n"
      "\ntl_env_var_value:\n"
      "_tl_env_path_separator:\n"
      "tl_env_path_separator:\n")))

(define (compiler-backend-stdlib-env-runtime-ok?) : bool
  (and
    (compiler-backend-stdlib-env-runtime-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-stdlib-env-runtime-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-append-file-status-ok?) : bool
  (asm-ok?
    (mir_text.emit-source
      "(unsafe (extern (raw-append-file-status [arg0 : String] [arg1 : String]) : i64 (:symbol \"tl_append_file_status\")))
(define (main) : i64 (unsafe (raw-append-file-status \"out.txt\" \"x\")))")
    (lacks ".L_tl_append_file_status:\n")
    (has "    call tl_append_file_status\n" ".extern tl_append_file_status\n")))

(define (compiler-backend-no-public-runtime-symbol?
  [asm : (& asm str)]
  [name : String]) : bool
  (and
    (not
      (let
        [needle (str_cat.str-cat ".globl " name "\n")]
        (asm-has? asm needle)))
    (not
      (let
        [needle (str_cat.str-cat "\n" name ":\n")]
        (asm-has? asm needle)))))

(define (compiler-backend-no-public-io-fs-runtime-symbols? [asm : String]) : bool
  (and
    (and
      (compiler-backend-no-public-runtime-symbol? asm "tl_read_file")
      (compiler-backend-no-public-runtime-symbol? asm "tl_write_file")
      (compiler-backend-no-public-runtime-symbol? asm "tl_file_exists")
      (compiler-backend-no-public-runtime-symbol? asm "tl_read_file_status")
      (compiler-backend-no-public-runtime-symbol? asm "tl_write_file_status")
      (compiler-backend-no-public-runtime-symbol? asm "tl_append_file_status")
      (compiler-backend-no-public-runtime-symbol? asm "tl_file_exists_status")
      (compiler-backend-no-public-runtime-symbol? asm "tl_file_open_status"))
    (and
      (compiler-backend-no-public-runtime-symbol? asm "tl_file_close_status")
      (compiler-backend-no-public-runtime-symbol? asm "tl_file_write_status")
      (compiler-backend-no-public-runtime-symbol? asm "tl_file_flush_status")
      (compiler-backend-no-public-runtime-symbol?
        asm
        "tl_file_read_chunk_status")
      (compiler-backend-no-public-runtime-symbol?
        asm
        "tl_file_read_chunk_bytes")
      (compiler-backend-no-public-runtime-symbol? asm "tl_file_read_chunk_eof")
      (compiler-backend-no-public-runtime-symbol? asm "tl_fs_mkdir_status")
      (compiler-backend-no-public-runtime-symbol?
        asm
        "tl_fs_remove_file_status"))
    (and
      (compiler-backend-no-public-runtime-symbol? asm "tl_fs_remove_dir_status")
      (compiler-backend-no-public-runtime-symbol? asm "tl_fs_rename_status")
      (compiler-backend-no-public-runtime-symbol? asm "tl_fs_process_id")
      (compiler-backend-no-public-runtime-symbol?
        asm
        "tl_fs_current_dir_status")
      (compiler-backend-no-public-runtime-symbol? asm "tl_fs_current_dir")
      (compiler-backend-no-public-runtime-symbol? asm "tl_read_stdin_line")
      (compiler-backend-no-public-runtime-symbol? asm "tl_read_stdin_bytes")
      (compiler-backend-no-public-runtime-symbol? asm "tl_stdin_eof"))
    (compiler-backend-no-public-runtime-symbol? asm "tl_flush_stdout")))

(define (compiler-backend-private-io-fs-runtime-source) : String
  "(unsafe (extern (runtime-read-file [arg0 : (Ptr u8)] [arg1 : i64]) : String (:symbol \".L_tl_read_file\")))
(unsafe (extern (runtime-write-file [arg0 : (Ptr u8)] [arg1 : i64] [arg2 : (Ptr u8)] [arg3 : i64]) : unit (:symbol \".L_tl_write_file\")))
(unsafe (extern (runtime-file-exists? [arg0 : (Ptr u8)] [arg1 : i64]) : bool (:symbol \".L_tl_file_exists\")))
(unsafe (extern (runtime-read-file-status [arg0 : (Ptr u8)] [arg1 : i64]) : i64 (:symbol \".L_tl_read_file_status\")))
(unsafe (extern (runtime-write-file-status [arg0 : (Ptr u8)] [arg1 : i64] [arg2 : (Ptr u8)] [arg3 : i64]) : i64 (:symbol \".L_tl_write_file_status\")))
(unsafe (extern (runtime-append-file-status [arg0 : (Ptr u8)] [arg1 : i64] [arg2 : (Ptr u8)] [arg3 : i64]) : i64 (:symbol \".L_tl_append_file_status\")))
(unsafe (extern (runtime-file-exists-status [arg0 : (Ptr u8)] [arg1 : i64]) : i64 (:symbol \".L_tl_file_exists_status\")))
(unsafe (extern (runtime-file-open-status [arg0 : (Ptr u8)] [arg1 : i64] [arg2 : i64]) : i64 (:symbol \".L_tl_file_open_status\")))
(unsafe (extern (runtime-file-close-status [arg0 : i64]) : i64 (:symbol \".L_tl_file_close_status\")))
(unsafe (extern (runtime-file-write-status [arg0 : i64] [arg1 : (Ptr u8)] [arg2 : i64]) : i64 (:symbol \".L_tl_file_write_status\")))
(unsafe (extern (runtime-file-flush-status [arg0 : i64]) : i64 (:symbol \".L_tl_file_flush_status\")))
(unsafe (extern (runtime-file-read-chunk-status [arg0 : i64] [arg1 : i64]) : i64 (:symbol \".L_tl_file_read_chunk_status\")))
(unsafe (extern (runtime-file-read-chunk-bytes [arg0 : i64]) : String (:symbol \".L_tl_file_read_chunk_bytes\")))
(unsafe (extern (runtime-file-read-chunk-eof [arg0 : i64]) : bool (:symbol \".L_tl_file_read_chunk_eof\")))
(unsafe (extern (runtime-fs-mkdir-status [arg0 : (Ptr u8)] [arg1 : i64]) : i64 (:symbol \".L_tl_fs_mkdir_status\")))
(unsafe (extern (runtime-fs-remove-file-status [arg0 : (Ptr u8)] [arg1 : i64]) : i64 (:symbol \".L_tl_fs_remove_file_status\")))
(unsafe (extern (runtime-fs-remove-dir-status [arg0 : (Ptr u8)] [arg1 : i64]) : i64 (:symbol \".L_tl_fs_remove_dir_status\")))
(unsafe (extern (runtime-fs-rename-status [arg0 : (Ptr u8)] [arg1 : i64] [arg2 : (Ptr u8)] [arg3 : i64]) : i64 (:symbol \".L_tl_fs_rename_status\")))
(unsafe (extern (runtime-fs-process-id) : i64 (:symbol \".L_tl_fs_process_id\")))
(unsafe (extern (runtime-read-stdin-line) : String (:symbol \".L_tl_read_stdin_line\")))
(unsafe (extern (runtime-read-stdin-bytes [arg0 : i64]) : String (:symbol \".L_tl_read_stdin_bytes\")))
(unsafe (extern (runtime-stdin-eof) : bool (:symbol \".L_tl_stdin_eof\")))
(unsafe (extern (runtime-flush-stdout) : unit (:symbol \".L_tl_flush_stdout\")))
(define (main) : i64
  (let
    [path : String \"target/private-runtime.txt\"]
    [data : String \"x\"]
    (begin
      (let [arg0 : (Ptr u8) (unsafe (string-data path))] [arg1 : i64 (length path)] (unsafe (runtime-read-file arg0 arg1)))
      (let [arg0 : (Ptr u8) (unsafe (string-data path))] [arg1 : i64 (length path)] [arg2 : (Ptr u8) (unsafe (string-data data))] [arg3 : i64 (length data)] (unsafe (runtime-write-file arg0 arg1 arg2 arg3)))
      (let [arg0 : (Ptr u8) (unsafe (string-data path))] [arg1 : i64 (length path)] (unsafe (runtime-file-exists? arg0 arg1)))
      (let [arg0 : (Ptr u8) (unsafe (string-data path))] [arg1 : i64 (length path)] (unsafe (runtime-read-file-status arg0 arg1)))
      (let [arg0 : (Ptr u8) (unsafe (string-data path))] [arg1 : i64 (length path)] [arg2 : (Ptr u8) (unsafe (string-data data))] [arg3 : i64 (length data)] (unsafe (runtime-write-file-status arg0 arg1 arg2 arg3)))
      (let [arg0 : (Ptr u8) (unsafe (string-data path))] [arg1 : i64 (length path)] [arg2 : (Ptr u8) (unsafe (string-data data))] [arg3 : i64 (length data)] (unsafe (runtime-append-file-status arg0 arg1 arg2 arg3)))
      (let [arg0 : (Ptr u8) (unsafe (string-data path))] [arg1 : i64 (length path)] (unsafe (runtime-file-exists-status arg0 arg1)))
      (let [arg0 : (Ptr u8) (unsafe (string-data path))] [arg1 : i64 (length path)] (unsafe (runtime-file-open-status arg0 arg1 0)))
      (unsafe (runtime-file-close-status 1))
      (let [arg1 : (Ptr u8) (unsafe (string-data data))] [arg2 : i64 (length data)] (unsafe (runtime-file-write-status 1 arg1 arg2)))
      (unsafe (runtime-file-flush-status 1))
      (unsafe (runtime-file-read-chunk-status 1 8))
      (unsafe (runtime-file-read-chunk-bytes 1))
      (unsafe (runtime-file-read-chunk-eof 1))
      (let [arg0 : (Ptr u8) (unsafe (string-data path))] [arg1 : i64 (length path)] (unsafe (runtime-fs-mkdir-status arg0 arg1)))
      (let [arg0 : (Ptr u8) (unsafe (string-data path))] [arg1 : i64 (length path)] (unsafe (runtime-fs-remove-file-status arg0 arg1)))
      (let [arg0 : (Ptr u8) (unsafe (string-data path))] [arg1 : i64 (length path)] (unsafe (runtime-fs-remove-dir-status arg0 arg1)))
      (let [arg0 : (Ptr u8) (unsafe (string-data path))] [arg1 : i64 (length path)] [arg2 : (Ptr u8) (unsafe (string-data data))] [arg3 : i64 (length data)] (unsafe (runtime-fs-rename-status arg0 arg1 arg2 arg3)))
      (unsafe (runtime-fs-process-id))
      (unsafe (runtime-read-stdin-line))
      (unsafe (runtime-read-stdin-bytes 1))
      (unsafe (runtime-stdin-eof))
      (unsafe (runtime-flush-stdout))
      0)))")

(define (compiler-backend-private-io-fs-runtime-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-private-io-fs-runtime-source)
    target)
    [(Ok asm)
      (and
        (and
          (asm-has? asm ".extern _u2eL_tl_read_file\n")
          (asm-has? asm ".extern _u2eL_tl_write_file\n")
          (asm-has? asm ".extern _u2eL_tl_file_exists\n")
          (asm-has? asm ".extern _u2eL_tl_file_open_status\n")
          (asm-has? asm ".extern _u2eL_tl_fs_mkdir_status\n")
          (asm-has? asm ".extern _u2eL_tl_fs_process_id\n")
          (asm-has? asm ".extern _u2eL_tl_read_stdin_line\n")
          (asm-has? asm ".extern _u2eL_tl_flush_stdout\n"))
        (and
          (asm-lacks? asm ".L_tl_read_file:\n")
          (asm-lacks? asm ".L_tl_write_file:\n")
          (asm-lacks? asm ".L_tl_file_exists:\n")
          (asm-lacks? asm ".L_tl_file_open_status:\n")
          (asm-lacks? asm ".L_tl_fs_mkdir_status:\n")
          (asm-lacks? asm ".L_tl_fs_process_id:\n")
          (asm-lacks? asm ".L_tl_read_stdin_line:\n")
          (asm-lacks? asm ".L_tl_flush_stdout:\n"))
        (compiler-backend-no-public-io-fs-runtime-symbols? asm))]
    [(Err _) false]))

(define (compiler-backend-private-io-fs-runtime-labels-ok?) : bool
  (and
    (compiler-backend-private-io-fs-runtime-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-private-io-fs-runtime-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-public-fs-externs? [asm : (& asm str)]) : bool
  (and
    (and
      (asm-has? asm ".extern tl_fs_process_id\n")
      (asm-has? asm ".extern tl_fs_mkdir_status\n")
      (asm-has? asm ".extern tl_fs_remove_file_status\n")
      (asm-has? asm ".extern tl_fs_remove_dir_status\n"))
    (asm-has? asm ".extern tl_fs_rename_status\n")))

(define (compiler-backend-no-private-fs-runtime? [asm : String]) : bool
  (and
    (and
      (asm-lacks? asm ".L_tl_fs_mkdir_status:\n")
      (asm-lacks? asm ".L_tl_fs_remove_file_status:\n")
      (asm-lacks? asm ".L_tl_fs_remove_dir_status:\n")
      (asm-lacks? asm ".L_tl_fs_rename_status:\n")
      (asm-lacks? asm ".L_tl_fs_process_id:\n")
      (asm-lacks? asm ".globl tl_fs_process_id\n")
      (asm-lacks? asm ".globl tl_fs_mkdir_status\n")
      (asm-lacks? asm "    call _mkdir\n"))
    (asm-lacks?
      asm
      "    call GetCurrentProcessId\n"
      ".L_tl_fs_read_dir_status:\n"
      ".L_tl_fs_read_dir:\n")
    (and
      (asm-lacks? asm ".L_tl_fs_file_kind_status:\n")
      (asm-lacks? asm ".L_tl_fs_file_size_status:\n")
      (asm-lacks? asm ".L_tl_fs_file_size:\n")
      true)))

(define (compiler-backend-fs-runtime-source) : String
  "(unsafe (extern (process-id) : i64 (:symbol \"tl_fs_process_id\")))
(unsafe (extern (mkdir-status [arg0 : String]) : i64 (:symbol \"tl_fs_mkdir_status\")))
(unsafe (extern (remove-file-status [arg0 : String]) : i64 (:symbol \"tl_fs_remove_file_status\")))
(unsafe (extern (remove-dir-status [arg0 : String]) : i64 (:symbol \"tl_fs_remove_dir_status\")))
(unsafe (extern (rename-status [arg0 : String] [arg1 : String]) : i64 (:symbol \"tl_fs_rename_status\")))
(define (main) : i64
  (let
    [dir : String \"target/typelisp-fs\"]
    [artifact : String \"target/typelisp-fs/artifact.o\"]
    [from : String \"target/typelisp-fs/from name\"]
    [to : String \"target/typelisp-fs/to name\"]
    (+ (unsafe (process-id))
      (+ (unsafe (mkdir-status \"target/typelisp-fs\"))
        (+ (unsafe (remove-file-status artifact))
          (+ (unsafe (remove-dir-status dir))
            (unsafe (rename-status from to))))))))")

(define (compiler-backend-fs-runtime-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-fs-runtime-source))
    [(Ok asm)
      (and
        (compiler-backend-public-fs-externs? asm)
        (compiler-backend-no-private-fs-runtime? asm))]
    [(Err _) false]))

(define (compiler-backend-windows-fs-runtime-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-fs-runtime-source)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (and
        (compiler-backend-public-fs-externs? asm)
        (compiler-backend-no-private-fs-runtime? asm))]
    [(Err _) false]))

(define (compiler-backend-fs-read-dir-runtime-removed-ok?) : bool
  (and
    (not
      (compiler-backend-test-runtime-helper-known? ".L_tl_fs_read_dir_status"))
    (not (compiler-backend-test-runtime-helper-known? ".L_tl_fs_read_dir"))))

(define (compiler-backend-fs-metadata-runtime-removed-ok?) : bool
  (and
    (not
      (compiler-backend-test-runtime-helper-known? ".L_tl_fs_file_kind_status"))
    (not
      (compiler-backend-test-runtime-helper-known? ".L_tl_fs_file_size_status"))
    (not (compiler-backend-test-runtime-helper-known? ".L_tl_fs_file_size"))
    true))

(define (compiler-backend-fs-current-dir-source) : String
  "(unsafe (extern (tl_fs_current_dir_status) : i64))
(unsafe (extern (tl_fs_current_dir) : String))
(define (current-dir-status) : i64
  (unsafe (tl_fs_current_dir_status)))
(define (current-dir) : String
  (unsafe (tl_fs_current_dir)))
(define (main) : i64
  (+ (current-dir-status) (length (current-dir))))")

(define (compiler-backend-fs-current-dir-extern-source) : String
  "(unsafe (extern (tl_fs_current_dir_status) : i64))
(unsafe (extern (tl_fs_current_dir) : String))
(define (main) : i64
  (+ (unsafe (tl_fs_current_dir_status)) (length (unsafe (tl_fs_current_dir)))))")

(define (compiler-backend-fs-current-dir-extern-only-source-ok?
  [source : String]) : bool
  (match (mir_text.emit-source source)
    [(Ok asm)
      (and
        (asm-has?
          asm
          ".extern tl_fs_current_dir_status\n"
          ".extern tl_fs_current_dir\n"
          "    call tl_fs_current_dir_status\n")
        (and
          (compiler-backend-no-public-runtime-symbol?
            asm
            "tl_fs_current_dir_status")
          (compiler-backend-no-public-runtime-symbol? asm "tl_fs_current_dir")
          (asm-lacks? asm "getcwd:\n")
          (asm-lacks? asm ".L_tl_fs_mkdir_status:\n")))]
    [(Err _) false]))

(define (compiler-backend-fs-current-dir-extern-only-ok?) : bool
  (and
    (compiler-backend-fs-current-dir-extern-only-source-ok?
      (compiler-backend-fs-current-dir-source))
    (compiler-backend-fs-current-dir-extern-only-source-ok?
      (compiler-backend-fs-current-dir-extern-source))))

(define (compiler-backend-windows-fs-current-dir-extern-only-source-ok?
  [source : String]) : bool
  (match (mir_text.emit-source-for-target
    source
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (and
        (asm-has?
          asm
          ".extern tl_fs_current_dir_status\n"
          ".extern tl_fs_current_dir\n")
        (compiler-backend-no-public-runtime-symbol?
          asm
          "tl_fs_current_dir_status")
        (and
          (compiler-backend-no-public-runtime-symbol? asm "tl_fs_current_dir")
          (asm-lacks? asm "    movq $38, %rax\n")
          (asm-lacks? asm "    syscall")
          (asm-lacks? asm ".L_tl_fs_mkdir_status:\n")))]
    [(Err _) false]))

(define (compiler-backend-windows-fs-current-dir-extern-only-ok?) : bool
  (and
    (compiler-backend-windows-fs-current-dir-extern-only-source-ok?
      (compiler-backend-fs-current-dir-source))
    (compiler-backend-windows-fs-current-dir-extern-only-source-ok?
      (compiler-backend-fs-current-dir-extern-source))))

;; A refutable literal payload match lowers to a payload comparison that
;; branches to the next arm; confirm the resulting CFG reaches valid assembly.
(define (compiler-backend-literal-payload-source) : String
  "(defenum Maybe (None) (Some i64))
(define (classify [m : Maybe]) : i64
  (match m
    [(Some 0) 100]
    [(Some n) n]
    [None 5]))
(define (main) : i64 (classify (Some 0)))")

;; Confirm the refutable literal payload reaches valid assembly: the
;; function compiles and emits a `payload_ok` block (the in-bounds branch of the
;; payload comparison).
(define (compiler-backend-literal-payload-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-literal-payload-source))
    [(Ok asm)
      (and
        (or (asm-has? asm "_tl_classify") (asm-has? asm "_tl_f"))
        (asm-has? asm "_payload_ok"))]
    [(Err _) false]))

(define (compiler-backend-f64-source) : String
  "(define (addf [a : f64] [b : f64]) : f64
  (+ a b))
(define (subf [a : f64] [b : f64]) : f64
  (- a b))
(define (ltf [a : f64] [b : f64]) : bool
  (< a b))
(define (main) : i64
  (if (ltf (subf (addf 1.5 2.5) 1.0) 4.5) 7 9))")

(define (compiler-backend-f64-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-f64-source))
    [(Ok asm)
      (and
        ;; 1.5
        (asm-has? asm "    .quad 4609434218613702656\n")
        (asm-lacks? asm "    .double ")
        (asm-has? asm "    movsd %xmm0, ")
        (asm-has? asm "    movsd %xmm1, ")
        ;; These three leaves are call-free with a frame inside the red zone,
        ;; so the operand is read BELOW %rsp and the prologue moves no stack
        ;; pointer at all. `a < b` is `b above a`, which is false for a NaN.
        (asm-has? asm "    addsd -16(%rsp), %xmm0\n")
        (asm-has? asm "    subsd -16(%rsp), %xmm0\n")
        (asm-has?
          asm
          "    movsd -8(%rsp), %xmm0\n    ucomisd -16(%rsp), %xmm0\n    seta %al\n    movzbl %al, %eax\n"))]
    [(Err _) false]))

(define (compiler-backend-f64-neg-source) : String
  "(define (negf [x : f64]) : f64
  (neg x))
(define (main) : i64
  (if (< (negf 1.5) 0.0) 0 1))")

(define (compiler-backend-f64-neg-object-source) : String
  "(define (negf [x : f64]) : f64
  (neg x))
(define (main) : i64 0)")

(define (compiler-backend-f64-neg-sign-mask-asm-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-f64-neg-source))
    [(Ok asm)
      (and
        (asm-has? asm "    xorpd .L_tl_f64_sign_bit(%rip), %xmm0\n")
        (=
          (test_support.compiler-backend-string-count
            asm
            ".L_tl_f64_sign_bit:\n")
          1)
        (asm-has? asm "    .balign 16\n")
        (asm-has? asm "    .quad -9223372036854775808\n")
        (asm-has? asm "    .quad 0\n")
        (asm-lacks? asm "    movabsq $0x8000000000000000, %rax\n")
        (asm-lacks? asm "    movq %rax, %xmm1\n")
        (asm-lacks? asm "    xorpd %xmm1, %xmm0\n")
        (asm-ok?
          (mir_text.emit-source (compiler-backend-f64-source))
          (lacks ".L_tl_f64_sign_bit")))]
    [(Err _) false]))

(define (compiler-backend-f64-neg-sign-mask-object-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (source_tests.assemble-source-for-target
    (compiler-backend-f64-neg-object-source)
    target)
    [(Ok obj)
      (and
        (string.contains
          (& obj)
          (final_tests.bytes-from-hex "00000000000000800000000000000000"))
        (string.contains (& obj) (final_tests.bytes-from-hex "660f57")))]
    [(Err _) false]))

(define (compiler-backend-f64-neg-sign-mask-object-ok?) : bool
  (and
    (compiler-backend-f64-neg-sign-mask-object-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-f64-neg-sign-mask-object-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-f64-neg-sign-mask-ok?) : bool
  (and
    (compiler-backend-f64-neg-sign-mask-asm-ok?)
    (compiler-backend-f64-neg-sign-mask-object-ok?)))

(define (compiler-backend-f32-neg-source) : String
  "(define (negf [x : f32]) : f32
  (neg x))
(define (main) : i64
  (if (< (negf 1.5) 0.0) 0 1))")

(define (compiler-backend-f32-neg-object-source) : String
  "(define (negf [x : f32]) : f32
  (neg x))
(define (main) : i64 0)")

(define (compiler-backend-f32-neg-sign-mask-asm-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-f32-neg-source))
    [(Ok asm)
      (and
        (asm-has? asm "    xorps .L_tl_f32_sign_bit(%rip), %xmm0\n")
        (=
          (test_support.compiler-backend-string-count
            asm
            ".L_tl_f32_sign_bit:\n")
          1)
        (asm-has? asm "    .balign 16\n")
        (asm-has? asm "    .quad 2147483648\n")
        (asm-has? asm "    .quad 0\n")
        (asm-lacks? asm "    negq ")
        (asm-lacks? asm ".L_tl_f64_sign_bit"))]
    [(Err _) false]))

(define (compiler-backend-f32-neg-sign-mask-object-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (source_tests.assemble-source-for-target
    (compiler-backend-f32-neg-object-source)
    target)
    [(Ok obj)
      (and
        (string.contains
          (& obj)
          (final_tests.bytes-from-hex "00000080000000000000000000000000"))
        ;; `xorps`: every bit as `xorpd` would, one byte shorter.
        (string.contains (& obj) (final_tests.bytes-from-hex "0f57")))]
    [(Err _) false]))

(define (compiler-backend-f32-neg-sign-mask-object-ok?) : bool
  (and
    (compiler-backend-f32-neg-sign-mask-object-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-f32-neg-sign-mask-object-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-f32-neg-sign-mask-ok?) : bool
  (and
    (compiler-backend-f32-neg-sign-mask-asm-ok?)
    (compiler-backend-f32-neg-sign-mask-object-ok?)))

(define (compiler-backend-float-sqrt-source) : String
  "(define (sqrt64 [value : f64]) : f64 (__tl_float_sqrt value))
(define (sqrt32 [value : f32]) : f32 (__tl_float_sqrt value))
(define (main) : i64
  (if (= (sqrt64 4.0) 2.0)
    (if (= (sqrt32 (cast 9.0 : f32)) (cast 3.0 : f32)) 0 1)
    1))")

(define (compiler-backend-float-sqrt-source-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (asm-ok?
    (compiler-backend-emit-stdlib-source-for-target
      "stdlib/math.tl"
      (compiler-backend-float-sqrt-source)
      target
      true)
    (has "    sqrtsd " "    sqrtss ")
    (lacks "__tl_float_sqrt")))

(define (compiler-backend-float-sqrt-source-ok?) : bool
  (and
    (compiler-backend-float-sqrt-source-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-float-sqrt-source-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-float-bitcast-source) : String
  "(define (f64-bits [value : f64]) : u64 (__tl_float_to_bits value))
(define (f32-bits [value : f32]) : u32 (__tl_float_to_bits value))
(define (f64-from [bits : u64]) : f64 (__tl_float_from_bits bits))
(define (f32-from [bits : u32]) : f32 (__tl_float_from_bits bits))
(define (main) : i64
  (if (= (f64-bits (f64-from (cast 0x3ff0000000000000 : u64)))
         (cast 0x3ff0000000000000 : u64))
    (if (= (f32-bits (f32-from (cast 0x3f800000 : u32)))
           (cast 0x3f800000 : u32))
      42
      1)
    1))")

(define (compiler-backend-float-bitcast-source-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (asm-ok?
    (compiler-backend-emit-stdlib-source-for-target
      "stdlib/math.tl"
      (compiler-backend-float-bitcast-source)
      target
      true)
    (has "    movq " "    movd ")
    (lacks "__tl_float_to_bits" "__tl_float_from_bits" "tl_alloc")))

(define (compiler-backend-float-bitcast-source-ok?) : bool
  (and
    (compiler-backend-float-bitcast-source-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-float-bitcast-source-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-literal-float-to-bits-source) : String
  "(module stdlib.math)
(define (f64-to-bits [value : f64]) : u64 (__tl_float_to_bits value))
(define (f32-to-bits [value : f32]) : u32 (__tl_float_to_bits value))
(defstruct FloatBitsRow
  (tail-bits u64)
  (head-bits u64)
  (scale-bits u32)
  (offset-bits u32))
(define (float-bits-row [index : i64]) : FloatBitsRow
  (if (= index 0)
    (FloatBitsRow
      (stdlib.math.f64-to-bits 0.1)
      (stdlib.math.f64-to-bits 0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000005)
      (stdlib.math.f32-to-bits -0.0)
      (stdlib.math.f32-to-bits
        0.000000000000000000000000000000000000000000001))
    (FloatBitsRow
      (stdlib.math.f64-to-bits -0.1)
      (stdlib.math.f64-to-bits -0.000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000005)
      (stdlib.math.f32-to-bits 0.1)
      (stdlib.math.f32-to-bits
        -0.000000000000000000000000000000000000000000001))))
(define (main) : i64
  (let
    [first : FloatBitsRow (float-bits-row 0)]
    [second : FloatBitsRow (float-bits-row 1)]
    (if (= first.tail-bits 0x3fb999999999999a)
      (if (= first.head-bits 0x0000000000000001)
        (if (= first.scale-bits 0x80000000)
          (if (= first.offset-bits 0x00000001)
            (if (= second.tail-bits 0xbfb999999999999a)
              (if (= second.head-bits 0x8000000000000001)
                (if (= second.scale-bits 0x3dcccccd)
                  (if (= second.offset-bits 0x80000001) 42 1)
                  1)
                1)
              1)
            1)
          1)
        1)
      1)))")

(define (compiler-backend-integer-float-bits-source) : String
  "(module stdlib.math)
(define (f64-to-bits [value : f64]) : u64 (__tl_float_to_bits value))
(define (f32-to-bits [value : f32]) : u32 (__tl_float_to_bits value))
(defstruct FloatBitsRow
  (tail-bits u64)
  (head-bits u64)
  (scale-bits u32)
  (offset-bits u32))
(define (float-bits-row [index : i64]) : FloatBitsRow
  (if (= index 0)
    (FloatBitsRow
      0x3fb999999999999a
      0x0000000000000001
      0x80000000
      0x00000001)
    (FloatBitsRow
      0xbfb999999999999a
      0x8000000000000001
      0x3dcccccd
      0x80000001)))
(define (main) : i64
  (let
    [first : FloatBitsRow (float-bits-row 0)]
    [second : FloatBitsRow (float-bits-row 1)]
    (if (= first.tail-bits 0x3fb999999999999a)
      (if (= first.head-bits 0x0000000000000001)
        (if (= first.scale-bits 0x80000000)
          (if (= first.offset-bits 0x00000001)
            (if (= second.tail-bits 0xbfb999999999999a)
              (if (= second.head-bits 0x8000000000000001)
                (if (= second.scale-bits 0x3dcccccd)
                  (if (= second.offset-bits 0x80000001) 42 1)
                  1)
                1)
              1)
            1)
          1)
        1)
      1)))")

(define (compiler-backend-literal-float-to-bits-asm-ok?
  [literal : be_state.ResultCompilerBackend]
  [integer : be_state.ResultCompilerBackend]) : bool
  (match literal
    [(Ok literal-asm)
      (match integer
        [(Ok integer-asm)
          (and
            (string.eq literal-asm integer-asm)
            (asm-lacks? literal-asm ".L_tl_f64_" ".L_tl_f32_"))]
        [(Err _) false])]
    [(Err _) false]))

(define (compiler-backend-literal-float-to-bits-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (and
    (compiler-backend-literal-float-to-bits-asm-ok?
      (compiler-backend-emit-stdlib-source-for-target
        "stdlib/math.tl"
        (compiler-backend-literal-float-to-bits-source)
        target
        false)
      (compiler-backend-emit-stdlib-source-for-target
        "stdlib/math.tl"
        (compiler-backend-integer-float-bits-source)
        target
        false))
    (compiler-backend-literal-float-to-bits-asm-ok?
      (compiler-backend-emit-stdlib-source-opt2-for-target-and-entry
        "stdlib/math.tl"
        (compiler-backend-literal-float-to-bits-source)
        target
        false)
      (compiler-backend-emit-stdlib-source-opt2-for-target-and-entry
        "stdlib/math.tl"
        (compiler-backend-integer-float-bits-source)
        target
        false))))

(define (compiler-backend-literal-float-to-bits-ok?) : bool
  (and
    (compiler-backend-literal-float-to-bits-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-literal-float-to-bits-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-f32-literal-binop-source) : String
  "(define (main) : i64
  (let
    [b : f32 12.0]
    [x : i64 (if (< 11.0 b) 1 0)]
    [y : i64 (if (< b 13.0) 2 0)]
    [z : i64 (if (< (+ 1.0 b) 13.5) 4 0)]
    (+ x (+ y z))))")

(define (compiler-backend-f32-literal-binop-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-f32-literal-binop-source))
    [(Ok asm)
      (and
        ;; 11.0
        (asm-has? asm "    .long 1093664768\n")
        (asm-lacks? asm "    .float ")
        ;; b:f32 stays in its slot; both uses read it directly.
        (asm-has? asm "    ucomiss 8(%rsp), %xmm0\n    jbe .L")
        (asm-has? asm "    addss 8(%rsp), %xmm0\n")
        (asm-lacks? asm "    setb ")
        (asm-lacks? asm "    ucomiss %xmm1, %xmm0\n")
        (asm-lacks? asm "    addss %xmm1, %xmm0\n")
        (asm-lacks? asm "    cvtsd2ss ")
        (asm-lacks? asm "    ucomisd"))]
    [(Err _) false]))

;; Backend-owned replacement for the Rust bool logic codegen checks:
;; `and`/`or` arrive from the lowerer as branches, not eager bytewise ops, and
;; bool equality still uses the comparison/setcc path.
(define (compiler-backend-bool-and-source) : String
  "(define (main) : i64 0)
(defmacro (and [args : bool ...]) : bool
  `(and-from (__and-args ,@args) 0))
(defmacro (and-from [carrier : Expr] [idx : Expr]) : bool
  (match idx
    [(Expr.Int i)
      (match carrier
        [(Expr.Call _ elems)
          (if (>= i (expr-list-length elems))
            (expr-bool true)
            `(if ,(expr-list-nth elems i)
               (and-from ,carrier ,(expr-int (+ i 1)))
               false))]
        [_ (expr-bool true)])]
    [_ (expr-bool true)]))
(define (f [a : bool] [b : bool]) : bool (and a b))")

(define (compiler-backend-bool-or-source) : String
  "(define (main) : i64 0)
(defmacro (or [args : bool ...]) : bool
  `(or-from (__or-args ,@args) 0))
(defmacro (or-from [carrier : Expr] [idx : Expr]) : bool
  (match idx
    [(Expr.Int i)
      (match carrier
        [(Expr.Call _ elems)
          (if (>= i (expr-list-length elems))
            (expr-bool false)
            `(if ,(expr-list-nth elems i)
               true
               (or-from ,carrier ,(expr-int (+ i 1)))))]
        [_ (expr-bool false)])]
    [_ (expr-bool false)]))
(define (f [a : bool] [b : bool]) : bool (or a b))")

(define (compiler-backend-bool-eq-source) : String
  "(define (main) : i64 0)
(define (f [a : bool] [b : bool]) : bool (= a b))")

(define (compiler-backend-bool-not-source) : String
  "(define (main) : i64 0)
(define (f [a : bool]) : bool (not a))")

(define (compiler-backend-negated-compare-branch-source) : String
  "(define (main) : i64 0)
(define (f [a : i64] [b : i64]) : i64
  (if (not (= a b)) 1 2))")

(define (compiler-backend-not-branch-source) : String
  "(define (main) : i64 0)
(define (f [a : bool]) : i64
  (if (not a) 1 2))")

(define (compiler-backend-multi-not-branch-source) : String
  "(define (contains [items : (__tl_dyn-array i64)] [needle : i64]) : bool
  (if (< needle 0)
    (contains items (+ needle 1))
    (let
      [index : i64 0]
      [found : bool false]
      (begin
        (while (not found)
          (if (>= index (array-length items))
            (return false)
            (begin
              (if (= (array-ref items index) needle)
                (set! found true)
                unit)
              (set! index (+ index 1)))))
        true))))")

(define (compiler-backend-negated-compare-branch-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-negated-compare-branch-source))
    [(Ok asm)
      (let
        [body : String (compiler-backend-asm-function-body asm "_tl_f")]
        (and
          (not (string.eq body ""))
          (asm-has? body "    cmpq ")
          (or (asm-has? body "    je ") (asm-has? body "    jne "))
          (asm-lacks?
            body
            "    sete "
            "    setne "
            "    xorq $1, "
            "    testq ")))]
    [(Err _) false]))

(define (compiler-backend-not-branch-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-not-branch-source))
    [(Ok asm)
      (let
        [body : String (compiler-backend-asm-function-body asm "_tl_f")]
        (and
          (not (string.eq body ""))
          (or (asm-has? body "    cmpq $0, ") (asm-has? body "    testq "))
          (or (asm-has? body "    je ") (asm-has? body "    jne "))
          (asm-lacks? body "    xorq $1, ")))]
    [(Err _) false]))

;; The optimizer drops functions a `main` cannot reach, so this mainless
;; fixture emits as library code (#7071).
(define (compiler-backend-multi-not-branch-ok?) : bool
  (match (compiler-backend-emit-source-opt2-for-target-and-entry
    (compiler-backend-multi-not-branch-source)
    (be_state.CompilerBackendTarget.Linux)
    false)
    [(Ok asm)
      (let
        [body : String (compiler-backend-asm-function-body asm "_tl_contains")]
        (and
          (not (string.eq body ""))
          (or (asm-has? body "    cmpq $0, ") (asm-has? body "    testq "))
          (asm-lacks? body "    xorq $1, ")))]
    [(Err _) false]))

(define (compiler-backend-todo-marker) : String
  (str_cat.str-cat "# " "TODO"))

(define (compiler-backend-bool-control-flow-ok?) : bool
  (and
    (and
      (compiler-backend-source-contains?
        (compiler-backend-bool-and-source)
        "    je ")
      (compiler-backend-source-not-contains?
        (compiler-backend-bool-and-source)
        "    andb ")
      (compiler-backend-source-contains?
        (compiler-backend-bool-or-source)
        "    je ")
      (compiler-backend-source-not-contains?
        (compiler-backend-bool-or-source)
        "    orb ")
      (compiler-backend-source-contains?
        (compiler-backend-bool-eq-source)
        "    sete %al\n")
      (compiler-backend-source-not-contains?
        (compiler-backend-bool-and-source)
        (compiler-backend-todo-marker))
      (compiler-backend-source-not-contains?
        (compiler-backend-bool-or-source)
        (compiler-backend-todo-marker))
      (compiler-backend-source-not-contains?
        (compiler-backend-bool-eq-source)
        (compiler-backend-todo-marker)))
    (and
      (compiler-backend-source-contains?
        (compiler-backend-bool-not-source)
        "    xorl $1, %eax\n    movzbl %al, %eax\n    ret\n")
      (compiler-backend-source-not-contains?
        (compiler-backend-bool-not-source)
        "    xorq $1, %rax\n")
      (compiler-backend-source-not-contains?
        (compiler-backend-bool-not-source)
        "    testq %rax, %rax\n    sete %al\n    movzbl %al, %eax\n")
      (and
        (compiler-backend-source-not-contains?
          (compiler-backend-bool-not-source)
          (compiler-backend-todo-marker))
        (compiler-backend-negated-compare-branch-ok?)
        (compiler-backend-not-branch-ok?)
        (compiler-backend-multi-not-branch-ok?)))))

;; Backend-owned scalar instruction emit-shape coverage for stable wide integer
;; forms.
(define (compiler-backend-scalar-wide-source) : String
  "(define (main) : i64 0)
(define (xor64 [a : i64] [b : i64]) : i64 (bit-xor a b))
(define (shl64 [a : i64] [b : i64]) : i64 (shl a b))
(define (shr64 [a : i64] [b : i64]) : i64 (shr a b))")

(define (compiler-backend-scalar-wide-ops-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-scalar-wide-source))
    [(Ok asm)
      (and
        (asm-has? asm "    movq %rdi, %rax\n    xorq %rsi, %rax\n")
        (asm-has?
          (compiler-backend-asm-function-body asm "_tl_shl64")
          "    shlq %cl, %rax\n")
        (asm-has?
          (compiler-backend-asm-function-body asm "_tl_shr64")
          "    sarq %cl, %rax\n")
        (asm-lacks?
          (compiler-backend-asm-function-body asm "_tl_xor64")
          "    orq ")
        (asm-lacks?
          (compiler-backend-asm-function-body asm "_tl_shl64")
          "    orq ")
        (asm-lacks?
          (compiler-backend-asm-function-body asm "_tl_shr64")
          "    orq ")
        (asm-lacks? (compiler-backend-asm-function-body asm "main") "    orq ")
        ;; Leaves without a frame: no addition at all.
        (asm-lacks?
          (compiler-backend-asm-function-body asm "_tl_xor64")
          "    addq ")
        (asm-lacks?
          (compiler-backend-asm-function-body asm "_tl_shl64")
          "    addq ")
        (asm-lacks?
          (compiler-backend-asm-function-body asm "_tl_shr64")
          "    addq ")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-scalar-div-mod-source) : String
  "(define (div64 [a : i64] [b : i64]) : i64 (/ a b))
(define (mod64 [a : i64] [b : i64]) : i64 (% a b))
(define (main) : i64
  (+ (div64 42 6) (mod64 22 7)))")

;; An abort row is a return address and a location; the path header before
;; it names the path's own NUL-terminated bytes. ELF merges paths, and each
;; path's rows get a section headed once. The lookup keeps the header's path
;; and counts its length. Each ELF abort kind's jump has its own section.
(test
  compiler-backend-abort-row-path-and-kind-sections
  (match (mir_text.emit-source (compiler-backend-scalar-div-mod-source))
    [(Ok asm)
      (test.assert-true
        (asm-has?
          asm
          "    .macro .tl_abort_row fn, pc, path, text, location, kind\n    .ifndef \\path\n    .pushsection .rodata.str1.1,\"aMS\",@progbits,1\n\\path:\n    .asciz \"\\text\"\n    .popsection\n    .endif\n"
          ":\n    .tl_abort_row "
          ", .L_tl_abort_path_l"
          "    .section .text..L_tl_abort_tl_div_abort_at,\"ax\",@progbits\n.L_tl_abort_tl_div_abort_at:\n    jmp tl_site_tl_div_abort_at\n"
          "    jb 2b\n    je 5f\n    cmpq $2, %rdi\n    je 8f\n    leaq -4(%r10,%rdi), %rdi\n    addq $4, %r10\n    cmpq %rax, %rdi\n    jne 2b\n4:\n"
          "    movq (%rdi), %rax\n    movq %rax, %r10\n6:\n    cmpb $0, (%r10)\n    je 7f\n    incq %r10\n    jmp 6b\n7:\n    subq %rax, %r10\n    movq %r10, 8(%rdi)\n    call *%r11\n"
          "5:\n    movslq (%r10), %rdi\n    addq %r10, %rdi\n    movq %rdi, 0(%rsp)\n")
        "ELF abort rows follow a path header and split jumps by kind")
      (test.assert-true
        (asm-lacks? asm "movdqu 4(%r10" "    .section .text\n.L_tl_abort_")
        "no ELF abort path header copy or shared .text jump remains")]
    [(Err _) (test.assert-true false "ELF abort-row source emits")])
  (match (mir_text.emit-source-for-target
    (compiler-backend-scalar-div-mod-source)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (test.assert-true
        (asm-has?
          asm
          "    .ifndef \\path\n    .pushsection .rdata,\"dr\"\n\\path:\n    .asciz \"\\text\"\n    .popsection\n    .endif\n"
          "    .pushsection .rdata$TLAS,\"dr\",associative,\\fn\n"
          ".L_tl_abort_table:\n    .endif\n    .ifndef .L_tl_abort_head\\fn\n.L_tl_abort_head\\fn:\n    .long 1, \\path - .\n    .set .L_tl_abort_is\\path\\fn, 1\n    .endif\n    .ifdef .L_tl_abort_is\\path\\fn\n    .long \\pc - ., \\location\n    .set .L_tl_abort_row\\pc, 1\n    .endif\n    .ifndef .L_tl_abort_row\\pc\n    .long 2, \\path - ., \\pc - ., \\location\n    .endif\n"
          "    cmpq $2, %rcx\n    je 8f\n"
          "8:\n    movslq 4(%r10), %rcx\n    leaq 4(%r10,%rcx), %rcx\n    addq $12, %r10\n    cmpq %rax, %rcx\n    jne 2b\n    movslq -12(%r10), %rax\n    leaq -12(%r10,%rax), %rax\n    movq %rax, 32(%rsp)\n    jmp 4b\n"
          "    .section .text\n.L_tl_abort_tl_div_abort_at:\n    jmp tl_site_tl_div_abort_at\n"
          "    movq (%rcx), %rax\n"
          "    movq %r10, 8(%rcx)\n"
          "    movq %rcx, 32(%rsp)\n")
        "COFF function rows follow their COMDAT: the first row's path heads them, other paths' rows carry their own")]
    [(Err _) (test.assert-true false "COFF abort-row source emits")])
  (test.assert-true
    (asm-has?
      (be_debug.compiler-backend-abort-table-prefix
        (be_state.CompilerBackendTarget.Windows)
        false
        false)
      "    .pushsection .rdata$TLAS\\path,\"dr\"\n"
      "    .ifndef .L_tl_abort_head\\path\n.L_tl_abort_head\\path:\n    .long 1, \\path - .\n    .endif\n")
    "an unsectioned COFF object heads each path's .rdata$TLAS section once")
  (test.assert-true
    (asm-has?
      (be_debug.compiler-backend-abort-table-prefix
        (be_state.CompilerBackendTarget.Linux)
        false
        false)
      "    .ifndef .L_tl_abort_key\\path\n    .pushsection .text\n.L_tl_abort_key\\path:\n    .popsection\n    .endif\n    .pushsection tl_abort_sites,\"ao\",@progbits,.L_tl_abort_key\\path\n")
    "an executable ELF object keeps each path's rows in a section of its own")
  (test.assert-true
    (asm-has?
      (be_debug.compiler-backend-abort-table-prefix
        (be_state.CompilerBackendTarget.Linux)
        false
        true)
      "    .pushsection tl_abort_sites,\"ao\",@progbits,.text\n    .balign 4\n    .ifndef .L_tl_abort_table\n.L_tl_abort_table:\n    .endif\n    .ifndef .L_tl_abort_head\\fn\n.L_tl_abort_head\\fn:\n    .long 1, \\path - .\n    .set .L_tl_abort_is\\path\\fn, 1\n    .endif\n    .ifdef .L_tl_abort_is\\path\\fn\n    .long \\pc - ., \\location\n    .set .L_tl_abort_row\\pc, 1\n    .endif\n    .ifndef .L_tl_abort_row\\pc\n    .long 2, \\path - ., \\pc - ., \\location\n    .endif\n")
    "a shared object's one row section heads each function's rows once")
  ;; The location word saturates each field at its boundary.
  (test.assert-true
    (and
      (= (be_debug.compiler-backend-abort-row-location 1048575 4095) 4294967295)
      (= (be_debug.compiler-backend-abort-row-location 1048576 4096) 4294967295)
      (= (be_debug.compiler-backend-abort-row-location 148705 79) 609095759))
    "abort row locations saturate at 20 line and 12 column bits"))

(define (compiler-backend-scalar-div-mod-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-scalar-div-mod-source))
    [(Ok asm)
      (and
        ;; A zero divisor and INT_MIN / -1 share one out-of-line abort;
        ;; INT_MIN still selects the -1 test.
        (asm-has?
          asm
          "    testq %rsi, %rsi\n    je .Lf1_entry.cold\n    cmpq $1, %rax\n    jno .Lmir_l0\n    cmpq $-1, %rsi\n    je .Lf1_entry.cold\n.Lmir_l0:\n    cqto\n    idivq %rsi\n"
          "    testq %rsi, %rsi\n    je .Lf2_entry.cold\n    cmpq $1, %rax\n    jno .Lmir_l1\n    cmpq $-1, %rsi\n    je .Lf2_entry.cold\n.Lmir_l1:\n    cqto\n    idivq %rsi\n    movq %rdx, %r10\n    movq %r10, %rax\n")
        (asm-has?
          asm
          ".Lf1_entry.cold:\n    movq %rsi, %rdx\n    movq %rax, %rsi\n    xorl %ecx, %ecx\n    call .L_tl_abort_tl_div_abort_at\n.L_tl_abort_site_1_div_zero:\n    .tl_abort_row _tl_div64, .L_tl_abort_site_1_div_zero, .L_tl_abort_path_l8_101111008_346299948, \"<source>\", 4142, tl_div_abort_at\n")
        (asm-lacks? asm "tl_abort_thunk.")
        (asm-has? asm ", 4142, tl_div_abort_at\n")
        (asm-lacks? asm "    call tl_div_abort\n" ".globl tl_div_abort\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-constant-divisor-strength-ir) : String
  "function @sdiv3(a=%0:i64) -> i64 vars 2 {
entry:
  %1 = div %0, 3 : i64
  return %1
}
function @smod_prime(a=%0:i64) -> i64 vars 2 {
entry:
  %1 = mod %0, 1000000007 : i64
  return %1
}
function @udiv3(a=%0:u64) -> u64 vars 2 {
entry:
  %1 = div %0, 3 : u64
  return %1
}
function @umod8(a=%0:u64) -> u64 vars 2 {
entry:
  %1 = mod %0, 8 : u64
  return %1
}
function @udiv_high(a=%0:u64) -> u64 vars 2 {
entry:
  %1 = div %0, -2 : u64
  return %1
}")

(define (compiler-backend-constant-divisor-strength-ok?) : bool
  (match (mir_text.emit-program-target-with-mode
    (irt.program (compiler-backend-constant-divisor-strength-ir))
    (Linux)
    (Scalar)
    (ir.compiler-source-spans-empty)
    false)
    [(Ok asm)
      (and
        (asm-has?
          asm
          "    movabsq $6148914691236517206, %rax\n    imulq %rdi\n")
        (asm-has?
          asm
          "    movabsq $-8543223828751151131, %rax\n    imulq %rdi\n")
        (asm-has?
          asm
          "    movabsq $-6148914691236517205, %rax\n    mulq %rdi\n")
        (asm-has? asm "    andl $7, %r10d\n")
        (asm-lacks? asm "    idivq ")
        (asm-lacks? asm "    divq ")
        (asm-lacks? asm "tl_div_abort_at\n")
        (and
          (asm-lacks? asm ".extern tl_div_abort\n" ".globl tl_div_abort\n")
          (not
            (let
              [needle (compiler-backend-todo-marker)]
              (asm-has? asm needle)))))]
    [(Err _) false]))

(define (compiler-backend-shift-guard-source) : String
  "(define (main) : i64 (shl 1 -1))")

;; Keep every scalar shift in this fixture parameterized so backend emission
;; cannot fold away the count guards.  The result/lhs widths deliberately
;; match the count width; this makes the sized test/cmp instructions and the
;; narrow diagnostic normalization observable in each function body.
(define (compiler-backend-scalar-shift-matrix-source) : String
  "(unsafe (extern (shift_matrix_count) : u64 (:symbol \"tl_arg_count\")))
(define (shift_u64_lit [count : u64]) : u64
  (let
    [seed : u64 (cast 1 : u64)]
    [copy : u64 seed]
    (shr copy count)))
(define (shift_si8 [value : i8] [count : i8]) : i8
  (shr value count))
(define (shift_ui8 [value : u8] [count : u8]) : u8
  (shr value count))
(define (shift_si16 [value : i16] [count : i16]) : i16
  (shr value count))
(define (shift_ui16 [value : u16] [count : u16]) : u16
  (shr value count))
(define (shift_si32 [value : i32] [count : i32]) : i32
  (shr value count))
(define (shift_ui32 [value : u32] [count : u32]) : u32
  (shr value count))
(define (shift_si64 [value : i64] [count : i64]) : i64
  (shr value count))
(define (shift_ui64 [value : u64] [count : u64]) : u64
  (shr value count))
(define (main) : i64
  (let
    [a : i64 (cast (shift_si8 (cast 1 : i8) (cast 0 : i8)) : i64)]
    [b : i64 (cast (shift_ui8 (cast 1 : u8) (cast 0 : u8)) : i64)]
    [c : i64 (cast (shift_si16 (cast 1 : i16) (cast 0 : i16)) : i64)]
    [d : i64 (cast (shift_ui16 (cast 1 : u16) (cast 0 : u16)) : i64)]
    [e : i64 (cast (shift_si32 (cast 1 : i32) (cast 0 : i32)) : i64)]
    [f : i64 (cast (shift_ui32 (cast 1 : u32) (cast 0 : u32)) : i64)]
    [g : i64 (shift_si64 (cast 1 : i64) (cast 0 : i64))]
    [h : i64 (cast (shift_ui64 (cast 1 : u64) (cast 0 : u64)) : i64)]
    [i : i64 (cast (shift_u64_lit (unsafe (shift_matrix_count))) : i64)]
    (+ a (+ b (+ c (+ d (+ e (+ f (+ g (+ h i))))))))))")

(define (compiler-backend-shift-count-reg [suffix : (& suffix str)]) : String
  (cond
    [(string.eq suffix "b") "%cl"]
    [(string.eq suffix "w") "%cx"]
    [(string.eq suffix "l") "%ecx"]
    [else "%rcx"]))

(define (compiler-backend-shift-guard-body-ok?
  [body : String]
  [suffix : String]
  [width : String]
  [signed? : bool]
  [extension : String]
  [windows? : bool]) : bool
  (let
    [reg : String (compiler-backend-shift-count-reg suffix)]
    [flag : String
      (if signed?
        "0"
        "1")]
    ;; One unsigned compare catches a negative and a too large count. It
    ;; leaves for the cold part, so the passing path falls through.
    [guard : String
      (str_cat.str-cat
        "    movq "
        (if windows?
          "%rdx"
          "%rsi")
        ", %rcx\n    cmp"
        suffix
        " $"
        width
        ", "
        reg
        "\n    jae ")]
    ;; Abort operands: the extended count and the width. Linux sets the
    ;; signedness and calls the abort in line; Win64 leaves what a shared
    ;; thunk can set to the thunk, whose name spells the operands: `01` is a
    ;; literal, `09` is %r9, and the last word is the flag.
    [abort-args : String
      (cond
        [(not windows?)
          (str_cat.str-cat
            (if (string.eq extension "")
              "    movq %rcx, %rsi\n"
              (str_cat.str-cat extension "\n"))
            "    movl $"
            width
            ", %edx\n    "
            (if signed?
              "xorl %ecx, %ecx"
              "movl $1, %ecx")
            "\n    call .L_tl_abort_tl_shift_abort_at\n")]
        [(and (string.eq extension "") (not signed?))
          (str_cat.str-cat
            "    call tl_abort_thunk.s.at.00080002010000000000000000000000.01080008000000000000000000000040.0108000900000000000000000000000"
            flag
            "\n")]
        [else
          (str_cat.str-cat
            (if (string.eq extension "")
              "    movq %rcx, %rdx"
              extension)
            "\n    movl $"
            width
            ", %r8d\n    call tl_abort_thunk.s.at.0108000900000000000000000000000"
            flag
            "\n")])]
    (and
      (> (string.string-length body) 0)
      (asm-has?
        body
        guard
        (str_cat.str-cat ".cold:\n" abort-args ".L_tl_abort_site_")
        ", tl_shift_abort_at\n")
      ;; A single guard, whatever the signedness.
      (= (test_support.compiler-backend-string-count body "    cmp") 1)
      (asm-lacks? body "    test"))))

(define (compiler-backend-scalar-shift-matrix-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-scalar-shift-matrix-source)
    target)
    [(Ok asm)
      (let
        [literal : String
          (compiler-backend-asm-function-body asm "_tl_shift_u64_lit")]
        [si8 : String (compiler-backend-asm-function-body asm "_tl_shift_si8")]
        [ui8 : String (compiler-backend-asm-function-body asm "_tl_shift_ui8")]
        [si16 : String
          (compiler-backend-asm-function-body asm "_tl_shift_si16")]
        [ui16 : String
          (compiler-backend-asm-function-body asm "_tl_shift_ui16")]
        [si32 : String
          (compiler-backend-asm-function-body asm "_tl_shift_si32")]
        [ui32 : String
          (compiler-backend-asm-function-body asm "_tl_shift_ui32")]
        [si64 : String
          (compiler-backend-asm-function-body asm "_tl_shift_si64")]
        [ui64 : String
          (compiler-backend-asm-function-body asm "_tl_shift_ui64")]
        [windows? : bool (be_facts.compiler-backend-target-windows? target)]
        (and
          ;; All helpers stay on stable direct user symbols so body extraction
          ;; is independent of compact-name slot assignment.
          (and
            (asm-has? asm ".globl _tl_shift_u64_lit\n")
            (asm-has? asm ".globl _tl_shift_si8\n")
            (asm-has? asm ".globl _tl_shift_ui8\n")
            (asm-has? asm ".globl _tl_shift_si16\n")
            (asm-has? asm ".globl _tl_shift_ui16\n")
            (asm-has? asm ".globl _tl_shift_si32\n")
            (asm-has? asm ".globl _tl_shift_ui32\n")
            (asm-has? asm ".globl _tl_shift_si64\n" ".globl _tl_shift_ui64\n"))
          ;; A U64 literal/copy must select the logical right-shift mnemonic.
          (asm-has? literal "    shrq %cl, %r")
          (asm-lacks? literal "    sar")
          (compiler-backend-shift-guard-body-ok?
            si8
            "b"
            "8"
            true
            (if windows?
              "    movsbq %cl, %rdx"
              "    movsbq %cl, %rsi")
            windows?)
          (compiler-backend-shift-guard-body-ok?
            ui8
            "b"
            "8"
            false
            (if windows?
              "    movzbl %cl, %edx"
              "    movzbl %cl, %esi")
            windows?)
          (compiler-backend-shift-guard-body-ok?
            si16
            "w"
            "16"
            true
            (if windows?
              "    movswq %cx, %rdx"
              "    movswq %cx, %rsi")
            windows?)
          (compiler-backend-shift-guard-body-ok?
            ui16
            "w"
            "16"
            false
            (if windows?
              "    movzwl %cx, %edx"
              "    movzwl %cx, %esi")
            windows?)
          (compiler-backend-shift-guard-body-ok?
            si32
            "l"
            "32"
            true
            (if windows?
              "    movslq %ecx, %rdx"
              "    movslq %ecx, %rsi")
            windows?)
          (compiler-backend-shift-guard-body-ok?
            ui32
            "l"
            "32"
            false
            (if windows?
              "    movl %ecx, %edx"
              "    movl %ecx, %esi")
            windows?)
          (compiler-backend-shift-guard-body-ok? si64 "q" "64" true "" windows?)
          (compiler-backend-shift-guard-body-ok?
            ui64
            "q"
            "64"
            false
            ""
            windows?)))]
    [(Err _) false]))

(define (compiler-backend-scalar-shift-matrix-ok?) : bool
  (and
    (compiler-backend-scalar-shift-matrix-target-ok?
      be_state.CompilerBackendTarget.Linux)
    (compiler-backend-scalar-shift-matrix-target-ok?
      be_state.CompilerBackendTarget.Windows)))

(define (compiler-backend-shift-guard-ok?) : bool
  ;; `main` returns the shift, so contextual typing keeps this literal shift
  ;; at i64/width64 (the discarded-expression integration fixture is width32).
  (match (mir_text.emit-source (compiler-backend-shift-guard-source))
    [(Ok asm)
      (and
        (asm-has? asm "    movq $-1,")
        ;; One unsigned compare catches a negative and a too large count.
        (asm-has?
          asm
          "    cmpq $64, %rcx\n    jae .Lf1_entry.cold\n    movq %rax, %r10\n    shlq %cl, %r10\n")
        (asm-has?
          asm
          ".Lf1_entry.cold:\n    movq %rcx, %rsi\n    movl $64, %edx\n    xorl %ecx, %ecx\n    call .L_tl_abort_tl_shift_abort_at\n.L_tl_abort_site_1_shift:\n    .tl_abort_row main, .L_tl_abort_site_1_shift, .L_tl_abort_path_l8_101111008_346299948, \"<source>\", 4123, tl_shift_abort_at\n")
        (asm-lacks? asm "tl_abort_thunk.")
        (asm-lacks? asm ".globl tl_shift_abort\n")
        (asm-lacks? asm ".L_tl_shift_msg:")
        (asm-lacks? asm "    shlq $-1, %rax\n")
        (asm-lacks? asm "    call tl_shift_abort\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-global-compare-types) : regalloc.CompilerRegVarTypes
  (regalloc.compiler-reg-var-types-empty))

(define (compiler-backend-global-compare-program) : ir.CompilerIrProgram
  (Program
    (compiler-backend-test-two-i64-globals "g_next" 1 "g_cap" 1024)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (ci.intern "main")
        (ir.compiler-ir-param-seq-empty)
        (I64)
        3
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "entry")
            (irt.instrs
              "%1 = load &@g_next : i64
               %2 = load &@g_cap : i64
               %0 = ge %1, %2 : bool
               branch %0, full, ok"))
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "full")
            (compiler-backend-test-instr-seq-prepend
              (Return (Some (I64 1)))
              (ir.compiler-ir-instr-seq-empty)))
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "ok")
            (compiler-backend-test-instr-seq-prepend
              (Return (Some (I64 42)))
              (ir.compiler-ir-instr-seq-empty))))
        Ordinary
        false)
      (ir.compiler-ir-function-seq-empty))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-global-compare-branch-ok?) : bool
  (match (mir_text.emit-program-linux (compiler-backend-global-compare-program))
    [(Ok asm)
      (and
        ;; Each cell is read once, the second one by the compare itself.
        (asm-has?
          asm
          "    movq _tl_g_next(%rip), %rcx\n    cmpq %rcx, _tl_g_cap(%rip)\n    j")
        ;; Either arm may follow it.
        (or
          (asm-has? asm "    jg .Lf1_ok\n")
          (asm-has? asm "    jle .Lf1_full\n"))
        ;; A full-word compare, not the byte one the `bool` result type would
        ;; suggest.
        (asm-lacks? asm "    cmpb "))]
    [(Err _) false]))

(define (compiler-backend-global-compare-width-ok?) : bool
  (compiler-backend-global-compare-branch-ok?))

(define (compiler-backend-f64-abi-source) : String
  "(define (main) : i64 0)
(define (half [x : f64]) : f64 (/ x 2.0))
(define (callhalf [x : f64]) : f64 (half x))
(define (second [n : i64] [x : f64]) : f64 x)")

(define (compiler-backend-f64-abi-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-f64-abi-source))
    [(Ok asm)
      (and
        ;; Red-zone frame slots in call-free leaves. The second parameter of
        ;; `second` is the first float, so it arrives in %xmm0; its unused
        ;; integer parameter needs no slot.
        (asm-has? asm "_tl_second:\n    movsd %xmm0, -8(%rsp)\n")
        (asm-lacks? asm "    movsd %xmm1, -8(%rsp)\n")
        (asm-has? asm "    divsd -16(%rsp), %xmm0\n")
        (or
          (compiler-backend-call-or-jmp-ok? asm "_tl_half")
          (compiler-backend-call-or-jmp-ok? asm "_tl_callhalf")
          (compiler-backend-call-or-jmp-ok? asm "_tl_f"))
        (asm-has? asm "    movsd %xmm0, ")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle)))
        (asm-lacks? asm "    divsd %xmm1, %xmm0\n"))]
    [(Err _) false]))

;; Windows Internal f64 calls use six positional registers, reserve no shadow
;; space before the seventh argument, and return f64 in XMM0.
(define (compiler-backend-win64-f64-abi-source) : String
  "(define (sum7
  [a : f64]
  [b : f64]
  [c : f64]
  [d : f64]
  [e : f64]
  [f : f64]
  [g : f64]) : f64
  (+ a b c d e f g))

(define (call7 [x : f64]) : f64
  (+ 0.0 (sum7 x 2.0 3.0 4.0 5.0 6.0 7.0)))

(define (main) : i64
  (if (< (call7 1.0) 29.0) 42 0))")

(define (compiler-backend-win64-f64-abi-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-win64-f64-abi-source)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (let
        [callee : String (compiler-backend-asm-function-body asm "_tl_sum7")]
        [caller : String (compiler-backend-asm-function-body asm "_tl_call7")]
        (and
          (asm-has? callee "    movsd %xmm0, 0(%rsp)\n")
          (asm-has? callee "    movsd %xmm1, 8(%rsp)\n")
          (asm-has? callee "    movsd %xmm2, 16(%rsp)\n")
          (asm-has? callee "    movsd %xmm3, 24(%rsp)\n")
          (asm-has? callee "    movsd %xmm4, 32(%rsp)\n")
          (asm-has? callee "    movsd %xmm5, 40(%rsp)\n")
          (asm-has? callee "    subq $104, %rsp\n")
          ;; Entry copies preserve XMM0-5 and the nonvolatile XMM6 family;
          ;; the seventh argument is read just above the return address.
          (asm-has? callee "    addsd 112(%rsp), %xmm0\n")
          (asm-has?
            caller
            "    movsd 48(%rsp), %xmm4\n"
            "    movsd 56(%rsp), %xmm5\n"
            "    movq 64(%rsp), %rax\n    movq %rax, 0(%rsp)\n"
            "    call _tl_sum7\n"
            "    movsd %xmm0, 72(%rsp)\n")
          (asm-lacks?
            asm
            "too many call args"
            "    syscall"
            "    movsd 16(%rbp), %xmm0\n"
            "    movq %r11, 0(%rsp)\n")
          (not
            (let
              [needle (compiler-backend-todo-marker)]
              (asm-has? asm needle)))))]
    [(Err _) false]))

(define (compiler-backend-register-f64-aggregate-source) : String
  "(defstruct PairF64 (x f64) (y f64))
(defstruct MixIF (i i64) (f f64))
(define global-pair : PairF64 (PairF64 1.0 2.0))
(define (make-pair [x : f64] [y : f64]) : PairF64
  (PairF64 x y))
(define (sum-pair [p : PairF64]) : f64
  (+ p.x p.y))
(define (mixed [m : MixIF]) : f64
  m.f)
(define (main) : i64
  (begin
    (set! global-pair (make-pair 3.0 4.0))
    (if (= (+ (sum-pair global-pair) (mixed (MixIF 5 6.0))) 13.0)
      42
      0)))")

(define (compiler-backend-register-f64-aggregate-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-register-f64-aggregate-source)
    target)
    [(Ok asm)
      (and
        (and
          (asm-has? asm "    movsd ")
          (asm-has? asm "%xmm0")
          (asm-has? asm "%xmm1")
          (asm-has? asm "    call ")
          (asm-lacks? asm "    movsd %rax")
          (asm-lacks? asm "    movsd %rdx")
          (asm-lacks? asm ", %rax\n    movsd")
          (asm-lacks? asm ", %rdx\n    movsd"))
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-register-f64-aggregate-ok?) : bool
  (and
    (compiler-backend-register-f64-aggregate-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-register-f64-aggregate-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-register-f32-aggregate-source) : String
  "(defstruct Vec2F32 (x f32) (y f32))
(defstruct MixUF (tag u32) (value f32))
(define global-vec : Vec2F32 (Vec2F32 1.0 2.0))
(define (make-vec [x : f32] [y : f32]) : Vec2F32
  (Vec2F32 x y))
(define (sum-vec [v : Vec2F32]) : f32
  (+ v.x v.y))
(define (choose-vec [take-left : bool]) : Vec2F32
  (if take-left
    (Vec2F32 1.25 2.75)
    (Vec2F32 9.0 10.0)))
(define (mixed [m : MixUF]) : f32
  m.value)
(define (main) : i64
  (begin
    (set! global-vec (make-vec 3.5 4.5))
    (if (= (+ (sum-vec global-vec) (sum-vec (choose-vec true))) 12.0)
      (cast (mixed (MixUF (cast 5 : u32) 6.0)) : i64)
      0)))")

(define (compiler-backend-register-f32-aggregate-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-register-f32-aggregate-source)
    target)
    [(Ok asm)
      (and
        (asm-has? asm "    movd %xmm1, %eax\n")
        (asm-has? asm "    movd %r8d, %xmm0\n")
        (asm-has? asm "    movsd ")
        (asm-has? asm "%xmm0")
        (asm-has? asm "    call ")
        ;; The second field is the high half of the word.
        (asm-has?
          asm
          "    shrq $32, %r8\n    movd %r8d, %xmm0\n    movss %xmm0, ")
        (asm-lacks? asm "unsupported bitcast")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle)))
        (asm-lacks? asm "    movsd %rax" "    movsd %rdx"))]
    [(Err _) false]))

(define (compiler-backend-register-f32-aggregate-ok?) : bool
  (and
    (compiler-backend-register-f32-aggregate-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-register-f32-aggregate-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

;; A SysV call with seven integer args does not reject as "too many
;; call args". Source-level numeric literals are lowered into locals before
;; call-arg emission, so the 7th and 8th args still exercise the variable
;; stack-store path while `add8` reads them back from 16(%rbp)/24(%rbp).
(define (compiler-backend-stack-add-call-ok? [asm : String]) : bool
  (or (asm-has? asm "    call _tl_add8") (asm-has? asm "    call _tl_f")))

(define (compiler-backend-stack-mix-call-ok? [asm : String]) : bool
  (or (asm-has? asm "    call _tl_mix") (asm-has? asm "    call _tl_f")))

(define (compiler-backend-stack-int-args-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-stack-int-args-source))
    [(Ok asm)
      ;; Under FPO the outgoing stack-arg area is reserved once in the
      ;; prologue (no per-call `subq $16`/`addq $16`); both stack args are
      ;; stored to 0(%rsp)/8(%rsp). `_tl_add8` is a call-free leaf, so T1-6 (a)
      ;; leaves its %rsp at the entry value and its incoming stack args sit at
      ;; 8/16(%rsp) -- the caller's frame, one word past the return address --
      ;; while its own spills go BELOW %rsp. The incoming-arg checks stay scoped
      ;; to the _tl_add8 body: `main` uses the same small numeric slots for its
      ;; own locals, so a whole-program `not` check would spuriously trip.
      ;; Both stack args load straight into their homes, registers that no
      ;; incoming argument uses.
      (let
        [callee : String (compiler-backend-asm-function-body asm "_tl_add8")]
        (and
          (asm-lacks? asm "too many call args")
          (asm-has? asm "    movq %rax, 0(%rsp)\n" "    movq %rax, 8(%rsp)\n")
          (compiler-backend-stack-add-call-ok? asm)
          (asm-has?
            callee
            "    movq 8(%rsp), %rax\n"
            "    movq 16(%rsp), %rdx\n")
          (asm-lacks?
            callee
            "    movq 8(%rsp), %r8\n"
            "    movq 16(%rsp), %r8\n")))]
    [(Err _) false]))

;; A SysV call with ten f64 args uses xmm0..xmm7 then spills two on the
;; stack through a scavenged GP bit-copy; the callee reads them back via movsd
;; from the incoming stack slots.
(define (compiler-backend-stack-f64-args-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-stack-f64-args-source))
    [(Ok asm)
      (and
        (asm-lacks? asm "too many call args")
        ;; FPO reserves the outgoing stack-arg area in the prologue (no
        ;; per-call `subq $16`); the two spilled f64 args go to 0/8(%rsp) via GP
        ;; bit-copies. `_tl_sum10` is a call-free leaf, so T1-6 (a) leaves its
        ;; %rsp at the entry value and it reads its incoming f64 stack args at
        ;; 8/16(%rsp) instead of positive 16/24(%rbp), the
        ;; second one inside the addition.
        (asm-has? asm "    movq %rax, 0(%rsp)\n")
        (asm-has? asm "    movq %rax, 8(%rsp)\n")
        (asm-has?
          (compiler-backend-asm-function-body asm "_tl_sum10")
          "    movsd 8(%rsp), %xmm0\n    addsd 16(%rsp), %xmm0\n"))]
    [(Err _) false]))

;; A mixed call spilling one int and one f64 keeps the integer and float
;; register banks independent and uses the right scratch register for each
;; spilled arg.
(define (compiler-backend-stack-mixed-args-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-stack-mixed-args-source))
    [(Ok asm)
      (and
        (asm-lacks? asm "too many call args")
        (asm-has? asm "    movq %rax, 0(%rsp)\n" "    movq %rax, 8(%rsp)\n")
        (compiler-backend-stack-mix-call-ok? asm))]
    [(Err _) false]))

;; Windows Internal calls reserve no shadow space, pass six words in
;; registers, and place the seventh/eighth words at 0/8(%rsp). The callee's
;; frame-homed stack args are entry copies through %rax.
(define (compiler-backend-stack-windows-args-ok?) : bool
  (asm-ok?
    (mir_text.emit-source-for-target
      (compiler-backend-stack-int-args-source)
      (be_state.CompilerBackendTarget.Windows))
    (lacks "too many call args")
    (has
      "    call _tl_add8\n"
      "    movq %rax, 0(%rsp)\n"
      "    movq %rax, 8(%rsp)\n"
      "    movq 56(%rsp), %rsi\n"
      "    movq 64(%rsp), %rdi\n"
      "_tl_add8:\n"
      "    movq 8(%rsp), %rax\n"
      "    movq 16(%rsp), %rdx\n")))

(define (compiler-backend-i64-type-list8) : ast.AstTypeList
  (let
    [out : ast.AstTypeList (ast.ast-type-list-with-capacity 8)]
    (for [i (iterator.range 0 8)]
      (ast.ast-type-list-push
        (&mut out)
        (ast.ast-node-pool-reader-type-push (& (I64)))))
    out))

(define (compiler-backend-i64-immediate-call-args8) : ir.CompilerIrCallArgs
  (ir.compiler-ir-call-args-from-seq
    (&
      (ir.compiler-ir-value-seq-prepend
        (& (I64 1))
        (&
          (ir.compiler-ir-value-seq-prepend
            (& (I64 2))
            (&
              (ir.compiler-ir-value-seq-prepend
                (& (I64 3))
                (&
                  (ir.compiler-ir-value-seq-prepend
                    (& (I64 4))
                    (&
                      (ir.compiler-ir-value-seq-prepend
                        (& (I64 5))
                        (&
                          (ir.compiler-ir-value-seq-prepend
                            (& (I64 6))
                            (&
                              (ir.compiler-ir-value-seq-prepend
                                (& (I64 7))
                                (&
                                  (ir.compiler-ir-value-seq-prepend
                                    (& (I64 8))
                                    (& (ir.compiler-ir-value-seq-empty))))))))))))))))))))

(define (compiler-backend-stack-args-ok?) : bool
  (and
    (compiler-backend-stack-int-args-ok?)
    (compiler-backend-stack-f64-args-ok?)
    (compiler-backend-stack-mixed-args-ok?)
    (compiler-backend-stack-windows-args-ok?)))

(define (compiler-backend-asm-function-body
  [asm : (& asm str)]
  [symbol : String]) : String
  (let
    [label : String (str_cat.str-cat symbol ":\n")]
    [start : i64 (backend.compiler-backend-string-find-from asm label 0)]
    (if (< start 0)
      ""
      (let
        [body-start : i64 (+ start (string.string-length label))]
        [plain-next : i64
          (backend.compiler-backend-string-find-from asm "\n.globl " body-start)]
        [indented-next : i64
          (backend.compiler-backend-string-find-from
            asm
            "\n    .globl "
            body-start)]
        [next : i64
          (if (< plain-next 0)
            indented-next
            (if (and (>= indented-next 0) (< indented-next plain-next))
              indented-next
              plain-next))]
        [body-end : i64
          (if (< next 0)
            (string.string-length asm)
            next)]
        (string.substring asm body-start (- body-end body-start))))))

(define (compiler-backend-direct-tail-call-reg0
  [target : be_state.CompilerBackendTarget]) : String
  (if (be_facts.compiler-backend-target-windows? target)
    "%rcx"
    "%rdi"))

(define (compiler-backend-direct-tail-call-reg1
  [target : be_state.CompilerBackendTarget]) : String
  (if (be_facts.compiler-backend-target-windows? target)
    "%rdx"
    "%rsi"))

(define (compiler-backend-direct-tail-call-identity-elided?
  [target : be_state.CompilerBackendTarget]
  [asm : String]) : bool
  (let
    [body : String (compiler-backend-asm-function-body asm "_tl_step")]
    [reg0 : String (compiler-backend-direct-tail-call-reg0 target)]
    [reg1 : String (compiler-backend-direct-tail-call-reg1 target)]
    (and
      (asm-has? body "    jmp _tl_finish\n")
      (asm-lacks? body "    call _tl_finish\n")
      (asm-lacks? body (str_cat.str-cat "    movq " reg0 ", "))
      (asm-lacks? body (str_cat.str-cat "    movq " reg1 ", "))
      (asm-lacks? body "(%rbp)" "(%rsp)"))))

(define (compiler-backend-direct-tail-call-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-direct-tail-call-source)
    target)
    [(Ok asm)
      (and
        (asm-has? asm "    jmp _tl_finish\n")
        (asm-lacks? asm "    call _tl_finish\n")
        (compiler-backend-direct-tail-call-identity-elided? target asm))]
    [(Err _) false]))

(define (compiler-backend-direct-tail-call-i64-moves-ok?
  [source : String]
  [target : be_state.CompilerBackendTarget]
  [moves : String]) : bool
  ;; The changed arguments go from register to register: no frame, no slot.
  (match (mir_text.emit-source-for-target source target)
    [(Ok asm)
      (asm-has?
        (compiler-backend-asm-function-body asm "_tl_step")
        (str_cat.str-cat "_entry:\n" moves "    jmp _tl_finish\n"))]
    [(Err _) false]))

;; Arguments that are already in their registers need no move: the jump is the
;; whole function, so no float passes through the stack.
(define (compiler-backend-direct-tail-call-f64-only-jumps?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-direct-tail-call-f64-source)
    target)
    [(Ok asm)
      (asm-has?
        (compiler-backend-asm-function-body asm "_tl_stepf")
        "_entry:\n    jmp _tl_finishf\n")]
    [(Err _) false]))

(define (compiler-backend-direct-tail-call-stack-slot
  [target : be_state.CompilerBackendTarget]) : String
  ;; Both words are read before either is written, and there is no frame.
  ;; Neither target reserves an Internal shadow. On Linux `_tl_start` is
  ;; function 0.
  (str_cat.str-cat
    (match target
      [(Linux) ".Lf2"]
      [(Windows) ".Lf1"])
    "_entry:\n    movq 16(%rsp), %rax\n    movq 8(%rsp), %r10\n    movq %r10, 16(%rsp)\n    movq %rax, 8(%rsp)\n    jmp _tl_finishstack\n"))

(define (compiler-backend-direct-tail-call-stack-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-direct-tail-call-stack-source)
    target)
    [(Ok asm)
      (and
        (asm-has? asm "    jmp _tl_finishstack\n")
        (asm-lacks? asm "    call _tl_finishstack\n" "    pushq %r11\n")
        (let
          [needle (compiler-backend-direct-tail-call-stack-slot target)]
          (asm-has? asm needle)))]
    [(Err _) false]))

(define (compiler-backend-direct-tail-call-mixed-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-direct-tail-call-mixed-source)
    target)
    [(Ok asm)
      (let
        [body : String (compiler-backend-asm-function-body asm "_tl_stepmixed")]
        ;; Every argument, the stack words too, is already in its place.
        (asm-has? body "_entry:\n    jmp _tl_finishmixed\n"))]
    [(Err _) false]))

;; Authored IR bypasses the lowering tail-call guard. Frame-address provenance
;; must also protect every backend jump path, including register-only arguments.
(define (compiler-backend-frame-tail-program [route : i64]) : ir.CompilerIrProgram
  (let
    [reader-id : i64 (ci.intern "frame_reader")]
    [pointer-type : ast.AstType (ast.ast-ty-ptr (& (ast.AstType.I64)))]
    [reader-types : ast.AstTypeList
      (ast.ast-type-cons (& pointer-type) (& (ast.ast-type-list-new)))]
    [callee-type : ast.AstType
      (ast.ast-ty-func
        (ast.ast-type-list-slice (& reader-types) 0)
        (& (ast.AstType.I64)))]
    [tail : ir.CompilerIrInstr
      (if (= route 2)
        (ir.ir-tail-call-indirect
          (ir.CompilerIrValue.Var 0)
          (ir.CompilerIrCallArgs.One (ir.CompilerIrValue.Var 4))
          (ast.AstType.I64))
        (ir.CompilerIrInstr.TailCall
          reader-id
          (ir.CompilerIrCallArgs.One (ir.CompilerIrValue.Var 4))
          (ast.AstType.I64)))]
    [prefix : ir.CompilerIrInstrSeq
      (irt.instrs
        "%1 = mov 42 : i64
                   %2 = lend %1 : i64
                   %3 = cast %2 : u64 to u64
                   %4 = gep %3, 0 : u8")]
    [body : ir.CompilerIrInstrBuilder (ir.compiler-ir-instr-builder-new)]
    [_body : unit
      (begin
        (ir.compiler-ir-instr-builder-append-seq-range!
          (&mut body)
          (&mut prefix)
          0
          4)
        (ir.compiler-ir-instr-builder-push! (&mut body) tail))]
    [caller : ir.CompilerIrFunction
      (ir.CompilerIrFunction.Function
        (ci.intern "frame_tail")
        (ir.compiler-ir-param-seq-prepend
          (ir.CompilerIrParam.Param "callback" callee-type 0)
          (ir.compiler-ir-param-seq-empty))
        (ast.AstType.I64)
        5
        (let
          [cons-builder (ir.compiler-ir-block-builder-new)]
          (ir.compiler-ir-block-builder-push!
            (&mut cons-builder)
            (ir.CompilerIrBlock.Block
              (ci.intern "entry")
              (ir.compiler-ir-instr-builder-to-seq body)))
          (ir.compiler-ir-block-builder-append-list!
            (&mut cons-builder)
            (ir.compiler-ir-block-list-empty))
          (ir.compiler-ir-block-builder-to-list cons-builder))
        ir.CompilerIrFunctionAbi.Ordinary
        false)]
    [functions : ir.CompilerIrFunctionSeq
      (ir.compiler-ir-function-seq-prepend
        caller
        (ir.compiler-ir-function-seq1
          (ir.CompilerIrFunction.Function
            (ci.intern "main")
            (ir.compiler-ir-param-seq-empty)
            (ast.AstType.I64)
            0
            (irt.blocks "entry:
               return 42")
            ir.CompilerIrFunctionAbi.Ordinary
            false)))]
    [externs : ir.CompilerIrExternSeq (ir.compiler-ir-extern-seq-empty)]
    (if (= route 1)
      (set!
        externs
        (ir.compiler-ir-extern-seq1
          (compiler-backend-non-direct-tail-call-extern
            reader-id
            "frame_reader"
            (ci.intern "tl_frame_reader")
            reader-types
            (ast.AstType.I64)
            (ast.AstExternAbi.C))))
      (set!
        functions
        (ir.compiler-ir-function-seq-prepend
          (ir.CompilerIrFunction.Function
            reader-id
            (ir.compiler-ir-param-seq-prepend
              (ir.CompilerIrParam.Param "value" pointer-type 0)
              (ir.compiler-ir-param-seq-empty))
            (ast.AstType.I64)
            2
            (irt.blocks
              "entry:
                 %1 = load %0 : i64
                 return %1")
            ir.CompilerIrFunctionAbi.Ordinary
            false)
          functions)))
    (ir.CompilerIrProgram.Program
      (ir.compiler-ir-global-seq-empty)
      functions
      externs
      (ir.CompilerIrReturnStorageAuthority.None))))

(define (compiler-backend-frame-tail-target-ok?
  [target : be_state.CompilerBackendTarget]
  [route : i64]) : bool
  (match (mir_text.emit-program-for-target
    (compiler-backend-frame-tail-program route)
    target)
    [(be_state.ResultCompilerBackend.Ok asm)
      (let
        [body : String
          (compiler-backend-asm-function-body asm "_tl_frame_tail")]
        (if (= route 2)
          (and
            (asm-has? body "    call *(%r11)\n")
            (asm-lacks? body "    jmp *"))
          (let
            [callee : String
              (if (= route 1)
                "tl_frame_reader"
                "_tl_frame_reader")]
            (and
              (asm-has? body (str_cat.str-cat "    call " callee "\n"))
              (asm-lacks? body (str_cat.str-cat "    jmp " callee "\n"))))))]
    [(be_state.ResultCompilerBackend.Err _) false]))

(define (compiler-backend-frame-tail-ok?) : bool
  (let
    [route : i64 0]
    (while (< route 3)
      (unless
        (and
          (compiler-backend-frame-tail-target-ok?
            (be_state.CompilerBackendTarget.Linux)
            route)
          (compiler-backend-frame-tail-target-ok?
            (be_state.CompilerBackendTarget.Windows)
            route))
        (return false))
      (set! route (+ route 1)))
    true))

(define (compiler-backend-direct-tail-call-ok?) : bool
  (and
    (compiler-backend-direct-tail-call-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-direct-tail-call-target-ok?
      (be_state.CompilerBackendTarget.Windows))
    (compiler-backend-direct-tail-call-stack-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-direct-tail-call-stack-target-ok?
      (be_state.CompilerBackendTarget.Windows))
    (compiler-backend-direct-tail-call-mixed-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-direct-tail-call-mixed-target-ok?
      (be_state.CompilerBackendTarget.Windows))
    (and
      (compiler-backend-direct-tail-call-i64-moves-ok?
        (compiler-backend-direct-tail-call-reordered-source)
        (be_state.CompilerBackendTarget.Linux)
        "    movq %rsi, %rax\n    movq %rdi, %rsi\n    movq %rax, %rdi\n")
      (compiler-backend-direct-tail-call-i64-moves-ok?
        (compiler-backend-direct-tail-call-reordered-source)
        (be_state.CompilerBackendTarget.Windows)
        "    movq %rdx, %rax\n    movq %rcx, %rdx\n    movq %rax, %rcx\n")
      (compiler-backend-direct-tail-call-i64-moves-ok?
        (compiler-backend-direct-tail-call-duplicated-source)
        (be_state.CompilerBackendTarget.Linux)
        "    movq %rdi, %rsi\n")
      (compiler-backend-direct-tail-call-i64-moves-ok?
        (compiler-backend-direct-tail-call-duplicated-source)
        (be_state.CompilerBackendTarget.Windows)
        "    movq %rcx, %rdx\n")
      (compiler-backend-direct-tail-call-i64-moves-ok?
        (compiler-backend-direct-tail-call-nontrivial-source)
        (be_state.CompilerBackendTarget.Linux)
        "    movl $1, %eax\n    leaq (%rdi,%rax,1), %rdx\n    movq %rdx, %r10\n    movq %r10, %rdi\n")
      (compiler-backend-direct-tail-call-i64-moves-ok?
        (compiler-backend-direct-tail-call-nontrivial-source)
        (be_state.CompilerBackendTarget.Windows)
        "    movl $1, %eax\n    leaq (%rcx,%rax,1), %r10\n    movq %r10, %r11\n    movq %r11, %rcx\n")
      (compiler-backend-direct-tail-call-f64-only-jumps?
        (be_state.CompilerBackendTarget.Linux))
      (compiler-backend-direct-tail-call-f64-only-jumps?
        (be_state.CompilerBackendTarget.Windows)))))

(define (compiler-backend-indirect-tail-call-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-indirect-tail-call-source)
    target)
    [(Ok asm)
      (let
        [body : String (compiler-backend-asm-function-body asm "_tl_step")]
        (and
          (asm-has? body "    movq (%r11), %rax\n    jmp *%rax\n")
          (asm-lacks? body "    call *")))]
    [(Err _) false]))

(define (compiler-backend-indirect-tail-call-stack-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-indirect-tail-call-stack-source)
    target)
    [(Ok asm)
      (let
        [body : String (compiler-backend-asm-function-body asm "_tl_step6")]
        (and (asm-has? body "    call *(%r11)\n") (asm-lacks? body "    jmp *")))]
    [(Err _) false]))

(define (compiler-backend-non-direct-tail-call-extern
  [name-id : i64]
  [name : String]
  [symbol-id : i64]
  [params : ast.AstTypeList]
  [ret : ast.AstType]
  [abi : ast.AstExternAbi]) : ir.CompilerIrExtern
  (Extern
    name-id
    name-id
    name
    (ast.ast-ty-func params (& ret))
    abi
    symbol-id
    (ast.ast-extern-link-input-list-new)
    false
    (ir.CompilerIrReturnStorage.None)
    false
    (ir.CompilerIrGlobalStorage.Word)
    false))

(define (compiler-backend-indirect-tail-call-ok?) : bool
  (and
    (compiler-backend-indirect-tail-call-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-indirect-tail-call-target-ok?
      (be_state.CompilerBackendTarget.Windows))
    (compiler-backend-indirect-tail-call-stack-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-export-symbol-source) : String
  "(define (exported [x : i64]) (:export-symbol \"tl_exported_value\") : i64
  (+ x 1))
(define (main) : i64
  (exported 41))")

(define (compiler-backend-export-symbol-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-export-symbol-source))
    [(Ok asm)
      (and
        (asm-has? asm ".globl tl_exported_value\n")
        (asm-has? asm "tl_exported_value:\n")
        (compiler-backend-call-or-jmp-ok? asm "tl_exported_value")
        (asm-lacks? asm ".extern tl_exported_value\n")
        (asm-lacks? asm ".globl _tl_exported\n")
        (asm-lacks? asm "_tl_exported:\n")
        (asm-has? asm "main:\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-export-symbol-fixed-fault-source) : String
  "(unsafe (extern (tl_oob_abort) : never (:safe)))
(define (oob-abort) (:export-symbol \"tl_oob_abort\") : never
  (tl_oob_abort))
(define (main) : i64 0)")

(define (compiler-backend-export-symbol-fixed-fault-ok?) : bool
  (asm-ok?
    (mir_text.emit-source (compiler-backend-export-symbol-fixed-fault-source))
    (has ".globl tl_oob_abort\n" "tl_oob_abort:\n")
    (lacks ".extern tl_oob_abort\n")))

(define (compiler-backend-export-symbol-abort-string-source) : String
  "(unsafe (extern (runtime-abort [message : String]) : never (:symbol \"tl_abort_string\") (:safe)))
(define (abort-string [message : String]) (:export-symbol \"tl_abort_string\") : never
  (runtime-abort message))
(define (main) : i64 0)")

(define (compiler-backend-export-symbol-abort-string-ok?) : bool
  (asm-ok?
    (mir_text.emit-source (compiler-backend-export-symbol-abort-string-source))
    (has ".globl tl_abort_string\n" "tl_abort_string:\n")
    (lacks ".extern tl_abort_string\n")))

(define (compiler-backend-duplicate-export-symbol-source) : String
  "(define (a) (:export-symbol \"dup_export\") : i64 1)
(define (b) (:export-symbol \"dup_export\") : i64 2)
(define (main) : i64 (+ (a) (b)))")

(define (compiler-backend-export-symbol-function-collision-source) : String
  "(define (normal) : i64 1)
(define (other) (:export-symbol \"_tl_normal\") : i64 2)
(define (main) : i64 (+ (normal) (other)))")

(define (compiler-backend-export-symbol-global-collision-source) : String
  "(define normal : i64 1)
(define (other) (:export-symbol \"_tl_normal\") : i64 2)
(define (main) : i64 (+ normal (other)))")

(define (compiler-backend-export-symbol-runtime-collision-source) : String
  "(define (own-alloc) (:export-symbol \"tl_alloc\") : i64 1)
(define (main) : i64 (own-alloc))")

(define (compiler-backend-export-symbol-stdlib-runtime-collision-source) : String
  "(define (own-int-to-string) (:export-symbol \"tl_int_to_string\") : String \"0\")
(define (main) : i64 (length (own-int-to-string)))")

(define (compiler-backend-export-symbol-main-source) : String
  "(define (main) (:export-symbol \"tl_not_main\") : i64 0)")

(define (compiler-backend-export-symbol-invalid-source) : String
  "(define (bad) (:export-symbol \"bad symbol\") : i64 1)
(define (main) : i64 (bad))")

(define (compiler-backend-export-symbol-extern-collision-source) : String
  "(unsafe (extern (imported) : i64 (:symbol \"dup_link\")))
(define (exported) (:export-symbol \"dup_link\") : i64 42)
(define (main) : i64 (unsafe (imported)))")

(define (compiler-backend-export-symbol-diagnostics-ok?) : bool
  (and
    (and
      (compiler-backend-error-ok?
        (compiler-backend-duplicate-export-symbol-source)
        "backend: duplicate emitted function symbol dup_export")
      (compiler-backend-error-ok?
        (compiler-backend-export-symbol-function-collision-source)
        "backend: duplicate emitted function symbol _tl_normal")
      (compiler-backend-error-ok?
        (compiler-backend-export-symbol-global-collision-source)
        "backend: duplicate emitted function symbol _tl_normal")
      (compiler-backend-error-ok?
        (compiler-backend-export-symbol-runtime-collision-source)
        "backend: exported function symbol collides with runtime symbol tl_alloc"))
    (and
      (compiler-backend-error-ok?
        (compiler-backend-export-symbol-main-source)
        "backend: main cannot use :export-symbol")
      (compiler-backend-error-ok?
        (compiler-backend-export-symbol-invalid-source)
        "backend: invalid exported function symbol bad symbol")
      (compiler-backend-error-ok?
        (compiler-backend-export-symbol-extern-collision-source)
        "backend: extern symbol collides with emitted symbol dup_link")
      (compiler-backend-error-ok?
        (compiler-backend-export-symbol-stdlib-runtime-collision-source)
        "backend: exported function symbol collides with runtime symbol tl_int_to_string"))))

(define (compiler-backend-export-symbol-tests-ok?) : bool
  (and
    (compiler-backend-export-symbol-ok?)
    (compiler-backend-export-symbol-fixed-fault-ok?)
    (compiler-backend-export-symbol-abort-string-ok?)
    (compiler-backend-export-symbol-diagnostics-ok?)))

;; An executable program built directly in IR defines its own trivial `main`,
;; as a source fixture would: the backend synthesizes none (#7071).
(define (compiler-backend-test-main-function) : ir.CompilerIrFunction
  (Function
    (ci.intern "main")
    (ir.compiler-ir-param-seq-empty)
    (I64)
    0
    (ir.compiler-ir-blocks
      (ir.CompilerIrBlock.Block
        (ir.compiler-ir-label "entry")
        (compiler-backend-test-instr-seq-prepend
          (Return (Some (I64 0)))
          (ir.compiler-ir-instr-seq-empty))))
    Ordinary
    false))

(define (compiler-backend-clean-module-symbol-collision-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (compiler-backend-test-main-function)
      (ir.compiler-ir-function-seq-prepend
        (Function
          (ci.intern "pkg/a.tl::helper")
          (ir.compiler-ir-param-seq-empty)
          (I64)
          0
          (ir.compiler-ir-blocks
            (ir.CompilerIrBlock.Block
              (ir.compiler-ir-label "entry")
              (compiler-backend-test-instr-seq-prepend
                (Return (Some (I64 1)))
                (ir.compiler-ir-instr-seq-empty))))
          Ordinary
          false)
        (ir.compiler-ir-function-seq-prepend
          (Function
            (ci.intern "pkg_a.tl::helper")
            (ir.compiler-ir-param-seq-empty)
            (I64)
            0
            (ir.compiler-ir-blocks
              (ir.CompilerIrBlock.Block
                (ir.compiler-ir-label "entry")
                (compiler-backend-test-instr-seq-prepend
                  (Return (Some (I64 2)))
                  (ir.compiler-ir-instr-seq-empty))))
            Ordinary
            false)
          (ir.compiler-ir-function-seq-empty))))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-clean-module-symbol-collision-ok?) : bool
  (match (mir_text.emit-program-linux
    (compiler-backend-clean-module-symbol-collision-program))
    [(Err diag)
      (string.eq
        (cdiag.compiler-diagnostic-message (__tl-box-place diag))
        "backend: duplicate emitted function symbol _tl_pkg_a_helper")]
    [(Ok _) false]))

(define (compiler-backend-raw-pointer-fixture-shape-ok?) : bool
  (match (compiler-backend-raw-pointer-fixture-emit
    (be_state.CompilerBackendTarget.Linux))
    [(Ok asm)
      (and
        (or
          (>= (test_support.compiler-backend-string-count asm ".globl _tl_f") 2)
          (asm-has? asm ".globl _tl_write_i64" ".globl _tl_read_i64"))
        (or (asm-has? asm "_tl_write_i64") (asm-has? asm "_tl_f"))
        (or
          (>=
            (test_support.compiler-backend-string-count asm "    call _tl_f")
            2)
          (asm-has? asm "    call _tl_write_i64" "    call _tl_read_i64"))
        (asm-has? asm "main:\n")
        (> (compiler-backend-tl-alloc-call-count asm) 0)
        (asm-has? asm "tl_alloc:")
        (asm-has? asm "    movq (%rdi,%rsi,8), %rdx\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle)))
        (asm-lacks? asm "    movq (%r10), %rax\n"))]
    [(Err _) false]))

;; Backend emit-shape coverage for arena-owned boxes. `(box 42)`
;; allocates `size-of(i64)` = 8 bytes via `tl_alloc` and stores the boxed value
;; into that storage; a BoxGet AST node loads the value through the box pointer.
;; Boxes reuse the existing `tl_alloc` / pointer store/load paths (no new IR or
;; runtime), so this locks down that the allocation, store, and load shapes are
;; emitted with no `# TODO` placeholder.
(define (compiler-backend-box-source) : String
  "(define (main) : i64
  (let
    [b : (Box i64) (box 42)]
    (deref b)))")

(define (compiler-backend-box-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-box-source))
    [(Ok asm)
      (and
        ;; (box 42): allocate size-of(i64)=8 bytes for the box storage,
        (compiler-backend-string-contains-alloc-size? asm 8)
        ;; Store the boxed value through the pointer the allocator returned.
        (asm-has? asm "    movq 0(%rsp), %rcx\n    movq %rcx, (%rax)\n")
        ;; BoxGet b: load the boxed value back through the box pointer.
        (asm-has? asm "    movq (%rax), %rax\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-fast-alloc-next-load-ok?) : bool
  (asm-ok?
    (mir_text.emit-source (compiler-backend-box-source))
    (has
      "    call .L_tl_alloc8\n"
      ".L_tl_alloc8:\n    movq %fs:tl_current_arena@tpoff, %r8\n    movq 56(%r8), %r9\n    movq 16(%r9), %rax\n.L_tl_alloc8_retry:\n    leaq 8(%rax), %rcx\n    cmpq 24(%r9), %rcx\n    jg .L_tl_alloc8_shared\n    movq %rcx, 16(%r9)\n    ret\n")
    (lacks "    movq %rax, %rcx\n    addq $8, %rcx\n")))

(define (compiler-backend-loop-alloc-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq1
      (Function
        cbi.compiler-builtin-id-fix-main
        (ir.compiler-ir-param-seq-empty)
        (I64)
        4
        (ir.compiler-ir-blocks
          ;; IR text assigns user symbol IDs. Bind these two allocator calls
          ;; to the actual runtime builtin.
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "entry")
            (ir.compiler-ir-instr-seq2
              (ir.ir-call
                0
                cbi.compiler-builtin-id-tl-alloc
                (One (I64 16))
                (U64))
              (irt.instr "jump header")))
          (irt.block
            "header:
               %1 = phi [0, entry], [%3, body] : i64
               branch %1, exit, body")
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "body")
            (compiler-backend-test-instr-seq-prepend
              (ir.ir-call
                2
                cbi.compiler-builtin-id-tl-alloc
                (One (I64 24))
                (U64))
              (irt.instrs
                "%3 = add %1, 1 : i64
                         jump header")))
          (irt.block "exit:
               return %1"))
        Ordinary
        false))
    (ir.compiler-ir-extern-seq1
      (ir.compiler-ir-extern-default-id
        cbi.compiler-builtin-id-tl-alloc
        "tl_alloc"
        (U64)))
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-loop-alloc-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-program-for-target
    (compiler-backend-loop-alloc-program)
    target)
    [(Ok asm)
      (and
        ;; Each site is one call of the stub for its size, in a loop or not;
        ;; the bump and the slow path live in the stub.
        (=
          (test_support.compiler-backend-string-count
            asm
            "    call .L_tl_alloc16\n")
          1)
        (asm-lacks?
          (compiler-backend-asm-function-body asm "main")
          "_slow"
          "tl_current_arena")
        (=
          (test_support.compiler-backend-string-count
            asm
            "    call .L_tl_alloc24\n")
          1))]
    [(Err _) false]))

(define (compiler-backend-test-fixed-size-alloc
  [target : be_state.CompilerBackendTarget]) : unit
  (unless
    (compiler-backend-loop-alloc-target-ok? target)
    (io.panic "a fixed-size allocation is one call of the stub for its size")))

(test
  backend-fixed-size-alloc
  (cbi.compiler-builtin-initialize-for-parse!)
  (compiler-backend-test-fixed-size-alloc
    (be_state.CompilerBackendTarget.Linux))
  (compiler-backend-test-fixed-size-alloc
    (be_state.CompilerBackendTarget.Windows)))

(define (compiler-backend-outlined-fast-alloc-multi-size-source) : String
  "(define (make3 [x : i64]) : (Box (Tuple i64 i64 i64))
  (box (tuple x (+ x 1) (+ x 2))))

(define (make5 [x : i64]) : (Box (Tuple i64 i64 i64 i64 i64))
  (box (tuple x (+ x 1) (+ x 2) (+ x 3) (+ x 4))))

(define (main) : i64
  (let
    [a : (Box (Tuple i64 i64 i64)) (make3 10)]
    [b : (Box (Tuple i64 i64 i64 i64 i64)) (make5 20)]
    (+ (tuple-ref (deref a) 2) (tuple-ref (deref b) 4))))")

(define (compiler-backend-outlined-fast-alloc-multi-size-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-outlined-fast-alloc-multi-size-source)
    target)
    [(Ok asm)
      ;; Each user body uses its outlined stub. The Win64 runtime's fused
      ;; `tl_alloc_zeroed` slow path calls `tl_alloc` itself, so the direct
      ;; call is ruled out per body rather than over the whole output.
      (let
        [make3 : String (compiler-backend-asm-function-body asm "_tl_make3")]
        [make5 : String (compiler-backend-asm-function-body asm "_tl_make5")]
        (and
          (asm-has? make3 "    call .L_tl_alloc24\n")
          (asm-has? make5 "    call .L_tl_alloc40\n")
          (asm-lacks? asm "_slow:\n    call .L_tl_alloc")
          (asm-lacks? make3 "    call tl_alloc\n")
          (asm-lacks? make5 "    call tl_alloc\n")))]
    [(Err _) false]))

(define (compiler-backend-outlined-fast-alloc-multi-size-ok?) : bool
  (and
    (compiler-backend-outlined-fast-alloc-multi-size-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-outlined-fast-alloc-multi-size-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-outlined-alloc-alias-case-ok?
  [target : be_state.CompilerBackendTarget]
  [result-type : String]
  [symbol : String]
  [abi : String]
  [size : i64]
  [expected : i64]) : bool
  (match (compiler-backend-emit-source-opt2-for-target
    (str_cat.str-cat
      "(unsafe (extern (tl_alloc [bytes : i64]) : u64))\n(unsafe (extern (reserve [bytes : i64]) : "
      result-type
      abi
      (str_cat.str-cat
        " (:symbol \""
        symbol
        "\")))\n(define (main) : i64 (begin (unsafe (tl_alloc 128)) (unsafe (reserve "
        (str_cat.str-cat (string.int->string size) ")) 42))")))
    target)
    [(Ok asm)
      (if (> expected 0)
        (asm-has? asm (compiler-backend-alloc-fixed-call-text expected))
        (=
          (compiler-backend-alloc-call-count asm)
          (compiler-backend-tl-alloc-call-count asm)))]
    [(Err _) false]))

(define (compiler-backend-outlined-alloc-alias-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (and
    (compiler-backend-outlined-alloc-alias-case-ok?
      target
      "(MutPtr u8)"
      "tl_alloc"
      ""
      1
      8)
    (compiler-backend-outlined-alloc-alias-case-ok?
      target
      "(MutPtr i64)"
      "tl_alloc"
      ""
      24
      24)
    (compiler-backend-outlined-alloc-alias-case-ok?
      target
      "(MutPtr u8)"
      "tl_alloc"
      " (:abi c)"
      63
      64)
    (compiler-backend-outlined-alloc-alias-case-ok?
      target
      "(MutPtr u8)"
      "tl_alloc"
      ""
      0
      0)
    (compiler-backend-outlined-alloc-alias-case-ok?
      target
      "(MutPtr u8)"
      "tl_alloc"
      ""
      65
      0)
    (compiler-backend-outlined-alloc-alias-case-ok?
      target
      "(MutPtr u8)"
      "unrelated_allocator"
      ""
      24
      0)
    (compiler-backend-outlined-alloc-alias-case-ok?
      target
      "u64"
      "tl_alloc"
      ""
      24
      0)
    (compiler-backend-outlined-alloc-alias-case-ok?
      target
      "f64"
      "tl_alloc"
      " (:abi c)"
      24
      0)))

(define (compiler-backend-outlined-alloc-alias-ok?) : bool
  (and
    (compiler-backend-outlined-alloc-alias-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-outlined-alloc-alias-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

;; Backend emit-shape coverage for local tuple construction/ref.
;; `(tuple true 42)` reserves inline frame storage without allocating (#7070),
;; materializes/stores the bool byte and i64 at their offsets, and
;; `(tuple-ref t 1)` loads the i64 slot back.
(define (compiler-backend-tuple-source) : String
  "(define (main) : i64
  (let
    [t : (Tuple bool i64) (tuple true 42)]
    (tuple-ref t 1)))")

(define (compiler-backend-tuple-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-tuple-source))
    [(Ok asm)
      (and
        (= (compiler-backend-alloc-call-count asm) 0)
        (asm-lacks? asm "_allocentry_")
        (asm-has? asm "    leaq 0(%rsp), %rax\n")
        (asm-has? asm "    movl $1, %edx\n")
        (asm-has? asm "    movb %dl, (%rax)\n")
        (asm-has? asm "    movl $42, %r11d\n")
        (asm-has? asm "    movq %r11, 8(%rax)\n")
        (asm-has? asm "    movq %r11, %rbx\n    movq %rbx, %rax\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-inline-struct-ok?) : bool
  (match (mir_text.emit-source
    (lower_tests.compiler-lower-inline-struct-source))
    [(Ok asm)
      (and
        (=
          (test_support.compiler-backend-string-count asm "    call tl_alloc\n")
          0)
        (asm-has? asm "    leaq -")
        (asm-has? asm "main:\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-inline-enum-ok?) : bool
  (match (mir_text.emit-source (lower_tests.compiler-lower-inline-enum-source))
    [(Ok asm)
      (and
        (=
          (test_support.compiler-backend-string-count asm "    call tl_alloc\n")
          0)
        (asm-has? asm "    leaq -")
        (asm-has? asm ".Lf1_match_arm.")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-inline-boxed-recursive-ok?) : bool
  (match (mir_text.emit-source
    (lower_tests.compiler-lower-inline-boxed-recursive-source))
    [(Ok asm)
      (and
        (= (compiler-backend-alloc-call-count asm) 2)
        ;; Both boxed leaves heap-allocate a full inline Tree value: tag (8)
        ;; plus the largest variant payload Branch((Box Tree), (Box Tree)) =
        ;; 16, so 24 bytes. With default-inline aggregates each box holds the
        ;; inline value, not an 8-byte handle.
        (compiler-backend-string-contains-alloc-size? asm 24)
        (asm-has? asm "    leaq -")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-inline-hot-loop-struct-ok?) : bool
  (match (mir_text.emit-source
    (lower_tests.compiler-lower-inline-hot-loop-struct-source))
    [(Ok asm)
      ;; The loop's 16-byte `Pair` is now a register-resident group (built
      ;; and read in registers), so the loop body neither heap-allocates nor needs
      ;; a stack-slot address for it.
      (and
        (=
          (test_support.compiler-backend-string-count asm "    call tl_alloc\n")
          0)
        (asm-has? asm "_tl_sum_pairs:\n")
        true
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-inline-aggregate-call-source) : String
  "(defstruct Color (r u8) (g u8) (b u8) (a u8))
(defenum Swatch (Empty) (Paint Color))
(define (make-color) : Color
  (Color (cast 5 : u8) (cast 7 : u8) (cast 11 : u8) (cast 13 : u8)))
(define (id-color [c : Color]) : Color c)
(define (use-color [c : Color]) : i64
  (+
    (cast c.r : i64)
    (+
      (cast c.g : i64)
      (+ (cast c.b : i64) (cast c.a : i64)))))
(define (id-swatch [s : Swatch]) : Swatch s)
(define (score-swatch [s : Swatch]) : i64
  (match s
    [Empty 0]
    [(Paint c) (use-color c)]))
(define (main) : i64
  (let
    [c : Color (id-color (make-color))]
    [s : Swatch (id-swatch (Paint c))]
    (if (= (use-color c) 36)
      (if (= (score-swatch s) 36) 42 2)
      1)))")

(define (compiler-backend-inline-aggregate-call-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-inline-aggregate-call-source)
    target)
    [(Ok asm)
      (and
        (asm-has? asm "main:\n")
        (>= (test_support.compiler-backend-string-count asm "    call ") 6)
        ;; sret ABI: aggregate args/returns pass by caller slot pointer
        ;; and inline construction is stack storage -- no arena allocation.
        (= (compiler-backend-alloc-call-count asm) 0)
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-inline-aggregate-call-ok?) : bool
  (and
    (compiler-backend-inline-aggregate-call-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-inline-aggregate-call-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-inline-aggregate-copy-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (compiler-backend-emit-source-inline-aggregates-for-target
    (lower_tests.compiler-lower-inline-aggregate-copy-source)
    target)
    [(Ok asm)
      ;; `Pair` is a 16-byte all-integer struct, so it is register-resident
      ;; -- `id-pair` is a register-pair passthrough that carries both words in
      ;; registers end-to-end. The function is still emitted, but it does NOT do
      ;; the pointer-load / pointer-store byte-copy ("(%r11), %rax" then
      ;; "%rax, (%r10)") that a memory aggregate required.
      (and
        (asm-has? asm "id_pair")
        (asm-lacks? asm "(%r11), %rax")
        (asm-lacks? asm "%rax, (%r10)")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-inline-aggregate-copy-ok?) : bool
  (and
    (compiler-backend-inline-aggregate-copy-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-inline-aggregate-copy-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-inline-aggregate-storage-ok?) : bool
  (and
    (compiler-backend-inline-struct-ok?)
    (compiler-backend-inline-enum-ok?)
    (compiler-backend-inline-boxed-recursive-ok?)
    (compiler-backend-inline-aggregate-call-ok?)
    (compiler-backend-inline-aggregate-copy-ok?)
    (compiler-backend-inline-hot-loop-struct-ok?)))

(define (compiler-backend-test-mode-scalar?
  [mode : be_state.CompilerBackendMode]) : bool
  (match mode
    [(Scalar) true]
    [_ false]))

(define (compiler-backend-test-mode-avx2? [mode : be_state.CompilerBackendMode]) : bool
  (match mode
    [(Avx2) true]
    [_ false]))

(define (compiler-backend-test-mode-avx512?
  [mode : be_state.CompilerBackendMode]) : bool
  (match mode
    [(Avx512) true]
    [_ false]))

(define (compiler-backend-defdispatch-source) : String
  "(define (dot-scalar [x : i64]) : i64 x)
(define (dot-avx2 [x : i64]) : i64 (+ x 2))
(define (dot-avx512 [x : i64]) : i64 (+ x 5))
(defdispatch dot (scalar dot-scalar) (avx2 dot-avx2) (avx512 dot-avx512))
(define (main) : i64 (dot 40))")

(define (compiler-backend-defdispatch-thunk-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-defdispatch-source))
    [(Ok asm)
      (and
        (asm-has? asm "__tl_dispatch_cache_dot")
        (asm-has? asm "__tl_dispatch_variant_avx2")
        (asm-has? asm "__tl_dispatch_variant_avx512")
        (asm-has? asm "    cpuid\n")
        (asm-has? asm "    xgetbv\n")
        (asm-has? asm "    call *(%r11)\n")
        ;; The AVX2 variant writes no 256-bit register, so it owes no
        ;; `vzeroupper`.
        (not (asm-has? asm "    vzeroupper\n"))
        (asm-has? asm "main:\n")
        (asm-has?
          asm
          "    lock cmpxchgq "
          ".comm _tl___tl_dispatch_cache_dot, 8, 8\n")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-test-function-mode
  [mode : be_state.CompilerBackendMode]
  [body : (& str)]) : be_state.CompilerBackendMode
  (match (irt.program
    (str_cat.str-cat
      "typelisp-ir v1
function @f(p=%0:(Ptr i64), n=%1:i64) -> unit vars 4 {
entry:
"
      body
      "  return
}"))
    [(Program _ functions _ _)
      (match (& (array-ref functions.slots 0))
        [(Function _ _ _ _ blocks abi _)
          (be_simd.compiler-backend-function-mode mode abi blocks)])]))

;; Sized lanes tell a function's mode in any build. Masks keep the build's mode if
;; it holds their lanes.
(define (compiler-backend-dispatch-variant-mode-ok?) : bool
  (let
    [ymm "  %2 = splat %1 lanes 4 : i64\n"]
    [zmm "  %2 = tail_mask 0, %1 lanes 16\n  %3 = splat 1 lanes 16 : i32\n"]
    [mask16 "  %2 = tail_mask 0, %1 lanes 16\n"]
    [mask32 "  %2 = tail_mask 0, %1 lanes 32\n"]
    (and
      (and
        (compiler-backend-test-mode-avx2?
          (compiler-backend-test-function-mode (Scalar) ymm))
        (compiler-backend-test-mode-avx2?
          (compiler-backend-test-function-mode (Avx512) ymm))
        (compiler-backend-test-mode-avx512?
          (compiler-backend-test-function-mode (Sse2) zmm))
        (compiler-backend-test-mode-scalar?
          (compiler-backend-test-function-mode (Scalar) "")))
      (and
        (compiler-backend-test-mode-avx2?
          (compiler-backend-test-function-mode (Avx2) mask16))
        (compiler-backend-test-mode-avx512?
          (compiler-backend-test-function-mode (Avx512) mask32))
        (compiler-backend-test-mode-avx2?
          (compiler-backend-test-function-mode (Sse2) mask32))
        (compiler-backend-test-mode-avx2?
          (compiler-backend-test-function-mode (Scalar) mask32)))
      (compiler-backend-defdispatch-thunk-ok?))))

(define (compiler-backend-signature-i64-to-i64?
  [sig : be_state.CompilerBackendMaybeSignature]) : bool
  (match sig
    [(Some args ret-ty)
      (match ret-ty
        [(I64)
          (and
            (= (ast.ast-type-list-len (& args)) 1)
            (match (ast.ast-node-pool-reader-type-get
              (ast.ast-type-list-get (& args) 0 (ast.ast-type-id-fallback)))
              [(I64) true]
              [_ false]))]
        [_ false])]
    [(No) false]))

(define (compiler-backend-signature-unit-to-i64?
  [sig : be_state.CompilerBackendMaybeSignature]) : bool
  (match sig
    [(Some args ret-ty)
      (and
        (ast.ast-type-list-empty? (& args))
        (match ret-ty
          [(I64) true]
          [_ false]))]
    [(No) false]))

(define (compiler-backend-program-index-test-functions) : ir.CompilerIrFunctionSeq
  (ir.compiler-ir-function-seq-prepend
    (Function
      (ci.intern "pkg/really-long-backend-index-function")
      (ir.compiler-ir-param-seq-prepend
        (Param "x" (I64) 0)
        (ir.compiler-ir-param-seq-empty))
      (I64)
      1
      (ir.compiler-ir-block-list-empty)
      Ordinary
      false)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (ci.intern "short_fn")
        (ir.compiler-ir-param-seq-empty)
        (Unit)
        0
        (ir.compiler-ir-block-list-empty)
        Ordinary
        false)
      (ir.compiler-ir-function-seq-empty))))

(define (compiler-backend-program-index-test-externs
  [provided-id : i64]
  [provided-link-id : i64]
  [referenced-id : i64]
  [referenced-link-id : i64]) : ir.CompilerIrExternSeq
  (ir.compiler-ir-extern-seq2
    (Extern
      provided-id
      provided-id
      "provided_decl"
      (ast.ast-ty-func (ast.ast-type-list-new) (& (I64)))
      (C)
      provided-link-id
      (ast.ast-extern-link-input-list-new)
      true
      (ir.CompilerIrReturnStorage.None)
      false
      (ir.CompilerIrGlobalStorage.Word)
      false)
    (Extern
      referenced-id
      referenced-id
      "referenced_decl"
      (ast.ast-ty-func
        (ast.ast-type-cons (& (I64)) (& (ast.ast-type-list-new)))
        (& (I64)))
      (C)
      referenced-link-id
      (ast.ast-extern-link-input-list-new)
      false
      (ir.CompilerIrReturnStorage.None)
      false
      (ir.CompilerIrGlobalStorage.Word)
      false)))

(define (compiler-backend-state-one-word-ok?) : bool
  (let
    [intern-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [name-id : i64
      (ci.intern-compat-state-intern (&mut intern-state) "one_word_state")]
    [pool-len : i64 (ci.intern-compat-state-pool-len intern-state)]
    [intern-table-id : i64 (ci.intern-compat-state-table-id intern-state)]
    [backend-state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new intern-state)]
    [before-capacity : i64
      (test_support.compiler-backend-state-user-symbol-cache-capacity
        backend-state)]
    [before-bytes : i64
      (test_support.compiler-backend-state-user-symbol-cache-retained-bytes
        backend-state)]
    [before-emission-arena : i64
      (be_state.compiler-backend-state-emission-arena backend-state)]
    [state-size : i64 (test_support.compiler-backend-state-size)]
    [symbol : String
      (be_state.compiler-backend-state-user-symbol-id backend-state name-id)]
    (and
      (= pool-len 1)
      (= before-capacity 0)
      (= before-bytes 0)
      (= before-emission-arena 0)
      (= state-size 8)
      (not
        (be_state.compiler-backend-state-scalar-registers-enabled?
          backend-state))
      (string.eq symbol "_tl_one_word_state")
      (=
        (test_support.compiler-backend-state-user-symbol-cache-count
          backend-state)
        1)
      (=
        (test_support.compiler-backend-state-user-symbol-cache-capacity
          backend-state)
        16)
      (=
        (test_support.compiler-backend-state-user-symbol-cache-retained-bytes
          backend-state)
        512)
      (> (be_state.compiler-backend-state-owner-arena backend-state) 0)
      (=
        (be_state.compiler-backend-state-intern-table-id backend-state)
        intern-table-id))))

;; Twelve inserts fill the initial 16-slot cache below its 75% threshold;
;; the thirteenth forces a 16 -> 32 rehash.  Keep the same state for all
;; lookups so this also checks that rehash preserves old and newest entries.
(define (compiler-backend-user-symbol-cache-growth-ok?) : bool
  (let
    [intern-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [id-a : i64 (ci.intern-compat-state-intern (&mut intern-state) "growth_a")]
    [id-b : i64 (ci.intern-compat-state-intern (&mut intern-state) "growth_b")]
    [id-c : i64 (ci.intern-compat-state-intern (&mut intern-state) "growth_c")]
    [id-d : i64 (ci.intern-compat-state-intern (&mut intern-state) "growth_d")]
    [id-e : i64 (ci.intern-compat-state-intern (&mut intern-state) "growth_e")]
    [id-f : i64 (ci.intern-compat-state-intern (&mut intern-state) "growth_f")]
    [id-g : i64 (ci.intern-compat-state-intern (&mut intern-state) "growth_g")]
    [id-h : i64 (ci.intern-compat-state-intern (&mut intern-state) "growth_h")]
    [id-i : i64 (ci.intern-compat-state-intern (&mut intern-state) "growth_i")]
    [id-j : i64 (ci.intern-compat-state-intern (&mut intern-state) "growth_j")]
    [id-k : i64 (ci.intern-compat-state-intern (&mut intern-state) "growth_k")]
    [id-l : i64 (ci.intern-compat-state-intern (&mut intern-state) "growth_l")]
    [id-m : i64 (ci.intern-compat-state-intern (&mut intern-state) "growth_m")]
    [backend-state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new intern-state)]
    [before-capacity : i64
      (test_support.compiler-backend-state-user-symbol-cache-capacity
        backend-state)]
    [before-bytes : i64
      (test_support.compiler-backend-state-user-symbol-cache-retained-bytes
        backend-state)]
    [before-count : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    [symbol-a : String
      (be_state.compiler-backend-state-user-symbol-id backend-state id-a)]
    [_symbol-b : String
      (be_state.compiler-backend-state-user-symbol-id backend-state id-b)]
    [_symbol-c : String
      (be_state.compiler-backend-state-user-symbol-id backend-state id-c)]
    [_symbol-d : String
      (be_state.compiler-backend-state-user-symbol-id backend-state id-d)]
    [_symbol-e : String
      (be_state.compiler-backend-state-user-symbol-id backend-state id-e)]
    [_symbol-f : String
      (be_state.compiler-backend-state-user-symbol-id backend-state id-f)]
    [_symbol-g : String
      (be_state.compiler-backend-state-user-symbol-id backend-state id-g)]
    [_symbol-h : String
      (be_state.compiler-backend-state-user-symbol-id backend-state id-h)]
    [_symbol-i : String
      (be_state.compiler-backend-state-user-symbol-id backend-state id-i)]
    [_symbol-j : String
      (be_state.compiler-backend-state-user-symbol-id backend-state id-j)]
    [_symbol-k : String
      (be_state.compiler-backend-state-user-symbol-id backend-state id-k)]
    [_symbol-l : String
      (be_state.compiler-backend-state-user-symbol-id backend-state id-l)]
    [after-twelve-count : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    [after-twelve-capacity : i64
      (test_support.compiler-backend-state-user-symbol-cache-capacity
        backend-state)]
    [after-twelve-bytes : i64
      (test_support.compiler-backend-state-user-symbol-cache-retained-bytes
        backend-state)]
    [symbol-m : String
      (be_state.compiler-backend-state-user-symbol-id backend-state id-m)]
    [after-thirteen-count : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    [after-thirteen-capacity : i64
      (test_support.compiler-backend-state-user-symbol-cache-capacity
        backend-state)]
    [after-thirteen-bytes : i64
      (test_support.compiler-backend-state-user-symbol-cache-retained-bytes
        backend-state)]
    [symbol-a-again : String
      (be_state.compiler-backend-state-user-symbol-id backend-state id-a)]
    [symbol-m-again : String
      (be_state.compiler-backend-state-user-symbol-id backend-state id-m)]
    [final-count : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    [final-capacity : i64
      (test_support.compiler-backend-state-user-symbol-cache-capacity
        backend-state)]
    (and
      (= before-capacity 0)
      (= before-bytes 0)
      (= before-count 0)
      (= after-twelve-count 12)
      (= after-twelve-capacity 16)
      (= after-twelve-bytes 512)
      (= after-thirteen-count 13)
      (= after-thirteen-capacity 32)
      (= after-thirteen-bytes 1024)
      (= final-count 13)
      (= final-capacity 32)
      (string.eq symbol-a "_tl_growth_a")
      (string.eq symbol-m "_tl_growth_m")
      (string.eq symbol-a-again symbol-a)
      (string.eq symbol-m-again symbol-m))))

;; Equal numeric IDs from different intern tables must remain isolated even
;; while the compatibility globals point at the other table.  The A/B states
;; are persistent across all four lookups, so a stale global-table cache hit is
;; observable immediately in the returned spelling.
(define (compiler-backend-user-symbol-cache-persistent-equal-id-ok?) : bool
  (let
    [active-before : ci.InternCompatState
      (ci.intern-compat-state-capture-active)]
    [intern-a : ci.InternCompatState (ci.intern-compat-state-new)]
    [intern-b : ci.InternCompatState (ci.intern-compat-state-new)]
    [id-a : i64 (ci.intern-compat-state-intern (&mut intern-a) "persistent/a")]
    [id-b : i64 (ci.intern-compat-state-intern (&mut intern-b) "persistent/b")]
    [state-a : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new intern-a)]
    [state-b : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new intern-b)]
    [symbol-a1 : String
      (begin
        (ci.intern-compat-state-install!
          (be_state.compiler-backend-state-intern-ref (& state-b)))
        (be_state.compiler-backend-state-user-symbol-id state-a id-a))]
    [symbol-b1 : String
      (begin
        (ci.intern-compat-state-install!
          (be_state.compiler-backend-state-intern-ref (& state-a)))
        (be_state.compiler-backend-state-user-symbol-id state-b id-b))]
    [symbol-a2 : String
      (begin
        (ci.intern-compat-state-install!
          (be_state.compiler-backend-state-intern-ref (& state-b)))
        (be_state.compiler-backend-state-user-symbol-id state-a id-a))]
    [symbol-b2 : String
      (begin
        (ci.intern-compat-state-install!
          (be_state.compiler-backend-state-intern-ref (& state-a)))
        (be_state.compiler-backend-state-user-symbol-id state-b id-b))]
    [count-a : i64
      (test_support.compiler-backend-state-user-symbol-cache-count state-a)]
    [count-b : i64
      (test_support.compiler-backend-state-user-symbol-cache-count state-b)]
    [_restore : unit (ci.intern-compat-state-install! active-before)]
    (and
      (= id-a id-b)
      (string.eq symbol-a1 "_tl_persistent_a")
      (string.eq symbol-a2 symbol-a1)
      (string.eq symbol-b1 "_tl_persistent_b")
      (string.eq symbol-b2 symbol-b1)
      (= count-a 1)
      (= count-b 1)
      (not (string.eq symbol-a1 symbol-b1)))))

;; Generated IDs live in the high end of the intern pool.  The user-symbol
;; cache must accept a valid generated ID without allocating a capacity-sized
;; table, while invalid IDs return empty and do not allocate or grow anything.
(define (compiler-backend-user-symbol-cache-generated-bound-ok?) : bool
  (let
    [intern-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [generated-id : i64
      (ci.intern-compat-state-generated-name
        (&mut intern-state)
        "generated/high")]
    [pool-len : i64 (ci.intern-compat-state-pool-len intern-state)]
    [generated-active : bool
      (ci.intern-compat-state-generated-id-active? intern-state generated-id)]
    [backend-state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new intern-state)]
    [before-capacity : i64
      (test_support.compiler-backend-state-user-symbol-cache-capacity
        backend-state)]
    [generated-symbol : String
      (be_state.compiler-backend-state-user-symbol-id
        backend-state
        generated-id)]
    [after-generated-capacity : i64
      (test_support.compiler-backend-state-user-symbol-cache-capacity
        backend-state)]
    [after-generated-count : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    [invalid-symbol : String
      (be_state.compiler-backend-state-user-symbol-id backend-state (- 0 1))]
    [after-invalid-capacity : i64
      (test_support.compiler-backend-state-user-symbol-cache-capacity
        backend-state)]
    [after-invalid-count : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    (and
      (= before-capacity 0)
      (> generated-id pool-len)
      generated-active
      (string.eq generated-symbol "_tl_generated_high")
      (= after-generated-capacity 16)
      (= after-generated-count 1)
      (string.eq invalid-symbol "")
      (= after-invalid-capacity after-generated-capacity)
      (= after-invalid-count after-generated-count))))

;; IR-owned derived symbols live far above the intern pool's numeric window.
;; They must use the same state-owned sparse cache as ordinary/generated ids,
;; rather than allocating a table indexed by their high numeric value.
(define (compiler-backend-user-symbol-cache-derived-ir-ok?) : bool
  (let
    [intern-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [backend-state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new intern-state)]
    [spelling : String "backend_cache_ir_owned_6274_unique_symbol"]
    [derived-id : i64 (ir.compiler-ir-symbol (string.copy (& spelling)))]
    [before-capacity : i64
      (test_support.compiler-backend-state-user-symbol-cache-capacity
        backend-state)]
    [text : String
      (be_state.compiler-backend-symbol-text-state backend-state derived-id)]
    [symbol-first : String
      (be_state.compiler-backend-state-user-symbol-id backend-state derived-id)]
    [count-first : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    [capacity-first : i64
      (test_support.compiler-backend-state-user-symbol-cache-capacity
        backend-state)]
    [bytes-first : i64
      (test_support.compiler-backend-state-user-symbol-cache-retained-bytes
        backend-state)]
    [symbol-second : String
      (be_state.compiler-backend-state-user-symbol-id backend-state derived-id)]
    [count-second : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    (and
      (ir.compiler-ir-symbol-owned? derived-id)
      (string.eq text spelling)
      (= before-capacity 0)
      (string.eq symbol-first "_tl_backend_cache_ir_owned_6274_unique_symbol")
      (string.eq symbol-second symbol-first)
      (= count-first 1)
      (= count-second 1)
      (= capacity-first 16)
      (= bytes-first 512))))

(define (compiler-backend-user-symbol-cache-ok?) : bool
  (ci.intern-reset!)
  (let
    [path-name : String "pkg/nested/module.tl::some-value"]
    [path-id : i64 (ci.intern path-name)]
    [backend-state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [backend-intern : ci.InternCompatState
      (be_state.compiler-backend-state-intern backend-state)]
    [_capture-path : unit
      (ci.intern-compat-state-capture-from-globals! (&mut backend-intern))]
    [_reset : unit
      (be_state.compiler-backend-state-user-symbol-cache-reset! backend-state)]
    [path-symbol-first : String
      (be_state.compiler-backend-state-user-symbol-id backend-state path-id)]
    [count-after-path-first : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    [path-symbol-second : String
      (be_state.compiler-backend-state-user-symbol-id backend-state path-id)]
    [count-after-path-second : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    [main-id : i64 (ci.intern "main")]
    [_capture-main : unit
      (ci.intern-compat-state-capture-from-globals! (&mut backend-intern))]
    [main-symbol-first : String
      (be_state.compiler-backend-state-user-symbol-id backend-state main-id)]
    [count-after-main-first : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    [main-symbol-second : String
      (be_state.compiler-backend-state-user-symbol-id backend-state main-id)]
    [count-after-main-second : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    [third-symbol : String
      (be_state.compiler-backend-state-user-symbol-id backend-state path-id)]
    [count-after-third : i64
      (test_support.compiler-backend-state-user-symbol-cache-count
        backend-state)]
    (and
      (string.eq path-symbol-first "_tl_pkg_nested_module_some_value")
      (string.eq path-symbol-second path-symbol-first)
      (= count-after-path-first 1)
      (= count-after-path-second count-after-path-first)
      (string.eq main-symbol-first "main")
      (string.eq main-symbol-second "main")
      (= count-after-main-second count-after-main-first)
      (and
        (string.eq third-symbol path-symbol-first)
        (= count-after-third count-after-main-second)))))

(define (compiler-backend-user-symbol-cache-compat-state-ok?) : bool
  (let
    [state-a : ci.InternCompatState (ci.intern-compat-state-new)]
    [state-b : ci.InternCompatState (ci.intern-compat-state-new)]
    [id-a : i64
      (begin
        (ci.intern-compat-state-install! state-a)
        (ci.intern-reset!)
        (ci.intern "first-state-name"))]
    [backend-a : be_state.CompilerBackendState
      (begin
        (ci.intern-compat-state-capture-from-globals! (&mut state-a))
        (be_state.compiler-backend-state-new state-a))]
    [symbol-a : String
      (be_state.compiler-backend-state-user-symbol-id backend-a id-a)]
    [id-b : i64
      (begin
        (ci.intern-compat-state-install! state-b)
        (ci.intern-reset!)
        (ci.intern "second-state-name"))]
    [backend-b : be_state.CompilerBackendState
      (begin
        (ci.intern-compat-state-capture-from-globals! (&mut state-b))
        (be_state.compiler-backend-state-new state-b))]
    [symbol-b : String
      (be_state.compiler-backend-state-user-symbol-id backend-b id-b)]
    (and
      (= id-a id-b)
      (!=
        (ci.intern-compat-state-generation
          (be_state.compiler-backend-state-intern-ref (& backend-a)))
        (ci.intern-compat-state-generation
          (be_state.compiler-backend-state-intern-ref (& backend-b))))
      (!=
        (ci.intern-compat-state-table-id
          (be_state.compiler-backend-state-intern-ref (& backend-a)))
        (ci.intern-compat-state-table-id
          (be_state.compiler-backend-state-intern-ref (& backend-b))))
      (string.eq symbol-a "_tl_first_state_name")
      (string.eq symbol-b "_tl_second_state_name"))))

(define (compiler-backend-user-symbol-cache-scratch-source) : String
  "(define (shared [x : i64]) : i64 (+ x 1))
(define (first [x : i64]) : i64 (shared x))
(define (second [x : i64]) : i64 (shared x))
(define (main) : i64 (+ (first 1) (second 2)))")

(define (compiler-backend-user-symbol-cache-scratch-ok?) : bool
  (match (mir_text.emit-source
    (compiler-backend-user-symbol-cache-scratch-source))
    [(Ok _) true]
    [(Err _) false]))

(define (compiler-backend-runtime-leaf-user-symbol-ok?) : bool
  (let
    [fn-name : String "pkg/substring"]
    [fn-id : i64 (ci.intern (string.copy (& fn-name)))]
    [index : be_state.CompilerBackendProgramIndex
      (compiler-backend-program-index-build
        (ast.ast-node-pool-reader-type-segment-bases)
        (ir.compiler-ir-function-seq-prepend
          (Function
            fn-id
            (ir.compiler-ir-param-seq-empty)
            (I64)
            0
            (ir.compiler-ir-block-list-empty)
            Ordinary
            false)
          (ir.compiler-ir-function-seq-empty))
        (ir.compiler-ir-extern-seq-empty))]
    (and
      (string.eq
        (be_operand.compiler-backend-runtime-prelude-string-helper-symbol
          fn-name)
        "")
      (string.eq
        (be_operand.compiler-backend-function-symbol-index index fn-id)
        "_tl_pkg_substring"))))

(define (compiler-backend-program-index-id-maps-ok?) : bool
  (let
    [fn-name : String "pkg/really-long-backend-index-function"]
    [fn-id : i64 (ci.intern fn-name)]
    [short-fn-id : i64 (ci.intern "short_fn")]
    [provided-name : String "provided_decl"]
    [provided-id : i64 (ci.intern provided-name)]
    [provided-link-id : i64 (ci.intern "provided_link")]
    [referenced-name : String "referenced_decl"]
    [referenced-id : i64 (ci.intern referenced-name)]
    [referenced-link : String "referenced_link"]
    [referenced-link-id : i64 (ci.intern (string.copy (& referenced-link)))]
    [missing-id : i64 (ci.intern "missing_backend_index_name")]
    [index : be_state.CompilerBackendProgramIndex
      (compiler-backend-program-index-build
        (ast.ast-node-pool-reader-type-segment-bases)
        (compiler-backend-program-index-test-functions)
        (compiler-backend-program-index-test-externs
          provided-id
          provided-link-id
          referenced-id
          referenced-link-id))]
    (and
      (compiler-backend-index-function-defines-id? index short-fn-id)
      (and
        (compiler-backend-index-function-defines-id? index fn-id)
        (be_operand.compiler-backend-index-function-defines? index fn-id)
        (not (compiler-backend-index-function-defines-id? index missing-id))
        (compiler-backend-signature-i64-to-i64?
          (compiler-backend-index-function-signature-id index fn-id))
        (compiler-backend-signature-i64-to-i64?
          (be_facts.compiler-backend-index-function-signature index fn-id))
        (string.eq
          (be_operand.compiler-backend-function-symbol-index index fn-id)
          "_tl_f0")
        (string.eq
          (be_facts.compiler-backend-function-label-scope index fn-id)
          "f0")
        (compiler-backend-signature-unit-to-i64?
          (compiler-backend-index-extern-signature-id index provided-id)))
      (and
        (compiler-backend-index-extern-provided-id? index provided-id)
        (be_operand.compiler-backend-index-extern-provided? index provided-id)
        (not
          (compiler-backend-index-extern-provided-id? index provided-link-id))
        (compiler-backend-index-extern-references-id? index referenced-id)
        (not
          (compiler-backend-index-extern-references-id?
            index
            referenced-link-id))
        (=
          (be_operand.compiler-backend-index-extern-link-symbol-id
            index
            referenced-id)
          referenced-link-id)
        (=
          (be_operand.compiler-backend-index-extern-link-symbol-id
            index
            referenced-link-id)
          referenced-link-id)
        (=
          (be_operand.compiler-backend-index-extern-link-symbol-id
            index
            missing-id)
          missing-id))
      (and
        (string.eq
          (be_operand.compiler-backend-function-symbol-index index provided-id)
          "provided_link")
        (be_operand.compiler-backend-index-extern-references?
          index
          referenced-link-id)
        (string.eq
          (be_operand.compiler-backend-index-extern-link-symbol
            index
            referenced-link-id)
          referenced-link)))))

(define (compiler-backend-program-index-explicit-extern-ids-ok?) : bool
  (ci.intern-reset!)
  (let
    [fn-name : String "late_backend_index_fn"]
    [fn-id : i64 (ci.intern fn-name)]
    [extern-name : String "late_backend_index_ext"]
    [extern-id : i64 (ci.intern-generated-name (& extern-name))]
    [same-name-id : i64 (ci.intern-generated-name (& extern-name))]
    [extern-link : String "late_backend_index_link"]
    [extern-link-id : i64 (ci.intern-generated-name (& extern-link))]
    [same-name-link : String "late_backend_index_link_2"]
    [same-name-link-id : i64 (ci.intern-generated-name (& same-name-link))]
    [source-count-before : i64 (ci.intern-pool-len)]
    [index : be_state.CompilerBackendProgramIndex
      (compiler-backend-program-index-build
        (ast.ast-node-pool-reader-type-segment-bases)
        (ir.compiler-ir-function-seq-prepend
          (Function
            fn-id
            (ir.compiler-ir-param-seq-empty)
            (Unit)
            0
            (ir.compiler-ir-block-list-empty)
            Ordinary
            false)
          (ir.compiler-ir-function-seq-empty))
        (ir.compiler-ir-extern-seq2
          (Extern
            extern-id
            extern-id
            (string.copy (& extern-name))
            (ast.ast-ty-func (ast.ast-type-list-new) (& (I64)))
            (C)
            extern-link-id
            (ast.ast-extern-link-input-list-new)
            false
            (ir.CompilerIrReturnStorage.None)
            false
            (ir.CompilerIrGlobalStorage.Word)
            false)
          (Extern
            same-name-id
            same-name-id
            (string.copy (& extern-name))
            (ast.ast-ty-func
              (ast.ast-type-cons (& (I64)) (& (ast.ast-type-list-new)))
              (& (I64)))
            (C)
            same-name-link-id
            (ast.ast-extern-link-input-list-new)
            false
            (ir.CompilerIrReturnStorage.None)
            false
            (ir.CompilerIrGlobalStorage.Word)
            false)))]
    (and
      (= source-count-before (ci.intern-pool-len))
      (and
        (compiler-backend-index-function-defines-id? index fn-id)
        (be_operand.compiler-backend-index-function-defines? index fn-id)
        (compiler-backend-signature-unit-to-i64?
          (compiler-backend-index-extern-signature-id index extern-id))
        (compiler-backend-signature-i64-to-i64?
          (compiler-backend-index-extern-signature-id index same-name-id))
        (compiler-backend-index-extern-references-id? index extern-id)
        (compiler-backend-index-extern-references-id? index same-name-id)
        (=
          (be_operand.compiler-backend-index-extern-link-symbol-id
            index
            extern-id)
          extern-link-id)
        (=
          (be_operand.compiler-backend-index-extern-link-symbol-id
            index
            same-name-id)
          same-name-link-id))
      (and
        (be_operand.compiler-backend-index-extern-references?
          index
          extern-link-id)
        (be_operand.compiler-backend-index-extern-references?
          index
          same-name-link-id)
        (match (ci.intern-lookup extern-name)
          [(InternLookupFound _) false]
          [(InternLookupMissing) true])
        (not (= extern-id same-name-id))))))

(define (compiler-backend-profile-runtime-source) : String
  "(unsafe (extern (tl_profile_alloc_total) : i64 (:safe)))
(define (main) : i64 (tl_profile_alloc_total))")

(define (compiler-backend-profile-runtime-target-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-profile-runtime-source)
    target)
    [(Ok asm)
      (and
        (and
          (asm-has? asm ".globl tl_profile_alloc_total\n")
          (asm-has? asm "tl_profile_alloc_total:\n")
          (asm-has? asm "tl_profile_alloc_live:\n")
          (asm-has? asm "tl_profile_alloc_peak:\n")
          (asm-has? asm "tl_profile_alloc_reset_peak:\n")
          (asm-lacks? asm ".globl tl_profile_now_ms\n")
          (asm-lacks? asm "tl_profile_now_ms:\n")
          (asm-lacks? asm "QueryPerformanceCounter"))
        (asm-lacks? asm "QueryPerformanceFrequency"))]
    [(Err _) false]))

(define (compiler-backend-profile-runtime-split-ok?) : bool
  (and
    (compiler-backend-profile-runtime-target-ok?
      (be_state.CompilerBackendTarget.Linux))
    (compiler-backend-profile-runtime-target-ok?
      (be_state.CompilerBackendTarget.Windows))))

(define (compiler-backend-any-arity-stack-arg-shape-ok?) : bool
  (and
    (=
      (be_facts.compiler-backend-outgoing-stack-arg-offset
        (be_state.CompilerBackendTarget.Linux)
        (Platform)
        0)
      0)
    (=
      (be_facts.compiler-backend-outgoing-stack-arg-offset
        (be_state.CompilerBackendTarget.Linux)
        (Platform)
        2)
      16)
    (=
      (be_facts.compiler-backend-outgoing-stack-arg-offset
        (be_state.CompilerBackendTarget.Windows)
        (Platform)
        0)
      32)
    (=
      (be_facts.compiler-backend-outgoing-stack-arg-offset
        (be_state.CompilerBackendTarget.Windows)
        (Internal)
        0)
      0)
    (=
      (be_facts.compiler-backend-outgoing-stack-arg-offset
        (be_state.CompilerBackendTarget.Windows)
        (Internal)
        1)
      8)))

;; Lower source to exercise the extern's actual identity. The IR text reader
;; already gives the same spelling a distinct, generated symbol.
(define (check-returning-extern-calls [source : String]) : unit
  (let
    [control
      (string.replace
        (string.replace (string.copy (& source)) "tl_div_abort" "second")
        "tl_div_abort"
        "second")]
    (for [abi (iterator.range 0 2)]
      (let
        [target : be_state.CompilerBackendTarget
          (if (= abi 0)
            (Linux)
            (Windows))]
        [expected
          (match (compiler-backend-emit-source-opt2-for-target
            (string.copy (& control))
            target)
            [(Ok asm) (compiler-backend-asm-function-body asm "_tl_sum")]
            [(Err _) ""])]
        [actual
          (match (compiler-backend-emit-source-opt2-for-target
            (string.copy (& source))
            target)
            [(Ok asm) (compiler-backend-asm-function-body asm "_tl_sum")]
            [(Err _) ""])]
        (test.assert-true
          (asm-has? expected "call first_value\n" "call second_value\n")
          "the control calls both providers")
        (test.assert-true
          (string.eq actual expected)
          "renaming a returning extern must preserve the live first result")))))

(test
  backend-returning-extern-u32
  (check-returning-extern-calls
    "(unsafe (extern (value) : u32 (:symbol \"first_value\")))
(unsafe (extern (tl_div_abort) : u32 (:symbol \"second_value\")))
(define (sum) (:cold) : i64 (+ (cast (unsafe (value)) : i64) (cast (unsafe (tl_div_abort)) : i64)))
(define (main) : i64 (sum))"))

(test
  backend-returning-extern-unit
  (check-returning-extern-calls
    "(unsafe (extern (value) : u32 (:symbol \"first_value\")))
(unsafe (extern (tl_div_abort) : unit (:symbol \"second_value\")))
(define (sum) (:cold) : i64
  (let [x (cast (unsafe (value)) : i64)] (unsafe (tl_div_abort)) (+ x 31)))
(define (main) : i64 (sum))"))

;; A `tl_` spelling must not select the runtime's internal convention: the
;; struct result and argument follow each target's C ABI (#11646).
(test
  backend-returning-extern-struct
  (check-returning-extern-calls
    "(defstruct Wide (:repr c) (a u64) (b u64))
(defstruct Large (:repr c) (a i64) (b i64) (c i64))
(unsafe (extern (value [arg : Large]) : Wide (:symbol \"first_value\")))
(unsafe (extern (tl_div_abort [arg : Large]) : Wide (:symbol \"second_value\")))
(define (sum [arg : Large]) (:cold) : i64
  (let [p : Wide (unsafe (value arg))] [q : Wide (unsafe (tl_div_abort arg))]
    (+ (cast p.a : i64) (cast q.b : i64))))
(define (main) : i64 (sum (Large 1 2 3)))"))

;; A C extern used as a function value follows the Win64 C ABI (#11657): a
;; 16-, 12- or 24-byte struct result comes back through a writable pointer in
;; RCX and such an argument goes by reference, while an 8-byte struct travels in
;; a general-purpose register both ways.
(test
  backend-extern-function-value-win64
  (for [row (iterator.range 0 4)]
    (let
      [fields : String
        (cond
          [(= row 0) "(a u64) (b u64)"]
          [(= row 1) "(a i32) (b i32) (c i32)"]
          [(= row 2) "(a i64) (b i64) (c i64)"]
          [else "(a f32) (b f32)"])]
      [source : String
        (str_cat.str-cat
          "(defstruct S (:repr c) "
          fields
          ")
(unsafe (extern (make [n : u64]) : S (:symbol \"c_make\")))
(unsafe (extern (score [k : i64] [s : S]) : i64 (:symbol \"c_score\")))
(define (apply-make [f : (-> u64 S)]) (:cold) : S (f (cast 17 : u64)))
(define (apply-score [f : (-> i64 S i64)] [s : S]) (:cold) : i64 (f 5 s))
(define (main) : i64 (apply-score (unsafe score) (apply-make (unsafe make))))")]
      [asm : String
        (match (compiler-backend-emit-source-opt2-for-target source (Windows))
          [(Ok text) text]
          [(Err _) ""])]
      ;; Each provider has one call, in the wrapper. The caller passes a buffer
      ;; for a 12- or 16-byte result and reads it from there. A 24-byte result already has an internal
      ;; result pointer, which must reach RCX; `n`, spilled or in RDX, must not.
      (test.assert-true
        (cond
          [(< row 2)
            (asm-has?
              asm
              "    leaq 32(%rsp), %rcx\n    call c_make\n    movq 32(%rsp), %rax\n")]
          [(= row 2)
            (and
              (asm-has? asm ", %rcx\n    call c_make\n")
              (asm-lacks?
                asm
                "movq %rdx, %rcx\n    call c_make\n"
                "(%rsp), %rcx\n    call c_make\n"))]
          [else (asm-has? asm "    call c_make\n    movq %rax, %xmm")])
        (str_cat.str-cat "extern value result ABI: " fields))
      (test.assert-true
        (if (< row 3)
          (if (= row 0)
            (asm-has?
              asm
              "    movq %rdx, 32(%rsp)\n    movq %rsi, 40(%rsp)\n    leaq 32(%rsp), %rdx\n    call c_score\n")
            (asm-has? asm "    movq %rax, %rdx\n    call c_score\n"))
          (asm-has? asm "    movq %xmm" ", %rdx\n    call c_score\n"))
        (str_cat.str-cat "extern value argument ABI: " fields)))))

(define (compiler-backend-target-policy-isolation-ok?) : bool
  (let
    [intern-state : ci.InternCompatState
      (ci.intern-compat-state-capture-active)]
    [state-a : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [state-b : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new intern-state)]
    [linux : be_state.CompilerBackendTargetPolicy
      (be_state.compiler-backend-target-policy-new
        be_state.CompilerBackendTarget.Linux)]
    [windows : be_state.CompilerBackendTargetPolicy
      (be_state.compiler-backend-target-policy-new
        be_state.CompilerBackendTarget.Windows)]
    [_install : unit
      (begin
        (be_state.compiler-backend-state-set-emission-target-policy!
          state-a
          linux)
        (be_state.compiler-backend-state-set-emission-target-policy!
          state-b
          windows))]
    [a-before : be_state.CompilerBackendTargetPolicy
      (be_state.compiler-backend-state-emission-target-policy state-a)]
    [b-before : be_state.CompilerBackendTargetPolicy
      (be_state.compiler-backend-state-emission-target-policy state-b)]
    [_retarget-a : unit
      (be_state.compiler-backend-state-set-emission-target-policy!
        state-a
        windows)]
    [a-after : be_state.CompilerBackendTargetPolicy
      (be_state.compiler-backend-state-emission-target-policy state-a)]
    [b-after : be_state.CompilerBackendTargetPolicy
      (be_state.compiler-backend-state-emission-target-policy state-b)]
    (and
      a-before.linux
      (not a-before.windows)
      a-before.linux-syscall
      (cabi.compiler-abi-linux? a-before.abi)
      (match a-before.object-format
        [(Elf) true]
        [_ false])
      b-before.windows
      (not b-before.linux)
      b-before.seh-unwind
      (cabi.compiler-abi-windows? b-before.abi)
      (match b-before.object-format
        [(Coff) true]
        [_ false])
      a-after.windows
      b-after.windows)))

(define (compiler-backend-placement-test-block
  [name : String]
  [instrs : ir.CompilerIrInstrSeq]) : ir.CompilerIrBlock
  (Block (ir.compiler-ir-label (& name)) instrs))

;; The Windows end of the pass, built at the IR level so no source-level
;; transform (the unroller renames this exact loop) can move the shape out from
;; under the check. One counting loop over a parameter bound, emitted for the
;; SEH target:
;;
;;   entry:  %1 = 0            ; jump header
;;   header: %2 = phi(%1, %4)  ; %3 = lt %2, %0 ; branch %3, body, exit
;;   body:   %5 = %2           ; jump latch
;;   latch:  %4 = %2 + 1       ; jump header
;;   exit:   return %2
(define (compiler-backend-placement-seh-function) : ir.CompilerIrFunction
  (Function
    (ci.intern "placement_loop")
    (irt.params "n=%0:i64")
    (I64)
    7
    (irt.blocks
      "entry:
             %1 = mov 0 : i64
             jump header
           header:
             %2 = phi [%1, entry], [%4, latch] : i64
             %3 = lt %2, %0 : i64
             branch %3, body, exit
           body:
             %5 = mov %2 : i64
             %6 = call placement_step(%5) : i64
             jump latch
           latch:
             %4 = add %2, 1 : i64
             jump header
           exit:
             return %2")
    Ordinary
    false))

(define (compiler-backend-placement-seh-main) : ir.CompilerIrFunction
  (Function
    (ci.intern "main")
    (ir.compiler-ir-param-seq-empty)
    (I64)
    1
    (ir.compiler-ir-blocks
      (compiler-backend-placement-test-block
        "entry"
        (ir.compiler-ir-instr-seq2
          (ir.ir-call 0 (ci.intern "placement_loop") (One (I64 4)) (I64))
          (Return (Some (Var 0))))))
    Ordinary
    false))

;; This fixture reaches emission without lowering a source first, so nothing
;; upstream has installed builtin ids for whatever intern table the checks
;; before it left active -- the same install the smoke driver performs before
;; the suite, and the one `compiler-builtin-refresh!` fails closed on.
(define (compiler-backend-placement-seh-program) : ir.CompilerIrProgram
  (cbi.compiler-builtin-initialize-for-parse!)
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (compiler-backend-placement-seh-function)
      (ir.compiler-ir-function-seq-prepend
        (compiler-backend-placement-seh-main)
        (ir.compiler-ir-function-seq-empty)))
    (ir.compiler-ir-extern-seq1
      (irt.ir-text-extern-line
        "extern @placement_step symbol \"placement_step\" : (-> i64 i64) abi c"))
    (ir.CompilerIrReturnStorageAuthority.None)))

;; Rotation moves whole blocks, and on Windows the unwind description is
;; positional: the prologue notes describe the entry instructions and nothing
;; else may sit between them and the end of the prologue. The entry-first rule
;; is what guarantees that, and this is the check that it holds while a loop
;; below it is rotated. The unwind lowering only accepts that shape: any other
;; line in the prologue, or a note in the body, keeps the `.seh_` directives.
(define (compiler-backend-placement-windows-seh-shape-ok?) : bool
  (match (mir_text.emit-program-for-target
    (compiler-backend-placement-seh-program)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (let
        [entry : i64
          (backend.compiler-backend-string-find-from
            asm
            "_tl_placement_loop:\n"
            0)]
        ;; the loop test's own label, and the jump the test ends with
        [label : i64
          (backend.compiler-backend-string-find-from asm "_header:\n" 0)]
        [back : i64
          (backend.compiler-backend-string-find-from asm "    jl .Lf0_body\n" 0)]
        [end : i64
          (if (< entry 0)
            -1
            (backend.compiler-backend-string-find-from
              asm
              ".L_tl_seh_end_"
              entry))]
        (and
          (>= entry 0)
          (< entry label)
          ;; rotation put the test below the body, so it jumps back up ...
          (< label back)
          (< back end)
          ;; ... the lowering accepted the function: no `.seh_` note is left in
          ;; it ...
          (let
            [note : i64
              (backend.compiler-backend-string-find-from asm "    .seh_" entry)]
            (or (< note 0) (> note end)))
          ;; ... and its record's 5-byte prologue is the entry `pushq` and `subq`
          (compiler-backend-win64-row-describes?
            (& asm)
            "_tl_placement_loop"
            "    .byte 1, 5, 2, 0\n    .byte 5, 146    # UWOP_ALLOC_SMALL 80\n    .byte 1, 48    # UWOP_PUSH_NONVOL %rbx\n")))]
    [(Err _) false]))

(define (compiler-backend-placement-ok?) : bool
  (compiler-backend-placement-windows-seh-shape-ok?))

;; ---------------------------------------------------------------------------
;; Inline storage for runtime-initialised aggregate globals (#7905).
;; ---------------------------------------------------------------------------
;; Every memory-class aggregate global is its own inline cell: `cell` is a
;; 16-byte memory aggregate and `triple` a 24-byte one.
(define (compiler-backend-inline-aggregate-global-source) : String
  "(defstruct Cell (slots (__tl_dyn-array i64)) (len i64))
(defstruct Triple (a i64) (b i64) (c i64))
(define cell : Cell (Cell (__tl_make-array i64 4) 4))
(define triple : Triple (Triple 1 2 3))
(define (install! [n : i64]) : unit
  (set! cell (Cell (__tl_make-array i64 n) n)))
(define (install3! [n : i64]) : unit
  (set! triple (Triple n n n)))
(define (peek [c : (& Cell)]) : i64 c.len)
(define (read-len) : i64 (+ (peek (& cell)) (+ cell.len triple.c)))
(define (main) : i64 (begin (install! 3) (install3! 4) (read-len)))")

;; The t2 shape: `observe` holds a reference to `cell` (a safe borrow, or a raw
;; pointer) across a call that rebinds it. The safe form is rejected with E0222
;; before reaching the backend (#7904). The raw form shares the inline-home
;; assertions: the rebind copies into the global's one home, so the alias reads
;; the new value.
(define (compiler-backend-inline-aggregate-global-escape-source
  [raw-alias : bool]) : String
  (str_cat.str-cat
    "(defstruct Cell (slots (__tl_dyn-array i64)) (len i64))
(define cell : Cell (Cell (__tl_make-array i64 4) 4))
(define (install! [n : i64]) : unit
  (set! cell (Cell (__tl_make-array i64 n) n)))
"
    (if raw-alias
      "(define (observe [c : (MutPtr Cell)]) : i64
  (begin (install! 9) (unsafe (deref c).len)))
(define (main) : i64 (unsafe (observe (ptr-addr-of cell))))"
      "(define (observe [c : (& Cell)]) : i64 (begin (install! 9) c.len))
(define (main) : i64 (observe (& cell)))")))

;; `through` reads `cell` and calls through a function VALUE, so its callee set
;; is not enumerable; the global still has its one inline home.
(define (compiler-backend-inline-aggregate-global-indirect-source) : String
  "(defstruct Cell (slots (__tl_dyn-array i64)) (len i64))
(define cell : Cell (Cell (__tl_make-array i64 4) 4))
(define (install! [n : i64]) : unit
  (set! cell (Cell (__tl_make-array i64 n) n)))
(define (through [f : (-> i64 i64)] [n : i64]) : i64 (+ (f n) cell.len))
(define (twice [n : i64]) : i64 (* n 2))
(define (main) : i64 (begin (install! 3) (through twice 4)))")

(define (compiler-backend-inline-aggregate-global-shape-ok?) : bool
  (match (mir_text.emit-source
    (compiler-backend-inline-aggregate-global-source))
    [(Ok asm)
      (and
        ;; (i) the cell reserves the aggregate itself, not a box pointer.
        (asm-has? asm "\n.comm _tl_cell, 24, 8\n")
        (asm-has? asm "\n.comm _tl_triple, 24, 8\n")
        ;; (i) `CompilerIrValue.GlobalAddr` materialises as the symbol's address.
        (asm-has? asm "    leaq _tl_cell(%rip), %rdi\n")
        ;; (ii) a constant-offset field read folds to ONE rip-relative load.
        (asm-has? asm "    movq _tl_cell+16(%rip), %rax\n")
        (asm-has? asm "    movq _tl_triple+16(%rip), %rax\n")
        ;; ... and the cell is never read as a pointer any more.
        (asm-lacks? asm "    movq _tl_cell(%rip), %")
        (asm-lacks? asm "    movq _tl_triple(%rip), %")
        ;; (iii) the startup initializer writes the cell through its
        ;; leading sret pointer; nothing is copied after the call.
        (asm-has?
          asm
          "    leaq _tl_cell(%rip), %rdi\n    call _tl___global_init_cell\n")
        (asm-has?
          asm
          "    leaq _tl_triple(%rip), %rdi\n    call _tl___global_init_triple\n")
        (asm-lacks? asm "    movups %xmm0, _tl_cell(%rip)\n")
        (asm-lacks? asm "    movq %r10, _tl_triple+16(%rip)\n")
        ;; (iii) and `(set! g v)` copies the complete right-hand value once
        ;; into the same home: the home address, then 16 and 24 bytes.
        (asm-has?
          asm
          "    leaq _tl_cell(%rip), %rax\n    movups 16(%rsp), %xmm2\n    movups %xmm2, 0(%rax)\n    movq 32(%rsp), %rcx\n    movq %rcx, 16(%rax)\n"
          "    leaq _tl_triple(%rip), %rcx\n    movups (%rax), %xmm2\n    movups %xmm2, 0(%rcx)\n    movq 16(%rax), %rsi\n    movq %rsi, 16(%rcx)\n")
        (asm-lacks? asm "    movq %rax, _tl_cell(%rip)\n"))]
    [(Err _) false]))

(test
  backend-inline-global-load-pair
  (for [abi (iterator.range 0 2)]
    (let
      [program
        (irt.program
          "global @pair : PairStorage = runtime-init@init_pair inline 24 8
           function @init_pair(out=%0:u64) -> u64 vars 1 abi return-storage internal-leading arg 0 bytes 24 align 8 output PairStorage result u64 params (u64) source (-> PairStorage) cold {
           entry:
             return %0
           }
           function @fields() -> i64 vars 4 {
           entry:
             %0 = load &@pair : u64
             %1 = gep &@pair, 1 : i64
             %2 = load %1 : i64
             %3 = add %0, %2 : i64
             return %3
           }
           function @follow() -> i64 vars 2 {
           entry:
             %0 = load &@pair : u64
             %1 = load %0 : i64
             return %1
           }")]
      [state
        (be_state.compiler-backend-state-new
          (ci.intern-compat-state-capture-active))]
      [target : be_state.CompilerBackendTarget
        (if (= abi 0)
          (Linux)
          (Windows))]
      (be_state.compiler-backend-state-set-scalar-registers-enabled! state true)
      (match (compiler-backend-test-emit-program-with-state
        state
        target
        (& program)
        (& (ir.compiler-source-spans-empty))
        false)
        [(Ok asm)
          (let
            [body (compiler-backend-asm-function-body asm "_tl_fields")]
            [follow (compiler-backend-asm-function-body asm "_tl_follow")]
            (test.assert-true
              (and
                (asm-has? body "_tl_pair(%rip)" "_tl_pair+8(%rip)")
                (asm-lacks? body "leaq _tl_pair")
                (asm-has? follow "movq _tl_pair(%rip)")
                (asm-lacks? follow "leaq _tl_pair"))
              "field reads and the pointer chase use RIP-relative operands without staging the base"))]
        [(Err diag)
          (io.panic (cdiag.compiler-diagnostic-message (& (deref diag))))])
      (backend.compiler-backend-state-release-final-arenas! state))))

;; (iv) Windows keeps its own `.comm` alignment convention; every other inline
;; aggregate shape is target-independent.
(define (compiler-backend-inline-aggregate-global-windows-shape-ok?) : bool
  (match (mir_text.emit-source-for-target
    (compiler-backend-inline-aggregate-global-source)
    (be_state.CompilerBackendTarget.Windows))
    [(Ok asm)
      (and
        (asm-has? asm "\n.comm _tl_cell, 24, 3\n")
        (asm-has? asm "\n.comm _tl_triple, 24, 3\n")
        (asm-has? asm "    leaq _tl_cell(%rip), %rcx\n")
        (asm-has? asm "    movq _tl_cell+16(%rip), %rax\n")
        (asm-has? asm "    movq _tl_triple+16(%rip), %rax\n")
        (asm-has?
          asm
          "    leaq _tl_cell(%rip), %rcx\n    call _tl___global_init_cell\n")
        (asm-has?
          asm
          "    leaq _tl_triple(%rip), %rcx\n    call _tl___global_init_triple\n")
        (asm-lacks? asm "    movq _tl_cell(%rip), %"))]
    [(Err _) false]))

;; (v) SPEC 4.x: an initialized aggregate global is one storage home whose
;; assignment keeps that home. Globals a reader's call graph can rebind, or
;; that are read through an unenumerable indirect callee, therefore use the
;; same inline home as any other: a whole-aggregate reservation, the home's
;; address for a read, and a byte copy (never a box-pointer store) for the
;; rebind. The escape program's safe borrow held across such a rebind is
;; rejected (E0222, #7904); its raw-pointer form reads the updated home at
;; every optimization level.
(define (compiler-backend-inline-aggregate-global-excluded-shape-ok?
  [src : String]) : bool
  (match (mir_text.emit-source src)
    [(Ok asm)
      (and
        (asm-has? asm "\n.comm _tl_cell, 24, 8\n")
        (asm-has?
          asm
          "    leaq _tl_cell(%rip), %rdi\n    call _tl___global_init_cell\n")
        (asm-lacks? asm "    movq %rax, _tl_cell(%rip)\n")
        (asm-lacks? asm ".comm _tl_cell, 8, 8\n")
        (asm-has? asm "    leaq _tl_cell(%rip), ")
        (asm-lacks? asm "    movq _tl_cell(%rip), ")
        (not
          (let
            [needle (compiler-backend-todo-marker)]
            (asm-has? asm needle))))]
    [(Err _) false]))

(define (compiler-backend-inline-aggregate-global-safety-ok?) : bool
  (and
    (match (mir_text.emit-source
      (compiler-backend-inline-aggregate-global-escape-source false))
      [(Err diagnostic)
        (string.eq
          (cdiag.compiler-diagnostic-code-or-empty (__tl-box-place diagnostic))
          "E0222")]
      [(Ok _) false])
    (compiler-backend-inline-aggregate-global-excluded-shape-ok?
      (compiler-backend-inline-aggregate-global-escape-source true))
    (compiler-backend-inline-aggregate-global-excluded-shape-ok?
      (compiler-backend-inline-aggregate-global-indirect-source))))

;; The object image holds a `.bss` reservation of the whole aggregate, the
;; symbol's ADDRESS for `&@g`, and a byte copy for the rebind rather than a
;; pointer store.
(define (compiler-backend-inline-aggregate-global-object-shape-ok?) : bool
  (and
    (compiler-backend-final-source-assembles?
      (compiler-backend-inline-aggregate-global-source)
      (Linux))
    (compiler-backend-final-source-assembles?
      (compiler-backend-inline-aggregate-global-source)
      (Windows))))

;; Each caller has two fault sites. Check the actual calls, since a
;; runtime definition alone says nothing about the symbol they use.
(define (compiler-backend-plain-abort-caller?
  [body : String]
  [symbol : (& str)]
  [windows? : bool]) : bool
  (let
    [trap (str_cat.str-cat "    call " symbol "\n    ud2\n")]
    [bounds? (string.eq symbol "tl_oob_abort")]
    ;; Every failing test of a check leaves for one shared cold call.
    (and
      (= (test_support.compiler-backend-string-count body "    call ") 1)
      (= (test_support.compiler-backend-string-count body trap) 1)
      (or
        (not bounds?)
        (asm-has?
          body
          "    jae .Lf0_ok.cold\n"
          "    jbe .Lf0_ok.cold\n"
          ".Lf0_ok.cold:\n    call tl_oob_abort\n"))
      (or
        (not windows?)
        (and
          (= (test_support.compiler-backend-string-count body "    subq ") 1)
          (asm-lacks? body "pushq " "popq ")
          (asm-has? body "    subq $40, %rsp\n" "    addq $40, %rsp\n    ret\n"))))))

;; Empty spans exercise the plain guards produced by declaration macros.
(test
  backend-plain-scalar-abort-calls
  (cbi.compiler-builtin-initialize-for-parse!)
  (for [abi (iterator.range 0 2)]
    (let
      [program
        (irt.program
          "extern @tl_oob_abort symbol \"other_bounds\" : (-> i64) abi c
extern @tl_div_abort symbol \"other_div\" : (-> i64) abi c
extern @tl_shift_abort symbol \"other_shift\" : (-> i64) abi c
extern @foreign symbol \"OtherEight\" : (-> i64 i64 i64 i64 i64 i64 i64 i64 i64) abi c
function @idx(i=%0:i64, n=%1:i64) -> i64 vars 2 {
entry:
  bounds_check %0, %1 message \"ok\"
  bounds_check 1, %1 message \"const_ok\"
  return %0
}
function @quot(x=%0:i64, d=%1:i64) -> i64 vars 3 {
entry:
  %2 = div %0, %1 : i64
  return %2
}
function @last(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64, g=%6:i64, h=%7:i64) -> i64 vars 15 cold {
entry:
  %8 = add %0, %1 : i64
  %9 = add %8, %2 : i64
  %10 = add %9, %3 : i64
  %11 = add %10, %4 : i64
  %12 = add %11, %5 : i64
  %13 = mod %6, %7 : i64
  %14 = add %12, %13 : i64
  return %14
}
function @shift(x=%0:i64, n=%1:i64) -> i64 vars 3 {
entry:
  %2 = shl %0, %1 : i64
  return %2
}
function @saved(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64, g=%6:i64, h=%7:i64, i=%8:i64) -> i64 vars 17 cold {
entry:
  %9 = shl %0, %1 : i64
  %10 = add %9, %2 : i64
  %11 = add %10, %3 : i64
  %12 = add %11, %4 : i64
  %13 = add %12, %5 : i64
  %14 = add %13, %6 : i64
  %15 = add %14, %7 : i64
  %16 = add %15, %8 : i64
  return %16
}
function @eight(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64, g=%6:i64, h=%7:i64) -> i64 vars 14 cold {
entry:
  %8 = mod %6, %7 : i64
  %11 = div %6, %7 : i64
  %12 = call foreign(%0, %1, %2, %3, %4, %5, %6, %7) : i64
  %13 = add %11, %12 : i64
  %10 = add %8, %13 : i64
  return %10
}
function @safe(x=%0:i64) -> i64 vars 2 {
entry:
  %1 = shl %0, 3 : i64
  return %1
}
function @wrapped(i=%0:i64, n=%1:i64) -> i64 vars 6 {
entry:
  %2 = add %0, %1 : i64
  %3 = lt %2, 0 : i64
  branch %3, bare, checked
bare:
  return 0
checked:
  bounds_check %0, %1 message \"ok\"
  %4 = call tl_oob_abort() : i64
  %5 = add %4, 1 : i64
  return %5
}
function @explicit() -> i64 vars 3 {
entry:
  %0 = call tl_oob_abort() : i64
  %1 = call tl_div_abort() : i64
  %2 = call tl_shift_abort() : i64
  return %2
}")]
      [state
        (be_state.compiler-backend-state-new
          (ci.intern-compat-state-capture-active))]
      [target : be_state.CompilerBackendTarget
        (if (= abi 0)
          (Windows)
          (Linux))]
      (be_state.compiler-backend-state-set-scalar-registers-enabled! state true)
      (match (compiler-backend-test-emit-program-with-state
        state
        target
        (& program)
        (& (ir.compiler-source-spans-empty))
        false)
        [(Err _) (test.assert-true false "plain guard program must emit")]
        [(Ok asm)
          (let
            [windows? (= abi 0)]
            [last (compiler-backend-asm-function-body asm "_tl_last")]
            [safe (compiler-backend-asm-function-body asm "_tl_safe")]
            [wrapped (compiler-backend-asm-function-body asm "_tl_wrapped")]
            [explicit (compiler-backend-asm-function-body asm "_tl_explicit")]
            (when
              windows?
              (let
                [obj
                  (match (windows_asm.assemble-windows-x64 (& asm))
                    [(Ok bytes) bytes]
                    [(Err message) (io.panic message)])]
                [divs (array "tl_div_abort")]
                [shifts (array "tl_shift_abort")]
                [none : (Array i64 0) (array)]
                (check-win64-push-frame
                  (& obj)
                  "_tl_idx"
                  (& none)
                  40
                  (& (array "tl_oob_abort")))
                (check-win64-push-frame (& obj) "_tl_quot" (& none) 40 (& divs))
                (check-win64-push-frame (& obj) "_tl_last" (& none) 40 (& divs))
                (check-win64-push-frame
                  (& obj)
                  "_tl_shift"
                  (& none)
                  40
                  (& shifts))
                (check-win64-push-frame
                  (& obj)
                  "_tl_saved"
                  (& (array 3 12 15))
                  72
                  (& shifts))
                (check-win64-push-frame
                  (& obj)
                  "_tl_eight"
                  (& (array 13 14 15))
                  88
                  (& (array "OtherEight" "tl_div_abort")))
                (test.assert-true
                  (asm-has?
                    (compiler-backend-asm-function-body asm "_tl_saved")
                    "movq 80(%rsp),"
                    "movq 88(%rsp),"
                    "movq 96(%rsp),"
                    "addq $48, %rsp\n    popq %r15\n    popq %r12\n    popq %rbx\n    ret")
                  "three incoming words follow the pushes, home area and return address")
                (test.assert-true
                  (asm-has?
                    (compiler-backend-asm-function-body asm "_tl_eight")
                    "movq 96(%rsp),"
                    "movq 104(%rsp),"
                    ", 32(%rsp)"
                    ", 40(%rsp)"
                    ", 48(%rsp)"
                    ", 56(%rsp)")
                  "guards share the outgoing area with the eight-word C call")))
            (unless
              windows?
              (test.assert-true
                (asm-has?
                  wrapped
                  "call other_bounds\n"
                  "call tl_oob_abort\n    ud2\n")
                "a shared failure target keeps both plain abort calls"))
            (test.assert-true
              (compiler-backend-plain-abort-caller?
                (compiler-backend-asm-function-body asm "_tl_idx")
                "tl_oob_abort"
                windows?)
              "ordinary and folded bounds checks")
            (test.assert-true
              (compiler-backend-plain-abort-caller?
                (compiler-backend-asm-function-body asm "_tl_quot")
                "tl_div_abort"
                windows?)
              "division by zero and signed overflow")
            (test.assert-true
              (and
                (or
                  (not windows?)
                  (asm-has? last "movq 48(%rsp)," "movq 56(%rsp),"))
                (compiler-backend-plain-abort-caller?
                  last
                  "tl_div_abort"
                  windows?))
              "stack arguments follow the real guard frame without dead local homes")
            (test.assert-true
              (compiler-backend-plain-abort-caller?
                (compiler-backend-asm-function-body asm "_tl_shift")
                "tl_shift_abort"
                windows?)
              "negative and excessive shifts")
            (test.assert-true
              (and
                (asm-has?
                  explicit
                  "call other_bounds\n"
                  "call other_div\n"
                  "call other_shift\n")
                (asm-lacks? explicit "ud2"))
              "explicit extern calls keep their aliases and can return")
            (test.assert-true
              (and
                (asm-has? safe "    ret")
                (asm-lacks? safe "call " ".seh_stackalloc"))
              "a proven-safe shift remains a leaf"))])
      (backend.compiler-backend-state-release-final-arenas! state))))

;; Shift counts proven in range (compiler-backend-shift-count-bounds): a var
;; whose every definition is a `bit_and` with a literal c >= 0 is bounded by the
;; largest such c (stored plus one); a parameter, any other definition, a
;; negative literal leaves it unbounded (-1), and lending it changes nothing.
(define (compiler-backend-shift-count-bounds-ok?) : bool
  (let
    [bounds : (__tl_dyn-array i64)
      (be_prepare.compiler-backend-shift-count-bounds
        13
        (& (irt.params "x=%0:i64"))
        (&
          (irt.blocks
            "entry:
             %1 = bit_and %0, 63 : i64
             %2 = bit_and 7, %0 : i64
             %3 = bit_and %0, 31 : i64
             %3 = mov %0 : i64
             %4 = bit_and %0, -1 : i64
             %5 = bit_and %0, 15 : i64
             %6 = lend %5 : i64
             %7 = bit_and %1, 40 : i64
             %7 = bit_and %2, 9 : i64
             %9 = cast %1 : i64 to u64
             %10 = cast %0 : i64 to u64
             %11 = cast %9 : u64 to i64
             %12 = cast %2 : i64 to i32")))]
    (and
      (= (array-ref bounds 0) -1)
      (= (array-ref bounds 1) 64)
      (= (array-ref bounds 2) 8)
      (= (array-ref bounds 3) -1)
      (= (array-ref bounds 4) -1)
      (= (array-ref bounds 5) 16)
      (= (array-ref bounds 6) -1)
      (= (array-ref bounds 7) 41)
      (= (array-ref bounds 8) 0)
      ;; A same-width cast takes its source's bound; a cast source, a
      ;; parameter source or a narrowing cast gives none.
      (= (array-ref bounds 9) 64)
      (= (array-ref bounds 10) -1)
      (= (array-ref bounds 11) -1)
      (= (array-ref bounds 12) -1))))

(test
  backend-extern-data-object-symbols
  (for [mode (iterator.range 0 6)]
    (let
      [target : be_state.CompilerBackendTarget
        (if (< mode 3)
          (Linux)
          (Windows))]
      [source : String
        "(unsafe (extern foreign-data (:symbol \"foreign-exact\") : i64))
(unsafe (extern plain : i64))
(unsafe (extern (touch) : i64))
(define saved : (MutPtr i64) (unsafe (ptr-addr-of foreign-data)))
(define local : i64 7)
(define (main) : i64
  (begin
    (unsafe (set! foreign-data 40))
    (unsafe (set! plain 2))
    (set! local 9)
    (unsafe (touch))
    (+ (unsafe (ptr-read saved)) (+ (unsafe foreign-data) (+ (unsafe plain) local)))))"]
      [emitted : be_state.ResultCompilerBackend
        (match (test_support.compiler-backend-lower-source-for-target
          source
          target)
          [(Err diag) (Err diag)]
          [(Ok program spans lower-owner)
            (let
              [result : be_state.ResultCompilerBackend
                (match (opt.optimize-program-with-spans-and-level
                  (& program)
                  spans
                  (% mode 3))
                  [(Program optimized optimized-spans)
                    (mir_text.emit-program-target-with-mode
                      optimized
                      target
                      (Scalar)
                      optimized-spans
                      true)])]
              (lower.compiler-lower-arena-state-release!
                (lower.compiler-lower-state-arenas lower-owner))
              result)])]
      (match emitted
        [(Ok text)
          (test.assert-true
            (and
              (asm-has? text "foreign_exact(%rip)" "plain(%rip)" "_tl_local")
              (asm-lacks? text "_tl_foreign_data" "_tl_plain"))
            "external data operations name the actual link symbols")
          (match (source_tests.assemble-for-target (& text) target)
            [(Ok obj)
              (test.assert-true
                (and
                  (string.contains (& obj) "foreign_exact")
                  (string.contains (& obj) "plain"))
                "the emitted object includes the external data symbols")]
            [(Err message) (io.panic message)])]
        [(Err _) (io.panic "external data emission failed")]))))

(test
  backend-global-symbol-emission-owner
  (let
    [name : i64 (ci.intern "shared-data")]
    [alpha : i64 (ci.intern "foreign-alpha?")]
    [beta : i64 (ci.intern "foreign_beta")]
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [bases : i64 (ast.ast-node-pool-reader-type-segment-bases)]
    [profile : profile_state.CompilerProfileState
      (profile_state.compiler-profile-state-new)]
    (for [mode (iterator.range 0 4)]
      (let
        [link : String
          (if (= mode 0)
            "foreign_alpha_question"
            "foreign_beta")]
        [index : be_state.CompilerBackendProgramIndex
          (be_facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
            state
            bases
            (& (ir.compiler-ir-global-seq-empty))
            (& (ir.compiler-ir-function-seq-empty))
            (&
              (if (= mode 2)
                (ir.compiler-ir-extern-seq-empty)
                (ir.compiler-ir-extern-seq1
                  (ir.CompilerIrExtern.Extern
                    name
                    name
                    "shared-data"
                    ast.AstType.I64
                    ast.AstExternAbi.C
                    (if (= mode 0)
                      alpha
                      beta)
                    (ast.ast-extern-link-input-list-new)
                    false
                    (ir.CompilerIrReturnStorage.None)
                    false
                    (ir.CompilerIrGlobalStorage.Word)
                    false))))
            profile)]
        (test.assert-owned-string-eq
          (be_operand.compiler-backend-function-or-global-addr-symbol
            index
            name)
          (if (= mode 2)
            "_tl_shared_data"
            (string.copy (& link)))
          "address emission uses the current program's link symbol")
        (test.assert-true
          (asm-ok?
            (test_support.compiler-backend-global-init-text
              bases
              (& ast.AstType.I64)
              (& (Const (GlobalAddr name)))
              index)
            (has
              (if (= mode 2)
                "_tl_shared_data"
                (string.copy (& link)))))
          "static address initializers resolve external data")
        (be_state.compiler-backend-state-user-symbol-cache-reset! state)
        (test.assert-owned-string-eq
          (be_operand.compiler-backend-function-or-global-addr-symbol
            index
            name)
          (if (= mode 2)
            "_tl_shared_data"
            link)
          "function cache reset keeps program symbol authority")))
    (backend.compiler-backend-state-release-final-arenas! state)))

(define (compiler-backend-self-test) : i64
  (if (and
    (compiler-backend-packed-literal-records-ok?)
    (compiler-backend-shift-count-bounds-ok?)
    (compiler-backend-resetting-entry-live-session-guard-ok?)
    (source_tests.self-test)
    (compiler-backend-inline-aggregate-global-shape-ok?)
    (compiler-backend-inline-aggregate-global-windows-shape-ok?)
    (compiler-backend-inline-aggregate-global-safety-ok?)
    (compiler-backend-inline-aggregate-global-object-shape-ok?)
    (and
      (and
        (compiler-backend-global-type-table-ok?)
        (compiler-backend-target-model-ok? (compiler-backend-smoke-source)))
      (compiler-backend-array-access-asm-ok?)
      (compiler-backend-make-array-ok?)
      (compiler-backend-source-ok? (compiler-backend-smoke-source))
      (and
        (compiler-backend-final-image-shape-ok?)
        (compiler-backend-final-tlci-macro-entry-gate-ok?)
        (compiler-backend-final-phi-edge-copy-ok?)
        (compiler-backend-final-branch-flags-ok?)
        (compiler-backend-object-terminal-labels-ok?)
        (compiler-backend-coff-renders-real-text-ok?)
        (compiler-backend-windows-object-unit-main-zero-ok?)
        (compiler-backend-windows-object-load-stores-dst-ok?)
        (compiler-backend-windows-object-stack-param-spill-ok?)
        (compiler-backend-elf-renders-real-text-ok?)
        (compiler-backend-pic-ok?)
        (compiler-backend-deterministic-ok? (compiler-backend-smoke-source))
        (compiler-backend-explicit-state-routes-serial-parity-ok?)
        (compiler-backend-explicit-state-target-pic-policy-ok?)
        (compiler-backend-target-policy-isolation-ok?)
        (compiler-backend-duplicate-failure-reset-ok?))
      (compiler-backend-string-ok?)
      (and
        (compiler-backend-address-mode-fusion-ok?)
        (compiler-backend-any-arity-stack-arg-shape-ok?)
        (compiler-backend-callful-preheader-wide-literal-ok?)
        (compiler-backend-spmd-call-loop-divmod-ok?)
        (compiler-backend-syscall-source-ok?)
        (compiler-backend-float-to-u64-threshold-collection-ok?)
        (compiler-backend-entry-rejection-ok?
          (& (compiler-backend-missing-main-source))
          "executable has no `main`")
        (compiler-backend-entry-rejection-ok?
          (& (compiler-backend-main-parameters-source))
          "executable `main` takes no parameters")
        (compiler-backend-entry-rejection-ok?
          (& (compiler-backend-main-unit-parameter-source))
          "executable `main` takes no parameters")
        (compiler-backend-entry-rejection-ok?
          (& (compiler-backend-main-struct-result-source))
          "executable `main` must return `i64` or `unit`")
        (compiler-backend-entry-rejection-ok?
          (& (compiler-backend-main-string-result-source))
          "executable `main` must return `i64` or `unit`")
        (compiler-backend-entry-rejection-ok?
          (& (compiler-backend-main-bool-result-source))
          "executable `main` must return `i64` or `unit`"))
      (and
        (compiler-backend-aggregate-ok?)
        (compiler-backend-private-abi-decoding-ok?)
        (compiler-backend-ir-owned-private-abi-ok?)
        (compiler-backend-private-abi-signature-seeding-ok?)
        (compiler-backend-slice-reference-abi-classifiers-ok?)
        (compiler-backend-branded-arena-abi-ok?)
        (compiler-backend-slice-reference-abi-registers-ok?)
        (compiler-backend-descriptor-pair-ok?)
        (compiler-backend-final-windows-stack-probe-ok?)
        (compiler-backend-final-scalar-encoding-ok?)))
    (and
      (compiler-backend-literal-payload-ok?)
      (and
        (compiler-backend-enum-match-ok?)
        (compiler-backend-never-branch-register-group-ok?))
      (and
        (compiler-backend-regalloc-ok?)
        (compiler-backend-stack-only-frame-color-ok?)
        (compiler-backend-call-save-r9-wrap-ok?)
        (compiler-backend-shifted-loop-bound-win64-ok?)
        (compiler-backend-wide-bit-test-mask-ok?)
        (compiler-backend-shared-compare-duplication-ok?)
        (compiler-backend-flags-reuse-runtime-ok?)
        (compiler-backend-tail-dispatch-no-csr-ok?)
        (compiler-backend-fusion-pin-store-fusion-ok?))
      (compiler-backend-emit-shapes-ok?)
      (and
        (compiler-backend-f64-ok?)
        (compiler-backend-f64-neg-sign-mask-ok?)
        (compiler-backend-f32-neg-sign-mask-ok?)
        (compiler-backend-float-sqrt-source-ok?)
        (compiler-backend-float-bitcast-source-ok?)
        (compiler-backend-literal-float-to-bits-ok?)
        (compiler-backend-f32-literal-binop-ok?))
      (compiler-backend-bool-control-flow-ok?)
      (and
        (compiler-backend-stack-args-ok?)
        (compiler-backend-direct-tail-call-ok?)
        (compiler-backend-frame-tail-ok?)
        (compiler-backend-indirect-tail-call-ok?)))
    (and
      (and
        (compiler-backend-instr-diagnostics-ok?)
        (compiler-backend-source-span-symbol-provenance-ok?)
        (compiler-backend-debug-disabled-sparse-paths-ok?)
        (compiler-backend-debug-path-remap-ok?)
        (compiler-backend-backtrace-metadata-shape-ok?)
        (compiler-backend-debug-file-index-emission-arena-ok?)
        (compiler-backend-user-symbol-cache-emission-arena-ok?)
        (compiler-backend-representation-arena-reuse-ok?)
        (compiler-backend-ir-walkers-fail-closed-ok?))
      (compiler-backend-optimizer-rewrite-diagnostic-ok?)
      (and
        (compiler-backend-runtime-helper-asm-ok?)
        (compiler-backend-str-view-runtime-helper-asm-ok?)
        (compiler-backend-unused-str-view-extern-ok?)
        (compiler-backend-unused-foreign-link-extern-ok?)
        (compiler-backend-source-referenced-foreign-link-extern-ok?)
        (compiler-backend-runtime-helper-inventory-ok?)
        (compiler-backend-runtime-memchr-functions-ok?)
        (compiler-backend-runtime-atomic-wrapper-asm-ok?)
        (compiler-backend-runtime-tls-wrapper-asm-ok?)
        (compiler-backend-runtime-global-inventory-ok?)
        (compiler-backend-runtime-page-call-inventory-ok?)
        (compiler-backend-runtime-arena-root-current-ok?)
        (compiler-backend-profile-runtime-split-ok?))
      (compiler-backend-alloc-runtime-arena-ok?)
      (compiler-backend-region-ok?)
      (compiler-backend-process-fallback-absent-ok?)
      (compiler-backend-windows-process-fallback-absent-ok?)
      (and
        (compiler-backend-append-file-status-ok?)
        (compiler-backend-private-io-fs-runtime-labels-ok?)))
    (compiler-backend-fs-runtime-ok?)
    (compiler-backend-windows-fs-runtime-ok?)
    (compiler-backend-fs-read-dir-runtime-removed-ok?)
    (compiler-backend-fs-metadata-runtime-removed-ok?)
    (compiler-backend-fs-current-dir-extern-only-ok?)
    (compiler-backend-windows-fs-current-dir-extern-only-ok?)
    (and
      (compiler-backend-user-helper-name-ok?)
      (compiler-backend-file-handle-open-close-runtime-ok?)
      (and
        (compiler-backend-string-runtime-ok?)
        (compiler-backend-shadowed-string-helpers-ok?)
        (compiler-backend-windows-external-call-ok?))
      (and
        (compiler-backend-env-runtime-ok?)
        (compiler-backend-stdlib-env-runtime-ok?))
      (compiler-backend-regalloc-f64-ok?)
      (compiler-backend-runtime-coexist-ok?)
      (and
        (compiler-backend-module-symbol-ok?)
        (compiler-backend-clean-module-symbol-collision-ok?)
        (compiler-backend-program-argv-entry-capture-ok?)
        (compiler-backend-arg-runtime-abort-ok?)))
    (compiler-backend-windows-env-runtime-ok?)
    (compiler-backend-extern-metadata-symbol-ok?)
    (compiler-backend-extern-value-fnptr-ok?)
    (compiler-backend-mutable-global-function-value-ok?)
    (compiler-backend-varargs-ffi-ok?)
    (compiler-backend-c-abi-bool-return-ok?)
    (compiler-backend-c-abi-aggregate-ok?)
    (compiler-backend-c-abi-sret-aggregate-windows-ok?)
    (compiler-backend-c-abi-byref-aggregate-arg-windows-ok?)
    (compiler-backend-c-abi-win64-enum-aggregate-ok?)
    (compiler-backend-c-abi-sysv-register-aggregate-arg-linux-ok?)
    (compiler-backend-c-abi-sysv-memory-aggregate-arg-linux-ok?)
    (compiler-backend-c-abi-sysv-two-register-return-linux-ok?)
    (and
      (compiler-backend-string-ref-shape-ok?)
      (compiler-backend-fixed-array-shape-ok?)
      (and
        (compiler-backend-fixed-array-literal-shape-ok?)
        (compiler-backend-raw-pointer-fixture-shape-ok?)
        (compiler-backend-atomic-intrinsic-shape-ok?)
        (compiler-backend-volatile-intrinsic-shape-ok?))
      (and
        (compiler-backend-box-ok?)
        (compiler-backend-fast-alloc-next-load-ok?)
        (compiler-backend-outlined-fast-alloc-multi-size-ok?)
        (compiler-backend-outlined-alloc-alias-ok?)
        (compiler-backend-inline-aggregate-storage-ok?)))
    (compiler-backend-tuple-ok?)
    (compiler-backend-export-symbol-tests-ok?)
    (compiler-backend-closure-emit-shape-ok?)
    (compiler-backend-alloc-runtime-shape-ok?)
    (and
      (compiler-backend-scalar-wide-ops-ok?)
      (and
        (compiler-backend-scalar-div-mod-ok?)
        (compiler-backend-constant-divisor-strength-ok?))
      (compiler-backend-global-compare-width-ok?)
      (and
        (compiler-backend-f64-abi-ok?)
        (compiler-backend-register-f64-aggregate-ok?)
        (compiler-backend-register-f32-aggregate-ok?))
      (compiler-backend-win64-f64-abi-ok?)
      (compiler-backend-aggregate-storage-shape-ok?)
      (and
        (compiler-backend-shift-guard-ok?)
        (compiler-backend-scalar-shift-matrix-ok?))
      (and
        (compiler-backend-windows-runtime-guard-ok?)
        (compiler-backend-simd-vector-ok?)
        (compiler-backend-dispatch-variant-mode-ok?)
        (compiler-backend-state-one-word-ok?)
        (compiler-backend-user-symbol-cache-growth-ok?)
        (compiler-backend-user-symbol-cache-ok?)
        (compiler-backend-user-symbol-cache-compat-state-ok?)
        (compiler-backend-user-symbol-cache-persistent-equal-id-ok?)
        (compiler-backend-user-symbol-cache-generated-bound-ok?)
        (compiler-backend-user-symbol-cache-derived-ir-ok?)
        (compiler-backend-user-symbol-cache-scratch-ok?)
        (compiler-backend-runtime-leaf-user-symbol-ok?)
        (compiler-backend-program-index-id-maps-ok?)
        (compiler-backend-program-index-explicit-extern-ids-ok?)))
    (compiler-backend-final-scalar-coverage-ok?)
    (compiler-backend-final-call-abis-ok?)
    (compiler-backend-placement-ok?))
    42
    (io.panic "backend: smoke output mismatch")))

(define (compiler-backend-string-list-contains?
  [items : (& items be_state.BackendStringSeq)]
  [needle : String]) : bool
  (let
    [n : i64 items.len]
    (for [i (iterator.range 0 n)]
      (when (string.eq (array-ref items.slots i) needle) (return true)))
    false))

(define (compiler-backend-program-collections-new) : be_state.CompilerBackendProgramCollections
  (be_state.compiler-backend-program-collections-new))

(define (compiler-backend-global-type-table-ok?) : bool
  (match (regalloc.compiler-reg-value-type
    (compiler-backend-global-compare-types)
    (& (GlobalAddr (ci.intern "g_cap"))))
    [(Some (U64)) true]
    [_ false]))

(define (compiler-backend-program-index-build-with-profile-state
  [type-segment-bases : i64]
  [functions : ir.CompilerIrFunctionSeq]
  [externs : ir.CompilerIrExternSeq]
  [profile-state : profile_state.CompilerProfileState]) : be_state.CompilerBackendProgramIndex
  (be_facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
    (be_state.compiler-backend-state-new
      (ci.intern-compat-state-capture-active))
    type-segment-bases
    (& (ir.compiler-ir-global-seq-empty))
    (& functions)
    (& externs)
    profile-state))

(define (compiler-backend-program-index-build
  [type-segment-bases : i64]
  [functions : ir.CompilerIrFunctionSeq]
  [externs : ir.CompilerIrExternSeq]) : be_state.CompilerBackendProgramIndex
  (compiler-backend-program-index-build-with-profile-state
    type-segment-bases
    functions
    externs
    (profile_state.compiler-profile-state-new)))

(define (compiler-backend-index-function-signature-id
  [index : be_state.CompilerBackendProgramIndex]
  [name-id : i64]) : be_state.CompilerBackendMaybeSignature
  (let
    [tables : (& index be_state.CompilerBackendProgramTables)
      (be_state.compiler-backend-program-tables index)]
    [slot : i64
      (backend_i64_i64_map.get-value-or (& tables.functions) name-id -1)]
    (if (>= slot 0)
      (owned_view.compiler-owned-element-view
        (& tables.function-signatures)
        slot)
      (No))))

(define (compiler-backend-index-extern-signature-id
  [index : be_state.CompilerBackendProgramIndex]
  [name-id : i64]) : be_state.CompilerBackendMaybeSignature
  (let
    [tables : (& index be_state.CompilerBackendProgramTables)
      (be_state.compiler-backend-program-tables index)]
    [slot : i64
      (backend_i64_i64_map.get-value-or (& tables.extern-signatures) name-id -1)]
    (if (>= slot 0)
      (owned_view.compiler-owned-element-view
        (& tables.extern-signature-values)
        slot)
      (No))))

(define (compiler-backend-index-function-defines-id?
  [index : be_state.CompilerBackendProgramIndex]
  [name-id : i64]) : bool
  (let
    [tables : (& index be_state.CompilerBackendProgramTables)
      (be_state.compiler-backend-program-tables index)]
    (backend_i64_i64_map.contains? (& tables.functions) name-id)))

(define (compiler-backend-index-extern-references-id?
  [index : be_state.CompilerBackendProgramIndex]
  [name-id : i64]) : bool
  (let
    [tables : (& index be_state.CompilerBackendProgramTables)
      (be_state.compiler-backend-program-tables index)]
    (backend_i64_i64_map.contains? (& tables.extern-references) name-id)))

(define (compiler-backend-index-extern-provided-id?
  [index : be_state.CompilerBackendProgramIndex]
  [name-id : i64]) : bool
  (let
    [tables : (& index be_state.CompilerBackendProgramTables)
      (be_state.compiler-backend-program-tables index)]
    (match (backend_i64_i64_map.get (& tables.extern-signatures) name-id)
      [(LookupFound slot) (array-ref tables.extern-provided slot)]
      [(LookupMissing) false])))

(define (compiler-backend-emit-program-with-spans-for-target-and-entry
  [program : ir.CompilerIrProgram]
  [spans : ir.CompilerSourceSpans]
  [target : be_state.CompilerBackendTarget]
  [emit-entry : bool]) : be_state.ResultCompilerBackend
  (mir_text.emit-program-target-with-mode
    program
    target
    (Scalar)
    spans
    emit-entry))

;; Inline-by-value aggregates are the always-on default lowering, so
;; emitting "in inline-aggregates mode" is just the ordinary target emit. The
;; explicit name is retained for the backend self-tests.
(define (compiler-backend-emit-source-inline-aggregates-for-target
  [src : String]
  [target : be_state.CompilerBackendTarget]) : be_state.ResultCompilerBackend
  (mir_text.emit-source-for-target src target))

(define (compiler-backend-object-payload-owner-ok?
  [payload : String]
  [byte-payload? : bool]) : bool
  (let
    ;; IR payloads use the compiler's raw arena ABI; invalidate that exact
    ;; owner after emission before inspecting the caller-owned records.
    [owner : arena.Arena
      (unsafe
        (arena.from-raw-handle (arena.tl_arena_make_small)))]
    [items : be_state.BackendStringSeq
      (in-arena
        owner
        (let
          [slots : (__tl_dyn-array String) (__tl_make-array String 1)]
          (set! (array-ref slots 0) (string.copy (& payload)))
          (be_state.BackendStringSeq slots 1)))]
    [text
      (if byte-payload?
        (test_support.compiler-backend-bytes-literal-text
          (& (array-ref items.slots 0)))
        (test_support.compiler-backend-string-rodata-text items false))]
    (unsafe
      (arena.tl_arena_destroy (arena.raw-handle owner)))
    (match (source_tests.assemble-for-target (& text) (Linux))
      [(Ok bytes) (string.contains (& bytes) (& payload))]
      [(Err _) false])))

(define (compiler-backend-owned-object-payloads-ok?
  [target : be_state.CompilerBackendTarget]) : bool
  (match (mir_text.emit-source-for-target
    "(unsafe (extern (sink [value : String]) : i64))
(define (main) : i64 (unsafe (sink \"lower-owned-object-payload\")))"
    target)
    [(Ok text)
      (let
        [_next-job (mir_text.emit-source "(define (main) : i64 42)")]
        (match (source_tests.assemble-for-target (& text) target)
          [(Ok bytes) (string.contains (& bytes) "lower-owned-object-payload")]
          [(Err _) false]))]
    [(Err diag)
      (io.panic (cdiag.compiler-diagnostic-message (__tl-box-place diag)))]))

(test
  backend-owned-object-payload-lifetime
  (let
    [mode : i64 0]
    (while (< mode 2)
      (unless
        (and
          (compiler-backend-object-payload-owner-ok?
            "owned-object-payload"
            (= mode 1))
          (compiler-backend-object-payload-owner-ok?
            (final_tests.bytes-from-hex "00617f80ff")
            (= mode 1)))
        (io.panic "object payload retained its retired source arena"))
      (set! mode (+ mode 1))))
  (unless
    (and
      (compiler-backend-object-payload-owner-ok? "" false)
      (compiler-backend-owned-object-payloads-ok? Linux)
      (compiler-backend-owned-object-payloads-ok? Windows))
    (io.panic
      "object payloads must survive lower retirement and a later source job")))

(define (compiler-backend-test-symbol [name : String]) : i64
  (ir.compiler-ir-test-symbol name))

(define (compiler-backend-runtime-helper-source) : String
  "(unsafe (extern (tl_alloc [arg0 : i64]) : i64))
(unsafe (extern (tl_substring [arg0 : i64] [arg1 : i64] [arg2 : i64]) : i64))
(unsafe (extern (tl_string_concat [arg0 : i64] [arg1 : i64] [arg2 : i64] [arg3 : i64]) : i64))
(unsafe (extern (tl_string_concat3 [arg0 : i64] [arg1 : i64] [arg2 : i64] [arg3 : i64] [arg4 : i64] [arg5 : i64]) : i64))
(unsafe (extern (tl_string_concat4 [arg0 : i64] [arg1 : i64] [arg2 : i64] [arg3 : i64] [arg4 : i64] [arg5 : i64] [arg6 : i64] [arg7 : i64]) : i64))
(unsafe (extern (tl_string_concat5 [arg0 : i64] [arg1 : i64] [arg2 : i64] [arg3 : i64] [arg4 : i64] [arg5 : i64] [arg6 : i64] [arg7 : i64] [arg8 : i64] [arg9 : i64]) : i64))
(unsafe (extern (tl_int_to_string [arg0 : i64]) : String))
(define (main) : i64
  (begin
    (unsafe (tl_alloc 8))
    (unsafe (tl_substring 0 0 0))
    (unsafe (tl_string_concat 0 0 0 0))
    (unsafe (tl_string_concat3 0 0 0 0 0 0))
    (unsafe (tl_string_concat4 0 0 0 0 0 0 0 0))
    (unsafe (tl_string_concat5 0 0 0 0 0 0 0 0 0 0))
    (unsafe (tl_int_to_string 1))
    42))")

(define (compiler-backend-no-stdlib-forwarding-labels? [asm : String]) : bool
  (and
    (and
      (asm-lacks? asm "tl_print_err:\n")
      (asm-lacks? asm "tl_print_string:\n")
      (asm-lacks? asm ".L_tl_arg_count:\n")
      (asm-lacks? asm ".L_tl_arg:\n")
      (asm-lacks? asm ".L_tl_read_file:\n")
      (asm-lacks? asm ".L_tl_write_file:\n")
      (asm-lacks? asm ".L_tl_file_exists:\n")
      (asm-lacks? asm ".L_tl_file_open_status:\n"))
    (and
      (asm-lacks? asm ".L_tl_file_close_status:\n")
      (asm-lacks? asm ".L_tl_file_read_chunk_status:\n")
      (asm-lacks? asm ".L_tl_file_write_status:\n")
      (asm-lacks? asm ".L_tl_file_flush_status:\n")
      (asm-lacks? asm ".L_tl_file_read_chunk_bytes:\n")
      (asm-lacks? asm ".L_tl_file_read_chunk_eof:\n")
      (asm-lacks? asm ".L_tl_fs_mkdir_status:\n")
      (asm-lacks? asm ".L_tl_fs_process_id:\n"))
    (and
      (asm-lacks? asm ".L_tl_read_stdin_line:\n")
      (asm-lacks? asm ".L_tl_read_stdin_bytes:\n")
      (asm-lacks? asm ".L_tl_stdin_eof:\n")
      (asm-lacks? asm ".L_tl_flush_stdout:\n")
      (asm-lacks? asm "tl_env_var_exists:\n")
      (asm-lacks? asm "tl_env_var_value:\n")
      (asm-lacks? asm "tl_cpuid_eax:\n")
      (asm-lacks? asm "tl_xgetbv:\n"))
    (and
      (asm-lacks? asm "tl_print_char:\n")
      (asm-lacks? asm ".L_tl_fs_remove_file_status:\n")
      (asm-lacks? asm ".L_tl_fs_remove_dir_status:\n")
      (asm-lacks? asm ".L_tl_fs_rename_status:\n"))))

(define (compiler-backend-runtime-helper-asm-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-runtime-helper-source))
    [(Ok asm)
      (and
        (and
          (asm-has? asm ".globl tl_alloc\n")
          (asm-has? asm "tl_alloc:\n")
          (asm-lacks? asm ".globl tl_oob_abort\n")
          (asm-lacks? asm "tl_oob_abort:\n")
          (asm-has? asm "    call tl_substring\n")
          (asm-has? asm "    call tl_string_concat\n")
          (asm-has? asm "    call tl_string_concat3\n")
          (asm-has? asm "    call tl_string_concat4\n"))
        (and
          (asm-has? asm "    call tl_string_concat5\n")
          (asm-has? asm "    call tl_int_to_string\n")
          (asm-lacks? asm ".globl tl_substring\n")
          (asm-lacks? asm "tl_substring:\n")
          (asm-lacks? asm ".globl tl_string_concat\n")
          (asm-lacks? asm "tl_string_concat:\n")
          (asm-lacks? asm ".globl tl_string_concat5\n")
          (asm-lacks? asm "getrandom:\n" "getcwd:\n"))
        (and
          (asm-lacks? asm ".globl tl_string_eq\n")
          (asm-lacks? asm "tl_string_eq:\n")
          (asm-lacks? asm ".globl tl_string_to_int\n")
          (asm-lacks? asm "tl_string_to_int:\n")
          (asm-lacks? asm ".globl tl_int_to_string\n")
          (asm-lacks? asm "tl_int_to_string:\n")
          (asm-lacks? asm "tl_process_output:\n")
          (asm-lacks? asm "tl_random_system_seed:\n"))
        (and
          (> (compiler-backend-tl-alloc-call-count asm) 0)
          (asm-lacks? asm ".extern tl_alloc\n")
          (asm-lacks? asm ".extern tl_substring\n")
          (asm-lacks? asm ".extern tl_string_concat\n"))
        (and
          (asm-lacks? asm ".extern tl_int_to_string\n")
          (asm-lacks? asm ".L_tl_int_to_string_digit_loop:\n")
          (asm-lacks? asm ".L_tl_int_to_string_copy_loop:\n")
          (asm-lacks? asm ".extern tl_process_output\n"))
        (and
          (asm-lacks? asm "__errno_location:\n")
          (asm-lacks? asm "_errno:\n")
          (asm-lacks? asm "tl_errno:\n")
          (compiler-backend-no-stdlib-forwarding-labels? asm)))]
    [(Err _) false]))

(define (compiler-backend-str-view-helper-source) : String
  "(unsafe
  (extern (tl_str_view [text : (& text str)] [start : i64] [len : i64]) : (& text str)))
(define (view-length [text : (& text str)]) : i64
  (let
    [view : (& text str) (unsafe (tl_str_view text 1 2))]
    (length view)))
(define (main) : i64
  (let
    [text : String \"abcdef\"]
    (view-length (& text))))")

(define (compiler-backend-str-view-runtime-helper-asm-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-str-view-helper-source))
    [(Ok asm)
      (and
        (asm-has? asm "    call tl_str_view\n")
        (asm-lacks?
          asm
          ".globl tl_str_view\n"
          "tl_str_view:\n"
          "    call tl_arena_make_atomic\n"
          "    call tl_arena_set\n"
          ".L_tl_str_view_arena:\n")
        (and
          (asm-lacks? asm ".extern tl_str_view\n")
          (asm-lacks? asm ".globl tl_substring\n")
          (asm-lacks? asm "tl_substring:\n")
          (asm-lacks? asm ".extern tl_substring\n")))]
    [(Err _) false]))

(define (compiler-backend-unused-str-view-extern-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (irt.func
        "function @stdlib/runtime.tl::stdlib.runtime/str-view() -> i64 vars 0 {
         entry:
           return 7
         }")
      (ir.compiler-ir-function-seq-prepend
        (Function
          cbi.compiler-builtin-id-fix-main
          (ir.compiler-ir-param-seq-empty)
          (I64)
          0
          (ir.compiler-ir-blocks
            (ir.CompilerIrBlock.Block
              (ir.compiler-ir-label "entry")
              (ir.compiler-ir-instr-seq1 (Return (Some (I64 42))))))
          Ordinary
          false)
        (ir.compiler-ir-function-seq-empty)))
    (ir.compiler-ir-extern-seq1
      (ir.compiler-ir-extern-default-id
        cbi.compiler-builtin-id-tl-str-view
        "tl_str_view"
        (I64)))
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-unused-str-view-extern-ok?) : bool
  (asm-ok?
    (mir_text.emit-program-linux
      (compiler-backend-unused-str-view-extern-program))
    (has ".globl tl_str_view\n" "tl_str_view:\n")
    (lacks ".extern tl_str_view\n")))

(define (compiler-backend-unused-foreign-link-extern-program) : ir.CompilerIrProgram
  (let
    [name-id : i64 (compiler-backend-test-symbol "fixture.tl::unused-foreign")]
    [link-symbol-id : i64
      (compiler-backend-test-symbol "unused_foreign_symbol")]
    (Program
      (ir.compiler-ir-global-seq-empty)
      (ir.compiler-ir-function-seq-prepend
        (Function
          cbi.compiler-builtin-id-fix-main
          (ir.compiler-ir-param-seq-empty)
          (I64)
          0
          (ir.compiler-ir-blocks
            (ir.CompilerIrBlock.Block
              (ir.compiler-ir-label "entry")
              (ir.compiler-ir-instr-seq1 (Return (Some (I64 42))))))
          Ordinary
          false)
        (ir.compiler-ir-function-seq-empty))
      (ir.compiler-ir-extern-seq1
        (Extern
          name-id
          name-id
          "fixture.tl::unused-foreign"
          (I64)
          (C)
          link-symbol-id
          (ast.ast-extern-link-input-list-new)
          false
          (ir.CompilerIrReturnStorage.None)
          false
          (ir.CompilerIrGlobalStorage.Word)
          false))
      (ir.CompilerIrReturnStorageAuthority.None))))

(define (compiler-backend-unused-foreign-link-extern-ok?) : bool
  (asm-ok?
    (mir_text.emit-program-linux
      (compiler-backend-unused-foreign-link-extern-program))
    (has "main:\n")
    (lacks ".extern unused_foreign_symbol\n")))

(define (compiler-backend-source-referenced-foreign-link-extern-program) : ir.CompilerIrProgram
  (let
    [name-id : i64 (compiler-backend-test-symbol "fixture.tl::foreign")]
    [source-name-id : i64 (compiler-backend-test-symbol "foreign")]
    [link-symbol-id : i64
      (compiler-backend-test-symbol "required_foreign_symbol")]
    [globals : ir.CompilerIrGlobalBuilder
      (ir.compiler-ir-global-builder-with-capacity 1)]
    (ir.compiler-ir-global-builder-push!
      (&mut globals)
      (ir.CompilerIrGlobal.Global
        (compiler-backend-test-symbol "fixture.tl::foreign-value")
        (I64)
        (Const (Function source-name-id))
        (ir.CompilerIrGlobalStorage.Word)))
    (Program
      (ir.compiler-ir-global-builder-to-seq globals)
      (ir.compiler-ir-function-seq-prepend
        (Function
          cbi.compiler-builtin-id-fix-main
          (ir.compiler-ir-param-seq-empty)
          (I64)
          0
          (ir.compiler-ir-blocks
            (ir.CompilerIrBlock.Block
              (ir.compiler-ir-label "entry")
              (ir.compiler-ir-instr-seq1 (Return (Some (I64 42))))))
          Ordinary
          false)
        (ir.compiler-ir-function-seq-empty))
      (ir.compiler-ir-extern-seq1
        (Extern
          name-id
          source-name-id
          "fixture.tl::foreign"
          (I64)
          (C)
          link-symbol-id
          (ast.ast-extern-link-input-list-new)
          false
          (ir.CompilerIrReturnStorage.None)
          false
          (ir.CompilerIrGlobalStorage.Word)
          false))
      (ir.CompilerIrReturnStorageAuthority.None))))

(define (compiler-backend-source-referenced-foreign-link-extern-ok?) : bool
  (asm-ok?
    (mir_text.emit-program-linux
      (compiler-backend-source-referenced-foreign-link-extern-program))
    (has ".extern required_foreign_symbol\n")))

(define (compiler-backend-file-handle-open-close-runtime-ok?) : bool
  (asm-ok?
    (mir_text.emit-source
      "(unsafe (extern (io.file-open-status [arg0 : String] [arg1 : i64]) : i64 (:symbol \"tl_file_open_status\")))
(unsafe (extern (io.file-close-status [arg0 : i64]) : i64 (:symbol \"tl_file_close_status\")))
(define (main) : i64
  (let
    [handle : i64 (unsafe (io.file-open-status \"input.txt\" 0))]
    (+ handle (unsafe (io.file-close-status handle)))))")
    (lacks ".L_tl_file_open_status:\n" ".L_tl_file_close_status:\n")
    (has
      "    call tl_file_open_status\n"
      "    call tl_file_close_status\n"
      ".extern tl_file_open_status\n"
      ".extern tl_file_close_status\n")))

(define (compiler-backend-alloc-runtime-arena-ok?) : bool
  (asm-ok?
    (mir_text.emit-source (compiler-backend-runtime-helper-source))
    ;; The freestanding entry stores the null arena itself, so its arena word
    ;; needs no `.tdata` initial value.
    (has
      ".section .tbss,\"awT\",@nobits\n    .balign 8\n.globl tl_current_arena\ntl_current_arena:\n    .zero 8\n"
      "    .balign 8\n.globl __tl_null_arena\n__tl_null_arena:\n.L_tl_null_arena:\n    .zero 64\n"
      "_tl_start:\n    leaq .L_tl_null_arena(%rip), %rax\n    movq $-1, 24(%rax)\n    movb $17, 48(%rax)\n    movq %rax, 56(%rax)\n"
      "    leaq .L_tl_null_arena(%rip), %rsi\n    movq %rsi, %fs:tl_current_arena@tpoff\n    ret\n"
      "tl_thread_init:\n"
      "tl_arena_make_atomic:\n"
      "    movq %fs:tl_current_arena@tpoff, %r8\n"
      ".L_tl_arena_map_chunk:\n    movq 8(%rdi), %rcx\n    testq %rcx, %rcx\n    jnz .L_tl_arena_map_grow\n    cmpq $0x4000000, %rsi\n    ja .L_tl_arena_map_round\n    movl $0x4000000, %esi\n"
      ".L_tl_arena_map_grow:\n    movl $0x4000000, %eax\n    subq %rdi, %rcx\n    cmpq $0x2000000, %rcx\n    jae .L_tl_arena_map_len\n    leaq (%rcx,%rcx), %rax\n"
      ".L_tl_arena_map_len:\n    cmpq %rax, %rsi\n    cmovbq %rax, %rsi\n    jbe .L_tl_arena_mmap\n.L_tl_arena_map_round:\n    addq $4095, %rsi\n    jc .L_tl_alloc_abort\n    andq $-4096, %rsi\n    jmp .L_tl_arena_mmap\n"
      "    leaq 64(%r11), %rsi\n    addq %rdi, %rsi\n"
      "    popq %rdx\n    movq %fs:tl_current_arena@tpoff, %r8\n    leaq (%rax,%rsi), %rcx\n"
      "    movq %r9, 0(%rax)\n"
      "    movq %r8, 40(%rax)\n"
      "    movq %rax, 56(%r8)\n"
      "    movq %rax, 40(%rax)\n"
      "    movq $1, 48(%rax)\n"
      "    leaq 64(%rax), %rcx\n"
      "    movq %r8, %fs:tl_current_arena@tpoff\n")
    (lacks
      ".section .tdata"
      "    movq %rax, %fs:tl_current_arena@tpoff\n"
      ".L_tl_alloc_size_ready:\n")))

(define (compiler-backend-alloc-runtime-shape-ok?) : bool
  (match (mir_text.emit-source (compiler-backend-runtime-helper-source))
    [(Ok asm)
      (and
        (and
          (asm-has? asm "    addq $7, %rdi\n")
          (asm-has? asm "    andq $-8, %rdi\n")
          (asm-has? asm "    leaq (%rax,%rdi), %rcx\n")
          (asm-has? asm "    movq %rcx, 16(%r9)\n")
          (asm-has? asm "    movl $9, %eax\n")
          (asm-has? asm "    movl $0x22, %r10d\n")
          (asm-has? asm "    jc .L_tl_alloc_abort\n")
          (asm-has? asm "    js .L_tl_alloc_abort\n"))
        (and
          (asm-has? asm "    lock cmpxchgq %rcx, 16(%r9)\n")
          (asm-has? asm "    lock cmpxchgq %r10, 16(%r9)\n")
          (asm-has? asm "    lock cmpxchgq %rsi, 48(%r8)\n")
          (asm-has? asm "    movq %rax, 56(%r8)\n"))
        (asm-has? asm ".L_tl_alloc_abort:\n" "    jmp tl_oom_abort\n"))]
    [(Err _) false]))

(define (compiler-backend-user-helper-name-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (compiler-backend-test-symbol "tl_alloc")
        (ir.compiler-ir-param-seq-empty)
        (I64)
        0
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "entry")
            (ir.compiler-ir-instr-seq1 (Return (Some (I64 7))))))
        Ordinary
        false)
      (ir.compiler-ir-function-seq-prepend
        (Function
          cbi.compiler-builtin-id-fix-main
          (ir.compiler-ir-param-seq-empty)
          (I64)
          1
          (ir.compiler-ir-blocks
            (ir.CompilerIrBlock.Block
              (ir.compiler-ir-label "entry")
              (ir.compiler-ir-instr-seq2
                (ir.ir-call
                  0
                  (compiler-backend-test-symbol "tl_alloc")
                  (Nil)
                  (I64))
                (Return (Some (Var 0))))))
          Ordinary
          false)
        (ir.compiler-ir-function-seq-empty)))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-user-helper-name-ok?) : bool
  (match (mir_text.emit-program-linux
    (compiler-backend-user-helper-name-program))
    [(Ok asm)
      (and
        (or (asm-has? asm ".globl _tl_tl_alloc") (asm-has? asm ".globl _tl_f"))
        (or
          (asm-has? asm "    call _tl_tl_alloc")
          (asm-has? asm "    call _tl_f"))
        (asm-lacks? asm ".L_tl_alloc_msg"))]
    [(Err _) false]))

(define (compiler-backend-runtime-coexist-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (irt.func
        "function @tl_alloc() -> i64 vars 0 {
         entry:
           return 7
         }")
      (ir.compiler-ir-function-seq-prepend
        (Function
          cbi.compiler-builtin-id-fix-main
          (ir.compiler-ir-param-seq-empty)
          (I64)
          2
          (ir.compiler-ir-blocks
            (ir.CompilerIrBlock.Block
              (ir.compiler-ir-label "entry")
              (ir.compiler-ir-instr-seq3
                (ir.ir-call
                  0
                  (compiler-backend-test-symbol "tl_alloc")
                  (Nil)
                  (I64))
                (ir.ir-call
                  1
                  cbi.compiler-builtin-id-tl-substring
                  (ir.compiler-ir-call-args-from-seq
                    (& (ir.compiler-ir-value-seq3 (I64 0) (I64 0) (I64 0))))
                  (I64))
                (Return (Some (Var 0))))))
          Ordinary
          false)
        (ir.compiler-ir-function-seq-empty)))
    (ir.compiler-ir-extern-seq1
      (ir.compiler-ir-extern-default-id
        cbi.compiler-builtin-id-tl-substring
        "tl_substring"
        (I64)))
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-runtime-coexist-ok?) : bool
  (match (mir_text.emit-program-linux
    (compiler-backend-runtime-coexist-program))
    [(Ok asm)
      (and
        (or (asm-has? asm ".globl _tl_tl_alloc") (asm-has? asm ".globl _tl_f"))
        (asm-lacks?
          asm
          ".globl tl_alloc\n"
          ".globl tl_substring\n"
          "tl_substring:\n")
        (or
          (asm-has? asm "    call _tl_tl_alloc")
          (asm-has? asm "    call _tl_f"))
        (asm-has? asm "    call tl_substring\n")
        (asm-lacks? asm ".extern tl_substring\n"))]
    [(Err _) false]))

(define (compiler-backend-module-symbol-program) : ir.CompilerIrProgram
  (Program
    (ir.compiler-ir-global-seq-empty)
    (ir.compiler-ir-function-seq-prepend
      (Function
        (compiler-backend-test-symbol "lib.tl::helper")
        (ir.compiler-ir-param-seq-empty)
        (I64)
        0
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "entry")
            (ir.compiler-ir-instr-seq1 (Return (Some (I64 7))))))
        Ordinary
        false)
      (ir.compiler-ir-function-seq-prepend
        (Function
          cbi.compiler-builtin-id-fix-main
          (ir.compiler-ir-param-seq-empty)
          (I64)
          1
          (ir.compiler-ir-blocks
            (ir.CompilerIrBlock.Block
              (ir.compiler-ir-label "entry")
              (ir.compiler-ir-instr-seq2
                (ir.ir-call
                  0
                  (compiler-backend-test-symbol "lib.tl::helper")
                  (Nil)
                  (I64))
                (Return (Some (Var 0))))))
          Ordinary
          false)
        (ir.compiler-ir-function-seq-empty)))
    (ir.compiler-ir-extern-seq-empty)
    (ir.CompilerIrReturnStorageAuthority.None)))

(define (compiler-backend-module-symbol-ok?) : bool
  (asm-ok?
    (mir_text.emit-program-linux (compiler-backend-module-symbol-program))
    (has ".globl _tl_lib_helper" "    call _tl_lib_helper")
    (lacks "_u2e" "_colon" "_slash")))

(define (compiler-backend-collect-program-collections
  [program : ir.CompilerIrProgram]) : be_state.CompilerBackendProgramCollections
  (match program
    [(Program globals functions _ _authority)
      (test_support.compiler-backend-collect-program-collections
        globals
        functions)]))

(define (compiler-backend-runtime-plan-for
  [functions : ir.CompilerIrFunctionSeq]
  [externs : ir.CompilerIrExternSeq]) : be_state.ResultBackendRuntimePlan
  (test_support.compiler-backend-runtime-plan-for-with-backend-state
    (be_state.compiler-backend-state-new
      (ci.intern-compat-state-capture-active))
    functions
    externs))

;; --- Shared-object code model (#8257) ---------------------------------------
(define (compiler-backend-shared-object-text [text : String]) : String
  (match (be_data.compiler-backend-shared-object-runtime (& text))
    [(Ok rewritten) rewritten]
    [(Err message) (str_cat.str-cat "ERR " message)]))

;; The rewrite of the runtime text refuses an access it has no register for.
(define (compiler-backend-shared-object-text-ok?) : bool
  (and
    (string.eq
      (compiler-backend-shared-object-text
        "    .globl tl_alloc\ntl_alloc:\n    movq %fs:tl_word@tpoff, %rax\n    .string \"movq %fs:tl_word@tpoff, \"\n    ret\n")
      "    .globl tl_alloc\n    .hidden tl_alloc\ntl_alloc:\n    movq tl_word@gottpoff(%rip), %rax\n    movq %fs:(%rax), %rax\n    .string \"movq %fs:tl_word@tpoff, \"\n    ret\n")
    (string.eq
      (compiler-backend-shared-object-text
        "tl_mystery:\n    movq %rdi, %fs:tl_current_arena@tpoff\n")
      "ERR backend: no shared-object scratch register for TLS store `movq %rdi, %fs:tl_current_arena@tpoff` in tl_mystery")
    (string.eq
      (compiler-backend-shared-object-text
        "tl_alloc:\n    movq %rax, %fs:tl_current_arena@tpoff\n")
      "ERR backend: no shared-object scratch register for TLS store `movq %rax, %fs:tl_current_arena@tpoff` in tl_alloc")
    (string.eq
      (compiler-backend-shared-object-text
        "tl_alloc:\n    cmpq $0, %fs:tl_current_arena@tpoff\n")
      "ERR backend: no shared-object form for TLS access `cmpq $0, %fs:tl_current_arena@tpoff` in tl_alloc")))

;; How a finished unit of one function, which makes `access` to the import
;; `ext_value`, and of one read-only table prints for a shared object.
(define (compiler-backend-shared-object-unit-text [access : mir_obj.MirInstr]) : String
  (let
    [state
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (be_state.compiler-backend-state-set-emission-target-policy!
      state
      (be_state.compiler-backend-target-policy-for-code-model
        (be_state.CompilerBackendTarget.Linux)
        true))
    (let
      [sink
        (mir_obj.mir-data-sink-attach!
          state
          (be_state.CompilerBackendTarget.Linux))]
      [b (mir_obj.mir-fn-builder-new)]
      [sid : i64
        (mir_obj.mir-fn-builder-intern-sym!
          (&mut b)
          (if (= (cast access.op : i64) mir_obj.mir-op-sys)
            "tl_word"
            "ext_value"))]
      (when
        (= (cast access.src1 : i64) mir_obj.mir-rip-reg)
        (+= access.imm (shl (+ sid 1) 32)))
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        (cast access.op : i64)
        (cast access.width : i64)
        (cast access.cc : i64)
        (cast access.dst : i64)
        (cast access.src1 : i64)
        (cast access.src2 : i64)
        (cast access.scale : i64)
        (cast access.flags : i64)
        access.imm)
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-ret
        0
        0
        0
        0
        0
        0
        0
        0)
      (mir_obj.mir-fn-builder-commit! sink "user_fn" false false 1 (& b))
      (let
        [start : i64 (mir_obj.mir-data-sink-begin-unit sink)]
        (mir_obj.mir-data-sink-push-extern! sink "ext_value")
        (mir_obj.mir-data-sink-push-global! sink "table")
        (mir_obj.mir-data-sink-push-label! sink "table")
        (mir_obj.mir-data-sink-push-word-symbol! sink "user_fn" 0 8)
        (mir_obj.mir-data-sink-end-unit! sink (& (Rodata)) 0 start))
      (match (backend.compiler-backend-finish-mir-object
        state
        sink
        (Ok (text_buf.empty)))
        [(Ok unit-out)
          (match (mir_print.mir-object-unit-print-asm-buf (& unit-out))
            [(Ok output) (text_buf.render output)]
            [(Err diag)
              (let
                [message : String
                  (cdiag.compiler-diagnostic-message (& (deref diag)))]
                (match (mir_obj.mir-object-unit-assemble (& unit-out) false)
                  [(Err reason)
                    (str_cat.str-cat
                      (if (string.eq reason message)
                        "ERR both "
                        "ERR text ")
                      message)]
                  [(Ok _) (str_cat.str-cat "ERR text only " message)]))])]
        [(Err diag)
          (str_cat.str-cat
            "ERR "
            (cdiag.compiler-diagnostic-message (& (deref diag))))]))))

;; An instruction that has no encoding is an error of the whole unit in text as
;; in an object, never a line that is missing: here a thread-local store of the
;; register that finds the variable, and a load into no register.
(define (compiler-backend-unencodable-unit-ok?) : bool
  (and
    (string.eq
      (compiler-backend-shared-object-unit-text
        (mir_obj.MirInstr
          (cast mir_obj.mir-op-sys : u8)
          (cast 8 : u8)
          (cast 6 : u8)
          (cast mir_obj.mir-no-reg : u8)
          (cast mir_obj.mir-rip-reg : u8)
          (cast 0 : u8)
          (cast 0 : u8)
          (cast 4 : u8)
          0))
      "ERR both mir: unencodable symbol access")
    (string.eq
      (compiler-backend-shared-object-unit-text
        (mir_obj.MirInstr
          (cast mir_obj.mir-op-load : u8)
          (cast 8 : u8)
          (cast 0 : u8)
          (cast mir_obj.mir-no-reg : u8)
          (cast 3 : u8)
          (cast mir_obj.mir-no-reg : u8)
          (cast 0 : u8)
          (cast 0 : u8)
          0))
      (str_cat.str-cat
        "ERR both mir: unencodable instruction opcode "
        (string.int->string mir_obj.mir-op-load)))))

;; An import is reached through the GOT, or refused.
(define (compiler-backend-shared-object-unit-ok?) : bool
  (let
    [access
      (lambda ([op : i64] [width : i64] [src1 : i64] [imm : i64]) : mir_obj.MirInstr
        (mir_obj.MirInstr
          (cast op : u8)
          (cast width : u8)
          (cast 0 : u8)
          (cast 3 : u8)
          (cast src1 : u8)
          (cast mir_obj.mir-no-reg : u8)
          (cast 0 : u8)
          (cast 0 : u8)
          imm))]
    (and
      (asm-has?
        (compiler-backend-shared-object-unit-text
          (access mir_obj.mir-op-lea-sym 8 0 0))
        ".globl user_fn\n.hidden user_fn\n"
        "    movq ext_value@GOTPCREL(%rip), %rbx\n    ret\n"
        ".section .data.rel.ro,\"aw\",@progbits\n"
        ".globl table\n.hidden table\n")
      (asm-has?
        (compiler-backend-shared-object-unit-text
          (access mir_obj.mir-op-load 8 mir_obj.mir-rip-reg 0))
        "    movq ext_value@GOTPCREL(%rip), %rbx\n    movq (%rbx), %rbx\n    ret\n")
      (string.eq
        (compiler-backend-shared-object-unit-text
          (access mir_obj.mir-op-load 4 mir_obj.mir-rip-reg 0))
        "ERR backend: no shared-object form for extern access `movl ext_value(%rip), %ebx` in user_fn")
      (string.eq
        (compiler-backend-shared-object-unit-text
          (access mir_obj.mir-op-load 8 mir_obj.mir-rip-reg 8))
        "ERR backend: no shared-object form for extern access `movq ext_value+8(%rip), %rbx` in user_fn"))))

(define (compiler-backend-shared-object-probe-source) : String
  "(import stdlib.string)

(define label : String (string.int->string 4200))

(define (apply [f : (-> i64 String)] [n : i64]) : String
  (f n))

(define (main) : i64
  (let
    [text : String (apply string.int->string 17)]
    (+ (string.string-length (& text)) (string.string-length (& label)))))")

(define (compiler-backend-shared-object-program-asm
  [target : be_state.CompilerBackendTarget]) : be_state.ResultCompilerBackend
  (match (lower.lower-compiler-source-with-path-mode
    "shared_object_probe.tl"
    (compiler-backend-shared-object-probe-source)
    (backend.compiler-backend-lower-mode-for-target target (Scalar)))
    [(Ok program spans lower-owner)
      (let
        [result : be_state.ResultCompilerBackend
          (let
            [state : be_state.CompilerBackendState
              (be_state.compiler-backend-state-new
                (ci.intern-compat-state-capture-active))]
            (be_state.compiler-backend-state-set-shared-object-code-model!
              state
              true)
            (mir_text.emit-program-with-pools
              state
              (ast.ast-node-pool-context-capture-active)
              program
              target
              (Scalar)
              spans
              true
              false
              (profile_state.compiler-profile-state-new)))]
        (lower.compiler-lower-arena-state-release!
          (lower.compiler-lower-state-arenas lower-owner))
        result)]
    [(Err diag) (Err diag)]))

;; A whole program under the shared-object code model: no entry, its global
;; initializer in `tl_shared_object_init`, every symbol hidden, initial-exec
;; TLS throughout, and relocated constants out of `.rodata`. A target without
;; an ELF object format refuses the request.
(define (compiler-backend-shared-object-program-ok?) : bool
  (and
    (asm-ok?
      (compiler-backend-shared-object-program-asm
        (be_state.CompilerBackendTarget.Linux))
      (has
        "tl_shared_object_init:\n    subq $8, %rsp\n    call "
        "    .globl tl_alloc\n    .hidden tl_alloc\n"
        ".globl main\n.hidden main\n"
        "tl_current_arena@gottpoff(%rip)"
        ".section .data.rel.ro,\"aw\",@progbits\n")
      (lacks "_tl_start" "@tpoff" "jmp *.L"))
    (match (compiler-backend-shared-object-program-asm
      (be_state.CompilerBackendTarget.Windows))
      [(Ok _) false]
      [(Err diag)
        (string.eq
          (cdiag.compiler-diagnostic-message (& (deref diag)))
          "backend: the shared-object code model needs an ELF target; windows-x86_64 has none")])
    (be_state.compiler-backend-target-policy-for-code-model
      (be_state.CompilerBackendTarget.Linux)
      true).shared-object
    (not
      (be_state.compiler-backend-target-policy-new
        (be_state.CompilerBackendTarget.Linux)).shared-object)))

;; Every TLS store that the text of the Linux runtime makes, under the shared-object code
;; model, for one feature set. compiler-backend-shared-object-tls-scratch names
;; each helper's scratch register by hand: each pin below is a store with the
;; instructions that show its register dead there (overwritten, or the helper
;; returns unit). A changed store site breaks a pin or the store count; re-check
;; the scratch table before updating them.
(define (compiler-backend-shared-object-runtime-ok?
  [arena-debug : bool]
  [profile : bool]
  [backtrace : bool]) : bool
  (let
    [features : runtime_common.CompilerBackendRuntimeFeatures
      (runtime_common.CompilerBackendRuntimeFeatures
        true
        true
        true
        arena-debug
        profile
        false
        false
        backtrace
        63)]
    [rewritten : String
      (compiler-backend-shared-object-text
        (be_data.compiler-backend-runtime-functions-for-target
          (be_state.CompilerBackendTarget.Linux)
          features
          false
          false
          false
          false))]
    (and
      (asm-has?
        rewritten
        "    movq tl_current_arena@gottpoff(%rip), %rax\n    movq %r8, %fs:(%rax)\n    movq %rcx, %rax\n"
        "    movq tl_current_arena@gottpoff(%rip), %rax\n    movq %rdi, %fs:(%rax)\n    ret\n.L_tl_arena_set_null:"
        "    leaq .L_tl_global_aggregate_arena(%rip), %rbx\n    movq tl_current_arena@gottpoff(%rip), %r11\n    movq %rbx, %fs:(%r11)\n    call tl_alloc\n"
        "    call tl_alloc\n    movq tl_current_arena@gottpoff(%rip), %r11\n    movq %r13, %fs:(%r11)\n    addq $40, %rsp\n"
        "    movq tl_current_arena@gottpoff(%rip), %rbx\n    movq %r9, %fs:(%rbx)\n    xorq %rbx, %rbx\n")
      (or
        (not profile)
        (asm-has?
          rewritten
          "tl_profile_alloc_reset_peak:\n    movq tl_profile_alloc_live_bytes@gottpoff(%rip), %rax\n    movq %fs:(%rax), %rax\n    movq tl_profile_alloc_peak_bytes@gottpoff(%rip), %r11\n    movq %rax, %fs:(%r11)\n"
          "    movq tl_profile_alloc_live_bytes@gottpoff(%rip), %rax\n    subq %r11, %fs:(%rax)\n"))
      (=
        (test_support.compiler-backend-string-count rewritten ", %fs:(")
        (if profile
          79
          5))
      (asm-lacks? rewritten "@tpoff" "ERR"))))

(test
  backend-shared-object-thread-init-global
  ;; IR text mints a derived ID for this spelling. Use the builtin ID itself
  ;; to exercise a data operand that the call resolver would emit raw.
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [name : i64 cbi.compiler-builtin-id-tl-thread-init]
    [worker : ir.CompilerIrFunction
      (Function
        (ci.intern "worker")
        (ir.compiler-ir-param-seq-empty)
        (I64)
        2
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block
            (ir.compiler-ir-label "entry")
            (ir.compiler-ir-instr-seq3
              (Load 1 (GlobalAddr name) (I64))
              (ir.ir-call
                0
                (irt.ir-text-symbol "observe")
                (ir.compiler-ir-call-args-two (GlobalAddr name) (Var 1))
                (I64))
              (Return (Some (Var 0))))))
        Ordinary
        false)]
    [program : ir.CompilerIrProgram
      (Program
        (compiler-backend-test-global-seq-single
          "tl_thread_init"
          (I64)
          (I64 42))
        (ir.compiler-ir-function-seq1 worker)
        (ir.compiler-ir-extern-seq1
          (irt.ir-text-extern-line
            "extern @observe symbol \"observe\" : (-> (MutPtr i64) i64 i64) abi c"))
        (ir.CompilerIrReturnStorageAuthority.None))]
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (be_state.compiler-backend-state-set-shared-object-code-model! state true)
    (match (compiler-backend-test-emit-program-with-state
      state
      (be_state.CompilerBackendTarget.Linux)
      (& program)
      (& spans)
      false)
      [(Ok asm)
        (test.assert-true
          (and
            (string.contains (& asm) "leaq _tl_tl_thread_init(%rip), %rdi")
            (string.contains (& asm) "movq _tl_tl_thread_init(%rip), %rsi\n")
            (not (string.contains (& asm) " tl_thread_init(%rip)")))
          "the address and read must both use the user data symbol")]
      [(Err diag)
        (io.panic (cdiag.compiler-diagnostic-message (& (deref diag))))])
    (backend.compiler-backend-state-release-final-arenas! state)))

(test
  backend-shared-object-thread-init-static-private-function
  (let
    [program : ir.CompilerIrProgram
      (irt.program
        "global @saved : (Ptr u8) = &@tl_thread_init
extern @tl_thread_init symbol \"tl_thread_init\" : (-> unit) abi c
function @tl_thread_init() -> unit vars 0 {
entry:
  return
}
function @address() -> (Ptr u8) vars 0 {
entry:
  return &@tl_thread_init
}
function @pick(flag=%0 : bool, fallback=%1 : u64) -> u64 vars 3 {
entry:
  %2 = select %0, &@tl_thread_init, %1 lanes 0 : u64
  return %2
}")]
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (be_state.compiler-backend-state-set-shared-object-code-model! state true)
    (match (compiler-backend-test-emit-program-with-state
      state
      (be_state.CompilerBackendTarget.Linux)
      (& program)
      (& spans)
      false)
      [(Ok asm)
        (test.assert-true
          (and
            (string.contains (& asm) ".hidden _tl_tl_thread_init\n")
            (string.contains (& asm) ".quad _tl_tl_thread_init\n")
            (=
              (test_support.compiler-backend-string-count
                (& asm)
                "leaq _tl_tl_thread_init(%rip)")
              2)
            (string.contains (& asm) "cmovne ")
            (not (string.contains (& asm) " tl_thread_init(%rip)"))
            (not (string.contains (& asm) ".quad tl_thread_init\n")))
          "the initializer and typed address resolve to the private function")]
      [(Err diag)
        (io.panic (cdiag.compiler-diagnostic-message (& (deref diag))))])
    (backend.compiler-backend-state-release-final-arenas! state)))

(test
  backend-shared-object-thread-init-static-extern
  (let
    [program : ir.CompilerIrProgram
      (irt.program
        "global @saved : (Ptr u8) = &@initialize
extern @initialize symbol \"tl_thread_init\" : (-> unit) abi c")]
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (be_state.compiler-backend-state-set-shared-object-code-model! state true)
    (match (compiler-backend-test-emit-program-with-state
      state
      (be_state.CompilerBackendTarget.Linux)
      (& program)
      (& spans)
      false)
      [(Ok _)
        (io.panic "admitted shared-object initializer for the raw symbol")]
      [(Err diag)
        (test.assert-true
          (string.eq
            (cdiag.compiler-diagnostic-message (& (deref diag)))
            "backend: raw TypeLisp thread creation is unsupported in the shared-object code model; use host-created threads")
          "a static address of the raw symbol gets the admission diagnostic")])
    (backend.compiler-backend-state-release-final-arenas! state)))

(test
  backend-shared-object-thread-init-select-address
  (let
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
    (for [i (iterator.range 0 2)]
      (let
        [program : ir.CompilerIrProgram
          (irt.program
            (if (= i 0)
              "extern @initialize symbol \"tl_thread_init\" : (-> unit) abi c
function @pick(flag=%0 : bool, fallback=%1 : u64) -> u64 vars 3 {
entry:
  %2 = select %0, &@initialize, %1 lanes 0 : u64
  return %2
}"
              ;; Keep enough values live across a call to spill the address.
              "extern @initialize symbol \"tl_thread_init\" : (-> unit) abi c
extern @use symbol \"use\" : (-> u64 u64 u64 u64 u64 u64 u64 u64 unit) abi c
function @pick(flag=%0 : bool, fallback=%1 : u64) -> u64 vars 14 {
entry:
  %2 = add %1, 2 : u64
  %3 = add %1, 3 : u64
  %4 = add %1, 4 : u64
  %5 = add %1, 5 : u64
  %6 = add %1, 6 : u64
  %7 = add %1, 7 : u64
  %8 = add %1, 8 : u64
  %9 = add %1, 9 : u64
  %10 = mov &@initialize : u64
  %11 = syscall(39)
  %12 = select %0, %10, %1 lanes 0 : u64
  %13 = call use(%2, %3, %4, %5, %6, %7, %8, %9) : unit
  return %12
}"))]
        [state : be_state.CompilerBackendState
          (be_state.compiler-backend-state-new
            (ci.intern-compat-state-capture-active))]
        (be_state.compiler-backend-state-set-scalar-registers-enabled!
          state
          true)
        (be_state.compiler-backend-state-set-shared-object-code-model!
          state
          true)
        (when
          (= i 1)
          (match (& program)
            [(Program _ functions _ _)
              (let
                [plan : regalloc.CompilerRegPlan
                  (reg_tests.compiler-reg-plan-function-scalar
                    (ir.compiler-ir-function-seq-borrow functions 0))]
                (test.assert-true
                  (match (regalloc.compiler-reg-assignment-table-lookup
                    (regalloc.compiler-reg-plan-assignments (& plan))
                    10)
                    [(Some (Remat (GlobalAddr _))) true]
                    [_ false])
                  "the select fixture rematerializes the address"))]))
        (match (compiler-backend-test-emit-program-with-state
          state
          (be_state.CompilerBackendTarget.Linux)
          (& program)
          (& spans)
          false)
          [(Ok _) (io.panic "admitted a scalar select of the raw address")]
          [(Err diag)
            (test.assert-true
              (string.eq
                (cdiag.compiler-diagnostic-message (& (deref diag)))
                "backend: raw TypeLisp thread creation is unsupported in the shared-object code model; use host-created threads")
              "a scalar select of the raw address gets the admission diagnostic")])
        (backend.compiler-backend-state-release-final-arenas! state)))))

;; Functions that read and write through the address of `subject` in every
;; form the backend has: in a register, as an operand under pressure, narrow,
;; float, compared, multiplied, indexed, stored, returned, called.
(define (compiler-backend-local-over-extern-program
  [extern-line : String]
  [define? : bool]) : ir.CompilerIrProgram
  (let
    [text : String
      (str_cat.str-cat
        "global @saved : (Ptr u8) = &@subject\n"
        extern-line
        (if define?
          "function @subject() -> i64 vars 0 {
entry:
  return 7
}
"
          ""))]
    (for [form (iterator.range 0 4)]
      (let
        [ty : String (cond [(= form 2) "f64"] [else "i64"])]
        [op : String (cond [(= form 1) "mul"] [(= form 3) "sub"] [else "add"])]
        (set!
          text
          (str_cat.str-cat
            text
            "function @pressure"
            (string.int->string form)
            "() -> "
            ty
            " vars 39 {\nentry:\n"))
        (for [v (iterator.range 0 20)]
          (set!
            text
            (str_cat.str-cat
              text
              "  %"
              (string.int->string v)
              " = load &@subject : "
              ty
              "\n")))
        (for [v (iterator.range 20 39)]
          (set!
            text
            (str_cat.str-cat
              text
              "  %"
              (string.int->string v)
              " = "
              op
              " %"
              ;; `sub` takes the word first, so it must come into a register.
              (string.int->string
                (cond [(= form 3) (- v 19)] [(= v 20) 0] [else (- v 1)]))
              ", %"
              (string.int->string
                (cond [(!= form 3) (- v 19)] [(= v 20) 0] [else (- v 1)]))
              " : "
              ty
              "\n")))
        (set! text (str_cat.str-cat text "  return %38\n}\n"))))
    (irt.program
      (str_cat.str-cat
        text
        "function @byte() -> u8 vars 1 {
entry:
  %0 = load &@subject : u8
  return %0
}
function @less(x=%0 : i64) -> bool vars 3 {
entry:
  %1 = load &@subject : i64
  %2 = lt %0, %1 : i64
  return %2
}
function @indexed(i=%0 : i64) -> i64 vars 3 {
entry:
  %1 = gep &@subject, %0 : i64
  %2 = load %1 : i64
  return %2
}
function @store-word(x=%0 : i64) -> unit vars 1 {
entry:
  store_ptr &@subject, %0 : i64
  return
}
function @store-float(x=%0 : f64) -> unit vars 1 {
entry:
  store_ptr &@subject, %0 : f64
  return
}
function @store-cell(x=%0 : i64) -> unit vars 1 {
entry:
  store @subject, %0 : i64
  return
}
function @store-float-cell(x=%0 : f64) -> unit vars 1 {
entry:
  store @subject, %0 : f64
  return
}
function @scale(x=%0 : f64) -> f64 vars 3 {
entry:
  %1 = load &@subject : f64
  %2 = mul %0, %1 : f64
  return %2
}
function @address() -> (Ptr u8) vars 0 {
entry:
  return &@subject
}
function @invoke() -> i64 vars 1 {
entry:
  %0 = call subject() : i64
  return %0
}"))))

(test
  backend-local-function-over-extern-of-its-name
  (cbi.compiler-builtin-initialize-for-parse!)
  (for [define? (array true false)]
    ;; A Linux executable, a Linux shared object, a Windows executable; then
    ;; the same with every value in the frame.
    (for [run (iterator.range 0 6)]
      (let
        [mode : i64 (% run 3)]
        [program : ir.CompilerIrProgram
          (compiler-backend-local-over-extern-program
            "extern @subject symbol \"subject_word\" : (-> i64) abi c\n"
            define?)]
        [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
        [state : be_state.CompilerBackendState
          (be_state.compiler-backend-state-new
            (ci.intern-compat-state-capture-active))]
        (be_state.compiler-backend-state-set-scalar-registers-enabled!
          state
          (< run 3))
        (be_state.compiler-backend-state-set-shared-object-code-model!
          state
          (= mode 1))
        (match (compiler-backend-test-emit-program-with-state
          state
          (if (= mode 2)
            (be_state.CompilerBackendTarget.Windows)
            (be_state.CompilerBackendTarget.Linux))
          (& program)
          (& spans)
          false)
          [(Ok asm)
            (if define?
              (test.assert-true
                (and
                  (asm-has?
                    asm
                    "    .quad _tl_subject\n"
                    "    leaq _tl_subject(%rip), "
                    "    movq _tl_subject(%rip), "
                    "    addq _tl_subject(%rip), "
                    "    imulq _tl_subject(%rip), "
                    "    movsd _tl_subject(%rip), "
                    "    movzbl _tl_subject(%rip), "
                    ", _tl_subject(%rip)\n")
                  ;; Only the direct call names the extern, by its own rule.
                  (=
                    (test_support.compiler-backend-string-count
                      asm
                      "subject_word")
                    2)
                  (asm-has?
                    asm
                    ".extern subject_word\n"
                    "    call subject_word\n"))
                "each read, write and address uses the function of the program")
              (test.assert-true
                (and
                  (asm-lacks? asm "_tl_subject")
                  (asm-has? asm "    .quad subject_word\n")
                  (if (= mode 1)
                    (and
                      (asm-has? asm "    movq subject_word@GOTPCREL(%rip), ")
                      (asm-lacks? asm "subject_word(%rip)"))
                    (and
                      (asm-has? asm "    addq subject_word(%rip), ")
                      (asm-lacks? asm "GOTPCREL"))))
                "an import keeps its own symbol, through the GOT in a shared object"))]
          [(Err diag)
            (io.panic (cdiag.compiler-diagnostic-message (& (deref diag))))])
        (backend.compiler-backend-state-release-final-arenas! state)))))

(test
  backend-shared-object-thread-init-load
  (let
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
    (for [mode (iterator.range 0 4)]
      (for [kind (iterator.range 0 3)]
        (let
          [private-count : i64 (bit-and mode 1)]
          [raw? : bool (< mode 2)]
          [private-load? : bool (= private-count 1)]
          [program : ir.CompilerIrProgram
            (irt.program
              (str_cat.str-cat
                (if raw?
                  "extern @subject symbol \"tl_thread_init\" : (-> unit) abi c\n"
                  "extern @subject symbol \"subject_word\" : (-> unit) abi c\n")
                (if (= private-count 1)
                  "function @subject() -> unit vars 0 {
entry:
  return
}
"
                  "")
                (cond
                  [(= kind 0)
                    "function @read() -> u8 vars 1 {
entry:
  %0 = load &@subject : u8
  return %0
}"]
                  [(= kind 1)
                    ;; All word reads are simultaneously live before the summation.
                    "function @read() -> u64 vars 39 {
entry:
  %0 = load &@subject : u64
  %1 = load &@subject : u64
  %2 = load &@subject : u64
  %3 = load &@subject : u64
  %4 = load &@subject : u64
  %5 = load &@subject : u64
  %6 = load &@subject : u64
  %7 = load &@subject : u64
  %8 = load &@subject : u64
  %9 = load &@subject : u64
  %10 = load &@subject : u64
  %11 = load &@subject : u64
  %12 = load &@subject : u64
  %13 = load &@subject : u64
  %14 = load &@subject : u64
  %15 = load &@subject : u64
  %16 = load &@subject : u64
  %17 = load &@subject : u64
  %18 = load &@subject : u64
  %19 = load &@subject : u64
  %20 = add %0, %1 : u64
  %21 = add %20, %2 : u64
  %22 = add %21, %3 : u64
  %23 = add %22, %4 : u64
  %24 = add %23, %5 : u64
  %25 = add %24, %6 : u64
  %26 = add %25, %7 : u64
  %27 = add %26, %8 : u64
  %28 = add %27, %9 : u64
  %29 = add %28, %10 : u64
  %30 = add %29, %11 : u64
  %31 = add %30, %12 : u64
  %32 = add %31, %13 : u64
  %33 = add %32, %14 : u64
  %34 = add %33, %15 : u64
  %35 = add %34, %16 : u64
  %36 = add %35, %17 : u64
  %37 = add %36, %18 : u64
  %38 = add %37, %19 : u64
  return %38
}"]
                  [else
                    "function @read() -> u64 vars 40 {
entry:
  %39 = load &@subject : i64
  return %39
}"])))]
          [state : be_state.CompilerBackendState
            (be_state.compiler-backend-state-new
              (ci.intern-compat-state-capture-active))]
          (be_state.compiler-backend-state-set-scalar-registers-enabled!
            state
            true)
          (be_state.compiler-backend-state-set-shared-object-code-model!
            state
            true)
          (when
            (= kind 1)
            (match (& program)
              [(Program _ functions _ _)
                (let
                  [plan : regalloc.CompilerRegPlan
                    (reg_tests.compiler-reg-plan-function-scalar
                      (ir.compiler-ir-function-seq-borrow
                        functions
                        private-count))]
                  [registers : i64 0]
                  [reloads : i64 0]
                  (for [v (iterator.range 0 20)]
                    (match (regalloc.compiler-reg-assignment-table-lookup
                      (regalloc.compiler-reg-plan-assignments (& plan))
                      v)
                      [(Some (RematLoad name))
                        (when
                          (= name (irt.ir-text-symbol "subject"))
                          (+= reloads 1))]
                      [(Some (Register _)) (+= registers 1)]
                      [_ unit]))
                  (test.assert-true
                    (and (> registers 0) (> reloads 0))
                    "register pressure must rematerialize a load through its original address"))]))
          (match (compiler-backend-test-emit-program-with-state
            state
            (be_state.CompilerBackendTarget.Linux)
            (& program)
            (& spans)
            false)
            [(Ok asm)
              (let
                [operand : String
                  (if private-load?
                    "_tl_subject(%rip)"
                    "subject_word@GOTPCREL(%rip)")]
                (test.assert-true
                  (and
                    (or (not raw?) private-load?)
                    (not (string.contains (& asm) " tl_thread_init(%rip)"))
                    (not (string.contains (& asm) " tl_thread_init@GOTPCREL"))
                    (not
                      (string.contains
                        (& asm)
                        (if private-load?
                          " subject_word@GOTPCREL(%rip)"
                          " _tl_subject(%rip)")))
                    (string.contains (& asm) (& operand))
                    (cond
                      [(= kind 0) (string.contains (& asm) "movzb")]
                      [(and private-load? (= kind 1))
                        (string.contains
                          (& asm)
                          (str_cat.str-cat "addq " operand))]
                      [else
                        (string.contains
                          (& asm)
                          (str_cat.str-cat "movq " operand))]))
                  "byte loads, spilled words and single word loads use their resolved symbol"))]
            [(Err diag)
              (test.assert-true
                (and
                  raw?
                  (not private-load?)
                  (string.eq
                    (cdiag.compiler-diagnostic-message (& (deref diag)))
                    "backend: raw TypeLisp thread creation is unsupported in the shared-object code model; use host-created threads"))
                "a load follows address precedence")])
          (backend.compiler-backend-state-release-final-arenas! state))))))

(test
  backend-shared-object-thread-init-tail-call
  (let
    [program : ir.CompilerIrProgram
      (irt.program
        "extern @initialize symbol \"tl_thread_init\" : (-> unit) abi c
function @worker() -> unit vars 0 {
entry:
  tailcall initialize() : unit
}")]
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (for [i (iterator.range 0 3)]
      (let
        [shared : bool (!= i 1)]
        (be_state.compiler-backend-state-set-shared-object-code-model!
          state
          shared)
        (match (compiler-backend-test-emit-program-with-state
          state
          (be_state.CompilerBackendTarget.Linux)
          (& program)
          (& spans)
          false)
          [(Ok _)
            (when
              shared
              (io.panic
                "admitted shared-object tail call to thread initializer"))]
          [(Err diag)
            (unless
              (and
                shared
                (string.eq
                  (cdiag.compiler-diagnostic-message (& (deref diag)))
                  "backend: raw TypeLisp thread creation is unsupported in the shared-object code model; use host-created threads"))
              (io.panic (cdiag.compiler-diagnostic-message (& (deref diag)))))])))
    (backend.compiler-backend-state-release-final-arenas! state)))

(test
  backend-shared-object-linux-clone-rejected
  (let
    [program : ir.CompilerIrProgram
      (irt.program
        "extern @spawn symbol \"tl_linux_clone\" : (-> i64 i64 i64 i64 i64) abi c
function @worker(flags=%0:i64, stack=%1:i64, control=%2:i64, closure=%3:i64) -> i64 vars 5 {
entry:
  %4 = call spawn(%0, %1, %2, %3) : i64
  return %4
}")]
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (for [i (iterator.range 0 2)]
      (let
        [shared : bool (= i 0)]
        (be_state.compiler-backend-state-set-shared-object-code-model!
          state
          shared)
        (match (compiler-backend-test-emit-program-with-state
          state
          (be_state.CompilerBackendTarget.Linux)
          (& program)
          (& spans)
          false)
          [(Ok _)
            (when
              shared
              (io.panic "admitted shared-object call to Linux clone trampoline"))]
          [(Err diag)
            (unless
              (and
                shared
                (string.eq
                  (cdiag.compiler-diagnostic-message (& (deref diag)))
                  "backend: raw TypeLisp thread creation is unsupported in the shared-object code model; use host-created threads"))
              (io.panic (cdiag.compiler-diagnostic-message (& (deref diag)))))])))
    (backend.compiler-backend-state-release-final-arenas! state)))

(test
  backend-shared-object-code-model
  (unless
    (and
      (compiler-backend-shared-object-text-ok?)
      (compiler-backend-shared-object-unit-ok?)
      (compiler-backend-unencodable-unit-ok?)
      (compiler-backend-shared-object-program-ok?)
      (compiler-backend-shared-object-runtime-ok? false false false)
      (compiler-backend-shared-object-runtime-ok? true false false)
      (compiler-backend-shared-object-runtime-ok? false true false)
      (compiler-backend-shared-object-runtime-ok? false false true)
      (compiler-backend-shared-object-runtime-ok? true true true))
    (io.panic "the shared-object code model rewrote an emission wrongly")))

;; Evidence: -2 absent index, -1 absent entry, 0..3 word masks, 4/5
;; conflicting class/width, 6 one word, 7 rebuilt without a source layout.
;; Earlier native and pointer declarations cannot supply a by-value proof.
(define (compiler-backend-package-layout-admission-ok?
  [target : be_state.CompilerBackendTarget]
  [object : bool]
  [as-result : bool]
  [c-abi : bool]
  [evidence : i64]
  [referenced : bool]) : bool
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [name : i64 (compiler-backend-test-symbol "package_layout_fixture")]
    [nominal : i64 (compiler-backend-test-symbol "PackageLayoutPair")]
    [c-name : i64 (compiler-backend-test-symbol "package_layout_native")]
    [pointer-name : i64 (compiler-backend-test-symbol "package_layout_pointer")]
    [signature : ast.AstType
      (ast.ast-ty-func
        (ast.ast-type-cons
          (&
            (if as-result
              (I64)
              (Struct nominal)))
          (& (ast.ast-type-list-new)))
        (&
          (if as-result
            (Struct nominal)
            (I64))))]
    [externs : ir.CompilerIrExternBuilder
      (ir.compiler-ir-extern-builder-with-capacity 3)]
    [_native : unit
      (ir.compiler-ir-extern-builder-push!
        (&mut externs)
        (Extern
          c-name
          c-name
          "package_layout_native"
          (Struct nominal)
          (C)
          c-name
          (ast.ast-extern-link-input-list-new)
          false
          (ir.CompilerIrReturnStorage.None)
          false
          (ir.CompilerIrGlobalStorage.Word)
          false))]
    [_pointer : unit
      (ir.compiler-ir-extern-builder-push!
        (&mut externs)
        (Extern
          pointer-name
          pointer-name
          "package_layout_pointer"
          (ast.ast-ty-ptr (& (Struct nominal)))
          (TypeLisp)
          pointer-name
          (ast.ast-extern-link-input-list-new)
          false
          (ir.CompilerIrReturnStorage.None)
          false
          (ir.CompilerIrGlobalStorage.Word)
          false))]
    [_value : unit
      (ir.compiler-ir-extern-builder-push!
        (&mut externs)
        (Extern
          name
          name
          "package_layout_fixture"
          signature
          (if c-abi
            (C)
            (TypeLisp))
          name
          (ast.ast-extern-link-input-list-new)
          false
          (ir.CompilerIrReturnStorage.None)
          false
          (ir.CompilerIrGlobalStorage.Word)
          false))]
    [globals : ir.CompilerIrGlobalBuilder
      (ir.compiler-ir-global-builder-with-capacity 1)]
    [_address : unit
      (when
        referenced
        (ir.compiler-ir-global-builder-push!
          (&mut globals)
          (Global
            (compiler-backend-test-symbol "package_layout_address")
            (U64)
            (Const (GlobalAddr name))
            (ir.CompilerIrGlobalStorage.Word))))]
    [program : ir.CompilerIrProgram
      (Program
        (ir.compiler-ir-global-builder-snapshot-seq (& globals))
        (ir.compiler-ir-function-seq-empty)
        (ir.compiler-ir-extern-builder-snapshot-seq (& externs))
        (ir.CompilerIrReturnStorageAuthority.None))]
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [layouts : ir.CompilerIrRepresentationIndex
      (ir.compiler-ir-representation-index-empty)]
    [key : i64 (ast.ast-nominal-name-id-key nominal)]
    (when
      (and (>= evidence 0) (< evidence 7))
      (set!
        layouts
        (if (= evidence 6)
          (ir.compiler-ir-representation-index-merge-one-word layouts key)
          (ir.compiler-ir-representation-index-merge-group
            layouts
            key
            2
            (if (< evidence 4)
              evidence
              0)))))
    (when
      (or (= evidence 4) (= evidence 5))
      (set!
        layouts
        (ir.compiler-ir-representation-index-merge-group
          layouts
          key
          (if (= evidence 4)
            2
            3)
          1)))
    (when
      (= evidence 7)
      (set!
        layouts
        (match (& program)
          [(Program globals functions externs _)
            (ir.compiler-ir-representation-index-build
              (ast.ast-node-pool-reader-type-segment-bases)
              globals
              functions
              externs
              layouts)])))
    (when (>= evidence -1) (set-state-representations! state layouts))
    (let
      [diagnostic : String
        (match (mir_text.emit-program-with-state
          state
          (ast.ast-node-pool-reader-type-segment-bases)
          program
          target
          (Scalar)
          (ir.compiler-source-spans-empty)
          false
          false
          (profile_state.compiler-profile-state-new))
          [(Ok buffer)
            (if object
              (let
                [text (text_buf.render buffer)]
                (match (source_tests.assemble-for-target (& text) target)
                  [(Ok _) ""]
                  [(Err message) message]))
              "")]
          [(Err diag) (cdiag.compiler-diagnostic-message (__tl-box-place diag))])]
      [reject : bool
        (and
          referenced
          (not c-abi)
          (or (< evidence 0) (= evidence 4) (= evidence 5) (= evidence 7)))]
      (backend.compiler-backend-state-release-final-arenas! state)
      (if reject
        (string.contains
          diagnostic
          "missing or conflicting aggregate layout for TypeLisp extern package_layout_fixture")
        (= (string.string-length diagnostic) 0)))))

(test
  backend-package-aggregate-layout-admission
  (for [route (iterator.range 0 8)]
    (for [evidence (iterator.range -2 8)]
      (for [abi (iterator.range 0 2)]
        (test.assert-true
          (compiler-backend-package-layout-admission-ok?
            (if (= (bit-and route 1) 0)
              (Linux)
              (Windows))
            (not (= (bit-and route 2) 0))
            (not (= (bit-and route 4) 0))
            (= abi 1)
            evidence
            true)
          "referenced package extern must have a valid ABI layout")
        (test.assert-true
          (compiler-backend-package-layout-admission-ok?
            (if (= (bit-and route 1) 0)
              (Linux)
              (Windows))
            (not (= (bit-and route 2) 0))
            (not (= (bit-and route 4) 0))
            (= abi 1)
            evidence
            false)
          "unused package extern does not require a layout")))))

(test
  backend-call-conventions
  (regalloc.compiler-reg-clear-call-facts!)
  ;; The shared call-family fixture includes ordinary, closure, C indirect,
  ;; both C store-result forms, private SPMD and both tail-call forms.
  (for [kind (iterator.range 0 8)]
    (test.assert-true
      (=
        (match (regalloc.compiler-reg-call-instr-convention
          (& (reg_tests.compiler-reg-call-family-sample kind)))
          [(Platform) true]
          [(Internal) false])
        (and (>= kind 2) (<= kind 4)))
      "call form selected the wrong calling convention"))
  ;; Exercise production indexing, including distinct logical, source and link
  ;; identities. The source spelling names no callee: a call to that id is a
  ;; call to something else. An eight-argument signature crosses Win64's
  ;; register boundary.
  (for [kind (iterator.range 0 7)]
    (let
      [logical : i64 (ci.intern "convention_logical")]
      [source : i64 (ci.intern "convention_source")]
      [link : i64 (ci.intern "convention_link")]
      [signature : ast.AstType
        (ast.ast-ty-func (compiler-backend-i64-type-list8) (& (I64)))]
      [externs : ir.CompilerIrExternBuilder
        (ir.compiler-ir-extern-builder-with-capacity 1)]
      (ir.compiler-ir-extern-builder-push!
        (&mut externs)
        (Extern
          logical
          (if (>= kind 5)
            logical
            source)
          "convention_logical"
          signature
          (cond
            [(= kind 0) (C)]
            [(= kind 1) (CVarargsOpen)]
            [(= kind 2) (CVarargsTyped (F64))]
            [(or (= kind 3) (= kind 6)) (TypeLisp)]
            [else (C)])
          link
          (ast.ast-extern-link-input-list-new)
          (>= kind 5)
          (ir.CompilerIrReturnStorage.None)
          false
          (ir.CompilerIrGlobalStorage.Word)
          false))
      (let
        [index : be_state.CompilerBackendProgramIndex
          (compiler-backend-program-index-build
            (ast.ast-node-pool-reader-type-segment-bases)
            ;; Rows 4-6 cover function precedence and both export protocols.
            (if (>= kind 4)
              (ir.compiler-ir-function-seq-prepend
                (Function
                  (if (= kind 4)
                    link
                    logical)
                  (irt.params
                    "a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64, g=%6:i64, h=%7:i64")
                  (I64)
                  8
                  (irt.blocks "entry:\nreturn %0")
                  Ordinary
                  false)
                (ir.compiler-ir-function-seq-empty))
              (ir.compiler-ir-function-seq-empty))
            (ir.compiler-ir-extern-builder-snapshot-seq (& externs)))]
        (for [alias (iterator.range 0 3)]
          (let
            [name : i64
              (if (= alias 0)
                logical
                (if (= alias 1)
                  (if (>= kind 5)
                    logical
                    source)
                  link))]
            [platform? : bool
              (or
                (and (< kind 3) (!= alias 1))
                (and (= kind 4) (= alias 0))
                (and (= kind 5) (= alias 2)))]
            [call : ir.CompilerIrInstr
              (ir.ir-call
                0
                name
                (compiler-backend-i64-immediate-call-args8)
                (I64))]
            [tail : ir.CompilerIrInstr
              (TailCall name (compiler-backend-i64-immediate-call-args8) (I64))]
            (test.assert-true
              (and
                (=
                  (match (regalloc.compiler-reg-call-instr-convention (& call))
                    [(Platform) true]
                    [(Internal) false])
                  platform?)
                (=
                  (match (regalloc.compiler-reg-call-instr-convention (& tail))
                    [(Platform) true]
                    [(Internal) false])
                  platform?))
              "call convention ignored function precedence")))
        (backend.compiler-backend-state-release-final-arenas!
          index.backend-state))))
  ;; A function with a private by-value copy has the Internal convention.
  (let
    [name : i64 (ci.intern "convention_private")]
    [functions : ir.CompilerIrFunctionSeq
      (ir.compiler-ir-function-seq-prepend
        (Function
          name
          (ir.compiler-ir-param-seq-prepend
            (ir.CompilerIrParam.Param
              "value"
              (Struct
                (ir.compiler-ir-symbol "__tl_internal_abi_mem_s24__convention"))
              0)
            (ir.compiler-ir-param-seq-empty))
          (I64)
          1
          (irt.blocks "entry:\nreturn 0")
          Ordinary
          false)
        (ir.compiler-ir-function-seq-empty))]
    [index : be_state.CompilerBackendProgramIndex
      (compiler-backend-program-index-build
        (ast.ast-node-pool-reader-type-segment-bases)
        functions
        (ir.compiler-ir-extern-seq-empty))]
    (test.assert-true
      (match (regalloc.compiler-reg-direct-call-convention name)
        [(Internal) true]
        [(Platform) false])
      "private by-value copy selected the platform convention")
    (backend.compiler-backend-state-release-final-arenas! index.backend-state))
  (regalloc.compiler-reg-clear-call-facts!))

(test
  backend-call-convention-facts-parity
  (for [target (iterator.range 0 2)]
    (let
      [abi : cabi.CompilerRegTargetAbi
        (if (= target 0)
          (Linux)
          (Windows))]
      (test.assert-owned-string-eq
        (cabi.compiler-abi-internal-link-symbol abi "entry$typelisp")
        (if (= target 0)
          "entry"
          "entry$typelisp")
        "package C-export body identity must follow the physical ABI")
      (for [kind (iterator.range 0 4)]
        (let
          [symbol : String
            (cond
              [(= kind 0) ""]
              [(= kind 1) "$typelisp"]
              [(= kind 2) "entry"]
              [else "entry$typelisp_more"])]
          (test.assert-owned-string-eq
            (cabi.compiler-abi-internal-link-symbol
              abi
              (string.copy (& symbol)))
            (string.copy (& symbol))
            "ordinary and malformed body identities must remain unchanged")))))
  ;; System V retains identical physical facts at both boundaries.
  (for [target (iterator.range 0 1)]
    (let
      [abi : cabi.CompilerRegTargetAbi
        (if (= target 0)
          (Linux)
          (Windows))]
      (test.assert-true
        (and
          (=
            (cabi.compiler-abi-gp-arg-register-count abi (Internal))
            (cabi.compiler-abi-gp-arg-register-count abi (Platform)))
          (=
            (cabi.compiler-abi-float-arg-register-count abi (Internal))
            (cabi.compiler-abi-float-arg-register-count abi (Platform)))
          (=
            (cabi.compiler-abi-arg-banks-independent? abi (Internal))
            (cabi.compiler-abi-arg-banks-independent? abi (Platform)))
          (=
            (cabi.compiler-abi-outgoing-shadow-space abi (Internal))
            (cabi.compiler-abi-outgoing-shadow-space abi (Platform)))
          (=
            (cabi.compiler-abi-aggregate-eightbyte-classes? abi (Internal))
            (cabi.compiler-abi-aggregate-eightbyte-classes? abi (Platform)))
          (=
            (cabi.compiler-abi-varargs-vector-count-in-al? abi (Internal))
            (cabi.compiler-abi-varargs-vector-count-in-al? abi (Platform)))
          (=
            (cabi.compiler-abi-caller-saved-gp-register-count abi (Internal))
            (cabi.compiler-abi-caller-saved-gp-register-count abi (Platform)))
          (=
            (cabi.compiler-abi-callee-saved-gp-register-count abi (Internal))
            (cabi.compiler-abi-callee-saved-gp-register-count abi (Platform)))
          (=
            (cabi.compiler-abi-caller-saved-xmm-register-count abi (Internal))
            (cabi.compiler-abi-caller-saved-xmm-register-count abi (Platform)))
          (=
            (cabi.compiler-abi-callee-saved-xmm-register-count abi (Internal))
            (cabi.compiler-abi-callee-saved-xmm-register-count abi (Platform))))
        "internal and platform ABI counts or policies differ")
      ;; Include negative, boundary and past-the-end register indices.
      (for [index (iterator.range -1 50)]
        (test.assert-true
          (and
            (=
              (cabi.compiler-abi-gp-arg-register-id abi (Internal) index)
              (cabi.compiler-abi-gp-arg-register-id abi (Platform) index))
            (=
              (cabi.compiler-abi-float-arg-register-id abi (Internal) index)
              (cabi.compiler-abi-float-arg-register-id abi (Platform) index))
            (=
              (cabi_tests.compiler-abi-caller-saved-gp-register?
                abi
                (Internal)
                index)
              (cabi_tests.compiler-abi-caller-saved-gp-register?
                abi
                (Platform)
                index))
            (=
              (cabi_tests.compiler-abi-caller-saved-gp-register-id
                abi
                (Internal)
                index)
              (cabi_tests.compiler-abi-caller-saved-gp-register-id
                abi
                (Platform)
                index))
            (=
              (cabi.compiler-abi-callee-saved-gp-register-id
                abi
                (Internal)
                index)
              (cabi.compiler-abi-callee-saved-gp-register-id
                abi
                (Platform)
                index))
            (=
              (cabi.compiler-abi-caller-saved-xmm-register-id
                abi
                (Internal)
                index)
              (cabi.compiler-abi-caller-saved-xmm-register-id
                abi
                (Platform)
                index))
            (=
              (cabi.compiler-abi-callee-saved-xmm-register-id
                abi
                (Internal)
                index)
              (cabi.compiler-abi-callee-saved-xmm-register-id
                abi
                (Platform)
                index)))
          "internal and platform register facts differ"))
      (for [ints (iterator.range 0 10)]
        (for [floats (iterator.range 0 10)]
          (for [position (iterator.range 0 10)]
            (for [bank (iterator.range 0 2)]
              (test.assert-true
                (=
                  (cabi.compiler-abi-stack-call-arg-for-banks?
                    abi
                    (Internal)
                    (= bank 1)
                    ints
                    floats
                    position)
                  (cabi.compiler-abi-stack-call-arg-for-banks?
                    abi
                    (Platform)
                    (= bank 1)
                    ints
                    floats
                    position))
                "internal and platform stack placement differs"))))))))

(test
  backend-windows-internal-convention
  (for [entry (iterator.range 0 2)]
    (let
      [internal? : bool (= entry 0)]
      [convention : cabi.CompilerCallConvention
        (if internal?
          (Internal)
          (Platform))]
      [slots : i64
        (if internal?
          6
          4)]
      [volatile : i64
        (if internal?
          9
          7)]
      [preserved : i64
        (if internal?
          5
          7)]
      (test.assert-true
        (and
          (=
            (cabi.compiler-abi-gp-arg-register-count (Windows) convention)
            slots)
          (=
            (cabi.compiler-abi-float-arg-register-count (Windows) convention)
            slots)
          (=
            (cabi.compiler-abi-caller-saved-gp-register-count
              (Windows)
              convention)
            volatile)
          (=
            (cabi.compiler-abi-callee-saved-gp-register-count
              (Windows)
              convention)
            preserved)
          (=
            (cabi.compiler-abi-outgoing-shadow-space (Windows) convention)
            (if internal?
              0
              32))
          (not (cabi.compiler-abi-arg-banks-independent? (Windows) convention))
          (not
            (cabi.compiler-abi-aggregate-eightbyte-classes?
              (Windows)
              convention))
          (not
            (cabi.compiler-abi-varargs-vector-count-in-al? (Windows) convention))
          (=
            (cabi.compiler-abi-caller-saved-xmm-register-count
              (Windows)
              convention)
            6)
          (=
            (cabi.compiler-abi-callee-saved-xmm-register-count
              (Windows)
              convention)
            10))
        "Windows Internal or Platform contract changed")
      (for [index (iterator.range -1 50)]
        (let
          [expected-gp : i64
            (cond
              [(= index 0) cabi.compiler-reg-id-rcx]
              [(= index 1) cabi.compiler-reg-id-rdx]
              [(= index 2) cabi.compiler-reg-id-r8]
              [(= index 3) cabi.compiler-reg-id-r9]
              [(and internal? (= index 4)) cabi.compiler-reg-id-rsi]
              [(and internal? (= index 5)) cabi.compiler-reg-id-rdi]
              [else cabi.compiler-reg-id-invalid])]
          [expected-float : i64
            (if (and (>= index 0) (< index slots))
              (cabi.compiler-abi-xmm-register-id index)
              cabi.compiler-reg-id-invalid)]
          (test.assert-true
            (and
              (=
                (cabi.compiler-abi-gp-arg-register-id
                  (Windows)
                  convention
                  index)
                expected-gp)
              (=
                (cabi.compiler-abi-float-arg-register-id
                  (Windows)
                  convention
                  index)
                expected-float)
              (=
                (cabi.compiler-abi-caller-saved-xmm-register-id
                  (Windows)
                  convention
                  index)
                (if (and (>= index 0) (< index 6))
                  (cabi.compiler-abi-xmm-register-id index)
                  cabi.compiler-reg-id-invalid))
              (=
                (cabi.compiler-abi-callee-saved-xmm-register-id
                  (Windows)
                  convention
                  index)
                (if (and (>= index 0) (< index 10))
                  (cabi.compiler-abi-xmm-register-id (+ index 6))
                  cabi.compiler-reg-id-invalid)))
            "Windows argument or XMM preservation boundary changed"))
        (let
          [reg : i64
            (cabi.compiler-abi-callee-saved-gp-register-id
              (Windows)
              convention
              index)]
          (test.assert-true
            (if (and (>= index 0) (< index preserved))
              (and
                (not (= reg cabi.compiler-reg-id-invalid))
                (not
                  (cabi_tests.compiler-abi-caller-saved-gp-register?
                    (Windows)
                    convention
                    reg)))
              (= reg cabi.compiler-reg-id-invalid))
            "Windows GP preserved and volatile sets overlap or exceed their bounds"))
        (let
          [reg : i64
            (cabi_tests.compiler-abi-caller-saved-gp-register-id
              (Windows)
              convention
              index)]
          (test.assert-true
            (if (and (>= index 0) (< index volatile))
              (and
                (not (= reg cabi.compiler-reg-id-invalid))
                (cabi_tests.compiler-abi-caller-saved-gp-register?
                  (Windows)
                  convention
                  reg))
              (= reg cabi.compiler-reg-id-invalid))
            "Windows GP volatile set exceeds its bounds")))
      (for [reg
        (iterator.range cabi.compiler-reg-id-rsi (+ cabi.compiler-reg-id-rdi 1))]
        (test.assert-true
          (=
            (cabi_tests.compiler-abi-caller-saved-gp-register?
              (Windows)
              convention
              reg)
            internal?)
          "RSI/RDI preservation crossed the C boundary"))
      (for [ints (iterator.range 0 10)]
        (for [floats (iterator.range 0 10)]
          (for [position (iterator.range -1 10)]
            (for [bank (iterator.range 0 2)]
              (test.assert-true
                (=
                  (cabi.compiler-abi-stack-call-arg-for-banks?
                    (Windows)
                    convention
                    (= bank 1)
                    ints
                    floats
                    position)
                  (>= position slots))
                "Windows arguments do not share the declared positional slots")))))))
  (let
    [pool : regalloc.CompilerRegIdSeq
      (regalloc.compiler-reg-greedy-integer-pool-for-abi (Windows))]
    [volatile : i64
      (regalloc.compiler-reg-greedy-caller-saved-count-for-abi (Windows))]
    (test.assert-i64-eq volatile 9 "Windows Internal allocator boundary")
    (for [index (iterator.range 0 (regalloc.compiler-reg-id-seq-count pool))]
      (test.assert-true
        (=
          (cabi_tests.compiler-abi-caller-saved-gp-register?
            (Windows)
            (Internal)
            (regalloc.compiler-reg-id-seq-ref pool index))
          (< index volatile))
        "Windows allocator pool does not match its volatile prefix"))))

(test
  backend-call-convention-caller-saved-membership
  (for [target (iterator.range 0 2)]
    (let
      [abi : cabi.CompilerRegTargetAbi
        (if (= target 0)
          (Linux)
          (Windows))]
      (for [boundary (iterator.range 0 2)]
        (let
          [convention : cabi.CompilerCallConvention
            (if (= boundary 0)
              (Internal)
              (Platform))]
          ;; Include every register family, gaps, and invalid GP ids.
          (for [reg (iterator.range -2 106)]
            (let
              [listed : bool false]
              (for [index
                (iterator.range
                  0
                  (cabi.compiler-abi-caller-saved-gp-register-count
                    abi
                    convention))]
                (when
                  (=
                    reg
                    (cabi_tests.compiler-abi-caller-saved-gp-register-id
                      abi
                      convention
                      index))
                  (set! listed true)))
              (test.assert-true
                (=
                  (cabi_tests.compiler-abi-caller-saved-gp-register?
                    abi
                    convention
                    reg)
                  listed)
                "caller-saved membership and ABI enumeration disagree"))))))))

;; Six-argument calls of each kind for `backend-call-convention-emission-sites`.
;; Runtime helper and TLS rows use their builtin ids with a synthetic arity:
;; only a fifth and sixth argument separate the two conventions' placement.
(define (compiler-backend-convention-site-extern
  [name : String]
  [params : (& params str)]
  [abi : ast.AstExternAbi]) : ir.CompilerIrExtern
  (let
    [id : i64 (compiler-backend-test-symbol (string.copy name))]
    (Extern
      id
      id
      name
      (ast.ast-ty-func (compiler-backend-type-list-of params) (& (I64)))
      abi
      id
      (ast.ast-extern-link-input-list-new)
      false
      (ir.CompilerIrReturnStorage.None)
      false
      (ir.CompilerIrGlobalStorage.Word)
      false)))

(define (compiler-backend-convention-site-builtin-call
  [symbol : String]
  [callee : i64]
  [args : i64]
  [ty : ast.AstType]) : ir.CompilerIrFunction
  (let
    [values : ir.CompilerIrValueSeq (ir.compiler-ir-value-seq-empty)]
    (for [value (iterator.range 0 (- args 1))]
      (set!
        values
        (ir.compiler-ir-value-seq-prepend (& (I64 (- 15 value))) (& values))))
    (Function
      (compiler-backend-test-symbol symbol)
      (irt.params "x=%0:i64")
      (I64)
      2
      (ir.compiler-ir-blocks
        (ir.CompilerIrBlock.Block
          (ir.compiler-ir-label "entry")
          (compiler-backend-test-instr-seq-prepend
            (ir.ir-call
              1
              callee
              (ir.compiler-ir-call-args-from-seq
                (& (ir.compiler-ir-value-seq-prepend (& (Var 0)) (& values))))
              ty)
            (ir.compiler-ir-instr-seq1 (Return (Some (I64 0)))))))
      Ordinary
      false)))

(define (compiler-backend-convention-site-program) : ir.CompilerIrProgram
  (let
    [externs : ir.CompilerIrExternBuilder
      (ir.compiler-ir-extern-builder-with-capacity 2)]
    [functions : ir.CompilerIrFunctionSeq
      (ir.compiler-ir-function-seq-prepend
        (compiler-backend-convention-site-builtin-call
          "conv_rt"
          cbi.compiler-builtin-id-tl-arena-make
          6
          (I64))
        (ir.compiler-ir-function-seq-prepend
          (compiler-backend-convention-site-builtin-call
            "conv_tls"
            cbi.compiler-builtin-id-tl-tls-current-arena-store
            1
            (Unit))
          (ir.compiler-ir-function-seq-empty)))]
    [texts : (__tl_dyn-array String)
      (__tl_make-array
        "function @conv_tl_six(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64) -> i64 vars 6 {
         entry:
           return %5
         }"
        "function @conv_tl(x=%0:i64) -> i64 vars 2 {
         entry:
           %1 = call conv_tl_six(%0, 11, 12, 13, 14, 15) : i64
           return %1
         }"
        "function @conv_c(x=%0:i64) -> i64 vars 2 {
         entry:
           %1 = call conv_c_six(%0, 11, 12, 13, 14, 15) : i64
           return %1
         }"
        "function @conv_cfp(fp=%0:i64, x=%1:i64) -> i64 vars 3 {
         entry:
           %2 = call_c* %0(%1, 11, 12, 13, 14, 15) : (-> i64 i64 i64 i64 i64 i64 i64)
           return %2
         }"
        "function @conv_va(x=%0:i64) -> i64 vars 2 {
         entry:
           %1 = call conv_c_va(%0, 11, 12, 13, 14, 15) : i64
           return %1
         }"
        "function @conv_sink(a=%0:i64, b=%1:i64) -> i64 vars 2 {
         entry:
           return %0
         }")]
    (ir.compiler-ir-extern-builder-push!
      (&mut externs)
      (compiler-backend-convention-site-extern "conv_c_six" "iiiiii" (C)))
    (ir.compiler-ir-extern-builder-push!
      (&mut externs)
      (compiler-backend-convention-site-extern "conv_c_va" "i" (CVarargsOpen)))
    (for [text (& texts)]
      (set!
        functions
        (ir.compiler-ir-function-seq-prepend
          (irt.func (string.copy text))
          functions)))
    ;; Both function values get closure entry adapters: one forwards to C and
    ;; one to TypeLisp.
    (Program
      (ir.compiler-ir-global-seq-empty)
      (ir.compiler-ir-function-seq-prepend
        (Function
          cbi.compiler-builtin-id-fix-main
          (ir.compiler-ir-param-seq-empty)
          (I64)
          1
          (irt.blocks
            "entry:
               %0 = call conv_sink(fn@conv_c_six, fn@conv_tl_six) : i64
               return %0")
          Ordinary
          false)
        functions)
      (ir.compiler-ir-extern-builder-snapshot-seq (& externs))
      (ir.CompilerIrReturnStorageAuthority.None))))

;; The text from `label` through the end of its function's first `ret`, or of
;; the tail `jmp` that ends a frameless closure entry adapter.
(define (compiler-backend-convention-site-body
  [asm : (& asm str)]
  [label : (& label str)]) : String
  (let
    [start : i64
      (backend.compiler-backend-string-find-from
        asm
        (str_cat.str-cat label ":\n")
        0)]
    [ret : i64
      (if (< start 0)
        -1
        (backend.compiler-backend-string-find-from asm "    ret\n" start))]
    [jump : i64
      (if (and
        (>= start 0)
        (string.is-string-prefix-at label ".L_tl_fn_entry_" 0))
        (backend.compiler-backend-string-find-from asm "    jmp " start)
        -1)]
    [end : i64
      (if (and (>= jump 0) (or (< ret 0) (< jump ret)))
        jump
        ret)]
    (if (< end 0)
      ""
      (string.substring asm start (- end start)))))

;; With Windows Internal registers, a Platform call passes its
;; fifth and sixth arguments at 32/40(%rsp) and an Internal call passes them in
;; RSI/RDI. Adapters forward register values; the other rows pass 14 and 15.
(define (compiler-backend-convention-site-ok?
  [asm : (& asm str)]
  [label : (& label str)]
  [platform? : bool]) : bool
  (let
    [body : String (compiler-backend-convention-site-body asm label)]
    [adapter? : bool (string.is-string-prefix-at label ".L_tl_fn_entry_" 0)]
    (and
      (> (string.string-length body) 0)
      (if adapter?
        (if platform?
          (asm-has? body ", 32(%rsp)\n" ", 40(%rsp)\n")
          (and
            (asm-has? body ", %rsi\n" ", %rdi\n")
            (asm-lacks? body ", 32(%rsp)\n" ", 40(%rsp)\n")))
        (if platform?
          (and
            (asm-has? body "$14, 32(%rsp)\n" "$15, 40(%rsp)\n")
            (asm-lacks? body "$14, %esi\n" "$15, %edi\n"))
          (and
            (asm-has? body "$14, %esi\n" "$15, %edi\n")
            (asm-lacks? body "$14, 32(%rsp)\n" "$15, 40(%rsp)\n")))))))

(test
  backend-call-convention-emission-sites
  (cbi.compiler-builtin-initialize-for-parse!)
  ;; Program indexing makes backend-emitted runtime helpers Platform without an
  ;; extern alias; stdlib TypeLisp helpers stay Internal.
  (let
    [index : be_state.CompilerBackendProgramIndex
      (compiler-backend-program-index-build
        (ast.ast-node-pool-reader-type-segment-bases)
        (ir.compiler-ir-function-seq-empty)
        (ir.compiler-ir-extern-seq-empty))]
    (for [kind (iterator.range 0 5)]
      (test.assert-true
        (=
          (match (regalloc.compiler-reg-direct-call-convention
            (cond
              [(= kind 0) cbi.compiler-builtin-id-tl-arena-make]
              [(= kind 1) cbi.compiler-builtin-id-tl-arena-destroy]
              [(= kind 2) cbi.compiler-builtin-id-tl-profile-alloc-total]
              [(= kind 3) cbi.compiler-builtin-id-tl-mem-copy8-fwd]
              [else cbi.compiler-builtin-id-tl-string-concat]))
            [(Platform) true]
            [(Internal) false])
          (< kind 4))
        "runtime helper selected the wrong calling convention"))
    (backend.compiler-backend-state-release-final-arenas! index.backend-state))
  (let
    [emitted : be_state.ResultCompilerBackend
      (mir_text.emit-program-for-target
        (compiler-backend-convention-site-program)
        (be_state.CompilerBackendTarget.Windows))]
    (match emitted
      [(Ok asm)
        ;; The TLS intrinsic is a store, not a call, so it has no convention.
        (let
          [tls (compiler-backend-asm-function-body (& asm) "_tl_conv_tls")]
          (test.assert-true
            (and (asm-has? tls ", %gs:0x28\n") (asm-lacks? tls "call "))
            "the TLS intrinsic stores its one argument in line"))
        (for [kind (iterator.range 0 7)]
          (let
            [label : String
              (cond
                [(= kind 0) "_tl_conv_tl"]
                [(= kind 1) "_tl_conv_c"]
                [(= kind 2) "_tl_conv_cfp"]
                [(= kind 3) ".L_tl_fn_entry_conv_c_six"]
                [(= kind 4) ".L_tl_fn_entry_conv_tl_six"]
                [(= kind 5) "_tl_conv_rt"]
                [else "_tl_conv_va"])]
            [platform? : bool (not (or (= kind 0) (= kind 4)))]
            (test.assert-true
              (compiler-backend-convention-site-ok? (& asm) (& label) platform?)
              (str_cat.str-cat
                label
                " marshals its call with the wrong convention"
                ""))))]
      [(Err _)
        (test.assert-true false "convention emission-site program failed")])))

(define (compiler-backend-literal-pool-case
  [values : (__tl_dyn-array String)]
  [maximum-bytes : i64]) : bool
  (let
    [owner : arena.Arena
      (unsafe
        (arena.from-raw-handle (arena.tl_arena_make_small)))]
    [items : be_state.BackendStringSeq
      (in-arena
        owner
        (let
          [slots : (__tl_dyn-array String)
            (__tl_make-array String (array-length values))]
          (for [i (iterator.range 0 (array-length values))]
            (set! (array-ref slots i) (string.copy (& (array-ref values i)))))
          (be_state.BackendStringSeq slots (array-length values))))]
    [records (be_data.compiler-backend-literal-records items 0 true)]
    [_released : unit
      (unsafe
        (arena.tl_arena_destroy (arena.raw-handle owner)))]
    [out : byte_buf_core.ByteBufBuilder
      (byte_buf_core.byte-buf-builder-with-capacity maximum-bytes)]
    [size : i64
      (compiler-object-layout-render-data-records! (&mut out) (& records) 0)]
    (when (or (> size maximum-bytes) (not (= size out.len))) (return false))
    (for [i (iterator.range 0 (array-length values))]
      (let
        [value : (& values str) (& (array-ref values i))]
        [length : i64 (string.string-length value)]
        [data : String (be_facts.compiler-backend-string-data-label value)]
        [offset : i64
          (compiler-object-layout-data-label-offset-from (& records) (& data) 0)]
        (when (or (< offset 0) (> (+ offset length) size)) (return false))
        (for [j (iterator.range 0 length)]
          (unless
            (=
              (array-ref out.slots (+ offset j))
              (cast (string.string-ref value j) : u8))
            (return false)))))
    true))

(define (compiler-object-layout-data-label-offset-from
  [records : (& records cobj.CompilerObjectDataRecordList)]
  [label : (& str)]
  [offset : i64]) : i64
  (let
    [count : i64 records.len]
    [index : i64 0]
    [cur-offset : i64 offset]
    [result : i64 -1]
    [done : bool false]
    (while (and (not done) (< index count))
      (let
        [record : (& records cobj.CompilerObjectDataRecord)
          (cobj.compiler-object-data-record-list-ref records index)]
        (match record
          [(Label found)
            (if (string.eq found label)
              (begin
                (set! result cur-offset)
                (set! done true))
              (+= index 1))]
          [_
            (set!
              cur-offset
              (compiler-object-data-record-end-offset record cur-offset))
            (+= index 1)])))
    result))

(define (compiler-object-layout-render-data-record!
  [out : (&mut out byte_buf_core.ByteBufBuilder)]
  [record : (& record cobj.CompilerObjectDataRecord)]
  [offset : i64]) : i64
  (match record
    [(Label _) offset]
    [(Align align)
      (let
        [aligned : i64
          (layout.compiler-object-layout-align-offset offset align)]
        (layout.compiler-object-layout-push-zeroes! out (- aligned offset))
        aligned)]
    [(Bytes bytes)
      (layout.compiler-object-layout-push-string-bytes! out bytes)
      (+ offset (layout.compiler-object-layout-string-length bytes))]
    [(String text)
      (layout.compiler-object-layout-push-string-bytes! out text)
      (layout.compiler-object-layout-push-u8! out 0)
      (compiler-object-data-record-end-offset record offset)]
    [(F64 bits)
      (layout.compiler-object-layout-push-u64! out (cast bits : i64))
      (+ offset 8)]
    [(F32 bits)
      (layout.compiler-object-layout-push-u32! out (cast bits : i64))
      (+ offset 4)]
    [(I64 value)
      (layout.compiler-object-layout-push-u64! out value)
      (+ offset 8)]
    [(Zero count)
      (layout.compiler-object-layout-push-zeroes! out count)
      (+ offset count)]
    [(SymbolAddress _)
      (layout.compiler-object-layout-push-u64! out 0)
      (+ offset 8)]
    [(SymbolRva32 _)
      (layout.compiler-object-layout-push-u32! out 0)
      (+ offset 4)]))

(define (compiler-object-layout-render-data-records!
  [out : (&mut out byte_buf_core.ByteBufBuilder)]
  [records : (& cobj.CompilerObjectDataRecordList)]
  [offset : i64]) : i64
  (let
    [count : i64 records.len]
    [cur-offset : i64 offset]
    (for [index (iterator.range 0 count)]
      (set!
        cur-offset
        (compiler-object-layout-render-data-record!
          out
          (cobj.compiler-object-data-record-list-ref records index)
          cur-offset)))
    cur-offset))

(define (compiler-backend-literal-pool-nul) : String
  (let
    [out : byte_buf_core.ByteBufBuilder
      (byte_buf_core.byte-buf-builder-with-capacity 3)]
    (byte_buf_core.byte-buf-builder-push (&mut out) 97)
    (byte_buf_core.byte-buf-builder-push (&mut out) 0)
    (byte_buf_core.byte-buf-builder-push (&mut out) 98)
    (byte_buf_core.byte-buf-builder-finish-string (& out))))

(define (compiler-backend-packed-literal-records-ok?) : bool
  (let
    [nul : String (compiler-backend-literal-pool-nul)]
    [many : (__tl_dyn-array String) (__tl_make-array String 65)]
    [budget : i64 24]
    (for [i (iterator.range 0 64)]
      (let
        [value : String (str_cat.str-cat "row-" (string.int->string i) ":end")]
        (+=
          budget
          (+
            16
            (layout.compiler-object-layout-align-offset
              (string.string-length value)
              8)))
        (set! (array-ref many i) value)))
    (set! (array-ref many 64) "end")
    (and
      (compiler-backend-literal-pool-case (__tl_make-array String 0) 0)
      (compiler-backend-literal-pool-case (__tl_make-array "only") 24)
      (compiler-backend-literal-pool-case (__tl_make-array "ab" "cd" "ef") 56)
      (compiler-backend-literal-pool-case
        (__tl_make-array "prefix/abc" "abc" "bc" "c" "")
        96)
      (compiler-backend-literal-pool-case
        (__tl_make-array "" "c" "abc" "prefix/abc" "bc")
        96)
      (compiler-backend-literal-pool-case
        (__tl_make-array "cab" "dab" "ab" "b" "")
        88)
      (compiler-backend-literal-pool-case (__tl_make-array nul "b" "") 56)
      (compiler-backend-literal-pool-case
        (__tl_make-array "prefixλ" "λ" "")
        56)
      (compiler-backend-literal-pool-case many budget))))

(test
  backend-interior-literal-records
  (test.assert-true
    (compiler-backend-literal-pool-case
      (__tl_make-array "prefix-middle-suffix" "middle")
      56)
    "interior literal relocation and byte length agree with its descriptor"))

;; Overlapping owners chain into one unit, and a literal shorter than six
;; bytes still lands inside a longer one: "head-tail-end" fits 16 bytes where
;; the separate payloads need 24, and "abcdefg" holds "cd" in 8.
(test
  backend-overlapped-literal-records
  (test.assert-true
    (and
      (compiler-backend-literal-pool-case
        (__tl_make-array "head-tail" "tail-end")
        48)
      (compiler-backend-literal-pool-case
        (__tl_make-array "tail-end" "x-head" "head-tail")
        64)
      (compiler-backend-literal-pool-case (__tl_make-array "abcdefg" "cd") 40)
      (compiler-backend-literal-pool-case
        (__tl_make-array "cd" "e" "abcdefg" "fg" "a")
        88))
    "overlapped and short interior literals agree with their descriptors"))

(define (compiler-backend-literal-section-strings) : be_state.BackendStringSeq
  (be_state.BackendStringSeq (__tl_make-array "head-tail" "tail-end" "zz") 3))

;; A library object gives each unit and header its own ELF section and does
;; not chain owners. Every unit selects its section, so a closed build drops
;; each one on its own.
(define (compiler-backend-literal-rodata-sections-ok?) : bool
  (let
    [head : String (be_facts.compiler-backend-string-data-label "head-tail")]
    [tail : String (be_facts.compiler-backend-string-data-label "tail-end")]
    [zz : String (be_facts.compiler-backend-string-data-label "zz")]
    [sectioned : String
      (test_support.compiler-backend-string-rodata-text
        (compiler-backend-literal-section-strings)
        true)]
    [plain : String
      (test_support.compiler-backend-string-rodata-text
        (compiler-backend-literal-section-strings)
        false)]
    (and
      (string.contains
        (& sectioned)
        (&
          (str_cat.str-cat
            ".section \".rodata."
            head
            "\",\"a\",@progbits\n"
            head
            ":\n    .ascii \"head-tail\"\n")))
      (string.contains
        (& plain)
        (&
          (str_cat.str-cat
            head
            ":\n.set "
            tail
            ", "
            head
            " + 5\n    .ascii \"head-tail-end\"\n")))
      (string.contains
        (& sectioned)
        (& (str_cat.str-cat ".section \".rodata." zz "\",\"a\",@progbits\n")))
      (= (test_support.compiler-backend-string-count sectioned ".section ") 3)
      (=
        (test_support.compiler-backend-string-count plain ".section .rodata\n")
        2)
      (=
        (test_support.compiler-backend-string-count plain ".section \".rodata.")
        0)
      (= (test_support.compiler-backend-string-count plain ".balign") 0)
      (not (string.contains (& plain) ".string")))))

(test
  backend-literal-rodata-sections
  (test.assert-true
    (compiler-backend-literal-rodata-sections-ok?)
    "library literal units and headers each take an ELF section"))

;; Only a CRT or loader-built TLS block copies `.tdata`; the freestanding
;; entry stores the null arena itself, so its arena word is `.tbss`.
(define (compiler-backend-freestanding-arena-tbss-ok?) : bool
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [debug-features : runtime_common.CompilerBackendRuntimeFeatures
      (runtime_common.CompilerBackendRuntimeFeatures
        true
        false
        false
        true
        false
        false
        false
        false
        31)]
    [release-features : runtime_common.CompilerBackendRuntimeFeatures
      (be_data.compiler-backend-runtime-features
        (compiler-backend-runtime-helper-full-plan)
        false)]
    [freestanding : String
      (test_support.compiler-backend-runtime-data-text
        (be_state.CompilerBackendTarget.Linux)
        (& release-features)
        true
        false)]
    [freestanding-debug : String
      (test_support.compiler-backend-runtime-data-text
        (be_state.CompilerBackendTarget.Linux)
        (& debug-features)
        true
        false)]
    [hosted : String
      (test_support.compiler-backend-runtime-data-text
        (be_state.CompilerBackendTarget.Linux)
        (& release-features)
        false
        false)]
    [win-freestanding : String
      (test_support.compiler-backend-runtime-data-text
        (be_state.CompilerBackendTarget.Windows)
        (& release-features)
        true
        false)]
    [win-debug : String
      (test_support.compiler-backend-runtime-data-text
        (be_state.CompilerBackendTarget.Windows)
        (& debug-features)
        true
        false)]
    [bss-null : String
      "    .balign 8\n.globl __tl_null_arena\n__tl_null_arena:\n.L_tl_null_arena:\n    .zero 64\n"]
    [rodata-null : String
      "    .balign 8\n.globl __tl_null_arena\n__tl_null_arena:\n.L_tl_null_arena:\n    .quad 0\n    .quad 0\n    .quad 0\n    .quad -1\n    .quad 0\n    .quad 0\n    .quad 17\n    .quad .L_tl_null_arena\n"]
    (and
      (not (string.contains (& freestanding) ".tdata"))
      (string.contains
        (& freestanding)
        ".section .tbss,\"awT\",@nobits\n    .balign 8\n.globl tl_current_arena\ntl_current_arena:\n    .zero 8\n")
      (string.contains (& freestanding) (& bss-null))
      (string.contains (& win-freestanding) (& bss-null))
      (string.contains (& freestanding-debug) (& rodata-null))
      (string.contains (& win-debug) (& rodata-null))
      (string.contains
        (& hosted)
        ".section .data.rel.ro,\"aw\",@progbits\n    .balign 8\n.globl __tl_null_arena\n")
      (string.contains
        (& hosted)
        ".section .tdata,\"awT\",@progbits\n    .balign 8\n.globl tl_current_arena\ntl_current_arena:\n    .quad .L_tl_null_arena\n"))))

(test
  backend-freestanding-arena-tbss
  (test.assert-true
    (compiler-backend-freestanding-arena-tbss-ok?)
    "the freestanding Linux arena word has no .tdata initial value"))

(test
  backend-packed-literal-records
  (test.assert-true
    (compiler-backend-packed-literal-records-ok?)
    "packed literal bytes and aligned pointer/length headers"))

(test
  backend-c-export-backtrace
  (test.assert-true
    (compiler-backend-backtrace-metadata-shape-ok?)
    "debug backtraces omit shared and dedicated C-entry frames; release emits no map"))

;; True when `symbol`'s `.pdata` row names an `.xdata` record whose `.byte`
;; lines are `record`.
(define (compiler-backend-win64-row-describes?
  [asm : (& asm str)]
  [symbol : String]
  [record : String]) : bool
  (let
    [prefix : String (str_cat.str-cat "    .rva " symbol ", ")]
    [row : i64 (backend.compiler-backend-string-find-from asm (& prefix) 0)]
    ;; The row's third operand names its record, local or named by its bytes.
    [label : i64
      (if (< row 0)
        -1
        (backend.compiler-backend-string-find-from
          asm
          ", "
          (+ row (string.string-length (& prefix)))))]
    [line-end : i64
      (if (< label 0)
        -1
        (backend.compiler-backend-string-find-from asm "\n" label))]
    (and
      (>= line-end 0)
      (be_operand.compiler-backend-string-contains?
        asm
        (&
          (str_cat.str-cat
            (string.substring asm (+ label 2) (- line-end (+ label 2)))
            ":\n"
            record))))))

(test
  backend-c-export-entries
  (test.assert-true
    (compiler-backend-export-symbol-tests-ok?)
    "C export names and collision diagnostics")
  (let
    [source : String
      "(unsafe (extern address (:symbol \"tl_entry_address\") : u8))
(define (entry [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64]) (:export-symbol \"tl_entry_address\") : i64 (+ a b c d e f))
(define (main) : i64 (cast (unsafe (ptr->int (ptr-addr-of address))) : i64))"]
    (test.assert-true
      (match (mir_text.emit-source-for-target
        (string.copy (& source))
        (Windows))
        [(Ok _) true]
        [(Err _) false])
      "a data alias may take the provided C entry address")
    (test.assert-true
      (match (source_tests.assemble-source-for-target source (Windows))
        [(Err _) false]
        [(Ok obj)
          (final_tests.coff-defined-symbol-once? (& obj) "tl_entry_address")])
      "the C entry and its address alias resolve to one defined COFF symbol"))
  (test.assert-true
    (match (mir_text.emit-source-for-target
      "(unsafe (extern address (:symbol \"_tl_storage\") : u8))
(define storage : i64 42)
(define (main) : i64 (cast (unsafe (ptr->int (ptr-addr-of address))) : i64))"
      (Windows))
      [(Err _) true]
      [(Ok _) false])
    "data aliases cannot bypass ordinary global collision guards")
  (let
    [source : String
      (str_cat.str-cat
        (compiler-backend-export-symbol-source)
        "\n(define (zero) (:export-symbol \"tl_zero\") : i64 0)")]
    (match (mir_text.emit-source-for-target (string.copy (& source)) (Windows))
      [(Err _) (test.assert-true false "small C entries assembly")]
      [(Ok asm)
        (let
          [marker : String "    .rva __tl$c_entry, "]
          [first : i64 (backend.compiler-backend-string-find-from asm marker 0)]
          (test.assert-true
            (and
              (>= first 0)
              (<
                (backend.compiler-backend-string-find-from
                  asm
                  marker
                  (+ first 1))
                0)
              (asm-has?
                asm
                "tl_exported_value:\n    leaq tl_exported_value$typelisp(%rip), %r11\n    jmp __tl$c_entry\n"
                "tl_zero:\n    leaq tl_zero$typelisp(%rip), %r11\n    jmp __tl$c_entry\n"))
            "small C entries tail-enter one local preservation frame"))])
    (match (source_tests.assemble-source-for-target source (Windows))
      [(Err _) (io.panic "small C entries did not assemble")]
      [(Ok obj)
        (test.assert-true
          (and
            (final_tests.coff-defined-symbol-once? (& obj) "tl_exported_value")
            (final_tests.coff-defined-symbol-once? (& obj) "tl_zero")
            (string.contains
              (& obj)
              (&
                (final_tests.bytes-from-hex "56574883ec0841ffd34883c4085f5ec3"))))
          "both C entries use a shared COFF bridge preserving SI/DI and restoring its frame")]))
  ;; Assembler SEH goldens include both ALLOC_LARGE encodings and the probe.
  (let
    [frames : (Array i64 5) (array 40 56 136 4104 524296)]
    [expected : (Array String 5)
      (array
        "010603000642027001600000"
        "010603000662027001600000"
        "010904000901110002700160"
        "010f04000f01010202700160"
        "010f05000f1108000800027001600000")]
    (for [i (iterator.range 0 5)]
      (test.assert-owned-string-eq
        (final_tests.coff-probe-unwind (array-ref frames i))
        (final_tests.bytes-from-hex (string.copy (& (array-ref expected i))))
        "C entry unwind agrees with assembler saves/allocation")))
  (let
    [counts : (Array i64 8) (array 0 4 5 6 7 8 517 518)]
    [frames : (Array i64 8) (array 8 8 8 8 8 24 4088 4104)]
    [index : be_state.CompilerBackendProgramIndex
      (compiler-backend-program-index-build
        (ast.ast-node-pool-reader-type-segment-bases)
        (ir.compiler-ir-function-seq-empty)
        (ir.compiler-ir-extern-seq-empty))]
    (for [i (iterator.range 0 8)]
      (let
        [params : ir.CompilerIrParamSeq (ir.compiler-ir-param-seq-empty)]
        (for [arg (iterator.range 0 (array-ref counts i))]
          (set!
            params
            (ir.compiler-ir-param-seq-prepend (Param "arg" (I64) arg) params)))
        (test.assert-i64-eq
          (be_facts.compiler-backend-c-entry-plan
            (ast.ast-node-pool-reader-type-segment-bases)
            index
            params).frame
          (array-ref frames i)
          "C entry frame at register, padding and guard-page boundaries")))
    (backend.compiler-backend-state-release-final-arenas! index.backend-state))
  (let
    [make-program
      (lambda () : ir.CompilerIrProgram
        (let
          [provided : ir.CompilerIrExtern
            (Extern
              (compiler-backend-test-symbol "bridge")
              (compiler-backend-test-symbol "bridge")
              "bridge"
              (ast.ast-ty-func
                (compiler-backend-type-list-of "iiiiiiii")
                (& (I64)))
              (C)
              (compiler-backend-test-symbol "bridge_c")
              (ast.ast-extern-link-input-list-new)
              true
              (ir.CompilerIrReturnStorage.None)
              false
              (ir.CompilerIrGlobalStorage.Word)
              false)]
          (Program
            (ir.compiler-ir-global-seq-empty)
            (ir.compiler-ir-function-seq-prepend
              (irt.func
                "function @bridge(a=%0:i64, b=%1:i64, c=%2:i64, d=%3:i64, e=%4:i64, f=%5:i64, g=%6:i64, h=%7:i64) -> i64 vars 8 {
          entry:
            return %7
          }")
              (ir.compiler-ir-function-seq-prepend
                (irt.func
                  "function @main() -> i64 vars 1 {
            entry:
              %0 = call bridge(1, 2, 3, 4, 5, 6, 7, 8) : i64
              return %0
            }")
                (ir.compiler-ir-function-seq-empty)))
            (ir.compiler-ir-extern-seq1 provided)
            (ir.CompilerIrReturnStorageAuthority.None))))]
    (match (mir_text.emit-program-target-with-mode
      (make-program)
      (be_state.CompilerBackendTarget.Windows)
      (Scalar)
      (ir.compiler-source-spans-empty)
      false)
      [(Err diag)
        (test.assert-true
          false
          (cdiag.compiler-diagnostic-message (__tl-box-place diag)))]
      [(Ok asm)
        (let
          [body : String
            (compiler-backend-convention-site-body (& asm) "bridge_c")]
          (test.assert-true
            (match (source_tests.assemble-for-target (& asm) (Windows))
              [(Ok obj)
                (and
                  (final_tests.coff-defined-symbol-once? (& obj) "bridge_c")
                  (string.contains
                    (& obj)
                    (final_tests.bytes-from-hex "010603000622027001600000")))]
              [(Err _) false])
            "COFF carries the eight-argument bridge and its full unwind codes")
          (test.assert-true
            (and
              (asm-has? body "pushq %rsi\n" "pushq %rdi\n" "subq $24, %rsp\n")
              (asm-has?
                body
                "movq 80(%rsp), %rax\n    movq %rax, %rsi\n"
                "movq 88(%rsp), %rax\n    movq %rax, %rdi\n")
              (asm-has?
                body
                "movq 96(%rsp), %rax\n    movq %rax, 0(%rsp)\n"
                "movq 104(%rsp), %rax\n    movq %rax, 8(%rsp)\n")
              (asm-has?
                body
                "call bridge_c$typelisp\n"
                "popq %rdi\n"
                "popq %rsi\n")
              (compiler-backend-win64-row-describes?
                (& asm)
                "bridge_c"
                "    .byte 1, 6, 3, 0\n    .byte 6, 34    # UWOP_ALLOC_SMALL 24\n    .byte 2, 112    # UWOP_PUSH_NONVOL %rdi\n    .byte 1, 96    # UWOP_PUSH_NONVOL %rsi\n    .byte 0, 0\n"))
            "C entry must preserve registers, forward stack words and describe its own frame"))])))

;; `count` bytes counting up by `step` from `start`, wrapping at 256.
(define (compiler-backend-test-byte-run
  [start : i64]
  [step : i64]
  [count : i64]) : String
  (let
    [out : byte_buf_core.ByteBufBuilder
      (byte_buf_core.byte-buf-builder-with-capacity count)]
    [i : i64 0]
    (while (< i count)
      (byte_buf_core.byte-buf-builder-push
        (&mut out)
        (cast (bit-and (+ start (* i step)) 255) : u8))
      (+= i 1))
    (byte_buf_core.byte-buf-builder-finish-string (& out))))

(define (compiler-backend-test-digit-boundary-bytes) : String
  (let
    [out : byte_buf_core.ByteBufBuilder
      (byte_buf_core.byte-buf-builder-with-capacity 6)]
    (byte_buf_core.byte-buf-builder-push (&mut out) (cast 0 : u8))
    (byte_buf_core.byte-buf-builder-push (&mut out) (cast 9 : u8))
    (byte_buf_core.byte-buf-builder-push (&mut out) (cast 10 : u8))
    (byte_buf_core.byte-buf-builder-push (&mut out) (cast 99 : u8))
    (byte_buf_core.byte-buf-builder-push (&mut out) (cast 100 : u8))
    (byte_buf_core.byte-buf-builder-push (&mut out) (cast 255 : u8))
    (byte_buf_core.byte-buf-builder-finish-string (& out))))

(define (compiler-backend-bytes-literal-assembles-back? [bytes : String]) : bool
  (match (source_tests.assemble-for-target
    (& (test_support.compiler-backend-bytes-literal-text (& bytes)))
    (Linux))
    [(Ok object) (string.contains (& object) (& bytes))]
    [(Err _) false]))

;; The listing spells a bytes literal so that it assembles back to its bytes,
;; and an empty one as a single zero byte.
(test
  backend-bytes-literal-listing-assembles-back
  (test.assert-true
    (string.contains
      (& (test_support.compiler-backend-bytes-literal-text ""))
      ":\n    .byte 0\n")
    "an empty literal still has an address of its own")
  (test.assert-true
    (and
      (compiler-backend-bytes-literal-assembles-back?
        (compiler-backend-test-digit-boundary-bytes))
      (compiler-backend-bytes-literal-assembles-back?
        (compiler-backend-test-byte-run 1 0 16))
      (compiler-backend-bytes-literal-assembles-back?
        (compiler-backend-test-byte-run 1 0 17))
      (compiler-backend-bytes-literal-assembles-back?
        (compiler-backend-test-byte-run 0 1 256))
      (compiler-backend-bytes-literal-assembles-back?
        (compiler-backend-test-byte-run 250 1 15))
      (compiler-backend-bytes-literal-assembles-back?
        (compiler-backend-test-byte-run 95 1 16))
      (compiler-backend-bytes-literal-assembles-back?
        (compiler-backend-test-byte-run 200 7 32)))
    "every byte value and line length survives the listing"))

(define (compiler-backend-global-init-small-array-tuple-source) : String
  "(define (minus-one) : i8 -1)
(define (get-f32) : f32 2.5)
(define (get-i64) : i64 6)
(define (get-str) : String \"right\")
(define a-i8 : (Array i8 4) (array (minus-one) 2 3 4))
(define a-f32 : (Array f32 3) (array 1.5 (get-f32) 3.5))
(define a-i64 : (Array i64 2) (array 5 (get-i64)))
(define a-str : (Array String 2) (array \"left\" (get-str)))
(define a-static : (Array i8 4) (array 1 2 3 4))
(define a-str-static : (Array String 2) (array \"left\" \"right\"))
(define t-i8 : (Tuple i8 i8 i8 i8) (tuple (minus-one) 2 3 4))
(define t-f32 : (Tuple f32 f32 f32) (tuple 1.5 (get-f32) 3.5))
(define t-i64 : (Tuple i64 i64) (tuple 5 (get-i64)))
(define (main) : i64
  (+ (cast (array-ref a-i8 1) : i64)
     (+ (array-ref a-i64 1)
        (+ (cast (array-ref a-static 1) : i64)
           (+ (cast (tuple-ref t-i8 1) : i64) (tuple-ref t-i64 1))))))")

;; #8488: small fixed-array and fixed-tuple runtime initializers emit clean
;; startup calls and keep constant fixed arrays (scalars or string literals) on
;; their static path.
(test
  backend-global-init-small-array-tuple-asm
  (match (mir_text.emit-source
    (compiler-backend-global-init-small-array-tuple-source))
    [(be_state.ResultCompilerBackend.Ok asm)
      (unless
        (and
          (asm-has? asm "_tl___global_init_a_i8:")
          (asm-has? asm "_tl___global_init_a_f32:")
          (asm-has? asm "_tl___global_init_a_i64:")
          (asm-has? asm "_tl___global_init_a_str:")
          (asm-has? asm "_tl___global_init_t_i8:")
          (asm-has? asm "_tl___global_init_t_f32:")
          (asm-has? asm "_tl___global_init_t_i64:")
          (asm-lacks? asm "_tl___global_init_a_static:")
          (asm-lacks? asm "_tl___global_init_a_str_static:")
          (asm-has? asm "_tl_a_static:\n    .byte "))
        (io.panic "small array/tuple global init assembly shape mismatch"))]
    [(be_state.ResultCompilerBackend.Err _)
      (io.panic "small array/tuple global init backend emission failed")]))

(define (compiler-backend-direct-stack-params-source) : String
  "(unsafe (extern (ext_sink [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64]) : i64))
(unsafe (extern (ext_ref_sink [p : (MutPtr i64)]) : i64))
(define (dsp_leaf [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64] [h : i64]) : i64
  (+ g h))
(define (dsp_reader [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64] [h : i64]) : i64
  (let [r : i64 (unsafe (ext_sink a b c d e f))]
    (+ (+ (+ a b) (+ c d)) (+ (+ e f) (+ r (+ g h))))))
(define (dsp_mut [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64] [h : i64]) : i64
  (let [r : i64 (unsafe (ext_sink a b c d e f))]
    (when (> r 0) (set! g (+ g 1)))
    (+ (+ (+ a b) (+ c d)) (+ (+ e f) (+ r (+ g h))))))
(define (dsp_addr [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64] [h : i64]) : i64
  (let [p : (MutPtr i64) (unsafe (ptr-addr-of g))]
    (let [r : i64 (unsafe (ext_ref_sink p))]
      (+ (+ (+ a b) (+ c d)) (+ (+ e f) (+ r h))))))
(define (dsp_narrow [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i32] [h : bool]) : i64
  (let [r : i64 (unsafe (ext_sink a b c d e f))]
    (+ (+ (+ a b) (+ c d)) (+ (+ e f) (+ r (+ (cast g : i64) (if h 1 0)))))))
(define (dsp_tc_cal [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64] [h : i64]) : i64
  (let [r : i64 (unsafe (ext_sink a b c d e f))]
    (if (= r -999)
      (dsp_tc_cal a b c d e f g h)
      (+ r (+ g h)))))
(define (dsp_tc_stk [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64] [h : i64]) : i64
  (let [r : i64 (unsafe (ext_sink a b c d e f))]
    (dsp_tc_cal (+ r a) b c d e f h g)))
(define (dsp_tr_cal [x : i64]) : i64
  (let [r : i64 (unsafe (ext_sink x x x x x x))]
    (if (= r -999) (dsp_tr_cal r) (+ r 1))))
(define (dsp_tr_reg [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64] [h : i64]) : i64
  (let [r : i64 (unsafe (ext_sink a b c d e f))]
    (dsp_tr_cal (+ (+ (+ a b) (+ c d)) (+ (+ e f) (+ r (+ g h)))))))
(define keep0 : (-> i64 i64 i64 i64 i64 i64 i64 i64 i64) dsp_leaf)
(define keep1 : (-> i64 i64 i64 i64 i64 i64 i64 i64 i64) dsp_reader)
(define keep2 : (-> i64 i64 i64 i64 i64 i64 i64 i64 i64) dsp_mut)
(define keep3 : (-> i64 i64 i64 i64 i64 i64 i64 i64 i64) dsp_addr)
(define keep4 : (-> i64 i64 i64 i64 i64 i64 i32 bool i64) dsp_narrow)
(define keep5 : (-> i64 i64 i64 i64 i64 i64 i64 i64 i64) dsp_tc_stk)
(define keep6 : (-> i64 i64 i64 i64 i64 i64 i64 i64 i64) dsp_tr_reg)
(define (main) : i64 0)")

(define (compiler-backend-direct-stack-params-ir-params8 [win-mix? : bool]) : ir.CompilerIrParamSeq
  (let
    [params8 : ir.CompilerIrParamBuilder
      (ir.compiler-ir-param-builder-with-capacity 8)]
    (for [i (iterator.range 0 6)]
      (ir.compiler-ir-param-builder-push!
        (&mut params8)
        (ir.CompilerIrParam.Param
          "a"
          (if (and win-mix? (= i 2))
            (ast.AstType.F64)
            (ast.AstType.I64))
          i)))
    (ir.compiler-ir-param-builder-push!
      (&mut params8)
      (ir.CompilerIrParam.Param "g" (ast.AstType.I64) 6))
    (ir.compiler-ir-param-builder-push!
      (&mut params8)
      (ir.CompilerIrParam.Param "h" (ast.AstType.I64) 7))
    (ir.compiler-ir-param-builder-to-seq params8)))

(define (compiler-backend-direct-stack-params-ir-program) : ir.CompilerIrProgram
  (let
    [ext-tc-fn : ir.CompilerIrFunction
      (ir.CompilerIrFunction.Function
        (ci.intern "dsp_ext_tc")
        (compiler-backend-direct-stack-params-ir-params8 false)
        (ast.AstType.Unit)
        13
        (irt.blocks
          "entry:
            %8 = add %4, %0 : i64
            %9 = add %4, %1 : i64
            %10 = add %2, %3 : i64
            %11 = add %5, %10 : i64
            %12 = add %6, %7 : i64
            tailcall ext_tc_sink(%8, %9, %11, %12) : unit")
        ir.CompilerIrFunctionAbi.Ordinary
        false)]
    [win-bare-fn : ir.CompilerIrFunction
      (ir.CompilerIrFunction.Function
        (ci.intern "dsp_win_bare")
        (compiler-backend-direct-stack-params-ir-params8 true)
        (ast.AstType.I64)
        12
        (irt.blocks
          "entry:
            %8 = add %0, %1 : i64
            %8 = add %8, %3 : i64
            %8 = add %8, %4 : i64
            %8 = add %8, %5 : i64
            %9 = cast %2 : f64 to i64
            %10 = add %8, %9 : i64
            %11 = gt %10, 0 : i64
            branch %11, then, else
           then:
            return %6
           else:
            return %7")
        ir.CompilerIrFunctionAbi.Ordinary
        false)]
    [main-fn : ir.CompilerIrFunction
      (ir.CompilerIrFunction.Function
        (ci.intern "main")
        (ir.compiler-ir-param-seq-empty)
        (ast.AstType.I64)
        0
        (irt.blocks "entry:
          return 0")
        ir.CompilerIrFunctionAbi.Ordinary
        false)]
    [fns : ir.CompilerIrFunctionSeq
      (ir.compiler-ir-function-seq-prepend
        ext-tc-fn
        (ir.compiler-ir-function-seq-prepend
          win-bare-fn
          (ir.compiler-ir-function-seq1 main-fn)))]
    (ir.CompilerIrProgram.Program
      (ir.compiler-ir-global-seq-empty)
      fns
      (ir.compiler-ir-extern-seq-empty)
      (ir.CompilerIrReturnStorageAuthority.None))))

(define (compiler-backend-direct-stack-params-emit-ir
  [target : be_state.CompilerBackendTarget]) : String
  (let
    [program : ir.CompilerIrProgram
      (compiler-backend-direct-stack-params-ir-program)]
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
    [backend-state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (be_state.compiler-backend-state-set-scalar-registers-enabled!
      backend-state
      true)
    (match (compiler-backend-test-emit-program-with-state
      backend-state
      target
      program
      spans
      true)
      [(Ok asm) asm]
      [(Err _) ""])))

(define (compiler-backend-direct-stack-params-emit-opt2
  [target : be_state.CompilerBackendTarget]) : String
  (match (compiler-backend-emit-source-opt2-for-target
    (compiler-backend-direct-stack-params-source)
    target)
    [(Ok asm) asm]
    [(Err _) ""]))

(test
  backend-direct-stack-params-linux-and-windows-asm
  ;; End-to-end Linux SysV opt2 checks.
  (let
    [linux-target : be_state.CompilerBackendTarget
      (be_state.CompilerBackendTarget.Linux)]
    [linux-asm : String
      (compiler-backend-direct-stack-params-emit-opt2 linux-target)]
    [linux-ir-asm : String
      (compiler-backend-direct-stack-params-emit-ir linux-target)]
    [bare : String
      (compiler-backend-asm-function-body linux-asm "_tl_dsp_leaf")]
    [reader : String
      (compiler-backend-asm-function-body linux-asm "_tl_dsp_reader")]
    [mutated : String
      (compiler-backend-asm-function-body linux-asm "_tl_dsp_mut")]
    [addr : String
      (compiler-backend-asm-function-body linux-asm "_tl_dsp_addr")]
    [narrow : String
      (compiler-backend-asm-function-body linux-asm "_tl_dsp_narrow")]
    [tail-stack : String
      (compiler-backend-asm-function-body linux-asm "_tl_dsp_tc_stk")]
    [tail-reg : String
      (compiler-backend-asm-function-body linux-asm "_tl_dsp_tr_reg")]
    [ext-tc : String
      (compiler-backend-asm-function-body linux-ir-asm "_tl_dsp_ext_tc")]
    (test.assert-true
      (and
        (asm-has? bare "8(%rsp)" "16(%rsp)")
        (asm-lacks? bare "subq $" "pushq "))
      "Linux bare FPO leaf reads incoming stack params at 8/16(%rsp) with no frame")
    (test.assert-true
      (and
        (asm-has?
          ext-tc
          "    subq $8, %rsp\n"
          "    call _tl_ext_tc_sink\n"
          "    addq $8, %rsp\n")
        (asm-has? ext-tc "16(%rsp)" "24(%rsp)"))
      "Linux fallback-TailCall direct-stack-param function aligns %rsp with subq $8, %rsp")
    (test.assert-true
      (and
        ;; Five pushes and 16 bytes of frame: the seventh word is at 64(%rsp).
        (asm-has? reader "    movq 64(%rsp), %rcx\n    addq 72(%rsp), %rcx\n")
        (asm-has? tail-reg "    movq 64(%rsp), %rcx\n    addq 72(%rsp), %rcx\n")
        (asm-has? tail-reg "    jmp _tl_dsp_tr_cal\n"))
      "Linux direct stack params and 0-stack-arg tail caller read caller frame directly")
    (test.assert-true
      (and
        ;; The parameter moves to its home, and the call gets the home's address.
        (asm-has? addr "    movq 64(%rsp), %rax\n")
        (asm-has?
          addr
          "    movq %rax, 8(%rsp)\n    leaq 8(%rsp), %rdi\n    call ext_ref_sink\n")
        (asm-lacks? addr "leaq 64(%rsp)")
        (asm-has? addr "    addq 72(%rsp), %rax\n")
        (asm-has? narrow "    movq 64(%rsp), %rsi\n    movslq %esi, %rsi\n")
        (asm-has? narrow "    movq 72(%rsp), %rdi\n    movzbl %dil, %edi\n")
        ;; The two stack words trade places through registers.
        (asm-has?
          tail-stack
          "    movq 72(%rsp), %rax\n    movq 64(%rsp), %r10\n    movq %r10, 72(%rsp)\n    movq %rax, 64(%rsp)\n")
        (asm-has? tail-stack "    jmp _tl_dsp_tc_cal\n")
        (asm-lacks? mutated ", 64(%rsp)" ", 72(%rsp)"))
      "Linux excludes AddrOf, narrow <8-byte, and stack-arg tail-call params and never mutates caller slots"))
  ;; End-to-end Windows x64 opt2 checks.
  (let
    [win-target : be_state.CompilerBackendTarget
      (be_state.CompilerBackendTarget.Windows)]
    [win-asm : String
      (compiler-backend-direct-stack-params-emit-opt2 win-target)]
    [win-ir-asm : String
      (compiler-backend-direct-stack-params-emit-ir win-target)]
    [win-bare : String
      (compiler-backend-asm-function-body win-ir-asm "_tl_dsp_win_bare")]
    [win-reader : String
      (compiler-backend-asm-function-body win-asm "_tl_dsp_reader")]
    [win-narrow : String
      (compiler-backend-asm-function-body win-asm "_tl_dsp_narrow")]
    [record : String
      "    .byte 1, 13, 6, 0\n    .byte 13, 114    # UWOP_ALLOC_SMALL 64\n    .byte 9, 240    # UWOP_PUSH_NONVOL %r15\n    .byte 7, 224    # UWOP_PUSH_NONVOL %r14\n    .byte 5, 208    # UWOP_PUSH_NONVOL %r13\n    .byte 3, 192    # UWOP_PUSH_NONVOL %r12\n    .byte 1, 48    # UWOP_PUSH_NONVOL %rbx\n"]
    (test.assert-true
      (and
        (asm-has? win-bare "8(%rsp)" "16(%rsp)")
        (asm-lacks? win-bare "subq $" "pushq "))
      "Windows bare FPO leaf reads incoming stack params at 8/16(%rsp) with no frame")
    (test.assert-true
      (and
        (compiler-backend-win64-row-describes?
          (& win-asm)
          "_tl_dsp_reader"
          (string.copy (& record)))
        (asm-has?
          win-reader
          "    movq 112(%rsp), %rcx\n    addq 120(%rsp), %rcx\n"))
      "Windows direct stack reader reads incoming caller slots directly with valid SEH")
    (test.assert-true
      (and
        (compiler-backend-win64-row-describes?
          (& win-asm)
          "_tl_dsp_narrow"
          record)
        (asm-has?
          win-narrow
          "    movq 112(%rsp), %rcx\n    movslq %ecx, %rcx\n")
        (asm-has? win-narrow "    movq 120(%rsp), %rdx\n    movzbl %dl, %edx\n"))
      "Windows excludes narrow <8-byte incoming stack params with valid SEH")))

;; Direct tail calls that pass register groups with stack words. `tg_fwd`
;; forwards the stack group `u` to the slots it arrived in, so `u` stays in its
;; incoming slots and the tail jump stores nothing there; `tg_swap` trades `t`
;; (registers) with `u` (stack), so `u` is copied at entry and `t` is stored
;; into its slots. Both are true tail jumps, on Win64 too.
(define (compiler-backend-tail-group-stack-source) : String
  "(unsafe (extern (ext_sink [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64]) : i64))
(define (tg_cal [a : i64] [s : (& (Slice i64))] [t : (& (Slice i64))] [u : (& (Slice i64))] [x : i64] [y : i64]) : i64
  (if (= a -999)
    (tg_cal a t s u y x)
    (+ (+ a (array-ref s 0)) (+ (array-ref t 0) (+ (array-ref u 1) (+ x y))))))
(define (tg_fwd [a : i64] [s : (& (Slice i64))] [t : (& (Slice i64))] [u : (& (Slice i64))] [x : i64] [y : i64]) : i64
  (let [r : i64 (unsafe (ext_sink a a a a x x))]
    (if (= r -999)
      (tg_fwd r s t u x y)
      (tg_cal (+ r a) s t u x y))))
(define (tg_swap [a : i64] [s : (& (Slice i64))] [t : (& (Slice i64))] [u : (& (Slice i64))] [x : i64] [y : i64]) : i64
  (let [r : i64 (unsafe (ext_sink a a a a x x))]
    (if (= r -999)
      (tg_swap r s t u x y)
      (tg_cal (+ r a) s u t x y))))
(define (main) : i64
  (let [arr : (Array i64 3) (array 1 2 3)]
    [v (slice-view (& arr) 0 3)]
    (+ (tg_fwd 1 v v v 2 3) (tg_swap 4 v v v 5 6))))")

(test
  backend-tail-call-group-stack-args-asm
  (let
    [linux-asm : String
      (match (compiler-backend-emit-source-opt2-for-target
        (compiler-backend-tail-group-stack-source)
        (be_state.CompilerBackendTarget.Linux))
        [(Ok asm) asm]
        [(Err _) ""])]
    [win-asm : String
      (match (compiler-backend-emit-source-opt2-for-target
        (compiler-backend-tail-group-stack-source)
        (be_state.CompilerBackendTarget.Windows))
        [(Ok asm) asm]
        [(Err _) ""])]
    [fwd : String (compiler-backend-asm-function-body linux-asm "_tl_tg_fwd")]
    [swap : String (compiler-backend-asm-function-body linux-asm "_tl_tg_swap")]
    [win-fwd : String (compiler-backend-asm-function-body win-asm "_tl_tg_fwd")]
    [win-swap : String
      (compiler-backend-asm-function-body win-asm "_tl_tg_swap")]
    (test.assert-true
      (and
        (asm-has? fwd "    jmp _tl_tg_cal\n")
        (asm-lacks? fwd "call _tl_tg_cal" "movq %r10, " "160(%rsp)"))
      "Linux group tail call forwards an in-place stack group with a bare jmp")
    (test.assert-true
      (and
        (asm-has?
          swap
          "    movq 80(%rsp), %rcx\n    movq 88(%rsp), %r8\n"
          "    movq 16(%rsp), %rax\n    movq %rax, 80(%rsp)\n"
          "    movq 24(%rsp), %rax\n    movq %rax, 88(%rsp)\n"
          "    jmp _tl_tg_cal\n")
        (asm-lacks? swap "call _tl_tg_cal"))
      "Linux group tail call stores both words of the group swapped onto the stack")
    (test.assert-true
      (and
        (asm-has? win-fwd "    jmp _tl_tg_cal\n")
        (asm-has? win-swap "    jmp _tl_tg_cal\n")
        (asm-lacks? win-fwd "call _tl_tg_cal")
        (asm-lacks? win-swap "call _tl_tg_cal"))
      "Windows group tail calls with stack words are tail jumps")))

(test
  library-object-inline-globals-and-compact-symbols
  ;; In library-object mode (`emit-entry = false`), the backend must:
  ;; (1) keep memory-class runtime globals inline like any program (#7905):
  ;;     consumers read them by address through their TLI storage, and
  ;; (2) disable compact `_tl_f<slot>` function symbol renaming so exported
  ;;     symbols match `stdlib.tli` and cannot collide across archive members.
  (let
    [source : String
      "(defstruct Cell (slots (__tl_dyn-array i64)) (len i64))
(defstruct Triple (a i64) (b i64) (c i64))
(define cell : Cell (Cell (__tl_make-array i64 4) 4))
(define triple : Triple (Triple 1 2 3))
(define (library_exported_long_function_name [n : i64]) : i64
  (+ n (+ cell.len triple.c)))"]
    [targets : (Array be_state.CompilerBackendTarget 2)
      (array
        (be_state.CompilerBackendTarget.Linux)
        (be_state.CompilerBackendTarget.Windows))]
    (for [ti (iterator.range 0 2)]
      (let
        [target : be_state.CompilerBackendTarget (array-ref targets ti)]
        (match (compiler-backend-emit-source-opt2-for-target-and-entry
          (string.copy (& source))
          target
          false)
          [(Err _)
            (test.assert-true false "library object emission should succeed")]
          [(Ok asm)
            (test.assert-true
              (and
                ;; The cell is the aggregate: reserved whole (16B DynArray + 8B len),
                ;; never read as a box pointer.
                (asm-has? asm "_tl_cell:\n    .zero 24\n")
                (asm-has? asm "_tl_triple:\n    .zero 24\n")
                (asm-lacks? asm "    movq _tl_cell(%rip), %")
                (asm-lacks? asm "    movq _tl_triple(%rip), %"))
              "library object keeps memory-class globals inline")
            (test.assert-true
              (and
                ;; Compact _tl_f<slot> renaming disabled for library objects.
                (asm-has?
                  asm
                  ".globl _tl_library_exported_long_function_name\n")
                (asm-has? asm "_tl_library_exported_long_function_name:\n")
                (asm-lacks? asm "_tl_f0")
                (asm-lacks? asm "#t _tl_f"))
              "library object never emits compact _tl_f<slot> function symbols")])))))

(test
  backend-windows-internal-no-shadow-space-boundary
  ;; #8438: Windows Internal calls reserve no 32-byte shadow space while
  ;; Platform C/extern calls, CFunc indirect calls, and Internal->Platform
  ;; tail calls retain the 32-byte home area.
  (let
    [src : String
      "(unsafe (extern (ext_c6 [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64]) : i64))
(unsafe (extern (ext_c2 [a : i64] [b : i64]) : i64))
(define (int_leaf8 [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64] [h : i64]) : i64
  (+ g h))
(define (int_rec8 [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64] [h : i64]) : i64
  (if (<= a 0)
    (+ g h)
    (+ 1 (int_rec8 (- a 1) b c d e f g h))))
(define (call_int8 [x : i64]) : i64
  (int_rec8 x 2 3 4 5 6 7 8))
(define (call_ext6 [x : i64]) : i64
  (unsafe (ext_c6 x 2 3 4 5 6)))
(define (tail_to_int [x : i64]) : i64
  (int_rec8 x 2 3 4 5 6 7 8))
(define (tail_to_ext [x : i64]) : i64
  (unsafe (ext_c2 x 9)))
(define (call_cfunc [fp : (CFunc non-null (-> i64 i64 i64 i64 i64 i64))] [x : i64]) : i64
  (fp x 2 3 4 5))
(define keep_int8 : (-> i64 i64 i64 i64 i64 i64 i64 i64 i64) int_leaf8)
(define keep_ci8 : (-> i64 i64) call_int8)
(define keep_c6 : (-> i64 i64) call_ext6)
(define keep_te : (-> i64 i64) tail_to_ext)
(define keep_cf : (-> (CFunc non-null (-> i64 i64 i64 i64 i64 i64)) i64 i64) call_cfunc)
(define (main) : i64
  (+ (call_int8 1) (+ (call_ext6 1) (+ (tail_to_int 1) (tail_to_ext 1)))))"]
    (match (compiler-backend-emit-source-opt2-for-target
      src
      (be_state.CompilerBackendTarget.Windows))
      [(Err _)
        (test.assert-true false "Windows #8438 boundary source must emit")]
      [(Ok asm)
        (let
          [leaf8 : String
            (compiler-backend-asm-function-body asm "_tl_int_leaf8")]
          [c-int8 : String
            (compiler-backend-asm-function-body asm "_tl_call_int8")]
          [c-ext6 : String
            (compiler-backend-asm-function-body asm "_tl_call_ext6")]
          [t-ext : String
            (compiler-backend-asm-function-body asm "_tl_tail_to_ext")]
          [cfunc : String
            (compiler-backend-asm-function-body asm "_tl_call_cfunc")]
          (test.assert-true
            (and
              (asm-has? leaf8 "movq 8(%rsp)" "movq 16(%rsp)")
              (asm-lacks? leaf8 "40(%rsp)" "48(%rsp)" "subq" "pushq"))
            "Windows Internal 7th/8th incoming stack params skip no 32-byte shadow space")
          (test.assert-true
            (and
              (asm-has? c-int8 "0(%rsp)" "8(%rsp)")
              (asm-lacks? c-int8 "32(%rsp)" "40(%rsp)"))
            "Windows Internal 8-arg call writes 7th/8th stack args at 0/8(%rsp)")
          (test.assert-true
            (and
              (asm-has? c-ext6 "32(%rsp)" "40(%rsp)" "call ext_c6")
              (asm-has? c-ext6 "subq $56, %rsp")
              (compiler-backend-win64-row-describes?
                (& asm)
                "_tl_call_ext6"
                "    .byte 1, 4, 1, 0\n    .byte 4, 98    # UWOP_ALLOC_SMALL 56\n"))
            "Windows Platform C extern call keeps 32-byte shadow space and 5th/6th stack args at 32/40(%rsp)")
          (test.assert-true
            (and
              (asm-has? t-ext "call ext_c2" "subq $40, %rsp")
              (compiler-backend-win64-row-describes?
                (& asm)
                "_tl_tail_to_ext"
                "    .byte 1, 4, 1, 0\n    .byte 4, 66    # UWOP_ALLOC_SMALL 40\n")
              (asm-lacks? t-ext "jmp ext_c2"))
            "Windows Internal->Platform TailCall must not tail-jump without caller shadow space")
          (test.assert-true
            (and
              (asm-has? cfunc "32(%rsp)" "subq $56, %rsp")
              (compiler-backend-win64-row-describes?
                (& asm)
                "_tl_call_cfunc"
                "    .byte 1, 4, 1, 0\n    .byte 4, 98    # UWOP_ALLOC_SMALL 56\n")
              (asm-has? cfunc "call *"))
            "Windows CFunc indirect call keeps 32-byte shadow space and 5th arg at 32(%rsp)"))]))
  ;; Assembled COFF: Internal->Platform TailCall must emit call+ret (not jmp)
  ;; and reserve 32-byte shadow space.
  (let
    [c-ext : ir.CompilerIrExtern
      (Extern
        (compiler-backend-test-symbol "ext_tail_c")
        (compiler-backend-test-symbol "ext_tail_c")
        "ext_tail_c"
        (ast.ast-ty-func (compiler-backend-type-list-of "ii") (& (I64)))
        (C)
        (compiler-backend-test-symbol "ext_tail_c")
        (ast.ast-extern-link-input-list-new)
        false
        (ir.CompilerIrReturnStorage.None)
        false
        (ir.CompilerIrGlobalStorage.Word)
        false)]
    [prog : ir.CompilerIrProgram
      (Program
        (ir.compiler-ir-global-seq-empty)
        (ir.compiler-ir-function-seq-prepend
          (irt.func
            "function @tail_caller(a=%0:i64, b=%1:i64) -> i64 vars 2 {
        entry:
          tailcall ext_tail_c(%0, %1) : i64
        }")
          (ir.compiler-ir-function-seq-empty))
        (ir.compiler-ir-extern-seq1 c-ext)
        (ir.CompilerIrReturnStorageAuthority.None))]
    (match (mir_text.emit-program-target-with-mode
      prog
      (be_state.CompilerBackendTarget.Windows)
      (Scalar)
      (ir.compiler-source-spans-empty)
      false)
      [(Err _)
        (test.assert-true false "COFF Internal->Platform TailCall must emit")]
      [(Ok text)
        (let
          [body (compiler-backend-asm-function-body (& text) "_tl_tail_caller")]
          (test.assert-true
            (and
              (asm-has?
                body
                "    subq $40, %rsp\n"
                "    call ext_tail_c\n    addq $40, %rsp\n    ret\n")
              (asm-lacks? body "jmp ext_tail_c" "pushq" "popq")
              (match (source_tests.assemble-for-target (& text) (Windows))
                [(Ok obj)
                  (final_tests.coff-text-relocation-to? (& obj) "ext_tail_c")]
                [(Err _) false]))
            "COFF Internal->Platform tail call needs a shadowed call and return"))]))
  ;; Verify shared __tl$c_entry unwind info for 8-byte frame (UWOP_ALLOC_SMALL(8)).
  (test.assert-owned-string-eq
    (final_tests.coff-probe-unwind 8)
    (final_tests.bytes-from-hex "010603000602027001600000")
    "__tl$c_entry 8-byte alignment frame produces valid Win64 SEH unwind bytes"))

;; Hidden-result reuse renames a slot pointer's later reads to its call's
;; result only for a slot defined once, earlier in the call's block. A
;; parameter reassigned in a block that does not dominate its later reads has
;; a second, entry definition: renaming `return %0` in `done` would read the
;; call result on the path that skipped `fill`.
(define (compiler-backend-sret-reuse-test-text [body : String] [size? : bool]) : String
  (match (irt.func body)
    [(ir.CompilerIrFunction.Function _ params _ vars blocks _ _)
      (let
        [index
          (compiler-backend-program-index-build
            (ast.ast-node-pool-reader-type-segment-bases)
            (ir.compiler-ir-function-seq-empty)
            (ir.compiler-ir-extern-seq-empty))]
        (be_state.compiler-backend-state-set-optimize-for-size!
          index.backend-state
          size?)
        (irt.blocks-text
          (be_prepare.compiler-backend-sret-reuse-blocks
            index
            (& params)
            vars
            blocks)))]))

(test
  sret-reuse-refuses-reassigned-parameter
  (let
    [fresh : String
      (compiler-backend-sret-reuse-test-text
        "function @proof() -> u64 vars 5 {
         entry:
         %3 = addr_of %2 storage 3 : i64
         %4 = call make([sret arg 0] %3) : u64
         return %3
         }"
        false)]
    [param : String
      (compiler-backend-sret-reuse-test-text
        "function @proof(p=%0:u64, c=%1:bool) -> u64 vars 4 {
         entry:
         branch %1, fill, done
         fill:
         %0 = mov 7 : u64
         %2 = call make([sret arg 0] %0) : u64
         jump done
         done:
         return %0
         }"
        false)]
    (test.assert-true
      (string.contains (& fresh) "return %4")
      (str_cat.str-cat "a fresh slot's later read is the call result: " fresh))
    (test.assert-true
      (and
        (string.contains (& param) "return %0")
        (not (string.contains (& param) "return %2")))
      (str_cat.str-cat "a reassigned parameter keeps its own reads: " param))))

(test
  sret-reuse-delayed-local
  (let
    [body : String
      "function @proof() -> i64 vars 12 {
       entry:
       %3 = addr_of %2 storage 3 : i64
       %4 = call make([sret arg 0] %3) : u64
       %8 = addr_of %7 storage 3 : i64
       %9 = call make([sret arg 0] %8) : u64
       %10 = call use(%3, %8) : i64
       store_ptr %3, %10 : i64
       %11 = load %8 : i64
       return %11
       }"]
    [small : String
      (compiler-backend-sret-reuse-test-text (string.copy (& body)) true)]
    [fast : String (compiler-backend-sret-reuse-test-text body false)]
    (test.assert-true
      (and
        (string.contains (& small) "(%3, %9)")
        (string.contains (& small) "store_ptr %3, %10")
        (string.contains (& small) "load %9"))
      (str_cat.str-cat
        "only the first pointer crosses a call before use: "
        small))
    (test.assert-true
      (string.contains (& fast) "(%4, %9)")
      (str_cat.str-cat "speed mode keeps both returned pointers: " fast))))

(define (compiler-backend-fuse-test-builtin-id [sym : i64]) : i64
  (let
    [text : String (ir.compiler-ir-symbol-text sym)]
    (cond
      [(string.eq (& text) "tl_alloc") cbi.compiler-builtin-id-tl-alloc]
      [(string.eq (& text) "tl_array_zero")
        cbi.compiler-builtin-id-tl-array-zero]
      [(string.eq (& text) "tl_memcpy") cbi.compiler-builtin-id-tl-memcpy]
      [(string.eq (& text) "tl_memcpy_fresh")
        cbi.compiler-builtin-id-tl-memcpy-fresh]
      [else sym])))

(define (compiler-backend-fuse-test-bind-blocks
  [blocks : ir.CompilerIrBlockList]) : ir.CompilerIrBlockList
  (match blocks
    [(ir.CompilerIrBlockList.Array seq)
      (let
        [bcount : i64 (ir.compiler-ir-block-seq-count (& seq))]
        [out : (__tl_dyn-array ir.CompilerIrBlock)
          (__tl_make-array ir.CompilerIrBlock bcount)]
        (for [b (iterator.range 0 bcount)]
          (match (ir.compiler-ir-block-seq-take! (&mut seq) b)
            [(ir.CompilerIrBlock.Block label instrs)
              (let
                [icount : i64 instrs.len]
                [iout : (__tl_dyn-array ir.CompilerIrInstr)
                  (__tl_make-array ir.CompilerIrInstr icount)]
                (for [i (iterator.range 0 icount)]
                  (let
                    [instr (ir.compiler-ir-instr-seq-take! (&mut instrs) i)]
                    [is-call? : bool
                      (match (& instr)
                        [(ir.CompilerIrInstr.Call _ _ _ _) true]
                        [_ false])]
                    (if is-call?
                      (match instr
                        [(ir.CompilerIrInstr.Call dst name args ty)
                          (set!
                            (array-ref iout i)
                            (ir.CompilerIrInstr.Call
                              dst
                              (compiler-backend-fuse-test-builtin-id name)
                              args
                              ty))]
                        [_ unit])
                      (set! (array-ref iout i) instr))))
                (set!
                  (array-ref out b)
                  (ir.CompilerIrBlock.Block
                    label
                    (ir.CompilerIrInstrSeq iout icount))))]))
        (ir.CompilerIrBlockList.Array (ir.CompilerIrBlockSeq out bcount)))]))

(define (compiler-backend-fuse-test-bind-externs
  [externs : ir.CompilerIrExternSeq]) : ir.CompilerIrExternSeq
  (let
    [ecount : i64 (ir.compiler-ir-extern-seq-count (& externs))]
    [out : (__tl_dyn-array ir.CompilerIrExtern)
      (__tl_make-array ir.CompilerIrExtern ecount)]
    (for [i (iterator.range 0 ecount)]
      (match (ir.compiler-ir-extern-seq-take! (&mut externs) i)
        [(ir.CompilerIrExtern.Extern a b c d e link g h j k l m)
          (set!
            (array-ref out i)
            (ir.CompilerIrExtern.Extern
              a
              b
              c
              d
              e
              (compiler-backend-fuse-test-builtin-id link)
              g
              h
              j
              k
              l
              m))]))
    (ir.CompilerIrExternSeq out ecount)))

(define (compiler-backend-fuse-alloc-zero-test-text [source : String]) : String
  (cbi.compiler-builtin-initialize-for-parse!)
  (match (irt.program source)
    [(ir.CompilerIrProgram.Program _ functions externs _)
      (let
        [func : ir.CompilerIrFunction
          (ir.clone-compiler-ir-function
            (ir.compiler-ir-function-seq-borrow (& functions) 0))]
        [index : be_state.CompilerBackendProgramIndex
          (compiler-backend-program-index-build
            (ast.ast-node-pool-reader-type-segment-bases)
            functions
            (compiler-backend-fuse-test-bind-externs externs))]
        (match func
          [(ir.CompilerIrFunction.Function _ _ _ _ blocks _ _)
            (irt.blocks-text
              (be_prepare.compiler-backend-fuse-alloc-zero-blocks
                index
                (compiler-backend-fuse-test-bind-blocks blocks)))]))]))

(test
  alloc-zero-elision-before-full-memcpy
  (let
    [elided-direct : String
      (compiler-backend-fuse-alloc-zero-test-text
        "function @f(src=%0:(Ptr u8), n=%1:i64) -> u64 vars 5 {
         entry:
         %2 = call tl_alloc(%1) : u64
         %3 = call tl_array_zero(%2, %1) : unit
         %4 = call tl_memcpy(%2, %0, %1) : unit
         return %2
         }")]
    [elided-fresh-const : String
      (compiler-backend-fuse-alloc-zero-test-text
        "function @f(src=%0:(Ptr u8)) -> u64 vars 5 {
         entry:
         %2 = call tl_alloc(64) : u64
         %3 = call tl_array_zero(%2, 64) : unit
         %4 = call tl_memcpy_fresh(%2, %0, 64) : unit
         return %2
         }")]
    [elided-alias-and-extern : String
      (compiler-backend-fuse-alloc-zero-test-text
        "extern @copy_ext symbol \"tl_memcpy_fresh\" : (-> (MutPtr u8) (Ptr u8) i64 unit) abi c
         function @f(src_box=%0:(Ptr (Ptr u8)), n=%1:i64) -> u64 vars 7 {
         entry:
         %2 = call tl_alloc(%1) : u64
         %3 = call tl_array_zero(%2, %1) : unit
         %4 = cast %2 : u64 to (MutPtr u8)
         %5 = load %0 : (Ptr u8)
         %6 = call copy_ext(%4, %5, %1) : unit
         return %2
         }")]
    [blocked-no-memcpy : String
      (compiler-backend-fuse-alloc-zero-test-text
        "function @f(n=%0:i64) -> u64 vars 3 {
         entry:
         %1 = call tl_alloc(%0) : u64
         %2 = call tl_array_zero(%1, %0) : unit
         return %1
         }")]
    [blocked-intervening-read : String
      (compiler-backend-fuse-alloc-zero-test-text
        "function @f(src=%0:(Ptr u8), n=%1:i64) -> i64 vars 6 {
         entry:
         %2 = call tl_alloc(%1) : u64
         %3 = call tl_array_zero(%2, %1) : unit
         %4 = load %2 : i64
         %5 = call tl_memcpy(%2, %0, %1) : unit
         return %4
         }")]
    [blocked-alias-read : String
      (compiler-backend-fuse-alloc-zero-test-text
        "function @f(src=%0:(Ptr u8), n=%1:i64) -> i64 vars 7 {
         entry:
         %2 = call tl_alloc(%1) : u64
         %3 = call tl_array_zero(%2, %1) : unit
         %4 = cast %2 : u64 to (MutPtr u8)
         %5 = load %4 : i64
         %6 = call tl_memcpy(%4, %0, %1) : unit
         return %5
         }")]
    [blocked-different-len : String
      (compiler-backend-fuse-alloc-zero-test-text
        "function @f(src=%0:(Ptr u8), n=%1:i64, m=%2:i64) -> u64 vars 6 {
         entry:
         %3 = call tl_alloc(%1) : u64
         %4 = call tl_array_zero(%3, %1) : unit
         %5 = call tl_memcpy(%3, %0, %2) : unit
         return %3
         }")]
    [blocked-self-copy : String
      (compiler-backend-fuse-alloc-zero-test-text
        "function @f(n=%0:i64) -> u64 vars 4 {
         entry:
         %1 = call tl_alloc(%0) : u64
         %2 = call tl_array_zero(%1, %0) : unit
         %3 = call tl_memcpy(%1, %1, %0) : unit
         return %1
         }")]
    [blocked-alias-self-copy : String
      (compiler-backend-fuse-alloc-zero-test-text
        "function @f(n=%0:i64) -> u64 vars 5 {
         entry:
         %1 = call tl_alloc(%0) : u64
         %2 = call tl_array_zero(%1, %0) : unit
         %3 = cast %1 : u64 to (MutPtr u8)
         %4 = call tl_memcpy(%3, %1, %0) : unit
         return %1
         }")]
    [blocked-intervening-call : String
      (compiler-backend-fuse-alloc-zero-test-text
        "function @f(src=%0:(Ptr u8), n=%1:i64) -> u64 vars 6 {
         entry:
         %2 = call tl_alloc(%1) : u64
         %3 = call tl_array_zero(%2, %1) : unit
         %4 = call helper() : unit
         %5 = call tl_memcpy(%2, %0, %1) : unit
         return %2
         }")]
    [blocked-mutated-len : String
      (compiler-backend-fuse-alloc-zero-test-text
        "function @f(src=%0:(Ptr u8), n=%1:i64) -> u64 vars 5 {
         entry:
         %2 = call tl_alloc(%1) : u64
         %3 = call tl_array_zero(%2, %1) : unit
         %1 = add %1, 8 : i64
         %4 = call tl_memcpy(%2, %0, %1) : unit
         return %2
         }")]
    [blocked-escape-store : String
      (compiler-backend-fuse-alloc-zero-test-text
        "function @f(src=%0:(Ptr u8), n=%1:i64, slot=%2:(MutPtr u64)) -> u64 vars 6 {
         entry:
         %3 = call tl_alloc(%1) : u64
         %4 = call tl_array_zero(%3, %1) : unit
         store_ptr %2, %3 : u64
         %5 = call tl_memcpy(%3, %0, %1) : unit
         return %3
         }")]
    (test.assert-true
      (and
        (string.contains (& elided-direct) "call tl_alloc(")
        (not (string.contains (& elided-direct) "tl_array_zero"))
        (not (string.contains (& elided-direct) "tl_alloc_zeroed")))
      (str_cat.str-cat
        "direct full tl_memcpy elides tl_array_zero: "
        elided-direct))
    (test.assert-true
      (and
        (string.contains (& elided-fresh-const) "call tl_alloc(64)")
        (not (string.contains (& elided-fresh-const) "tl_array_zero"))
        (not (string.contains (& elided-fresh-const) "tl_alloc_zeroed")))
      (str_cat.str-cat
        "const-size tl_memcpy_fresh elides tl_array_zero: "
        elided-fresh-const))
    (test.assert-true
      (and
        (string.contains (& elided-alias-and-extern) "call tl_alloc(")
        (not (string.contains (& elided-alias-and-extern) "tl_array_zero"))
        (not (string.contains (& elided-alias-and-extern) "tl_alloc_zeroed")))
      (str_cat.str-cat
        "cast alias + unrelated load + extern tl_memcpy_fresh elides tl_array_zero: "
        elided-alias-and-extern))
    (test.assert-true
      (and
        (string.contains (& blocked-no-memcpy) "call tl_alloc_zeroed(")
        (not (string.contains (& blocked-no-memcpy) "call tl_alloc(")))
      (str_cat.str-cat
        "without memcpy fuses to tl_alloc_zeroed: "
        blocked-no-memcpy))
    (test.assert-true
      (and
        (string.contains (& blocked-intervening-read) "call tl_alloc_zeroed(")
        (not (string.contains (& blocked-intervening-read) "call tl_alloc(")))
      (str_cat.str-cat
        "intervening read blocks elision: "
        blocked-intervening-read))
    (test.assert-true
      (and
        (string.contains (& blocked-alias-read) "call tl_alloc_zeroed(")
        (not (string.contains (& blocked-alias-read) "call tl_alloc(")))
      (str_cat.str-cat
        "intervening alias read blocks elision: "
        blocked-alias-read))
    (test.assert-true
      (and
        (string.contains (& blocked-different-len) "call tl_alloc_zeroed(")
        (not (string.contains (& blocked-different-len) "call tl_alloc(")))
      (str_cat.str-cat
        "different memcpy length blocks elision: "
        blocked-different-len))
    (test.assert-true
      (and
        (string.contains (& blocked-self-copy) "call tl_alloc_zeroed(")
        (not (string.contains (& blocked-self-copy) "call tl_alloc(")))
      (str_cat.str-cat "self-copy blocks elision: " blocked-self-copy))
    (test.assert-true
      (and
        (string.contains (& blocked-alias-self-copy) "call tl_alloc_zeroed(")
        (not (string.contains (& blocked-alias-self-copy) "call tl_alloc(")))
      (str_cat.str-cat
        "alias self-copy blocks elision: "
        blocked-alias-self-copy))
    (test.assert-true
      (and
        (string.contains (& blocked-intervening-call) "call tl_alloc_zeroed(")
        (not (string.contains (& blocked-intervening-call) "call tl_alloc(")))
      (str_cat.str-cat
        "intervening call blocks elision: "
        blocked-intervening-call))
    (test.assert-true
      (and
        (string.contains (& blocked-mutated-len) "call tl_alloc_zeroed(")
        (not (string.contains (& blocked-mutated-len) "call tl_alloc(")))
      (str_cat.str-cat "mutated length blocks elision: " blocked-mutated-len))
    (test.assert-true
      (and
        (string.contains (& blocked-escape-store) "call tl_alloc_zeroed(")
        (not (string.contains (& blocked-escape-store) "call tl_alloc(")))
      (str_cat.str-cat "store escape blocks elision: " blocked-escape-store))))

(test
  object-mode-bss-register-group-size-is-16
  (let
    [source : String
      "(defstruct Pair (x i64) (y i64))
(define (mk-pair [v : i64]) : Pair (Pair v (+ v 1)))
(define gpair : Pair (mk-pair 20))
(define (main) : i64 (+ gpair.x gpair.y))"]
    (for [index (iterator.range 0 2)]
      (let
        [target : be_state.CompilerBackendTarget
          (if (= index 0)
            (Linux)
            (Windows))]
        (match (mir_text.emit-source-for-target (string.copy (& source)) target)
          [(Err _) (io.panic "register-group global did not compile")]
          [(Ok text)
            (test.assert-true
              (asm-has?
                text
                (if (= index 0)
                  "\n.comm _tl_gpair, 16, 8\n"
                  "\n.comm _tl_gpair, 16, 3\n"))
              "reserve exactly 16 bytes for a register-group global")
            (match (source_tests.assemble-for-target (& text) target)
              [(Ok obj)
                (test.assert-true
                  (=
                    (final_tests.common-symbol-size (& obj) "_tl_gpair" target)
                    16)
                  "serialized common symbol reserves both words")]
              [(Err message) (io.panic message)])])))))

(define (compiler-backend-archive-object-test-extern-with-symbol
  [name : i64]
  [link-symbol : i64]
  [raw-name : String]
  [ty : ast.AstType]
  [abi : ast.AstExternAbi]) : ir.CompilerIrExtern
  (ir.CompilerIrExtern.Extern
    name
    name
    raw-name
    ty
    abi
    link-symbol
    (ast.ast-extern-link-input-list-new)
    false
    (ir.CompilerIrReturnStorage.None)
    false
    (ir.CompilerIrGlobalStorage.Word)
    false))

(define (compiler-backend-archive-object-test-extern
  [name : i64]
  [raw-name : String]
  [ty : ast.AstType]
  [abi : ast.AstExternAbi]) : ir.CompilerIrExtern
  (compiler-backend-archive-object-test-extern-with-symbol
    name
    name
    raw-name
    ty
    abi))

(define (compiler-backend-archive-object-test-one-extern-seq
  [entry : ir.CompilerIrExtern]) : ir.CompilerIrExternSeq
  (ir.compiler-ir-extern-seq1 entry))

(define (compiler-backend-archive-object-test-i64-func-type) : ast.AstType
  (let
    [i64-ty : ast.AstType (ast.AstType.I64)]
    (ast.ast-ty-func
      (ast.ast-type-cons (& i64-ty) (& (ast.ast-type-list-new)))
      (& i64-ty))))

(define (compiler-backend-archive-object-test-main-program
  [instrs : ir.CompilerIrInstrSeq]
  [externs : ir.CompilerIrExternSeq]) : ir.CompilerIrProgram
  (let
    [main-id : i64 (ci.intern "main")]
    [main-fn : ir.CompilerIrFunction
      (Function
        main-id
        (ir.compiler-ir-param-seq-empty)
        (I64)
        1
        (ir.compiler-ir-blocks
          (ir.CompilerIrBlock.Block (ir.compiler-ir-label "entry") instrs))
        Ordinary
        false)]
    [functions : ir.CompilerIrFunctionSeq
      (ir.compiler-ir-function-seq-prepend
        main-fn
        (ir.compiler-ir-function-seq-empty))]
    (Program
      (ir.compiler-ir-global-seq-empty)
      functions
      externs
      (ir.CompilerIrReturnStorageAuthority.None))))

(define (compiler-backend-archive-object-test-main-returning-42
  [externs : ir.CompilerIrExternSeq]) : ir.CompilerIrProgram
  (compiler-backend-archive-object-test-main-program
    (compiler-backend-test-instr-seq-prepend
      (Return (Some (I64 42)))
      (ir.compiler-ir-instr-seq-empty))
    externs))

(define (compiler-backend-archive-object-test-main-calling
  [callee-id : i64]
  [externs : ir.CompilerIrExternSeq]) : ir.CompilerIrProgram
  (compiler-backend-archive-object-test-main-program
    (compiler-backend-test-instr-seq-prepend
      (ir.ir-call 0 callee-id (One (I64 42)) (I64))
      (compiler-backend-test-instr-seq-prepend
        (Return (Some (Var 0)))
        (ir.compiler-ir-instr-seq-empty)))
    externs))

(define (compiler-backend-archive-object-test-main-reading-global
  [global-id : i64]
  [externs : ir.CompilerIrExternSeq]) : ir.CompilerIrProgram
  (compiler-backend-archive-object-test-main-program
    (compiler-backend-test-instr-seq-prepend
      (Load 0 (GlobalAddr global-id) (I64))
      (compiler-backend-test-instr-seq-prepend
        (Return (Some (Var 0)))
        (ir.compiler-ir-instr-seq-empty)))
    externs))

(define (compiler-backend-archive-object-test-main-storing-global
  [global-id : i64]
  [externs : ir.CompilerIrExternSeq]) : ir.CompilerIrProgram
  (compiler-backend-archive-object-test-main-program
    (compiler-backend-test-instr-seq-prepend
      (Store global-id (I64 1) (I64))
      (compiler-backend-test-instr-seq-prepend
        (Return (Some (I64 42)))
        (ir.compiler-ir-instr-seq-empty)))
    externs))

(define (compiler-backend-archive-final-object!
  [state : be_state.CompilerBackendState]
  [bases : i64]
  [program : ir.CompilerIrProgram]
  [target : be_state.CompilerBackendTarget]
  [symbol : (& str)]
  [unused-symbol : (& str)]) : unit
  (match (mir_text.emit-program-with-state
    state
    bases
    program
    target
    (Scalar)
    (ir.compiler-source-spans-empty)
    true
    false
    (profile_state.compiler-profile-state-new))
    [(Err diag) (io.panic (cdiag.compiler-diagnostic-message (& (deref diag))))]
    [(Ok buf)
      (let
        [text (text_buf.render buf)]
        (match (source_tests.assemble-for-target (& text) target)
          [(Err message) (io.panic message)]
          [(Ok obj)
            (test.assert-true
              (and
                (string.contains (& obj) symbol)
                (or
                  (string.eq unused-symbol "")
                  (not (string.contains (& obj) unused-symbol))))
              "archive runtime object preserves referenced symbols and omits unused externs")]))]))

(test
  archive-runtime-final-assembly-and-coff
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [type-bases : i64 (ast.ast-node-pool-reader-type-segment-bases)]
    [archive-fn-id : i64 (ci.intern "_tl_stdlib_math_archive_helper")]
    [archive-global-id : i64 (ci.intern "_tl_stdlib_format_archive_cell")]
    [win-c-fn-id : i64 (ci.intern "GetStdHandle")]
    [c-abi-tl-alias-id : i64 (ci.intern "stdlib.io_core/io-runtime-alloc")]
    [c-abi-tl-symbol-id : i64 (ci.intern "tl_alloc")]
    [c-abi-underscore-tl-alias-id : i64
      (ci.intern "stdlib.sync/runtime-helper")]
    [c-abi-underscore-tl-symbol-id : i64 (ci.intern "_tl_sync_helper")]
    [c-abi-dunder-tl-alias-id : i64
      (ci.intern "stdlib.sync/runtime-helper-dunder")]
    [c-abi-dunder-tl-symbol-id : i64 (ci.intern "__tl_sync_helper")]
    [archive-fn-externs : ir.CompilerIrExternSeq
      (compiler-backend-archive-object-test-one-extern-seq
        (compiler-backend-archive-object-test-extern
          archive-fn-id
          "stdlib.math/archive-helper"
          (compiler-backend-archive-object-test-i64-func-type)
          (ast.AstExternAbi.TypeLisp)))]
    [archive-global-externs : ir.CompilerIrExternSeq
      (compiler-backend-archive-object-test-one-extern-seq
        (compiler-backend-archive-object-test-extern
          archive-global-id
          "stdlib.format/archive-cell"
          (ast.AstType.I64)
          (ast.AstExternAbi.TypeLisp)))]
    [win-c-externs : ir.CompilerIrExternSeq
      (compiler-backend-archive-object-test-one-extern-seq
        (compiler-backend-archive-object-test-extern
          win-c-fn-id
          "GetStdHandle"
          (compiler-backend-archive-object-test-i64-func-type)
          (ast.AstExternAbi.C)))]
    [c-abi-tl-alias-externs : ir.CompilerIrExternSeq
      (compiler-backend-archive-object-test-one-extern-seq
        (compiler-backend-archive-object-test-extern-with-symbol
          c-abi-tl-alias-id
          c-abi-tl-symbol-id
          "stdlib.io_core/io-runtime-alloc"
          (compiler-backend-archive-object-test-i64-func-type)
          (ast.AstExternAbi.C)))]
    [c-abi-underscore-tl-alias-externs : ir.CompilerIrExternSeq
      (compiler-backend-archive-object-test-one-extern-seq
        (compiler-backend-archive-object-test-extern-with-symbol
          c-abi-underscore-tl-alias-id
          c-abi-underscore-tl-symbol-id
          "stdlib.sync/runtime-helper"
          (compiler-backend-archive-object-test-i64-func-type)
          (ast.AstExternAbi.C)))]
    [c-abi-dunder-tl-alias-externs : ir.CompilerIrExternSeq
      (compiler-backend-archive-object-test-one-extern-seq
        (compiler-backend-archive-object-test-extern-with-symbol
          c-abi-dunder-tl-alias-id
          c-abi-dunder-tl-symbol-id
          "stdlib.sync/runtime-helper-dunder"
          (compiler-backend-archive-object-test-i64-func-type)
          (ast.AstExternAbi.C)))]
    [self-contained : ir.CompilerIrProgram
      (compiler-backend-archive-object-test-main-returning-42
        archive-fn-externs)]
    [calls-c : ir.CompilerIrProgram
      (compiler-backend-archive-object-test-main-calling
        win-c-fn-id
        win-c-externs)]
    [calls-c-tl-alias : ir.CompilerIrProgram
      (compiler-backend-archive-object-test-main-calling
        c-abi-tl-alias-id
        c-abi-tl-alias-externs)]
    [calls-c-underscore-tl-alias : ir.CompilerIrProgram
      (compiler-backend-archive-object-test-main-calling
        c-abi-underscore-tl-alias-id
        c-abi-underscore-tl-alias-externs)]
    [calls-c-dunder-tl-alias : ir.CompilerIrProgram
      (compiler-backend-archive-object-test-main-calling
        c-abi-dunder-tl-alias-id
        c-abi-dunder-tl-alias-externs)]
    [calls-archive : ir.CompilerIrProgram
      (compiler-backend-archive-object-test-main-calling
        archive-fn-id
        (compiler-backend-archive-object-test-one-extern-seq
          (compiler-backend-archive-object-test-extern
            archive-fn-id
            "stdlib.math/archive-helper"
            (compiler-backend-archive-object-test-i64-func-type)
            (ast.AstExternAbi.TypeLisp))))]
    [reads-archive-global : ir.CompilerIrProgram
      (compiler-backend-archive-object-test-main-reading-global
        archive-global-id
        archive-global-externs)]
    [stores-archive-global : ir.CompilerIrProgram
      (compiler-backend-archive-object-test-main-storing-global
        archive-global-id
        (compiler-backend-archive-object-test-one-extern-seq
          (compiler-backend-archive-object-test-extern
            archive-global-id
            "stdlib.format/archive-cell"
            (ast.AstType.I64)
            (ast.AstExternAbi.TypeLisp))))]
    [state-archive : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [state-startup : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [state-non-archive : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [startup-syms : (__tl_dyn-array String) (__tl_make-array String 1)]
    (set! (array-ref startup-syms 0) "_tl___tl_mod_init_stdlib_format")
    (be_state.compiler-backend-state-set-archive-runtime!
      state-archive
      true
      false)
    (be_state.compiler-backend-state-set-archive-runtime!
      state-startup
      true
      false)
    (be_state.compiler-backend-state-set-startup-init-symbols!
      state-startup
      startup-syms)
    (compiler-backend-archive-final-object!
      state-archive
      type-bases
      self-contained
      (Windows)
      "main"
      "_tl_stdlib_math_archive_helper")
    (compiler-backend-archive-final-object!
      state-archive
      type-bases
      calls-c
      (Windows)
      "GetStdHandle"
      "")
    (compiler-backend-archive-final-object!
      state-archive
      type-bases
      (ir.clone-compiler-ir-program (& calls-c-tl-alias))
      (Windows)
      "tl_alloc"
      "")
    (compiler-backend-archive-final-object!
      state-archive
      type-bases
      calls-c-tl-alias
      (Linux)
      "tl_alloc"
      "")
    (compiler-backend-archive-final-object!
      state-archive
      type-bases
      calls-c-underscore-tl-alias
      (Windows)
      "_tl_sync_helper"
      "")
    (compiler-backend-archive-final-object!
      state-archive
      type-bases
      calls-c-dunder-tl-alias
      (Windows)
      "__tl_sync_helper"
      "")
    (compiler-backend-archive-final-object!
      state-startup
      type-bases
      (compiler-backend-archive-object-test-main-returning-42
        (ir.compiler-ir-extern-seq-empty))
      (Windows)
      "_tl___tl_mod_init_stdlib_format"
      "")
    (compiler-backend-archive-final-object!
      state-archive
      type-bases
      (ir.clone-compiler-ir-program (& calls-archive))
      (Windows)
      "_tl_stdlib_math_archive_helper"
      "")
    (compiler-backend-archive-final-object!
      state-archive
      type-bases
      (ir.clone-compiler-ir-program (& calls-archive))
      (Linux)
      "_tl_stdlib_math_archive_helper"
      "")
    (compiler-backend-archive-final-object!
      state-archive
      type-bases
      reads-archive-global
      (Windows)
      "_tl_stdlib_format_archive_cell"
      "")
    (compiler-backend-archive-final-object!
      state-archive
      type-bases
      stores-archive-global
      (Windows)
      "_tl_stdlib_format_archive_cell"
      "")
    (compiler-backend-archive-final-object!
      state-non-archive
      type-bases
      calls-archive
      (Windows)
      "_tl_stdlib_math_archive_helper"
      "")
    (backend.compiler-backend-state-release-final-arenas! state-archive)
    (backend.compiler-backend-state-release-final-arenas! state-startup)
    (backend.compiler-backend-state-release-final-arenas! state-non-archive)))

(test
  backend-win64-group-pair-internal-platform-and-seh
  ;; End-to-end Win64 opt2 emission covering:
  ;; - GP-pair RegisterGroup live across an Internal call + matching SEH unwind
  ;; - GP-pair RegisterGroup live across a Platform extern C call + shadow space
  ;; - Indirect closure tail call carrying a Pair
  ;; - Disjoint non-addressable Pairs vs escaping addressable Pair
  (let
    [src : String
      "(defstruct Pair (a i64) (b i64))
(unsafe (extern (ext_c_touch [x : i64]) : i64))
(define (make_pair [x : i64] [y : i64]) : Pair
  (if (< x 0)
    (Pair y x)
    (Pair x y)))
(define (peek_pair [p : (& p Pair)] [n : i64]) : i64
  (if (<= n 0)
    (+ (unsafe (ext_c_touch p.a)) p.b)
    (+ 1 (peek_pair p (- n 1)))))
(define (int_sink [s : Pair] [k : i64]) : i64
  (if (<= k 0)
    (+ s.a s.b)
    (+ 1 (int_sink s (- k 1)))))
(define (w64_int [x1 : i64] [x2 : i64] [y1 : i64] [y2 : i64]) : i64
  (let
    [a : Pair (make_pair x1 x2)]
    [b : Pair (make_pair y1 y2)]
    [n1 : i64 (int_sink a 1)]
    [n2 : i64 (int_sink b n1)]
    (+ n2 (+ a.a (+ a.b (+ b.a b.b))))))
(define (w64_plat [x : i64] [y : i64] [k : i64]) : i64
  (let
    [a : Pair (make_pair x y)]
    [c : i64 (unsafe (ext_c_touch k))]
    (+ c (+ a.a a.b))))
(define (w64_tail [f : (-> Pair i64 i64)] [s : Pair] [k : i64]) : i64
  (f s k))
(define (w64_addr [s : Pair]) : i64
  (let
    [local : Pair s]
    (peek_pair (& local) 2)))
(define keep_make : (-> i64 i64 Pair) make_pair)
(define keep_int : (-> i64 i64 i64 i64 i64) w64_int)
(define keep_plat : (-> i64 i64 i64 i64) w64_plat)
(define keep_tail : (-> (-> Pair i64 i64) Pair i64 i64) w64_tail)
(define keep_addr : (-> Pair i64) w64_addr)
(define (main) : i64
  (+ (w64_int 1 2 3 4)
     (+ (w64_plat 5 6 7)
        (w64_addr (Pair 8 9)))))"]
    (match (compiler-backend-emit-source-opt2-for-target
      src
      (be_state.CompilerBackendTarget.Windows))
      [(Err _)
        (test.assert-true false "Win64 GP-pair end-to-end source must emit")]
      [(Ok asm)
        (let
          [fn-int : String
            (compiler-backend-asm-function-body asm "_tl_w64_int")]
          [fn-plat : String
            (compiler-backend-asm-function-body asm "_tl_w64_plat")]
          [fn-tail : String
            (compiler-backend-asm-function-body asm "_tl_w64_tail")]
          [fn-addr : String
            (compiler-backend-asm-function-body asm "_tl_w64_addr")]
          (test.assert-true
            (and
              (asm-has?
                fn-int
                "call _tl_int_sink"
                "    pushq %r12\n    pushq %r13\n    pushq %r14\n    pushq %r15\n    subq $8, %rsp\n")
              (compiler-backend-win64-row-describes?
                (& asm)
                "_tl_w64_int"
                "    .byte 1, 12, 5, 0\n    .byte 12, 2    # UWOP_ALLOC_SMALL 8\n    .byte 8, 240    # UWOP_PUSH_NONVOL %r15\n    .byte 6, 224    # UWOP_PUSH_NONVOL %r14\n    .byte 4, 208    # UWOP_PUSH_NONVOL %r13\n    .byte 2, 192    # UWOP_PUSH_NONVOL %r12\n"))
            "Win64 Pair live across Internal call must use CSR GP-pair with a matching unwind record")
          (test.assert-true
            (and
              (asm-has?
                fn-plat
                "call ext_c_touch"
                "    pushq %r14\n    pushq %r15\n    subq $40, %rsp\n"
                "addq $40, %rsp\n    popq %r15\n    popq %r14\n    ret")
              (compiler-backend-win64-row-describes?
                (& asm)
                "_tl_w64_plat"
                "    .byte 1, 8, 3, 0\n    .byte 8, 66    # UWOP_ALLOC_SMALL 40\n    .byte 4, 240    # UWOP_PUSH_NONVOL %r15\n    .byte 2, 224    # UWOP_PUSH_NONVOL %r14\n")
              (asm-lacks? fn-plat "pushq %r12" "pushq %r13"))
            "Win64 Pair live across Platform extern call must keep CSR GP-pair and its unwind record")
          (test.assert-true
            (and
              (asm-has? fn-tail "    pushq %r15\n    subq $32, %rsp\n")
              (compiler-backend-win64-row-describes?
                (& asm)
                "_tl_w64_tail"
                "    .byte 1, 6, 2, 0\n    .byte 6, 50    # UWOP_ALLOC_SMALL 32\n    .byte 2, 240    # UWOP_PUSH_NONVOL %r15\n")
              (or (asm-has? fn-tail "jmp *(") (asm-has? fn-tail "call *(")))
            "Win64 indirect tail call carrying Pair must emit valid SEH and closure dispatch")
          (test.assert-true
            (and
              (asm-has? fn-addr "leaq 0(%rsp), " "call _tl_peek_pair")
              (compiler-backend-win64-row-describes?
                (& asm)
                "_tl_w64_addr"
                "    .byte 1, 4, 1, 0\n    .byte 4, 34    # UWOP_ALLOC_SMALL 24\n"))
            "Win64 escaping addressable Pair must emit leaq of its contiguous frame home"))])))

(test
  c60-cold-compact-switch
  (let
    [bases : i64 (ast.ast-node-pool-reader-type-segment-bases)]
    [state-o2 : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [state-o1 : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [index-o2 : be_state.CompilerBackendProgramIndex
      (be_facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
        state-o2
        bases
        (& (ir.compiler-ir-global-seq-empty))
        (& (ir.compiler-ir-function-seq-empty))
        (& (ir.compiler-ir-extern-seq-empty))
        (profile_state.compiler-profile-state-new))]
    [index-o1 : be_state.CompilerBackendProgramIndex
      (be_facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
        state-o1
        bases
        (& (ir.compiler-ir-global-seq-empty))
        (& (ir.compiler-ir-function-seq-empty))
        (& (ir.compiler-ir-extern-seq-empty))
        (profile_state.compiler-profile-state-new))]
    [switch-blocks : ir.CompilerIrBlockList
      (irt.blocks
        "entry:
           switch %0 base 0 [0:c0, 1:c1, 2:c2, 3:c3] default c0 : i64
         c0:
           return 0
         c1:
           return 1
         c2:
           return 2
         c3:
           return 3")]
    (be_state.compiler-backend-state-set-opt-level! state-o2 2)
    (be_state.compiler-backend-state-set-absolute-switch-ok! state-o2 true)
    (be_state.compiler-backend-state-set-opt-level! state-o1 1)
    (be_state.compiler-backend-state-set-absolute-switch-ok! state-o1 true)
    (match (& switch-blocks)
      [(Array seq)
        (test.assert-true
          (be_facts.compiler-backend-compact-switch-blocks?
            bases
            index-o2
            -1
            seq
            true)
          "cold function gets compact .word switch table at -O2 on non-PIC ELF")
        (test.assert-true
          (not
            (be_facts.compiler-backend-compact-switch-blocks?
              bases
              index-o2
              -1
              seq
              false))
          "warm function keeps 2-insn absolute switch table at -O2 on non-PIC ELF")
        (be_state.compiler-backend-state-set-absolute-switch-ok! state-o2 false)
        (test.assert-true
          (be_facts.compiler-backend-compact-switch-blocks?
            bases
            index-o2
            -1
            seq
            false)
          "warm function gets compact .word switch table at -O2 on Win64/PIC")
        (be_state.compiler-backend-state-set-absolute-switch-ok! state-o2 true)
        (test.assert-true
          (not
            (be_facts.compiler-backend-compact-switch-blocks?
              bases
              index-o1
              -1
              seq
              true))
          "cold function skips compact switch table at -O1")
        (be_state.compiler-backend-state-set-absolute-switch-ok! state-o1 false)
        (test.assert-true
          (not
            (be_facts.compiler-backend-compact-switch-blocks?
              bases
              index-o1
              -1
              seq
              false))
          "warm function skips compact switch table at -O1 even on Win64/PIC")])
    (backend.compiler-backend-state-release-final-arenas! state-o2)
    (backend.compiler-backend-state-release-final-arenas! state-o1)))

(test
  c60-compact-switch-bails-on-large-sysv-memory-call-args
  (let
    [bases : i64 (ast.ast-node-pool-reader-type-segment-bases)]
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [big-mem-ty : ast.AstType
      (Struct (ir.compiler-ir-symbol "__tl_internal_abi_mem_s16384__big"))]
    [callee-big : i64 (ir.compiler-ir-test-symbol "take_big_sysv_mem")]
    [callee-small : i64 (ir.compiler-ir-test-symbol "take_small_i64")]
    [fn-big : ir.CompilerIrFunction
      (ir.CompilerIrFunction.Function
        callee-big
        (ir.compiler-ir-param-seq-prepend
          (ir.CompilerIrParam.Param "p" big-mem-ty 0)
          (ir.compiler-ir-param-seq-empty))
        (ast.AstType.I64)
        1
        (ir.compiler-ir-block-list-empty)
        Ordinary
        false)]
    [fn-small : ir.CompilerIrFunction
      (ir.CompilerIrFunction.Function
        callee-small
        (ir.compiler-ir-param-seq-prepend
          (ir.CompilerIrParam.Param "p" (ast.AstType.I64) 0)
          (ir.compiler-ir-param-seq-empty))
        (ast.AstType.I64)
        1
        (ir.compiler-ir-block-list-empty)
        Ordinary
        false)]
    [functions : ir.CompilerIrFunctionSeq
      (ir.compiler-ir-function-seq-prepend
        fn-big
        (ir.compiler-ir-function-seq-prepend
          fn-small
          (ir.compiler-ir-function-seq-empty)))]
    [index : be_state.CompilerBackendProgramIndex
      (be_facts.compiler-backend-program-index-build-with-backend-state-and-profile-state
        state
        bases
        (& (ir.compiler-ir-global-seq-empty))
        (& functions)
        (& (ir.compiler-ir-extern-seq-empty))
        (profile_state.compiler-profile-state-new))]
    [big-direct-blocks : ir.CompilerIrBlockList
      (irt.blocks
        "entry:
           switch %0 base 0 [0:c0, 1:c1, 2:c2, 3:c3] default c0 : i64
         c0:
           %1 = call take_big_sysv_mem(%0) : i64
           return %1
         c1:
           return 1
         c2:
           return 2
         c3:
           return 3")]
    [small-direct-blocks : ir.CompilerIrBlockList
      (irt.blocks
        "entry:
           switch %0 base 0 [0:c0, 1:c1, 2:c2, 3:c3] default c0 : i64
         c0:
           %1 = call take_small_i64(%0) : i64
           return %1
         c1:
           return 1
         c2:
           return 2
         c3:
           return 3")]
    [c-marker-blocks : ir.CompilerIrBlockList
      (irt.blocks
        "entry:
           switch %0 base 0 [0:c0, 1:c1, 2:c2, 3:c3] default c0 : i64
         c0:
           %1 = call_c* %0(%0, 16384, unit) : (-> __tl_internal_abi_mem_s16384__Wide i64)
           return %1
         c1:
           return 1
         c2:
           return 2
         c3:
           return 3")]
    (be_state.compiler-backend-state-set-opt-level! state 2)
    (be_state.compiler-backend-state-set-absolute-switch-ok! state false)
    (match (& big-direct-blocks)
      [(Array seq)
        (test.assert-true
          (not
            (be_facts.compiler-backend-compact-switch-blocks?
              bases
              index
              -1
              seq
              false))
          "compact .word switch bails out when direct callee takes large SysV Memory-class arg")])
    (match (& small-direct-blocks)
      [(Array seq)
        (test.assert-true
          (be_facts.compiler-backend-compact-switch-blocks?
            bases
            index
            -1
            seq
            false)
          "compact .word switch stays enabled when direct callee only takes scalar arg")])
    (match (& c-marker-blocks)
      [(Array seq)
        (test.assert-true
          (not
            (be_facts.compiler-backend-compact-switch-blocks?
              bases
              index
              -1
              seq
              false))
          "compact .word switch bails out when C-ABI call carries large memory-aggregate marker")])
    (backend.compiler-backend-state-release-final-arenas! state)))

(test
  c60-cold-buffer-route-closed-executable-and-reset
  ;; Verify the MIR route with closed-executable? = true at -O2 runs MIR cold
  ;; outlining, prunes unreferenced runtime helpers, and detaches the MIR sink.
  (let
    [src : String
      "(define (cold-sink [a : i64] [b : i64]) (:cold) : i64
         (+ a b))
       (define (cold-a [x : i64] [y : i64]) (:cold) : i64
         (let
           [t0 : i64 (+ (* x 31) 17)]
           [t1 : i64 (+ (* t0 13) y)]
           [t2 : i64 (bit-xor t1 1311768467463790320)]
           [t3 : i64 (cold-sink t2 x)]
           (+ (* (+ t3 19) 7) 11)))
       (define (cold-b [x : i64] [y : i64]) (:cold) : i64
         (let
           [t0 : i64 (+ (* x 31) 17)]
           [t1 : i64 (+ (* t0 13) y)]
           [t2 : i64 (bit-xor t1 1311768467463790320)]
           [t3 : i64 (cold-sink t2 y)]
           (+ (* (+ t3 19) 7) 11)))
       (define (cold-c [x : i64] [y : i64]) (:cold) : i64
         (let
           [t0 : i64 (+ (* x 31) 17)]
           [t1 : i64 (+ (* t0 13) y)]
           [t2 : i64 (bit-xor t1 1311768467463790320)]
           [t3 : i64 (cold-sink t2 (+ x y))]
           (+ (* (+ t3 19) 7) 11)))
       (define (warm-f [x : i64] [y : i64]) : i64
         (let
           [t0 : i64 (+ (* x 31) 17)]
           [t1 : i64 (+ (* t0 13) y)]
           [t2 : i64 (bit-xor t1 1311768467463790320)]
           [t3 : i64 (+ t2 x)]
           (+ (+ t3 t1) 7)))
       (define (main) : i64
         (+ (+ (cold-a 2 3) (cold-b 2 3)) (+ (cold-c 2 3) (warm-f 2 3))))"]
    (match (lower.lower-compiler-source src)
      [(Ok prog spans lower-owner)
        (let
          [state : be_state.CompilerBackendState
            (be_state.compiler-backend-state-new
              (ci.intern-compat-state-capture-active))]
          (be_state.compiler-backend-state-set-opt-level! state 2)
          (be_state.compiler-backend-state-set-closed-link! state true)
          (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
            state
            (ast.ast-node-pool-context-capture-active)
            prog
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendMode.Scalar)
            spans
            true
            false
            (profile_state.compiler-profile-state-new))
            [(Ok unit-out)
              (let
                [asm : String
                  (mir_print.mir-object-unit-print-asm (& unit-out))]
                (test.assert-true
                  (string.contains (& asm) ".Lmir_helper_")
                  "MIR route with closed-executable? runs MIR cold outlining")
                (test.assert-true
                  (not (string.contains (& asm) "tl_arena_poison_enable:"))
                  "MIR route with closed-executable? prunes unreferenced runtime helpers")
                (test.assert-i64-eq
                  (be_state.compiler-backend-state-mir-data-sink-address state)
                  0
                  "MIR route detaches sink after emission"))]
            [(Err diag)
              (test.assert-true
                false
                (cdiag.compiler-diagnostic-message (__tl-box-place diag)))])
          (backend.compiler-backend-state-release-final-arenas! state)
          (lower.compiler-lower-arena-state-release!
            (lower.compiler-lower-state-arenas lower-owner)))]
      [(Err diag)
        (test.assert-true
          false
          (cdiag.compiler-diagnostic-message (__tl-box-place diag)))])))

(test
  c60-rbp-anchor-cold-stage-b-end-to-end
  ;; A (:cold) function with many live locals across calls reserves %rbp out
  ;; of the CSR pool (Stage B) and emits a biased %rbp frame anchor on both
  ;; Linux and Win64 at -O2.
  (let
    [src : String
      "(define (sink [x : i64]) (:cold) : i64 (+ x 1))
       (define (big-cold [a : i64] [b : i64]) (:cold) : i64
         (let
           [v0 : i64 (sink (+ a 0))]   [v1 : i64 (sink (+ b 1))]
           [v2 : i64 (sink (+ a 2))]   [v3 : i64 (sink (+ b 3))]
           [v4 : i64 (sink (+ a 4))]   [v5 : i64 (sink (+ b 5))]
           [v6 : i64 (sink (+ a 6))]   [v7 : i64 (sink (+ b 7))]
           [v8 : i64 (sink (+ a 8))]   [v9 : i64 (sink (+ b 9))]
           [v10 : i64 (sink (+ a 10))] [v11 : i64 (sink (+ b 11))]
           [v12 : i64 (sink (+ a 12))] [v13 : i64 (sink (+ b 13))]
           [v14 : i64 (sink (+ a 14))] [v15 : i64 (sink (+ b 15))]
           [v16 : i64 (sink (+ a 16))] [v17 : i64 (sink (+ b 17))]
           [v18 : i64 (sink (+ a 18))] [v19 : i64 (sink (+ b 19))]
           [v20 : i64 (sink (+ a 20))] [v21 : i64 (sink (+ b 21))]
           [v22 : i64 (sink (+ a 22))] [v23 : i64 (sink (+ b 23))]
           [v24 : i64 (sink (+ a 24))] [v25 : i64 (sink (+ b 25))]
           [v26 : i64 (sink (+ a 26))] [v27 : i64 (sink (+ b 27))]
           [v28 : i64 (sink (+ a 28))] [v29 : i64 (sink (+ b 29))]
           [v30 : i64 (sink (+ a 30))] [v31 : i64 (sink (+ b 31))]
           (+ (+ (+ (+ (+ (+ v0 v1) (+ v2 v3)) (+ (+ v4 v5) (+ v6 v7)))
                    (+ (+ (+ v8 v9) (+ v10 v11)) (+ (+ v12 v13) (+ v14 v15))))
                 (+ (+ (+ (+ v16 v17) (+ v18 v19)) (+ (+ v20 v21) (+ v22 v23)))
                    (+ (+ (+ v24 v25) (+ v26 v27)) (+ (+ v28 v29) (+ v30 v31)))))
              a)))
       (define (main) : i64 (big-cold 3 5))"]
    (match (lower.lower-compiler-source src)
      [(Ok prog spans lower-owner)
        (let
          [state-lin : be_state.CompilerBackendState
            (be_state.compiler-backend-state-new
              (ci.intern-compat-state-capture-active))]
          (be_state.compiler-backend-state-set-opt-level! state-lin 2)
          (match (mir_text.emit-program-with-pools
            state-lin
            (ast.ast-node-pool-context-capture-active)
            prog
            (be_state.CompilerBackendTarget.Linux)
            (be_state.CompilerBackendMode.Scalar)
            spans
            true
            false
            (profile_state.compiler-profile-state-new))
            [(Ok asm)
              (test.assert-true
                (or
                  (string.contains (& asm) "    leaq 112(%rsp), %rbp\n")
                  (string.contains (& asm) "    leaq 128(%rsp), %rbp\n")
                  (string.contains (& asm) "    leaq 240(%rsp), %rbp\n"))
                "Linux (:cold) large-frame function gets biased %rbp anchor at -O2")]
            [(Err diag)
              (test.assert-true
                false
                (cdiag.compiler-diagnostic-message (__tl-box-place diag)))])
          (backend.compiler-backend-state-release-final-arenas! state-lin)
          (lower.compiler-lower-arena-state-release!
            (lower.compiler-lower-state-arenas lower-owner)))]
      [(Err diag)
        (test.assert-true
          false
          (cdiag.compiler-diagnostic-message (__tl-box-place diag)))])
    (match (lower.lower-compiler-source-with-path-mode
      "c60_rbp_anchor_win.tl"
      src
      (backend.compiler-backend-lower-mode-for-target
        (be_state.CompilerBackendTarget.Windows)
        (be_state.CompilerBackendMode.Scalar)))
      [(Ok prog-win spans-win lower-owner-win)
        (let
          [state-win : be_state.CompilerBackendState
            (be_state.compiler-backend-state-new
              (ci.intern-compat-state-capture-active))]
          (be_state.compiler-backend-state-set-opt-level! state-win 2)
          (match (mir_text.emit-program-with-pools
            state-win
            (ast.ast-node-pool-context-capture-active)
            prog-win
            (be_state.CompilerBackendTarget.Windows)
            (be_state.CompilerBackendMode.Scalar)
            spans-win
            true
            false
            (profile_state.compiler-profile-state-new))
            [(Ok asm)
              (test.assert-true
                (or
                  (string.contains (& asm) "    leaq 112(%rsp), %rbp\n")
                  (string.contains (& asm) "    leaq 128(%rsp), %rbp\n")
                  (string.contains (& asm) "    leaq 240(%rsp), %rbp\n"))
                "Win64 (:cold) large-frame function gets biased %rbp anchor at -O2")
              (test.assert-true
                (string.contains (& asm) "UWOP_SET_FPREG %rbp,")
                "Win64 (:cold) biased %rbp anchor lowers to UWOP_SET_FPREG .xdata")]
            [(Err diag)
              (test.assert-true
                false
                (cdiag.compiler-diagnostic-message (__tl-box-place diag)))])
          (backend.compiler-backend-state-release-final-arenas! state-win)
          (lower.compiler-lower-arena-state-release!
            (lower.compiler-lower-state-arenas lower-owner-win)))]
      [(Err diag)
        (test.assert-true
          false
          (cdiag.compiler-diagnostic-message (__tl-box-place diag)))])))

(test
  backend-spilled-addr-of-remat-linux-and-windows
  (let
    [source : String
      "(unsafe (extern (ext_touch [p : (MutPtr i64)] [v : i64]) : i64))
(define (remat_addr_multi [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64]) : i64
  (let [x : i64 (+ a b)]
    [p : (MutPtr i64) (unsafe (ptr-addr-of x))]
    [r0 : i64 (let [v : i64 (+ c d)] (unsafe (ext_touch p v)))]
    [r1 : i64 (let [v : i64 (+ e f)] (unsafe (ext_touch p v)))]
    [r2 : i64 (let [v : i64 (+ r0 r1)] (unsafe (ext_touch p v)))]
    [r3 : i64 (let [v : i64 (+ a c)] (unsafe (ext_touch p v)))]
    [r4 : i64 (let [v : i64 (+ b d)] (unsafe (ext_touch p v)))]
    [r5 : i64 (let [v : i64 (+ c e)] (unsafe (ext_touch p v)))]
    [r6 : i64 (let [v : i64 (+ d f)] (unsafe (ext_touch p v)))]
    (+ (+ (+ a b) (+ c d)) (+ (+ e f) (+ (+ (+ r0 r1) (+ r2 r3)) (+ (+ r4 r5) r6))))))
(define keep0 : (-> i64 i64 i64 i64 i64 i64 i64) remat_addr_multi)
(define (main) : i64 (remat_addr_multi 1 2 3 4 5 6))"]
    [linux-asm : String
      (match (compiler-backend-emit-source-opt2-for-target
        (string.copy (& source))
        (be_state.CompilerBackendTarget.Linux))
        [(Ok asm) asm]
        [(Err _) ""])]
    [win-asm : String
      (match (compiler-backend-emit-source-opt2-for-target
        source
        (be_state.CompilerBackendTarget.Windows))
        [(Ok asm) asm]
        [(Err _) ""])]
    [linux-body : String
      (compiler-backend-asm-function-body linux-asm "_tl_remat_addr_multi")]
    [win-body : String
      (compiler-backend-asm-function-body win-asm "_tl_remat_addr_multi")]
    (test.assert-true
      (and
        (asm-has? linux-body "leaq ")
        (asm-has? win-body "leaq ")
        (compiler-backend-win64-row-describes?
          (& win-asm)
          "_tl_remat_addr_multi"
          "    .byte 1, 14, 7, 0\n    .byte 14, 194    # UWOP_ALLOC_SMALL 104\n    .byte 10, 80    # UWOP_PUSH_NONVOL %rbp\n    .byte 9, 240    # UWOP_PUSH_NONVOL %r15\n    .byte 7, 224    # UWOP_PUSH_NONVOL %r14\n    .byte 5, 208    # UWOP_PUSH_NONVOL %r13\n    .byte 3, 192    # UWOP_PUSH_NONVOL %r12\n    .byte 1, 48    # UWOP_PUSH_NONVOL %rbx\n"))
      "multi-use AddrOf emits valid leaq remat/register code on Linux and Win64 SEH"))
  ;; Direct IR check: each use of the address of a local folds into the memory
  ;; operand, so the address is never computed and has no slot.
  (for [abi (iterator.range 0 2)]
    (let
      [ir-fn : ir.CompilerIrFunction
        (ir.CompilerIrFunction.Function
          (ci.intern "remat_addr_ir")
          (ir.compiler-ir-param-seq-empty)
          (ast.AstType.I64)
          5
          (irt.blocks
            "entry:
             %1 = addr_of %0 storage 1 : i64
             store_ptr %1, 10 : i64
             %2 = load %1 : i64
             %3 = load %1 : i64
             %4 = add %2, %3 : i64
             return %4")
          ir.CompilerIrFunctionAbi.Ordinary
          false)]
      [main-fn : ir.CompilerIrFunction
        (ir.CompilerIrFunction.Function
          (ci.intern "main")
          (ir.compiler-ir-param-seq-empty)
          (ast.AstType.I64)
          0
          (irt.blocks "entry:
          return 0")
          ir.CompilerIrFunctionAbi.Ordinary
          false)]
      [program : ir.CompilerIrProgram
        (ir.CompilerIrProgram.Program
          (ir.compiler-ir-global-seq-empty)
          (ir.compiler-ir-function-seq-prepend
            ir-fn
            (ir.compiler-ir-function-seq1 main-fn))
          (ir.compiler-ir-extern-seq-empty)
          (ir.CompilerIrReturnStorageAuthority.None))]
      [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
      [target : be_state.CompilerBackendTarget
        (if (= abi 0)
          (be_state.CompilerBackendTarget.Linux)
          (be_state.CompilerBackendTarget.Windows))]
      [backend-state : be_state.CompilerBackendState
        (be_state.compiler-backend-state-new
          (ci.intern-compat-state-capture-active))]
      (be_state.compiler-backend-state-set-scalar-registers-enabled!
        backend-state
        false)
      (match (compiler-backend-test-emit-program-with-state
        backend-state
        target
        program
        spans
        true)
        [(Ok asm)
          (let
            [body : String
              (compiler-backend-asm-function-body asm "_tl_remat_addr_ir")]
            (test.assert-true
              (and
                (asm-has?
                  body
                  (if (= abi 0)
                    "    movq $10, -8(%rsp)\n    movq -8(%rsp), %rdx\n"
                    "    movq $10, 0(%rsp)\n    movq 0(%rsp), %rdx\n"))
                (asm-lacks? body "leaq " "    movq %r8, "))
              "a multi-use address of a local folds into its loads and stores"))]
        [(Err _)
          (test.assert-true
            false
            "expected multi-use AddrOf IR emission to succeed")])))
  ;; Regression: the values that spill across the calls must not land in a
  ;; four-word object whose address is taken. A vector store fills it and a
  ;; vector load reads all of it back after the calls.
  (for [abi (iterator.range 0 2)]
    (let
      [ir-fn : ir.CompilerIrFunction
        (ir.CompilerIrFunction.Function
          (ci.intern "stdlib_crypto_v")
          (ir.compiler-ir-param-seq-empty)
          (ast.AstType.I64)
          27
          (irt.blocks
            "entry:
             %4 = addr_of %3 storage 4 : i64
             %26 = splat 7 lanes 4 : i64
             vector_store %4, 0, %26 lanes 4 : i64
             store_ptr %4, 10 : i64
             %5 = call main() : i64
             %6 = call main() : i64
             %7 = call main() : i64
             %8 = call main() : i64
             %9 = call main() : i64
             %10 = call main() : i64
             %11 = call main() : i64
             %12 = call main() : i64
             %13 = add %5, %5 : i64
             %14 = add %13, %6 : i64
             %15 = add %14, %7 : i64
             %16 = add %15, %8 : i64
             %17 = add %16, %9 : i64
             %18 = add %17, %10 : i64
             %19 = add %18, %11 : i64
             %20 = add %19, %12 : i64
             %21 = load %4 : i64
             %22 = add %21, %20 : i64
             %23 = vector_load %4, 0 lanes 4 : i64
             %24 = vector_reduce_sum %23 lanes 4 : i64
             %25 = add %24, %22 : i64
             return %25")
          ir.CompilerIrFunctionAbi.Ordinary
          false)]
      [main-fn : ir.CompilerIrFunction
        (ir.CompilerIrFunction.Function
          (ci.intern "main")
          (ir.compiler-ir-param-seq-empty)
          (ast.AstType.I64)
          0
          (irt.blocks "entry:
          return 0")
          ir.CompilerIrFunctionAbi.Ordinary
          false)]
      [program : ir.CompilerIrProgram
        (ir.CompilerIrProgram.Program
          (ir.compiler-ir-global-seq-empty)
          (ir.compiler-ir-function-seq-prepend
            ir-fn
            (ir.compiler-ir-function-seq1 main-fn))
          (ir.compiler-ir-extern-seq-empty)
          (ir.CompilerIrReturnStorageAuthority.None))]
      [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
      [target : be_state.CompilerBackendTarget
        (if (= abi 0)
          (be_state.CompilerBackendTarget.Linux)
          (be_state.CompilerBackendTarget.Windows))]
      [backend-state : be_state.CompilerBackendState
        (be_state.compiler-backend-state-new
          (ci.intern-compat-state-capture-active))]
      (be_state.compiler-backend-state-set-scalar-registers-enabled!
        backend-state
        false)
      (match (compiler-backend-test-emit-program-with-state
        backend-state
        target
        program
        spans
        true)
        [(Ok asm)
          (let
            [body : String
              (compiler-backend-asm-function-body asm "_tl_stdlib_crypto_v")]
            (test.assert-true
              (and
                (asm-has?
                  body
                  "    leaq 40(%rsp), %r15\n"
                  "    movq $10, (%r15)\n"
                  ;; The spilled values lie below the vector's four words.
                  "    movq %rax, -8(%r15)\n"
                  "    movq %rax, -16(%r15)\n"
                  "    movq %rax, -24(%r15)\n"
                  "    vmovdqu (%r15), %ymm")
                (asm-lacks?
                  body
                  "    movq %rax, (%r15)\n"
                  "    movq %rax, 8(%r15)\n"
                  "    movq %rax, 16(%r15)\n"
                  "    movq %rax, 24(%r15)\n"))
              "spilled values stay out of the four words of an addressed object"))]
        [(Err _)
          (test.assert-true
            false
            "expected vector remat AddrOf IR emission to succeed")]))))

(test
  backend-direct-stack-param-over-16-uses-linux-and-windows
  ;; Direct IR function with >16 vars and >16 body uses of stack-homed incoming
  ;; stack param %6: must still read directly from caller incoming slot without
  ;; a prologue copy into a local spill slot.
  (for [abi (iterator.range 0 2)]
    (let
      [ir-fn : ir.CompilerIrFunction
        (ir.CompilerIrFunction.Function
          (ci.intern "dsp_hot_ir")
          (compiler-backend-direct-stack-params-ir-params8 false)
          (ast.AstType.I64)
          28
          (irt.blocks
            "entry:
             %8 = call ext_sink(%0, %1, %2, %3, %4, %5) : i64
             %9 = add %8, %6 : i64
             %10 = add %9, %6 : i64
             %11 = add %10, %6 : i64
             %12 = add %11, %6 : i64
             %13 = add %12, %6 : i64
             %14 = add %13, %6 : i64
             %15 = add %14, %6 : i64
             %16 = add %15, %6 : i64
             %17 = add %16, %6 : i64
             %18 = add %17, %6 : i64
             %19 = add %18, %6 : i64
             %20 = add %19, %6 : i64
             %21 = add %20, %6 : i64
             %22 = add %21, %6 : i64
             %23 = add %22, %6 : i64
             %24 = add %23, %6 : i64
             %25 = add %24, %6 : i64
             %26 = add %25, %6 : i64
             %27 = add %26, %7 : i64
             return %27")
          ir.CompilerIrFunctionAbi.Ordinary
          false)]
      [main-fn : ir.CompilerIrFunction
        (ir.CompilerIrFunction.Function
          (ci.intern "main")
          (ir.compiler-ir-param-seq-empty)
          (ast.AstType.I64)
          0
          (irt.blocks "entry:
          return 0")
          ir.CompilerIrFunctionAbi.Ordinary
          false)]
      [program : ir.CompilerIrProgram
        (ir.CompilerIrProgram.Program
          (ir.compiler-ir-global-seq-empty)
          (ir.compiler-ir-function-seq-prepend
            ir-fn
            (ir.compiler-ir-function-seq1 main-fn))
          (ir.compiler-ir-extern-seq-empty)
          (ir.CompilerIrReturnStorageAuthority.None))]
      [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
      [target : be_state.CompilerBackendTarget
        (if (= abi 0)
          (be_state.CompilerBackendTarget.Linux)
          (be_state.CompilerBackendTarget.Windows))]
      [backend-state : be_state.CompilerBackendState
        (be_state.compiler-backend-state-new
          (ci.intern-compat-state-capture-active))]
      (be_state.compiler-backend-state-set-scalar-registers-enabled!
        backend-state
        true)
      (match (compiler-backend-test-emit-program-with-state
        backend-state
        target
        program
        spans
        true)
        [(Ok asm)
          (let
            [body : String
              (compiler-backend-asm-function-body asm "_tl_dsp_hot_ir")]
            (test.assert-true
              (and
                (not (string.eq (& body) ""))
                ;; Its slot is read once, into a register that lives across the
                ;; call.
                (asm-has?
                  body
                  "    pushq %r14\n    pushq %r15\n    subq $8, %rsp\n    movq 32(%rsp), %r15\n    movq 40(%rsp), %r14\n")
                (asm-lacks? body "    movq %r15, " "    movq %r14, ")
                (or
                  (= abi 0)
                  (compiler-backend-win64-row-describes?
                    (& asm)
                    "_tl_dsp_hot_ir"
                    "    .byte 1, 8, 3, 0\n    .byte 8, 2    # UWOP_ALLOC_SMALL 8\n    .byte 4, 240    # UWOP_PUSH_NONVOL %r15\n    .byte 2, 224    # UWOP_PUSH_NONVOL %r14\n")))
              "immutable incoming stack param with >16 uses emits cleanly on Linux and Win64 SEH"))]
        [(Err _)
          (test.assert-true false "expected dsp_hot_ir emission to succeed")]))))

(test
  backend-ipra-end-to-end-linux-and-win64
  (let
    [source : String
      "(define (use_leaf [a : i64] [b : i64]) : i64
  (let [k : i64 (+ b 7)]
    (let [r : i64 (add1 a)]
      (+ (+ r b) k))))
(define (use_leaf_f64 [a : i64] [b : i64] [x : f64]) : f64
  (let [y : f64 (+ x 1.0)]
    (let [r : i64 (add1 a)]
      (+ y (+ x (cast (+ r b) : f64))))))
(define (add1 [x : i64]) : i64
  (if (<= x 0)
    1
    (+ (bit-xor x 3) (add1 (- x 1)))))"]
    [linux-res
      (compiler-backend-emit-source-opt2-for-target-and-entry
        (string.copy (& source))
        (be_state.CompilerBackendTarget.Linux)
        false)]
    [win-res
      (compiler-backend-emit-source-opt2-for-target-and-entry
        (string.copy (& source))
        (be_state.CompilerBackendTarget.Windows)
        false)]
    (match linux-res
      [(Ok linux-asm)
        (let
          [fn-use : String
            (compiler-backend-asm-function-body
              (string.copy (& linux-asm))
              "_tl_use_leaf")]
          [fn-flt : String
            (compiler-backend-asm-function-body
              (string.copy (& linux-asm))
              "_tl_use_leaf_f64")]
          [pos-add1 : i64
            (backend.compiler-backend-string-find-from
              (string.copy (& linux-asm))
              "_tl_add1:\n"
              0)]
          [pos-use : i64
            (backend.compiler-backend-string-find-from
              (string.copy (& linux-asm))
              "_tl_use_leaf:\n"
              0)]
          (test.assert-true
            (and (>= pos-add1 0) (>= pos-use 0) (< pos-add1 pos-use))
            "bottom-up SCC emits callee _tl_add1 before caller _tl_use_leaf on Linux")
          (test.assert-true
            (and
              (asm-has? fn-use "    call _tl_add1\n")
              (asm-lacks? fn-use "    pushq %rbx\n")
              (asm-lacks? fn-use "    pushq %r12\n")
              (asm-lacks? fn-use "    pushq %r13\n"))
            "Linux use_leaf keeps live params in untouched caller-saved regs with zero CSR saves")
          (test.assert-true
            (and
              (asm-has? fn-flt "    call _tl_add1\n")
              (asm-lacks? fn-flt "    movsd %xmm0, -")
              (asm-lacks? fn-flt "    pushq %rbx\n"))
            "Linux use_leaf_f64 keeps live f64 in %xmm0 across int-only add1 call with zero spills"))]
      [(Err _) (test.assert-true false "IPRA emit failed")])
    (match win-res
      [(Ok win-asm)
        (let
          [fn-use : String
            (compiler-backend-asm-function-body
              (string.copy (& win-asm))
              "_tl_use_leaf")]
          [fn-flt : String
            (compiler-backend-asm-function-body
              (string.copy (& win-asm))
              "_tl_use_leaf_f64")]
          (test.assert-true
            (and
              (asm-has? fn-use "    call _tl_add1\n")
              (asm-lacks? fn-use "    pushq %rbx\n")
              (asm-lacks? fn-use "    pushq %r12\n")
              (asm-lacks? fn-use "    pushq %r13\n"))
            "Win64 use_leaf keeps live params in untouched caller-saved regs with zero CSR saves")
          (test.assert-true
            (and
              (asm-has? fn-flt "    call _tl_add1\n")
              (asm-lacks? fn-flt ".seh_savexmm")
              (asm-lacks? fn-flt "    movsd %xmm0, -"))
            "Win64 use_leaf_f64 keeps live f64 in volatile %xmm0 across int-only add1 without .seh_savexmm"))]
      [(Err _) (test.assert-true false "IPRA emit failed")])))

(test
  backend-linux-exit-group-entry
  (match (mir_text.emit-source "(define (main) : i64 42)")
    [(Err _) (test.assert-true false "Linux main emission failed")]
    [(Ok asm)
      (test.assert-true
        (and
          (asm-has?
            asm
            "    call main\n    movq %rax, %rdi\n    movl $231, %eax\n    syscall\n")
          (asm-lacks?
            asm
            "    call main\n    movq %rax, %rdi\n    movl $60, %eax\n    syscall\n"))
        "_tl_start exits via exit_group (231) after main returns")]))

(test
  backend-c-export-bool-and-struct-abi
  ;; Raw IR defense-in-depth: a c-export function with a Bool param narrows its
  ;; incoming register to the low byte on both Linux and Win64.
  (let
    [make-raw-bool
      (lambda () : ir.CompilerIrProgram
        (let
          [provided : ir.CompilerIrExtern
            (Extern
              (compiler-backend-test-symbol "raw_bool")
              (compiler-backend-test-symbol "raw_bool")
              "raw_bool"
              (ast.ast-ty-func (compiler-backend-type-list-of "b") (& (I64)))
              (C)
              (compiler-backend-test-symbol "raw_bool_c")
              (ast.ast-extern-link-input-list-new)
              true
              (ir.CompilerIrReturnStorage.None)
              false
              (ir.CompilerIrGlobalStorage.Word)
              false)]
          (Program
            (ir.compiler-ir-global-seq-empty)
            (ir.compiler-ir-function-seq-prepend
              (irt.func
                "function @raw_bool(x=%0:bool) -> i64 vars 2 {
          entry:
            branch %0, t, f
          t:
            return 1
          f:
            return 0
          }")
              (ir.compiler-ir-function-seq-prepend
                (irt.func
                  "function @main() -> i64 vars 1 {
            entry:
              return 0
            }")
                (ir.compiler-ir-function-seq-empty)))
            (ir.compiler-ir-extern-seq1 provided)
            (ir.CompilerIrReturnStorageAuthority.None))))]
    (match (mir_text.emit-program-target-with-mode
      (make-raw-bool)
      (be_state.CompilerBackendTarget.Linux)
      (Scalar)
      (ir.compiler-source-spans-empty)
      false)
      [(Err _) (test.assert-true false "raw bool Linux emit failed")]
      [(Ok asm)
        (test.assert-true
          (asm-has?
            (compiler-backend-asm-function-body asm "raw_bool_c")
            "    movzbl %dil, %edi\n")
          "raw IR Linux c-export narrows incoming Bool register via movzbl")])
    (match (mir_text.emit-program-target-with-mode
      (make-raw-bool)
      (be_state.CompilerBackendTarget.Windows)
      (Scalar)
      (ir.compiler-source-spans-empty)
      false)
      [(Err _) (test.assert-true false "raw bool Win64 emit failed")]
      [(Ok asm)
        (test.assert-true
          (asm-has?
            (compiler-backend-asm-function-body asm "raw_bool_c$typelisp")
            "    movzbl %cl, %ecx\n")
          "raw IR Win64 c-export narrows incoming Bool register via movzbl")]))
  ;; End-to-end Win64 C-ABI export shapes + COFF assembly + SEH unwind.
  (let
    [src : String
      "(defstruct F2 (:repr c) (a f32) (b f32))
(defstruct S3 (:repr c) (a u8) (b u8) (c u8))
(defstruct S16 (:repr c) (a i64) (b i64))
(defstruct D2 (:repr c) (a f64) (b f64))
(define (w-bool [x : bool]) (:export-symbol \"w_bool\") : i64 (if x 1 0))
(define (w-f2-snd [v : F2]) (:export-symbol \"w_f2_snd\") : f32 v.b)
(define (w-f2-mk [x : f32]) (:export-symbol \"w_f2_mk\") : F2 (F2 x (+ x 1.0)))
(define (w-s3-mk [x : u8]) (:export-symbol \"w_s3_mk\") : S3 (S3 x x x))
(define (w-s16-snd [v : S16]) (:export-symbol \"w_s16_snd\") : i64 v.b)
(define (w-d2-mk [x : f64]) (:export-symbol \"w_d2_mk\") : D2 (D2 x (+ x 1.0)))
(define (w-many [a : i64] [b : f64] [c : bool] [d : F2] [e : bool] [f : f64] [g : S16]) (:export-symbol \"w_many\") : D2 (D2 (+ b f (cast (+ a g.a (if c 1 0) (if e 2 0)) : f64)) (cast (+ d.a d.b) : f64)))
(define (main) : i64 0)"]
    (match (compiler-backend-emit-source-opt2-for-target-and-entry
      (string.copy (& src))
      (be_state.CompilerBackendTarget.Windows)
      false)
      [(Err _) (test.assert-true false "Win64 C-ABI export emit failed")]
      [(Ok asm)
        (let
          [fn-bool
            (compiler-backend-asm-function-body
              (string.copy (& asm))
              "w_bool$typelisp")]
          [fn-f2-snd
            (compiler-backend-asm-function-body
              (string.copy (& asm))
              "w_f2_snd$typelisp")]
          [fn-s16-snd
            (compiler-backend-asm-function-body
              (string.copy (& asm))
              "w_s16_snd$typelisp")]
          [fn-d2-mk
            (compiler-backend-asm-function-body
              (string.copy (& asm))
              "w_d2_mk$typelisp")]
          [fn-many
            (compiler-backend-asm-function-body (string.copy (& asm)) "w_many")]
          (test.assert-true
            (and
              (or
                (asm-has? fn-bool "testb %cl, %cl")
                (asm-has? fn-bool "movzbl %cl,"))
              (asm-lacks? fn-bool "cmpq $0, %rcx"))
            "Win64 w_bool tests low byte only")
          (test.assert-true
            (and
              (asm-has? fn-f2-snd "%rcx")
              (asm-lacks? fn-f2-snd "movsd %xmm0,"))
            "Win64 8B all-float F2 arrives in %rcx GPR")
          (test.assert-true
            (asm-has? fn-s16-snd "movq 8(%rcx), %rax")
            "Win64 16B S16 arrives by pointer in %rcx")
          (test.assert-true
            (and
              (asm-has? fn-d2-mk "%xmm1")
              (asm-has? fn-d2-mk "movq %rcx, %rax"))
            "Win64 16B D2 return uses hidden ptr %rcx returned in %rax and arg in %xmm1")
          (test.assert-true
            (and
              (asm-has?
                fn-many
                "    pushq %rsi\n    pushq %rdi\n    subq $24, %rsp\n"
                "call w_many$typelisp")
              (compiler-backend-win64-row-describes?
                (& asm)
                "w_many"
                "    .byte 1, 6, 3, 0\n    .byte 6, 34    # UWOP_ALLOC_SMALL 24\n    .byte 2, 112    # UWOP_PUSH_NONVOL %rdi\n    .byte 1, 96    # UWOP_PUSH_NONVOL %rsi\n"))
            "Win64 >4-arg struct/bool export emits dedicated SEH bridge"))])
    (match (source_tests.assemble-source-for-target src (Windows))
      [(Err _)
        (test.assert-true false "Win64 C-ABI export COFF assemble failed")]
      [(Ok obj)
        (test.assert-true
          (and
            (final_tests.coff-defined-symbol-once? (& obj) "w_bool")
            (final_tests.coff-defined-symbol-once? (& obj) "w_f2_snd")
            (final_tests.coff-defined-symbol-once? (& obj) "w_f2_mk")
            (final_tests.coff-defined-symbol-once? (& obj) "w_s3_mk")
            (final_tests.coff-defined-symbol-once? (& obj) "w_s16_snd")
            (final_tests.coff-defined-symbol-once? (& obj) "w_d2_mk")
            (final_tests.coff-defined-symbol-once? (& obj) "w_many")
            (string.contains
              (& obj)
              (final_tests.bytes-from-hex "010603000622027001600000")))
          "all Win64 C-ABI export symbols and >4-arg SEH unwind codes assemble cleanly to COFF")])))

(define (compiler-backend-test-i64-fn-type) : ast.AstType
  (ast.ast-ty-func (ast.ast-type-list-new) (& (ast.AstType.I64))))

(define (compiler-backend-test-extern-row
  [name : String]
  [abi : ast.AstExternAbi]
  [link-symbol : String]
  [provided : bool]
  [ty : ast.AstType]) : ir.CompilerIrExtern
  (let
    [name-id : i64 (ci.intern (string.copy (& name)))]
    [link-id : i64 (ci.intern link-symbol)]
    (ir.CompilerIrExtern.Extern
      name-id
      name-id
      name
      ty
      abi
      link-id
      (ast.ast-extern-link-input-list-new)
      provided
      (ir.CompilerIrReturnStorage.None)
      false
      (ir.CompilerIrGlobalStorage.Word)
      false)))

(define (compiler-backend-test-exported-fn [name : String]) : ir.CompilerIrFunction
  (Function
    (ci.intern name)
    (ir.compiler-ir-param-seq-empty)
    (I64)
    0
    (ir.compiler-ir-blocks
      (ir.CompilerIrBlock.Block
        (ir.compiler-ir-label "entry")
        (compiler-backend-test-instr-seq-prepend
          (Return (Some (I64 123)))
          (ir.compiler-ir-instr-seq-empty))))
    Ordinary
    false))

(define (compiler-backend-test-native-symbol-error-contains?
  [res : be_state.ResultCompilerBackend]
  [needle : (& str)]) : bool
  (match res
    [(Err diag)
      (and
        (string.eq
          (cdiag.compiler-diagnostic-code-or-empty (__tl-box-place diag))
          "E0720")
        (string.contains
          (cdiag.compiler-diagnostic-message (__tl-box-place diag))
          needle))]
    [(Ok _) false]))

(define (compiler-backend-test-override-archive-program) : ir.CompilerIrProgram
  (let
    [fn-ty : ast.AstType (compiler-backend-test-i64-fn-type)]
    (Program
      (ir.compiler-ir-global-seq-empty)
      (ir.compiler-ir-function-seq-prepend
        (compiler-backend-test-main-function)
        (ir.compiler-ir-function-seq1
          (compiler-backend-test-exported-fn "replace")))
      (ir.compiler-ir-extern-seq2
        (compiler-backend-test-extern-row
          "replace"
          (ast.AstExternAbi.C)
          "tl_oob_abort"
          true
          fn-ty)
        (compiler-backend-test-extern-row
          "stdlib.runtime/oob-abort"
          (ast.AstExternAbi.TypeLisp)
          "tl_oob_abort$typelisp"
          false
          fn-ty))
      (ir.CompilerIrReturnStorageAuthority.None))))

(define (compiler-backend-test-dup-archive-program
  [first : String]
  [second : String]) : ir.CompilerIrProgram
  (let
    [fn-ty : ast.AstType (compiler-backend-test-i64-fn-type)]
    (Program
      (ir.compiler-ir-global-seq-empty)
      (ir.compiler-ir-function-seq1 (compiler-backend-test-main-function))
      (ir.compiler-ir-extern-seq2
        (compiler-backend-test-extern-row
          "pkg_a/exp"
          (ast.AstExternAbi.TypeLisp)
          first
          false
          fn-ty)
        (compiler-backend-test-extern-row
          "pkg_b/exp"
          (ast.AstExternAbi.TypeLisp)
          second
          false
          fn-ty))
      (ir.CompilerIrReturnStorageAuthority.None))))

(define (compiler-backend-test-same-archive-program) : ir.CompilerIrProgram
  (let
    [fn-ty : ast.AstType (compiler-backend-test-i64-fn-type)]
    (Program
      (ir.compiler-ir-global-seq-empty)
      (ir.compiler-ir-function-seq1 (compiler-backend-test-main-function))
      (ir.compiler-ir-extern-seq2
        (compiler-backend-test-extern-row
          "pkg_a/exp"
          (ast.AstExternAbi.TypeLisp)
          "same_pkg_sym$typelisp"
          false
          fn-ty)
        (compiler-backend-test-extern-row
          "pkg_a/exp"
          (ast.AstExternAbi.TypeLisp)
          "same_pkg_sym$typelisp"
          false
          fn-ty))
      (ir.CompilerIrReturnStorageAuthority.None))))

(define (compiler-backend-test-c-abi-extern-ok-program) : ir.CompilerIrProgram
  (let
    [fn-ty : ast.AstType (compiler-backend-test-i64-fn-type)]
    (Program
      (ir.compiler-ir-global-seq-empty)
      (ir.compiler-ir-function-seq-prepend
        (compiler-backend-test-main-function)
        (ir.compiler-ir-function-seq1
          (compiler-backend-test-exported-fn "exported_entry")))
      (ir.compiler-ir-extern-seq4
        (compiler-backend-test-extern-row
          "exported_entry"
          (ast.AstExternAbi.C)
          "c_export_addr_take"
          true
          fn-ty)
        (compiler-backend-test-extern-row
          "exported_entry_ptr"
          (ast.AstExternAbi.C)
          "c_export_addr_take"
          false
          (ast.AstType.I64))
        (compiler-backend-test-extern-row
          "pkg_a/shared_c"
          (ast.AstExternAbi.TypeLisp)
          "archive_c_alias$typelisp"
          false
          fn-ty)
        (compiler-backend-test-extern-row
          "user_c_alias"
          (ast.AstExternAbi.C)
          "archive_c_alias"
          false
          fn-ty))
      (ir.CompilerIrReturnStorageAuthority.None))))

(define (compiler-backend-test-shared-non-export-archive-program) : ir.CompilerIrProgram
  (let
    [fn-ty : ast.AstType (compiler-backend-test-i64-fn-type)]
    (Program
      (ir.compiler-ir-global-seq-empty)
      (ir.compiler-ir-function-seq1 (compiler-backend-test-main-function))
      (ir.compiler-ir-extern-seq2
        (compiler-backend-test-extern-row
          "stdlib.crypto_secret/close-fixed"
          (ast.AstExternAbi.TypeLisp)
          "_tl_stdlib_crypto_secret_stdlib_crypto_secret_close_fixed"
          false
          fn-ty)
        (compiler-backend-test-extern-row
          "stdlib.crypto_secret/close-fixed-cleanup"
          (ast.AstExternAbi.TypeLisp)
          "_tl_stdlib_crypto_secret_stdlib_crypto_secret_close_fixed"
          false
          fn-ty))
      (ir.CompilerIrReturnStorageAuthority.None))))

(define (compiler-backend-test-c-abi-alias-ok-program) : ir.CompilerIrProgram
  (let
    [fn-ty : ast.AstType (compiler-backend-test-i64-fn-type)]
    (Program
      (ir.compiler-ir-global-seq-empty)
      (ir.compiler-ir-function-seq1 (compiler-backend-test-main-function))
      (ir.compiler-ir-extern-seq2
        (compiler-backend-test-extern-row
          "c_alias_a"
          (ast.AstExternAbi.C)
          "shared_c_extern"
          false
          fn-ty)
        (compiler-backend-test-extern-row
          "c_alias_b"
          (ast.AstExternAbi.C)
          "shared_c_extern"
          false
          fn-ty))
      (ir.CompilerIrReturnStorageAuthority.None))))

(test
  compiler-backend-archive-extern-symbol-ownership
  (cbi.compiler-builtin-reset!)
  (cbi.compiler-builtin-initialize-for-parse!)
  (test.assert-true
    (and
      (cabi.compiler-abi-c-export-body-symbol? "tl_oob_abort$typelisp")
      (not (cabi.compiler-abi-c-export-body-symbol? "$typelisp"))
      (not
        (cabi.compiler-abi-c-export-body-symbol?
          "_tl_stdlib_crypto_secret_stdlib_crypto_secret_close_fixed"))
      (not (cabi.compiler-abi-c-export-body-symbol? "entry$typelisp_more")))
    "compiler-abi-c-export-body-symbol? matches non-empty $typelisp export body symbols only")
  (let
    [wrapped : String
      (cabi.compiler-abi-wrapped-c-export-body-symbol "_tl_p_$f" "p_f")]
    (test.assert-true
      (and
        (string.eq (& (cabi.compiler-abi-c-export-symbol (& wrapped))) "p_f")
        (string.eq (& (cabi.compiler-abi-c-export-symbol "p_f$typelisp")) "p_f")
        (string.eq (& (cabi.compiler-abi-c-export-symbol "_tl_p_f")) "")
        (string.eq
          (&
            (cabi.compiler-abi-internal-link-symbol
              (Linux)
              (string.copy (& wrapped))))
          "_tl_p_$f")
        (string.eq
          (&
            (cabi.compiler-abi-internal-link-symbol
              (Windows)
              (string.copy (& wrapped))))
          "_tl_p_$f"))
      "a wrapped export's link text names its C symbol and resolves to its body"))
  (test.assert-true
    (compiler-backend-test-native-symbol-error-contains?
      (mir_text.emit-program-for-target
        (compiler-backend-test-override-archive-program)
        (be_state.CompilerBackendTarget.Linux))
      "backend: extern symbol collides with emitted symbol tl_oob_abort")
    "Linux rejects provided export colliding with hydrated TypeLisp-ABI archive extern")
  (test.assert-true
    (compiler-backend-test-native-symbol-error-contains?
      (mir_text.emit-program-for-target
        (compiler-backend-test-override-archive-program)
        (be_state.CompilerBackendTarget.Windows))
      "backend: extern symbol collides with emitted symbol tl_oob_abort$typelisp")
    "Windows rejects provided export colliding with hydrated TypeLisp-ABI archive extern")
  ;; Plain and wrapped exports of one C symbol, in each order.
  (for [pair (iterator.range 0 4)]
    (let
      [first : String
        (if (< pair 2)
          "dup_pkg_sym$typelisp"
          "_tl_pkg_a_exp$dup_pkg_sym$typelisp")]
      [second : String
        (if (= (% pair 2) 0)
          "dup_pkg_sym$typelisp"
          "_tl_pkg_b_exp$dup_pkg_sym$typelisp")]
      (test.assert-true
        (compiler-backend-test-native-symbol-error-contains?
          (mir_text.emit-program-for-target
            (compiler-backend-test-dup-archive-program
              (string.copy (& first))
              (string.copy (& second)))
            (be_state.CompilerBackendTarget.Linux))
          "backend: duplicate extern symbol dup_pkg_sym")
        "Linux rejects two archive exports of one C symbol")
      (test.assert-true
        (compiler-backend-test-native-symbol-error-contains?
          (mir_text.emit-program-for-target
            (compiler-backend-test-dup-archive-program
              (string.copy (& first))
              (string.copy (& second)))
            (be_state.CompilerBackendTarget.Windows))
          "backend: duplicate extern symbol dup_pkg_sym$typelisp")
        "Windows rejects two archive exports of one C symbol")))
  (test.assert-true
    (match (mir_text.emit-program-for-target
      (compiler-backend-test-shared-non-export-archive-program)
      (be_state.CompilerBackendTarget.Linux))
      [(Ok _) true]
      [(Err _) false])
    "Linux allows distinct TypeLisp-ABI externs sharing a non-$typelisp module-qualified archive symbol")
  (test.assert-true
    (match (mir_text.emit-program-for-target
      (compiler-backend-test-shared-non-export-archive-program)
      (be_state.CompilerBackendTarget.Windows))
      [(Ok _) true]
      [(Err _) false])
    "Windows allows distinct TypeLisp-ABI externs sharing a non-$typelisp module-qualified archive symbol")
  (test.assert-true
    (match (mir_text.emit-program-for-target
      (compiler-backend-test-same-archive-program)
      (be_state.CompilerBackendTarget.Linux))
      [(Ok _) true]
      [(Err _) false])
    "Linux allows repeated TypeLisp-ABI archive extern with identical name-id")
  (test.assert-true
    (match (mir_text.emit-program-for-target
      (compiler-backend-test-same-archive-program)
      (be_state.CompilerBackendTarget.Windows))
      [(Ok _) true]
      [(Err _) false])
    "Windows allows repeated TypeLisp-ABI archive extern with identical name-id")
  (test.assert-true
    (match (mir_text.emit-program-for-target
      (compiler-backend-test-c-abi-extern-ok-program)
      (be_state.CompilerBackendTarget.Linux))
      [(Ok _) true]
      [(Err _) false])
    "Linux preserves C-ABI externs and data-extern C-export address takes")
  (test.assert-true
    (match (mir_text.emit-program-for-target
      (compiler-backend-test-c-abi-extern-ok-program)
      (be_state.CompilerBackendTarget.Windows))
      [(Ok _) true]
      [(Err _) false])
    "Windows preserves C-ABI externs and data-extern C-export address takes")
  (test.assert-true
    (match (mir_text.emit-program-for-target
      (compiler-backend-test-c-abi-alias-ok-program)
      (be_state.CompilerBackendTarget.Linux))
      [(Ok _) true]
      [(Err _) false])
    "Linux preserves distinct C-ABI extern aliases sharing a link symbol")
  (test.assert-true
    (match (mir_text.emit-program-for-target
      (compiler-backend-test-c-abi-alias-ok-program)
      (be_state.CompilerBackendTarget.Windows))
      [(Ok _) true]
      [(Err _) false])
    "Windows preserves distinct C-ABI extern aliases sharing a link symbol")
  (test.assert-true
    (compiler-backend-export-symbol-fixed-fault-ok?)
    "standalone fixed-fault export-symbol test stays valid")
  (test.assert-true
    (compiler-backend-export-symbol-abort-string-ok?)
    "standalone abort-string export-symbol test stays valid"))

(test
  backend-select-minmax-coalesce-and-xmm-loop-shadow
  ;; Coalesced float Select emits direct `minss`/`maxss` into the destination
  ;; register without `%xmm0` scratch bounce while keeping AT&T `minss s, d`
  ;; (s = on-false, d = on-true) NaN/-0.0 semantics intact, and XMM loop-region
  ;; shadow programs assemble cleanly for both Linux and Windows targets.
  (let
    [prog : ir.CompilerIrProgram
      (irt.program
        "function @f32_minmax(a=%0:f32, b=%1:f32, c=%2:f32) -> f32 vars 10 {
entry:
  %3 = add %0, %1 : f32
  %4 = sub %0, %2 : f32
  %5 = lt %3, %4 : f32
  %6 = select %5, %3, %4 lanes 0 : f32
  %7 = lt %6, %2 : f32
  %8 = select %7, %2, %6 lanes 0 : f32
  %9 = add %8, %1 : f32
  return %9
}
function @main(a=%0:f32, b=%1:f32, c=%2:f32) -> i64 vars 4 {
entry:
  %3 = call @f32_minmax(%0, %1, %2) : f32
  return 0
}")]
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
    [st-lin : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [st-win : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [_
      (be_state.compiler-backend-state-set-scalar-registers-enabled!
        st-lin
        true)]
    [_
      (be_state.compiler-backend-state-set-scalar-registers-enabled!
        st-win
        true)]
    [res-lin
      (compiler-backend-test-emit-program-with-state
        st-lin
        (be_state.CompilerBackendTarget.Linux)
        (& prog)
        (& spans)
        false)]
    [res-win
      (compiler-backend-test-emit-program-with-state
        st-win
        (be_state.CompilerBackendTarget.Windows)
        (& prog)
        (& spans)
        false)]
    (match res-lin
      [(Err d)
        (test.assert-true
          false
          (cdiag.compiler-diagnostic-message (& (deref d))))]
      [(Ok text)
        (let
          [body (compiler-backend-asm-function-body text "_tl_f32_minmax")]
          (test.assert-true
            (asm-has? body "minss %xmm")
            "float min Select lowers to direct register-to-register minss")
          (test.assert-true
            (asm-has? body "maxss %xmm")
            "float max Select lowers to direct register-to-register maxss")
          (test.assert-true
            (and
              (asm-lacks? body "minss %xmm0,")
              (asm-lacks? body "maxss %xmm0,")
              (asm-lacks? body "movss %xmm0, %xmm"))
            "coalesced float minss/maxss avoids %xmm0 scratch bounce")
          (test.assert-true
            (match (source_tests.assemble-for-target
              (& text)
              (be_state.CompilerBackendTarget.Linux))
              [(Ok _) true]
              [(Err _) false])
            "Linux float minmax asm assembles cleanly"))])
    (match res-win
      [(Err d)
        (test.assert-true
          false
          (cdiag.compiler-diagnostic-message (& (deref d))))]
      [(Ok text)
        (test.assert-true
          (match (source_tests.assemble-for-target
            (& text)
            (be_state.CompilerBackendTarget.Windows))
            [(Ok _) true]
            [(Err _) false])
          "Windows float minmax asm assembles cleanly")])))

;; The only returning calls in `fill` are the `foreach` body's `SpmdCall`s. They
;; are what allows a shared copy thunk: the pre-emission scan counts the two
;; same-sized copies, and the emitter may turn each into a `call`, only in a
;; function that already has a returning call. The remainder keeps the loop out of the
;; gangs, which would copy `leaf` and have no call.
(define compiler-backend-spmd-call-copy-thunk-source : String
  "(defstruct Wide
  (a i64)
  (b i64)
  (c i64)
  (d i64)
  (e i64)
  (f i64)
  (g i64)
  (h i64)
  (i i64)
  (j i64))
(define (leaf [x : i64] [k : i64]) : i64
  (+ (+ (+ (+ (+ (+ (+ x k) 1) 2) 3) 4) 5) (% x 3)))
(define (fill
  [x : (&mut x Wide)]
  [y : (& y Wide)]
  [u : (&mut u Wide)]
  [v : (& v Wide)]
  [out : (&mut out (__tl_dyn-array i64))]
  [n : i64]) : unit
  (begin
    (set! (deref x) (deref y))
    (set! (deref u) (deref v))
    (foreach ([i : i64 0 n]) (set! (array-ref out i) (leaf i n)))))
(define (main) : i64
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 13)]
    [p : Wide (Wide 1 2 3 4 5 6 7 8 9 10)]
    [q : Wide (Wide 0 0 0 0 0 0 0 0 0 0)]
    [r : Wide (Wide 0 0 0 0 0 0 0 0 0 0)]
    (begin
      (fill (&mut q) (& p) (&mut r) (& p) (&mut out) 13)
      (array-ref out 3))))")

(define (compiler-backend-spmd-call-copy-thunk-calls
  [target : be_state.CompilerBackendTarget]) : i64
  (match (compiler-backend-emit-source-avx2-for-target-and-level
    (string.copy (& compiler-backend-spmd-call-copy-thunk-source))
    target
    2)
    [(Ok asm)
      (let
        [body : String (compiler-backend-asm-function-body asm "_tl_fill")]
        (if (and
          (asm-has? body "    call _tl_f0\n")
          (asm-lacks? body "    call _tl_leaf\n"))
          (test_support.compiler-backend-string-count
            body
            "    call tl_copy_chunks_0\n")
          -2))]
    [(Err _) -1]))

(test
  compiler-backend-spmd-call-allows-copy-thunks
  (cbi.compiler-builtin-reset!)
  (cbi.compiler-builtin-initialize-for-parse!)
  (test.assert-i64-eq
    (compiler-backend-spmd-call-copy-thunk-calls (Linux))
    2
    "Linux: both copies beside an SpmdCall call the shared thunk")
  (test.assert-i64-eq
    (compiler-backend-spmd-call-copy-thunk-calls (Windows))
    2
    "Windows: both copies beside an SpmdCall call the shared thunk"))

(test
  compiler-backend-preemit-fused-scan-invariants
  (cbi.compiler-builtin-reset!)
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [program : ir.CompilerIrProgram
      (irt.program
        "function @tail_copy(a=%0:i64, b=%1:i64) -> i64 vars 2 {
entry:
  copy_bytes %0, %1, 64
  tailcall leaf() : i64
}
function @copy_before_call(a=%0:i64, b=%1:i64) -> i64 vars 3 {
entry:
  copy_bytes %0, %1, 64
  copy_bytes %0, %1, 96
  %2 = call leaf() : i64
  return %2
}
function @with_switch(x=%0:i64) -> i64 vars 1 {
entry:
  switch %0 base 0 [0:c0, 1:c1] default c1 : i64
c0:
  return 10
c1:
  return 20
}
function @leaf() -> i64 vars 0 {
entry:
  return 7
}")]
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (backend.compiler-backend-copy-thunks-reset! state)
    (match program
      [(Program globals functions externs _)
        (let
          [preemit : be_data.CompilerBackendPreemitPlan
            (be_data.compiler-backend-preemit-plan-and-collections
              state
              (& globals)
              (&mut functions)
              (& externs))]
          (test.assert-i64-eq
            (be_copy.compiler-backend-copy-thunk-size-count state 64)
            1
            "fused scan counts CopyBytes before a returning call and skips tail-call-only functions")
          (test.assert-i64-eq
            (be_copy.compiler-backend-copy-thunk-size-count state 96)
            1
            "fused scan flushes multiple pending CopyBytes buckets when a returning call follows")
          (test.assert-i64-eq
            (array-length preemit.collections.switch-functions)
            1
            "fused scan records only functions containing Switch/TotalEnumSwitch")
          (test.assert-i64-eq
            (array-ref preemit.collections.switch-functions 0)
            2
            "fused scan records the exact index of the switch-bearing function")
          (test.assert-true
            (and
              (not preemit.collections.has-spmd-private)
              (not preemit.collections.has-spmd-call))
            "ordinary program reports neither SpmdPrivate nor SpmdCall"))]))
  ;; Malformed SpmdCall in a program with 0 SpmdPrivate functions must still
  ;; be detected by the fused scan and diagnosed by backend validation.
  (let
    [callee : i64 (ci.intern "missing_spmd_helper")]
    [params : ir.CompilerIrSpmdPrivateParamSeq
      (ir.compiler-ir-spmd-private-param-seq-with-capacity 1)]
    (ir.compiler-ir-spmd-private-param-seq-push!
      (&mut params)
      (ir.CompilerIrSpmdPrivateParam.Param
        0
        (ir.CompilerIrSpmdPrivateParamRole.ActiveMask)
        (Bool)))
    (let
      [abi : ir.CompilerIrSpmdPrivateAbi
        (ir.CompilerIrSpmdPrivateAbi
          (ir.CompilerIrSpmdPrivateAbiSchema.V1)
          callee
          (ir.CompilerIrSpmdBackend.Scalar)
          1
          params
          (ir.CompilerIrSpmdPrivateIndex.None)
          (ir.CompilerIrSpmdPrivateResult.Unit))]
      [payload : ir.CompilerIrInstrSpmdCallPayload
        (ir.CompilerIrInstrSpmdCallPayload
          callee
          (ir.CompilerIrSpmdBackend.Scalar)
          1
          (Bool true)
          (ir.compiler-ir-spmd-call-arg-seq-empty)
          (ir.CompilerIrSpmdCallResult.Unit)
          (ir.compiler-ir-spmd-call-origin-private abi))]
      [main-fn : ir.CompilerIrFunction
        (Function
          cbi.compiler-builtin-id-fix-main
          (ir.compiler-ir-param-seq-empty)
          (I64)
          2
          (ir.compiler-ir-blocks
            (ir.CompilerIrBlock.Block
              (ir.compiler-ir-label "entry")
              (ir.compiler-ir-instr-seq2
                (SpmdCall (box payload))
                (Return (Some (I64 0))))))
          Ordinary
          false)]
      [bad-program : ir.CompilerIrProgram
        (Program
          (ir.compiler-ir-global-seq-empty)
          (ir.compiler-ir-function-seq1 main-fn)
          (ir.compiler-ir-extern-seq-empty)
          (ir.CompilerIrReturnStorageAuthority.None))]
      (test.assert-true
        (match (mir_text.emit-program-for-target
          bad-program
          (be_state.CompilerBackendTarget.Linux))
          [(Err diag)
            (string.contains
              (cdiag.compiler-diagnostic-message (__tl-box-place diag))
              "no same-program private helper has that name")]
          [(Ok _) false])
        "fused pre-emission scan still diagnoses malformed SpmdCall when there are 0 SpmdPrivate functions"))))

;; The optimizer's `ElemPtr` ends where the backend begins, whatever level ran.
(test
  backend-erases-elem-ptrs
  (let
    [program : ir.CompilerIrProgram
      (irt.program
        "function @plain() -> i64 vars 1 {
entry:
  %0 = mov 7 : i64
  return %0
}
function @named(a=%0:(& a (__tl_dyn-array i64)), s=%1:(& a (Slice i64)), c=%2:bool) -> i64 vars 9 {
entry:
  %3 = load %0 : (ElemPtr 8)
  branch %2, left, right
left:
  %4 = word %1, 0 : (ElemPtr 8)
  jump join
right:
  store_ptr %0, %3 : (ElemPtr 8)
  jump join
join:
  %6 = phi [%4, left], [%3, right] : u64
  %7 = gep %6, 1 : i64
  %8 = load %7 : i64
  return %8
}")]
    [state : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    (backend.compiler-backend-copy-thunks-reset! state)
    (match program
      [(Program globals functions externs _)
        (be_data.compiler-backend-preemit-plan-and-collections
          state
          (& globals)
          (&mut functions)
          (& externs))
        (let
          [left : i64 0]
          [words : i64 0]
          (for [f (iterator.range 0 functions.len)]
            (match (ir.compiler-ir-function-seq-borrow (& functions) f)
              [(Function _ _ _ _ (Array seq) _ _)
                (for [b (iterator.range 0 seq.len)]
                  (match (ir.compiler-ir-block-seq-borrow seq b)
                    [(Block _ instrs)
                      (for [i (iterator.range 0 instrs.len)]
                        (let
                          [instr (ir.compiler-ir-instr-seq-borrow instrs i)]
                          (when
                            (ir.compiler-ir-instr-elem-ptr? instr)
                            (+= left 1))
                          (match instr
                            [(or (Load _ _ (U64)) (Word _ _ 0 (U64))
                                 (StorePtr _ _ (U64)))
                              (+= words 1)]
                            [_ unit])))]))]))
          (test.assert-i64-eq left 0 "no instruction names an ElemPtr")
          (test.assert-i64-eq words 3 "each of the three is a u64 word now"))])))

(test
  backend-normalized-narrow-ext-elision
  ;; Single-def non-addr-taken narrow loads and 32-bit zero-extending ALU ops
  ;; elide redundant register-to-register widening extensions even with
  ;; multiple readers, while unverified Phis, signed/unsigned mismatches,
  ;; computed i32 ALU->i64 casts (32-bit ALU zero-extends, never sign-extends),
  ;; addr-taken vars, and spilled reloads preserve explicit extension.
  (let
    [prog : ir.CompilerIrProgram
      (irt.program
        "function @sink(x=%0:i64) -> i64 vars 1 {
entry:
  return %0
}
function @pos_load_u8_multi(p=%0:i64, q=%1:i64) -> u64 vars 6 {
entry:
  %2 = load %0 : u8
  store_ptr %1, %2 : u8
  %3 = cast %2 : u8 to u64
  %4 = cast %2 : u8 to i64
  %5 = add %3, %4 : u64
  return %5
}
function @pos_load_u16_multi(p=%0:i64, q=%1:i64) -> u64 vars 5 {
entry:
  %2 = load %0 : u16
  store_ptr %1, %2 : u16
  %3 = cast %2 : u16 to u64
  %4 = add %3, 1 : u64
  return %4
}
function @pos_load_u32_multi(p=%0:i64) -> u64 vars 6 {
entry:
  %1 = load %0 : u32
  %2 = eq %1, 7 : u32
  %3 = cast %1 : u32 to u64
  %4 = cast %2 : bool to u64
  %5 = add %3, %4 : u64
  return %5
}
function @pos_load_i32_multi(p=%0:i64) -> i64 vars 6 {
entry:
  %1 = load %0 : i32
  %2 = eq %1, 5 : i32
  %3 = cast %1 : i32 to i64
  %4 = cast %2 : bool to i64
  %5 = add %3, %4 : i64
  return %5
}
function @pos_u32_alu_to_u64(a=%0:u32, b=%1:u32) -> u64 vars 7 {
entry:
  %2 = shr %0, 3 : u32
  %3 = bit_and %2, %1 : u32
  %4 = cast %2 : u32 to u64
  %5 = cast %3 : u32 to u64
  %6 = add %4, %5 : u64
  return %6
}
function @neg_phi_u8(c=%0:bool, p=%1:i64, q=%2:i64) -> u64 vars 7 {
entry:
  branch %0, b1, b2
b1:
  %3 = load %1 : u8
  jump join
b2:
  %4 = load %2 : u8
  jump join
join:
  %5 = phi [%3, b1], [%4, b2] : u8
  %6 = cast %5 : u8 to u64
  return %6
}
function @neg_signed_mismatch(p=%0:i64) -> i64 vars 6 {
entry:
  %1 = load %0 : u8
  %2 = cast %1 : i8 to i64
  %3 = load %0 : i8
  %4 = cast %3 : u8 to i64
  %5 = add %2, %4 : i64
  return %5
}
function @neg_i32_add_to_i64(a=%0:i32, b=%1:i32) -> i64 vars 4 {
entry:
  %2 = add %0, %1 : i32
  %3 = cast %2 : i32 to i64
  return %3
}
function @neg_i32_sub_to_i64(a=%0:i32, b=%1:i32) -> i64 vars 4 {
entry:
  %2 = sub %0, %1 : i32
  %3 = cast %2 : i32 to i64
  return %3
}
function @neg_i32_mul_to_i64(a=%0:i32, b=%1:i32) -> i64 vars 4 {
entry:
  %2 = mul %0, %1 : i32
  %3 = cast %2 : i32 to i64
  return %3
}
function @neg_i32_shr_to_i64(a=%0:i32) -> i64 vars 3 {
entry:
  %1 = shr %0, 1 : i32
  %2 = cast %1 : i32 to i64
  return %2
}
function @neg_addr_taken_u8(p=%0:i64) -> u64 vars 6 {
entry:
  %1 = load %0 : u8
  %2 = lend %1 : u8
  %3 = call @sink(%2) : i64
  %4 = cast %1 : u8 to u64
  %5 = add %4, %3 : u64
  return %5
}
function @neg_spilled_i32_reload(p=%0:i64) -> i64 vars 28 {
entry:
  %1 = load %0 : i32
  %2 = gep %0, 4 : i64
  %3 = load %2 : i32
  %4 = gep %0, 8 : i64
  %5 = load %4 : i32
  %6 = gep %0, 12 : i64
  %7 = load %6 : i32
  %8 = gep %0, 16 : i64
  %9 = load %8 : i32
  %10 = gep %0, 20 : i64
  %11 = load %10 : i32
  %12 = gep %0, 24 : i64
  %13 = load %12 : i32
  %14 = call @sink(0) : i64
  %15 = cast %1 : i32 to i64
  %16 = cast %3 : i32 to i64
  %17 = cast %5 : i32 to i64
  %18 = cast %7 : i32 to i64
  %19 = cast %9 : i32 to i64
  %20 = cast %11 : i32 to i64
  %21 = cast %13 : i32 to i64
  %22 = add %15, %16 : i64
  %23 = add %17, %18 : i64
  %24 = add %19, %20 : i64
  %25 = add %22, %23 : i64
  %26 = add %25, %24 : i64
  %27 = add %26, %21 : i64
  return %27
}
function @main() -> i64 vars 1 {
entry:
  return 0
}")]
    [spans : ir.CompilerSourceSpans (ir.compiler-source-spans-empty)]
    [st-lin : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [st-win : be_state.CompilerBackendState
      (be_state.compiler-backend-state-new
        (ci.intern-compat-state-capture-active))]
    [_
      (be_state.compiler-backend-state-set-scalar-registers-enabled!
        st-lin
        true)]
    [_
      (be_state.compiler-backend-state-set-scalar-registers-enabled!
        st-win
        true)]
    [res-lin
      (compiler-backend-test-emit-program-with-state
        st-lin
        (be_state.CompilerBackendTarget.Linux)
        (& prog)
        (& spans)
        false)]
    [res-win
      (compiler-backend-test-emit-program-with-state
        st-win
        (be_state.CompilerBackendTarget.Windows)
        (& prog)
        (& spans)
        false)]
    (match res-lin
      [(Err d)
        (test.assert-true
          false
          (cdiag.compiler-diagnostic-message (& (deref d))))]
      [(Ok text)
        (let
          [b-u8
            (compiler-backend-asm-function-body text "_tl_pos_load_u8_multi")]
          [b-u16
            (compiler-backend-asm-function-body text "_tl_pos_load_u16_multi")]
          [b-u32
            (compiler-backend-asm-function-body text "_tl_pos_load_u32_multi")]
          [b-i32
            (compiler-backend-asm-function-body text "_tl_pos_load_i32_multi")]
          [b-alu
            (compiler-backend-asm-function-body text "_tl_pos_u32_alu_to_u64")]
          [b-phi (compiler-backend-asm-function-body text "_tl_neg_phi_u8")]
          [b-sign
            (compiler-backend-asm-function-body text "_tl_neg_signed_mismatch")]
          [b-iadd
            (compiler-backend-asm-function-body text "_tl_neg_i32_add_to_i64")]
          [b-isub
            (compiler-backend-asm-function-body text "_tl_neg_i32_sub_to_i64")]
          [b-imul
            (compiler-backend-asm-function-body text "_tl_neg_i32_mul_to_i64")]
          [b-ishr
            (compiler-backend-asm-function-body text "_tl_neg_i32_shr_to_i64")]
          [b-addr
            (compiler-backend-asm-function-body text "_tl_neg_addr_taken_u8")]
          [b-spill
            (compiler-backend-asm-function-body
              text
              "_tl_neg_spilled_i32_reload")]
          (test.assert-true
            (and (asm-has? b-u8 "movzbl (") (asm-lacks? b-u8 "movzbl %"))
            "multi-reader u8 Load elides redundant reg-to-reg movzbl")
          (test.assert-true
            (and (asm-has? b-u16 "movzwl (") (asm-lacks? b-u16 "movzwl %"))
            "multi-reader u16 Load elides redundant reg-to-reg movzwl")
          (test.assert-true
            (and (asm-has? b-u32 "movl (") (asm-lacks? b-u32 "movl %"))
            "multi-reader u32 Load elides redundant reg-to-reg movl")
          (test.assert-true
            (and (asm-has? b-i32 "movslq (") (asm-lacks? b-i32 "movslq %"))
            "multi-reader i32 Load elides redundant reg-to-reg movslq")
          (test.assert-true
            (and
              (asm-has? b-alu "shrl ")
              (asm-has? b-alu "andl ")
              (asm-lacks? b-alu "movl %"))
            "32-bit shr/and -> u64 elides redundant movl")
          (test.assert-true
            (asm-has? b-phi "movzbl %")
            "unverified Phi keeps explicit movzbl extension")
          (test.assert-true
            (and (asm-has? b-sign "movsbq %") (asm-has? b-sign "movzbl %"))
            "signed/unsigned mismatch preserves movsbq and movzbl")
          (test.assert-true
            (and
              (asm-has? b-iadd "movslq %")
              (asm-has? b-isub "movslq %")
              (asm-has? b-imul "movslq %")
              (asm-has? b-ishr "movslq %"))
            "computed i32 add/sub/mul/shr -> i64 preserves movslq sign-extension")
          (test.assert-true
            (or
              (asm-has? b-addr "movzbl -")
              (asm-has? b-addr "movzbl 0(")
              (asm-has? b-addr "(%rsp),")
              (asm-has? b-addr "(%rbp),"))
            "addr-taken narrow var keeps memory-extending movzbl reload")
          (test.assert-true
            (or
              (asm-has? b-spill "movslq -")
              (asm-has? b-spill "(%rsp),")
              (asm-has? b-spill "(%rbp),"))
            "spilled narrow i32 reload keeps memory-extending movslq")
          (test.assert-true
            (match (source_tests.assemble-for-target
              (& text)
              (be_state.CompilerBackendTarget.Linux))
              [(Ok _) true]
              [(Err _) false])
            "Linux normalized narrow-ext asm assembles cleanly"))])
    (match res-win
      [(Err d)
        (test.assert-true
          false
          (cdiag.compiler-diagnostic-message (& (deref d))))]
      [(Ok text)
        (test.assert-true
          (match (source_tests.assemble-for-target
            (& text)
            (be_state.CompilerBackendTarget.Windows))
            [(Ok _) true]
            [(Err _) false])
          "Windows normalized narrow-ext asm assembles cleanly")])))

(test
  c372-ipra-scc-hot-edge-dfs-order
  (let
    [prog : ir.CompilerIrProgram
      (irt.program
        "function @caller(x=%0:i64) -> i64 vars 6 {
         entry:
           %1 = call hot_repeat() : i64
           %2 = call hot_repeat() : i64
           %3 = call warm_once() : i64
           branch %0, loop_hdr, check_err
         loop_hdr:
           %4 = call hot_loop() : i64
           branch %0, loop_hdr, check_err
         check_err:
           branch %0, err_blk, done
         err_blk:
           %1 = call cold_blk_only() : i64
           %2 = call cold_callee() : i64
           return %2
         done:
           %3 = call cyc_a() : i64
           return %3
         }
         function @hot_repeat() -> i64 vars 0 {
         entry:
           return 1
         }
         function @warm_once() -> i64 vars 0 {
         entry:
           return 2
         }
         function @cold_callee() -> i64 vars 0 cold {
         entry:
           return 3
         }
         function @hot_loop() -> i64 vars 0 {
         entry:
           return 4
         }
         function @cold_blk_only() -> i64 vars 0 {
         entry:
           return 5
         }
         function @cyc_a() -> i64 vars 1 {
         entry:
           %0 = call cyc_b() : i64
           return %0
         }
         function @cyc_b() -> i64 vars 1 {
         entry:
           %0 = call cyc_a() : i64
           return %0
         }")]
    (match (& prog)
      [(Program _ fns externs _)
        (backend.compiler-backend-cold-callees-install! fns externs)
        (let
          [plan : backend.CompilerBackendIpraSccPlan
            (backend.compiler-backend-ipra-build-scc fns)]
          [n : i64 (ir.compiler-ir-function-seq-count fns)]
          [pos : (__tl_dyn-array i64) (__tl_make-array i64 n)]
          (backend.compiler-backend-cold-callees-clear!)
          (for [i (iterator.range 0 n)]
            (set! (array-ref pos (array-ref plan.order i)) i))
          ;; Indices: 0=caller, 1=hot_repeat, 2=warm_once, 3=cold_callee,
          ;; 4=hot_loop, 5=cold_blk_only, 6=cyc_a, 7=cyc_b.
          (test.assert-i64-eq
            (array-ref plan.scc-id 6)
            (array-ref plan.scc-id 7)
            "mutual recursion stays in one SCC")
          (for [callee (iterator.range 1 7)]
            (test.assert-true
              (< (array-ref plan.scc-id callee) (array-ref plan.scc-id 0))
              "cross-SCC callee SCC precedes caller SCC"))
          (test.assert-true
            (< (array-ref pos 3) (array-ref pos 2))
            "cold callee emitted before warm single-call callee")
          (test.assert-true
            (< (array-ref pos 5) (array-ref pos 2))
            "cold-block-only callee emitted before warm single-call callee")
          (test.assert-true
            (< (array-ref pos 2) (array-ref pos 1))
            "warm single-call callee emitted before repeated callee")
          (test.assert-true
            (< (array-ref pos 6) (array-ref pos 1))
            "warm single-call SCC emitted before hot callees")
          (test.assert-i64-eq
            (+ (array-ref pos 1) 1)
            (array-ref pos 4)
            "hot_repeat and hot_loop stay adjacent in bucket 2")
          (test.assert-i64-eq
            (+ (array-ref pos 4) 1)
            (array-ref pos 0)
            "hot loop callee is emitted immediately before caller"))])))

(define (compiler-backend-group-word-count
  [type-segment-bases : i64]
  [index : be_state.CompilerBackendProgramIndex]
  [ty : ast.AstType]) : i64
  (be_facts.compiler-backend-group-word-count-borrowed
    type-segment-bases
    index
    (& ty)))

(define (compiler-backend-group-word-class-mask
  [type-segment-bases : i64]
  [index : be_state.CompilerBackendProgramIndex]
  [ty : ast.AstType]) : i64
  (be_facts.compiler-backend-group-word-class-mask-borrowed
    type-segment-bases
    index
    (& ty)))

(define (set-state-representations!
  [state : be_state.CompilerBackendState]
  [representations : ir.CompilerIrRepresentationIndex]) : unit
  (let
    [pools (ast.ast-node-pool-compat-context-current)]
    (be_state.compiler-backend-state-set-representations-for-pools!
      state
      (& pools)
      representations)))