;; compiler_optimize_call_argument_tests.tl - The verifier checks what a call
;; passes against the parameters its callee declares.
(import compiler_ast_types as ast)
(import compiler_intern as ci)
(import compiler_intern_state as cis)
(import compiler_ir_text as irt)
(import compiler_optimize as opt)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.test)

(define call-argument-callees : String
  "extern @c_plain symbol \"c_plain\" : (-> i32 f64 i64) abi c
extern @c_struct symbol \"c_struct\" : (-> i64 CArgBig f64 i64) abi c
extern @c_two symbol \"c_two\" : (-> CArgPair CArgPair i64) abi c
extern @c_printf symbol \"c_printf\" : (-> (Ptr u8) i32) abi c-varargs
extern @c_sret symbol \"c_sret\" : (-> f64 CArgBig) abi c-varargs
function @callee(a=%0:i64, b=%1:f64) -> i64 vars 2 {
entry:
return %0
}
")

;; What the verifier of a whole program says of a function `t` with this body.
(define (call-argument-verdict [body : (& str)]) : String
  (let
    [outer
      (opt.compiler-opt-debug-enter!
        (cis.InternStructuralSessionHandle 0)
        false
        ""
        true)]
    [interns : ci.InternCompatState (ci.intern-compat-state-capture-active)]
    [_program
      (opt.compiler-opt-debug-finish-program
        (ast.ast-node-pool-reader-context-current)
        (& interns)
        (irt.program
          (str_cat.str-cat
            (string.copy (& call-argument-callees))
            "function @t(i=%0:i64, f=%1:f64, n=%2:i32, s=%3:String) -> i64 vars 12 {\nentry:\n"
            body
            "\nreturn 0\n}\n")))]
    [verdict : String (opt.compiler-opt-debug-verification-error)]
    (opt.compiler-opt-debug-leave! outer)
    verdict))

;; `want` is part of the rejection, or empty when the call is accepted.
(define (call-argument-expect [body : (& str)] [want : (& str)]) : unit
  (let
    [got : String (call-argument-verdict body)]
    (test.assert-true
      (if (string.eq want "")
        (string.eq got "")
        (string.contains (& got) want))
      (str_cat.str-cat "`" body "` gave: " (& got)))))

(test
  call-argument-types
  (call-argument-expect "%4 = call callee(%0, %1) : i64" "")
  (call-argument-expect
    "%4 = call callee(%1, %1) : i64"
    "operand %1 is defined as 1 x f64 but read as 1 x i64 as argument 0 in a call to `callee`")
  (call-argument-expect
    "%4 = call callee(%2, %1) : i64"
    "operand %2 is defined as 1 x i32 but read as 1 x i64 as argument 0")
  (call-argument-expect
    "%4 = call callee(%0, %0) : i64"
    "operand %0 is defined as 1 x i64 but read as 1 x f64 as argument 1")
  (call-argument-expect
    "%4 = splat %1 lanes 4 : f64\n%5 = call callee(%0, %4) : i64"
    "is defined as 4 x f64 but read as 1 x f64 as argument 1")
  (call-argument-expect
    "%4 = call c_plain(%2, %0) : i64"
    "as argument 1 in a call to `c_plain`"))

(test
  call-argument-counts
  (call-argument-expect
    "%4 = call callee(%0) : i64"
    "1 arguments for 2 parameters in a call to `callee`")
  (call-argument-expect
    "%4 = call callee(%0, %1, %0) : i64"
    "3 arguments for 2 parameters")
  (call-argument-expect "%4 = call c_plain(%2) : i64" "1 arguments for 2")
  ;; A struct of C takes one or two registers.
  (call-argument-expect "%4 = call c_two(%0, %1) : i64" "")
  (call-argument-expect "%4 = call c_two(%0, %1, %0, %1) : i64" "")
  (call-argument-expect "%4 = call c_two(%0) : i64" "1 arguments for 2")
  (call-argument-expect
    "%4 = call c_two(%0, %1, %0, %1, %0) : i64"
    "5 arguments for 2")
  (call-argument-expect "%4 = call c_printf(%0, %1, %2) : i32" "")
  (call-argument-expect "%4 = call c_printf() : i32" "0 arguments for 1"))

(test
  call-argument-struct-in-memory
  (call-argument-expect "%4 = call c_struct(%0, %0, 24, unit, %1) : i64" "")
  (call-argument-expect
    "%4 = call c_struct(%0, %1, 24, unit, %1) : i64"
    "operand %1 is defined as 1 x f64 but read as 1 x i64 as argument 1")
  (call-argument-expect
    "%4 = call c_struct(%0, %0, %0, unit, %1) : i64"
    "a struct in memory has no size in a call to `c_struct`")
  (call-argument-expect
    "%4 = call c_struct(%0, %0, 24, unit) : i64"
    "4 arguments for 3 parameters"))

;; A variadic extern does not declare its hidden result pointer.
(test
  call-argument-hidden-result
  (call-argument-expect
    "%5 = addr_of %6 storage 3 : CArgBig
%4 = call c_sret([sret arg 0] %5, %1, %2) : u64"
    "")
  (call-argument-expect
    "%5 = addr_of %6 storage 3 : CArgBig
%4 = call c_sret([sret arg 0] %5, %0, %2) : u64"
    "as argument 1 in a call to `c_sret`")
  (call-argument-expect
    "%5 = addr_of %6 storage 3 : CArgBig
%4 = call c_sret([sret arg 0] %5) : u64"
    "1 arguments for 1 parameters"))

(test
  closure-call-arguments
  (call-argument-expect "%4 = call* %0(%0, %1) : i64 abi (-> i64 f64 i64)" "")
  (call-argument-expect
    "%4 = call* %0(%1, %1) : i64 abi (-> i64 f64 i64)"
    "operand %1 is defined as 1 x f64 but read as 1 x i64")
  (call-argument-expect
    "%4 = call* %0(%0) : i64 abi (-> i64 f64 i64)"
    "a closure call and its signature differ in length"))

;; No program declares a runtime helper: the verifier states its parameters.
(test
  runtime-helper-arguments
  (call-argument-expect "%4 = call tl_atomic_i32_store_ptr(%0, %2) : i64" "")
  (call-argument-expect "%4 = call tl_memcpy(%0, %0, 8) : i64" "")
  (call-argument-expect
    "%4 = call tl_memcpy(%0, %1, 8) : i64"
    "operand %1 is defined as 1 x f64 but read as 1 x i64 as argument 1 in a call to `tl_memcpy`")
  (call-argument-expect
    "%4 = call tl_memcpy(%0, %0) : i64"
    "2 arguments for 3 parameters in a call to `tl_memcpy`")
  (call-argument-expect
    "%4 = call tl_atomic_i32_store_ptr(%0, %1) : i64"
    "operand %1 is defined as 1 x f64 but read as 1 x i32 as argument 1"))