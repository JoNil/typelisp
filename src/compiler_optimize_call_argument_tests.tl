;; compiler_optimize_call_argument_tests.tl - The verifier checks what a call
;; passes against the parameters its callee declares.
(import compiler_ast_types as ast)
(import compiler_intern as ci)
(import compiler_intern_state as cis)
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import compiler_optimize as opt)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.test)

(define call-argument-callees : String
  "extern @c_plain symbol \"c_plain\" : (-> i32 f64 i64) abi c
extern @c_struct symbol \"c_struct\" : (-> i64 __tl_internal_abi_mem_s24__CArgBig f64 i64) abi c
extern @c_words symbol \"c_words\" : (-> i64 f64 f64 i64 i64) abi c
extern @c_struct_printf symbol \"c_struct_printf\" : (-> __tl_internal_abi_mem_s24__CArgBig i32) abi c-varargs
extern @c_printf symbol \"c_printf\" : (-> (Ptr u8) i32) abi c-varargs
extern @c_tail symbol \"c_printf\" : (-> (Ptr u8) i32) abi c-varargs:(Tuple i64 f64 i32)
extern @c_sret symbol \"c_sret\" : (-> f64 CArgBig) abi c-varargs:(Tuple u64 f64 i32) return-storage sysv arg 0 bytes 24 output CArgBig result u64 params (u64 f64) source (-> f64 CArgBig)
extern @c_sret_struct symbol \"c_sret_struct\" : (-> __tl_internal_abi_mem_s24__CArgBig CArgBig) abi c-varargs:(Tuple u64 __tl_internal_abi_mem_s24__CArgBig f64) return-storage sysv arg 0 bytes 24 output CArgBig result u64 params (u64 __tl_internal_abi_mem_s24__CArgBig) source (-> CArgBig CArgBig)
extern @c_stored symbol \"c_stored\" : (-> __tl_internal_abi_mem_s24__CArgBig f64 CArgBig) abi c return-storage sysv arg 0 bytes 24 output CArgBig result u64 params (u64 __tl_internal_abi_mem_s24__CArgBig f64) source (-> CArgBig f64 CArgBig)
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
  (call-argument-expect "%4 = call c_printf(%0) : i32" "")
  (call-argument-expect
    "%4 = call c_printf(%0, %1, %2) : i32"
    "3 arguments for 1")
  (call-argument-expect "%4 = call c_printf() : i32" "0 arguments for 1"))

;; An extern declares each word of a C struct in registers.
(test
  call-argument-struct-words
  (call-argument-expect "%4 = call c_words(%0, %1, %1, %0) : i64" "")
  (call-argument-expect
    "%4 = call c_words(%0, %0, %1, %0) : i64"
    "operand %0 is defined as 1 x i64 but read as 1 x f64 as argument 1 in a call to `c_words`")
  (call-argument-expect
    "%4 = call c_words(%0, %1, %0, %0) : i64"
    "operand %0 is defined as 1 x i64 but read as 1 x f64 as argument 2")
  (call-argument-expect
    "%4 = call c_words(%0, %1, %1, %1) : i64"
    "operand %1 is defined as 1 x f64 but read as 1 x i64 as argument 3")
  (call-argument-expect
    "%4 = call c_words(%0, %1, %0) : i64"
    "3 arguments for 4 parameters"))

;; An extern of one variadic call shape states the types of the tail too.
(test
  call-argument-variadic-tail
  (call-argument-expect "%4 = call c_tail(%0, %1, %2) : i32" "")
  (call-argument-expect
    "%4 = call c_tail(%0, %0, %2) : i32"
    "operand %0 is defined as 1 x i64 but read as 1 x f64 as argument 1 in a call to `c_tail`")
  (call-argument-expect
    "%4 = call c_tail(%0, %1) : i32"
    "2 arguments for 3 parameters in a call to `c_tail`")
  (call-argument-expect
    "%4 = call c_tail(%0, %1, %2, %0) : i32"
    "4 arguments for 3 parameters"))

;; A struct in memory is passed by its address.
(test
  call-argument-struct-in-memory
  (call-argument-expect "%4 = call c_struct(%0, %0, %1) : i64" "")
  (call-argument-expect
    "%4 = call c_struct(%0, %1, %1) : i64"
    "operand %1 is defined as 1 x f64 but read as 1 x i64 as argument 1")
  (call-argument-expect
    "%4 = call c_struct(%0, %0, %0) : i64"
    "operand %0 is defined as 1 x i64 but read as 1 x f64 as argument 2")
  (call-argument-expect
    "%4 = call c_struct(%0, unit, %1) : i64"
    "a struct in memory without its address as argument 1 in a call to `c_struct`")
  (call-argument-expect
    "%4 = call c_struct(%0, float-bits:0, %1) : i64"
    "a struct in memory without its address")
  (call-argument-expect
    "%4 = call c_struct(%0, %0, 24, unit, %1) : i64"
    "5 arguments for 3 parameters")
  (call-argument-expect "%4 = call c_struct_printf(%0) : i32" "")
  (call-argument-expect
    "%4 = call c_struct_printf(%0, 24) : i32"
    "2 arguments for 1 parameters"))

;; The hidden result pointer of a variadic call. A call that returns its own result
;; passes the caller's pointer, which is not marked.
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
    "1 arguments for 3 parameters")
  (call-argument-expect "%4 = call c_sret(%0, %1, %2) : u64" "")
  (call-argument-expect
    "%4 = call c_sret(%0, %0, %1) : u64"
    "operand %0 is defined as 1 x i64 but read as 1 x f64 as argument 1")
  (call-argument-expect "%4 = call c_sret_struct(%0, %0, %1) : u64" "")
  (call-argument-expect
    "%4 = call c_sret_struct(%0, %1, %1) : u64"
    "operand %1 is defined as 1 x f64 but read as 1 x i64 as argument 1"))

;; A C function that returns a struct lists its hidden result pointer.
(test
  call-argument-struct-in-memory-and-result
  (call-argument-expect
    "%5 = addr_of %6 storage 3 : CArgBig
%4 = call c_stored([sret arg 0] %5, %0, %1) : u64"
    "")
  (call-argument-expect
    "%5 = addr_of %6 storage 3 : CArgBig
%4 = call c_stored([sret arg 0] %5, %0, %0) : u64"
    "operand %0 is defined as 1 x i64 but read as 1 x f64 as argument 2")
  (call-argument-expect
    "%5 = addr_of %6 storage 3 : CArgBig
%4 = call c_stored([sret arg 0] %5, %0) : u64"
    "2 arguments for 3 parameters"))

;; A call through a C function value is checked against the signature it carries.
(test
  c-function-value-arguments
  (call-argument-expect "%4 = call_c* %0(%2, %1) : (-> i32 f64 i64)" "")
  (call-argument-expect
    "%4 = call_c* %0(%2, %0) : (-> i32 f64 i64)"
    "operand %0 is defined as 1 x i64 but read as 1 x f64 as argument 1 in a call to a function value")
  (call-argument-expect
    "%4 = call_c* %0(%2) : (-> i32 f64 i64)"
    "a C call and its signature differ in length")
  (call-argument-expect
    "%4 = call_c* %0(%2, %1, %0) : (-> i32 f64 i64)"
    "a C call and its signature differ in length")
  (call-argument-expect
    "%4 = call_c* %0(%2, %1) : i64"
    "a C call without a signature")
  (call-argument-expect
    "%4 = call_c* %0(%0, %1) : (-> __tl_internal_abi_mem_s24__CArgBig f64 i64)"
    "")
  (call-argument-expect
    "%4 = call_c* %0(%0, %0) : (-> __tl_internal_abi_mem_s24__CArgBig f64 i64)"
    "operand %0 is defined as 1 x i64 but read as 1 x f64 as argument 1")
  (call-argument-expect
    "%4 = call_c* %0(unit) : (-> __tl_internal_abi_mem_s24__CArgBig i64)"
    "a struct in memory without its address as argument 0 in a call to a function value"))

(test
  c-function-value-struct-result
  (call-argument-expect
    "%5 = addr_of %6 storage 2 : i64
call_c_store* %0(%1) -> %5 [i64 @ 0, f64 @ 8] abi (-> f64 unit)"
    "")
  (call-argument-expect
    "%5 = addr_of %6 storage 2 : i64
call_c_store* %0(%0) -> %5 [i64 @ 0, f64 @ 8] abi (-> f64 unit)"
    "operand %0 is defined as 1 x i64 but read as 1 x f64 as argument 0"))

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

(test
  rendered-struct-in-memory-names-its-size
  (test.assert-string-eq
    (ir.compiler-ir-type-render
      (cis.InternStructuralSessionHandle 0)
      (ast.ast-node-pool-reader-type-segment-bases)
      (& (Struct (ir.compiler-ir-symbol "__tl_internal_abi_mem_s24__CArgBig"))))
    "__tl_internal_abi_mem_s24__CArgBig"
    "a dump shows the size of a struct passed in memory"))