;; IR pairs with a known verdict. A pair states a program and what a pass made
;; of its function `f`; the verdict follows from the IR, not from a pass.
(import compiler_ast_types as ast)
(import compiler_ir_exec as exec)
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.test)

(define (program [before : String]) : (__tl_dyn-array exec.Exec)
  (let
    [cell (exec.exec-new)]
    [bases (ast.ast-node-pool-reader-type-segment-bases)]
    (match (irt.program before)
      [(Program globals functions externs _)
        (exec.program!
          (&mut (array-ref cell 0))
          bases
          (& globals)
          (& functions)
          (& externs))])
    cell))

(define (step! [x : (&mut exec.Exec)] [pass : (& str)] [after : String]) : String
  (exec.pass!
    x
    (ast.ast-node-pool-reader-type-segment-bases)
    pass
    (& (irt.func after))))

(define (alarm [before : String] [after : String]) : String
  (let
    [cell (program before)]
    (step! (&mut (array-ref cell 0)) "changed" after)))

;; The same where the compiler knows that a word of a global is always `fact`.
(define (alarm-knowing
  [name : String]
  [offset : i64]
  [fact : i64]
  [before : String]
  [after : String]) : String
  (let
    [cell (program before)]
    [x (&mut (array-ref cell 0))]
    (exec.note-fact! x (ir.compiler-ir-symbol name) offset fact)
    (step! x "changed" after)))

(define (same! [name : String] [before : String] [after : String]) : unit
  (test.assert-string-eq (alarm before after) "" name))

;; `difference` is what the first difference reads like on both sides.
(define (differs!
  [name : String]
  [difference : String]
  [before : String]
  [after : String]) : unit
  (let
    [text (alarm before after)]
    (test.assert-true (string.contains (& text) (& difference)) name)))

;; A program with something of each kind to call, and `f`.
(define (with-callees [f : String]) : String
  (str_cat.str-cat
    "global @len : i64 = 4
     global @fixed : i64 = 9
     extern @out symbol \"out\" : (-> i64 unit) abi c
     function @set(p=%0:(MutPtr i64)) -> unit vars 1 {
     entry:
       store_ptr %0, 8 : i64
       return
     }
     function @shrink() -> unit vars 0 {
     entry:
       store @len, 1 : i64
       return
     }
     function @get(p=%0:(Ptr i64)) -> i64 vars 2 {
     entry:
       %1 = load %0 : i64
       return %1
     }
     function @twice(a=%0:i64) -> i64 vars 2 {
     entry:
       %1 = mul %0, 2 : i64
       return %1
     }
     "
    f))

;; `f` with functions in front of it that several cases call.
(define (with-send [f : String]) : String
  (str_cat.str-cat
    "extern @out symbol \"out\" : (-> i64 unit) abi c
     function @send(p=%0:(Ptr i64), i=%1:i64) -> unit vars 4 {
     entry:
       %2 = gep %0, %1 : i64
       %3 = load %2 : i64
       %4 = call out(%3) : unit
       return
     }
     "
    f))

(define (with-fill [f : String]) : String
  (with-send
    (str_cat.str-cat
      "function @fill(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 4 abi return-storage internal-leading arg 0 bytes 32 align 8 output (Array i64 4) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 4)) {
     entry:
       copy_bytes %0, %1, 32
       return %0
     }
     "
      f)))

(define (with-long-fill [f : String]) : String
  (str_cat.str-cat
    "function @fill(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 4 abi return-storage internal-leading arg 0 bytes 4680 align 8 output (Array i64 585) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 585)) {
     entry:
       %2 = call tl_memcpy(%0, %1, 4680) : unit
       return %0
     }
     "
    f))

;; Two global arrays of four elements.
(define (with-arrays [f : String]) : String
  (str_cat.str-cat
    "global @ga : (__tl_dyn-array i64) = runtime-init@initga inline 16 8
     global @gb : (__tl_dyn-array i64) = runtime-init@initgb inline 16 8
     function @initga(r=%0:u64) -> u64 vars 6 abi return-storage internal-leading arg 0 bytes 16 align 8 output (__tl_dyn-array i64) result u64 params (u64) source (-> (__tl_dyn-array i64)) {
     entry:
       %1 = call tl_alloc(32) : u64
       store_ptr %0, %1 : u64
       %2 = gep %0, 8 : u8
       store_ptr %2, 4 : i64
       return %0
     }
     function @initgb(r=%0:u64) -> u64 vars 6 abi return-storage internal-leading arg 0 bytes 16 align 8 output (__tl_dyn-array i64) result u64 params (u64) source (-> (__tl_dyn-array i64)) {
     entry:
       %1 = call tl_alloc(32) : u64
       store_ptr %0, %1 : u64
       %2 = gep %0, 8 : u8
       store_ptr %2, 4 : i64
       return %0
     }
     "
    f))

(test
  ir-exec-undefined
  (same!
    "an undefined result may become anything"
    "function @f() -> i64 vars 20 {
     entry:
       %1 = addr_of %0 storage 1 : i64
       %2 = load %1 : i64
       return %2
     }"
    "function @f() -> i64 vars 20 {
     entry:
       return 7
     }")
  (differs!
    "a result lost its definition"
    "return 7|return undefined"
    "function @f() -> i64 vars 20 {
     entry:
       return 7
     }"
    "function @f() -> i64 vars 20 {
     entry:
       return %0
     }")
  (differs!
    "a branch on a var nothing defines"
    "|undefined value used"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = lt %0, %1 : i64
       branch %2, yes, no
     yes:
       return 1
     no:
       return 1
     }"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       branch %3, yes, no
     yes:
       return 1
     no:
       return 1
     }")
  (same!
    "padding is copied, then dropped"
    "function @f(p=%0:(MutPtr u8), a=%1:i32) -> unit vars 20 {
     entry:
       %3 = addr_of %2 storage 1 : i64
       store_ptr %3, %1 : i32
       copy_bytes %0, %3, 8
       return
     }"
    "function @f(p=%0:(MutPtr u8), a=%1:i32) -> unit vars 20 {
     entry:
       store_ptr %0, %1 : i32
       return
     }")
  (differs!
    "padding was memory the caller had"
    "undefined"
    "function @f(p=%0:(MutPtr u8), a=%1:i32) -> unit vars 20 {
     entry:
       store_ptr %0, %1 : i32
       return
     }"
    "function @f(p=%0:(MutPtr u8), a=%1:i32) -> unit vars 20 {
     entry:
       %3 = addr_of %2 storage 1 : i64
       store_ptr %3, %1 : i32
       copy_bytes %0, %3, 8
       return
     }"))

(test
  ir-exec-values
  (same!
    "two small numbers in one word are no address"
    "function @f(p=%0:(MutPtr u8)) -> unit vars 20 {
     entry:
       %2 = addr_of %1 storage 1 : i64
       store_ptr %0, 1 : i32
       %3 = gep %0, 4 : u8
       store_ptr %3, 65537 : i32
       return
     }"
    "function @f(p=%0:(MutPtr u8)) -> unit vars 20 {
     entry:
       store_ptr %0, 281479271677953 : i64
       return
     }")
  (differs!
    "signed for unsigned compare"
    "return"
    "function @f(a=%0:u64, b=%1:u64) -> bool vars 20 {
     entry:
       %2 = lt %0, %1 : u64
       return %2
     }"
    "function @f(a=%0:u64, b=%1:u64) -> bool vars 20 {
     entry:
       %2 = lt %0, %1 : i64
       return %2
     }")
  (differs!
    "a narrow sum that no longer wraps"
    "return"
    "function @f(a=%0:u8) -> i64 vars 20 {
     entry:
       %1 = add %0, 250 : u8
       %2 = cast %1 : u8 to i64
       return %2
     }"
    "function @f(a=%0:u8) -> i64 vars 20 {
     entry:
       %1 = cast %0 : u8 to i64
       %2 = add %1, 250 : i64
       return %2
     }")
  (same!
    "a number read from memory and stored as a byte"
    "function @f(p=%0:(MutPtr i64)) -> unit vars 8 {
     entry:
       %1 = load %0 : i64
       %2 = mov %1 : u8
       %3 = gep %0, 1 : i64
       store_ptr %3, %2 : u8
       return
     }"
    "function @f(p=%0:(MutPtr i64)) -> unit vars 8 {
     entry:
       %1 = load %0 : i64
       %3 = gep %0, 1 : i64
       store_ptr %3, %1 : u8
       return
     }")
  (same!
    "the bits of an f32 literal"
    "function @f() -> u32 vars 2 {
     entry:
       %0 = bitcast float-bits:1077936128 : f32 to u32
       return %0
     }"
    "function @f() -> u32 vars 2 {
     entry:
       return 1077936128
     }")
  (same!
    "phis read before they write"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       jump loop
     loop:
       %2 = phi [%0, entry], [%3, loop] : i64
       %3 = phi [%1, entry], [%2, loop] : i64
       %4 = phi [0, entry], [%5, loop] : i64
       %5 = add %4, 1 : i64
       %6 = lt %5, 3 : i64
       branch %6, loop, done
     done:
       return %2
     }"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       return %0
     }")
  (differs!
    "the exit reads the counter before its last step"
    "return"
    "function @f(n=%0:i64) -> i64 vars 20 {
     entry:
       jump loop
     loop:
       %1 = phi [0, entry], [%2, loop] : i64
       %2 = add %1, 1 : i64
       %3 = lt %2, %0 : i64
       branch %3, loop, done
     done:
       return %2
     }"
    "function @f(n=%0:i64) -> i64 vars 20 {
     entry:
       jump loop
     loop:
       %1 = phi [0, entry], [%2, loop] : i64
       %2 = add %1, 1 : i64
       %3 = lt %2, %0 : i64
       branch %3, loop, done
     done:
       return %1
     }"))

(test
  ir-exec-traps
  (differs!
    "an unused division still traps"
    "trap division|return 0"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = div %0, %1 : i64
       return 0
     }"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       return 0
     }")
  (same!
    "a trap by its check or by its own abort"
    "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       bounds_check %0, 4 message \"m\"
       return 0
     }"
    "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = lt %0, 4 : u64
       branch %1, ok, bad
     bad:
       %2 = call tl_oob_abort() : never
     ok:
       return 0
     }")
  (differs!
    "another kind of trap"
    "trap bounds|trap division"
    "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       bounds_check %0, 4 message \"m\"
       return 0
     }"
    "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = lt %0, 4 : u64
       branch %1, ok, bad
     bad:
       %2 = call tl_div_abort() : never
     ok:
       return 0
     }")
  (same!
    "after an access outside its object anything goes"
    "function @f() -> i64 vars 20 {
     entry:
       %1 = addr_of %0 storage 1 : i64
       %2 = gep %1, 1 : i64
       %3 = load %2 : i64
       return 1
     }"
    "function @f() -> i64 vars 20 {
     entry:
       return 2
     }")
  (differs!
    "an access that left its object"
    "|access outside its object"
    "function @f() -> i64 vars 20 {
     entry:
       return 2
     }"
    "function @f() -> i64 vars 20 {
     entry:
       %1 = addr_of %0 storage 1 : i64
       %2 = gep %1, 1 : i64
       %3 = load %2 : i64
       return 2
     }")
  (differs!
    "an access through a number"
    "|stopped: integer used as an address"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       return 2
     }"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = load 64 : i64
       return 2
     }"))

(test
  ir-exec-memory
  (same!
    "one store for two halves"
    "function @f(p=%0:(MutPtr i32)) -> unit vars 20 {
     entry:
       store_ptr %0, 5 : i32
       %1 = gep %0, 1 : i32
       store_ptr %1, 1 : i32
       return
     }"
    "function @f(p=%0:(MutPtr i32)) -> unit vars 20 {
     entry:
       store_ptr %0, 4294967301 : i64
       return
     }")
  (differs!
    "a store the caller sees is gone"
    "= 5"
    "function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       store_ptr %0, 5 : i64
       return 0
     }"
    "function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       return 0
     }")
  (same!
    "a store another one covers"
    "function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       store_ptr %0, 5 : i64
       store_ptr %0, %1 : i64
       return 0
     }"
    "function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       store_ptr %0, %1 : i64
       return 0
     }")
  (differs!
    "a load that moved across a store"
    "return"
    "function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       store_ptr %0, %1 : i64
       %2 = load %0 : i64
       return %2
     }"
    "function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       %2 = load %0 : i64
       store_ptr %0, %1 : i64
       return %2
     }")
  (same!
    "a length found in memory is not negative"
    "function @f(p=%0:(MutPtr u64), i=%1:i64) -> bool vars 12 {
     entry:
       %2 = gep %0, 1 : i64
       %3 = load %2 : i64
       %4 = le 0, %3 : i64
       bounds_check %1, %3 message \"m\"
       return %4
     }"
    "function @f(p=%0:(MutPtr u64), i=%1:i64) -> bool vars 12 {
     entry:
       %2 = gep %0, 1 : i64
       %3 = load %2 : i64
       bounds_check %1, %3 message \"m\"
       return true
     }")
  (differs!
    "a call fills the result, or it does not"
    "undefined"
    "extern @fill symbol \"fill\" : (-> (MutPtr u8) unit) abi c
     function @f(p=%0:(MutPtr u8)) -> i64 vars 4 {
     entry:
       %1 = call fill(%0) : unit
       return 0
     }"
    "function @f(p=%0:(MutPtr u8)) -> i64 vars 4 {
     entry:
       %1 = call fill(%0) : unit
       %3 = addr_of %2 storage 1 : i64
       copy_bytes %0, %3, 8
       return 0
     }")
  (same!
    "a pointer loaded as a number"
    "function @f(p=%0:(MutPtr (MutPtr i64))) -> i64 vars 20 {
     entry:
       %1 = load %0 : (MutPtr i64)
       %2 = load %1 : i64
       return %2
     }"
    "function @f(p=%0:(MutPtr (MutPtr i64))) -> i64 vars 20 {
     entry:
       %1 = load %0 : u64
       %4 = addr_of %3 storage 1 : i64
       store_ptr %4, %1 : u64
       %5 = load %4 : (MutPtr i64)
       %2 = load %5 : i64
       return %2
     }")
  (differs!
    "an object written twice through its address"
    "return 6|return 5"
    "function @f() -> i64 vars 20 {
     entry:
       %1 = addr_of %0 storage 1 : i64
       store_ptr %1, 5 : i64
       store_ptr %1, 6 : i64
       %2 = load %1 : i64
       return %2
     }"
    "function @f() -> i64 vars 20 {
     entry:
       %1 = addr_of %0 storage 1 : i64
       store_ptr %1, 5 : i64
       store_ptr %1, 6 : i64
       return 5
     }"))

(test
  ir-exec-globals
  (differs!
    "a loop bound the loop changes"
    "return"
    "global @len : i64 = 4
     global @fixed : i64 = 9
     function @f(n=%0:i64) -> i64 vars 20 {
     entry:
       jump head
     head:
       %1 = phi [0, entry], [%2, next] : i64
       %6 = load &@len : i64
       %3 = lt %1, %6 : i64
       branch %3, body, done
     body:
       %4 = eq %1, %0 : i64
       branch %4, cut, next
     cut:
       store @len, 3 : i64
       jump next
     next:
       %2 = add %1, 1 : i64
       jump head
     done:
       return %1
     }"
    "function @f(n=%0:i64) -> i64 vars 20 {
     entry:
       %5 = load &@len : i64
       jump head
     head:
       %1 = phi [0, entry], [%2, next] : i64
       %3 = lt %1, %5 : i64
       branch %3, body, done
     body:
       %4 = eq %1, %0 : i64
       branch %4, cut, next
     cut:
       store @len, 3 : i64
       jump next
     next:
       %2 = add %1, 1 : i64
       jump head
     done:
       return %1
     }")
  (same!
    "a global nothing writes keeps its value"
    "global @len : i64 = 4
     global @fixed : i64 = 9
     function @f() -> i64 vars 20 {
     entry:
       %7 = load &@fixed : i64
       return %7
     }"
    "function @f() -> i64 vars 20 {
     entry:
       return 9
     }")
  (differs!
    "a global with a writer does not"
    "return"
    "global @len : i64 = 4
     global @fixed : i64 = 9
     function @w() -> unit vars 0 {
     entry:
       store @len, 1 : i64
       return
     }
     function @f() -> i64 vars 20 {
     entry:
       %8 = load &@len : i64
       return %8
     }"
    "function @f() -> i64 vars 20 {
     entry:
       return 4
     }")
  (same!
    "the cell and its address"
    "global @len : i64 = 4
     global @fixed : i64 = 9
     function @f() -> i64 vars 20 {
     entry:
       store @len, 1 : i64
       %9 = load &@len : i64
       %0 = add %9, 1 : i64
       return %0
     }"
    "function @f() -> i64 vars 20 {
     entry:
       store_ptr &@len, 1 : i64
       %1 = load &@len : i64
       %0 = add %1, 1 : i64
       return %0
     }"))

(test
  ir-exec-calls
  (same!
    "a repeated call without effects"
    (with-callees
      "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = call twice(%0) : i64
       %3 = call twice(%0) : i64
       %4 = sub %2, %3 : i64
       return %4
     }")
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       return 0
     }")
  (differs!
    "a call that was seen outside is gone"
    "call out|"
    (with-callees
      "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = call out(%0) : unit
       return 0
     }")
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       return 0
     }")
  (differs!
    "two calls changed places"
    "argument 0"
    (with-callees
      "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = call out(1) : unit
       %3 = call out(2) : unit
       return 0
     }")
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %3 = call out(2) : unit
       %2 = call out(1) : unit
       return 0
     }")
  (differs!
    "a global kept across a callee that writes it"
    "return"
    (with-callees
      "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = load &@len : i64
       %3 = call shrink() : unit
       %6 = load &@len : i64
       return %6
     }")
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = load &@len : i64
       %3 = call shrink() : unit
       return %2
     }")
  (differs!
    "a local kept across a callee that writes it"
    "return"
    (with-callees
      "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %3 = addr_of %2 storage 1 : i64
       store_ptr %3, %0 : i64
       %4 = call set(%3) : unit
       %5 = load %3 : i64
       return %5
     }")
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %3 = addr_of %2 storage 1 : i64
       store_ptr %3, %0 : i64
       %4 = call set(%3) : unit
       return %0
     }")
  (same!
    "a local kept across a callee that reads it"
    (with-callees
      "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %3 = addr_of %2 storage 1 : i64
       store_ptr %3, %0 : i64
       %4 = call get(%3) : i64
       %5 = load %3 : i64
       return %5
     }")
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %3 = addr_of %2 storage 1 : i64
       store_ptr %3, %0 : i64
       %4 = call get(%3) : i64
       return %0
     }")
  (differs!
    "the callee reads what is stored after it"
    "return"
    (with-callees
      "function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       store_ptr %0, %1 : i64
       %2 = call get(%0) : i64
       return %2
     }")
    "function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       %2 = call get(%0) : i64
       store_ptr %0, %1 : i64
       return %2
     }")
  (same!
    "a copy for a callee that only reads"
    (with-callees
      "function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       %3 = addr_of %2 storage 1 : i64
       copy_bytes %3, %0, 8
       %4 = call get(%3) : i64
       return %4
     }")
    "function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       %4 = call get(%0) : i64
       return %4
     }")
  (same!
    "a callee reads a pointer to a local, and another local is gone"
    "function @deep(p=%0:(Ptr u64)) -> i64 vars 4 {
     entry:
       %1 = load %0 : u64
       %2 = load %1 : i64
       return %2
     }
     function @f(a=%0:i64) -> i64 vars 20 {
     entry:
       %2 = addr_of %1 storage 1 : i64
       store_ptr %2, 1 : i64
       %6 = addr_of %5 storage 1 : i64
       store_ptr %6, 3 : i64
       %8 = addr_of %7 storage 1 : i64
       store_ptr %8, %6 : u64
       %9 = call deep(%8) : i64
       return %9
     }"
    "function @f(a=%0:i64) -> i64 vars 20 {
     entry:
       %6 = addr_of %5 storage 1 : i64
       store_ptr %6, 3 : i64
       %8 = addr_of %7 storage 1 : i64
       store_ptr %8, %6 : u64
       %9 = call deep(%8) : i64
       return %9
     }")
  (same!
    "a copy for a callee that reads somewhere in it"
    "function @any(p=%0:(Ptr i64), i=%1:i64) -> i64 vars 4 {
     entry:
       %2 = gep %0, %1 : i64
       %3 = load %2 : i64
       return %3
     }
     function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       %3 = addr_of %5 storage 2 : i64
       copy_bytes %3, %0, 12
       %4 = call any(%3, %1) : i64
       return %4
     }"
    "function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       %4 = call any(%0, %1) : i64
       return %4
     }")
  (differs!
    "a changed copy for a callee that reads somewhere in it"
    "return"
    "function @any(p=%0:(Ptr i64), i=%1:i64) -> i64 vars 4 {
     entry:
       %2 = gep %0, %1 : i64
       %3 = load %2 : i64
       return %3
     }
     function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       %3 = addr_of %5 storage 2 : i64
       copy_bytes %3, %0, 16
       %6 = gep %3, 1 : i64
       store_ptr %6, 77 : i64
       %4 = call any(%3, %1) : i64
       return %4
     }"
    "function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       %4 = call any(%0, %1) : i64
       return %4
     }")
  (same!
    "a call of itself as a loop"
    (with-callees
      "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = le %0, 0 : i64
       branch %2, done, more
     more:
       %3 = call out(%1) : unit
       %4 = sub %0, 1 : i64
       tailcall f(%4, %1) : i64
     done:
       return %1
     }")
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       jump head
     head:
       %5 = phi [%0, entry], [%4, more] : i64
       %2 = le %5, 0 : i64
       branch %2, done, more
     more:
       %3 = call out(%1) : unit
       %4 = sub %5, 1 : i64
       jump head
     done:
       return %1
     }"))

;; `addr_of` names the whole object: its extent says how many words there are.
(define (last-word) : String
  "function @f(a=%0:i64) -> i64 vars 20 {
     entry:
       %6 = addr_of %5 storage 4 : (Array i64 4)
       store_ptr %6, 1 : i64
       %7 = gep %6, 2 : i64
       store_ptr %7, 3 : i64
       %8 = gep %6, 3 : i64
       store_ptr %8, 4 : i64
       %9 = load %8 : i64
       return %9
     }")

(test
  ir-exec-frame-object-words
  (same!
    "a read of the last word became its value"
    (last-word)
    "function @f(a=%0:i64) -> i64 vars 20 {
     entry:
       return 4
     }")
  (differs!
    "a read of the last word became one of its neighbour"
    "return 4|return 3"
    (last-word)
    "function @f(a=%0:i64) -> i64 vars 20 {
     entry:
       %6 = addr_of %5 storage 4 : (Array i64 4)
       store_ptr %6, 1 : i64
       %7 = gep %6, 2 : i64
       store_ptr %7, 3 : i64
       %9 = load %7 : i64
       return %9
     }")
  (differs!
    "the store to the last word is gone"
    "return 4|return undefined"
    (last-word)
    "function @f(a=%0:i64) -> i64 vars 20 {
     entry:
       %6 = addr_of %5 storage 4 : (Array i64 4)
       store_ptr %6, 1 : i64
       %8 = gep %6, 3 : i64
       %9 = load %8 : i64
       return %9
     }")
  (differs!
    "the object lost its last two words"
    "return 4|"
    (last-word)
    "function @f(a=%0:i64) -> i64 vars 20 {
     entry:
       %6 = addr_of %5 storage 2 : (Array i64 4)
       store_ptr %6, 1 : i64
       %8 = gep %6, 3 : i64
       store_ptr %8, 4 : i64
       %9 = load %8 : i64
       return %9
     }")
  (differs!
    "each trip now gets a fresh object, in its last word too"
    "undefined"
    "function @f(a=%0:i64) -> i64 vars 20 {
     entry:
       %6 = addr_of %5 storage 4 : (Array i64 4)
       %8 = gep %6, 3 : i64
       store_ptr %8, 4 : i64
       jump head
     head:
       %1 = phi [0, entry], [%10, head] : i64
       %9 = load %8 : i64
       %10 = add %1, 1 : i64
       %11 = lt %10, 3 : i64
       branch %11, head, done
     done:
       return %9
     }"
    "function @f(a=%0:i64) -> i64 vars 20 {
     entry:
       jump head
     head:
       %1 = phi [0, entry], [%10, head] : i64
       %6 = addr_of %5 storage 4 : (Array i64 4)
       %8 = gep %6, 3 : i64
       %9 = load %8 : i64
       %10 = add %1, 1 : i64
       %11 = lt %10, 3 : i64
       branch %11, head, done
     done:
       return %9
     }"))

(test
  ir-exec-result-memory
  (same!
    "a result of 4680 bytes written in place"
    (with-long-fill
      "function @f(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 4688 align 8 output (Array i64 586) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 586)) {
     entry:
       %3 = addr_of %2 storage 585 : (Array i64 585)
       %4 = call fill([sret arg 0] %3, %1) : u64
       %5 = gep %0, 8 : u8
       %6 = call tl_memcpy(%5, %3, 4680) : unit
       return %0
     }")
    "function @f(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 4688 align 8 output (Array i64 586) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 586)) {
     entry:
       %5 = gep %0, 8 : u8
       %4 = call fill(%5, %1) : u64
       return %0
     }")
  (differs!
    "the end of a long result is lost"
    "+4608 = "
    (with-long-fill
      "function @f(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 4688 align 8 output (Array i64 586) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 586)) {
     entry:
       %5 = gep %0, 8 : u8
       %4 = call fill(%5, %1) : u64
       return %0
     }")
    "function @f(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 4688 align 8 output (Array i64 586) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 586)) {
     entry:
       %3 = addr_of %2 storage 585 : (Array i64 585)
       %4 = call fill([sret arg 0] %3, %1) : u64
       %5 = gep %0, 8 : u8
       %6 = call tl_memcpy(%5, %3, 4600) : unit
       return %0
     }")
  (same!
    "a callee reads the result in its final place"
    (with-fill
      "function @f(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 32 align 8 output (Array i64 4) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 4)) {
     entry:
       %3 = addr_of %2 storage 4 : (Array i64 4)
       %4 = call fill([sret arg 0] %3, %1) : u64
       %5 = call send(%3, 0) : unit
       copy_bytes %0, %3, 32
       return %0
     }")
    "function @f(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 32 align 8 output (Array i64 4) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 4)) {
     entry:
       %4 = call fill([sret arg 0] %0, %1) : u64
       %5 = call send(%0, 0) : unit
       return %0
     }")
  (differs!
    "a callee reads a word of the result that changed"
    "callee reads"
    (with-fill
      "function @f(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 32 align 8 output (Array i64 4) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 4)) {
     entry:
       %3 = addr_of %2 storage 4 : (Array i64 4)
       %4 = call fill([sret arg 0] %3, %1) : u64
       %5 = call send(%3, 0) : unit
       copy_bytes %0, %3, 32
       return %0
     }")
    "function @f(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 32 align 8 output (Array i64 4) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 4)) {
     entry:
       %4 = call fill([sret arg 0] %0, %1) : u64
       store_ptr %0, 0 : i64
       %5 = call send(%0, 0) : unit
       copy_bytes %0, %1, 8
       return %0
     }"))

(test
  ir-exec-undefined-for-a-callee
  (same!
    "a callee may find anything in a word nothing wrote"
    (with-send
      "function @f(a=%0:i64, i=%1:i64) -> unit vars 20 {
     entry:
       %3 = addr_of %2 storage 4 : i64
       store_ptr %3, %0 : i64
       %5 = gep %3, 2 : i64
       store_ptr %5, %0 : i64
       %6 = call send(%3, %1) : unit
       return
     }")
    "function @f(a=%0:i64, i=%1:i64) -> unit vars 20 {
     entry:
       %3 = addr_of %2 storage 4 : i64
       store_ptr %3, %0 : i64
       %4 = gep %3, 1 : i64
       store_ptr %4, 0 : i64
       %5 = gep %3, 2 : i64
       store_ptr %5, %0 : i64
       %6 = call send(%3, %1) : unit
       return
     }")
  (differs!
    "a word the callee can read changed"
    "|callee reads 0"
    (with-send
      "function @f(a=%0:i64, i=%1:i64) -> unit vars 20 {
     entry:
       %3 = addr_of %2 storage 4 : i64
       store_ptr %3, %0 : i64
       %5 = gep %3, 2 : i64
       store_ptr %5, %0 : i64
       %6 = call send(%3, %1) : unit
       return
     }")
    "function @f(a=%0:i64, i=%1:i64) -> unit vars 20 {
     entry:
       %3 = addr_of %2 storage 4 : i64
       store_ptr %3, %0 : i64
       %5 = gep %3, 2 : i64
       store_ptr %5, 0 : i64
       %6 = call send(%3, %1) : unit
       return
     }")
  (differs!
    "a word the callee can read lost its value"
    "callee reads 0|end"
    (with-send
      "function @f(a=%0:i64, i=%1:i64) -> unit vars 20 {
     entry:
       %3 = addr_of %2 storage 4 : i64
       store_ptr %3, %0 : i64
       %4 = gep %3, 1 : i64
       store_ptr %4, 0 : i64
       %5 = gep %3, 2 : i64
       store_ptr %5, %0 : i64
       %6 = call send(%3, %1) : unit
       return
     }")
    "function @f(a=%0:i64, i=%1:i64) -> unit vars 20 {
     entry:
       %3 = addr_of %2 storage 4 : i64
       store_ptr %3, %0 : i64
       %5 = gep %3, 2 : i64
       store_ptr %5, %0 : i64
       %6 = call send(%3, %1) : unit
       return
     }"))

(test
  ir-exec-initializers
  (same!
    "the length its initializer gave an array"
    (with-arrays
      "function @f() -> i64 vars 20 {
     entry:
       %1 = gep &@ga, 8 : u8
       %2 = load %1 : i64
       bounds_check 3, %2 message \"x\"
       return 1
     }")
    "function @f() -> i64 vars 20 {
     entry:
       return 1
     }")
  (differs!
    "another function gives it another length"
    "trap bounds|return 1"
    (with-arrays
      "function @reset(n=%0:i64) -> unit vars 4 {
     entry:
       %1 = gep &@ga, 8 : u8
       store_ptr %1, %0 : i64
       return
     }
     function @f() -> i64 vars 20 {
     entry:
       %1 = gep &@ga, 8 : u8
       %2 = load %1 : i64
       bounds_check 3, %2 message \"x\"
       return 1
     }")
    "function @f() -> i64 vars 20 {
     entry:
       return 1
     }")
  (same!
    "a constant offset far outside a global"
    (with-arrays
      "function @far(a=%0:i64) -> unit vars 4 {
     entry:
       %1 = gep &@ga, 1152921504606846976 : i64
       %2 = gep %1, 1152921504606846976 : i64
       store_ptr %2, %0 : i64
       return
     }
     function @f() -> i64 vars 20 {
     entry:
       return 1
     }")
    "function @f() -> i64 vars 20 {
     entry:
       return 1
     }"))

(test
  ir-exec-equal-lengths
  (same!
    "two arrays always reset together to one length"
    (with-arrays
      "function @reset(n=%0:i64, m=%1:i64, p=%2:u64) -> unit vars 8 {
     entry:
       store_ptr &@ga, %2 : u64
       %3 = gep &@ga, 8 : u8
       store_ptr %3, %0 : i64
       store_ptr &@gb, %2 : u64
       %4 = gep &@gb, 8 : u8
       store_ptr %4, %0 : i64
       return
     }
     function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep &@ga, 8 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep &@gb, 8 : u8
       %4 = load %3 : i64
       bounds_check %0, %4 message \"b\"
       return 1
     }")
    "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep &@ga, 8 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep &@gb, 8 : u8
       %4 = load %3 : i64
       return 1
     }")
  (differs!
    "reset together, but to two lengths"
    "trap bounds|return 1"
    (with-arrays
      "function @reset(n=%0:i64, m=%1:i64, p=%2:u64) -> unit vars 9 {
     entry:
       store_ptr &@ga, %2 : u64
       %3 = gep &@ga, 8 : u8
       store_ptr %3, %0 : i64
       store_ptr &@gb, %2 : u64
       %4 = gep &@gb, 8 : u8
       store_ptr %4, %1 : i64
       return
     }
     function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep &@ga, 8 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep &@gb, 8 : u8
       %4 = load %3 : i64
       bounds_check %0, %4 message \"b\"
       return 1
     }")
    "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep &@ga, 8 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep &@gb, 8 : u8
       %4 = load %3 : i64
       return 1
     }"))

(test
  ir-exec-constructed-lengths
  (same!
    "a constructor and a store give one length"
    (with-arrays
      "function @make(r=%0:u64, n=%1:i64) -> u64 vars 6 abi return-storage internal-leading arg 0 bytes 16 align 8 output (__tl_dyn-array i64) result u64 params (u64 i64) source (-> i64 (__tl_dyn-array i64)) {
     entry:
       %5 = mul %1, 8 : i64
       %2 = call tl_alloc(%5) : u64
       store_ptr %0, %2 : u64
       %3 = gep %0, 8 : u8
       store_ptr %3, %1 : i64
       return %0
     }
     function @reset(n=%0:i64, p=%1:u64) -> unit vars 8 {
     entry:
       %3 = addr_of %2 storage 2 : (__tl_dyn-array i64)
       %4 = call make([sret arg 0] %3, %0) : u64
       copy_bytes &@ga, %3, 16
       store_ptr &@gb, %1 : u64
       %5 = gep &@gb, 8 : u8
       store_ptr %5, %0 : i64
       return
     }
     function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep &@ga, 8 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep &@gb, 8 : u8
       %4 = load %3 : i64
       bounds_check %0, %4 message \"b\"
       return 1
     }")
    "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep &@ga, 8 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       return 1
     }")
  (differs!
    "the constructor makes room for one more"
    "trap bounds|return 1"
    (with-arrays
      "function @make(r=%0:u64, n=%1:i64) -> u64 vars 6 abi return-storage internal-leading arg 0 bytes 16 align 8 output (__tl_dyn-array i64) result u64 params (u64 i64) source (-> i64 (__tl_dyn-array i64)) {
     entry:
       %5 = mul %1, 8 : i64
       %2 = call tl_alloc(%5) : u64
       store_ptr %0, %2 : u64
       %3 = gep %0, 8 : u8
       %4 = add %1, 1 : i64
       store_ptr %3, %4 : i64
       return %0
     }
     function @reset(n=%0:i64, p=%1:u64) -> unit vars 8 {
     entry:
       %3 = addr_of %2 storage 2 : (__tl_dyn-array i64)
       %4 = call make([sret arg 0] %3, %0) : u64
       copy_bytes &@ga, %3, 16
       store_ptr &@gb, %1 : u64
       %5 = gep &@gb, 8 : u8
       store_ptr %5, %0 : i64
       return
     }
     function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep &@ga, 8 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep &@gb, 8 : u8
       %4 = load %3 : i64
       bounds_check %0, %4 message \"b\"
       return 1
     }")
    "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep &@ga, 8 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       return 1
     }"))

;; Each fact as the check has to use it: a step that needs it is right with it
;; and wrong without it.
(define (needs! [name : String] [with : String] [without : String]) : unit
  (test.assert-string-eq with "" (string.copy (& name)))
  (test.assert-true
    (string.contains (& without) "|ALARM|")
    (str_cat.str-cat "nobody said that " name)))

(define (fact-needed!
  [name : String]
  [global : String]
  [offset : i64]
  [fact : i64]
  [before : String]
  [after : String]) : unit
  (needs!
    name
    (alarm-knowing
      global
      offset
      fact
      (string.copy (& before))
      (string.copy (& after)))
    (alarm before after)))

;; After `call`, a count checked against its limit fits the array too.
(define (count-fits! [call : String]) : unit
  (let
    [head
      (str_cat.str-cat
        "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       "
        call
        "
       %1 = gep &@gv, 16 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       ")]
    (fact-needed!
      "a count fits its array"
      "gv"
      16
      exec.counted
      (str_cat.str-cat
        "global @gv : Pair = runtime-init@initv inline 24 8
     function @reset(n=%0:i64) -> unit vars 8 {
     entry:
       %1 = gep &@gv, 16 : u8
       store_ptr %1, %0 : i64
       return
     }
     "
        (& head)
        "%3 = gep &@gv, 8 : u8
       %4 = load %3 : i64
       bounds_check %0, %4 message \"b\"
       return 1
     }")
      (str_cat.str-cat (& head) "return 1\n     }"))))

(test
  ir-exec-facts
  (fact-needed!
    "a global is never negative"
    "len"
    0
    exec.not-negative
    (with-callees
      "function @f() -> bool vars 20 {
     entry:
       %5 = load &@len : i64
       %1 = lt %5, 0 : i64
       return %1
     }")
    "function @f() -> bool vars 20 {
     entry:
       return false
     }")
  (fact-needed!
    "it is not after a call that writes it either"
    "len"
    0
    exec.not-negative
    (with-callees
      "function @f() -> bool vars 20 {
     entry:
       %0 = call shrink() : unit
       %6 = load &@len : i64
       %1 = lt %6, 0 : i64
       return %1
     }")
    "function @f() -> bool vars 20 {
     entry:
       %0 = call shrink() : unit
       return false
     }")
  (let
    [text
      (alarm-knowing
        "len"
        0
        exec.not-negative
        (with-callees
          "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %10 = load &@len : i64
       bounds_check %0, %10 message \"m\"
       return 1
     }")
        "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       return 1
     }")]
    (test.assert-true
      (string.contains (& text) "trap bounds|return 1")
      "a wrong step is one with a fact too"))
  (fact-needed!
    "an array always has four elements"
    "ga"
    8
    4
    (with-arrays
      "function @reset(n=%0:i64) -> unit vars 4 {
     entry:
       %1 = gep &@ga, 8 : u8
       store_ptr %1, %0 : i64
       return
     }
     function @f(n=%0:i64) -> i64 vars 20 {
     entry:
       %3 = call reset(%0) : unit
       %1 = gep &@ga, 8 : u8
       %2 = load %1 : i64
       bounds_check 3, %2 message \"x\"
       return 1
     }")
    "function @f(n=%0:i64) -> i64 vars 20 {
     entry:
       %3 = call reset(%0) : unit
       return 1
     }")
  (count-fits! "%9 = mov 0 : i64")
  (count-fits! "%9 = call reset(%0) : unit")
  (let
    [before
      (with-arrays
        "function @f(a=%0:(MutPtr (__tl_dyn-array i64))) -> i64 vars 20 {
     entry:
       %1 = gep %0, 8 : u8
       %2 = load %1 : i64
       %3 = gep &@ga, 8 : u8
       %4 = load %3 : i64
       %5 = sub %2, %4 : i64
       return %5
     }")]
    [after
      "function @f(a=%0:(MutPtr (__tl_dyn-array i64))) -> i64 vars 20 {
     entry:
       return 0
     }"]
    [cell (program (string.copy (& before)))]
    [x (&mut (array-ref cell 0))]
    (exec.note-fact!
      x
      (ir.compiler-ir-symbol "f")
      0
      (ir.compiler-ir-symbol "ga"))
    (needs!
      "a parameter is one global in every call"
      (step! x "changed" (string.copy after))
      (alarm before after))))

(test
  ir-exec-callees-that-trap
  (differs!
    "a call whose check can fail is gone"
    "call chk|end"
    "function @chk(i=%0:i64) -> i64 vars 2 {
     entry:
       bounds_check %0, 4 message \"m\"
       return 0
     }
     function @f(a=%0:i64) -> unit vars 20 {
     entry:
       %1 = call chk(%0) : i64
       return
     }"
    "function @f(a=%0:i64) -> unit vars 20 {
     entry:
       return
     }")
  (differs!
    "a call that never returns is gone, seen through another"
    "call mid|end"
    "function @die(i=%0:i64) -> i64 vars 2 {
     entry:
       %1 = call tl_oob_abort() : never
     }
     function @mid(i=%0:i64) -> i64 vars 2 {
     entry:
       %1 = call die(%0) : i64
       return %1
     }
     function @f(a=%0:i64) -> unit vars 20 {
     entry:
       %1 = call mid(%0) : i64
       return
     }"
    "function @f(a=%0:i64) -> unit vars 20 {
     entry:
       return
     }")
  (differs!
    "a call whose division can fail is gone"
    "call part|end"
    "function @part(a=%0:i64, b=%1:i64) -> i64 vars 4 {
     entry:
       %2 = div %0, %1 : i64
       return %2
     }
     function @f(a=%0:i64) -> unit vars 20 {
     entry:
       %1 = call part(7, %0) : i64
       return
     }"
    "function @f(a=%0:i64) -> unit vars 20 {
     entry:
       return
     }")
  (differs!
    "a call whose shift can fail is gone"
    "call part|end"
    "function @part(a=%0:i64, b=%1:i64) -> i64 vars 4 {
     entry:
       %2 = shl %0, %1 : i64
       return %2
     }
     function @f(a=%0:i64) -> unit vars 20 {
     entry:
       %1 = call part(7, %0) : i64
       return
     }"
    "function @f(a=%0:i64) -> unit vars 20 {
     entry:
       return
     }")
  (same!
    "the same check once instead of twice"
    "function @chk(i=%0:i64) -> i64 vars 2 {
     entry:
       bounds_check %0, 4 message \"m\"
       return 0
     }
     function @f(a=%0:i64) -> unit vars 20 {
     entry:
       %1 = call chk(%0) : i64
       %2 = call chk(%0) : i64
       return
     }"
    "function @f(a=%0:i64) -> unit vars 20 {
     entry:
       %1 = call chk(%0) : i64
       return
     }")
  (same!
    "a division and a shift by constants cannot fail"
    "function @part(a=%0:i64) -> i64 vars 4 {
     entry:
       %1 = div %0, 8 : i64
       %2 = shl %1, 3 : i64
       return %2
     }
     function @f(a=%0:i64) -> unit vars 20 {
     entry:
       %1 = call part(%0) : i64
       return
     }"
    "function @f(a=%0:i64) -> unit vars 20 {
     entry:
       return
     }"))

;; A callee that writes `%3`, one of two pointers.
(define (with-choice [first : String] [second : String] [f : String]) : String
  (str_cat.str-cat
    "function @w(p=%0:(MutPtr i64), q=%1:(MutPtr (MutPtr i64)), c=%2:bool) -> unit vars 12 {
     entry:
       %5 = addr_of %4 storage 1 : i64
       %7 = addr_of %6 storage 1 : i64
       %8 = load %1 : (MutPtr i64)
       branch %2, yes, no
     yes:
       jump go
     no:
       jump go
     go:
       %3 = phi ["
    first
    ", yes], ["
    second
    ", no] : (MutPtr i64)
       store_ptr %3, 8 : i64
       return
     }
     "
    f))

(test
  ir-exec-a-write-somewhere
  (let
    [calls
      "function @f(p=%0:(MutPtr i64), q=%1:(MutPtr (MutPtr i64)), c=%2:bool) -> unit vars 20 {
     entry:
       %3 = call w(%0, %1, %2) : unit
       return
     }"]
    [gone
      "function @f(p=%0:(MutPtr i64), q=%1:(MutPtr (MutPtr i64)), c=%2:bool) -> unit vars 20 {
     entry:
       return
     }"]
    (differs!
      "through one parameter or another"
      "call w|end"
      (with-choice "%0" "%1" (string.copy calls))
      (string.copy gone))
    (differs!
      "to the callee's own memory or through a pointer it found"
      "call w|end"
      (with-choice "%5" "%8" (string.copy calls))
      (string.copy gone))
    (same!
      "to the callee's own memory either way"
      (with-choice "%5" "%7" calls)
      gone)))

(test
  ir-exec-through-a-pointer-in-memory
  (differs!
    "an element kept across a callee that writes the array"
    "return"
    "function @w(v=%0:(MutPtr u8)) -> unit vars 8 {
     entry:
       %1 = load %0 : (MutPtr i64)
       store_ptr %1, 8 : i64
       return
     }
     function @f(v=%0:(MutPtr u8)) -> i64 vars 20 {
     entry:
       %1 = load %0 : (MutPtr i64)
       %2 = load %1 : i64
       %3 = call w(%0) : unit
       %4 = load %1 : i64
       return %4
     }"
    "function @f(v=%0:(MutPtr u8)) -> i64 vars 20 {
     entry:
       %1 = load %0 : (MutPtr i64)
       %2 = load %1 : i64
       %3 = call w(%0) : unit
       return %2
     }")
  (differs!
    "one that then puts another array there, seen through another callee"
    "return"
    "function @w(v=%0:(MutPtr u8), i=%1:i64) -> unit vars 8 {
     entry:
       %2 = load %0 : (MutPtr i64)
       %3 = gep %2, %1 : i64
       store_ptr %0, 0 : u64
       store_ptr %3, 8 : i64
       return
     }
     function @mid(v=%0:(MutPtr u8)) -> unit vars 8 {
     entry:
       %1 = call w(%0, 0) : unit
       return
     }
     function @f(v=%0:(MutPtr u8)) -> i64 vars 20 {
     entry:
       %1 = load %0 : (MutPtr i64)
       %2 = load %1 : i64
       %3 = call mid(%0) : unit
       %4 = load %1 : i64
       return %4
     }"
    "function @f(v=%0:(MutPtr u8)) -> i64 vars 20 {
     entry:
       %1 = load %0 : (MutPtr i64)
       %2 = load %1 : i64
       %3 = call mid(%0) : unit
       return %2
     }")
  (same!
    "one that only reads the array"
    "function @r(v=%0:(MutPtr u8)) -> i64 vars 8 {
     entry:
       %1 = load %0 : (MutPtr i64)
       %2 = load %1 : i64
       return %2
     }
     function @f(v=%0:(MutPtr u8)) -> i64 vars 20 {
     entry:
       %1 = load %0 : (MutPtr i64)
       %2 = load %1 : i64
       %3 = call r(%0) : i64
       %4 = load %1 : i64
       return %4
     }"
    "function @f(v=%0:(MutPtr u8)) -> i64 vars 20 {
     entry:
       %1 = load %0 : (MutPtr i64)
       %2 = load %1 : i64
       return %2
     }")
  (differs!
    "it reads an element that is stored after it"
    "return"
    "function @r(v=%0:(MutPtr u8)) -> i64 vars 8 {
     entry:
       %1 = load %0 : (MutPtr i64)
       %2 = load %1 : i64
       return %2
     }
     function @f(v=%0:(MutPtr u8)) -> i64 vars 20 {
     entry:
       %1 = load %0 : (MutPtr i64)
       store_ptr %1, 5 : i64
       %3 = call r(%0) : i64
       return %3
     }"
    "function @f(v=%0:(MutPtr u8)) -> i64 vars 20 {
     entry:
       %1 = load %0 : (MutPtr i64)
       %3 = call r(%0) : i64
       store_ptr %1, 5 : i64
       return %3
     }"))

(test
  ir-exec-any-number
  (differs!
    "a second field that can be negative"
    "return 1|return 0"
    "function @f(p=%0:(Ptr u8)) -> bool vars 20 {
     entry:
       %1 = gep %0, 1 : i64
       %2 = load %1 : i64
       %3 = lt %2, 0 : i64
       return %3
     }"
    "function @f(p=%0:(Ptr u8)) -> bool vars 20 {
     entry:
       return false
     }")
  (differs!
    "a second field that can be large"
    "return 0|return 1"
    "function @f(p=%0:(Ptr u8)) -> bool vars 20 {
     entry:
       %1 = gep %0, 1 : i64
       %2 = load %1 : i64
       %3 = lt %2, 41 : i64
       return %3
     }"
    "function @f(p=%0:(Ptr u8)) -> bool vars 20 {
     entry:
       return true
     }")
  (differs!
    "a field behind a pointer that can be negative"
    "return 1|return 0"
    "function @f(p=%0:(Ptr u8)) -> bool vars 20 {
     entry:
       %4 = load %0 : (Ptr i64)
       %5 = load %4 : i64
       %1 = gep %0, 8 : u8
       %2 = load %1 : i64
       %3 = lt %2, 0 : i64
       return %3
     }"
    "function @f(p=%0:(Ptr u8)) -> bool vars 20 {
     entry:
       %4 = load %0 : (Ptr i64)
       %5 = load %4 : i64
       return false
     }")
  (same!
    "the length of an array cannot"
    "function @f(p=%0:(Ptr (__tl_dyn-array i64))) -> bool vars 20 {
     entry:
       %1 = gep %0, 1 : i64
       %2 = load %1 : i64
       %3 = lt %2, 0 : i64
       return %3
     }"
    "function @f(p=%0:(Ptr (__tl_dyn-array i64))) -> bool vars 20 {
     entry:
       return false
     }"))

;; The memory for a result that is a `Pair`.
(define pair-result : String
  "abi return-storage internal-leading arg 0 bytes 40 align 8 output Pair result u64 params (u64) source (-> Pair)")

;; `Pair` has five words; its type says there is an array at the fourth.
(define (alarm-with-layout [before : String] [after : String]) : String
  (let
    [before
      (str_cat.str-cat
        "global @gv : Pair = runtime-init@w inline 40 8
     function @w(r=%0:u64) -> u64 vars 4 "
        (& pair-result)
        " {
     entry:
       %1 = gep %0, 32 : u8
       store_ptr %1, 1 : i64
       return %0
     }
     "
        before)]
    [bases (ast.ast-node-pool-reader-type-segment-bases)]
    [cell (exec.exec-new)]
    [x (&mut (array-ref cell 0))]
    (set! x.reps (ir.compiler-ir-representation-index-empty))
    (match (irt.program before)
      [(Program globals functions externs _)
        (match (& (array-ref globals.slots 0))
          [(Global _ ty _ _)
            (match (ast.ast-aggregate-type-key bases (& ty))
              [(Some key)
                (ir.compiler-ir-representation-index-set-header-mask!
                  (&mut x.reps)
                  key
                  8)]
              [(None) unit])])
        (exec.program! x bases (& globals) (& functions) (& externs))])
    (step! x "changed" after)))

(test
  ir-exec-type-layout
  (let
    [before
      "function @f(p=%0:(Ptr Pair)) -> bool vars 20 {
     entry:
       %1 = gep %0, 32 : u8
       %2 = load %1 : i64
       %3 = lt %2, 0 : i64
       return %3
     }"]
    [after
      "function @f(p=%0:(Ptr Pair)) -> bool vars 20 {
     entry:
       return false
     }"]
    (needs!
      "a pointer's type has an array there"
      (alarm-with-layout (string.copy before) (string.copy after))
      (alarm before after)))
  (test.assert-string-eq
    (alarm-with-layout
      "function @f() -> bool vars 20 {
     entry:
       %1 = addr_of %0 storage 5 : Pair
       %4 = call w([sret arg 0] %1) : u64
       %5 = gep %1, 32 : u8
       %2 = load %5 : i64
       %3 = lt %2, 0 : i64
       return %3
     }"
      "function @f() -> bool vars 20 {
     entry:
       %1 = addr_of %0 storage 5 : Pair
       %4 = call w([sret arg 0] %1) : u64
       return false
     }")
    ""
    "the type of a result has one there")
  (test.assert-string-eq
    (alarm-with-layout
      "function @f(p=%0:(MutPtr u8)) -> unit vars 20 {
     entry:
       %1 = addr_of %2 storage 5 : Pair
       %4 = call w([sret arg 0] %1) : u64
       %5 = gep %0, 576 : u8
       copy_bytes %5, %1, 40
       return
     }"
      "function @f(p=%0:(MutPtr u8)) -> unit vars 20 {
     entry:
       %5 = gep %0, 576 : u8
       %4 = call w(%5) : u64
       return
     }")
    ""
    "a result has its type wherever it goes"))

(test
  ir-exec-what-a-callee-is-given
  (differs!
    "another number for a callee that passes it on"
    "argument 0"
    "extern @out symbol \"out\" : (-> i64 unit) abi c
     function @tell(a=%0:i64) -> unit vars 4 {
     entry:
       %1 = call out(%0) : unit
       return
     }
     function @f() -> unit vars 20 {
     entry:
       %1 = call tell(1) : unit
       return
     }"
    "function @f() -> unit vars 20 {
     entry:
       %1 = call tell(2) : unit
       return
     }")
  (differs!
    "another number for a callee without effects"
    "return"
    (with-callees
      "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = call twice(%0) : i64
       return %2
     }")
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = call twice(%1) : i64
       return %2
     }")
  (differs!
    "memory that a pointer in the argument leads to"
    "= 5"
    "extern @keep symbol \"keep\" : (-> (Ptr u8) unit) abi c
     function @f() -> unit vars 20 {
     entry:
       %1 = addr_of %0 storage 1 : i64
       store_ptr %1, 5 : i64
       %3 = addr_of %2 storage 1 : u64
       store_ptr %3, %1 : u64
       %4 = call keep(%3) : unit
       return
     }"
    "function @f() -> unit vars 20 {
     entry:
       %1 = addr_of %0 storage 1 : i64
       store_ptr %1, 6 : i64
       %3 = addr_of %2 storage 1 : u64
       store_ptr %3, %1 : u64
       %4 = call keep(%3) : unit
       return
     }")
  (differs!
    "new memory whose address is returned"
    "= 5"
    "function @f() -> u64 vars 20 {
     entry:
       %0 = call tl_alloc(8) : u64
       store_ptr %0, 5 : i64
       return %0
     }"
    "function @f() -> u64 vars 20 {
     entry:
       %0 = call tl_alloc(8) : u64
       store_ptr %0, 6 : i64
       return %0
     }"))

(test
  ir-exec-an-unchecked-fault
  (same!
    "what comes after it may go"
    "extern @out symbol \"out\" : (-> i64 unit) abi c
     function @f() -> i64 vars 20 {
     entry:
       %1 = addr_of %0 storage 1 : i64
       %2 = gep %1, 1 : i64
       %4 = call out(1) : unit
       %3 = load %2 : i64
       %5 = call out(2) : unit
       return 1
     }"
    "function @f() -> i64 vars 20 {
     entry:
       %4 = call out(1) : unit
       return 1
     }")
  (differs!
    "what comes before it may not"
    "call out|end"
    "extern @out symbol \"out\" : (-> i64 unit) abi c
     function @f() -> unit vars 20 {
     entry:
       %1 = addr_of %0 storage 1 : i64
       %2 = gep %1, 1 : i64
       %4 = call out(1) : unit
       %3 = load %2 : i64
       return
     }"
    "function @f() -> unit vars 20 {
     entry:
       return
     }"))

(test
  ir-exec-last-read
  (let
    [cell
      (program
        "global @w : i64 = 7
     extern @out symbol \"out\" : (-> i64 unit) abi c
     function @f() -> i64 vars 1 {
     entry:
       store @w, 5 : i64
       %0 = call g() : unit
       return 1
     }
     function @g() -> unit vars 2 {
     entry:
       %0 = load &@w : i64
       %1 = call out(1) : unit
       return
     }")]
    [x (&mut (array-ref cell 0))]
    [stores
      "function @f() -> i64 vars 1 {
     entry:
       store @w, 5 : i64
       %0 = call g() : unit
       return 1
     }"]
    [plain
      "function @f() -> i64 vars 1 {
     entry:
       %0 = call g() : unit
       return 1
     }"]
    (step! x "early" (string.copy plain))
    (test.assert-i64-eq x.alarms 1 "the callee still reads the global")
    (step! x "undo" stores)
    (step!
      x
      "forward"
      "function @g() -> unit vars 2 {
     entry:
       %1 = call out(1) : unit
       return
     }")
    (test.assert-string-eq
      (step! x "dead_global_store" plain)
      ""
      "no function reads the global any more")))

(test
  ir-exec-handles
  (same!
    "a struct in memory is given by its address"
    "function @f(p=%0:Pair, a=%1:i64) -> i64 vars 20 {
     entry:
       %2 = lt %1, 5 : i64
       branch %2, yes, no
     yes:
       %3 = load %0 : i64
       return %3
     no:
       return 0
     }"
    "function @f(p=%0:Pair, a=%1:i64) -> i64 vars 20 {
     entry:
       %2 = lt %1, 5 : i64
       %3 = load %0 : i64
       branch %2, yes, no
     yes:
       return %3
     no:
       return 0
     }")
  (differs!
    "a number used as an address before its guard"
    "integer used as an address"
    "function @f(p=%0:i64, a=%1:i64) -> i64 vars 20 {
     entry:
       %2 = lt %1, 5 : i64
       branch %2, yes, no
     yes:
       %3 = load %0 : i64
       return %3
     no:
       return 0
     }"
    "function @f(p=%0:i64, a=%1:i64) -> i64 vars 20 {
     entry:
       %2 = lt %1, 5 : i64
       %3 = load %0 : i64
       branch %2, yes, no
     yes:
       return %3
     no:
       return 0
     }"))

(test
  ir-exec-inputs-that-meet
  (differs!
    "a number next to a length and one next to minus that"
    "return 1|return 2"
    "function @f(p=%0:String, a=%1:i64, b=%2:i64) -> i64 vars 20 {
     entry:
       %3 = word %0, 1 : i64
       %4 = sub %1, %3 : i64
       %5 = add %4, 1 : i64
       %6 = le %5, 2 : u64
       branch %6, near, no
     near:
       %7 = add %1, %2 : i64
       %8 = add %7, 1 : i64
       %9 = le %8, 2 : u64
       branch %9, big, no
     big:
       %10 = gt %1, 5 : i64
       branch %10, yes, no
     yes:
       return 1
     no:
       return 2
     }"
    "function @f(p=%0:String, a=%1:i64, b=%2:i64) -> i64 vars 20 {
     entry:
       return 2
     }")
  (same!
    "nothing changed for them"
    "function @f(p=%0:String, a=%1:i64, b=%2:i64) -> i64 vars 20 {
     entry:
       %3 = word %0, 1 : i64
       %4 = sub %1, %3 : i64
       %5 = add %4, 1 : i64
       %6 = le %5, 2 : u64
       branch %6, near, no
     near:
       %7 = add %1, %2 : i64
       %8 = add %7, 1 : i64
       %9 = le %8, 2 : u64
       branch %9, big, no
     big:
       %10 = gt %1, 5 : i64
       branch %10, yes, no
     yes:
       return 1
     no:
       return 2
     }"
    "function @f(p=%0:String, a=%1:i64, b=%2:i64) -> i64 vars 20 {
     entry:
       %3 = word %0, 1 : i64
       %4 = add %1, 1 : i64
       %5 = sub %4, %3 : i64
       %6 = le %5, 2 : u64
       branch %6, near, no
     near:
       %7 = add %1, %2 : i64
       %8 = add %7, 1 : i64
       %9 = le %8, 2 : u64
       branch %9, big, no
     big:
       %10 = gt %1, 5 : i64
       branch %10, yes, no
     yes:
       return 1
     no:
       return 2
     }"))

(test
  ir-exec-tail-calls
  (same!
    "a result copied into the memory for its own"
    "function @f(r=%0:u64, n=%1:i64) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 24 align 8 output (Array i64 3) result u64 params (u64 i64) source (-> i64 (Array i64 3)) {
     entry:
       %2 = gt %1, 0 : i64
       branch %2, more, done
     more:
       %3 = sub %1, 1 : i64
       %5 = addr_of %4 storage 3 : (Array i64 3)
       %6 = call f([sret arg 0] %5, %3) : u64
       copy_bytes %0, %5, 24
       return %0
     done:
       store_ptr %0, 7 : i64
       return %0
     }"
    "function @f(r=%0:u64, n=%1:i64) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 24 align 8 output (Array i64 3) result u64 params (u64 i64) source (-> i64 (Array i64 3)) {
     entry:
       jump head
     head:
       %7 = phi [%1, entry], [%3, more] : i64
       %2 = gt %7, 0 : i64
       branch %2, more, done
     more:
       %3 = sub %7, 1 : i64
       jump head
     done:
       store_ptr %0, 7 : i64
       return %0
     }")
  (differs!
    "another array is copied there"
    "call f"
    "function @f(r=%0:u64, n=%1:i64) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 24 align 8 output (Array i64 3) result u64 params (u64 i64) source (-> i64 (Array i64 3)) {
     entry:
       %2 = gt %1, 0 : i64
       branch %2, more, done
     more:
       %3 = sub %1, 1 : i64
       %5 = addr_of %4 storage 3 : (Array i64 3)
       %6 = call f([sret arg 0] %5, %3) : u64
       copy_bytes %0, %0, 24
       return %0
     done:
       store_ptr %0, 7 : i64
       return %0
     }"
    "function @f(r=%0:u64, n=%1:i64) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 24 align 8 output (Array i64 3) result u64 params (u64 i64) source (-> i64 (Array i64 3)) {
     entry:
       jump head
     head:
       %7 = phi [%1, entry], [%3, more] : i64
       %2 = gt %7, 0 : i64
       branch %2, more, done
     more:
       %3 = sub %7, 1 : i64
       jump head
     done:
       store_ptr %0, 7 : i64
       return %0
     }")
  (same!
    "through a function value"
    "function @f(n=%0:i64, a=%1:i64) -> i64 vars 20 {
     entry:
       %2 = mov fn@f : (-> i64 i64 i64)
       %3 = gt %0, 0 : i64
       branch %3, more, done
     more:
       %4 = sub %0, 1 : i64
       %5 = add %1, 1 : i64
       tailcall* %2(%4, %5) : (-> i64 i64 i64)
     done:
       return %1
     }"
    "function @f(n=%0:i64, a=%1:i64) -> i64 vars 20 {
     entry:
       jump head
     head:
       %6 = phi [%0, entry], [%4, more] : i64
       %7 = phi [%1, entry], [%5, more] : i64
       %3 = gt %6, 0 : i64
       branch %3, more, done
     more:
       %4 = sub %6, 1 : i64
       %5 = add %7, 1 : i64
       jump head
     done:
       return %7
     }")
  (differs!
    "through a function value, with another step"
    "return"
    "function @f(n=%0:i64, a=%1:i64) -> i64 vars 20 {
     entry:
       %2 = mov fn@f : (-> i64 i64 i64)
       %3 = gt %0, 0 : i64
       branch %3, more, done
     more:
       %4 = sub %0, 1 : i64
       %5 = add %1, 1 : i64
       tailcall* %2(%4, %5) : (-> i64 i64 i64)
     done:
       return %1
     }"
    "function @f(n=%0:i64, a=%1:i64) -> i64 vars 20 {
     entry:
       jump head
     head:
       %6 = phi [%0, entry], [%4, more] : i64
       %7 = phi [%1, entry], [%5, more] : i64
       %3 = gt %6, 0 : i64
       branch %3, more, done
     more:
       %4 = sub %6, 1 : i64
       %5 = add %7, 2 : i64
       jump head
     done:
       return %7
     }"))

(test
  ir-exec-local-addresses
  (same!
    "a pair with a local address, stored whole or in halves"
    "function @f(p=%0:(MutPtr u8), n=%1:i64) -> unit vars 20 {
     entry:
       %3 = addr_of %2 storage 1 : i64
       store_ptr %3, 1 : i64
       %5 = addr_of %4 storage 1 : i64
       store_ptr %5, 5 : i64
       %6 = pack [%5, %1] : String
       store_ptr %0, %6 : String
       return
     }"
    "function @f(p=%0:(MutPtr u8), n=%1:i64) -> unit vars 20 {
     entry:
       %5 = addr_of %4 storage 1 : i64
       store_ptr %5, 5 : i64
       store_ptr %0, %5 : u64
       %7 = gep %0, 8 : u8
       %8 = add %1, 0 : i64
       store_ptr %7, %8 : i64
       return
     }")
  (differs!
    "its second half is off by one"
    "object"
    "function @f(p=%0:(MutPtr u8), n=%1:i64) -> unit vars 20 {
     entry:
       %3 = addr_of %2 storage 1 : i64
       store_ptr %3, 1 : i64
       %5 = addr_of %4 storage 1 : i64
       store_ptr %5, 5 : i64
       %6 = pack [%5, %1] : String
       store_ptr %0, %6 : String
       return
     }"
    "function @f(p=%0:(MutPtr u8), n=%1:i64) -> unit vars 20 {
     entry:
       %5 = addr_of %4 storage 1 : i64
       store_ptr %5, 5 : i64
       store_ptr %0, %5 : u64
       %7 = gep %0, 8 : u8
       %8 = add %1, 1 : i64
       store_ptr %7, %8 : i64
       return
     }")
  (same!
    "a number computed from an address, a dead local gone"
    "function @f(p=%0:(MutPtr u8), n=%1:i64) -> unit vars 20 {
     entry:
       %3 = addr_of %2 storage 1 : i64
       store_ptr %3, 1 : i64
       %5 = addr_of %4 storage 1 : i64
       store_ptr %5, 5 : i64
       %6 = cast %5 : u64 to i64
       %7 = sub 7, %6 : i64
       store_ptr %0, %7 : i64
       return
     }"
    "function @f(p=%0:(MutPtr u8), n=%1:i64) -> unit vars 20 {
     entry:
       %5 = addr_of %4 storage 1 : i64
       store_ptr %5, 5 : i64
       %6 = cast %5 : u64 to i64
       %7 = sub 7, %6 : i64
       store_ptr %0, %7 : i64
       return
     }")
  (differs!
    "another number computed from it"
    "object"
    "function @f(p=%0:(MutPtr u8), n=%1:i64) -> unit vars 20 {
     entry:
       %3 = addr_of %2 storage 1 : i64
       store_ptr %3, 1 : i64
       %5 = addr_of %4 storage 1 : i64
       store_ptr %5, 5 : i64
       %6 = cast %5 : u64 to i64
       %7 = sub 7, %6 : i64
       store_ptr %0, %7 : i64
       return
     }"
    "function @f(p=%0:(MutPtr u8), n=%1:i64) -> unit vars 20 {
     entry:
       %5 = addr_of %4 storage 1 : i64
       store_ptr %5, 5 : i64
       %6 = cast %5 : u64 to i64
       %7 = sub 8, %6 : i64
       store_ptr %0, %7 : i64
       return
     }"))

(test
  ir-exec-indirect-calls
  (differs!
    "a global kept across a call that can reach its writer"
    "return"
    "global @len : i64 = 4
     function @shrink() -> unit vars 0 {
     entry:
       store @len, 1 : i64
       return
     }
     function @other() -> unit vars 0 {
     entry:
       return
     }
     function @table() -> (-> unit) vars 1 {
     entry:
       return fn@shrink
     }
     function @f(g=%0:(-> unit)) -> i64 vars 20 {
     entry:
       %1 = load &@len : i64
       %2 = call* %0() : unit abi (-> unit)
       %8 = load &@len : i64
       return %8
     }"
    "function @f(g=%0:(-> unit)) -> i64 vars 20 {
     entry:
       %1 = load &@len : i64
       %2 = call* %0() : unit abi (-> unit)
       return %1
     }")
  (same!
    "a global nothing writes is kept"
    "global @len : i64 = 4
     function @f(g=%0:(-> unit)) -> i64 vars 20 {
     entry:
       %1 = load &@len : i64
       %2 = call* %0() : unit abi (-> unit)
       %9 = load &@len : i64
       return %9
     }"
    "function @f(g=%0:(-> unit)) -> i64 vars 20 {
     entry:
       %1 = load &@len : i64
       %2 = call* %0() : unit abi (-> unit)
       return %1
     }"))

(test
  ir-exec-steps
  (differs!
    "it ended before and now it never does"
    "return 5|still running"
    "function @f(a=%0:i64) -> i64 vars 20 {
     entry:
       jump head
     head:
       %1 = phi [0, entry], [%2, head] : i64
       %2 = add %1, 1 : i64
       %3 = lt %2, 9 : i64
       branch %3, head, done
     done:
       return 5
     }"
    "function @f(a=%0:i64) -> i64 vars 20 {
     entry:
       jump head
     head:
       %1 = phi [0, entry], [%2, head] : i64
       %2 = add %1, 0 : i64
       %3 = lt %2, 9 : i64
       branch %3, head, done
     done:
       return 5
     }")
  (same!
    "it takes twenty times as many steps"
    "function @f(a=%0:i64) -> i64 vars 20 {
     entry:
       jump head
     head:
       %1 = phi [0, entry], [%2, head] : i64
       %2 = add %1, 25 : i64
       %3 = lt %2, 5000 : i64
       branch %3, head, done
     done:
       return 5
     }"
    "function @f(a=%0:i64) -> i64 vars 20 {
     entry:
       jump head
     head:
       %1 = phi [0, entry], [%2, head] : i64
       %2 = add %1, 1 : i64
       %3 = lt %2, 5000 : i64
       branch %3, head, done
     done:
       return 5
     }")
  (same!
    "both sides still running"
    "extern @out symbol \"out\" : (-> i64 unit) abi c
     function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       jump loop
     loop:
       %2 = call out(1) : unit
       jump loop
     }"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %3 = mov 1 : i64
       jump loop
     loop:
       %2 = call out(1) : unit
       jump loop
     }")
  (differs!
    "it returned before the calls the other side made"
    "call out|end"
    "extern @out symbol \"out\" : (-> i64 unit) abi c
     function @f() -> unit vars 20 {
     entry:
       jump loop
     loop:
       %0 = call out(1) : unit
       jump loop
     }"
    "function @f() -> unit vars 20 {
     entry:
       return
     }")
  (differs!
    "the unfinished side already differs"
    "argument 0 = 1|argument 0 = 2"
    "extern @out symbol \"out\" : (-> i64 unit) abi c
     function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       jump loop
     loop:
       %2 = call out(1) : unit
       jump loop
     }"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       jump loop
     loop:
       %2 = call out(2) : unit
       jump loop
     }"))

;; `f` with functions in front of it that write one byte of the caller's.
(define (with-setters [f : String]) : String
  (str_cat.str-cat
    "global @flag : bool = false
     extern @cbool symbol \"cbool\" : (-> (MutPtr bool) unit) abi c
     extern @cbyte symbol \"cbyte\" : (-> (MutPtr u8) unit) abi c
     function @even(p=%0:(MutPtr Flag), n=%1:i64) -> unit vars 8 {
     entry:
       %2 = safe_mod %1, 2 : i64
       %3 = eq %2, 0 : i64
       %4 = cast %3 : bool to u64
       %5 = gep %0, 0 : u8
       store_ptr %5, %4 : u8
       return
     }
     function @flagged(p=%0:(MutPtr bool)) -> unit vars 7 {
     entry:
       %6 = load &@flag : bool
       store_ptr %0, %6 : bool
       return
     }
     function @byte(p=%0:(MutPtr u8), n=%1:u8) -> unit vars 2 {
     entry:
       store_ptr %0, %1 : u8
       return
     }
     function @joined(p=%0:(MutPtr u8), c=%1:bool) -> unit vars 4 {
     entry:
       %2 = cast %1 : bool to u64
       branch %1, yes, done
     yes:
       jump done
     done:
       %3 = phi [200, yes], [%2, entry] : u64
       store_ptr %0, %3 : u8
       return
     }
     function @twice(p=%0:(MutPtr u8), c=%1:bool) -> unit vars 4 {
     entry:
       branch %1, yes, no
     yes:
       store_ptr %0, 200 : u8
       return
     no:
       %2 = cast %1 : bool to u64
       store_ptr %0, %2 : u8
       return
     }
     function @either(p=%0:(MutPtr u8), c=%1:bool) -> unit vars 4 {
     entry:
       branch %1, yes, no
     yes:
       %2 = mov 200 : u64
       jump done
     no:
       %2 = cast %1 : bool to u64
       jump done
     done:
       store_ptr %0, %2 : u8
       return
     }
     "
    f))

;; A local byte that `call` writes, read with a branch or as a number.
(define (with-branch [call : String]) : String
  (str_cat.str-cat
    "function @f(n=%0:i64, b=%1:u8, c=%2:bool) -> i64 vars 20 {
     entry:
       %4 = addr_of %3 storage 1 : bool
       store_ptr %4, true : bool
       %5 = "
    call
    " : unit
       %6 = load %4 : bool
       branch %6, yes, no
     yes:
       return 1
     no:
       return 0
     }"))

(define (with-number [call : String]) : String
  (str_cat.str-cat
    "function @f(n=%0:i64, b=%1:u8, c=%2:bool) -> i64 vars 20 {
     entry:
       %4 = addr_of %3 storage 1 : bool
       store_ptr %4, true : bool
       %5 = "
    call
    " : unit
       %6 = load %4 : bool
       %7 = cast %6 : bool to i64
       return %7
     }"))

(define (as-number! [name : String] [call : String]) : unit
  (same!
    name
    (with-setters (with-branch (string.copy call)))
    (with-number call)))

(define (not-as-number! [name : String] [call : String]) : unit
  (differs!
    name
    "|return 1|return "
    (with-setters (with-branch (string.copy call)))
    (with-number call)))

(test
  ir-exec-bools-a-callee-writes
  (as-number! "stored as a byte" "call even(%4, %0)")
  (as-number! "from a global" "call flagged(%4)")
  (as-number! "behind a pointer to a bool" "call cbool(%4)")
  (not-as-number! "any byte" "call byte(%4, %1)")
  (not-as-number! "any byte, by code without a body" "call cbyte(%4)")
  (not-as-number! "a bool or another number" "call either(%4, %2)")
  (not-as-number! "the same as a phi" "call joined(%4, %2)")
  (not-as-number! "the same with two stores" "call twice(%4, %2)")
  (differs!
    "the byte from before the call"
    "|return 0|return 1"
    (with-setters (with-branch "call even(%4, %0)"))
    "function @f(n=%0:i64, b=%1:u8, c=%2:bool) -> i64 vars 20 {
     entry:
       %4 = addr_of %3 storage 1 : bool
       store_ptr %4, true : bool
       %5 = call even(%4, %0) : unit
       return 1
     }"))

(test
  ir-exec-a-self-call-and-its-return
  (let
    [head
      "function @f(n=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gt %0, 0 : i64
       branch %1, more, done
     done:
       return %0
     more:
       %2 = sub %0, 1 : i64
       %3 = call f(%2) : i64
       "]
    (same!
      "come together"
      (str_cat.str-cat
        (string.copy head)
        "%5 = addr_of %4 storage 1 : i64
       store_ptr %5, %3 : i64
       %6 = load %5 : i64
       return %6
     }")
      (str_cat.str-cat (string.copy head) "return %3
     }"))
    (differs!
      "but what was added is lost"
      "return"
      (str_cat.str-cat
        (string.copy head)
        "%4 = add %3, 1 : i64
       return %4
     }")
      (str_cat.str-cat (string.copy head) "return %3
     }"))
    (differs!
      "but with another argument"
      "return"
      (str_cat.str-cat (string.copy head) "return %3
     }")
      "function @f(n=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gt %0, 0 : i64
       branch %1, more, done
     done:
       return %0
     more:
       %2 = sub %0, 2 : i64
       %3 = call f(%2) : i64
       return %3
     }")))

;; `f` copies eight bytes, or only the first four, for a callee that `reads` them.
(define (with-copy [bytes : String]) : String
  (str_cat.str-cat
    "function @f(p=%0:(Ptr u8), i=%1:i64, j=%2:i64) -> i64 vars 20 {
     entry:
       %4 = addr_of %3 storage 1 : i64
       copy_bytes %4, %0, "
    bytes
    "
       %5 = call at(%4, %1, %2) : i64
       return %5
     }"))

(define (with-reader [reads : String]) : String
  (str_cat.str-cat
    "function @at(p=%0:(Ptr u8), i=%1:i64, j=%2:i64) -> i64 vars 20 {
     entry:
       "
    reads
    "
       return %5
     }
     "
    (with-copy "8")))

(define (reads-more! [name : String] [reads : String]) : unit
  (differs! name "call at|call at" (with-reader reads) (with-copy "4")))

(test
  ir-exec-how-far-a-callee-reads
  (same!
    "an index checked against four"
    (with-reader
      "bounds_check %1, 4 message \"m\"
       %3 = gep %0, %1 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64")
    (with-copy "4"))
  (differs!
    "one of the four is another"
    "call at|call at"
    (with-reader
      "bounds_check %1, 4 message \"m\"
       %3 = gep %0, %1 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64")
    "function @f(p=%0:(Ptr u8), i=%1:i64, j=%2:i64) -> i64 vars 20 {
     entry:
       %4 = addr_of %3 storage 1 : i64
       copy_bytes %4, %0, 4
       %6 = gep %4, 3 : u8
       store_ptr %6, 7 : u8
       %5 = call at(%4, %1, %2) : i64
       return %5
     }")
  (same!
    "the index is a copy of what is checked"
    (with-reader
      "%6 = cast %1 : i64 to i64
       bounds_check %1, 4 message \"m\"
       %3 = gep %0, %6 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64")
    (with-copy "4"))
  (same!
    "two of two bytes each, copied"
    (with-reader
      "%7 = addr_of %6 storage 1 : i64
       bounds_check %1, 2 message \"m\"
       %8 = mul %1, 2 : i64
       %9 = gep %0, %8 : u8
       %3 = gep %9, 0 : u8
       copy_bytes %7, %3, 2
       %4 = load %7 : u16
       %5 = cast %4 : u16 to i64")
    (with-copy "4"))
  (reads-more!
    "two of three bytes each, copied"
    "%7 = addr_of %6 storage 1 : i64
       bounds_check %1, 2 message \"m\"
       %8 = mul %1, 3 : i64
       %3 = gep %0, %8 : u8
       copy_bytes %7, %3, 2
       %4 = load %7 : u16
       %5 = cast %4 : u16 to i64")
  (reads-more!
    "a byte behind the element"
    "bounds_check %1, 4 message \"m\"
       %6 = gep %0, %1 : u8
       %3 = gep %6, 1 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64")
  (reads-more!
    "a copy of its low byte is checked"
    "%6 = mov %1 : u8
       bounds_check %6, 4 message \"m\"
       %3 = gep %0, %1 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64")
  (reads-more!
    "a copy that is stored to after the check"
    "%6 = mov %2 : i64
       %7 = addr_of %6 storage 1 : i64
       bounds_check %2, 4 message \"m\"
       store_ptr %7, %1 : i64
       %3 = gep %0, %6 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64")
  (reads-more!
    "a signed low byte, which can be negative"
    "bounds_check %1, 256 message \"m\"
       %6 = mov %1 : i8
       %7 = gep %0, %6 : u8
       %3 = gep %7, 8 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64")
  (reads-more!
    "the same as a cast"
    "bounds_check %1, 256 message \"m\"
       %6 = cast %1 : i8 to i64
       %7 = gep %0, %6 : u8
       %3 = gep %7, 8 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64")
  (reads-more!
    "a multiple in one signed byte"
    "bounds_check %1, 128 message \"m\"
       %6 = mul %1, 2 : i8
       %7 = gep %0, %6 : u8
       %3 = gep %7, 8 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64")
  (reads-more!
    "a copy from before the index changed"
    "%6 = mov %1 : i64
       %1 = and %1, 3 : i64
       bounds_check %1, 4 message \"m\"
       %3 = gep %0, %6 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64")
  (reads-more!
    "against five"
    "bounds_check %1, 5 message \"m\"
       %3 = gep %0, %1 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64")
  (reads-more!
    "of two bytes each"
    "bounds_check %1, 3 message \"m\"
       %3 = gep %0, %1 : u16
       %4 = load %3 : u16
       %5 = cast %4 : u16 to i64")
  (reads-more!
    "from the fourth byte on"
    "bounds_check %1, 4 message \"m\"
       %6 = gep %0, 4 : u8
       %3 = gep %6, %1 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64")
  (reads-more!
    "another index is checked"
    "bounds_check %2, 4 message \"m\"
       %3 = gep %0, %1 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64")
  (reads-more!
    "the index changes after its check"
    "bounds_check %1, 4 message \"m\"
       %1 = add %1, 4 : i64
       %3 = gep %0, %1 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64"))

;; The check in `at` becomes a branch, which says less about how far it reads.
;; Judging `h` again with the bodies of now must not leave their summaries.
(test
  ir-exec-first-summaries-stay
  (let
    [cell
      (program
        (str_cat.str-cat
          "global @w : i64 = 7
     "
          (with-reader
            "bounds_check %1, 4 message \"m\"
       %3 = gep %0, %1 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64
       return %5
     }
     function @g() -> i64 vars 1 {
     entry:
       %0 = load &@w : i64
       return 1
     }
     function @h() -> unit vars 1 {
     entry:
       store @w, 5 : i64
       return
     }
     function @unused() -> i64 vars 6 {
     entry:
       %5 = mov 1 : i64")))]
    [x (&mut (array-ref cell 0))]
    (step!
      x
      "forward"
      "function @g() -> i64 vars 1 {
     entry:
       return 1
     }")
    (step!
      x
      "range"
      "function @at(p=%0:(Ptr u8), i=%1:i64, j=%2:i64) -> i64 vars 20 {
     entry:
       %6 = lt %1, 4 : u64
       branch %6, fine, bad
     fine:
       %3 = gep %0, %1 : u8
       %4 = load %3 : u8
       %5 = cast %4 : u8 to i64
       return %5
     bad:
       %7 = call tl_oob_abort() : never
       return 0
     }")
    (test.assert-string-eq
      (step!
        x
        "dead_global_store"
        "function @h() -> unit vars 1 {
     entry:
       return
     }")
      ""
      "no function reads the global any more")
    (test.assert-string-eq
      (step! x "copy" (with-copy "4"))
      ""
      "what the callee reads is as before")))

;; `f` stores two words of `p` in memory and gives that to a callee that reads
;; somewhere in it: one that calls out, and one that only returns what it read.
(define (with-stored [memory : String] [words : String]) : String
  (with-send
    (str_cat.str-cat
      "function @any(p=%0:(Ptr i64), i=%1:i64) -> i64 vars 4 {
     entry:
       %2 = gep %0, %1 : i64
       %3 = load %2 : i64
       return %3
     }
     "
      (only-stored memory words))))

(define (only-stored [memory : String] [words : String]) : String
  (str_cat.str-cat
    "function @f(p=%0:(Ptr i64), q=%1:(MutPtr i64), i=%2:i64) -> i64 vars 20 {
     entry:
       %3 = load %0 : i64
       %4 = gep %0, 1 : i64
       %5 = load %4 : i64
       %6 = add %3, 0 : i64
       %7 = add %5, 0 : i64
       "
    memory
    "
       %9 = gep %8, 1 : i64
       "
    words
    "
       %10 = call send(%8, %2) : unit
       %11 = call any(%8, %2) : i64
       return %11
     }"))

(define (stored! [name : String] [memory : String]) : unit
  (let
    [name (& name)]
    [memory (& memory)]
    [before "store_ptr %8, %6 : i64
       store_ptr %9, %7 : i64"]
    (same!
      (str_cat.str-cat name ", the same words")
      (with-stored (string.copy memory) (string.copy before))
      (only-stored
        (string.copy memory)
        "store_ptr %8, %3 : i64
       store_ptr %9, %5 : i64"))
    (differs!
      (str_cat.str-cat name ", another first word")
      "callee reads"
      (with-stored (string.copy memory) (string.copy before))
      (only-stored
        (string.copy memory)
        "store_ptr %8, %5 : i64
       store_ptr %9, %5 : i64"))
    (differs!
      (str_cat.str-cat name ", another second word")
      "callee reads"
      (with-stored (string.copy memory) (string.copy before))
      (only-stored
        (string.copy memory)
        "store_ptr %8, %3 : i64
       store_ptr %9, %3 : i64"))
    (differs!
      (str_cat.str-cat name ", the first word is not stored")
      "callee reads"
      (with-stored (string.copy memory) (string.copy before))
      (only-stored (string.copy memory) "store_ptr %9, %5 : i64"))))

(test
  ir-exec-stored-input-words
  (stored! "input memory" "%8 = mov %1 : (MutPtr i64)")
  (stored! "allocated memory" "%8 = call tl_alloc(16) : u64")
  (same!
    "a word stored where it was"
    (with-stored
      "%8 = mov %0 : (Ptr i64)"
      "store_ptr %8, %6 : i64
       store_ptr %9, %7 : i64")
    (only-stored "%8 = mov %0 : (Ptr i64)" "%12 = mov 0 : i64"))
  (differs!
    "a word stored where another was"
    "callee reads"
    (with-stored "%8 = mov %0 : (Ptr i64)" "store_ptr %9, %7 : i64")
    (only-stored "%8 = mov %0 : (Ptr i64)" "store_ptr %9, %6 : i64")))

;; A C struct result is written through the first argument, and a struct in
;; memory is one argument. The parameters after them keep their own types.
(define c-struct-externs : String
  "extern @zero symbol \"zero\" : (-> Big) abi c return-storage sysv arg 0 bytes 24 align 8 output Big result u64 params (u64) source (-> Big)
   extern @tail symbol \"tail\" : (-> Big) abi c-varargs:(Tuple u64 (MutPtr i64) f32) return-storage sysv arg 0 bytes 24 align 8 output Big result u64 params (u64) source (-> Big)
   extern @target symbol \"target\" : (-> (MutPtr i64) f32 Big) abi c return-storage sysv arg 0 bytes 24 align 8 output Big result u64 params (u64 (MutPtr i64) f32) source (-> (MutPtr i64) f32 Big)
   extern @modify symbol \"modify\" : (-> __tl_internal_abi_mem_s24__Big f64 (MutPtr i64) Big) abi c return-storage sysv arg 0 bytes 24 align 8 output Big result u64 params (u64 __tl_internal_abi_mem_s24__Big f64 (MutPtr i64)) source (-> Big f64 (MutPtr i64) Big)
   ")

;; `call` between a store to %1 and a read of it, which gives `result`.
(define (around-c-call [call : (& str)] [result : (& str)]) : String
  (str_cat.str-cat
    "function @f(s=%0:i64) -> i64 vars 12 {
     entry:
       %1 = addr_of %2 storage 1 : i64
       store_ptr %1, 13 : i64
       %3 = addr_of %4 storage 3 : Big
       %5 = addr_of %6 storage 3 : Big
       %8 = gep %5, 1 : i64
       %9 = gep %5, 2 : i64
       store_ptr %5, 1 : i64
       store_ptr %8, 2 : i64
       store_ptr %9, 3 : i64
       %7 = call "
    call
    " : u64
       %10 = load %1 : i64
       return "
    result
    "
     }"))

(define (with-c-structs [f : String]) : String
  (str_cat.str-cat (string.copy (& c-struct-externs)) f))

(define (writes-through! [name : (& str)] [call : (& str)]) : unit
  (let
    [before (with-c-structs (around-c-call call "%10"))]
    (same!
      (string.copy name)
      (string.copy (& before))
      (around-c-call call "%10"))
    (differs! (string.copy name) "return" before (around-c-call call "13"))))

(test
  ir-exec-c-struct-result-without-parameters
  (same!
    "a call without parameters leaves the local alone"
    (with-c-structs (around-c-call "zero([sret arg 0] %3)" "%10"))
    (around-c-call "zero([sret arg 0] %3)" "13")))

(test
  ir-exec-c-struct-result-and-pointer
  (writes-through!
    "a pointer after a hidden result"
    "target([sret arg 0] %3, %1, float-bits:1069547520)"))

(test
  ir-exec-c-struct-in-memory-and-pointer
  (writes-through!
    "a pointer after a struct in memory"
    "modify([sret arg 0] %3, %5, float-bits:0, %1)"))

(test
  ir-exec-c-variadic-tail-pointer
  (writes-through!
    "a pointer in a variadic tail"
    "tail([sret arg 0] %3, %1, float-bits:0)"))

(define (check-c-pair!
  [name : (& str)]
  [before : String]
  [after : String]
  [different? : bool]) : unit
  (let
    [cell (program before)]
    [x (&mut (array-ref cell 0))]
    [text (step! x "changed" after)]
    (test.assert-true (> x.inputs 0) "the pair ran")
    (test.assert-i64-eq x.unknown 0 "the verdict is known")
    (test.assert-i64-eq x.before.end exec.end-return "the original returned")
    (test.assert-i64-eq x.log.end exec.end-return "the replacement returned")
    (if different?
      (test.assert-true
        (> (string.string-length (& text)) 0)
        (string.copy name))
      (test.assert-string-eq text "" (string.copy name)))))

(define (with-c-values [tail : (& str)]) : String
  (str_cat.str-cat
    "function @f() -> i64 vars 10 {
     entry:
       %1 = addr_of %0 storage 3 : Big
       %2 = call get([sret arg 0] %1) : u64
       %5 = addr_of %4 storage 3 : Big
       %6 = call get([sret arg 0] %5) : u64
       %7 = gep %1, 0 : u8
       "
    tail
    "
       return %9
     }"))

(define (with-c-get [decl : (& str)] [f : String]) : String
  (str_cat.str-cat
    "extern @get symbol \"get\" : (-> Big) abi c return-storage sysv arg 0 bytes 24 align 8 output Big result u64 params (u64) source (-> Big)
     "
    decl
    "
     "
    f))

(define (check-c-values!
  [decl : (& str)]
  [a : (& str)]
  [b : (& str)]
  [different? : bool]) : unit
  (check-c-pair!
    b
    (with-c-get decl (with-c-values a))
    (with-c-values b)
    different?))

(define c-take : String
  "extern @take symbol \"take\" : (-> __tl_internal_abi_mem_s24__Big i64) abi c")

(test
  ir-exec-c-distinct-results
  (check-c-values! (& c-take) "%9 = load %1 : i64" "%9 = load %5 : i64" true)
  (check-c-values!
    (& c-take)
    "%9 = call take(%1) : i64"
    "%9 = call take(%7) : i64"
    false))

(test
  ir-exec-c-swapped-value
  (check-c-values!
    (& c-take)
    "%9 = call take(%1) : i64"
    "%9 = call take(%5) : i64"
    true))

(test
  ir-exec-c-swapped-variadic-value
  (check-c-values!
    "extern @take...mem24.i32. symbol \"take\" : (-> __tl_internal_abi_mem_s24__Big i64) abi c-varargs:(Tuple __tl_internal_abi_mem_s24__Big i32)"
    "%9 = call take...mem24.i32.(%1, 1) : i64"
    "%9 = call take...mem24.i32.(%5, 1) : i64"
    true))

(test
  ir-exec-c-swapped-indirect-value
  (check-c-values!
    "extern @take symbol \"take\" : (CFunc non-null (-> Big i64)) abi c"
    "%8 = load &@take : (CFunc non-null (-> Big i64))
     %9 = call_c* %8(%1) : (-> __tl_internal_abi_mem_s24__Big i64)"
    "%8 = load &@take : (CFunc non-null (-> Big i64))
     %9 = call_c* %8(%5) : (-> __tl_internal_abi_mem_s24__Big i64)"
    true))

(define (c-result-at [offset : (& str)] [field : (& str)]) : String
  (str_cat.str-cat
    "function @f() -> i32 vars 8 {
     entry:
       %1 = addr_of %0 storage 4 : (Array i32 8)
       %2 = gep %1, "
    offset
    " : u8
       %3 = call get(%2) : u64
       %4 = gep %2, 4 : u8
       %5 = load %2 : i32
       %6 = load %4 : i32
       %7 = load %2 : i32
       return "
    field
    "
     }"))

(define (with-five [f : String]) : String
  (str_cat.str-cat
    "extern @get symbol \"get\" : (-> Five) abi c return-storage sysv arg 0 bytes 20 align 4 output Five result u64 params (u64) source (-> Five)
     "
    f))

(test
  ir-exec-c-word-aligned-fields
  (check-c-pair!
    "same first field"
    (with-five (c-result-at "4" "%5"))
    (c-result-at "4" "%7")
    false)
  (check-c-pair!
    "same first field at either offset"
    (with-five (c-result-at "8" "%5"))
    (c-result-at "4" "%5")
    false)
  (check-c-pair!
    "distinct fields at offset 8"
    (with-five (c-result-at "8" "%5"))
    (c-result-at "8" "%6")
    true))

(test
  ir-exec-c-half-word-aligned-fields
  (check-c-pair!
    "distinct fields at offset 4"
    (with-five (c-result-at "4" "%5"))
    (c-result-at "4" "%6")
    true))

(test
  ir-exec-c-same-second-field
  (check-c-pair!
    "same second field at either offset"
    (with-five (c-result-at "8" "%6"))
    (c-result-at "4" "%6")
    false))

(define (with-c-forward [f : String]) : String
  (with-c-structs
    (str_cat.str-cat
      "function @forward(r=%0:u64, p=%1:(MutPtr i64), f=%2:f32) -> u64 vars 4 abi return-storage internal-leading arg 0 bytes 24 align 8 output Big result u64 params (u64 (MutPtr i64) f32) source (-> (MutPtr i64) f32 Big) {
       entry:
         %3 = call target(%0, %1, %2) : u64
         return %0
       }
       "
      f)))

(define (c-output [call : (& str)] [result : (& str)]) : String
  (str_cat.str-cat
    "function @f(p=%0:(MutPtr i64)) -> i64 vars 7 {
     entry:
       %2 = addr_of %1 storage 4 : (Array i64 4)
       %3 = gep %2, 24 : u8
       store_ptr %2, 13 : i64
       store_ptr %3, 37 : i64
       %4 = call "
    call
    " : u64
       %5 = load %2 : i64
       %6 = load %3 : i64
       return "
    result
    "
     }"))

(define (check-c-output!
  [call : (& str)]
  [load : (& str)]
  [value : (& str)]
  [different? : bool]) : unit
  (check-c-pair!
    call
    (with-c-forward (c-output call load))
    (c-output call value)
    different?))

(test
  ir-exec-c-zero-fixed-outputs
  (check-c-output! "zero([sret arg 0] %2)" "%5" "13" true)
  (check-c-pair!
    "a variadic call without fixed parameters writes its result"
    (str_cat.str-cat
      "extern @var...u64.i32. symbol \"var\" : (-> Big) abi c-varargs:(Tuple u64 i32) return-storage sysv arg 0 bytes 24 align 8 output Big result u64 params (u64) source (-> Big)
       "
      (c-output "var...u64.i32.([sret arg 0] %2, 1)" "%5"))
    (c-output "var...u64.i32.([sret arg 0] %2, 1)" "13")
    true))

(test
  ir-exec-c-forwarded-output-write
  (check-c-output!
    "forward([sret arg 0] %2, %0, float-bits:1069547520)"
    "%5"
    "13"
    true))

(test
  ir-exec-c-marked-output-bounds
  (check-c-output!
    "target([sret arg 0] %2, %0, float-bits:1069547520)"
    "%6"
    "37"
    false))

(test
  ir-exec-c-unmarked-output-bounds
  (check-c-output! "target(%2, %0, float-bits:1069547520)" "%6" "37" false))

(test
  ir-exec-c-forwarded-output-bounds
  (check-c-output! "forward(%2, %0, float-bits:1069547520)" "%6" "37" false))

(define (c-observed-byte [offset : (& str)] [value : (& str)]) : String
  (str_cat.str-cat
    "function @f() -> i64 vars 6 {
     entry:
       %1 = addr_of %0 storage 4 : (Array i32 8)
       %2 = gep %1, 4 : u8
       %3 = call get([sret arg 0] %2) : u64
       %4 = gep %2, "
    offset
    " : u8
       store_ptr %4, "
    value
    " : u8
       %5 = call take(%2) : i64
       return %5
     }"))

(define (check-c-byte! [offset : (& str)] [different? : bool]) : unit
  (check-c-pair!
    (str_cat.str-cat "byte at offset " offset)
    (with-five
      (str_cat.str-cat
        "extern @take symbol \"take\" : (-> __tl_internal_abi_mem_s20__Five i64) abi c
         "
        (c-observed-byte offset "1")))
    (c-observed-byte offset "2")
    different?))

(test
  ir-exec-c-memory-extent
  (check-c-byte! "19" true)
  (check-c-byte! "20" false))

(define (c-value-in [address : (& str)] [arg : (& str)]) : String
  (str_cat.str-cat
    "function @f() -> i64 vars 7 {
     entry:
       %1 = addr_of %0 storage 3 : Big
       %3 = addr_of %2 storage 4 : (Array i64 4)
       %4 = gep %3, 8 : u8
       %5 = call get([sret arg 0] "
    address
    ") : u64
       "
    arg
    "
       return %6
     }"))

(define (check-c-storage! [name : (& str)] [other : String]) : unit
  (let
    [whole (c-value-in "%1" "%6 = call take(%1) : i64")]
    (check-c-pair!
      name
      (with-c-get (& c-take) (string.copy (& whole)))
      (string.copy (& other))
      false)
    (check-c-pair!
      (str_cat.str-cat "reverse " name)
      (with-c-get (& c-take) other)
      whole
      false)))

(test
  ir-exec-c-memory-subobject
  (check-c-storage!
    "the result in a subobject has the same value"
    (c-value-in "%4" "%6 = call take(%4) : i64")))

(test
  ir-exec-c-memory-copy
  (check-c-storage!
    "a copy into another object has the same value"
    (c-value-in "%1" "copy_bytes %3, %1, 24
       %6 = call take(%3) : i64")))

(define (c-indirect-pointer [result : (& str)]) : String
  (str_cat.str-cat
    "function @f() -> i64 vars 8 {
     entry:
       %1 = addr_of %0 storage 3 : Big
       %2 = call zero([sret arg 0] %1) : u64
       %4 = addr_of %3 storage 1 : i64
       store_ptr %4, 13 : i64
       %5 = load &@modify_ptr : (CFunc non-null (-> Big (MutPtr i64) i64))
       %6 = call_c* %5(%1, %4) : (-> __tl_internal_abi_mem_s24__Big (MutPtr i64) i64)
       %7 = load %4 : i64
       return "
    result
    "
     }"))

(test
  ir-exec-c-indirect-memory-and-pointer
  (check-c-pair!
    "an indirect call can write through the pointer after a struct"
    (with-c-structs
      (str_cat.str-cat
        "extern @modify_ptr symbol \"modify_ptr\" : (CFunc non-null (-> Big (MutPtr i64) i64)) abi c
         "
        (c-indirect-pointer "%7")))
    (c-indirect-pointer "13")
    true))

(define (c-indirect-output [result : (& str)]) : String
  (str_cat.str-cat
    "function @f() -> i64 vars 6 {
     entry:
       %0 = load &@getptr : (CFunc non-null (-> Big))
       %2 = addr_of %1 storage 4 : (Array i64 4)
       %3 = gep %2, 24 : u8
       store_ptr %3, 37 : i64
       %4 = call_c* %0([sret arg 0] %2) : (-> u64 u64)
       %5 = load %3 : i64
       return "
    result
    "
     }"))

(test
  ir-exec-c-indirect-output-bounds
  (check-c-pair!
    "an indirect call with a declared result preserves the next word"
    (str_cat.str-cat
      "extern @getptr symbol \"getptr\" : (CFunc non-null (-> Big)) abi c return-storage sysv arg 0 bytes 24 align 8 output Big result u64 params (u64) source (-> Big)
       "
      (c-indirect-output "%5"))
    (c-indirect-output "37")
    false))

(define (unknown-c-pair! [before : String] [after : String]) : unit
  (let
    [cell (program before)]
    [x (&mut (array-ref cell 0))]
    [text (step! x "changed" after)]
    (test.assert-string-eq text "" "no alarm from incomplete call data")
    (test.assert-true (> x.inputs 0) "the pair ran")
    (test.assert-i64-eq x.unknown x.inputs "each comparison lacks proof")))

(define (c-unknown-pointer [result : (& str)]) : String
  (str_cat.str-cat
    "function @f(fp=%0:(CFunc non-null (-> Big))) -> i64 vars 5 {
     entry:
       %2 = addr_of %1 storage 4 : (Array i64 4)
       %3 = call_c* %0([sret arg 0] %2) : (-> u64 u64)
       %4 = load %2 : i64
       return "
    result
    "
     }"))

(test
  ir-exec-c-unknown-indirect-result
  (unknown-c-pair!
    (with-c-structs (c-unknown-pointer "%4"))
    (c-unknown-pointer "13"))
  (unknown-c-pair!
    (str_cat.str-cat
      "extern @getptr symbol \"getptr\" : (CFunc non-null (-> Big)) abi c
       "
      (c-indirect-output "%5"))
    (c-indirect-output "37")))

(define (c-limited [calls : (& str)] [result : (& str)]) : String
  (str_cat.str-cat
    "function @f() -> i64 vars 8 {
     entry:
       %1 = addr_of %0 storage 8192 : (Array i64 8192)
       "
    calls
    "
       return "
    result
    "
     }"))

(test
  ir-exec-c-limits
  (let
    [decl
      "extern @take symbol \"take\" : (-> __tl_internal_abi_mem_s65536__Large i64) abi c
           "]
    [calls
      "%2 = call take(%1) : i64
            %3 = call take(%1) : i64
            %4 = call take(%1) : i64
            %5 = call take(%1) : i64"]
    (unknown-c-pair!
      (str_cat.str-cat decl (c-limited (& calls) "1"))
      (c-limited (& calls) "2")))
  (let
    [calls
      "%2 = call get([sret arg 0] %1) : u64
            %3 = call get([sret arg 0] %1) : u64
            %4 = call get([sret arg 0] %1) : u64
            %5 = call get([sret arg 0] %1) : u64
            %6 = call get([sret arg 0] %1) : u64"]
    (unknown-c-pair!
      (str_cat.str-cat
        "extern @get symbol \"get\" : (-> Large) abi c return-storage sysv arg 0 bytes 65536 align 8 output Large result u64 params (u64) source (-> Large)
         "
        (c-limited (& calls) "1"))
      (c-limited (& calls) "2"))))

(define (c-through [pointer : (& str)] [value : (& str)]) : String
  (str_cat.str-cat
    "function @f() -> i64 vars 11 {
     entry:
       %1 = addr_of %0 storage 3 : Big
       %3 = addr_of %2 storage 1 : i64
       %5 = addr_of %4 storage 1 : i64
       store_ptr %3, 5 : i64
       store_ptr %5, "
    value
    " : i64
       %6 = gep %1, 8 : u8
       %7 = gep %1, 16 : u8
       store_ptr %1, %3 : u64
       store_ptr %6, "
    pointer
    " : u64
       store_ptr %7, 0 : i64
       %8 = call take(%1) : i64
       return %8
     }"))

(test
  ir-exec-c-pointers-in-value
  (check-c-pair!
    "aliasing of pointer fields"
    (str_cat.str-cat (& c-take) "\n" (c-through "%3" "5"))
    (c-through "%5" "5")
    true)
  (check-c-pair!
    "the second pointer reaches different data"
    (str_cat.str-cat (& c-take) "\n" (c-through "%5" "5"))
    (c-through "%5" "6")
    true)
  (check-c-pair!
    "only the first pointer escapes"
    (str_cat.str-cat (& c-take) "\n" (c-through "%3" "5"))
    (c-through "%3" "6")
    false))

(define (c-at-end [offset : (& str)] [result : (& str)]) : String
  (str_cat.str-cat
    "function @f() -> i32 vars 6 {
     entry:
       %1 = addr_of %0 storage 4 : (Array i32 8)
       %2 = gep %1, "
    offset
    " : u8
       %3 = gep %1, 28 : u8
       store_ptr %3, 37 : i32
       %4 = call wrapper(%2) : unit
       %5 = load %3 : i32
       return "
    result
    "
     }"))

(define (with-c-offset [f : String]) : String
  (with-five
    (str_cat.str-cat
      "function @wrapper(p=%0:(MutPtr u8)) -> unit vars 3 {
       entry:
         %1 = gep %0, 4 : u8
         %2 = call get(%1) : u64
         return
       }
       "
      f)))

(test
  ir-exec-c-summary-bounds
  (check-c-pair!
    "the result ends before the guard in its last word"
    (with-c-offset (c-at-end "4" "%5"))
    (c-at-end "4" "37")
    false)
  (check-c-pair!
    "the result now includes the guard"
    (with-c-offset (c-at-end "8" "%5"))
    (c-at-end "8" "37")
    true)
  (unknown-c-pair! (with-c-offset (c-at-end "12" "%5")) (c-at-end "12" "37")))

(test
  ir-exec-c-summary-value
  (check-c-values!
    "extern @take symbol \"take\" : (-> __tl_internal_abi_mem_s24__Big i64) abi c
     function @relay(p=%0:(Ptr Big)) -> i64 vars 2 {
     entry:
       %1 = call take(%0) : i64
       return %1
     }"
    "%9 = call relay(%1) : i64"
    "%9 = call relay(%5) : i64"
    true))

(test
  ir-exec-c-value-before-effects
  (check-c-values!
    "extern @modify symbol \"modify\" : (-> __tl_internal_abi_mem_s24__Big (MutPtr i64) i64) abi c"
    "%9 = call modify(%1, %1) : i64"
    "%9 = call modify(%5, %1) : i64"
    true))

(test
  ir-exec-c-short-argument
  (unknown-c-pair!
    (with-c-get
      (& c-take)
      (with-c-values "%8 = gep %1, 8 : u8
       %9 = call take(%8) : i64"))
    (with-c-values "%8 = gep %5, 8 : u8
       %9 = call take(%8) : i64")))