;; IR pairs with a known verdict. A pair states a program and what a pass made
;; of its function `f`; the verdict follows from the IR, not from a pass.
(import compiler_ast_types as ast)
(import compiler_ir_exec as exec)
(import compiler_ir_text as irt)
(import stdlib.string)
(import stdlib.test)

(define (alarm [before : String] [after : String]) : String
  (let
    [cell (exec.exec-new)]
    [bases (ast.ast-node-pool-reader-type-segment-bases)]
    [changed (irt.func after)]
    (match (irt.program before)
      [(Program globals functions externs _)
        (exec.program!
          (&mut (array-ref cell 0))
          bases
          (& globals)
          (& functions)
          (& externs))])
    (exec.pass! (&mut (array-ref cell 0)) bases "changed" (& changed))))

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

(test
  ir-exec-undefined
  (same!
    "an undefined result may become anything"
    "function @f() -> i64 vars 20 {
     entry:
       %0 = alloc i64
       %1 = addr_of %0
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
       %2 = alloc i64
       %3 = addr_of %2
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
       %2 = alloc i64
       %3 = addr_of %2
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
       %1 = alloc i64
       %2 = addr_of %1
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
       %0 = bitcast float-bits:4613937818241073152 : f32 to u32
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
       %0 = alloc i64
       %1 = addr_of %0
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
       %0 = alloc i64
       %1 = addr_of %0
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
       %2 = alloc i64
       %3 = addr_of %2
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
       %3 = alloc i64
       %4 = addr_of %3
       store_ptr %4, %1 : u64
       %5 = load %4 : (MutPtr i64)
       %2 = load %5 : i64
       return %2
     }")
  (differs!
    "a home written through its address"
    "return 6|return 5"
    "function @f() -> i64 vars 20 {
     entry:
       %0 = mov 5 : i64
       %1 = addr_of %0
       store_ptr %1, 6 : i64
       return %0
     }"
    "function @f() -> i64 vars 20 {
     entry:
       %0 = mov 5 : i64
       %1 = addr_of %0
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
       %3 = lt %1, @len : i64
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
       %5 = mov @len : i64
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
       return @fixed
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
       return @len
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
       %0 = add @len, 1 : i64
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
     function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = call twice(%0) : i64
       %3 = call twice(%0) : i64
       %4 = sub %2, %3 : i64
       return %4
     }"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       return 0
     }")
  (differs!
    "a call that was seen outside is gone"
    "call out|"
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
     function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = call out(%0) : unit
       return 0
     }"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       return 0
     }")
  (differs!
    "two calls changed places"
    "argument 0"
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
     function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = call out(1) : unit
       %3 = call out(2) : unit
       return 0
     }"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %3 = call out(2) : unit
       %2 = call out(1) : unit
       return 0
     }")
  (differs!
    "a global kept across a callee that writes it"
    "return"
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
     function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = mov @len : i64
       %3 = call shrink() : unit
       return @len
     }"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = mov @len : i64
       %3 = call shrink() : unit
       return %2
     }")
  (differs!
    "a local kept across a callee that writes it"
    "return"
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
     function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = alloc i64
       %3 = addr_of %2
       store_ptr %3, %0 : i64
       %4 = call set(%3) : unit
       %5 = load %3 : i64
       return %5
     }"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = alloc i64
       %3 = addr_of %2
       store_ptr %3, %0 : i64
       %4 = call set(%3) : unit
       return %0
     }")
  (same!
    "a local kept across a callee that reads it"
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
     function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = alloc i64
       %3 = addr_of %2
       store_ptr %3, %0 : i64
       %4 = call get(%3) : i64
       %5 = load %3 : i64
       return %5
     }"
    "function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = alloc i64
       %3 = addr_of %2
       store_ptr %3, %0 : i64
       %4 = call get(%3) : i64
       return %0
     }")
  (differs!
    "the callee reads what is stored after it"
    "return"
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
     function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       store_ptr %0, %1 : i64
       %2 = call get(%0) : i64
       return %2
     }"
    "function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       %2 = call get(%0) : i64
       store_ptr %0, %1 : i64
       return %2
     }")
  (same!
    "a copy for a callee that only reads"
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
     function @f(p=%0:(MutPtr i64), a=%1:i64) -> i64 vars 20 {
     entry:
       %2 = alloc i64
       %3 = addr_of %2
       copy_bytes %3, %0, 8
       %4 = call get(%3) : i64
       return %4
     }"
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
       %1 = alloc i64
       %2 = addr_of %1
       store_ptr %2, 1 : i64
       %5 = alloc i64
       %6 = addr_of %5
       store_ptr %6, 3 : i64
       %7 = alloc i64
       %8 = addr_of %7
       store_ptr %8, %6 : u64
       %9 = call deep(%8) : i64
       return %9
     }"
    "function @f(a=%0:i64) -> i64 vars 20 {
     entry:
       %5 = alloc i64
       %6 = addr_of %5
       store_ptr %6, 3 : i64
       %7 = alloc i64
       %8 = addr_of %7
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
       %2 = alloc i64
       %5 = alloc i64
       %3 = addr_of %5 storage 2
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
       %2 = alloc i64
       %5 = alloc i64
       %3 = addr_of %5 storage 2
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
     function @f(a=%0:i64, b=%1:i64) -> i64 vars 20 {
     entry:
       %2 = le %0, 0 : i64
       branch %2, done, more
     more:
       %3 = call out(%1) : unit
       %4 = sub %0, 1 : i64
       tailcall f(%4, %1) : i64
     done:
       return %1
     }"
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

(test
  ir-exec-result-memory
  (same!
    "a result of 4680 bytes written in place"
    "function @fill(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 4 abi return-storage internal-leading arg 0 bytes 4680 align 8 output (Array i64 585) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 585)) {
     entry:
       %2 = call tl_memcpy(%0, %1, 4680) : unit
       return %0
     }
     function @f(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 4688 align 8 output (Array i64 586) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 586)) {
     entry:
       %2 = alloc (Array i64 585)
       %3 = addr_of %2 storage 585
       %4 = call fill([sret arg 0] %3, %1) : u64
       %5 = gep %0, 8 : u8
       %6 = call tl_memcpy(%5, %3, 4680) : unit
       return %0
     }"
    "function @f(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 4688 align 8 output (Array i64 586) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 586)) {
     entry:
       %5 = gep %0, 8 : u8
       %4 = call fill(%5, %1) : u64
       return %0
     }")
  (differs!
    "the end of a long result is lost"
    "+4608 = "
    "function @fill(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 4 abi return-storage internal-leading arg 0 bytes 4680 align 8 output (Array i64 585) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 585)) {
     entry:
       %2 = call tl_memcpy(%0, %1, 4680) : unit
       return %0
     }
     function @f(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 4688 align 8 output (Array i64 586) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 586)) {
     entry:
       %5 = gep %0, 8 : u8
       %4 = call fill(%5, %1) : u64
       return %0
     }"
    "function @f(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 4688 align 8 output (Array i64 586) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 586)) {
     entry:
       %2 = alloc (Array i64 585)
       %3 = addr_of %2 storage 585
       %4 = call fill([sret arg 0] %3, %1) : u64
       %5 = gep %0, 8 : u8
       %6 = call tl_memcpy(%5, %3, 4600) : unit
       return %0
     }")
  (same!
    "a callee reads the result in its final place"
    "extern @out symbol \"out\" : (-> i64 unit) abi c
     function @send(p=%0:(Ptr i64), i=%1:i64) -> unit vars 4 {
     entry:
       %2 = gep %0, %1 : i64
       %3 = load %2 : i64
       %4 = call out(%3) : unit
       return
     }
     function @fill(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 4 abi return-storage internal-leading arg 0 bytes 32 align 8 output (Array i64 4) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 4)) {
     entry:
       copy_bytes %0, %1, 32
       return %0
     }
     function @f(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 32 align 8 output (Array i64 4) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 4)) {
     entry:
       %2 = alloc (Array i64 4)
       %3 = addr_of %2 storage 4
       %4 = call fill([sret arg 0] %3, %1) : u64
       %5 = call send(%3, 0) : unit
       copy_bytes %0, %3, 32
       return %0
     }"
    "function @f(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 32 align 8 output (Array i64 4) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 4)) {
     entry:
       %4 = call fill([sret arg 0] %0, %1) : u64
       %5 = call send(%0, 0) : unit
       return %0
     }")
  (differs!
    "a callee reads a word of the result that changed"
    "callee reads"
    "extern @out symbol \"out\" : (-> i64 unit) abi c
     function @send(p=%0:(Ptr i64), i=%1:i64) -> unit vars 4 {
     entry:
       %2 = gep %0, %1 : i64
       %3 = load %2 : i64
       %4 = call out(%3) : unit
       return
     }
     function @fill(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 4 abi return-storage internal-leading arg 0 bytes 32 align 8 output (Array i64 4) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 4)) {
     entry:
       copy_bytes %0, %1, 32
       return %0
     }
     function @f(r=%0:u64, p=%1:(Ptr u8)) -> u64 vars 20 abi return-storage internal-leading arg 0 bytes 32 align 8 output (Array i64 4) result u64 params (u64 (Ptr u8)) source (-> (Ptr u8) (Array i64 4)) {
     entry:
       %2 = alloc (Array i64 4)
       %3 = addr_of %2 storage 4
       %4 = call fill([sret arg 0] %3, %1) : u64
       %5 = call send(%3, 0) : unit
       copy_bytes %0, %3, 32
       return %0
     }"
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
    "extern @out symbol \"out\" : (-> i64 unit) abi c
     function @send(p=%0:(Ptr i64), i=%1:i64) -> unit vars 4 {
     entry:
       %2 = gep %0, %1 : i64
       %3 = load %2 : i64
       %4 = call out(%3) : unit
       return
     }
     function @f(a=%0:i64, i=%1:i64) -> unit vars 20 {
     entry:
       %2 = alloc i64
       %3 = addr_of %2 storage 4
       store_ptr %3, %0 : i64
       %5 = gep %3, 2 : i64
       store_ptr %5, %0 : i64
       %6 = call send(%3, %1) : unit
       return
     }"
    "function @f(a=%0:i64, i=%1:i64) -> unit vars 20 {
     entry:
       %2 = alloc i64
       %3 = addr_of %2 storage 4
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
    "callee reads 3|callee reads 0"
    "extern @out symbol \"out\" : (-> i64 unit) abi c
     function @send(p=%0:(Ptr i64), i=%1:i64) -> unit vars 4 {
     entry:
       %2 = gep %0, %1 : i64
       %3 = load %2 : i64
       %4 = call out(%3) : unit
       return
     }
     function @f(a=%0:i64, i=%1:i64) -> unit vars 20 {
     entry:
       %2 = alloc i64
       %3 = addr_of %2 storage 4
       store_ptr %3, %0 : i64
       %5 = gep %3, 2 : i64
       store_ptr %5, %0 : i64
       %6 = call send(%3, %1) : unit
       return
     }"
    "function @f(a=%0:i64, i=%1:i64) -> unit vars 20 {
     entry:
       %2 = alloc i64
       %3 = addr_of %2 storage 4
       store_ptr %3, %0 : i64
       %5 = gep %3, 2 : i64
       store_ptr %5, 0 : i64
       %6 = call send(%3, %1) : unit
       return
     }")
  (differs!
    "a word the callee can read lost its value"
    "callee reads 0|end"
    "extern @out symbol \"out\" : (-> i64 unit) abi c
     function @send(p=%0:(Ptr i64), i=%1:i64) -> unit vars 4 {
     entry:
       %2 = gep %0, %1 : i64
       %3 = load %2 : i64
       %4 = call out(%3) : unit
       return
     }
     function @f(a=%0:i64, i=%1:i64) -> unit vars 20 {
     entry:
       %2 = alloc i64
       %3 = addr_of %2 storage 4
       store_ptr %3, %0 : i64
       %4 = gep %3, 1 : i64
       store_ptr %4, 0 : i64
       %5 = gep %3, 2 : i64
       store_ptr %5, %0 : i64
       %6 = call send(%3, %1) : unit
       return
     }"
    "function @f(a=%0:i64, i=%1:i64) -> unit vars 20 {
     entry:
       %2 = alloc i64
       %3 = addr_of %2 storage 4
       store_ptr %3, %0 : i64
       %5 = gep %3, 2 : i64
       store_ptr %5, %0 : i64
       %6 = call send(%3, %1) : unit
       return
     }"))

(test
  ir-exec-assumption
  (let
    [cell (exec.exec-new)]
    [x (&mut (array-ref cell 0))]
    [bases (ast.ast-node-pool-reader-type-segment-bases)]
    [one (irt.func "function @f() -> i64 vars 1 {\n entry:\n return 1\n }")]
    [two (irt.func "function @f() -> i64 vars 1 {\n entry:\n return 2\n }")]
    (exec.pass! x bases "first" (& one))
    (set! x.assumed? true)
    (test.assert-string-eq
      (exec.pass! x bases "assuming" (& two))
      ""
      "a step that rests on a fact about all callers is not judged")
    (test.assert-i64-eq x.not-judged 1 "it is counted")
    (test.assert-i64-eq x.alarms 0 "it is no alarm")
    (exec.pass! x bases "plain" (& one))
    (test.assert-i64-eq x.alarms 1 "the step after it is judged")))

(test
  ir-exec-initializers
  (same!
    "the length its initializer gave an array"
    "global @ga : (__tl_dyn-array i64) = runtime-init@init inline 16 8
     function @init(r=%0:u64) -> u64 vars 6 abi return-storage internal-leading arg 0 bytes 16 align 8 output (__tl_dyn-array i64) result u64 params (u64) source (-> (__tl_dyn-array i64)) {
     entry:
       %1 = call tl_alloc(32) : u64
       store_ptr %0, %1 : u64
       %2 = gep %0, 8 : u8
       store_ptr %2, 4 : i64
       return %0
     }
     function @f() -> i64 vars 20 {
     entry:
       %1 = gep @ga, 8 : u8
       %2 = load %1 : i64
       bounds_check 3, %2 message \"x\"
       return 1
     }"
    "function @f() -> i64 vars 20 {
     entry:
       return 1
     }")
  (differs!
    "another function gives it another length"
    "trap bounds|return 1"
    "global @ga : (__tl_dyn-array i64) = runtime-init@init inline 16 8
     function @init(r=%0:u64) -> u64 vars 6 abi return-storage internal-leading arg 0 bytes 16 align 8 output (__tl_dyn-array i64) result u64 params (u64) source (-> (__tl_dyn-array i64)) {
     entry:
       %1 = call tl_alloc(32) : u64
       store_ptr %0, %1 : u64
       %2 = gep %0, 8 : u8
       store_ptr %2, 4 : i64
       return %0
     }
     function @reset(n=%0:i64) -> unit vars 4 {
     entry:
       %1 = gep @ga, 8 : u8
       store_ptr %1, %0 : i64
       return
     }
     function @f() -> i64 vars 20 {
     entry:
       %1 = gep @ga, 8 : u8
       %2 = load %1 : i64
       bounds_check 3, %2 message \"x\"
       return 1
     }"
    "function @f() -> i64 vars 20 {
     entry:
       return 1
     }")
  (same!
    "a constant offset far outside a global"
    "global @ga : (__tl_dyn-array i64) = runtime-init@init inline 16 8
     function @init(r=%0:u64) -> u64 vars 6 abi return-storage internal-leading arg 0 bytes 16 align 8 output (__tl_dyn-array i64) result u64 params (u64) source (-> (__tl_dyn-array i64)) {
     entry:
       %1 = call tl_alloc(32) : u64
       store_ptr %0, %1 : u64
       %2 = gep %0, 8 : u8
       store_ptr %2, 4 : i64
       return %0
     }
     function @far(a=%0:i64) -> unit vars 4 {
     entry:
       %1 = gep @ga, 1152921504606846976 : i64
       %2 = gep %1, 1152921504606846976 : i64
       store_ptr %2, %0 : i64
       return
     }
     function @f() -> i64 vars 20 {
     entry:
       return 1
     }"
    "function @f() -> i64 vars 20 {
     entry:
       return 1
     }"))

(test
  ir-exec-equal-lengths
  (same!
    "two arrays always reset together to one length"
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
     function @reset(n=%0:i64, m=%1:i64, p=%2:u64) -> unit vars 8 {
     entry:
       store_ptr @ga, %2 : u64
       %3 = gep @ga, 8 : u8
       store_ptr %3, %0 : i64
       store_ptr @gb, %2 : u64
       %4 = gep @gb, 8 : u8
       store_ptr %4, %0 : i64
       return
     }
     function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep @ga, 8 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep @gb, 8 : u8
       %4 = load %3 : i64
       bounds_check %0, %4 message \"b\"
       return 1
     }"
    "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep @ga, 8 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep @gb, 8 : u8
       %4 = load %3 : i64
       return 1
     }")
  (differs!
    "reset together, but to two lengths"
    "trap bounds|return 1"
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
     function @reset(n=%0:i64, m=%1:i64, p=%2:u64) -> unit vars 8 {
     entry:
       store_ptr @ga, %2 : u64
       %3 = gep @ga, 8 : u8
       store_ptr %3, %0 : i64
       store_ptr @gb, %2 : u64
       %4 = gep @gb, 8 : u8
       store_ptr %4, %1 : i64
       return
     }
     function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep @ga, 8 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep @gb, 8 : u8
       %4 = load %3 : i64
       bounds_check %0, %4 message \"b\"
       return 1
     }"
    "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep @ga, 8 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep @gb, 8 : u8
       %4 = load %3 : i64
       return 1
     }")
  (same!
    "a count that fits its storage"
    "global @gv : Pair = runtime-init@initv inline 24 8
     function @initv(r=%0:u64) -> u64 vars 6 abi return-storage internal-leading arg 0 bytes 24 align 8 output Pair result u64 params (u64) source (-> Pair) {
     entry:
       %1 = call tl_alloc(32) : u64
       store_ptr %0, %1 : u64
       %2 = gep %0, 8 : u8
       store_ptr %2, 4 : i64
       %3 = gep %0, 16 : u8
       store_ptr %3, 2 : i64
       return %0
     }
     function @reset(n=%0:i64) -> unit vars 8 {
     entry:
       %1 = gep @gv, 16 : u8
       store_ptr %1, %0 : i64
       return
     }
     function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep @gv, 16 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep @gv, 8 : u8
       %4 = load %3 : i64
       bounds_check %0, %4 message \"b\"
       return 1
     }"
    "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep @gv, 16 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep @gv, 8 : u8
       %4 = load %3 : i64
       return 1
     }")
  (differs!
    "a count that does not"
    "trap bounds|return 1"
    "global @gv : Pair = runtime-init@initv inline 24 8
     function @initv(r=%0:u64) -> u64 vars 6 abi return-storage internal-leading arg 0 bytes 24 align 8 output Pair result u64 params (u64) source (-> Pair) {
     entry:
       %1 = call tl_alloc(32) : u64
       store_ptr %0, %1 : u64
       %2 = gep %0, 8 : u8
       store_ptr %2, 4 : i64
       %3 = gep %0, 16 : u8
       store_ptr %3, 9 : i64
       return %0
     }
     function @reset(n=%0:i64) -> unit vars 8 {
     entry:
       %1 = gep @gv, 16 : u8
       store_ptr %1, %0 : i64
       return
     }
     function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep @gv, 16 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep @gv, 8 : u8
       %4 = load %3 : i64
       bounds_check %0, %4 message \"b\"
       return 1
     }"
    "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep @gv, 16 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep @gv, 8 : u8
       %4 = load %3 : i64
       return 1
     }")
  (same!
    "a vector whose constructor fills it"
    "global @gv : Pair = runtime-init@initv inline 24 8
     function @make(r=%0:u64, n=%1:i64) -> u64 vars 6 abi return-storage internal-leading arg 0 bytes 24 align 8 output Pair result u64 params (u64 i64) source (-> i64 Pair) {
     entry:
       %5 = mul %1, 8 : i64
       %2 = call tl_alloc(%5) : u64
       store_ptr %0, %2 : u64
       %3 = gep %0, 8 : u8
       store_ptr %3, %1 : i64
       %4 = gep %0, 16 : u8
       store_ptr %4, %1 : i64
       return %0
     }
     function @initv(r=%0:u64) -> u64 vars 6 abi return-storage internal-leading arg 0 bytes 24 align 8 output Pair result u64 params (u64) source (-> Pair) {
     entry:
       %1 = call make([sret arg 0] %0, 4) : u64
       return %0
     }
     function @reset(n=%0:i64) -> unit vars 8 {
     entry:
       %1 = alloc Pair
       %2 = addr_of %1 storage 3
       %3 = call make([sret arg 0] %2, %0) : u64
       copy_bytes @gv, %2, 24
       return
     }
     function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep @gv, 16 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep @gv, 8 : u8
       %4 = load %3 : i64
       bounds_check %0, %4 message \"b\"
       return 1
     }"
    "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep @gv, 16 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep @gv, 8 : u8
       %4 = load %3 : i64
       return 1
     }")
  (differs!
    "a constructor that counts one element too many"
    "trap bounds|return 1"
    "global @gv : Pair = runtime-init@initv inline 24 8
     function @make(r=%0:u64, n=%1:i64) -> u64 vars 6 abi return-storage internal-leading arg 0 bytes 24 align 8 output Pair result u64 params (u64 i64) source (-> i64 Pair) {
     entry:
       %5 = mul %1, 8 : i64
       %2 = call tl_alloc(%5) : u64
       store_ptr %0, %2 : u64
       %3 = gep %0, 8 : u8
       store_ptr %3, %1 : i64
       %4 = gep %0, 16 : u8
       store_ptr %4, 5 : i64
       return %0
     }
     function @initv(r=%0:u64) -> u64 vars 6 abi return-storage internal-leading arg 0 bytes 24 align 8 output Pair result u64 params (u64) source (-> Pair) {
     entry:
       %1 = call make([sret arg 0] %0, 4) : u64
       return %0
     }
     function @reset(n=%0:i64) -> unit vars 8 {
     entry:
       %1 = alloc Pair
       %2 = addr_of %1 storage 3
       %3 = call make([sret arg 0] %2, %0) : u64
       copy_bytes @gv, %2, 24
       return
     }
     function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep @gv, 16 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep @gv, 8 : u8
       %4 = load %3 : i64
       bounds_check %0, %4 message \"b\"
       return 1
     }"
    "function @f(i=%0:i64) -> i64 vars 20 {
     entry:
       %1 = gep @gv, 16 : u8
       %2 = load %1 : i64
       bounds_check %0, %2 message \"a\"
       %3 = gep @gv, 8 : u8
       %4 = load %3 : i64
       return 1
     }"))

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
  ir-exec-last-read
  (let
    [cell (exec.exec-new)]
    [x (&mut (array-ref cell 0))]
    [bases (ast.ast-node-pool-reader-type-segment-bases)]
    [stores
      (irt.func
        "function @f() -> i64 vars 1 {\n entry:\n store @w, 7 : i64\n return 1\n }")]
    [plain (irt.func "function @f() -> i64 vars 1 {\n entry:\n return 1\n }")]
    [silent (irt.func "function @g() -> i64 vars 1 {\n entry:\n return 7\n }")]
    (match (irt.program
      "global @w : i64 = 7
     function @f() -> i64 vars 1 {
     entry:
       store @w, 7 : i64
       return 1
     }
     function @g() -> i64 vars 1 {
     entry:
       store @w, 7 : i64
       return @w
     }")
      [(Program globals functions externs _)
        (exec.program! x bases (& globals) (& functions) (& externs))])
    (exec.pass! x bases "early" (& plain))
    (test.assert-i64-eq x.alarms 1 "another function still reads the global")
    (exec.pass! x bases "undo" (& stores))
    (exec.pass! x bases "forward" (& silent))
    (test.assert-string-eq
      (exec.pass! x bases "dead_global_store" (& plain))
      ""
      "no function reads the global any more")))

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
       %4 = alloc (Array i64 3)
       %5 = addr_of %4 storage 3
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
       %4 = alloc (Array i64 3)
       %5 = addr_of %4 storage 3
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
       %2 = alloc i64
       %3 = addr_of %2
       store_ptr %3, 1 : i64
       %4 = alloc i64
       %5 = addr_of %4
       store_ptr %5, 5 : i64
       %6 = pack [%5, %1] : String
       store_ptr %0, %6 : String
       return
     }"
    "function @f(p=%0:(MutPtr u8), n=%1:i64) -> unit vars 20 {
     entry:
       %4 = alloc i64
       %5 = addr_of %4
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
       %2 = alloc i64
       %3 = addr_of %2
       store_ptr %3, 1 : i64
       %4 = alloc i64
       %5 = addr_of %4
       store_ptr %5, 5 : i64
       %6 = pack [%5, %1] : String
       store_ptr %0, %6 : String
       return
     }"
    "function @f(p=%0:(MutPtr u8), n=%1:i64) -> unit vars 20 {
     entry:
       %4 = alloc i64
       %5 = addr_of %4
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
       %2 = alloc i64
       %3 = addr_of %2
       store_ptr %3, 1 : i64
       %4 = alloc i64
       %5 = addr_of %4
       store_ptr %5, 5 : i64
       %6 = cast %5 : u64 to i64
       %7 = sub 7, %6 : i64
       store_ptr %0, %7 : i64
       return
     }"
    "function @f(p=%0:(MutPtr u8), n=%1:i64) -> unit vars 20 {
     entry:
       %4 = alloc i64
       %5 = addr_of %4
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
       %2 = alloc i64
       %3 = addr_of %2
       store_ptr %3, 1 : i64
       %4 = alloc i64
       %5 = addr_of %4
       store_ptr %5, 5 : i64
       %6 = cast %5 : u64 to i64
       %7 = sub 7, %6 : i64
       store_ptr %0, %7 : i64
       return
     }"
    "function @f(p=%0:(MutPtr u8), n=%1:i64) -> unit vars 20 {
     entry:
       %4 = alloc i64
       %5 = addr_of %4
       store_ptr %5, 5 : i64
       %6 = cast %5 : u64 to i64
       %7 = sub 8, %6 : i64
       store_ptr %0, %7 : i64
       return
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