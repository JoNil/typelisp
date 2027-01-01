;; compiler_optimize_split_lanes_tests.tl - Which reads of a packed word
;; `aggregate_split` answers with the literal the block stored.
(import stdlib.iterator)
(import stdlib.test)
(import compiler_ast_types as ast)
(import compiler_builtin_ids as cbi)
(import compiler_intern as ci)
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import compiler_optimize as opt)

;; 1000 for each of %10 to %19 that became a literal, plus the literals' sum.
;; %9 reads the whole word, so its lanes stay packed in one variable.
(define (split-lanes-literals [func : ir.CompilerIrFunction]) : i64
  (ci.intern-reset!)
  (cbi.compiler-builtin-initialize-for-parse!)
  (let
    [total : i64 0]
    (match (opt.opt-aggregate-split-function
      (ast.ast-node-pool-reader-type-segment-bases)
      (&mut (opt.opt-use-cache-new))
      func)
      [(Function _ _ _ _ blocks _ _)
        (let
          [view (ir.compiler-ir-block-list-view (& blocks))]
          (for [at (iterator.range 0 (array-length view))]
            (match (& (array-ref view at))
              [(Block _ instrs)
                (for [i (iterator.range 0 instrs.len)]
                  (match (ir.compiler-ir-instr-seq-borrow instrs i)
                    [(Load dst _ _)
                      (test.assert-true
                        (or (< dst 9) (>= dst 20))
                        "the object is split")]
                    [(Mov dst (I64 n) _)
                      (when (and (>= dst 10) (< dst 20)) (+= total (+ 1000 n)))]
                    [(Mov dst (Char c) _)
                      (when
                        (and (>= dst 10) (< dst 20))
                        (+= total (+ 1000 (cast c : i64))))]
                    [(Mov dst (Bool b) _)
                      (when
                        (and (>= dst 10) (< dst 20))
                        (+=
                          total
                          (if b
                            1001
                            1000)))]
                    [_ unit]))])))])
    total))

(test
  split-lanes-stored-literals
  (test.assert-i64-eq
    (split-lanes-literals
      (irt.func
        "function @f() -> i64 vars 20 {
         entry:
           %1 = addr_of %0 storage 1 : i64
           %2 = gep %1, 1 : u8
           %3 = gep %1, 4 : u8
           store_ptr %1, true : bool
           store_ptr %2, -5 : i8
           store_ptr %3, 7 : i32
           %9 = load %1 : u64
           %10 = load %1 : bool
           %11 = load %2 : i8
           %12 = load %3 : i32
           return %12
         }"))
    3003
    "each lane keeps its own value and sign"))

(test
  split-lanes-char
  (test.assert-i64-eq
    (split-lanes-literals
      (irt.func
        "function @f() -> i64 vars 20 {
         entry:
           %1 = addr_of %0 storage 1 : i64
           %2 = gep %1, 1 : u8
           store_ptr %1, true : bool
           store_ptr %2, 65 : char
           %9 = load %1 : u64
           %10 = load %2 : char
           return %9
         }"))
    1065
    "a character is its code"))

(test
  split-lanes-variable-ends-only-its-lane
  (test.assert-i64-eq
    (split-lanes-literals
      (irt.func
        "function @f(x=%8:i32) -> i64 vars 20 {
         entry:
           %1 = addr_of %0 storage 1 : i64
           %3 = gep %1, 4 : u8
           store_ptr %1, 20 : i32
           store_ptr %3, 7 : i32
           store_ptr %3, %8 : i32
           %9 = load %1 : u64
           %10 = load %1 : i32
           %11 = load %3 : i32
           return %11
         }"))
    1020
    "the overwritten lane is read from the word"))

(test
  split-lanes-overlap
  (test.assert-i64-eq
    (split-lanes-literals
      (irt.func
        "function @f(x=%8:u8) -> i64 vars 20 {
         entry:
           %1 = addr_of %0 storage 1 : i64
           %2 = gep %1, 1 : u8
           store_ptr %1, 513 : i32
           %9 = load %1 : u64
           %10 = load %2 : u8
           store_ptr %2, %8 : u8
           %11 = load %1 : i32
           %12 = load %1 : u8
           return %11
         }"))
    2003
    "a byte of a wider lane is known until a variable lands in it"))

(test
  split-lanes-whole-word-store
  (test.assert-i64-eq
    (split-lanes-literals
      (irt.func
        "function @f(x=%8:u64) -> i64 vars 20 {
         entry:
           %1 = addr_of %0 storage 1 : i64
           store_ptr %1, 20 : i32
           store_ptr %1, %8 : u64
           %9 = load %1 : u64
           %10 = load %1 : i32
           return %10
         }"))
    0
    "a store of the word replaces every lane"))

(test
  split-lanes-copy
  (test.assert-i64-eq
    (split-lanes-literals
      (irt.func
        "function @f(p=%8:u64) -> i64 vars 20 {
         entry:
           %1 = addr_of %0 storage 1 : i64
           store_ptr %1, 20 : i32
           copy_bytes %1, %8, 8
           %9 = load %1 : u64
           %10 = load %1 : i32
           return %10
         }"))
    0
    "so does a copy into the object"))

(test
  split-lanes-other-block
  (test.assert-i64-eq
    (split-lanes-literals
      (irt.func
        "function @f(x=%8:i32, c=%7:bool) -> i64 vars 20 {
         entry:
           %1 = addr_of %0 storage 1 : i64
           store_ptr %1, 20 : i32
           %9 = load %1 : u64
           branch %7, write, join
         join:
           %10 = load %1 : i32
           return %10
         write:
           store_ptr %1, %8 : i32
           jump join
         }"))
    0
    "another path may have written the lane"))