;; compiler_optimize_frame_object_tests.tl - A frame object is an id nothing
;; defines, and `compiler-ir-object-words` is the only reading of its extent.
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.test)
(import compiler_ast_types as ast)
(import compiler_intern as ci)
(import compiler_intern_state as cis)
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import compiler_optimize as opt)

(define (frame-object-verdict [text : String]) : String
  (match (opt.opt-verify-function (& (irt.func text)))
    [(Ok) "ok"]
    [(Err reason) reason]))

(test
  frame-object-verifier-wants-no-definition
  (ci.intern-reset!)
  (test.assert-string-eq
    (frame-object-verdict
      "function @split(x=%0:i64) -> i64 vars 5 {
       entry:
         %2 = add %0, 1 : i64
         %4 = addr_of %2 storage 2 : (Array i64 2)
         store_ptr %4, %0 : i64
         return %0
       }")
    "function @split: block entry instruction 1: optimizer verify: invalid or overlapping inline storage extent"
    "an object with a definition")
  (test.assert-string-eq
    (frame-object-verdict
      "function @whole(x=%0:i64) -> i64 vars 5 {
       entry:
         %4 = addr_of %2 storage 2 : (Array i64 2)
         store_ptr %4, %0 : i64
         return %0
       }")
    "ok"
    "an object of two words is one id")
  (test.assert-string-eq
    (frame-object-verdict
      "function @reads(x=%0:i64) -> i64 vars 5 {
       entry:
         %4 = addr_of %2 storage 2 : (Array i64 2)
         store_ptr %4, %0 : i64
         return %2
       }")
    "optimizer verify: use before definition"
    "an object's id is no value")
  (test.assert-string-eq
    (frame-object-verdict
      "function @below(x=%0:i64) -> i64 vars 5 {
       entry:
         %1 = mov 7 : i64
         %4 = addr_of %2 storage 2 : (Array i64 2)
         store_ptr %4, %0 : i64
         return %1
       }")
    "ok"
    "the id below an object is a var like any other"))

;; An object of 262144 words weighs as much as so many instructions: the scale
;; is 4 in each of the three scans that compute it.
(test
  frame-object-words-weigh-in-the-program-size
  (ci.intern-reset!)
  (let
    [functions : ir.CompilerIrFunctionSeq
      (ir.compiler-ir-function-seq1
        (irt.func
          "function @large(x=%0:i64) -> i64 vars 3 {
           entry:
             %2 = addr_of %1 storage 262144 : (Array i64 262144)
             store_ptr %2, %0 : i64
             return %0
           }"))]
    [facts
      (opt.opt-program-facts-build
        (&
          (opt.opt-defined-cells
            (& (ir.compiler-ir-global-seq-empty))
            (& (ir.compiler-ir-extern-seq-empty))))
        (& functions))]
    [seq-scale : i64 (opt.opt-program-seq-icache-scale (& functions))]
    [index (opt.opt-function-index-build functions)]
    [census
      (opt.opt-inline-census-build
        (& index)
        (__tl_make-array bool 0)
        (opt.opt-sym-map-empty)
        (& (ir.compiler-ir-extern-seq-empty)))]
    (test.assert-i64-eq seq-scale 4 "the summaries' own scan")
    (test.assert-i64-eq facts.icache-scale 4 "the program facts")
    (test.assert-i64-eq census.icache-scale 4 "the inliner's census")))

;; A function with an object of `words` words. Its size is `words` + 3.
(define (frame-object-holder [words : i64]) : ir.CompilerIrFunction
  (let
    [count : String (string.int->string words)]
    (irt.func
      (str_cat.str-cat
        "function @large(x=%0:i64) -> i64 vars 3 {
         entry:
           %2 = addr_of %1 storage "
        (& count)
        " : (Array i64 "
        (& count)
        ")
           store_ptr %2, %0 : i64
           return %0
         }"))))

;; What the pre-cleanup at -O2 leaves of a called helper in a program that also
;; holds an object of `words` words. The program's size is `words` + 7.
(define (frame-object-pre-cleaned-helper [words : i64]) : String
  (let
    [functions : ir.CompilerIrFunctionSeq
      (ir.compiler-ir-function-seq-prepend
        (irt.func
          "function @helper(x=%0:i64) -> i64 vars 4 {
           entry:
             %2 = addr_of %1 storage 1 : i64
             store_ptr %2, %0 : i64
             %3 = load %2 : i64
             return %3
           }")
        (ir.compiler-ir-function-seq-prepend
          (irt.func
            "function @caller(x=%0:i64) -> i64 vars 2 {
             entry:
               %1 = call helper(%0) : i64
               return %1
             }")
          (ir.compiler-ir-function-seq1 (frame-object-holder words))))]
    [cleaned : ir.CompilerIrFunctionSeq
      (opt.opt-inline-pre-cleanup-program!
        (ast.ast-node-pool-reader-context-current)
        (ast.ast-node-pool-reader-type-segment-bases)
        functions
        2
        (&mut (__tl_make-array bool 0)))]
    (ir.compiler-ir-function-render
      (cis.InternStructuralSessionHandle 0)
      (ast.ast-node-pool-reader-type-segment-bases)
      (& (array-ref cleaned.slots 0)))))

;; The pre-cleanup runs from 262144 instructions, each word of an object one.
(test
  frame-object-words-reach-the-pre-cleanup-floor
  (ci.intern-reset!)
  (test.assert-true
    (string.contains (& (frame-object-pre-cleaned-helper 262136)) "addr_of ")
    "one word below the floor the helper keeps its object")
  (test.assert-false
    (string.contains (& (frame-object-pre-cleaned-helper 262137)) "addr_of ")
    "at the floor the helper loses it"))

;; A body of up to 256 goes into a `.tli`.
(test
  frame-object-words-weigh-in-a-compact-body
  (ci.intern-reset!)
  (test.assert-true
    (opt.opt-inline-compact-ir-eligible? (& (frame-object-holder 253)))
    "a body of 256")
  (test.assert-false
    (opt.opt-inline-compact-ir-eligible? (& (frame-object-holder 254)))
    "a body of 257"))

(define (frame-object-holder-expensive? [words : i64]) : bool
  (let
    [index
      (opt.opt-function-index-build
        (ir.compiler-ir-function-seq1 (frame-object-holder words)))]
    (opt.opt-loop-call-expensive?
      (& index)
      (match (& (array-ref index.values 0))
        [(Function name _ _ _ _ _ _) name]))))

;; A call is worth moving out of a loop from a body of 16.
(test
  frame-object-words-weigh-in-an-expensive-callee
  (ci.intern-reset!)
  (test.assert-false (frame-object-holder-expensive? 12) "a body of 15")
  (test.assert-true (frame-object-holder-expensive? 13) "a body of 16"))

(define (frame-object-holder-fits? [words : i64]) : bool
  (let
    [index
      (opt.opt-function-index-build
        (ir.compiler-ir-function-seq1 (frame-object-holder words)))]
    [census
      (opt.opt-inline-census-build
        (& index)
        (__tl_make-array bool 0)
        (opt.opt-sym-map-empty)
        (& (ir.compiler-ir-extern-seq-empty)))]
    (opt.opt-inline-hot-fits?
      (& index)
      (& census)
      (&
        (opt.OptInlineMaybeFunctionSpans.Rewritten
          (frame-object-holder words)
          (ir.compiler-source-spans-empty))))))

;; The trial that inlines a hot callee keeps a caller of up to 2560.
(test
  frame-object-words-weigh-in-a-hot-caller
  (ci.intern-reset!)
  (test.assert-true (frame-object-holder-fits? 2557) "a body of 2560")
  (test.assert-false (frame-object-holder-fits? 2558) "a body of 2561"))