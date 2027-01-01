;; compiler_optimize_mem_access_tests.tl - What each pass takes an instruction to do
;; to memory. `compiler-ir-instr-mem-access` answers; these are the passes that ask.
(import stdlib.hashmap)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.test)
(import compiler_ast_types as ast)
(import compiler_intern as ci)
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import compiler_optimize as opt)
(import compiler_profile_state as profile_state)
(import compiler_regalloc as reg)
(import (hashmap.hashmap i64 i64) as opt_i64_i64_map)

(define mem-access-representations : ir.CompilerIrRepresentationIndex
  (ir.compiler-ir-representation-index-empty))

(define (mem-access-loads [blocks : (& ir.CompilerIrBlockList)] [byte? : bool]) : i64
  (let
    [view (ir.compiler-ir-block-list-view blocks)]
    [loads : i64 0]
    (for [at (iterator.range 0 (array-length view))]
      (match (& (array-ref view at))
        [(Block _ instrs)
          (for [i (iterator.range 0 instrs.len)]
            (match (ir.compiler-ir-instr-seq-borrow instrs i)
              [(Load _ _ (U8)) (when byte? (+= loads 1))]
              [(Load _ _ _) (unless byte? (+= loads 1))]
              [_ unit]))]))
    loads))

;; One word read before and after `between`.
(define (mem-access-two-reads [between : (& str)]) : ir.CompilerIrBlockList
  (irt.blocks
    (str_cat.str-cat
      "entry:
         %2 = load %0 : i64
         "
      between
      "
         %3 = load %0 : i64
         %4 = add %2, %3 : i64
         return %4")))

(define (mem-access-params) : ir.CompilerIrParamSeq
  (irt.params "p=%0:(Ptr i64), v=%1:i64"))

;; The loads load CSE leaves of the two.
(define (mem-access-cse-loads [between : (& str)]) : i64
  (let
    [blocks (mem-access-two-reads between)]
    [summaries : opt.OptProgramSummaries (opt.opt-program-summaries-empty)]
    [params (mem-access-params)]
    [ctx : opt.OptCfgContext (opt.opt-cfg-context-build-borrowed (& blocks))]
    (match (opt.opt-dom-load-cse-blocks-with-analysis
      (profile_state.compiler-profile-state-metrics
        (profile_state.compiler-profile-state-new))
      (ast.ast-node-pool-reader-type-segment-bases)
      (&mut ctx)
      (& params)
      (& summaries.call-memory)
      (& summaries.global-cell)
      true
      32
      blocks
      (& mem-access-representations))
      [(opt.OptDomLoadCseResult.Result out _ _ _)
        (mem-access-loads (& out) false)])))

;; Whether the allocator may read the word again at any later use.
(define (mem-access-reads-again? [between : (& str)]) : bool
  (reg.compiler-reg-remat-invariant-loads-ok?
    (&
      (ir.CompilerIrFunction.Function
        (ir.compiler-ir-test-symbol "two_reads")
        (mem-access-params)
        (I64)
        32
        (mem-access-two-reads between)
        Ordinary
        false))))

;; The optimizer and the allocator give one answer.
(test
  mem-access-one-answer
  (ci.intern-reset!)
  (for [between
    (array
      "%10 = vector_shuffle %11, %12, %13 active 4 lanes 4 : i64"
      "bounds_check %1, 8 message \"ok\"")]
    (test.assert-i64-eq
      (mem-access-cse-loads between)
      1
      "a check leaves memory alone: load CSE")
    (test.assert-true
      (mem-access-reads-again? between)
      "a check leaves memory alone: the allocator"))
  (for [between
    (array
      "%10 = syscall(39)"
      "%10 = cpuid 7, 0 word 1"
      "%10 = xgetbv 0"
      "%10 = call other() : i64"
      "%10 = call* %1() : i64"
      "store_ptr %1, 5 : i64"
      "vector_store %1, 0, %11 lanes 4 : i64")]
    (test.assert-i64-eq
      (mem-access-cse-loads between)
      2
      "a call, a store and a barrier stop a read: load CSE")
    (test.assert-false
      (mem-access-reads-again? between)
      "a call, a store and a barrier stop a read: the allocator")))

;; Eight byte loads of an object, composed after `between`.
(define (mem-access-composed-byte-loads [between : (& str)]) : i64
  (let
    [text : String
      "entry:
         %1 = addr_of %2 storage 1 : i64
         store_ptr %1, %0 : i64
"]
    (for [k (iterator.range 0 8)]
      (let
        [n : String (string.int->string (+ 10 k))]
        [m : String (string.int->string (+ 20 k))]
        [w : String (string.int->string (+ 30 k))]
        [off : String (string.int->string k)]
        (set!
          text
          (str_cat.str-cat
            (& text)
            "%"
            (& n)
            " = gep %1, "
            (& off)
            " : u8
%"
            (& m)
            " = load %"
            (& n)
            " : u8
%"
            (& w)
            " = cast %"
            (& m)
            " : u8 to i64
"))))
    (set! text (str_cat.str-cat (& text) between "\n"))
    (for [k (iterator.range 1 8)]
      (let
        [w : String (string.int->string (+ 30 k))]
        [s : String (string.int->string (+ 40 k))]
        [o : String (string.int->string (+ 50 k))]
        [before : String
          (string.int->string
            (if (= k 1)
              30
              (+ 49 k)))]
        [bits : String (string.int->string (* 8 k))]
        (set!
          text
          (str_cat.str-cat
            (& text)
            "%"
            (& s)
            " = shl %"
            (& w)
            ", "
            (& bits)
            " : i64
%"
            (& o)
            " = bit_or %"
            (& before)
            ", %"
            (& s)
            " : i64
"))))
    (set! text (str_cat.str-cat (& text) "return %57"))
    (let
      [out
        (opt.opt-load-combine-blocks
          64
          (&mut (opt.opt-use-cache-new))
          (irt.blocks text))]
      (mem-access-loads (& out) true))))

;; The one load stands where the last byte is used. An `addr_of` before it hands the
;; object out again, with other contents.
(test
  mem-access-bytes-stay-above-addr-of
  (ci.intern-reset!)
  (test.assert-i64-eq
    (mem-access-composed-byte-loads "%60 = add %0, 1 : i64")
    0
    "eight byte loads become one")
  (test.assert-i64-eq
    (mem-access-composed-byte-loads "%60 = addr_of %2 storage 1 : i64")
    8
    "no byte load moves past an addr_of"))

;; Whether the object becomes the caller's storage when the block `failing` runs after
;; the copy into it on one path.
(define (mem-access-object-is-result? [failing : (& str)]) : bool
  (let
    [blocks
      (irt.blocks
        (str_cat.str-cat
          "entry:
             %7 = addr_of %6 storage 4 : i64
             store_ptr %7, 11 : i64
             copy_bytes %0, %7, 32
             branch %2, stop, go
           stop:
             "
          failing
          "
           go:
             return %0"))]
    [params (irt.params "result=%0:u64, x=%1:u64, cond=%2:bool")]
    [none (opt.opt-sym-map-from-map (& (opt_i64_i64_map.with-capacity 1)))]
    [sc : opt.OptFwdScratch (opt.opt-fwd-scratch-empty 16 0)]
    [out
      (opt.opt-nrvo-run
        16
        0
        32
        (& params)
        (& none)
        (& none)
        (&mut (opt.opt-use-cache-new))
        (&mut sc)
        blocks)]
    (not (string.contains (& (irt.blocks-text out)) "copy_bytes"))))

(test
  mem-access-never-call-still-reads
  (ci.intern-reset!)
  (test.assert-true
    (mem-access-object-is-result?
      "bounds_check %1, 8 message \"ok\"
             jump go")
    "a check reads nothing")
  (test.assert-false
    (mem-access-object-is-result? "%8 = call die() : never")
    "a callee that never comes back reads what was written")
  (test.assert-false
    (mem-access-object-is-result? "%8 = call* %1() : never")
    "so does an indirect one"))

;; The word read at entry can be read again below a call that never comes back.
(define (mem-access-reads-again-beside? [failing : (& str)]) : bool
  (reg.compiler-reg-remat-invariant-loads-ok?
    (&
      (ir.CompilerIrFunction.Function
        (ir.compiler-ir-test-symbol "beside")
        (irt.params "p=%0:(Ptr i64), v=%1:i64, cond=%2:bool")
        (I64)
        32
        (irt.blocks
          (str_cat.str-cat
            "entry:
               %3 = load %0 : i64
               branch %2, stop, go
             stop:
               "
            failing
            "
             go:
               return %3"))
        Ordinary
        false))))

(test
  mem-access-never-call-writes-nothing-here
  (ci.intern-reset!)
  (for [call (array "%8 = call die()" "%8 = call* %1()" "%8 = call_c* %1()")]
    (test.assert-true
      (mem-access-reads-again-beside? (& (str_cat.str-cat (& call) " : never")))
      "nothing here runs after it")
    (test.assert-false
      (mem-access-reads-again-beside?
        (& (str_cat.str-cat (& call) " : i64\n jump go")))
      "one that comes back may have written")))

;; LICM counts every indirect call, so its refusal report has to name one.
(test
  mem-access-refusal-names-the-call
  (ci.intern-reset!)
  (for [text
    (array
      "%8 = call* %1() : i64"
      "%8 = call* %1() : never"
      "%8 = call_c* %1() : never")]
    (test.assert-i64-eq
      (opt.opt-licm-refuse-blame-other 1 (& (irt.instr text))).code
      2
      "an indirect call"))
  (test.assert-i64-eq
    (opt.opt-licm-refuse-blame-other 1 (& (irt.instr "%8 = syscall(39)"))).code
    6
    "a barrier")
  (test.assert-i64-eq
    (opt.opt-licm-refuse-blame-other
      1
      (& (irt.instr "bounds_check %1, 8 message \"ok\""))).code
    0
    "a check"))