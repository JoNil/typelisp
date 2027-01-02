;; compiler_optimize_load_facts_tests.tl - What `gvn` knows of a pointer when it
;; decides whether a loaded array header survives a store in another block.
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.test)
(import compiler_ast_types as ast)
(import compiler_builtin_ids as cbi)
(import compiler_intern as ci)
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import compiler_optimize as opt)
(import compiler_profile_state as profile_state)

(define load-facts-representations : ir.CompilerIrRepresentationIndex
  (ir.compiler-ir-representation-index-empty))

;; IR text names a user's `tl_alloc`; make it the runtime's.
(define (load-facts-runtime-alloc
  [text-name : i64]
  [instrs : ir.CompilerIrInstrSeq]) : ir.CompilerIrInstrSeq
  (let
    [builder
      (ir.compiler-ir-instr-builder-with-capacity
        (ir.compiler-ir-instr-seq-count instrs))]
    (for [i (iterator.range 0 (ir.compiler-ir-instr-seq-count instrs))]
      (let
        [instr (ir.compiler-ir-instr-seq-borrow instrs i)]
        (ir.compiler-ir-instr-builder-push!
          (&mut builder)
          (match instr
            [(Call dst name _ _)
              (if (= name text-name)
                (ir.ir-call
                  dst
                  cbi.compiler-builtin-id-tl-alloc
                  (One (I64 64))
                  (U64))
                (ir.clone-compiler-ir-instr instr))]
            [_ (ir.clone-compiler-ir-instr instr)]))))
    (ir.compiler-ir-instr-builder-to-seq builder)))

;; The loads `gvn` leaves.
(define (load-facts-loads
  [params : ir.CompilerIrParamSeq]
  [text : ir.CompilerIrBlockList]) : i64
  (load-facts-loads-where true params text))

;; `verified?` is false for a function SSA refused.
(define (load-facts-loads-where
  [verified? : bool]
  [params : ir.CompilerIrParamSeq]
  [text : ir.CompilerIrBlockList]) : i64
  (let
    [blocks
      (opt.opt-blocks-map-seq
        text
        load-facts-runtime-alloc
        (ir.compiler-ir-test-symbol "tl_alloc"))]
    [summaries : opt.OptProgramSummaries (opt.opt-program-summaries-empty)]
    [ctx : opt.OptCfgContext (opt.opt-cfg-context-build-borrowed (& blocks))]
    [loads : i64 0]
    (match (opt.opt-dom-load-cse-blocks-with-analysis
      (profile_state.compiler-profile-state-metrics
        (profile_state.compiler-profile-state-new))
      (ast.ast-node-pool-reader-type-segment-bases)
      (&mut ctx)
      (& params)
      (& summaries.call-memory)
      (& summaries.global-cell)
      verified?
      32
      blocks
      (& load-facts-representations))
      [(opt.OptDomLoadCseResult.Result out _ _ _)
        (let
          [view (ir.compiler-ir-block-list-view (& out))]
          (for [at (iterator.range 0 (array-length view))]
            (match (& (array-ref view at))
              [(Block _ instrs)
                (for [i (iterator.range 0 instrs.len)]
                  (match (ir.compiler-ir-instr-seq-borrow instrs i)
                    [(Load _ _ _) (+= loads 1)]
                    [_ unit]))])))])
    loads))

(define (load-facts-params) : ir.CompilerIrParamSeq
  (irt.params
    "a=%0:(&mut v (__tl_dyn-array i64)), i=%1:i64, b=%2:bool, p=%3:u64"))

;; The block that loads the data pointer writes nothing; the store through that
;; pointer is in the next one.
(test
  load-facts-pointer-from-a-block-that-only-reads
  (ci.intern-reset!)
  (cbi.compiler-builtin-initialize-for-parse!)
  (test.assert-i64-eq
    (load-facts-loads
      (load-facts-params)
      (irt.blocks
        "entry:
           %4 = gep %0, 1 : i64
           %5 = load %4 : i64
           branch %2, read, join
         read:
           %6 = load %0 : (ElemPtr 8)
           %7 = gep %6, %1 : i64
           %8 = load %7 : i64
           jump write
         write:
           store_ptr %7, 9 : i64
           jump join
         join:
           %9 = gep %0, 1 : i64
           %10 = load %9 : i64
           return %10"))
    3
    "the length read before the branch is still good"))

;; The same blocks with a store through a pointer nothing is known of.
(test
  load-facts-unknown-pointer-ends-the-header
  (ci.intern-reset!)
  (cbi.compiler-builtin-initialize-for-parse!)
  (test.assert-i64-eq
    (load-facts-loads
      (load-facts-params)
      (irt.blocks
        "entry:
           %4 = gep %0, 1 : i64
           %5 = load %4 : i64
           branch %2, read, join
         read:
           %7 = gep %3, %1 : i64
           %8 = load %7 : i64
           jump write
         write:
           store_ptr %7, 9 : i64
           jump join
         join:
           %9 = gep %0, 1 : i64
           %10 = load %9 : i64
           return %10"))
    3
    "the store may have changed the length"))

;; A frame slot is not storage that `tl_alloc` hands out here, so a store to the
;; allocation leaves the slot's word; a store through the slot's own address
;; or an unknown pointer does not.
(define (load-facts-slot-loads [store-base : i64]) : i64
  (load-facts-loads
    (load-facts-params)
    (match store-base
      [0
        (irt.blocks
          "entry:
             %5 = addr_of %4 storage 2 : (__tl_dyn-array i64)
             %6 = call tl_alloc(64) : u64
             %7 = gep %5, 1 : i64
             %8 = load %7 : i64
             %9 = gep %6, %1 : i64
             store_ptr %9, 9 : i64
             %10 = load %7 : i64
             %11 = add %8, %10 : i64
             return %11")]
      [1
        (irt.blocks
          "entry:
             %5 = addr_of %4 storage 2 : (__tl_dyn-array i64)
             %6 = call tl_alloc(64) : u64
             %7 = gep %5, 1 : i64
             %8 = load %7 : i64
             %9 = gep %5, %1 : i64
             store_ptr %9, 9 : i64
             %10 = load %7 : i64
             %11 = add %8, %10 : i64
             return %11")]
      [_
        (irt.blocks
          "entry:
             %5 = addr_of %4 storage 2 : (__tl_dyn-array i64)
             %6 = call tl_alloc(64) : u64
             %7 = gep %5, 1 : i64
             %8 = load %7 : i64
             %9 = gep %3, %1 : i64
             store_ptr %9, 9 : i64
             %10 = load %7 : i64
             %11 = add %8, %10 : i64
             return %11")])))

(test
  load-facts-frame-slot-beside-an-allocation
  (ci.intern-reset!)
  (cbi.compiler-builtin-initialize-for-parse!)
  (test.assert-i64-eq (load-facts-slot-loads 0) 1 "store to the allocation")
  (test.assert-i64-eq (load-facts-slot-loads 1) 2 "store to the slot itself")
  (test.assert-i64-eq (load-facts-slot-loads 2) 2 "store to an unknown place"))

;; A word read after the allocation may be in it. `side` takes its state from
;; `entry` across the allocation's block, which must not make the allocation
;; newer than that read. Either successor of `read` may be walked first.
(define (load-facts-side-block-loads [side-first? : bool]) : i64
  (load-facts-loads
    (load-facts-params)
    (if side-first?
      (irt.blocks
        "entry:
           branch %2, make, side
         make:
           %4 = call tl_alloc(64) : u64
           store_ptr %3, %4 : u64
           jump read
         read:
           %5 = gep %3, 1 : i64
           %6 = load %5 : u64
           %7 = load %6 : i64
           branch %2, side, write
         side:
           %8 = load %3 : i64
           return %8
         write:
           store_ptr %4, 9 : i64
           %9 = load %6 : i64
           %10 = add %7, %9 : i64
           return %10")
      (irt.blocks
        "entry:
           branch %2, make, side
         make:
           %4 = call tl_alloc(64) : u64
           store_ptr %3, %4 : u64
           jump read
         read:
           %5 = gep %3, 1 : i64
           %6 = load %5 : u64
           %7 = load %6 : i64
           branch %2, write, side
         side:
           %8 = load %3 : i64
           return %8
         write:
           store_ptr %4, 9 : i64
           %9 = load %6 : i64
           %10 = add %7, %9 : i64
           return %10"))))

(test
  load-facts-allocation-keeps-its-first-epoch
  (ci.intern-reset!)
  (cbi.compiler-builtin-initialize-for-parse!)
  (test.assert-i64-eq (load-facts-side-block-loads true) 4 "side block first")
  (test.assert-i64-eq (load-facts-side-block-loads false) 4 "side block last"))

;; A parameter defined again is no longer its caller's reference: here it is the
;; allocation, so the store through %6 changes what %8 reads.
(test
  load-facts-parameter-defined-again
  (ci.intern-reset!)
  (cbi.compiler-builtin-initialize-for-parse!)
  (test.assert-i64-eq
    (load-facts-loads-where
      false
      (load-facts-params)
      (irt.blocks
        "entry:
           %6 = call tl_alloc(64) : u64
           %0 = mov %6 : u64
           %7 = mov %0 : u64
           %8 = gep %7, 1 : i64
           %10 = load %8 : i64
           %11 = gep %6, %1 : i64
           store_ptr %11, 9 : i64
           %12 = load %8 : i64
           %13 = add %10, %12 : i64
           return %13"))
    2
    "the store wrote the word"))

;; `exit` is walked before the loop's body, so the body's data pointer has to be
;; learned while the state is carried over it.
(test
  load-facts-pointer-from-a-block-not-walked-yet
  (ci.intern-reset!)
  (cbi.compiler-builtin-initialize-for-parse!)
  (test.assert-i64-eq
    (load-facts-loads
      (load-facts-params)
      (irt.blocks
        "entry:
           %4 = gep %0, 1 : i64
           %5 = load %4 : i64
           jump head
         head:
           branch %2, body, exit
         body:
           %6 = load %0 : (ElemPtr 8)
           %7 = gep %6, %1 : i64
           store_ptr %7, %5 : i64
           jump head
         exit:
           %8 = gep %0, 1 : i64
           %9 = load %8 : i64
           return %9"))
    2
    "the store in the body leaves the length"))

;; One length read before and after a branch whose long side has `blocks` blocks
;; and stores through the array's data pointer.
(define (load-facts-region-loads [blocks : i64] [reads? : bool]) : i64
  (let
    [text : String
      (string.concat3-borrowed
        "entry:
           %4 = gep %0, 1 : i64
           %5 = load %4 : i64
           %6 = load %0 : (ElemPtr 8)
           %7 = gep %6, %1 : i64
           branch %2, side1, join
         side1:
           store_ptr %7, "
        (if reads?
          "%5"
          "9")
        " : i64\n")]
    (for [at (iterator.range 2 (+ blocks 1))]
      (let
        [name : String (string.int->string at)]
        (set! text (string.concat3-borrowed (& text) "jump side" (& name)))
        (set! text (string.concat3-borrowed (& text) "\nside" (& name)))
        (set! text (string.append (& text) ":\n"))))
    (load-facts-loads
      (load-facts-params)
      (irt.blocks
        (string.append
          (& text)
          "jump join
         join:
           %9 = gep %0, 1 : i64
           %10 = load %9 : i64
           return %10")))))

(test
  load-facts-long-region-keeps-what-it-reads
  (ci.intern-reset!)
  (cbi.compiler-builtin-initialize-for-parse!)
  (test.assert-i64-eq (load-facts-region-loads 8 false) 2 "eight blocks")
  (test.assert-i64-eq (load-facts-region-loads 9 false) 3 "nine blocks")
  (test.assert-i64-eq
    (load-facts-region-loads 9 true)
    2
    "nine blocks that read the length"))