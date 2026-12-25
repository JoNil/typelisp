;; compiler_optimize_dirty_storage_tests.tl - The optimizer's scratch tables
;; never expose a stale cell of reused arena storage.
;;
;; A table made by `__tl_make-array-uninit` is sound when each read is guarded:
;; the cell is written before any read, lies below a count, carries the current
;; generation, or is announced by a presence mark. Every case renders what the
;; guards let through (tables, use counts, optimized IR) as text. The reference
;; comes from zero-filled storage before a dirty span opens. The dirty run
;; repeats it over both patterns, and a second case runs over the bytes the
;; first one left behind.
(import stdlib.iterator)
(import stdlib.arena)
(import stdlib.comptime)
(import stdlib.io)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.text_buf)
(import stdlib.test)
(import stdlib.hashmap)
(import (hashmap.hashmap i64 i64) as opt_i64_i64_map)
(import compiler_ast_types as ast)
(import compiler_dirty_arena_test_support as dirty)
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import compiler_opt_range as opt_range)
(import compiler_optimize as opt)
(import compiler_optimize_tests as fixture)
(import compiler_profile_state as profile_state)

(define opt-dirty-span-bytes : i64
  4194304)

(define (opt-dirty-enter! [handle : i64]) : unit
  (unsafe
    ;; lint-allow: raw-arena-op -- moves between the test's span and its home.
    (arena.tl_arena_set handle)))

;; Empties the span for the next case and puts the bytes the last case wrote
;; back, so the next one allocates over them. A zero span is zeroed instead.
(define (opt-dirty-rewind! [span : (& span dirty.TestDirtyArenaSpan)]) : unit
  (let
    [end : u64 (dirty.test-dirty-arena-alloc-address 8)]
    [bytes : i64 (cast (- end span.start) : i64)]
    (dirty.test-dirty-require
      (dirty.test-dirty-arena-contains? span end 8)
      "the first case stays in the dirty span")
    (opt-dirty-enter! span.home)
    (let
      [left : (__tl_dyn-array u8) (__tl_make-array u8 bytes)]
      (when
        (!= span.pattern (cast 0 : u8))
        (for [i (iterator.range 0 bytes)]
          (set!
            (array-ref left i)
            (dirty.test-dirty-arena-byte (+ span.start (cast i : u64))))))
      (opt-dirty-enter! span.arena)
      (unsafe
        ;; lint-allow: raw-arena-op -- the span owns the arena it rewinds.
        (arena.tl_region_reset span.mark))
      ;; The whole span: a pass that rewound it itself left poison behind.
      (dirty.test-dirty-arena-fill-range!
        span.start
        opt-dirty-span-bytes
        span.pattern)
      (for [i (iterator.range 0 bytes)]
        (dirty.test-dirty-arena-fill-range!
          (+ span.start (cast i : u64))
          1
          (array-ref left i))))))

;; The texts of case `first` and, over the storage it used, case `second`.
(define (opt-dirty-text
  [pattern : u8]
  [run : (-> i64 String)]
  [first : i64]
  [second : i64]) : String
  (let
    [span : dirty.TestDirtyArenaSpan
      (dirty.test-dirty-arena-span opt-dirty-span-bytes pattern)]
    [out : String ""]
    (for [step (iterator.range 0 2)]
      (when (= step 1) (opt-dirty-rewind! (& span)))
      (let
        [text : String
          (run
            (if (= step 0)
              first
              second))]
        (opt-dirty-enter! span.home)
        (set! out (str_cat.str-cat out "== case\n" text))
        ;; The installed address-taken set must not outlive the span.
        (opt.opt-function-addr-taken-install!
          0
          (& (ir.compiler-ir-block-list-empty)))
        (opt-dirty-enter! span.arena)))
    (dirty.test-dirty-arena-finish! (& span))
    out))

;; Runs both cases on clean and on dirty storage; returns the clean text.
(define (opt-dirty-check! [run : (-> i64 String)] [first : i64] [second : i64]) : String
  (let
    [expected : String (opt-dirty-text (cast 0 : u8) run first second)]
    (for [index (iterator.range 0 2)]
      (let
        [pattern : u8
          (if (= index 0)
            (cast 0xA5 : u8)
            (cast 0x01 : u8))]
        [actual : String (opt-dirty-text pattern run first second)]
        (unless
          (string.eq actual expected)
          (io.panic
            (str_cat.str-cat
              "dirty storage changed the result\n-- clean\n"
              expected
              "-- dirty\n"
              actual)))))
    expected))

;; One line: `name` and then `items`.
(define (opt-dirty-row [name : (& str)] [items : (& (Slice i64))]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    (text_buf.append! out (string.copy name))
    (for [i (iterator.range 0 (length items))]
      (text_buf.append! out " ")
      (text_buf.append-int! out (array-ref items i)))
    (text_buf.append! out "\n")
    (text_buf.render out)))

(defmacro (opt-dirty-row!
  [out : comptime.Expr]
  [name : comptime.Expr]
  [items : comptime.Expr ...]) : unit
  `(text_buf.append! ,out (opt-dirty-row ,name (& (array ,@items)))))

(define (opt-dirty-row32
  [name : (& str)]
  [items : (& (__tl_dyn-array i32))]
  [count : i64]) : String
  (let
    [wide : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    (for [i (iterator.range 0 count)]
      (set! (array-ref wide i) (cast (array-ref items i) : i64)))
    (opt-dirty-row name (slice-view wide 0 count))))

(define (opt-dirty-blocks-text [blocks : (& ir.CompilerIrBlockList)]) : String
  (irt.blocks-text (ir.clone-compiler-ir-block-list blocks)))

;; Optimized IR as text with its use counts, under a line that says whether the
;; pass changed `before`.
(define (opt-dirty-ir-text
  [before : String]
  [frame : i64]
  [blocks : ir.CompilerIrBlockList]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    [uses : (__tl_dyn-array i32)
      (opt.opt-collect-blocks-uses-array frame (& blocks))]
    [after : String (irt.blocks-text blocks)]
    (text_buf.append!
      out
      (if (string.eq before after)
        "unchanged\n"
        "rewritten\n"))
    (text_buf.append! out after)
    (text_buf.append! out (opt-dirty-row32 "\nuses" (& uses) frame))
    (text_buf.render out)))

;; --- Forwarding use lists (`opt-fwd-ensure-csr!`) ------------------------------
;; Case 0 passes the same vars again and again, so the use lanes outgrow their
;; first capacity twice. Its blocks hold 1 to 9 instructions, it has a loop, a
;; block no edge reaches, repeated memory accesses and vars nothing defines.
;; Case 1 is a small function, case 2 a lone return and case 3 has no block.
(define (opt-dirty-function [case : i64]) : ir.CompilerIrFunction
  (cond
    [(= case 0)
      (irt.func
        "function @dirty_large(p=%0:u64, n=%1:i64, c=%2:bool) -> i64 vars 40 {
         entry:
           %3 = gep %0, %1 : i64
           %4 = load %3 : i64
           %5 = add %4, 1 : i64
           store_ptr %3, %5 : i64
           %6 = load %3 : i64
           %7 = mov %6 : i64
           %8 = call callee(%7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6) : i64
           %9 = call callee(%7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6, %7, %6) : i64
           branch %2, before, other
         other:
           %18 = add %1, 0 : i64
           jump join
         before:
           jump head
         head:
           %10 = phi [0, before], [%12, body] : i64
           %11 = phi [0, before], [%14, body] : i64
           %13 = lt %10, %1 : i64
           branch %13, body, join
         body:
           %15 = gep %0, %10 : i64
           %16 = load %15 : i64
           %14 = add %11, %16 : i64
           %12 = add %10, 1 : i64
           jump head
         orphan:
           %20 = add %1, 2 : i64
           jump join
         join:
           %21 = phi [%18, other], [%11, head], [%20, orphan] : i64
           %22 = add %21, %9 : i64
           return %22
         }")]
    [(= case 1)
      (irt.func
        "function @dirty_small(p=%0:u64) -> i64 vars 6 {
         entry:
           %1 = load %0 : i64
           %2 = load %0 : i64
           %3 = add %1, %2 : i64
           return %3
         }")]
    [(= case 2)
      (irt.func
        "function @dirty_return() -> unit vars 0 {
         entry:
           return
         }")]
    [else
      (Function
        (fixture.opt-test-symbol "dirty_empty")
        (ir.compiler-ir-param-seq-empty)
        (Unit)
        0
        (ir.compiler-ir-block-list-empty)
        Ordinary
        false)]))

(define (opt-dirty-fwd-run [case : i64]) : String
  (match (opt-dirty-function case)
    [(Function _ params _ frame blocks _ _)
      (let
        [out : text_buf.TextBuf (text_buf.empty)]
        [sc : opt.OptFwdScratch (opt.opt-fwd-scratch-empty frame -1)]
        [cache : opt.OptUseCache (opt.opt-use-cache-new)]
        [fresh : (__tl_dyn-array i32)
          (opt.opt-collect-blocks-uses-array frame (& blocks))]
        [count : i64 (ir.compiler-ir-block-list-count (& blocks))]
        (set! sc.storage (opt.opt-pass-block-storage (& blocks)))
        (opt.opt-fwd-ensure-csr! (&mut sc) (& params) (& blocks))
        ;; The seeded cache must hold the counts of a fresh scan.
        (opt.opt-use-cache-seed-from-fwd! (&mut cache) (& sc) (& blocks))
        (for [var (iterator.range 0 frame)]
          (dirty.test-dirty-require-i64-eq
            (cast (array-ref cache.counts var) : i64)
            (cast (array-ref fresh var) : i64)
            "a seeded use count is the scanned one"))
        (text_buf.append!
          out
          (str_cat.str-cat
            (opt-dirty-row32 "blocks" (& sc.blk-start) (+ count 1))
            (opt-dirty-row32
              "dsts"
              (& sc.dst-at)
              (ir.compiler-ir-block-list-instruction-count (& blocks)))
            (opt-dirty-row32 "offsets" (& sc.use-offsets) (+ frame 1))
            (opt-dirty-row32
              "uses"
              (& sc.use-locs)
              (cast (array-ref sc.use-offsets frame) : i64))
            (opt-dirty-row32 "defs" (& sc.defs) frame)
            (opt-dirty-row32 "def blocks" (& sc.def-b) frame)
            (opt-dirty-row32 "def slots" (& sc.def-p) frame)
            (opt-dirty-row32 "counts" (& cache.counts) frame)))
        (for [var (iterator.range 0 frame)]
          ;; Generations restart from 2000000000 on in fresh arrays. Generation
          ;; 0x01010101 then equals a cell of the second dirty pattern.
          (cond
            [(= var 1) (set! sc.hit-gen (cast 1999999999 : i32))]
            [(= var 3) (set! sc.hit-gen (cast 0x01010100 : i32))]
            [else unit])
          (opt.opt-mark-reset! (&mut sc.marks) frame 8)
          (opt.opt-mark-push! (&mut sc.marks) var)
          (opt.opt-mark-push! (&mut sc.marks) 0)
          (let
            [hits : i64 (opt.opt-fwd-collect-hits! (&mut sc) 0 0)]
            (opt-dirty-row! out "gen" (cast sc.hit-gen : i64))
            (for [h (iterator.range 0 hits)]
              (let
                [hit : opt.OptFwdHit (opt.opt-fwd-hit-at (& sc) h)]
                (opt-dirty-row! out "hit" hit.b hit.p hit.cnt)))))
        (text_buf.render out))]))

(test
  opt-fwd-use-lists-dirty-growth-rollover-and-reuse
  (let
    [text : String (opt-dirty-check! opt-dirty-fwd-run 0 1)]
    ;; 108 uses in 26 instructions: the lanes start at 52 cells and grow twice.
    (test.assert-true
      (string.contains text "blocks 0 9 11 12 16 21 23 26\n")
      "the large function has partly filled blocks")
    (test.assert-true
      (string.contains text "hit 0 6 20\n")
      "20 uses of one var in one call are one hit")
    (test.assert-true
      (and
        (string.contains text "gen 2000000000\n")
        (not (string.contains text "gen 2000000001\n"))
        (string.contains text "gen 16843009\n"))
      "hit generations roll over"))
  (test.assert-true
    (string.contains (opt-dirty-check! opt-dirty-fwd-run 0 3) "blocks 0\n")
    "a function with no block has empty use lists")
  (opt-dirty-check! opt-dirty-fwd-run 1 2)
  (opt-dirty-check! opt-dirty-fwd-run 3 0)
  unit)

;; --- Forwarding and load-combine passes over the existing fixtures --------------
;; Cases from 0 are the modes of `slot-fwd-local-and-join`, from 100 those of
;; the read-only copy fixture, from 200 those of `load-combine-byte-compose` and
;; from 300 those of `load-store-combine-32`.
(define (opt-dirty-fixture-run [case : i64]) : String
  (let
    [mode : i64 (% case 100)]
    [clean : opt_i64_i64_map.Map (opt_i64_i64_map.with-capacity 4)]
    [cache : opt.OptUseCache (opt.opt-use-cache-new)]
    [frame : i64 (cond [(< case 100) 48] [(< case 200) 16] [else 700])]
    [blocks : ir.CompilerIrBlockList
      (cond
        [(< case 100) (fixture.opt-slot-fwd-local-join-blocks mode false)]
        [(< case 200) (fixture.opt-copy-fwd-test-blocks mode false)]
        [(< case 300) (fixture.opt-lc-compose-test-blocks mode)]
        [else (fixture.opt-sc-test-blocks mode)])]
    [before : String (opt-dirty-blocks-text (& blocks))]
    (opt.opt-function-addr-taken-install! frame (& blocks))
    (opt-dirty-ir-text
      before
      frame
      (cond
        [(< case 100)
          (fixture.opt-test-slot-fwd-function-blocks-with-clean
            frame
            -1
            (& (irt.params "x=%0:u64, c=%2:bool"))
            (& clean)
            (&mut cache)
            blocks)]
        [(< case 200)
          (fixture.opt-test-copy-fwd-function-blocks
            frame
            (& (irt.params "src=%0:u64, other=%1:u64, cond=%2:bool"))
            (& clean)
            (& clean)
            (&mut cache)
            blocks)]
        [else (opt.opt-load-combine-blocks frame (&mut cache) blocks)]))))

(test
  opt-forwarding-passes-dirty-reuse
  ;; A join then straight-line slots, and a two-arm copy.
  (let
    [text : String
      (str_cat.str-cat
        (opt-dirty-check! opt-dirty-fixture-run 6 0)
        (opt-dirty-check! opt-dirty-fixture-run 6 1)
        (opt-dirty-check! opt-dirty-fixture-run 6 102)
        (opt-dirty-check! opt-dirty-fixture-run 102 100))]
    (test.assert-true
      (not (string.contains text "unchanged"))
      "every function is forwarded")))

;; --- SSA variable types ---------------------------------------------------------
;; Binds `count` vars `(k * step) % modulus` twice over, the second time with
;; another type, and renders the table through its reader functions.
(define (opt-dirty-ssa-types-text
  [types : opt.OptSsaVarTypes]
  [count : i64]
  [step : i64]
  [modulus : i64]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    (for [k (iterator.range 0 (* 2 count))]
      (opt.opt-ssa-var-types-set!
        (&mut types)
        (% (* k step) modulus)
        (Var (+ 1000 k))))
    (opt.opt-ssa-var-types-set! (&mut types) -1 (Var 1))
    (opt-dirty-row! out "capacity" (array-length types.present))
    (for [i (iterator.range 0 (opt.opt-ssa-var-types-count (& types)))]
      (opt-dirty-row!
        out
        "newest"
        (opt.opt-ssa-var-types-newest-var (& types) i)))
    (for [var (iterator.range -1 (+ (array-length types.present) 1))]
      (opt-dirty-row!
        out
        "type"
        var
        (match (opt.opt-ssa-var-types-lookup (& types) var)
          [(Some (Var id)) id]
          [(Some _) -2]
          [(No) -1])))
    (text_buf.render out)))

(define (opt-dirty-ssa-types-run [case : i64]) : String
  (cond
    [(= case 0)
      ;; From no capacity through 16, 32 and 64 to 128 with holes.
      (opt-dirty-ssa-types-text (opt.opt-ssa-var-types-new) 40 7 120)]
    [(= case 1)
      ;; Presized to the frame, partly filled, never grown.
      (opt-dirty-ssa-types-text (opt.opt-ssa-var-types-with-capacity 9) 3 3 9)]
    [else (opt-dirty-ssa-types-text (opt.opt-ssa-var-types-new) 0 1 1)]))

(test
  opt-ssa-var-types-dirty-growth-and-reuse
  (let
    [text : String (opt-dirty-check! opt-dirty-ssa-types-run 0 1)]
    (test.assert-true
      (string.contains text "capacity 128\n")
      "the large table grew from empty")
    (test.assert-true
      (string.contains
        text
        "capacity 9\nnewest 6\nnewest 3\nnewest 0\ntype -1 -1\ntype 0 1003\ntype 1 -1\n")
      "a presized table keeps its holes and rebinds without a new entry"))
  (test.assert-true
    (string.contains
      (opt-dirty-check! opt-dirty-ssa-types-run 0 2)
      "capacity 0\ntype -1 -1\ntype 0 -1\n")
    "an empty table has no binding"))

;; --- Load-combine stamps --------------------------------------------------------
;; One definition table serves every block of a function: a block sees only its
;; own definitions. `stamp` is the generation before the first block.
(define (opt-dirty-stamps-text
  [frame : i64]
  [stamp : i64]
  [blocks : ir.CompilerIrBlockList]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    [defs : opt.OptLoadCombineDefs
      (opt.OptLoadCombineDefs
        (__tl_make-array i32 frame)
        (unsafe
          (__tl_make-array-uninit i32 frame))
        (cast stamp : i32))]
    [found : (__tl_dyn-array i64) (__tl_make-array i64 (+ frame 2))]
    (for [block (ir.compiler-ir-block-list-view (& blocks))]
      (match block
        [(Block _ instrs)
          (opt.opt-load-combine-defs-fill!
            (& instrs.slots)
            instrs.len
            (&mut defs))
          (opt-dirty-row! out "stamp" (cast defs.stamp : i64))
          (for [var (iterator.range -1 (+ frame 1))]
            (set!
              (array-ref found (+ var 1))
              (opt.opt-load-combine-def-index (& defs) var)))
          (text_buf.append!
            out
            (opt-dirty-row "defs" (slice-view found 0 (+ frame 2))))]))
    (text_buf.render out)))

(define (opt-dirty-stamps-run [case : i64]) : String
  (if (= case 0)
    (opt-dirty-stamps-text
      40
      2147483645
      (irt.blocks
        "s0:
           %1 = add %0, 1 : i64
           %2 = add %1, 1 : i64
           %1 = add %2, 1 : i64
           %39 = add %1, %2 : i64
           jump s1
         s1:
           %2 = add %0, 2 : i64
           jump s2
         s2:
           jump s3
         s3:
           %30 = add %0, 3 : i64
           %1 = add %30, %30 : i64
           return %1"))
    (opt-dirty-stamps-text
      5
      0
      (irt.blocks
        "t0:
           %3 = add %0, 1 : i64
           jump t1
         t1:
           return %3"))))

(test
  opt-load-combine-stamps-dirty-rollover-and-reuse
  (let
    [text : String (opt-dirty-check! opt-dirty-stamps-run 0 1)]
    (test.assert-true
      (and
        (string.contains text "stamp 2147483647\ndefs -1 -1 -1 0 -1")
        (string.contains text "stamp 1\ndefs -1 -1 -1 -1 -1")
        (string.contains text "stamp 2\ndefs -1 -1 1 -1 -1"))
      "each block sees only its own definitions across the rollover")
    (test.assert-true
      (string.contains
        text
        "stamp 1\ndefs -1 -1 -1 -1 0 -1 -1\nstamp 2\ndefs -1 -1 -1 -1 -1 -1 -1\n")
      "the small function sees none of the large one's definitions")))

(test
  opt-load-combine-dirty-reuse
  (test.assert-true
    (not
      (string.contains
        (opt-dirty-check! opt-dirty-fixture-run 200 300)
        "unchanged"))
    "both functions fold")
  ;; Every other compose shape after the folding one, and the reverse.
  (for [mode (iterator.range 1 10)]
    (opt-dirty-check! opt-dirty-fixture-run 200 (+ 200 mode)))
  (opt-dirty-check! opt-dirty-fixture-run 204 200)
  unit)

;; --- Partial phi_pre recipes ----------------------------------------------------
;; Renders a recipe cell only behind the guard its readers use: `def-idx` after
;; a definition, the arguments after the kind that writes them, the lists below
;; their counts.
(define (opt-dirty-cell
  [written? : bool]
  [items : (& (__tl_dyn-array i64))]
  [index : i64]) : i64
  (if written?
    (array-ref items index)
    -1))

(define (opt-dirty-recipes-text
  [frame : i64]
  [blocks : (& ir.CompilerIrBlockList)]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    [caps : opt.OptPhiPreCaps (opt.opt-phi-pre-scan-caps blocks)]
    [r : opt.OptPhiPreRecipes
      (opt.opt-phi-pre-build-recipes
        (ast.ast-node-pool-reader-type-segment-bases)
        frame
        blocks
        (& caps))]
    (for [var (iterator.range 0 frame)]
      (let
        [kind : i64 (cast (array-ref r.kind var) : i64)]
        [block : i64 (array-ref r.def-block var)]
        (opt-dirty-row!
          out
          "var"
          block
          (opt-dirty-cell (>= block 0) (& r.def-idx) var)
          kind
          (opt-dirty-cell (!= kind 0) (& r.arg1) var)
          (opt-dirty-cell (and (!= kind 0) (!= kind 7)) (& r.arg2) var)
          (opt-dirty-cell (or (= kind 1) (= kind 2) (= kind 4)) (& r.arg3) var)
          (opt-dirty-cell (= kind 1) (& r.mul-var) var))))
    (text_buf.append!
      out
      (opt-dirty-row "addrs" (slice-view r.addr-vars 0 r.addr-count)))
    (for [k (iterator.range 0 r.load-count)]
      (opt-dirty-row!
        out
        "load"
        (array-ref r.load-dsts k)
        (array-ref r.load-blocks k)
        (array-ref r.load-idxs k)
        (array-ref r.load-ptrs k)
        (array-ref r.load-offs k)
        (match (& (array-ref r.load-tys k))
          [(I64) 1]
          [(U64) 2]
          [_ 0])))
    (for [k (iterator.range 0 r.bc-count)]
      (opt-dirty-row!
        out
        "check"
        (array-ref r.bc-blocks k)
        (array-ref r.bc-idxs k)
        (array-ref r.bc-vars k)
        (match (& (array-ref r.bc-lens k))
          [(Var var) var]
          [_ -1])))
    (text_buf.render out)))

(define (opt-dirty-recipes-source [case : i64]) : String
  (cond
    [(= case 0)
      ;; Every recipe kind next to vars without one, and a join whose checks
      ;; and address the pass moves into the arms.
      "entry:
         %5 = gep %0, 0 : u8
         %6 = load %5 : i64
         %7 = gep %0, %1 : i64
         %8 = load %7 : i64
         %9 = mul %1, 56 : i64
         %10 = gep %0, %9 : u8
         %11 = add %1, 1 : i64
         %12 = mul %11, 56 : i64
         %13 = gep %0, %12 : u8
         %14 = load %10 : i64
         %15 = load %13 : u64
         %16 = sub %2, 0 : i64
         %17 = mov %16 : i64
         %18 = div %6, 3 : i64
         bounds_check %17, %3 message \"entry\"
         branch %4, left, right
       left:
         bounds_check %1, %3 message \"left\"
         %24 = mul %1, 56 : i64
         %25 = gep %0, %24 : u8
         jump join
       right:
         bounds_check %2, %3 message \"right\"
         %26 = mul %2, 56 : i64
         %27 = gep %0, %26 : u8
         jump join
       join:
         %19 = phi [%1, left], [%2, right] : i64
         %28 = phi [%25, left], [%27, right] : u64
         bounds_check %19, %3 message \"join\"
         %20 = mul %19, 56 : i64
         %21 = gep %0, %20 : u8
         %22 = load %21 : i64
         %23 = add %18, %22 : i64
         return %23"]
    [(= case 1)
      "entry:
         %5 = gep %0, %1 : i64
         %6 = load %5 : i64
         branch %4, left, join
       left:
         %8 = gep %0, 16 : u8
         %9 = load %8 : i64
         jump join
       join:
         %10 = phi [%6, entry], [%9, left] : i64
         return %10"]
    [else "entry:
         return %1"]))

(define (opt-dirty-recipes-run [case : i64]) : String
  (let
    [source : String (opt-dirty-recipes-source case)]
    [params : String
      "base=%0:u64, idx=%1:i64, alt=%2:i64, len=%3:i64, cond=%4:bool"]
    [frame : i64 (cond [(= case 0) 30] [(= case 1) 12] [else 5])]
    [blocks : ir.CompilerIrBlockList (irt.blocks (string.copy (& source)))]
    [_marks : unit (opt.opt-function-addr-taken-install! frame (& blocks))]
    [recipes : String (opt-dirty-recipes-text frame (& blocks))]
    [before : String (irt.blocks-text blocks)]
    [after : ir.CompilerIrBlockList
      (fixture.opt-c179-run-phi-pre params frame source)]
    ;; The wider frame leaves room for the vars the pass adds.
    (str_cat.str-cat recipes (opt-dirty-ir-text before (* frame 4) after))))

(test
  opt-phi-pre-partial-recipes-dirty-reuse
  (let
    [text : String (opt-dirty-check! opt-dirty-recipes-run 0 1)]
    ;; One var of each kind the scan writes, and one without a recipe.
    (test.assert-true
      (and
        (string.contains text "\nvar 0 1 0 -1 -1 -1 -1\n")
        (string.contains text "\nvar 0 5 1 0 1 56 9\n")
        (string.contains text "\nvar 0 2 2 0 1 8 -1\n")
        (string.contains text "var 0 0 3 0 0 -1 -1\n")
        (string.contains text " 4 0 19 56 -1\n")
        (string.contains text "\nvar 0 6 5 1 1 -1 -1\n")
        (string.contains text "\nvar 0 4 6 1 56 -1 -1\n")
        (string.contains text "\nvar 0 12 7 16 -1 -1 -1\n"))
      "each kind writes only its own arguments")
    (test.assert-true
      (string.contains text "\nrewritten\n")
      "the pass reads the recipes to rewrite the join"))
  (opt-dirty-check! opt-dirty-recipes-run 0 2)
  (opt-dirty-check! opt-dirty-recipes-run 2 0)
  unit)

;; --- Range trail and relations --------------------------------------------------
;; A state over `frame` tracked vars whose trail and relation arrays start
;; empty, so every array under test comes from their growth.
(define (opt-dirty-range-state [frame : i64]) : opt_range.OptRangeState
  (let
    [vals : (__tl_dyn-array opt_range.OptRangeVal)
      (opt_range.opt-range-val-arr frame)]
    (for [var (iterator.range 0 frame)]
      (set! (array-ref vals var) (opt_range.opt-range-top)))
    (opt_range.OptRangeState
      (unsafe
        (arena.from-raw-handle (arena.tl_arena_current)))
      (ast.ast-node-pool-reader-type-segment-bases)
      frame
      1
      vals
      (__tl_make-array opt_range.OptRangeVarMeta frame)
      (__tl_make-array opt_range.OptRangeTrailEntry 0)
      0
      0
      (__tl_make-array opt_range.OptRangeRelFact 0)
      0
      0
      (opt_range.opt-range-bool-arr 1)
      (__tl_make-array i32 0)
      (__tl_make-array i32 0)
      (__tl_make-array opt_range.OptRangeBlockPlan 0)
      false
      frame
      (__tl_make-array i32 0)
      0
      (__tl_make-array i64 0)
      0
      (__tl_make-array i32 0))))

(define (opt-dirty-range-text [st : (& opt_range.OptRangeState)]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    (opt-dirty-row! out "caps" st.trail-cap st.rel-cap)
    (for [i (iterator.range 0 st.trail-len)]
      (let
        [entry (& (array-ref st.trail i))]
        [old (opt_range.opt-range-trail-value entry)]
        (opt-dirty-row!
          out
          "trail"
          entry.var
          old.kind
          old.lo
          old.hi
          (cast old.kz : i64)
          (cast old.ko : i64))))
    (for [i (iterator.range 0 st.rel-len)]
      (let
        [fact (& (array-ref st.rels i))]
        (opt-dirty-row! out "rel" fact.kind fact.lhs fact.rhs fact.offset)))
    (for [var (iterator.range 0 st.frame)]
      (let
        [val (opt_range.opt-range-var-get st var)]
        (opt-dirty-row!
          out
          "val"
          val.kind
          val.lo
          val.hi
          (cast val.kz : i64)
          (cast val.ko : i64))))
    (text_buf.render out)))

(define (opt-dirty-range-tables-run [case : i64]) : String
  (let
    [frame : i64
      (if (= case 0)
        9
        3)]
    [steps : i64 (cond [(= case 0) 150] [(= case 1) 4] [else 0])]
    [st : opt_range.OptRangeState (opt-dirty-range-state frame)]
    [out : text_buf.TextBuf (text_buf.empty)]
    ;; A pair that names var `frame` is out of range and records nothing; the
    ;; same few vars are narrowed again and again.
    (for [i (iterator.range 0 steps)]
      (opt_range.opt-range-rel-push!
        (&mut st)
        (% i 3)
        (% i frame)
        (% (* i 7) (+ frame 1))
        i)
      (opt_range.opt-range-var-set!
        (&mut st)
        (% (* i 2) frame)
        (& (opt_range.opt-range-interval (- 0 i) (* i 7)))))
    (text_buf.append! out (opt-dirty-range-text (& st)))
    ;; Leave the inner scope, record again over the abandoned cells, then leave
    ;; every scope.
    (opt_range.opt-range-trail-rollback! (&mut st) (/ st.trail-len 2))
    (set! st.rel-len (/ st.rel-len 2))
    (text_buf.append! out (opt-dirty-range-text (& st)))
    (for [i (iterator.range 0 (/ steps 4))]
      (opt_range.opt-range-rel-push! (&mut st) 1 0 (% i frame) i)
      (opt_range.opt-range-var-set!
        (&mut st)
        (% i frame)
        (& (opt_range.opt-range-const i))))
    (text_buf.append! out (opt-dirty-range-text (& st)))
    (opt_range.opt-range-trail-rollback! (&mut st) 0)
    (text_buf.append! out (opt-dirty-range-text (& st)))
    (text_buf.render out)))

(test
  opt-range-trail-and-relations-dirty-growth-and-reuse
  (let
    [text : String (opt-dirty-check! opt-dirty-range-tables-run 0 1)]
    (test.assert-true
      (string.contains text "caps 256 256\n")
      "the trail and the relations grow at least three times")
    (test.assert-true
      (string.contains text "caps 64 32\n")
      "the small function stays in the first capacity")
    ;; The small function's second pair is the out-of-range one.
    (test.assert-true
      (string.contains text "rel 0 0 0 0\nrel 2 2 2 2\n")
      "a refused relation leaves no entry"))
  (opt-dirty-check! opt-dirty-range-tables-run 0 2)
  unit)

;; A chain of `depth` guards, each under the last: every one loads a var and
;; bounds it by %1. The end repeats the first guard.
(define (opt-dirty-range-source [depth : i64]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    (text_buf.append! out "entry:\njump g2\n")
    (for [i (iterator.range 0 depth)]
      (let
        [var : String (string.int->string (+ (* i 2) 2))]
        [less : String (string.int->string (+ (* i 2) 3))]
        (text_buf.append!
          out
          (str_cat.str-cat
            "g"
            (& var)
            ":\n%"
            (& var)
            " = load %0 : i64\n%"
            (& less)
            " = lt %"
            (& var)
            ", %1 : i64\nbranch %"
            (& less)
            ", g"
            (string.int->string (+ (* i 2) 4))
            ", out\n"))))
    (text_buf.append!
      out
      (str_cat.str-cat
        "g"
        (string.int->string (+ (* depth 2) 2))
        (if (= depth 0)
          ":\njump out\n"
          ":\n%400 = lt %2, %1 : i64\nbranch %400, in, out\nin:\nreturn %2\n")
        "out:\nreturn %1"))
    (text_buf.render out)))

;; The pass takes its scratch arena as an argument and rewinds it before it
;; returns, so the span is that scratch and every other allocation goes to an
;; arena of its own. The rewind poisons what the pass used, always a prefix of
;; the span: an untouched middle shows that it used less than half.
(define (opt-dirty-range-pass-run [depth : i64]) : String
  (let
    [scratch : i64 (arena.tl_arena_current)]
    [from : u64 (dirty.test-dirty-arena-alloc-address 8)]
    [other : i64 (arena.tl_arena_make)]
    [frame : i64 401]
    (opt-dirty-enter! other)
    (let
      [blocks : ir.CompilerIrBlockList
        (irt.blocks (opt-dirty-range-source depth))]
      [before : String (opt-dirty-blocks-text (& blocks))]
      [params : ir.CompilerIrParamSeq (irt.params "cell=%0:u64, n=%1:i64")]
      [context : opt.OptCfgContext
        (opt.opt-cfg-context-build-borrowed (& blocks))]
      [_marks : unit (opt.opt-function-addr-taken-install! frame (& blocks))]
      [half : u64 (+ from (cast (/ opt-dirty-span-bytes 2) : u64))]
      [untouched : u8 (dirty.test-dirty-arena-byte half)]
      [text : String
        (match (opt.opt-cvp-range-blocks-with-context-scratch
          (ast.ast-node-pool-reader-type-segment-bases)
          (&mut context)
          (& params)
          frame
          (& (opt.opt-sym-map-empty))
          scratch
          blocks)
          [(Result next next-frame) (opt-dirty-ir-text before next-frame next)])]
      (for [i (iterator.range 0 4096)]
        (dirty.test-dirty-require
          (= (dirty.test-dirty-arena-byte (+ half (cast i : u64))) untouched)
          "the pass uses less than half of the span"))
      (opt-dirty-enter! scratch)
      (let
        [kept : String (string.copy (& text))]
        (unsafe
          ;; lint-allow: raw-arena-op -- this run made the arena.
          (arena.tl_arena_destroy other))
        kept))))

(test
  opt-range-pass-dirty-scratch
  (let
    [text : String (opt-dirty-check! opt-dirty-range-pass-run 100 3)]
    (test.assert-true
      (not (string.contains text "unchanged"))
      "the repeated guard folds at both depths"))
  (opt-dirty-check! opt-dirty-range-pass-run 3 0)
  unit)

;; --- CFG, dominators and a whole optimizer round --------------------------------
(define (opt-dirty-dominators-text [blocks : (& ir.CompilerIrBlockList)]) : String
  (let
    [doms : opt.OptDomInfo
      (opt.opt-cfg-dominators-with
        (opt.opt-cfg-index-build blocks)
        (opt.opt-cfg-entry-label blocks))]
    [index (& doms.index)]
    [count : i64 (opt.opt-cfg-index-block-count index)]
    [children : opt.OptCfgCsr (opt.opt-dom-children-csr index (& doms.idom))]
    (str_cat.str-cat
      (opt-dirty-row32 "rpo" (& index.rpo) index.reach-count)
      (opt-dirty-row32 "number" (& index.rpo-num) count)
      (opt-dirty-csr-text "succs" (& index.succs) count)
      (opt-dirty-csr-text "preds" (& index.preds) count)
      (opt-dirty-csr-text "children" (& children) count)
      (opt-dirty-row32 "idom" (& doms.idom) count)
      (opt-dirty-row32 "tin" (& doms.tin) count)
      (opt-dirty-row32 "tout" (& doms.tout) count))))

(define (opt-dirty-csr-text
  [name : (& str)]
  [rows : (& opt.OptCfgCsr)]
  [count : i64]) : String
  (str_cat.str-cat
    (opt-dirty-row32 name (& rows.offsets) (+ count 1))
    (opt-dirty-row32
      name
      (& rows.edges)
      (cast (array-ref rows.offsets count) : i64))))

(define (opt-dirty-round-run [case : i64]) : String
  (let
    [func : ir.CompilerIrFunction (opt-dirty-function case)]
    [doms : String
      (opt-dirty-dominators-text (opt.opt-function-blocks (& func)))]
    [before : String (opt-dirty-blocks-text (opt.opt-function-blocks (& func)))]
    [state : opt.OptPassState
      (opt.optimize-function-round-with-summaries
        (ast.ast-node-pool-reader-context-current)
        (opt.opt-pass-state
          (ast.ast-node-pool-reader-type-segment-bases)
          (profile_state.compiler-profile-state-new)
          false
          func
          false)
        (& (opt.opt-program-summaries-empty))
        (& (ir.compiler-ir-representation-index-empty)))]
    (str_cat.str-cat
      doms
      (opt-dirty-ir-text
        before
        (opt.opt-function-frame (& state.func))
        (ir.clone-compiler-ir-block-list
          (opt.opt-function-blocks (& state.func)))))))

(test
  opt-round-dirty-reuse
  (test.assert-true
    (not
      (string.contains (opt-dirty-check! opt-dirty-round-run 0 1) "unchanged"))
    "the round rewrites both functions")
  (opt-dirty-check! opt-dirty-round-run 0 2)
  (opt-dirty-check! opt-dirty-round-run 2 0)
  unit)