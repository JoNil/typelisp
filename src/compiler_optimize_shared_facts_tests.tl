;; compiler_optimize_shared_facts_tests.tl - Freshness and invalidation of
;; optimizer analyses shared across passes (GVN header/source tables and CFG
;; contexts across merge rounds and final sweeps).
(import compiler_ast_types as ast)
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import compiler_optimize as opt)
(import compiler_profile_state as profile_state)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.test)

(define opt-shared-facts-representations : ir.CompilerIrRepresentationIndex
  (ir.compiler-ir-representation-index-empty))

;; Whether `held` describes `blocks` as a context built from them does.
(define (opt-shared-facts-context-fresh?
  [held : (& opt.OptCfgContext)]
  [blocks : (& ir.CompilerIrBlockList)]) : bool
  (let
    [fresh : opt.OptCfgContext (opt.opt-cfg-context-build blocks)]
    [count : i64 (opt.opt-cfg-index-block-count (& fresh.doms.index))]
    (when
      (or
        (!= held.entry-label fresh.entry-label)
        (!= (opt.opt-cfg-index-block-count (& held.doms.index)) count))
      (return false))
    (for [id (iterator.range 0 count)]
      (when
        (or
          (!=
            (opt.opt-cfg-index-label (& held.doms.index) id)
            (opt.opt-cfg-index-label (& fresh.doms.index) id))
          (!=
            (array-ref held.doms.index.preds.offsets (+ id 1))
            (array-ref fresh.doms.index.preds.offsets (+ id 1)))
          (!= (array-ref held.doms.idom id) (array-ref fresh.doms.idom id)))
        (return false)))
    true))

;; Run `gvn` on the last function of `text` and compare both the value-source
;; counts and the optional header table it hands to `bounds_dom` with fresh
;; builds over the blocks it returned. A stale entry could make `bounds_dom`
;; drop a check, so when `expect-headers?` is true the table must be returned
;; with every entry missing (0 or 2) or matching the rebuilt one and `kept`
;; vars preserving theirs; when false, the header table must be `(No)` while
;; `OptValueSources` is still reused and exact. `dropped` vars must have source
;; count 0. -1: `gvn` returned no analysis at all.
(define (opt-shared-facts-gvn-stale
  [text : String]
  [expect-headers? : bool]
  [kept : (& (Slice i64))]
  [dropped : (& (Slice i64))]) : i64
  (match (irt.program text)
    [(Program _ functions _ _)
      (let
        [tsb : i64 (ast.ast-node-pool-reader-type-segment-bases)]
        [cells : opt.OptGlobalCellSummary (opt.opt-global-cell-summary-empty)]
        [stale : i64 0]
        (match (ir.compiler-ir-function-seq-borrow
          functions
          (- functions.len 1))
          [(Function _ params _ frame blocks _ _)
            (let
              [ctx (opt.opt-cfg-context-build-borrowed blocks)]
              (match (opt.opt-dom-load-cse-blocks-with-analysis
                (profile_state.compiler-profile-state-metrics
                  (profile_state.compiler-profile-state-new))
                tsb
                (&mut ctx)
                params
                (& (opt.opt-sym-map-empty))
                (& cells)
                true
                frame
                (ir.clone-compiler-ir-block-list blocks)
                (& opt-shared-facts-representations))
                [(opt.OptDomLoadCseResult.Result out _ changed? analysis)
                  (test.assert-true changed? "gvn must rewrite the fixture")
                  (match analysis
                    [(No) -1]
                    [(Some held-sources maybe-headers)
                      (let
                        [fresh-sources : opt.OptValueSources
                          (opt.opt-bounds-dom-sources frame params (& out))]
                        (for [var (iterator.range 0 frame)]
                          (unless
                            (=
                              (opt.opt-gvn-count (& held-sources) var)
                              (opt.opt-gvn-count (& fresh-sources) var))
                            (+= stale 1)))
                        (for [var dropped]
                          (test.assert-i64-eq
                            (opt.opt-gvn-count (& held-sources) (deref var))
                            0
                            "a dropped copy's source count is zeroed"))
                        (match maybe-headers
                          [(Some held-headers)
                            (test.assert-true
                              expect-headers?
                              "header table must be invalidated when Gep/Word operands change or a copy survives")
                            (let
                              [rebuilt : opt.OptLoadHeaderSet
                                (opt.opt-load-header-set-from-function-with-size
                                  tsb
                                  params
                                  (& out)
                                  frame
                                  (& opt-shared-facts-representations))]
                              (for [var (iterator.range 0 frame)]
                                (let
                                  [code
                                    (opt.opt-load-header-set-code
                                      (& held-headers)
                                      var)]
                                  (unless
                                    (or
                                      (= code 0)
                                      (= code 2)
                                      (=
                                        code
                                        (opt.opt-load-header-set-code
                                          (& rebuilt)
                                          var)))
                                    (+= stale 1))))
                              (for [var kept]
                                (test.assert-i64-eq
                                  (opt.opt-load-header-set-code
                                    (& held-headers)
                                    (deref var))
                                  (opt.opt-load-header-set-code
                                    (& rebuilt)
                                    (deref var))
                                  "an untouched definition keeps its entry")))]
                          [(No)
                            (test.assert-true
                              (not expect-headers?)
                              "header table should be reused when no Gep/Word operand changed and all copies dropped")])
                        stale)])]))]))]))

(test
  gvn-header-table-drops-rewritten-definitions
  ;; `%5` and `%10` become copies of `%4` and `%8` that are both dropped, and
  ;; no surviving `Gep`/`Word` has an operand substituted: `gvn` reuses both
  ;; `OptValueSources` (zeroing `%5` and `%10`) and `OptLoadHeaderSet`
  ;; (poisoning `%5` and `%10` while keeping untouched headers).
  (test.assert-i64-eq
    (opt-shared-facts-gvn-stale
      "function @gvn_headers(s=%0:String, a=%1:(__tl_dyn-array i64), p=%2:ptr, c=%3:bool) -> i64 vars 16 {
       entry:
         %4 = word %0, 1 : i64
         %5 = word %0, 1 : i64
         %6 = gep %1, 0 : i64
         %7 = load %6 : i64
         %8 = load %2 : i64
         branch %3, more, done
       more:
         %9 = gep %1, 0 : i64
         %10 = load %2 : i64
         %11 = add %5, %10 : i64
         return %11
       done:
         return %7
       }"
      true
      (& (array 0 1 4 6))
      (& (array 5 10)))
    0
    "gvn must reuse and update source counts and header entries cleanly"))

(test
  gvn-header-table-invalidates-when-gep-operand-substituted
  ;; `%11 = gep %10, 0` has its base operand substituted via `env` (`%10 -> %8`):
  ;; `gvn` invalidates `OptLoadHeaderSet` (`No`) while still reusing exact
  ;; `OptValueSources` with dropped copies zeroed.
  (test.assert-i64-eq
    (opt-shared-facts-gvn-stale
      "function @gvn_headers_gep(s=%0:String, a=%1:(__tl_dyn-array i64), p=%2:ptr, c=%3:bool) -> i64 vars 16 {
       entry:
         %4 = word %0, 1 : i64
         %5 = word %0, 1 : i64
         %6 = gep %1, 0 : i64
         %7 = load %6 : i64
         %8 = load %2 : (__tl_dyn-array i64)
         branch %3, more, done
       more:
         %9 = gep %1, 0 : i64
         %10 = load %2 : (__tl_dyn-array i64)
         %11 = gep %10, 0 : i64
         %12 = load %11 : i64
         %13 = add %5, %12 : i64
         return %13
       done:
         return %7
       }"
      false
      (& (array))
      (& (array 5 10)))
    0
    "gvn must invalidate headers when a Gep operand is substituted"))

(test
  gvn-header-table-keeps-phi-used-copy-source-count-and-drops-header
  ;; `%5` becomes a copy of `%4` that survives because `done`'s phi reads it:
  ;; the surviving copy invalidates `OptLoadHeaderSet` (`No`) while
  ;; `OptValueSources` is still reused with `%5`'s source count at 1.
  (test.assert-i64-eq
    (opt-shared-facts-gvn-stale
      "function @gvn_headers_phi(s=%0:String, c=%1:bool) -> i64 vars 8 {
       entry:
         %4 = word %0, 1 : i64
         %5 = word %0, 1 : i64
         branch %1, more, done
       more:
         jump done
       done:
         %6 = phi [%4, entry], [%5, more] : i64
         return %6
       }"
      false
      (& (array))
      (& (array)))
    0
    "a surviving phi-used copy keeps its source count and invalidates headers"))

(test
  cfg-merge-rounds-hand-on-the-context-of-their-blocks
  ;; Round one merges `b` into `a`; the simplify behind it folds the branch on
  ;; `true`, so `a` jumps to `c` and round two merges that.
  (let
    [blocks : ir.CompilerIrBlockList
      (irt.blocks
        "entry:
           branch %0, a, no
         a:
           %2 = load %1 : i64
           jump b
         b:
           %3 = mov %2 : i64
           branch true, c, d
         c:
           %4 = lt %3, 37 : i64
           branch %4, yes, no
         d:
           jump no
         yes:
           return 1
         no:
           return 0")]
    [context (opt.opt-cfg-context-build (& blocks))]
    (match (opt.opt-cfg-merge-blocks-with-context-result
      8
      true
      (opt.OptBlockCtxResult.Result blocks context true))
      [(Result merged held valid?)
        (test.assert-true valid? "the merged blocks carry a context")
        (test.assert-i64-eq
          (ir.compiler-ir-block-list-count (& merged))
          4
          "the second round merges what the first one opened")
        (test.assert-true
          (opt-shared-facts-context-fresh? (& held) (& merged))
          "the context describes the blocks of the last round")])))

(test
  join-select-drops-the-held-context
  ;; `join_select` reads the pass state's context and removes both arms, so the
  ;; passes below it must not read the context of the old blocks.
  (match (opt.opt-final-stage-5a
    (&mut (opt.opt-clone-spans-empty))
    (& (opt.opt-program-summaries-empty))
    false
    (opt.opt-pass-ensure-context
      (opt.opt-pass-state
        (ast.ast-node-pool-reader-type-segment-bases)
        (profile_state.compiler-profile-state-new)
        false
        (irt.func
          "function @join_select_context(a=%0:i64, b=%1:i64) -> i64 vars 4 {
           entry:
             %2 = lt %0, %1 : i64
             branch %2, yes, no
           yes:
             jump join
           no:
             jump join
           join:
             %3 = phi [%0, yes], [%1, no] : i64
             return %3
           }")
        false))
    (& opt-shared-facts-representations))
    [(fields func analysis)
      (let
        [blocks (opt.opt-function-blocks (& func))]
        (test.assert-true
          (< (ir.compiler-ir-block-list-count blocks) 4)
          "join_select must remove the arms")
        (match (& analysis)
          [(Cfg held)
            (test.assert-true
              (opt-shared-facts-context-fresh? held blocks)
              "the held context describes the rewritten blocks")]
          [(Empty) unit]))]))

(test
  licm-unswitch-drops-the-held-context-on-change
  ;; When `licm_unswitch` specializes a loop in `opt-final-stage-5a`, the pass
  ;; state must not keep the pre-unswitch CFG context for `opt-final-stage-5b`.
  ;; When it makes no change, the held context stays valid and reusable.
  (let
    [rotated
      (irt.func
        "function @licm_unswitch_rot(outer=%0:bool, inner=%1:bool) -> i64 vars 2 {
         entry:
           branch %0, outer_pre, exit
         outer_pre:
           jump outer
         outer:
           jump inner_entry
         inner_entry:
           branch %1, inner_pre, inner_exit
         inner_pre:
           jump inner
         inner:
           branch %0, inner_body, inner_exit
         inner_body:
           jump inner
         inner_exit:
           jump outer_latch
         outer_latch:
           branch %0, outer, exit
         exit:
           return 0
         }")]
    [before-count
      (ir.compiler-ir-block-list-count (opt.opt-function-blocks (& rotated)))]
    (match (opt.opt-final-stage-5a
      (&mut (opt.opt-clone-spans-empty))
      (& (opt.opt-program-summaries-empty))
      false
      (opt.opt-pass-ensure-context
        (opt.opt-pass-state
          (ast.ast-node-pool-reader-type-segment-bases)
          (profile_state.compiler-profile-state-new)
          false
          rotated
          false))
      (& opt-shared-facts-representations))
      [(fields func analysis)
        (let
          [blocks (opt.opt-function-blocks (& func))]
          (test.assert-true
            (> (ir.compiler-ir-block-list-count blocks) before-count)
            "licm_unswitch must clone the loop")
          (match (& analysis)
            [(Cfg held)
              (test.assert-true
                (opt-shared-facts-context-fresh? held blocks)
                "a surviving context must describe the unswitched blocks")]
            [(Empty) unit]))]))
  (let
    [unrotated
      (irt.func
        "function @licm_unswitch_unrot(outer=%0:bool, inner=%1:bool) -> i64 vars 2 {
         entry:
           jump outer_pre
         outer_pre:
           jump outer
         outer:
           branch %0, inner_entry, exit
         inner_entry:
           branch %1, inner_pre, inner_exit
         inner_pre:
           jump inner
         inner:
           branch %0, inner_body, inner_exit
         inner_body:
           jump inner
         inner_exit:
           jump outer_latch
         outer_latch:
           branch %0, outer, exit
         exit:
           return 0
         }")]
    (match (opt.opt-final-stage-5a
      (&mut (opt.opt-clone-spans-empty))
      (& (opt.opt-program-summaries-empty))
      false
      (opt.opt-pass-ensure-context
        (opt.opt-pass-state
          (ast.ast-node-pool-reader-type-segment-bases)
          (profile_state.compiler-profile-state-new)
          false
          unrotated
          false))
      (& opt-shared-facts-representations))
      [(fields func analysis)
        (let
          [blocks (opt.opt-function-blocks (& func))]
          (match (& analysis)
            [(Cfg held)
              (test.assert-true
                (opt-shared-facts-context-fresh? held blocks)
                "a no-op licm_unswitch keeps its fresh context")]
            [(Empty)
              (test.assert-true
                false
                "a no-op licm_unswitch must retain the held context")]))])))

;; Run `gvn` then `bounds_dom` both with GVN's handed-off analysis and with a
;; fresh `bounds_dom` build. Verify the input IR, assert `gvn` rewrote it,
;; assert both `bounds_dom` runs agree identically, and assert `bounds_check`
;; survives when `keep-check?` is true.
(define (opt-shared-facts-assert-gvn-bounds-dom-matches-fresh
  [text : String]
  [keep-check? : bool]) : unit
  (match (irt.program text)
    [(Program _ functions _ _)
      (let
        [tsb : i64 (ast.ast-node-pool-reader-type-segment-bases)]
        [cells : opt.OptGlobalCellSummary (opt.opt-global-cell-summary-empty)]
        [func
          (ir.compiler-ir-function-seq-borrow functions (- functions.len 1))]
        (test.assert-true
          (opt.opt-verify-ok? (& (opt.opt-verify-function func)))
          "fixture must verify cleanly")
        (match func
          [(Function _ params _ frame blocks _ _)
            (let
              [ctx-fresh (opt.opt-cfg-context-build-borrowed blocks)]
              [ctx-reused (opt.opt-cfg-context-build-borrowed blocks)]
              [cache-fresh (opt.opt-use-cache-new)]
              [cache-reused (opt.opt-use-cache-new)]
              (match (opt.opt-dom-load-cse-blocks-with-analysis
                (profile_state.compiler-profile-state-metrics
                  (profile_state.compiler-profile-state-new))
                tsb
                (&mut ctx-reused)
                params
                (& (opt.opt-sym-map-empty))
                (& cells)
                true
                frame
                (ir.clone-compiler-ir-block-list blocks)
                (& opt-shared-facts-representations))
                [(opt.OptDomLoadCseResult.Result
                  gvn-out
                  gvn-frame
                  changed?
                  analysis)
                  (test.assert-true changed? "gvn must rewrite the fixture")
                  (let
                    [fresh-res : opt.OptMaybeBoundsDomResult
                      (opt.opt-bounds-dom-blocks-with-borrowed-context
                        (&mut (opt.opt-clone-spans-empty))
                        tsb
                        (&mut ctx-fresh)
                        params
                        gvn-frame
                        (& cells)
                        (&
                          (opt.opt-len-eq-use-empty
                            (& opt.opt-load-cse-no-cells)))
                        (&mut cache-fresh)
                        (ir.clone-compiler-ir-block-list (& gvn-out))
                        (& opt-shared-facts-representations))]
                    [reused-res : opt.OptMaybeBoundsDomResult
                      (opt.opt-bounds-dom-blocks-with-borrowed-context-and-analysis
                        (&mut (opt.opt-clone-spans-empty))
                        tsb
                        (&mut ctx-reused)
                        params
                        gvn-frame
                        (& cells)
                        (&
                          (opt.opt-len-eq-use-empty
                            (& opt.opt-load-cse-no-cells)))
                        (&mut cache-reused)
                        analysis
                        (ir.clone-compiler-ir-block-list (& gvn-out))
                        (& opt-shared-facts-representations))]
                    (match fresh-res
                      [(No fb)
                        (match reused-res
                          [(No rb)
                            (test.assert-true
                              (opt.opt-block-list-eq tsb (& rb) (& fb))
                              "reused bounds_dom no-op must match fresh")
                            (when
                              keep-check?
                              (test.assert-true
                                (string.contains
                                  (& (irt.blocks-text rb))
                                  "bounds_check")
                                "reused bounds_dom must keep bounds_check"))]
                          [(Some _ _)
                            (test.assert-true
                              false
                              "reused bounds_dom dropped a check that fresh bounds_dom kept")])]
                      [(Some fb ff)
                        (match reused-res
                          [(Some rb rf)
                            (test.assert-i64-eq
                              rf
                              ff
                              "reused bounds_dom frame must match fresh")
                            (test.assert-true
                              (opt.opt-block-list-eq tsb (& rb) (& fb))
                              "reused bounds_dom blocks must match fresh")
                            (when
                              keep-check?
                              (test.assert-true
                                (string.contains
                                  (& (irt.blocks-text rb))
                                  "bounds_check")
                                "reused bounds_dom must keep bounds_check"))]
                          [(No _)
                            (test.assert-true
                              false
                              "reused bounds_dom missed a rewrite fresh bounds_dom made")])]))]))]))]))

(test
  gvn-headers-stale-gep-from-ptr-store-forward
  ;; `%3` forwards to `%1 : ptr`, rewriting `%4 = gep %1, 0` so `%4` is no
  ;; longer an array header; `bounds_dom` must NOT drop `bounds_check %6, 10`.
  (opt-shared-facts-assert-gvn-bounds-dom-matches-fresh
    "function @repro_ptr(p=%0:ptr, x=%1:ptr) -> i64 vars 10 {
     entry:
       %2 = gep %0, 0 : i64
       store_ptr %2, %1 : (__tl_dyn-array i64)
       %3 = load %2 : (__tl_dyn-array i64)
       %4 = gep %3, 0 : i64
       %5 = gep %4, 1 : i64
       %6 = load %5 : i64
       %7 = lt %6, 10 : i64
       branch %7, ok, exit
     ok:
       bounds_check %6, 10 message \"oob\"
       return %6
     exit:
       return 0
     }"
    true))

(test
  gvn-headers-stale-gep-from-zero-store-forward
  ;; Same store-to-load forwarding with literal `0` instead of a `ptr` param.
  (opt-shared-facts-assert-gvn-bounds-dom-matches-fresh
    "function @repro_zero(p=%0:ptr) -> i64 vars 10 {
     entry:
       %2 = gep %0, 0 : i64
       store_ptr %2, 0 : (__tl_dyn-array i64)
       %3 = load %2 : (__tl_dyn-array i64)
       %4 = gep %3, 0 : i64
       %5 = gep %4, 1 : i64
       %6 = load %5 : i64
       %7 = lt %6, 10 : i64
       branch %7, ok, exit
     ok:
       bounds_check %6, 10 message \"oob\"
       return %6
     exit:
       return 0
     }"
    true))

(test
  gvn-headers-stale-gep-from-select-store-forward
  ;; A `Select`-defined value is not classified as a header in
  ;; `opt-load-header-set-build`; forwarding `%3 -> %10` must invalidate the
  ;; derived `Gep` header entry so `bounds_check %6, 10` is preserved.
  (opt-shared-facts-assert-gvn-bounds-dom-matches-fresh
    "function @repro_select(p=%0:ptr, c=%1:bool, a=%8:(__tl_dyn-array i64), b=%9:(__tl_dyn-array i64)) -> i64 vars 12 {
     entry:
       %10 = select %1, %8, %9 lanes 0 : (__tl_dyn-array i64)
       %2 = gep %0, 0 : i64
       store_ptr %2, %10 : (__tl_dyn-array i64)
       %3 = load %2 : (__tl_dyn-array i64)
       %4 = gep %3, 0 : i64
       %5 = gep %4, 1 : i64
       %6 = load %5 : i64
       %7 = lt %6, 10 : i64
       branch %7, ok, exit
     ok:
       bounds_check %6, 10 message \"oob\"
       return %6
     exit:
       return 0
     }"
    true))

(test
  gvn-headers-stale-multihop-gep-and-word
  ;; Multi-hop `Gep` chain (`%4 -> %8 -> %5`) and a `Word` whose operand is
  ;; substituted via `env` must both invalidate reused header facts.
  (opt-shared-facts-assert-gvn-bounds-dom-matches-fresh
    "function @repro_multihop(p=%0:ptr, x=%1:ptr) -> i64 vars 12 {
     entry:
       %2 = gep %0, 0 : i64
       store_ptr %2, %1 : (__tl_dyn-array i64)
       %3 = load %2 : (__tl_dyn-array i64)
       %4 = gep %3, 0 : i64
       %8 = gep %4, 0 : i64
       %5 = gep %8, 1 : i64
       %6 = load %5 : i64
       %7 = lt %6, 10 : i64
       branch %7, ok, exit
     ok:
       bounds_check %6, 10 message \"oob\"
       return %6
     exit:
       return 0
     }"
    true)
  (test.assert-i64-eq
    (opt-shared-facts-gvn-stale
      "function @repro_word(p=%0:ptr) -> i64 vars 10 {
       entry:
         %2 = gep %0, 0 : i64
         %8 = load %2 : String
         %3 = load %2 : String
         %4 = word %3, 1 : i64
         %5 = lt %4, 10 : i64
         branch %5, ok, exit
       ok:
         bounds_check %4, 10 message \"oob\"
         return %4
       exit:
         return 0
       }"
      false
      (& (array))
      (& (array 3)))
    0
    "gvn must invalidate headers when a Word operand is substituted"))

(test
  cfg-merge-blocks-try-zero-and-negative-fuel
  ;; `opt-cfg-merge-blocks-try` must respect `fuel <= 0` and return `(No)`.
  (let
    [blocks : ir.CompilerIrBlockList
      (irt.blocks
        "entry:
           branch %0, a, no
         a:
           %2 = load %1 : i64
           jump b
         b:
           %3 = mov %2 : i64
           branch true, c, d
         c:
           %4 = lt %3, 37 : i64
           branch %4, yes, no
         d:
           jump no
         yes:
           return 1
         no:
           return 0")]
    (test.assert-true
      (match (opt.opt-cfg-merge-blocks-try (& blocks) 8 true 0)
        [(No) true]
        [(Some _) false])
      "fuel 0 must not merge any blocks")
    (test.assert-true
      (match (opt.opt-cfg-merge-blocks-try (& blocks) 8 true -1)
        [(No) true]
        [(Some _) false])
      "negative fuel must not merge any blocks")
    (test.assert-true
      (match (opt.opt-cfg-merge-blocks-try (& blocks) 8 true 1)
        [(Some _) true]
        [(No) false])
      "fuel 1 merges the candidate run")))

;; An access of unknown width can reach any byte: no range is disjoint from it.
(test
  byte-ranges-of-unknown-width-overlap
  (test.assert-true
    (opt.opt-load-ranges-disjoint? 0 8 8 8)
    "touching ranges are disjoint")
  (test.assert-true (opt.opt-load-ranges-disjoint? 8 4 0 8) "in either order")
  (test.assert-true
    (not (opt.opt-load-ranges-disjoint? 0 8 7 1))
    "one shared byte is an overlap")
  (test.assert-true
    (not (opt.opt-load-ranges-disjoint? 0 0 8 8))
    "the first width is unknown")
  (test.assert-true
    (not (opt.opt-load-ranges-disjoint? 0 8 8 0))
    "the second width is unknown"))