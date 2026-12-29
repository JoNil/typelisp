;; compiler_optimize_shared_facts_tests.tl - Freshness and invalidation of
;; optimizer analyses shared across passes (GVN header/source tables and CFG
;; contexts across merge rounds and final sweeps).
(import compiler_ast_types as ast)
(import compiler_ir_text as irt)
(import compiler_ir_types as ir)
(import compiler_optimize as opt)
(import compiler_profile_state as profile_state)
(import stdlib.iterator)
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
;; counts and the header table it hands to `bounds_dom` with fresh builds over
;; the blocks it returned. A stale entry could make `bounds_dom` drop a check,
;; so each header entry must be missing (0 or 2) or the rebuilt one, and every
;; source count must match the fresh build. `kept` vars must keep their header
;; entry; `dropped` vars must have source count 0. -1: `gvn` returned no table.
(define (opt-shared-facts-gvn-stale
  [text : String]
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
                    [(Some held-sources held-headers)
                      (let
                        [fresh-sources : opt.OptValueSources
                          (opt.opt-bounds-dom-sources frame params (& out))]
                        [rebuilt : opt.OptLoadHeaderSet
                          (opt.opt-load-header-set-from-function-with-size
                            tsb
                            params
                            (& out)
                            frame
                            (& opt-shared-facts-representations))]
                        (for [var (iterator.range 0 frame)]
                          (unless
                            (=
                              (opt.opt-gvn-count (& held-sources) var)
                              (opt.opt-gvn-count (& fresh-sources) var))
                            (+= stale 1))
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
                                  (opt.opt-load-header-set-code (& rebuilt) var)))
                              (+= stale 1))))
                        (for [var kept]
                          (test.assert-i64-eq
                            (opt.opt-load-header-set-code
                              (& held-headers)
                              (deref var))
                            (opt.opt-load-header-set-code
                              (& rebuilt)
                              (deref var))
                            "an untouched definition keeps its entry"))
                        (for [var dropped]
                          (test.assert-i64-eq
                            (opt.opt-gvn-count (& held-sources) (deref var))
                            0
                            "a dropped copy's source count is zeroed"))
                        stale)])]))]))]))

(test
  gvn-header-table-drops-rewritten-definitions
  ;; `%5` and `%10` become copies of `%4` and `%8`: a slice word is code 4 and a
  ;; copy of one is not, a loaded array handle is a header, and dead copies are
  ;; dropped so their source counts fall to 0.
  (test.assert-i64-eq
    (opt-shared-facts-gvn-stale
      "function @gvn_headers(s=%0:String, a=%1:(__tl_dyn-array i64), p=%2:ptr, c=%3:bool) -> i64 vars 16 {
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
      (& (array 0 1 4 6 8 11))
      (& (array 5 10)))
    0
    "gvn must not hand bounds_dom a stale source count or header entry"))

(test
  gvn-header-table-keeps-phi-used-copy-source-count-and-drops-header
  ;; `%5` becomes a copy of `%4` that survives because `done`'s phi reads it:
  ;; its header code must still be poisoned (code 2, not code 4) while its
  ;; source count remains 1.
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
      (& (array 0 4))
      (& (array)))
    0
    "a surviving phi-used copy keeps its source count and drops its header code"))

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