;; compiler_typecheck_dirty_storage_tests.tl - Reused typechecker storage never
;; exposes a stale fact or binding: body type facts, checked expression facts,
;; selected type representatives, the macro alias cache, and whole checks after
;; a failed one over the same node ids.
;;
;; Every store is also filled on initialized storage (a zero pattern, a fresh
;; job or a zero-filled model), and both must agree. Reads stay inside a count
;; or follow a presence check.
(import stdlib.iterator)
(import stdlib.io)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.text_buf)
(import stdlib.vector)
(import (vector.vector String) as svec)
(import stdlib.test)
(import compiler_ast_types as ast)
(import compiler_builtin_ids as cbi)
(import compiler_dirty_arena_test_support as dirty_support)
(import compiler_check_core as check_core)
(import compiler_diagnostic as cdiag)
(import compiler_intern as ci)
(import compiler_load as cload)
(import compiler_ownership_core as ownership)
(import compiler_ownership_normalize as ownership_normalize)
(import compiler_parse_core as parser)
(import compiler_symbols as csym)
(import compiler_typecheck_api as tc_api)
(import compiler_typecheck_core as tc_core)
(import compiler_typed_occurrence as typed)
(import compiler_typed_occurrence_tests as typed_tests)

(define (dirty-pattern [index : i64]) : u8
  (if (= index 0)
    (cast 0xA5 : u8)
    (cast 0x01 : u8)))

;; --- Body type facts ---------------------------------------------------------
;; Records `count` facts at `first`, `first + stride`, ... and models them in a
;; zero-filled array: 0 is a hole, `tag + slot` the recorded type.
(define (dirty-body-facts-record!
  [state : tc_core.TcBodyState]
  [first : i64]
  [stride : i64]
  [count : i64]
  [tag : i64]
  [limit : i64]) : (__tl_dyn-array i64)
  (let
    [model : (__tl_dyn-array i64) (__tl_make-array i64 limit)]
    (for [slot (iterator.range 0 count)]
      (let
        [id : i64
          (dirty_support.test-checked-slot-index
            (+ first (* slot stride))
            limit)]
        (dirty_support.test-dirty-require
          (>= id 0)
          "a recorded id is in the source range")
        (tc_core.tc-body-type-fact-record! state id (Var (+ tag slot)))
        ;; The first observation of an expression wins.
        (tc_core.tc-body-type-fact-record! state id (Bool))
        (set! (array-ref model id) (+ tag slot))))
    model))

(define (dirty-body-facts-check!
  [state : tc_core.TcBodyState]
  [model : (& model (__tl_dyn-array i64))]) : unit
  (let
    [limit : i64 (array-length model)]
    (tc_core.tc-body-type-facts-start-consuming! state)
    (for [id (iterator.range -2 (+ limit 2))]
      (let
        [checked : i64 (dirty_support.test-checked-slot-index id limit)]
        [expected : i64
          (if (>= checked 0)
            (array-ref model checked)
            0)]
        (match (tc_core.tc-body-type-fact-lookup state id)
          [(Hit (Var found))
            (dirty_support.test-dirty-require-i64-eq
              found
              expected
              "a fact is the one recorded")]
          [(Hit _)
            (dirty_support.test-dirty-require
              false
              "a fact has a recorded type")]
          [(Miss)
            (dirty_support.test-dirty-require-i64-eq
              0
              expected
              "only a hole misses")])))))

(define (dirty-body-facts-addresses [state : tc_core.TcBodyState]) : (Tuple
    u64
    u64)
  (let
    [data : (Ptr tc_core.TcBodyStateData) (tc_core.tc-body-state-view state)]
    (unsafe
      (tuple
        (ptr->int (__tl_array-data (deref data).type-fact-types))
        (ptr->int (__tl_array-data (deref data).type-fact-expr-ids))))))

(test
  tc-body-type-facts-dirty-growth-and-reuse
  (for [index (iterator.range 0 2)]
    (let
      [limit : i64 8192]
      [job : tc_core.TcJobState (tc_core.tc-job-state-new)]
      [state : tc_core.TcBodyState
        (tc_core.tc-body-state-new-with-job-state-and-source-names
          job
          (ci.intern-source-name-session-capture-active-handle))]
      [data : (MutPtr tc_core.TcBodyStateData)
        (tc_core.tc-body-state-ptr state)]
      [span : dirty_support.TestDirtyArenaSpan
        (dirty_support.test-dirty-arena-span 131072 (dirty-pattern index))]
      (tc_core.tc-body-type-fact-storage-start! state limit)
      (tc_core.tc-body-type-facts-start-recording! state)
      (let
        [owned : i64
          (unsafe
            (deref data).type-fact-storage-arena)]
        ;; The value lanes outgrow their first capacity into the dirty span.
        [_dirty : unit
          (unsafe
            (set! (deref data).type-fact-storage-arena span.arena))]
        [first : (__tl_dyn-array i64)
          (dirty-body-facts-record! state 1 5 1500 100000 limit)]
        [lanes : (Tuple u64 u64) (dirty-body-facts-addresses state)]
        (dirty_support.test-dirty-require
          (and
            (dirty_support.test-dirty-arena-contains?
              (& span)
              (tuple-ref lanes 0)
              (* 2048 24))
            (dirty_support.test-dirty-arena-contains?
              (& span)
              (tuple-ref lanes 1)
              (* 2048 8)))
          "both grown lanes lie in the dirty span")
        (dirty_support.test-dirty-require
          (and
            (dirty_support.test-dirty-arena-range-matches?
              (& span)
              (+ (tuple-ref lanes 0) (cast (* 1500 24) : u64))
              (* 548 24))
            (dirty_support.test-dirty-arena-range-matches?
              (& span)
              (+ (tuple-ref lanes 1) (cast (* 1500 8) : u64))
              (* 548 8)))
          "lane cells past the count hold the dirty pattern")
        (dirty-body-facts-check! state (& first))
        ;; A cleared table reuses both lanes for overlapping and new ids.
        (tc_core.tc-body-type-facts-clear! state)
        (dirty-body-facts-check!
          state
          (& (dirty-body-facts-record! state 0 1 0 0 limit)))
        (for [round (iterator.range 0 2)]
          (tc_core.tc-body-type-facts-start-recording! state)
          (let
            [reused : (__tl_dyn-array i64)
              (dirty-body-facts-record!
                state
                (+ round 3)
                (+ round 3)
                (- 1400 (* round 500))
                (+ 200000 (* round 100000))
                limit)]
            [again : (Tuple u64 u64) (dirty-body-facts-addresses state)]
            (dirty_support.test-dirty-require
              (and
                (= (tuple-ref again 0) (tuple-ref lanes 0))
                (= (tuple-ref again 1) (tuple-ref lanes 1)))
              "a restarted recording reuses the dirty lanes")
            (dirty-body-facts-check! state (& reused))))
        (unsafe
          (set! (deref data).type-fact-storage-arena owned))
        (tc_core.tc-body-type-fact-storage-release! state)
        (dirty_support.test-dirty-arena-release (& span))))))

;; --- Checked expression facts ------------------------------------------------
(define (dirty-test-context
  [pools : ast.AstNodePoolContext]
  [job : tc_core.TcJobState]) : tc_core.TcContext
  (tc_core.tc-context-new-with-source-names-and-job-state
    (ast.ast-program (ast.ast-decl-list-new))
    (csym.compiler-symbols-empty)
    (csym.compiler-registries-empty)
    ""
    cbi.compiler-builtin-id-fix-empty
    pools
    (ci.intern-source-name-session-capture-active-handle)
    job))

;; Pads the expression pool so that ids below `len` exist.
(define (dirty-expr-pool-fill! [pools : ast.AstNodePoolContext] [len : i64]) : unit
  (for [_id (iterator.range (ast.ast-node-pool-context-expr-len pools) len)]
    (let
      [_pushed : i64 (ast.ast-node-pool-context-expr-push pools (Var 1))]
      unit)))

(define (dirty-expr-facts-data [job : tc_core.TcJobState]) : (MutPtr
    tc_core.TcCheckedLetBindingFactStateData)
  (tc_core.tc-checked-let-binding-fact-state-ptr
    (tc_core.tc-job-state-checked-let-binding-facts job)))

;; Stores one fact for every third id in `from..to`: an inline scalar, or a
;; type of its own in the overflow lane. Every ninth id is observed twice with
;; different types, which poisons it.
(define (dirty-expr-facts-store!
  [ctx : tc_core.TcContext]
  [from : i64]
  [to : i64]
  [tag : i64]) : unit
  (for [id (iterator.range from to)]
    (when
      (= (% id 3) (% tag 3))
      (let
        [ty : ast.AstType (ast.AstType.Array 0 (+ tag id))]
        [bool-ty : ast.AstType (ast.AstType.Bool)]
        (if (= (% id 5) 0)
          (tc_core.tc-checked-expr-type-fact-store!
            ctx
            id
            false
            (& bool-ty)
            (tc_core.tc-checked-expr-type-fact-inline-code (& bool-ty))
            true)
          (tc_core.tc-checked-expr-type-fact-store!
            ctx
            id
            (= (% id 7) 0)
            (& ty)
            -1
            true))
        (when
          (= (% id 9) 0)
          (tc_core.tc-checked-expr-type-fact-store!
            ctx
            id
            false
            (& (ast.AstType.Var tag))
            -1
            true))))))

;; One recording of two overlapping id ranges, whose second range is past the
;; first slot table. `storage` receives every growth after the first table; 0
;; keeps the job's own fresh arena.
(define (dirty-expr-facts-fill!
  [job : tc_core.TcJobState]
  [pools : ast.AstNodePoolContext]
  [storage : i64]
  [tag : i64]) : i64
  (let
    [facts : tc_core.TcCheckedLetBindingFactState
      (tc_core.tc-job-state-checked-let-binding-facts job)]
    [ctx : tc_core.TcContext (dirty-test-context pools job)]
    [data : (MutPtr tc_core.TcCheckedLetBindingFactStateData)
      (dirty-expr-facts-data job)]
    (tc_core.tc-checked-let-binding-facts-begin! facts false)
    (tc_core.tc-checked-let-binding-facts-set-current-declaration! facts 7)
    (dirty-expr-pool-fill! pools 1024)
    ;; The first store sizes the slot table in the job's own arena.
    (let
      [first : ast.AstType (ast.AstType.Bool)]
      (tc_core.tc-checked-expr-type-fact-store!
        ctx
        1
        false
        (& first)
        (tc_core.tc-checked-expr-type-fact-inline-code (& first))
        true))
    (let
      [owned : i64
        (unsafe
          (deref data).expr-type-fact-arena)]
      (when
        (!= storage 0)
        (unsafe
          (set! (deref data).expr-type-fact-arena storage)))
      (dirty-expr-facts-store! ctx 2 1000 tag)
      (dirty-expr-pool-fill! pools 3000)
      (dirty-expr-facts-store! ctx 900 3000 tag)
      owned)))

(define (dirty-expr-facts-finish! [job : tc_core.TcJobState] [owned : i64]) : unit
  (unsafe
    (set! (deref (dirty-expr-facts-data job)).expr-type-fact-arena owned))
  (tc_core.tc-checked-let-binding-facts-finish!
    (tc_core.tc-job-state-checked-let-binding-facts job)))

(define (dirty-expr-facts-check!
  [actual-job : tc_core.TcJobState]
  [expected-job : tc_core.TcJobState]) : unit
  (let
    [actual : tc_core.TcCheckedLetBindingFactStateData
      (tc_core.tc-checked-let-binding-fact-state-data
        (tc_core.tc-job-state-checked-let-binding-facts actual-job))]
    [expected : tc_core.TcCheckedLetBindingFactStateData
      (tc_core.tc-checked-let-binding-fact-state-data
        (tc_core.tc-job-state-checked-let-binding-facts expected-job))]
    [limit : i64 actual.expr-type-expr-limit]
    [holes : i64 0]
    (dirty_support.test-dirty-require-i64-eq
      limit
      expected.expr-type-expr-limit
      "one slot limit")
    (dirty_support.test-dirty-require
      (<= limit (array-length actual.expr-type-slots))
      "the slot limit lies in the table")
    (for [id (iterator.range 0 limit)]
      (let
        [slot : i64 (array-ref actual.expr-type-slots id)]
        (when (= slot 0) (+= holes 1))
        (dirty_support.test-dirty-require-i64-eq
          slot
          (array-ref expected.expr-type-slots id)
          "a slot is the reference's, and a hole stays empty")))
    (dirty_support.test-dirty-require (> holes 1000) "the slot table is sparse")
    (dirty_support.test-dirty-require-i64-eq
      actual.expr-type-overflow-len
      expected.expr-type-overflow-len
      "one overflow length")
    (dirty_support.test-dirty-require
      (and
        (> actual.expr-type-overflow-len 768)
        (<=
          actual.expr-type-overflow-len
          (array-length actual.expr-type-overflow)))
      "the overflow lane grew twice and its count lies in it")
    (for [row (iterator.range 0 actual.expr-type-overflow-len)]
      (dirty_support.test-dirty-require
        (ast.ty-node-shallow-ref-eq?
          (& (array-ref actual.expr-type-overflow row))
          (& (array-ref expected.expr-type-overflow row)))
        "an overflow row is the reference's"))))

(test
  tc-checked-expr-type-facts-dirty-growth-and-reuse
  (for [index (iterator.range 0 2)]
    (let
      [actual-job : tc_core.TcJobState (tc_core.tc-job-state-new)]
      ;; Two generations of one job, each over a dirty span; the second must
      ;; not see a slot of the first.
      (for [generation (iterator.range 0 2)]
        (let
          [tag : i64 (+ 100000 (* generation 100001))]
          [expected-job : tc_core.TcJobState (tc_core.tc-job-state-new)]
          [expected-owned : i64
            (dirty-expr-facts-fill!
              expected-job
              (ast.ast-node-pool-context-new-with-capacities 1 1)
              0
              tag)]
          [actual-pools : ast.AstNodePoolContext
            (ast.ast-node-pool-context-new-with-capacities 1 1)]
          [span : dirty_support.TestDirtyArenaSpan
            (dirty_support.test-dirty-arena-span 262144 (dirty-pattern index))]
          [owned : i64
            (dirty-expr-facts-fill! actual-job actual-pools span.arena tag)]
          [data : (MutPtr tc_core.TcCheckedLetBindingFactStateData)
            (dirty-expr-facts-data actual-job)]
          (unsafe
            (let
              [used : i64 (deref data).expr-type-overflow-len]
              [capacity : i64 (array-length (deref data).expr-type-overflow)]
              [lane : u64
                (ptr->int (__tl_array-data (deref data).expr-type-overflow))]
              (dirty_support.test-dirty-require
                (and
                  (dirty_support.test-dirty-arena-contains?
                    (& span)
                    (ptr->int (__tl_array-data (deref data).expr-type-slots))
                    (* (array-length (deref data).expr-type-slots) 8))
                  (dirty_support.test-dirty-arena-contains?
                    (& span)
                    lane
                    (* capacity 24)))
                "the grown slot table and overflow lane lie in the dirty span")
              (dirty_support.test-dirty-require
                (dirty_support.test-dirty-arena-range-matches?
                  (& span)
                  (+ lane (cast (* used 24) : u64))
                  (* (- capacity used) 24))
                "overflow cells past the count hold the dirty pattern")))
          (dirty-expr-facts-check! actual-job expected-job)
          (dirty-expr-facts-finish! actual-job owned)
          (dirty-expr-facts-finish! expected-job expected-owned)
          (dirty_support.test-dirty-arena-release (& span)))))))

;; --- Selected type representatives -------------------------------------------
(define (dirty-selected-type [index : i64] [i64-id : i64] [name : i64]) : ast.AstType
  (match (% index 6)
    [0 (ast.AstType.Array i64-id (+ index 1))]
    [1
      (ast.AstType.Ref
        name
        (ast.ty-node-push (& (ast.AstType.Array i64-id (+ index 1000)))))]
    [2
      (ast.AstType.Ptr (ast.ty-node-push (& (ast.AstType.Array i64-id index))))]
    [3 (ast.AstType.Array i64-id (- index 2))]
    [4
      (ast.AstType.Box
        (ast.ty-node-push (& (ast.AstType.Array i64-id (+ index 2000)))))]
    [_
      (if (= (% index 4) 1)
        (ast.AstType.Bool)
        (ast.AstType.Array (ast.ty-node-push (& (ast.AstType.F64))) index))]))

;; Classifies the first `count` types on the current arena.
(define (dirty-selected-classify [job : tc_core.TcJobState] [count : i64]) : tc_core.TcSelectedTypeTable
  (let
    [ctx : tc_core.TcContext
      (dirty-test-context (ast.ast-node-pool-context-capture-active) job)]
    [intern-state : ci.InternCompatState
      (ci.intern-compat-state-capture-active)]
    [body : ownership.OwnershipBodyId
      (ownership.OwnershipBodyId
        (cast 1 : u64)
        (cast 4294967303 : u64)
        (cast 4294967311 : u64))]
    [lease : (typed.TypedBodyLease intern-state)
      (typed.typed-body-lease
        body
        (tc_core.tc-context-pools ctx)
        (& intern-state)
        body
        0
        (typed_tests.typed-resolution-unavailable (& intern-state)))]
    [store : typed.TypedStore
      (match (typed.typed-store-new-growing
        (& lease)
        (typed.TypedLimits 4096 4096 64 100000000))
        [(Ok store) store]
        [(Err _) (io.panic "dirty selected: store")])]
    [i64-id : i64 (ast.ty-node-push (& (ast.AstType.I64)))]
    [name : i64 (ci.intern "dirty-selected-lifetime")]
    [table : tc_core.TcSelectedTypeTable
      (tc_core.tc-selected-type-table-new (__tl_make-array i64 0))]
    [binding : tc_core.TcTypeWalkBinding (tc_core.tc-type-walk-bind! job)]
    ;; Two passes: the second extends the classes and lanes of the first.
    (for [pass (iterator.range 1 3)]
      (for [index (iterator.range 0 (/ (* count pass) 2))]
        (match (typed.typed-type-add!
          (&mut store)
          (& lease)
          (dirty-selected-type index i64-id name))
          [(Ok _) unit]
          [(Err _) (io.panic "dirty selected: type")]))
      (tc_core.tc-selected-classify!
        ctx
        (&mut store)
        (& lease)
        (&mut table)
        false))
    (tc_core.tc-type-walk-table-release! job)
    (tc_core.tc-type-walk-restore! binding)
    (typed.typed-store-retire! (&mut store))
    table))

(define (dirty-class-eq?
  [a : (& a ownership_normalize.OwnershipNormalizeTypeClass)]
  [b : (& b ownership_normalize.OwnershipNormalizeTypeClass)]) : bool
  (and
    (= a.key b.key)
    (= a.copy? b.copy?)
    (= a.reference b.reference)
    (= a.referent b.referent)
    (= a.cleanup? b.cleanup?)))

(define (dirty-selected-check!
  [actual : (& actual tc_core.TcSelectedTypeTable)]
  [expected : (& expected tc_core.TcSelectedTypeTable)]) : unit
  (let
    [count : i64 actual.representative-count]
    (dirty_support.test-dirty-require-i64-eq
      count
      expected.representative-count
      "one representative count")
    (dirty_support.test-dirty-require
      (and
        (> count 120)
        (<= count (array-length actual.representatives))
        (<= count (array-length actual.representative-classes))
        (<= count (array-length actual.representative-indices))
        (<= count (array-length actual.representative-next))
        (<= count (array-length actual.representative-hashes)))
      "the lanes grew and hold every representative")
    (dirty_support.test-dirty-require-i64-eq
      (array-length actual.classes)
      (array-length expected.classes)
      "one class per typed record")
    (for [index (iterator.range 0 (array-length actual.classes))]
      (dirty_support.test-dirty-require
        (dirty-class-eq?
          (& (array-ref actual.classes index))
          (& (array-ref expected.classes index)))
        "a record's class is the reference's"))
    (for [rep (iterator.range 0 count)]
      (let
        [next : i64 (array-ref actual.representative-next rep)]
        [record : i64 (array-ref actual.representative-indices rep)]
        (dirty_support.test-dirty-require
          (and
            (ast.ty-node-shallow-ref-eq?
              (& (array-ref actual.representatives rep))
              (& (array-ref expected.representatives rep)))
            (dirty-class-eq?
              (& (array-ref actual.representative-classes rep))
              (& (array-ref expected.representative-classes rep)))
            (= record (array-ref expected.representative-indices rep))
            (>= record 0)
            (< record (array-length actual.classes))
            (= next (array-ref expected.representative-next rep))
            ;; Chains ascend inside the filled prefix.
            (or (= next 0) (and (> next (+ rep 1)) (<= next count)))
            (=
              (array-ref actual.representative-hashes rep)
              (array-ref expected.representative-hashes rep)))
          "a representative is the reference's")))
    (dirty_support.test-dirty-require-i64-eq
      (array-length actual.bucket-heads)
      (array-length expected.bucket-heads)
      "one bucket count")
    (for [bucket (iterator.range 0 (array-length actual.bucket-heads))]
      (dirty_support.test-dirty-require
        (and
          (=
            (array-ref actual.bucket-heads bucket)
            (array-ref expected.bucket-heads bucket))
          (=
            (array-ref actual.bucket-tails bucket)
            (array-ref expected.bucket-tails bucket)))
        "a bucket is the reference's"))))

(test
  tc-selected-representatives-dirty-growth
  (let
    [expected-job : tc_core.TcJobState (tc_core.tc-job-state-new)]
    [actual-job : tc_core.TcJobState (tc_core.tc-job-state-new)]
    [clean : dirty_support.TestDirtyArenaSpan
      (dirty_support.test-dirty-arena-span 1048576 (cast 0 : u8))]
    [expected : tc_core.TcSelectedTypeTable
      (dirty-selected-classify expected-job 300)]
    (for [index (iterator.range 0 2)]
      (let
        [span : dirty_support.TestDirtyArenaSpan
          (dirty_support.test-dirty-arena-span 1048576 (dirty-pattern index))]
        [actual : tc_core.TcSelectedTypeTable
          (dirty-selected-classify actual-job 300)]
        [count : i64 actual.representative-count]
        [spare : i64 (- (array-length actual.representatives) count)]
        [lane : u64
          (unsafe
            (ptr->int (__tl_array-data actual.representatives)))]
        [next : u64
          (unsafe
            (ptr->int (__tl_array-data actual.representative-next)))]
        (dirty_support.test-dirty-require
          (and
            (> spare 0)
            (dirty_support.test-dirty-arena-range-matches?
              (& span)
              (+ lane (cast (* count 24) : u64))
              (* spare 24))
            (dirty_support.test-dirty-arena-range-matches?
              (& span)
              (+ next (cast (* count 8) : u64))
              (* spare 8)))
          "spare lane cells hold the dirty pattern")
        (dirty-selected-check! (& actual) (& expected))
        (dirty_support.test-dirty-arena-release (& span))))
    (dirty_support.test-dirty-arena-release (& clean))))

;; --- Macro alias cache -------------------------------------------------------
(define (dirty-alias-name [prefix : (& str)] [index : i64]) : i64
  (ci.intern (str_cat.str-cat prefix (string.int->string index))))

(define (dirty-alias-import [target : i64] [alias : i64]) : ast.AstDecl
  (let
    [marker : ast.AstDeclList
      (tc_core.macro-module-import-marker-decls
        target
        (Some alias)
        (ast.ast-source-span 1 1 1 2))]
    (ast.ast-decl-list-ref marker 0)))

;; Two modules importing every `stride`-th of 300 aliases. Alias `i` names
;; target `i + shift` in the first module and `i + shift + 1` in the second.
(define (dirty-alias-decls [stride : i64] [shift : i64]) : ast.AstDeclList
  (let
    [decls : ast.AstDeclList (ast.ast-decl-list-new)]
    (for [module (iterator.range 0 2)]
      (ast.ast-decl-list-push
        (&mut decls)
        (Module (dirty-alias-name "dirty-alias-module-" module)))
      (for [index (iterator.range 0 300)]
        (when
          (= (% index stride) 0)
          (ast.ast-decl-list-push
            (&mut decls)
            (dirty-alias-import
              (dirty-alias-name
                "dirty-alias-target-"
                (+ index (+ shift module)))
              (dirty-alias-name "dirty-alias-" index))))))
    decls))

;; A `stride` of 0 expects an empty cache.
(define (dirty-alias-check!
  [state : tc_core.TcMacroState]
  [stride : i64]
  [shift : i64]) : unit
  (for [module (iterator.range 0 2)]
    (for [index (iterator.range 0 300)]
      (dirty_support.test-dirty-require-i64-eq
        (tc_core.macro-alias-cache-get
          state
          (dirty-alias-name "dirty-alias-module-" module)
          (dirty-alias-name "dirty-alias-" index))
        (if (and (> stride 0) (= (% index stride) 0))
          (dirty-alias-name "dirty-alias-target-" (+ index (+ shift module)))
          -2)
        "an alias is bound to its own generation's target or absent"))))

;; Every table slot of both states: the presence word first, then the key and
;; value of an occupied slot only.
(define (dirty-alias-tables-eq?
  [actual : tc_core.TcMacroState]
  [expected : tc_core.TcMacroState]) : bool
  (let
    [a : (__tl_dyn-array i64)
      (unsafe
        (deref (tc_core.tc-macro-import-index-state-ptr actual)).alias-entries)]
    [b : (__tl_dyn-array i64)
      (unsafe
        (deref (tc_core.tc-macro-import-index-state-ptr expected)).alias-entries)]
    (and
      (= (array-length a) (* 16384 3))
      (= (array-length b) (* 16384 3))
      (all? [slot (iterator.range 0 16384)]
        (let
          [base : i64 (* slot 3)]
          (and
            (= (array-ref a base) (array-ref b base))
            (or
              (= (array-ref a base) 0)
              (and
                (= (array-ref a (+ base 1)) (array-ref b (+ base 1)))
                (= (array-ref a (+ base 2)) (array-ref b (+ base 2)))))))))))

(define (dirty-alias-fill!
  [state : tc_core.TcMacroState]
  [decls : (& decls ast.AstDeclList)]
  [tag : i64]) : unit
  (tc_core.macro-alias-cache-ensure! state)
  (tc_core.macro-alias-cache-build! state decls)
  ;; Three keys of the last bucket, 16383, so the second and third wrap.
  (tc_core.macro-alias-cache-put! state 16384 2169 (+ tag 1))
  (tc_core.macro-alias-cache-put! state 16384 18553 (+ tag 2))
  (tc_core.macro-alias-cache-put! state 16384 34937 (+ tag 3))
  (dirty_support.test-dirty-require
    (and
      (= (tc_core.macro-alias-cache-get state 16384 2169) (+ tag 1))
      (= (tc_core.macro-alias-cache-get state 16384 18553) (+ tag 2))
      (= (tc_core.macro-alias-cache-get state 16384 34937) (+ tag 3)))
    "colliding keys wrap past the end of the table"))

(test
  macro-alias-cache-dirty-clear-and-reuse
  (let
    [first : ast.AstDeclList (dirty-alias-decls 1 0)]
    [second : ast.AstDeclList (dirty-alias-decls 3 500)]
    [expected-job : tc_core.TcJobState (tc_core.tc-job-state-new)]
    [expected : tc_core.TcMacroState
      (tc_core.tc-job-state-macro-state expected-job)]
    (dirty-alias-fill! expected (& second) 700000)
    (for [index (iterator.range 0 2)]
      (let
        [span : dirty_support.TestDirtyArenaSpan
          (dirty_support.test-dirty-arena-span 8388608 (dirty-pattern index))]
        ;; The macro state keeps its tables in the arena it is created in.
        [job : tc_core.TcJobState (tc_core.tc-job-state-new)]
        [state : tc_core.TcMacroState (tc_core.tc-job-state-macro-state job)]
        [data : (MutPtr tc_core.TcMacroImportIndexStateData)
          (tc_core.tc-macro-import-index-state-ptr state)]
        (dirty-alias-fill! state (& first) 600000)
        (let
          [entries : u64
            (unsafe
              (ptr->int (__tl_array-data (deref data).alias-entries)))]
          [used : u64
            (unsafe
              (ptr->int (__tl_array-data (deref data).alias-used-slots)))]
          [count : i64 (tc_core.tc-macro-import-index-control state 0)]
          (dirty_support.test-dirty-require-i64-eq
            count
            603
            "every key takes one slot")
          (dirty_support.test-dirty-require
            (and
              (dirty_support.test-dirty-arena-contains?
                (& span)
                entries
                (* (* 16384 3) 8))
              (dirty_support.test-dirty-arena-range-matches?
                (& span)
                (+ used (cast (* count 4) : u64))
                (* (- 8192 count) 4)))
            "the tables lie in the dirty span, unused slot cells still dirty")
          (dirty-alias-check! state 1 0)
          ;; A clear forgets every binding of the first program.
          (tc_core.macro-alias-index-invalidate! state)
          (tc_core.macro-alias-cache-ensure! state)
          (dirty_support.test-dirty-require-i64-eq
            (tc_core.tc-macro-import-index-control state 0)
            0
            "a cleared table is empty")
          (dirty-alias-check! state 0 0)
          (dirty_support.test-dirty-require
            (and
              (= (tc_core.macro-alias-cache-get state 16384 2169) -2)
              (= (tc_core.macro-alias-cache-get state 16384 18553) -2)
              (= (tc_core.macro-alias-cache-get state 16384 34937) -2))
            "colliding keys are cleared")
          ;; The second program binds a third of the aliases to other targets.
          (tc_core.macro-alias-index-invalidate! state)
          (dirty-alias-fill! state (& second) 700000)
          (dirty_support.test-dirty-require
            (and
              (=
                entries
                (unsafe
                  (ptr->int (__tl_array-data (deref data).alias-entries))))
              (=
                used
                (unsafe
                  (ptr->int (__tl_array-data (deref data).alias-used-slots)))))
            "the second program reuses both tables")
          (dirty-alias-check! state 3 500)
          (dirty_support.test-dirty-require
            (dirty-alias-tables-eq? state expected)
            "every slot is the one a fresh cache fills"))
        ;; The production query agrees, for bound and for absent aliases.
        (for [alias (iterator.range 0 300)]
          (dirty_support.test-dirty-require-i64-eq
            (match (tc_core.macro-import-alias-target-cached-id
              state
              (& second)
              (dirty-alias-name "dirty-alias-module-" 1)
              (dirty-alias-name "dirty-alias-" alias))
              [(Some target) target]
              [(No) -1])
            (if (= (% alias 3) 0)
              (dirty-alias-name "dirty-alias-target-" (+ alias 501))
              -1)
            "an alias query never answers from the first program"))
        (dirty_support.test-dirty-arena-release (& span))))))

;; --- A failing check before a valid one --------------------------------------
(define (dirty-check-slot-type
  [data : (& data tc_core.TcCheckedLetBindingFactStateData)]
  [slot : i64]) : String
  (if (= (bit-and slot (tc_core.tc-checked-expr-type-fact-overflow)) 0)
    (tc_core.tc-type-render
      (tc_core.tc-checked-expr-type-fact-result
        (tc_core.tc-selected-no-types)
        slot))
    (let
      [row : i64
        (dirty_support.test-checked-slot-index
          (shr slot 3)
          data.expr-type-overflow-len)]
      (if (< row 0)
        "outside the overflow lane"
        (tc_core.tc-type-render-ref (& (array-ref data.expr-type-overflow row)))))))

(define (dirty-check-facts-text
  [pools : ast.AstNodePoolContext]
  [facts : tc_core.TcCheckedLetBindingFactState]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    [data : tc_core.TcCheckedLetBindingFactStateData
      (tc_core.tc-checked-let-binding-fact-state-data facts)]
    [len : i64 (ast.ast-node-pool-context-expr-len pools)]
    [slots : i64
      (if (< data.expr-type-expr-limit len)
        data.expr-type-expr-limit
        len)]
    (text_buf.append!
      out
      (str_cat.str-cat
        "\nexprs "
        (string.int->string len)
        " types "
        (string.int->string (ast.ast-node-pool-context-type-len pools))))
    (for [index (iterator.range 0 data.len)]
      (let
        [fact : (& data tc_core.TcCheckedLetBindingFact)
          (& (array-ref data.facts index))]
        (text_buf.append!
          out
          (str_cat.str-cat
            "\nlet "
            (string.int->string fact.declaration-ordinal)
            " "
            (string.int->string fact.body-id)
            " "
            (string.int->string fact.binding-ordinal)
            " "
            (string.int->string fact.init-id)
            " "
            (ci.intern-str fact.name-id)
            " "
            (tc_core.tc-type-render-ref (& fact.binding-ty))
            (if fact.inconsistent
              " inconsistent"
              "")))))
    (for [id (iterator.range 0 slots)]
      (let
        [slot : i64 (array-ref data.expr-type-slots id)]
        (when
          (!= slot 0)
          (text_buf.append!
            out
            (str_cat.str-cat
              "\nexpr "
              (string.int->string id)
              " "
              (string.int->string (bit-and slot 7))
              " "
              (if (< slot 0)
                "poisoned"
                (dirty-check-slot-type (& data) slot)))))))
    (text_buf.render out)))

;; Everything one check of `source` observes over `pools` from its floor up:
;; every let-binding fact, every expression fact, the cursors, and the
;; diagnostics.
(define (dirty-check-observe!
  [job : tc_core.TcJobState]
  [pools : ast.AstNodePoolContext]
  [source : (& str)]) : String
  (let
    [facts : tc_core.TcCheckedLetBindingFactState
      (tc_core.tc-job-state-checked-let-binding-facts job)]
    [program : ast.AstProgram
      (match (parser.parse-ast-source-with-cfg-and-pools
        source
        (parser.compiler-cfg-empty)
        pools)
        [(Ok program) program]
        [(Err message) (io.panic message)])]
    [_begin : unit
      (begin
        (tc_core.tc-checked-let-binding-facts-begin! facts false)
        (tc_core.tc-checked-expr-type-fact-recording-begin!))]
    [result : tc_core.ResultCompilerTypecheckChecked
      (tc_api.typecheck-compiler-request-checked
        (tc_api.TypecheckRequest
          (cload.compiler-load-standalone-session-state-new)
          (tc_core.tc-prefix-snapshot-cache-state-new)
          job
          program
          (ast.ast-decl-path-list-new)
          (svec.new)
          "target/"
          (parser.compiler-cfg-empty)
          "dirty-check"
          pools
          (ci.intern-compat-state-capture-active)
          (tc_core.TcSemanticObserver 0)
          false
          true))]
    [out : text_buf.TextBuf (text_buf.empty)]
    [saved : ast.AstPoolSelection (ast.ast-pool-selection-save)]
    (tc_core.tc-checked-expr-type-fact-recording-end!)
    (tc_core.tc-checked-let-binding-facts-freeze! facts)
    ;; Types render through the installed pool.
    (unsafe
      (ast.ast-node-pool-context-install! pools))
    (match (& result)
      [(Ok _ _ _ _) (text_buf.append! out "ok")]
      [(or (Partial diagnostics _ _ _) (Err diagnostics))
        (for [index
          (iterator.range
            0
            (cdiag.compiler-diagnostic-list-count (deref diagnostics)))]
          (let
            [diagnostic : cdiag.CompilerDiagnostic
              (cdiag.compiler-diagnostic-list-get (deref diagnostics) index)]
            (text_buf.append!
              out
              (cdiag.compiler-diagnostic-render (& diagnostic)))))])
    (text_buf.append! out (dirty-check-facts-text pools facts))
    (unsafe
      (ast.ast-pool-selection-restore! saved))
    (tc_core.tc-checked-let-binding-facts-finish! facts)
    (tc_core.compiler-typecheck-reset-file-state-for-job! job)
    (text_buf.render out)))

;; Pools whose first ids belong to an earlier phase, as a session's prelude
;; does; a failed check is rolled back to this floor.
(define (dirty-check-pools) : ast.AstNodePoolContext
  (let
    [pools : ast.AstNodePoolContext
      (ast.ast-node-pool-context-new-with-capacities 1 1)]
    (dirty-expr-pool-fill! pools 40)
    (for [index (iterator.range 0 40)]
      (let
        [_id : i64
          (ast.ast-node-pool-context-type-push
            pools
            (ast.AstType.Var (+ 900000 index)))]
        unit))
    pools))

(define (dirty-check-source [index : i64]) : String
  (match index
    ;; Valid: contextual and inferred facts, owned and borrowed values, and
    ;; comparisons that select their operands in an attempt first.
    [0
      "(defstruct Point (x i64) (y i64))
(defenum Shape (Circle i64) (Rect i64 i64) (Named String))
(define (area [s : Shape]) : i64
  (match s
    [(Circle r) (* 3 (* r r))]
    [(Rect w h) (* w h)]
    [(Named _) 0]))
(define (same [a : String] [b : String]) : bool
  (let [c : bool (= a b)] [d (!= a \"x\")] (if c d false)))
(define (sum [n : i64]) : i64
  (let [p (Point n 2)] [q (& p)] [xs : (Array i64 3) (array 1 2 n)] [t (tuple n 1.5 p.y)]
    [small : u8 7] [total : i64 (cast small : i64)]
    (while (< total 40) (set! total (+ total (array-ref xs 2) 1)))
    (+ total (+ q.x (tuple-ref t 2)))))
(define (main) : i64
  (if (same \"a\" \"b\") (area (Rect 2 3)) (sum 4)))
"]
    ;; Invalid at its last declaration, after the same names were given other
    ;; types over the same node ids.
    [1
      "(defstruct Point (x String) (y bool) (z f64))
(defenum Shape (Circle bool) (Rect Point))
(define (area [s : (& Shape)]) : f64
  (match s
    [(Circle r) (if r 1.0 2.0)]
    [(Rect p) p.z]))
(define (same [a : f64] [b : f64]) : bool
  (let [c (< a b)] [d (tuple a b c)] (tuple-ref d 2)))
(define (sum [n : bool]) : bool
  (let [p (Point \"s\" n 0.5)] [q (& p)] [xs (array n false q.y true)]
    [t (tuple 1 xs)] [i : i32 3] [s2 : Shape (Circle n)] [u (area (& s2))]
    (while (> u 9.0) (set! u (- u 1.0)))
    (= (array-ref xs 0) (< u 1.0))))
(define (extra [n : u16]) : u32
  (let [a (tuple n (cast n : u32))] [b : (Array u32 3) (array (tuple-ref a 1) 1 2)]
    [c (tuple b (cast n : f32) (cast n : u8))] [d (& c)] [e (tuple-ref c 1)]
    (while (> e 1.0) (set! e (- e 1.0)))
    (if (= (tuple-ref c 2) 3) (array-ref b 0) (+ (array-ref b 1) (array-ref b 2)))))
(define (main) : i64
  (let [flag : bool 3] [other (missing flag)] (sum other)))
"]
    ;; Invalid in two declarations, for a comparison of diagnostics.
    [_
      "(defstruct Point (x i64) (y i64))
(define (first [p : Point]) : i64 (let [v p.x] [w : bool v] (+ v w)))
(define (second [n : i64]) : String (let [p (Point n n)] p.z))
(define (main) : i64 (first (Point 1 2)))
"]))

(test
  failed-check-leaves-no-fact-for-the-next-check
  (let
    [_builtins : unit (cbi.compiler-builtin-initialize-for-parse!)]
    [_warm
      : String
      ;; Interns every spelling and compiler name before the ids are compared.
      (dirty-check-observe!
        (tc_core.tc-job-state-new)
        (dirty-check-pools)
        (dirty-check-source 1))]
    (for [pattern (iterator.range 0 2)]
      (for [target (iterator.range 0 2)]
        (let
          [source : String (dirty-check-source (* target 2))]
          [expected-pools : ast.AstNodePoolContext (dirty-check-pools)]
          [expected : String
            (dirty-check-observe!
              (tc_core.tc-job-state-new)
              expected-pools
              source)]
          [job : tc_core.TcJobState (tc_core.tc-job-state-new)]
          [pools : ast.AstNodePoolContext (dirty-check-pools)]
          [bases : i64 (ast.ast-node-pool-context-expr-segment-bases (& pools))]
          [segments : i64 (ast.ast-expr-pool-cursor-segments bases)]
          (dirty_support.test-dirty-require
            (= (string.is-string-prefix-at (& expected) "ok" 0) (= target 0))
            "only the first target is valid")
          ;; The probe runs once or twice before the target.
          (for [_probe (iterator.range 0 (+ pattern 1))]
            (let
              [probe : String
                (dirty-check-observe! job pools (dirty-check-source 1))]
              (dirty_support.test-dirty-require
                (string.contains (& probe) "let binding `flag` type mismatch")
                "the probe fails in its last declaration")
              (dirty_support.test-dirty-require
                (and
                  (>
                    (ast.ast-node-pool-context-expr-len pools)
                    (ast.ast-node-pool-context-expr-len expected-pools))
                  (>
                    (ast.ast-node-pool-context-type-len pools)
                    (ast.ast-node-pool-context-type-len expected-pools)))
                "the probe wrote every id the target reuses")
              (ast.ast-node-pool-context-reset-to! pools 40 40)))
          (test.assert-string-eq
            (dirty-check-observe! job pools source)
            expected
            "facts and diagnostics are those of a check without the probe")
          (dirty_support.test-dirty-require-i64-eq
            (ast.ast-expr-pool-cursor-segments bases)
            segments
            "the target reuses the probe's segments"))))))

;; One check through the production entry, which resets the session's pools:
;; its diagnostics and the type of every inferred binding.
(define (dirty-session-check! [job : tc_core.TcJobState] [source : (& str)]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    [hints : tc_core.TcInlayHintState (tc_core.tc-job-state-inlay-hints job)]
    (tc_core.tc-inlay-hints-enable-for-state! hints)
    (match (check_core.compiler-check-source-with-roots-and-cfg-and-job-state
      "tests/dirty_session.tl"
      (string.copy source)
      (svec.new)
      (check_core.compiler-check-language-cfgs)
      job)
      [(Ok _ _) (text_buf.append! out "ok")]
      [(Err diagnostics _)
        (for [index
          (iterator.range
            0
            (cdiag.compiler-diagnostic-list-count (deref diagnostics)))]
          (let
            [diagnostic : cdiag.CompilerDiagnostic
              (cdiag.compiler-diagnostic-list-get (deref diagnostics) index)]
            (text_buf.append!
              out
              (cdiag.compiler-diagnostic-render (& diagnostic)))))])
    (for [index
      (iterator.range 0 (tc_core.tc-inlay-hints-size-for-state hints))]
      (text_buf.append!
        out
        (str_cat.str-cat
          "\n"
          (string.int->string
            (tc_core.tc-inlay-hint-line-at-for-state hints index))
          ":"
          (string.int->string
            (tc_core.tc-inlay-hint-col-at-for-state hints index))
          " "
          (tc_core.tc-inlay-hint-type-at-for-state hints index))))
    (tc_core.tc-inlay-hints-disable-for-state! hints)
    (tc_core.tc-inlay-hints-reset-for-state! hints)
    (text_buf.render out)))

;; The alias `m` names another module in each program, and both expand prelude
;; macros.
(define (dirty-session-source [valid? : bool]) : String
  (if valid?
    "(import stdlib.iterator)
(import stdlib.string as m)
(define (count [text : (& str)]) : i64
  (let [total 0] [len (m.string-length text)]
    (for [at (iterator.range 0 len)]
      (when (= (m.char-at text at) 'a') (+= total 1)))
    (cast total : i64)))
(define (main) : i64 (let [n (count \"banana\")] [big (> n 2)] (if big n 0)))
"
    "(import stdlib.iterator)
(import stdlib.arena as m)
(define (count [text : bool]) : f64
  (let [total 0.5] [len (m.current)] [other (m.raw-handle len)]
    (for [at (iterator.range 0 other)]
      (unless text (+= total 1.0)))
    total))
(define (main) : i64 (let [n (count true)] [big (m.string-length n)] big))
"))

(test
  failed-session-check-leaves-no-binding-for-the-next-check
  (let
    [valid : String (dirty-session-source true)]
    [invalid : String (dirty-session-source false)]
    [expected : String
      (dirty-session-check! (tc_core.tc-job-state-new) (& valid))]
    [expected-failure : String
      (dirty-session-check! (tc_core.tc-job-state-new) (& invalid))]
    [job : tc_core.TcJobState (tc_core.tc-job-state-new)]
    (dirty_support.test-dirty-require
      (string.is-string-prefix-at (& expected) "ok\n" 0)
      "the valid program checks and infers bindings")
    (dirty_support.test-dirty-require
      (string.contains (& expected-failure) "m.string-length")
      "the probe fails on a name only the other alias target has")
    (for [_round (iterator.range 0 2)]
      (test.assert-string-eq
        (dirty-session-check! job (& invalid))
        expected-failure
        "a repeated probe reports the same diagnostics")
      (test.assert-string-eq
        (dirty-session-check! job (& valid))
        expected
        "bindings and diagnostics are those of a check without the probe"))))