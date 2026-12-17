;; Focused ownership, reset, and growth coverage for session-owned syntax ids.
(import stdlib.iterator)
(import compiler_intern as ci)
(import compiler_intern_state as cis)
(import stdlib.test)
(import compiler_allocation_profile as allocation_profile)
(import stdlib.arena)
(import stdlib.string)
(import compiler_str_cat as str_cat)

(extern (tl_arena_poison_enable) : unit)

;; Layout queries need the struct names unqualified. Lint does not count a use
;; inside `(type ...)`.
;; lint-allow: unused-import
(import compiler_intern_state.InternFreshLocalIdentity)

;; lint-allow: unused-import
(import compiler_intern_state.InternTemplateSourceIdentity)

(define (intern-identity-test-session [state : (& state ci.InternCompatState)]) : cis.InternStructuralSessionHandle
  (cis.intern-structural-session-handle-from-source-names
    (ci.intern-source-name-session-handle-from-state state)))

(define (intern-template-record-source-or
  [session : cis.InternStructuralSessionHandle]
  [raw : i64]
  [fallback : i64]) : i64
  (match (cis.intern-structural-session-template-source-record-for-raw
    session
    raw)
    [(Some record) record.source-name-id]
    [(No) fallback]))

(define (intern-fresh-record-components-match?
  [session : cis.InternStructuralSessionHandle]
  [raw : i64]
  [ordinal : i64]
  [source-name-id : i64]) : bool
  (match (cis.intern-structural-session-fresh-local-record-for-raw session raw)
    [(Some record)
      (and (= record.ordinal ordinal) (= record.source-name-id source-name-id))]
    [(No) false]))

(test
  compiler-intern-template-fresh-record-ownership
  (let
    [left : ci.InternCompatState (ci.intern-compat-state-new)]
    [right : ci.InternCompatState (ci.intern-compat-state-new)]
    [left-source : i64 (ci.intern-compat-state-intern (&mut left) "left-name")]
    [right-source : i64
      (ci.intern-compat-state-intern (&mut right) "right-name")]
    [left-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& left))]
    [right-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& right))]
    [template : cis.InternTemplateSourceIdentity
      (cis.intern-structural-session-template-source-identity
        left-session
        left-source)]
    [template-again : cis.InternTemplateSourceIdentity
      (cis.intern-structural-session-template-source-identity
        left-session
        left-source)]
    [fresh : cis.InternFreshLocalIdentity
      (cis.intern-structural-session-fresh-local-identity
        left-session
        17
        left-source)]
    [macro-definition : cis.InternMacroDefinitionIdentity
      (cis.intern-structural-session-macro-definition-identity
        left-session
        9
        left-source)]
    [macro-global : cis.InternMacroGlobalIdentity
      (cis.intern-structural-session-macro-global-identity
        left-session
        Legacy
        9
        left-source)]
    [macro-local : cis.InternMacroLocalIdentity
      (cis.intern-structural-session-macro-local-identity
        left-session
        macro-definition
        3
        left-source)]
    [right-template : cis.InternTemplateSourceIdentity
      (cis.intern-structural-session-template-source-identity
        right-session
        right-source)]
    [invalid-role-macro-global : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          left-session
          (ci.intern-structural-kind-macro-global)
          5
          9
          left-source))]
    [malformed-template : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          left-session
          (ci.intern-structural-kind-template-source)
          1
          0
          left-source))]
    [malformed-fresh : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          left-session
          (ci.intern-structural-kind-fresh-local)
          17
          1
          left-source))]
    (test.assert-i64-eq
      (intern-template-source-identity-size)
      8
      "template identity remains one machine word")
    (test.assert-i64-eq
      (intern-fresh-local-identity-size)
      8
      "fresh-local identity remains one machine word")
    (test.assert-i64-eq
      (cis.intern-template-source-identity-raw template)
      (cis.intern-template-source-identity-raw template-again)
      "template records canonicalize identical components")
    (test.assert-i64-eq
      (intern-template-record-source-or
        left-session
        (cis.intern-template-source-identity-raw template)
        -1)
      left-source
      "template record round-trips its source component")
    (test.assert-true
      (intern-fresh-record-components-match?
        left-session
        (cis.intern-fresh-local-identity-raw fresh)
        17
        left-source)
      "fresh-local record round-trips ordinal and source")
    (test.assert-i64-eq
      (cis.intern-structural-session-syntax-source-name-id-or
        left-session
        (cis.intern-template-source-identity-raw template)
        -1)
      left-source
      "mixed renderer decodes a template source")
    (test.assert-i64-eq
      (cis.intern-structural-session-syntax-source-name-id-or
        left-session
        (cis.intern-fresh-local-identity-raw fresh)
        -1)
      left-source
      "mixed renderer decodes a fresh local")
    (test.assert-i64-eq
      (cis.intern-structural-session-syntax-source-name-id-or
        left-session
        (cis.intern-macro-global-identity-raw macro-global)
        -1)
      left-source
      "mixed renderer decodes a macro global")
    (test.assert-i64-eq
      (cis.intern-structural-session-syntax-source-name-id-or
        left-session
        (cis.intern-macro-local-identity-raw macro-local)
        -1)
      left-source
      "mixed renderer decodes a macro local")
    (test.assert-false
      (cis.intern-structural-session-template-source-id?
        right-session
        (cis.intern-template-source-identity-raw template))
      "template decoder rejects a wrong owner")
    (test.assert-false
      (cis.intern-structural-session-fresh-local-id?
        left-session
        (cis.intern-template-source-identity-raw template))
      "fresh-local decoder rejects the template kind")
    (test.assert-false
      (cis.intern-structural-session-template-source-id?
        left-session
        malformed-template)
      "template decoder rejects a populated reserved lane")
    (test.assert-i64-eq
      (cis.intern-structural-session-syntax-source-name-id-or
        left-session
        malformed-template
        -1)
      -1
      "mixed renderer rejects a malformed template")
    (test.assert-false
      (cis.intern-structural-session-fresh-local-id?
        left-session
        malformed-fresh)
      "fresh-local decoder rejects a populated reserved lane")
    (test.assert-true
      (match (cis.intern-structural-session-macro-global-record-for-raw
        left-session
        invalid-role-macro-global)
        [(No) true]
        [(Some _) false])
      "macro-global decoder rejects an unknown role code")
    (test.assert-i64-eq
      (cis.intern-structural-session-syntax-source-name-id-or
        left-session
        invalid-role-macro-global
        -1)
      -1
      "mixed renderer rejects an unknown macro-global role code")
    (test.assert-i64-eq
      (cis.intern-structural-session-syntax-source-name-id-or
        right-session
        (cis.intern-template-source-identity-raw template)
        -1)
      -1
      "mixed renderer rejects a wrong owner")
    (test.assert-false
      (=
        (cis.intern-template-source-identity-raw template)
        (cis.intern-template-source-identity-raw right-template))
      "different sessions produce distinct process-local handles")))

(test
  compiler-intern-fresh-local-deliberate-hash-collision
  (let
    [state : ci.InternCompatState (ci.intern-compat-state-new)]
    [source : i64 (ci.intern-compat-state-intern (&mut state) "collision-name")]
    [session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& state))]
    ;; The initial map has 512 slots. Its lower hash bits for equal kind,
    ;; middle, and right repeat when this left/ordinal lane differs by 512.
    [first : i64
      (cis.intern-fresh-local-identity-raw
        (cis.intern-structural-session-fresh-local-identity session 0 source))]
    [colliding : i64
      (cis.intern-fresh-local-identity-raw
        (cis.intern-structural-session-fresh-local-identity session 512 source))]
    (test.assert-false (= first colliding) "colliding records do not alias")
    (test.assert-true
      (intern-fresh-record-components-match? session first 0 source)
      "first colliding record remains reachable")
    (test.assert-true
      (intern-fresh-record-components-match? session colliding 512 source)
      "linear probing retains the colliding record")))

(test
  compiler-intern-template-fresh-stale-reset
  (let
    [state : ci.InternCompatState (ci.intern-compat-state-new)]
    [source : i64 (ci.intern-compat-state-intern (&mut state) "reset-name")]
    [stale-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& state))]
    [stale-template : i64
      (cis.intern-template-source-identity-raw
        (cis.intern-structural-session-template-source-identity
          stale-session
          source))]
    (ci.intern-compat-state-reset! (&mut state))
    (let
      [next-source : i64
        (ci.intern-compat-state-intern (&mut state) "reset-name")]
      [next-session : cis.InternStructuralSessionHandle
        (intern-identity-test-session (& state))]
      [next-template : i64
        (cis.intern-template-source-identity-raw
          (cis.intern-structural-session-template-source-identity
            next-session
            next-source))]
      (test.assert-false
        (cis.intern-structural-session-valid? stale-session)
        "reset invalidates the captured structural session")
      (test.assert-i64-eq
        (intern-template-record-source-or stale-session stale-template -1)
        -1
        "stale template handle fails closed")
      (test.assert-false
        (= stale-template next-template)
        "reset re-owners newly canonicalized records"))))

(test
  compiler-intern-fresh-local-growth-beyond-pool-capacity
  (let
    [state : ci.InternCompatState (ci.intern-compat-state-new)]
    [source : i64 (ci.intern-compat-state-intern (&mut state) "growth-name")]
    [session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& state))]
    [_template : cis.InternTemplateSourceIdentity
      (cis.intern-structural-session-template-source-identity session source)]
    [limit : i64 131073]
    [last : i64 -1]
    (for [index (iterator.range 0 limit)]
      (set!
        last
        (cis.intern-fresh-local-identity-raw
          (cis.intern-structural-session-fresh-local-identity
            session
            index
            source))))
    (test.assert-true
      (intern-fresh-record-components-match? session last (- limit 1) source)
      "the record after the old 131072 pool limit round-trips")
    (test.assert-i64-eq
      (cis.intern-structural-session-kind-count
        session
        (ci.intern-structural-kind-fresh-local))
      limit
      "fresh-local kind count includes every growth insertion")
    (test.assert-i64-eq
      (cis.intern-structural-session-kind-count
        session
        (ci.intern-structural-kind-template-source))
      1
      "template-source kind count remains independent")
    (test.assert-i64-eq
      (intern-structural-session-record-count session)
      (+ limit 1)
      "structural record count is independent of source-name capacity")
    (test.assert-true
      (>= (intern-structural-session-record-capacity session) limit)
      "record columns grow to retain collision-probed insertions")
    (test.assert-i64-eq
      (comptime (size-of (type ci.InternStructuralEntry)))
      32
      "packed structural entry occupies one half cache line (32 bytes)")
    (test.assert-i64-eq
      (ci.intern-structural-record-slot-bytes)
      (+ 36 (comptime (size-of (type String))))
      "each reserved structural record slot accounts for 36 scalar bytes plus inline String")
    (test.assert-true
      (>=
        (intern-structural-session-record-reserved-bytes session)
        (* limit (ci.intern-structural-record-slot-bytes)))
      "reserved-byte metric covers all retained records")))

(cfg
  test
  (define (intern-template-source-identity-size) : i64
    (comptime (size-of (type InternTemplateSourceIdentity)))))

(cfg
  test
  (define (intern-fresh-local-identity-size) : i64
    (comptime (size-of (type InternFreshLocalIdentity)))))

(define (intern-structural-session-key-middle
  [handle : cis.InternStructuralSessionHandle]
  [key : cis.InternStructuralKey]) : i64
  (if (cis.intern-structural-session-key-owned? handle key)
    (let
      [session : ci.InternSourceNameSession
        (cis.intern-structural-session-handle-session handle)]
      [table (& (array-ref session.structural-table-cell 0))]
      (array-ref table.entries (cis.intern-structural-session-key-index key)).middle)
    (ci.tl_oob_abort)))

(define (intern-structural-session-record-count
  [handle : cis.InternStructuralSessionHandle]) : i64
  (if (not (cis.intern-structural-session-valid? handle))
    0
    (let
      [session : ci.InternSourceNameSession
        (cis.intern-structural-session-handle-session handle)]
      [table (& (array-ref session.structural-table-cell 0))]
      table.len)))

(define (intern-structural-session-record-capacity
  [handle : cis.InternStructuralSessionHandle]) : i64
  (if (not (cis.intern-structural-session-valid? handle))
    0
    (let
      [session : ci.InternSourceNameSession
        (cis.intern-structural-session-handle-session handle)]
      [table (& (array-ref session.structural-table-cell 0))]
      (array-length table.entries))))

(define (intern-structural-session-record-reserved-bytes
  [handle : cis.InternStructuralSessionHandle]) : i64
  (*
    (intern-structural-session-record-capacity handle)
    (ci.intern-structural-record-slot-bytes)))

;; Snapshot exact storage and contents, rather than hashes, so a read-only
;; lookup cannot hide record growth, cache promotion or identity allocation.
(defmacro (intern-lookup-image-array!
  [image : Expr]
  [cursor : Expr]
  [items : Expr]
  [width : Expr]) : unit
  `(let
    [address : u64 (ci.intern-i64-array-address ,items)]
    [count : i64 (array-length ,items)]
    (set! (array-ref ,image ,cursor) (cast address : i64))
    (+= ,cursor 1)
    (set! (array-ref ,image ,cursor) count)
    (+= ,cursor 1)
    (for [index (iterator.range 0 (* count ,width))]
      (set!
        (array-ref ,image ,cursor)
        (cast (ci.intern-active-u8-ref address index) : i64))
      (+= ,cursor 1))))

(define (intern-lookup-image [state : (& state ci.InternCompatState)]) : (__tl_dyn-array
    i64)
  (let
    [core : (& state ci.CompilerInternCore) (& (array-ref state.core 0))]
    [table : (& state ci.InternStructuralTable)
      (& (array-ref state.structural-table-cell 0))]
    [image : (__tl_dyn-array i64)
      (__tl_make-array
        i64
        (+
          16
          12
          (*
            (array-length table.entries)
            (comptime (size-of (type ci.InternStructuralEntry))))
          (*
            (array-length table.rendered-names)
            (comptime (size-of (type String))))
          (*
            (array-length table.generated-symbol-handles)
            (comptime (size-of (type ci.InternSlotId))))
          (* (array-length table.map-slots) 4)
          (* (array-length core.table-id-cell) 8)
          (* (array-length state.reset-generation) 8)))]
    [cursor : i64 0]
    (set! (array-ref image cursor) table.owner)
    (+= cursor 1)
    (set! (array-ref image cursor) table.len)
    (+= cursor 1)
    (set! (array-ref image cursor) table.records-arena)
    (+= cursor 1)
    (set! (array-ref image cursor) table.map-arena)
    (+= cursor 1)
    (set! (array-ref image cursor) core.pool-count)
    (+= cursor 1)
    (set! (array-ref image cursor) core.generated-next-id)
    (+= cursor 1)
    (set! (array-ref image cursor) core.persistent-arena)
    (+= cursor 1)
    (set! (array-ref image cursor) core.persistent-arena-floor-mark)
    (+= cursor 1)
    (set! (array-ref image cursor) (ci.intern-pool-len))
    (+= cursor 1)
    (set! (array-ref image cursor) (ci.intern-generated-count))
    (+= cursor 1)
    (set! (array-ref image cursor) (ci.intern-active-table-id))
    (+= cursor 1)
    (set! (array-ref image cursor) (ci.intern-generation))
    (+= cursor 1)
    (set! (array-ref image cursor) ci.intern-active-structural-owner)
    (+= cursor 1)
    (set!
      (array-ref image cursor)
      (__tl-project-field
        (array-ref ci.intern-active-core 0)
        active-structural-first-raw))
    (+= cursor 1)
    (set!
      (array-ref image cursor)
      (__tl-project-field
        (array-ref ci.intern-active-core 0)
        active-structural-len))
    (+= cursor 1)
    (set!
      (array-ref image cursor)
      (cast ci.intern-active-structural-entries-address : i64))
    (+= cursor 1)
    (intern-lookup-image-array!
      image
      cursor
      table.entries
      (comptime (size-of (type ci.InternStructuralEntry))))
    (intern-lookup-image-array!
      image
      cursor
      table.rendered-names
      (comptime (size-of (type String))))
    (intern-lookup-image-array!
      image
      cursor
      table.generated-symbol-handles
      (comptime (size-of (type ci.InternSlotId))))
    (intern-lookup-image-array! image cursor table.map-slots 4)
    (intern-lookup-image-array! image cursor core.table-id-cell 8)
    (intern-lookup-image-array! image cursor state.reset-generation 8)
    (test.assert-i64-eq cursor (array-length image) "complete snapshot")
    image))

(define (intern-lookup-unchanged!
  [state : (& state ci.InternCompatState)]
  [session : cis.InternStructuralSessionHandle]
  [left : i64]
  [middle : i64]
  [right : i64]
  [expected : i64]) : unit
  (let
    [before : (__tl_dyn-array i64) (intern-lookup-image state)]
    [current : i64 (arena.tl_arena_current)]
    [persistent : i64
      (__tl-project-field (array-ref state.core 0) persistent-arena)]
    [table : (& state ci.InternStructuralTable)
      (& (array-ref state.structural-table-cell 0))]
    [current-bump : i64
      (allocation_profile.compiler-allocation-profile-arena-bump-bytes current)]
    [persistent-bump : i64
      (allocation_profile.compiler-allocation-profile-arena-bump-bytes
        persistent)]
    [records-bump : i64
      (allocation_profile.compiler-allocation-profile-arena-bump-bytes
        table.records-arena)]
    [map-bump : i64
      (allocation_profile.compiler-allocation-profile-arena-bump-bytes
        table.map-arena)]
    [actual : i64
      (cis.intern-structural-session-find-composite-triple-raw
        session
        left
        middle
        right)]
    [current-after : i64
      (allocation_profile.compiler-allocation-profile-arena-bump-bytes current)]
    [persistent-after : i64
      (allocation_profile.compiler-allocation-profile-arena-bump-bytes
        persistent)]
    [records-after : i64
      (allocation_profile.compiler-allocation-profile-arena-bump-bytes
        table.records-arena)]
    [map-after : i64
      (allocation_profile.compiler-allocation-profile-arena-bump-bytes
        table.map-arena)]
    [after : (__tl_dyn-array i64) (intern-lookup-image state)]
    (test.assert-i64-eq actual expected "exact hit or missing sentinel")
    (test.assert-i64-eq
      current-bump
      current-after
      "lookup does not allocate in current arena")
    (test.assert-i64-eq
      persistent-bump
      persistent-after
      "lookup does not allocate persistent records")
    (test.assert-i64-eq
      records-bump
      records-after
      "lookup does not allocate record arena")
    (test.assert-i64-eq map-bump map-after "lookup does not allocate map arena")
    (test.assert-i64-eq
      (array-length before)
      (array-length after)
      "storage lengths unchanged")
    (for [index (iterator.range 0 (array-length before))]
      (test.assert-i64-eq
        (array-ref before index)
        (array-ref after index)
        "storage and cache bytes unchanged"))))

(test
  compiler-intern-triple-lookup-only
  (let
    [saved : ci.InternCompatState (ci.intern-compat-state-capture-active)]
    [state : ci.InternCompatState (ci.intern-compat-state-new)]
    [session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& state))]
    [left : i64 9223372036854775807]
    [middle : i64 -9223372036854775807]
    [right : i64 -1]
    [first : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-triple-key
          session
          left
          middle
          right))]
    [table : (& state ci.InternStructuralTable)
      (& (array-ref state.structural-table-cell 0))]
    [bucket : i64
      (ci.intern-structural-table-first-slot
        table
        (ci.intern-structural-kind-triple)
        left
        middle
        right)]
    [other : i64 0]
    (while (not
      (=
        bucket
        (ci.intern-structural-table-first-slot
          table
          (ci.intern-structural-kind-triple)
          other
          middle
          right)))
      (+= other 1))
    (let
      [second : i64
        (cis.intern-structural-key-raw
          (cis.intern-structural-session-composite-triple-key
            session
            other
            middle
            right))]
      (test.assert-false
        (= first second)
        "colliding full-width triples remain distinct")
      ;; Inactive owner: lookup must not install or touch the active cache.
      (intern-lookup-unchanged! (& state) session left middle right first)
      (intern-lookup-unchanged! (& state) session other middle right second)
      (intern-lookup-unchanged! (& state) session left middle 0 -1)
      (ci.intern-compat-state-install! (& state))
      ;; Active owner: no compatibility cache promotion, on hits or misses.
      (intern-lookup-unchanged! (& state) session left middle right first)
      (intern-lookup-unchanged! (& state) session other middle right second)
      (intern-lookup-unchanged! (& state) session left middle 0 -1))
    (ci.intern-compat-state-install! (& saved))
    (ci.intern-compat-state-reset! (&mut state))
    (test.assert-false
      (cis.intern-structural-session-valid? session)
      "reset rejects stale session")
    (let
      [fresh : cis.InternStructuralSessionHandle
        (intern-identity-test-session (& state))]
      (intern-lookup-unchanged! (& state) fresh left middle right -1))))

;; Active structural-session composite helpers share the installed owner's
;; enlarged pair/triple fast caches and generic session-key routing uses the
;; active generic cache while keeping non-zero pair middle ids distinct.
;; Non-active sessions stay on their own authoritative table without touching
;; the installed caches. Reset clears the cached owner ids and routes fresh
;; active sessions through the cleared caches again.
(test
  compiler-intern-active-session-composite-routing
  (let
    [saved : ci.InternCompatState (ci.intern-compat-state-capture-active)]
    [active-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [inactive-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [left : i64 1009]
    [middle : i64 2003]
    [right : i64 3001]
    [split-left : i64 4001]
    [split-middle : i64 5003]
    [split-right : i64 6007]
    [pair-base : i64 (ci.intern-structural-pair-fast-cache-base left right)]
    [triple-base : i64
      (ci.intern-structural-triple-fast-cache-base left middle right)]
    [_inactive-reset : unit
      (ci.intern-compat-state-reset! (&mut inactive-state))]
    [_install : unit (ci.intern-compat-state-install! (& active-state))]
    [_active-reset : unit (ci.intern-compat-state-reset! (&mut active-state))]
    [active-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& active-state))]
    [inactive-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& inactive-state))]
    ;; Non-active session fallback keeps its own table and leaves active caches lazy.
    [inactive-pair : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          inactive-session
          (ci.intern-structural-kind-pair)
          left
          0
          right))]
    [inactive-pair-helper : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-pair-key
          inactive-session
          left
          right))]
    [inactive-triple : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          inactive-session
          (ci.intern-structural-kind-triple)
          left
          middle
          right))]
    [inactive-triple-helper : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-triple-key
          inactive-session
          left
          middle
          right))]
    [inactive-table-len : i64
      (array-ref inactive-state.structural-table-cell 0).len]
    [active-table-lazy-len : i64
      (array-ref active-state.structural-table-cell 0).len]
    [active-pair-lazy-len : i64
      (array-length
        (array-ref active-state.structural-table-cell 0).pair-fast-cache)]
    [active-triple-lazy-len : i64
      (array-length
        (array-ref active-state.structural-table-cell 0).triple-fast-cache)]
    [active-pair-lazy-addr : u64
      (__tl-project-field
        (array-ref ci.intern-active-core 0)
        active-structural-pair-fast-cache-address)]
    [active-triple-lazy-addr : u64
      (__tl-project-field
        (array-ref ci.intern-active-core 0)
        active-structural-triple-fast-cache-address)]
    ;; Active generic session-key stays on the authoritative table and keeps
    ;; non-zero pair middle ids distinct from the zero-middle pair record.
    [active-key-nonzero-middle : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          active-session
          (ci.intern-structural-kind-pair)
          split-left
          split-middle
          split-right))]
    [active-key-zero-middle : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          active-session
          (ci.intern-structural-kind-pair)
          split-left
          0
          split-right))]
    [active-key-nonzero-middle-record : i64
      (match (cis.intern-structural-session-record-for-raw
        active-session
        active-key-nonzero-middle)
        [(Some record) record.middle-id]
        [(No) -1])]
    [active-key-zero-middle-record : i64
      (match (cis.intern-structural-session-record-for-raw
        active-session
        active-key-zero-middle)
        [(Some record) record.middle-id]
        [(No) -1])]
    [active-key-table-len : i64
      (array-ref active-state.structural-table-cell 0).len]
    [active-key-pair-len : i64
      (array-length
        (array-ref active-state.structural-table-cell 0).pair-fast-cache)]
    [active-key-triple-len : i64
      (array-length
        (array-ref active-state.structural-table-cell 0).triple-fast-cache)]
    [active-key-pair-addr : u64
      (__tl-project-field
        (array-ref ci.intern-active-core 0)
        active-structural-pair-fast-cache-address)]
    [active-key-triple-addr : u64
      (__tl-project-field
        (array-ref ci.intern-active-core 0)
        active-structural-triple-fast-cache-address)]
    ;; Active session composite helpers populate the installed enlarged caches.
    [active-pair : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-pair-key
          active-session
          left
          right))]
    [active-pair-len : i64 (array-ref active-state.structural-table-cell 0).len]
    [active-pair-cache-len : i64
      (array-length
        (array-ref active-state.structural-table-cell 0).pair-fast-cache)]
    [active-pair-addr : u64
      (__tl-project-field
        (array-ref ci.intern-active-core 0)
        active-structural-pair-fast-cache-address)]
    [active-pair-cache-raw : i64
      (ci.intern-active-i64-ref active-pair-addr (+ pair-base 2))]
    [active-pair-hit : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-pair-key
          active-session
          left
          right))]
    [active-pair-hit-len : i64
      (array-ref active-state.structural-table-cell 0).len]
    [active-pair-composite : i64 (ci.intern-composite-pair-id left right)]
    [_clear-pair : unit
      (ci.intern-active-i64-set! active-pair-addr (+ pair-base 2) 0)]
    [active-pair-after-clear : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-pair-key
          active-session
          left
          right))]
    [active-pair-cache-after-clear : i64
      (ci.intern-active-i64-ref active-pair-addr (+ pair-base 2))]
    [active-pair-len-after-clear : i64
      (array-ref active-state.structural-table-cell 0).len]
    [active-triple : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-triple-key
          active-session
          left
          middle
          right))]
    [active-triple-len : i64
      (array-ref active-state.structural-table-cell 0).len]
    [active-triple-cache-len : i64
      (array-length
        (array-ref active-state.structural-table-cell 0).triple-fast-cache)]
    [active-triple-addr : u64
      (__tl-project-field
        (array-ref ci.intern-active-core 0)
        active-structural-triple-fast-cache-address)]
    [active-triple-cache-raw : i64
      (ci.intern-active-i64-ref active-triple-addr (+ triple-base 3))]
    [active-triple-hit : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-triple-key
          active-session
          left
          middle
          right))]
    [active-triple-hit-len : i64
      (array-ref active-state.structural-table-cell 0).len]
    [active-triple-composite : i64
      (ci.intern-composite-triple-id left middle right)]
    [_clear-triple : unit
      (ci.intern-active-i64-set! active-triple-addr (+ triple-base 3) 0)]
    [active-triple-after-clear : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-triple-key
          active-session
          left
          middle
          right))]
    [active-triple-cache-after-clear : i64
      (ci.intern-active-i64-ref active-triple-addr (+ triple-base 3))]
    [active-triple-len-after-clear : i64
      (array-ref active-state.structural-table-cell 0).len]
    [active-table-used-len : i64
      (array-ref active-state.structural-table-cell 0).len]
    ;; Reset invalidates the cached owner ids and the old session.
    [_reset : unit (ci.intern-compat-state-reset! (&mut active-state))]
    [stale-session-valid? : bool
      (cis.intern-structural-session-valid? active-session)]
    [active-pair-cache-cleared : i64
      (ci.intern-active-i64-ref active-pair-addr (+ pair-base 2))]
    [active-triple-cache-cleared : i64
      (ci.intern-active-i64-ref active-triple-addr (+ triple-base 3))]
    [fresh-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& active-state))]
    [fresh-pair : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-pair-key
          fresh-session
          left
          right))]
    [fresh-triple : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-triple-key
          fresh-session
          left
          middle
          right))]
    [fresh-table-len : i64 (array-ref active-state.structural-table-cell 0).len]
    [fresh-pair-cache : i64
      (ci.intern-active-i64-ref active-pair-addr (+ pair-base 2))]
    [fresh-triple-cache : i64
      (ci.intern-active-i64-ref active-triple-addr (+ triple-base 3))]
    (ci.intern-compat-state-install! (& saved))
    (test.assert-i64-eq
      inactive-pair
      inactive-pair-helper
      "inactive session pair key matches its composite helper")
    (test.assert-i64-eq
      inactive-triple
      inactive-triple-helper
      "inactive session triple key matches its composite helper")
    (test.assert-false
      (= inactive-pair inactive-triple)
      "inactive session pair and triple remain distinct")
    (test.assert-i64-eq
      inactive-table-len
      2
      "inactive session records stay in its own table")
    (test.assert-i64-eq active-table-lazy-len 0 "active table stays lazy")
    (test.assert-i64-eq active-pair-lazy-len 0 "active pair cache stays lazy")
    (test.assert-i64-eq
      active-triple-lazy-len
      0
      "active triple cache stays lazy")
    (test.assert-true
      (= active-pair-lazy-addr (cast 0 : u64))
      "inactive fallback does not install the active pair cache")
    (test.assert-true
      (= active-triple-lazy-addr (cast 0 : u64))
      "inactive fallback does not install the active triple cache")
    (test.assert-i64-eq
      (array-ref inactive-state.structural-table-cell 0).len
      2
      "active composite routing does not touch the inactive table")
    (test.assert-i64-eq
      active-key-table-len
      2
      "active session-key pair records keep distinct middle ids")
    (test.assert-false
      (= active-key-nonzero-middle active-key-zero-middle)
      "active session-key pair preserves a non-zero middle id")
    (test.assert-i64-eq
      active-key-nonzero-middle-record
      split-middle
      "active session-key pair stores the non-zero middle id")
    (test.assert-i64-eq
      active-key-zero-middle-record
      0
      "active session-key zero-middle pair stores zero")
    (test.assert-i64-eq
      active-key-pair-len
      (ci.intern-structural-pair-fast-cache-words)
      "active session-key zero-middle pair installs the pair cache")
    (test.assert-i64-eq
      active-key-triple-len
      0
      "active session-key does not install the triple cache")
    (test.assert-true
      (= active-key-pair-addr active-pair-addr)
      "active session-key zero-middle pair shares the active pair cache address")
    (test.assert-true
      (= active-key-triple-addr (cast 0 : u64))
      "active session-key leaves the triple cache address lazy")
    (test.assert-i64-eq active-pair-len 3 "active pair miss records once")
    (test.assert-i64-eq
      active-pair-cache-len
      (ci.intern-structural-pair-fast-cache-words)
      "active pair routing allocates the configured fast cache")
    (test.assert-i64-eq
      active-pair-cache-raw
      active-pair
      "active pair miss populates the fast cache")
    (test.assert-i64-eq
      active-pair-composite
      active-pair
      "active session pair matches composite pair interning")
    (test.assert-i64-eq
      active-pair-hit
      active-pair
      "active pair fast-cache hit returns the cached id")
    (test.assert-i64-eq
      active-pair-hit-len
      3
      "active pair fast-cache hit records nothing new")
    (test.assert-i64-eq
      active-pair-after-clear
      active-pair
      "active pair cache miss falls back to the authoritative table")
    (test.assert-i64-eq
      active-pair-cache-after-clear
      active-pair
      "active pair lookup republishes the cached id")
    (test.assert-i64-eq
      active-pair-len-after-clear
      3
      "active pair cache refill does not duplicate the record")
    (test.assert-i64-eq active-triple-len 4 "active triple miss records once")
    (test.assert-i64-eq
      active-triple-cache-len
      (ci.intern-structural-triple-fast-cache-words)
      "active triple routing allocates the configured fast cache")
    (test.assert-i64-eq
      active-triple-cache-raw
      active-triple
      "active triple miss populates the fast cache")
    (test.assert-i64-eq
      active-triple-composite
      active-triple
      "active session triple matches composite triple interning")
    (test.assert-i64-eq
      active-triple-hit
      active-triple
      "active triple fast-cache hit returns the cached id")
    (test.assert-i64-eq
      active-triple-hit-len
      4
      "active triple fast-cache hit records nothing new")
    (test.assert-i64-eq
      active-triple-after-clear
      active-triple
      "active triple cache miss falls back to the authoritative table")
    (test.assert-i64-eq
      active-triple-cache-after-clear
      active-triple
      "active triple lookup republishes the cached id")
    (test.assert-i64-eq
      active-triple-len-after-clear
      4
      "active triple cache refill does not duplicate the record")
    (test.assert-i64-eq
      active-table-used-len
      4
      "active pair and triple records are recorded once each")
    (test.assert-false
      stale-session-valid?
      "reset rejects the old active session")
    (test.assert-i64-eq
      active-pair-cache-cleared
      0
      "reset clears the cached pair owner id")
    (test.assert-i64-eq
      active-triple-cache-cleared
      0
      "reset clears the cached triple owner id")
    (test.assert-false
      (= fresh-pair active-pair)
      "reset invalidates the previous pair identity")
    (test.assert-false
      (= fresh-triple active-triple)
      "reset invalidates the previous triple identity")
    (test.assert-i64-eq
      fresh-table-len
      2
      "fresh active session records pair and triple once each")
    (test.assert-i64-eq
      fresh-pair-cache
      fresh-pair
      "fresh active pair routing repopulates the cleared cache")
    (test.assert-i64-eq
      fresh-triple-cache
      fresh-triple
      "fresh active triple routing repopulates the cleared cache")))

;; Floor reset under `tl_arena_poison_enable` overwrites every post-floor byte
;; with 0xA5, proving no segment, map, dirty log, or structural cache descriptor
;; retains a dangling pointer across `reset-to-floor!`.
(test
  compiler-intern-persistent-floor-poison-growth
  (tl_arena_poison_enable)
  (let
    [state : ci.InternCompatState (ci.intern-compat-state-new)]
    [kept-id : i64
      (ci.intern-compat-state-intern (&mut state) "poison_floor_keep")]
    (ci.intern-compat-state-persistent-arena-floor-refresh! (&mut state))
    (for [i (iterator.range 0 5000)]
      (ci.intern-compat-state-intern
        (&mut state)
        (& (str_cat.str-cat "poison_post_src_" (string.int->string i))))
      unit)
    (for [i (iterator.range 0 1100)]
      (ci.intern-compat-state-generated-canonical-name
        (&mut state)
        (str_cat.str-cat "poison_post_gen_" (string.int->string i)))
      unit)
    (for [i (iterator.range 0 1100)]
      (ci.intern-compat-state-composite-pair-id
        (&mut state)
        (+ 6000 i)
        (+ 10000 i))
      unit)
    (ci.intern-compat-state-reset-to! (&mut state) (+ kept-id 1))
    (ci.intern-compat-state-persistent-arena-reset-to-floor! (&mut state))
    (test.assert-true
      (string.eq (ci.intern-compat-state-str state kept-id) "poison_floor_keep")
      "pre-floor spelling survives poisoned floor reset")
    (test.assert-i64-eq
      (ci.intern-compat-state-intern (&mut state) "poison_floor_keep")
      kept-id
      "pre-floor source map lookup survives poisoned floor reset")
    (let
      [reused : i64
        (ci.intern-compat-state-intern (&mut state) "poison_post_reuse")]
      [reused-gen : i64
        (ci.intern-compat-state-generated-canonical-name
          (&mut state)
          "poison_post_gen_reuse")]
      [reused-pair : i64
        (ci.intern-compat-state-composite-pair-id (&mut state) 77 88)]
      (test.assert-i64-eq
        reused
        (+ kept-id 1)
        "post-floor source allocation resumes cleanly after poisoned rewind")
      (test.assert-true
        (string.eq
          (ci.intern-compat-state-str state reused)
          "poison_post_reuse")
        "post-floor source spelling readable after poisoned rewind")
      (test.assert-true
        (string.eq
          (ci.intern-compat-state-str state reused-gen)
          "poison_post_gen_reuse")
        "post-floor generated spelling readable after poisoned rewind")
      (test.assert-i64-eq
        (ci.intern-compat-state-composite-pair-id (&mut state) 77 88)
        reused-pair
        "post-floor structural pair cache works cleanly after poisoned rewind"))))

(define (intern-structural-generic-set-mate
  [kind : i64]
  [left : i64]
  [middle : i64]
  [want : i64]
  [start : i64]) : i64
  (let
    [candidate : i64 start]
    (while (!=
      (ci.intern-structural-generic-fast-cache-base kind left middle candidate)
      want)
      (+= candidate 1))
    candidate))

(test
  compiler-intern-active-generic-cache-routing
  (let
    [saved : ci.InternCompatState (ci.intern-compat-state-capture-active)]
    [active-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [inactive-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [kind : i64 (ci.intern-structural-kind-expression-name)]
    [other-kind : i64 (ci.intern-structural-kind-template-source)]
    [left : i64 701]
    [middle : i64 809]
    [right : i64 907]
    [base : i64
      (ci.intern-structural-generic-fast-cache-base kind left middle right)]
    [right-second : i64
      (intern-structural-generic-set-mate kind left middle base (+ right 1))]
    [right-third : i64
      (intern-structural-generic-set-mate
        kind
        left
        middle
        base
        (+ right-second 1))]
    [other-right : i64
      (intern-structural-generic-set-mate
        other-kind
        left
        middle
        base
        (+ right 1))]
    [_inactive-reset : unit
      (ci.intern-compat-state-reset! (&mut inactive-state))]
    [_install : unit (ci.intern-compat-state-install! (& active-state))]
    [_active-reset : unit (ci.intern-compat-state-reset! (&mut active-state))]
    [active-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& active-state))]
    [inactive-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& inactive-state))]
    ;; Inactive sessions must neither read nor install the active generic cache.
    [inactive-first : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          inactive-session
          kind
          left
          middle
          right))]
    [inactive-table-len-after-first : i64
      (array-ref inactive-state.structural-table-cell 0).len]
    [inactive-cache-len : i64
      (array-length
        (array-ref inactive-state.structural-table-cell 0).generic-fast-cache)]
    [active-lazy-len : i64 (array-ref active-state.structural-table-cell 0).len]
    [active-cache-lazy-len : i64
      (array-length
        (array-ref active-state.structural-table-cell 0).generic-fast-cache)]
    [active-cache-lazy-addr : u64
      (__tl-project-field
        (array-ref ci.intern-active-core 0)
        active-structural-generic-fast-cache-address)]
    ;; Active miss allocates the 2-way generic cache and populates way 0.
    [first : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          active-session
          kind
          left
          middle
          right))]
    [first-len : i64 (array-ref active-state.structural-table-cell 0).len]
    [generic-words : i64 (ci.intern-structural-generic-fast-cache-words)]
    [generic-addr : u64
      (__tl-project-field
        (array-ref ci.intern-active-core 0)
        active-structural-generic-fast-cache-address)]
    [generic-cache-len : i64
      (array-length
        (array-ref active-state.structural-table-cell 0).generic-fast-cache)]
    [first-way0 : i64 (ci.intern-active-i64-ref generic-addr base)]
    [first-way1 : i64 (ci.intern-active-i64-ref generic-addr (+ base 1))]
    [first-again : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          active-session
          kind
          left
          middle
          right))]
    [first-again-len : i64 (array-ref active-state.structural-table-cell 0).len]
    [_clear-way0 : unit (ci.intern-active-i64-set! generic-addr base 0)]
    [first-after-clear : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          active-session
          kind
          left
          middle
          right))]
    [first-after-clear-way0 : i64 (ci.intern-active-i64-ref generic-addr base)]
    [first-after-clear-len : i64
      (array-ref active-state.structural-table-cell 0).len]
    ;; Colliding keys fill way 1, then evict way 0, and hits do not record.
    [second : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          active-session
          kind
          left
          middle
          right-second))]
    [second-way0 : i64 (ci.intern-active-i64-ref generic-addr base)]
    [second-way1 : i64 (ci.intern-active-i64-ref generic-addr (+ base 1))]
    [third : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          active-session
          kind
          left
          middle
          right-third))]
    [third-way0 : i64 (ci.intern-active-i64-ref generic-addr base)]
    [third-way1 : i64 (ci.intern-active-i64-ref generic-addr (+ base 1))]
    [second-hit : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          active-session
          kind
          left
          middle
          right-second))]
    [second-hit-way0 : i64 (ci.intern-active-i64-ref generic-addr base)]
    [second-hit-way1 : i64 (ci.intern-active-i64-ref generic-addr (+ base 1))]
    [first-reinserted : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          active-session
          kind
          left
          middle
          right))]
    [reinsert-len : i64 (array-ref active-state.structural-table-cell 0).len]
    [reinsert-way0 : i64 (ci.intern-active-i64-ref generic-addr base)]
    [reinsert-way1 : i64 (ci.intern-active-i64-ref generic-addr (+ base 1))]
    ;; Same components with a different kind must not hit the cached entry.
    [other-key : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          active-session
          other-kind
          left
          middle
          other-right))]
    [other-len : i64 (array-ref active-state.structural-table-cell 0).len]
    [other-way0 : i64 (ci.intern-active-i64-ref generic-addr base)]
    [other-way1 : i64 (ci.intern-active-i64-ref generic-addr (+ base 1))]
    ;; Non-active misses stay isolated after the active cache is populated.
    [active-len-before-inactive : i64
      (array-ref active-state.structural-table-cell 0).len]
    [active-way0-before-inactive : i64
      (ci.intern-active-i64-ref generic-addr base)]
    [active-way1-before-inactive : i64
      (ci.intern-active-i64-ref generic-addr (+ base 1))]
    [inactive-second : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          inactive-session
          other-kind
          left
          middle
          other-right))]
    [inactive-table-len : i64
      (array-ref inactive-state.structural-table-cell 0).len]
    [inactive-cache-len-after : i64
      (array-length
        (array-ref inactive-state.structural-table-cell 0).generic-fast-cache)]
    [active-len-after-inactive : i64
      (array-ref active-state.structural-table-cell 0).len]
    [active-way0-after-inactive : i64
      (ci.intern-active-i64-ref generic-addr base)]
    [active-way1-after-inactive : i64
      (ci.intern-active-i64-ref generic-addr (+ base 1))]
    ;; Logical reset clears the generic cache slots and re-owns fresh records.
    [_reset : unit (ci.intern-compat-state-reset! (&mut active-state))]
    [stale-valid? : bool (cis.intern-structural-session-valid? active-session)]
    [cleared-way0 : i64 (ci.intern-active-i64-ref generic-addr base)]
    [cleared-way1 : i64 (ci.intern-active-i64-ref generic-addr (+ base 1))]
    [cleared-len : i64 (array-ref active-state.structural-table-cell 0).len]
    [fresh-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& active-state))]
    [fresh-first : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key fresh-session kind left middle right))]
    [fresh-len : i64 (array-ref active-state.structural-table-cell 0).len]
    [fresh-way0 : i64 (ci.intern-active-i64-ref generic-addr base)]
    [_restore : unit (ci.intern-compat-state-install! (& saved))]
    (test.assert-i64-eq
      inactive-table-len-after-first
      1
      "inactive generic session key records in its own table")
    (test.assert-i64-eq
      inactive-cache-len
      0
      "inactive generic session key leaves its cache lazy")
    (test.assert-i64-eq active-lazy-len 0 "active table stays lazy")
    (test.assert-i64-eq
      active-cache-lazy-len
      0
      "active generic cache stays lazy")
    (test.assert-true
      (= active-cache-lazy-addr (cast 0 : u64))
      "inactive generic session key does not install the active cache")
    (test.assert-false
      (= inactive-first first)
      "active and inactive generic keys remain owner-distinct")
    (test.assert-i64-eq first-len 1 "active generic miss records once")
    (test.assert-i64-eq
      generic-cache-len
      generic-words
      "active generic routing allocates the configured cache")
    (test.assert-true
      (!= generic-addr (cast 0 : u64))
      "active generic cache address is published")
    (test.assert-i64-eq first-way0 first "active generic miss fills way 0")
    (test.assert-i64-eq first-way1 0 "active generic way 1 stays empty")
    (test.assert-i64-eq
      first-again
      first
      "active generic hit returns cached id")
    (test.assert-i64-eq first-again-len 1 "active generic hit records nothing")
    (test.assert-i64-eq
      first-after-clear
      first
      "cleared cache misses fall back to authoritative table")
    (test.assert-i64-eq
      first-after-clear-way0
      first
      "cleared cache miss republishes the cached id")
    (test.assert-i64-eq first-after-clear-len 1 "republish does not duplicate")
    (test.assert-i64-eq second-way0 first "colliding miss keeps way 0")
    (test.assert-i64-eq second-way1 second "colliding miss fills empty way 1")
    (test.assert-i64-eq third-way0 third "third colliding miss evicts way 0")
    (test.assert-i64-eq third-way1 second "eviction keeps the newer way 1")
    (test.assert-i64-eq second-hit second "reverse lookup hits way 1")
    (test.assert-i64-eq second-hit-way0 third "way 1 hit leaves way 0 intact")
    (test.assert-i64-eq second-hit-way1 second "way 1 hit leaves way 1 intact")
    (test.assert-i64-eq
      first-reinserted
      first
      "evicted generic key recovers authoritative id")
    (test.assert-i64-eq
      reinsert-len
      3
      "evicted key reinsert does not duplicate")
    (test.assert-i64-eq reinsert-way0 first "recovered key fills way 0")
    (test.assert-i64-eq reinsert-way1 second "recovered key keeps way 1")
    (test.assert-true
      (!= other-key first)
      "same components with different kind stay distinct")
    (test.assert-i64-eq other-len 4 "different kind records a new entry")
    (test.assert-i64-eq
      other-way0
      other-key
      "different kind misses cached same-set entries")
    (test.assert-i64-eq other-way1 second "different kind preserves other way")
    (test.assert-true
      (!= inactive-second inactive-first)
      "inactive generic keys stay distinct")
    (test.assert-i64-eq
      inactive-table-len
      2
      "inactive session records in its own table after active population")
    (test.assert-i64-eq
      inactive-cache-len-after
      0
      "inactive session never allocates its own generic cache")
    (test.assert-i64-eq
      active-len-before-inactive
      active-len-after-inactive
      "inactive session does not touch active table")
    (test.assert-i64-eq
      active-way0-before-inactive
      active-way0-after-inactive
      "inactive session does not touch active cache way 0")
    (test.assert-i64-eq
      active-way1-before-inactive
      active-way1-after-inactive
      "inactive session does not touch active cache way 1")
    (test.assert-false stale-valid? "reset rejects old active generic session")
    (test.assert-i64-eq cleared-len 0 "reset clears active table")
    (test.assert-i64-eq cleared-way0 0 "reset clears generic cache way 0")
    (test.assert-i64-eq cleared-way1 0 "reset clears generic cache way 1")
    (test.assert-false
      (= fresh-first first)
      "reset invalidates cached generic identity")
    (test.assert-i64-eq fresh-len 1 "fresh active generic miss records once")
    (test.assert-i64-eq
      fresh-way0
      fresh-first
      "fresh active generic routing repopulates cleared cache")))

(test
  compiler-intern-active-find-triple-fast-cache
  (let
    [saved : ci.InternCompatState (ci.intern-compat-state-capture-active)]
    [state : ci.InternCompatState (ci.intern-compat-state-new)]
    [_install : unit (ci.intern-compat-state-install! (& state))]
    [_reset : unit (ci.intern-compat-state-reset! (&mut state))]
    [session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& state))]
    [left : i64 8101]
    [middle : i64 8203]
    [right : i64 8309]
    [triple : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          session
          (ci.intern-structural-kind-triple)
          left
          middle
          right))]
    [triple-addr : u64
      (__tl-project-field
        (array-ref ci.intern-active-core 0)
        active-structural-triple-fast-cache-address)]
    [existing-base : i64
      (ci.intern-structural-triple-fast-cache-base left middle right)]
    [table-before : i64 (array-ref state.structural-table-cell 0).len]
    [existing-slot-before : i64
      (ci.intern-active-i64-ref triple-addr (+ existing-base 3))]
    [hit : i64
      (cis.intern-structural-session-find-composite-triple-raw
        session
        left
        middle
        right)]
    [existing-slot-after-hit : i64
      (ci.intern-active-i64-ref triple-addr (+ existing-base 3))]
    [absent-left : i64 (+ left 1)]
    [absent-base : i64
      (ci.intern-structural-triple-fast-cache-base absent-left middle right)]
    [absent-slot-before : i64
      (ci.intern-active-i64-ref triple-addr (+ absent-base 3))]
    [absent-result : i64
      (cis.intern-structural-session-find-composite-triple-raw
        session
        absent-left
        middle
        right)]
    [absent-slot-after : i64
      (ci.intern-active-i64-ref triple-addr (+ absent-base 3))]
    [table-after : i64 (array-ref state.structural-table-cell 0).len]
    [triple-record : i64
      (match (cis.intern-structural-session-record-for-raw session triple)
        [(Some record)
          (+
            (* record.kind 1000000000)
            (+ (* record.left-id 1000000) (* record.middle-id 1000)))]
        [(No) -1])]
    [_reset-again : unit (ci.intern-compat-state-reset! (&mut state))]
    [cleared-slot : i64
      (ci.intern-active-i64-ref triple-addr (+ existing-base 3))]
    [fresh-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& state))]
    [after-reset-find : i64
      (cis.intern-structural-session-find-composite-triple-raw
        fresh-session
        left
        middle
        right)]
    [after-reset-len : i64 (array-ref state.structural-table-cell 0).len]
    [_restore : unit (ci.intern-compat-state-install! (& saved))]
    (test.assert-i64-eq hit triple "active triple find hits the fast cache")
    (test.assert-i64-eq
      existing-slot-before
      triple
      "active triple cache holds the interned triple id")
    (test.assert-i64-eq
      existing-slot-after-hit
      triple
      "active triple find hit leaves cache unchanged")
    (test.assert-i64-eq
      absent-result
      -1
      "active triple find miss returns absent")
    (test.assert-i64-eq
      absent-slot-before
      absent-slot-after
      "active triple find miss leaves cache unchanged")
    (test.assert-i64-eq
      table-before
      table-after
      "active triple find miss does not insert")
    (test.assert-true (> triple-record 0) "triple record round-trips")
    (test.assert-i64-eq
      cleared-slot
      0
      "reset clears the active triple cache slot")
    (test.assert-i64-eq
      after-reset-find
      -1
      "find misses after reset without inserting")
    (test.assert-i64-eq after-reset-len 0 "find miss leaves reset table empty")))