;; Focused ownership, reset, and growth coverage for session-owned syntax ids.
(import stdlib.iterator)
(import compiler_intern as ci)
(import compiler_intern_state as cis)
(import stdlib.test)
(import compiler_allocation_profile as allocation_profile)
(import stdlib.arena)
(import stdlib.string)
(import compiler_str_cat as str_cat)

(unsafe
  (extern (tl_arena_poison_enable) : unit (:safe)))

;; Layout queries need the struct names unqualified. Lint does not count a use
;; inside `(type ...)`.
;; lint-allow: unused-import
(import compiler_intern_state.InternFreshLocalIdentity)

;; lint-allow: unused-import
(import compiler_intern_state.InternTemplateSourceIdentity)

;; lint-allow: unused-import
(import compiler_intern_state.InternLowerPrivateIdentity)
(import compiler_intern_tests as intern_tests)

;; Moved from compiler_intern_state.tl: test-only session inspection adapters.
(define (intern-lower-private-identity-size) : i64
  (comptime (size-of (type InternLowerPrivateIdentity))))

(define (intern-source-name-session-structural-table-len
  [session : (& session ci.InternSourceNameSession)]) : i64
  (unsafe
    (__tl-project-field
      (deref
        (ptr-cast
          (__tl_array-data
            (deref
              (int->ptr session.core-address : (Ptr ci.CompilerInternCore))).structural-table-cell)
          : (Ptr ci.InternStructuralTable)))
      len)))

(define (intern-structural-session-kind-count
  [handle : cis.InternStructuralSessionHandle]
  [kind : i64]) : i64
  (if (or
    (not (cis.intern-structural-session-valid? handle))
    (not (ci.intern-structural-kind-valid? kind)))
    0
    (let
      [session : ci.InternSourceNameSession
        (cis.intern-structural-session-handle-session handle)]
      [count : i64 0]
      (for [index
        (iterator.range
          0
          (intern-source-name-session-structural-table-len (& session)))]
        (if (=
          (cast
            (ci.intern-source-name-session-structural-table-entry
              (& session)
              index).kind
            : i64)
          kind)
          (+= count 1)
          unit))
      count)))

(define (intern-structural-session-lower-private-record-for-raw
  [handle : cis.InternStructuralSessionHandle]
  [raw : i64]) : cis.InternMaybeLowerPrivateRecord
  (cis.intern-structural-session-lower-private-record
    handle
    (cis.InternLowerPrivateIdentity raw)))

;; Moved from compiler_intern.tl: raw byte read for lookup image snapshots.
(defmacro (intern-active-u8-ref [address : Expr] [index : Expr]) : u8
  `(unsafe
    (ptr-read (ptr-offset (int->ptr ,address : (Ptr u8)) ,index))))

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
          6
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
      (intern-structural-session-kind-count
        session
        (ci.intern-structural-kind-fresh-local))
      limit
      "fresh-local kind count includes every growth insertion")
    (test.assert-i64-eq
      (intern-structural-session-kind-count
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
      (intern_tests.intern-structural-record-slot-bytes)
      (+ 36 (comptime (size-of (type String))))
      "each reserved structural record slot accounts for 36 scalar bytes plus inline String")
    (test.assert-true
      (>=
        (intern-structural-session-record-reserved-bytes session)
        (* limit (intern_tests.intern-structural-record-slot-bytes)))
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
      [table
        (&
          (array-ref
            (array-ref (array-ref ci.intern-core-slots session.core-slot) 0).structural-table-cell
            0))]
      (array-ref table.entries (cis.intern-structural-session-key-index key)).middle)
    (ci.tl_oob_abort)))

(define (intern-structural-session-record-count
  [handle : cis.InternStructuralSessionHandle]) : i64
  (if (not (cis.intern-structural-session-valid? handle))
    0
    (let
      [session : ci.InternSourceNameSession
        (cis.intern-structural-session-handle-session handle)]
      [table
        (&
          (array-ref
            (array-ref (array-ref ci.intern-core-slots session.core-slot) 0).structural-table-cell
            0))]
      table.len)))

(define (intern-structural-session-record-capacity
  [handle : cis.InternStructuralSessionHandle]) : i64
  (if (not (cis.intern-structural-session-valid? handle))
    0
    (let
      [session : ci.InternSourceNameSession
        (cis.intern-structural-session-handle-session handle)]
      [table
        (&
          (array-ref
            (array-ref (array-ref ci.intern-core-slots session.core-slot) 0).structural-table-cell
            0))]
      (array-length table.entries))))

(define (intern-structural-session-record-reserved-bytes
  [handle : cis.InternStructuralSessionHandle]) : i64
  (*
    (intern-structural-session-record-capacity handle)
    (intern_tests.intern-structural-record-slot-bytes)))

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
        (cast (intern-active-u8-ref address index) : i64))
      (+= ,cursor 1))))

(define (intern-lookup-image [state : (& state ci.InternCompatState)]) : (__tl_dyn-array
    i64)
  (let
    [core (& (array-ref (array-ref ci.intern-core-slots state.core-slot) 0))]
    [table
      (&
        (array-ref
          (array-ref (array-ref ci.intern-core-slots state.core-slot) 0).structural-table-cell
          0))]
    [image : (__tl_dyn-array i64)
      (__tl_make-array
        i64
        (+
          16
          11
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
          (* (array-length core.table-id-cell) 8)))]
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
        (array-ref
          (array-ref ci.intern-core-slots ci.intern-active-core-slot)
          0)
        active-structural-first-raw))
    (+= cursor 1)
    (set!
      (array-ref image cursor)
      (__tl-project-field
        (array-ref
          (array-ref ci.intern-core-slots ci.intern-active-core-slot)
          0)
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
    (set! (array-ref image cursor) state.reset-generation)
    (+= cursor 1)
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
      (__tl-project-field
        (array-ref (array-ref ci.intern-core-slots state.core-slot) 0)
        persistent-arena)]
    [table
      (&
        (array-ref
          (array-ref (array-ref ci.intern-core-slots state.core-slot) 0).structural-table-cell
          0))]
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
    [table
      (&
        (array-ref
          (array-ref (array-ref ci.intern-core-slots state.core-slot) 0).structural-table-cell
          0))]
    [bucket : i64
      (intern_tests.intern-structural-table-first-slot
        table
        (ci.intern-structural-kind-triple)
        left
        middle
        right)]
    [other : i64 0]
    (while (not
      (=
        bucket
        (intern_tests.intern-structural-table-first-slot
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
;; enlarged pair/triple fast caches; non-active sessions stay on their own
;; authoritative table without touching the installed caches. The generic
;; session-key path stays on the authoritative table even when active, so pair
;; records keep non-zero middle ids. Reset clears the cached owner ids and
;; routes fresh active sessions through the cleared caches again.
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
      (array-ref
        (array-ref (array-ref ci.intern-core-slots inactive-state.core-slot) 0).structural-table-cell
        0).len]
    [active-table-lazy-len : i64
      (array-ref
        (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
        0).len]
    [active-pair-lazy-len : i64
      (array-length
        (array-ref
          (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
          0).pair-fast-cache)]
    [active-triple-lazy-len : i64
      (array-length
        (array-ref
          (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
          0).triple-fast-cache)]
    [active-pair-lazy-addr : u64
      (__tl-project-field
        (array-ref
          (array-ref ci.intern-core-slots ci.intern-active-core-slot)
          0)
        active-structural-pair-fast-cache-address)]
    [active-triple-lazy-addr : u64
      (__tl-project-field
        (array-ref
          (array-ref ci.intern-core-slots ci.intern-active-core-slot)
          0)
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
      (array-ref
        (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
        0).len]
    [active-key-pair-len : i64
      (array-length
        (array-ref
          (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
          0).pair-fast-cache)]
    [active-key-triple-len : i64
      (array-length
        (array-ref
          (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
          0).triple-fast-cache)]
    [active-key-pair-addr : u64
      (__tl-project-field
        (array-ref
          (array-ref ci.intern-core-slots ci.intern-active-core-slot)
          0)
        active-structural-pair-fast-cache-address)]
    [active-key-triple-addr : u64
      (__tl-project-field
        (array-ref
          (array-ref ci.intern-core-slots ci.intern-active-core-slot)
          0)
        active-structural-triple-fast-cache-address)]
    ;; Active session composite helpers populate the installed enlarged caches.
    [active-pair : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-pair-key
          active-session
          left
          right))]
    [active-pair-len : i64
      (array-ref
        (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
        0).len]
    [active-pair-cache-len : i64
      (array-length
        (array-ref
          (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
          0).pair-fast-cache)]
    [active-pair-addr : u64
      (__tl-project-field
        (array-ref
          (array-ref ci.intern-core-slots ci.intern-active-core-slot)
          0)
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
      (array-ref
        (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
        0).len]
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
      (array-ref
        (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
        0).len]
    [active-triple : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-triple-key
          active-session
          left
          middle
          right))]
    [active-triple-len : i64
      (array-ref
        (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
        0).len]
    [active-triple-cache-len : i64
      (array-length
        (array-ref
          (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
          0).triple-fast-cache)]
    [active-triple-addr : u64
      (__tl-project-field
        (array-ref
          (array-ref ci.intern-core-slots ci.intern-active-core-slot)
          0)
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
      (array-ref
        (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
        0).len]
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
      (array-ref
        (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
        0).len]
    [active-table-used-len : i64
      (array-ref
        (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
        0).len]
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
    [fresh-table-len : i64
      (array-ref
        (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
        0).len]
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
      (array-ref
        (array-ref (array-ref ci.intern-core-slots inactive-state.core-slot) 0).structural-table-cell
        0).len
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
      0
      "active session-key does not install the pair cache")
    (test.assert-i64-eq
      active-key-triple-len
      0
      "active session-key does not install the triple cache")
    (test.assert-true
      (= active-key-pair-addr (cast 0 : u64))
      "active session-key leaves the pair cache address lazy")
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

(define (intern-state-triple-set-mate
  [left : i64]
  [middle : i64]
  [right : i64]
  [start : i64]) : i64
  (let
    [want : i64 (ci.intern-structural-triple-fast-cache-base left middle right)]
    [candidate : i64 start]
    (while (!=
      (ci.intern-structural-triple-fast-cache-base left middle candidate)
      want)
      (+= candidate 1))
    candidate))

;; Verify 2-way triple fast-cache hits/evictions, active find-composite-triple-raw
;; fast hits on both ways, inactive-session bypass, reset invalidation, and
;; generic session-key hits/reset.
(test
  compiler-intern-two-way-triple-find-and-session-key
  (let
    [saved : ci.InternCompatState (ci.intern-compat-state-capture-active)]
    [active-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [inactive-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [left : i64 2027]
    [middle : i64 3037]
    [right-a : i64 4001]
    [right-b : i64
      (intern-state-triple-set-mate left middle right-a (+ right-a 1))]
    [right-c : i64
      (intern-state-triple-set-mate left middle right-a (+ right-b 1))]
    [triple-base : i64
      (ci.intern-structural-triple-fast-cache-base left middle right-a)]
    [_inactive-reset : unit
      (ci.intern-compat-state-reset! (&mut inactive-state))]
    [_install : unit (ci.intern-compat-state-install! (& active-state))]
    [_active-reset : unit (ci.intern-compat-state-reset! (&mut active-state))]
    [active-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& active-state))]
    [inactive-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& inactive-state))]
    ;; Populate two same-set triples on the active session (way 0 and way 1).
    [t-a : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-triple-key
          active-session
          left
          middle
          right-a))]
    [t-b : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-triple-key
          active-session
          left
          middle
          right-b))]
    [triple-addr : u64
      (__tl-project-field
        (array-ref
          (array-ref ci.intern-core-slots ci.intern-active-core-slot)
          0)
        active-structural-triple-fast-cache-address)]
    [way0-ab : i64 (ci.intern-active-i64-ref triple-addr (+ triple-base 3))]
    [way1-ab : i64 (ci.intern-active-i64-ref triple-addr (+ triple-base 7))]
    ;; Both ways hit via active find-composite-triple-raw and composite-triple-key.
    [find-a : i64
      (cis.intern-structural-session-find-composite-triple-raw
        active-session
        left
        middle
        right-a)]
    [find-b : i64
      (cis.intern-structural-session-find-composite-triple-raw
        active-session
        left
        middle
        right-b)]
    ;; Inactive session bypasses the active triple fast-cache cleanly.
    [inactive-miss-a : i64
      (cis.intern-structural-session-find-composite-triple-raw
        inactive-session
        left
        middle
        right-a)]
    [inactive-t-a : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-triple-key
          inactive-session
          left
          middle
          right-a))]
    [inactive-find-a : i64
      (cis.intern-structural-session-find-composite-triple-raw
        inactive-session
        left
        middle
        right-a)]
    ;; Third same-set triple evicts oldest way (`t-a`) while keeping `t-b`.
    [t-c : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-triple-key
          active-session
          left
          middle
          right-c))]
    [way0-bc : i64 (ci.intern-active-i64-ref triple-addr (+ triple-base 3))]
    [way1-bc : i64 (ci.intern-active-i64-ref triple-addr (+ triple-base 7))]
    ;; Evicted `t-a` still resolves via authoritative fallback on find and key.
    [find-a-after-evict : i64
      (cis.intern-structural-session-find-composite-triple-raw
        active-session
        left
        middle
        right-a)]
    [t-a-rehit : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-triple-key
          active-session
          left
          middle
          right-a))]
    [len-after-triples : i64
      (array-ref
        (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
        0).len]
    ;; Generic session-key hits remain canonical and distinct across kinds.
    [gen-a : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          active-session
          (ci.intern-structural-kind-macro-local)
          11
          22
          33))]
    [gen-a-hit : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          active-session
          (ci.intern-structural-kind-macro-local)
          11
          22
          33))]
    [gen-b : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          active-session
          (ci.intern-structural-kind-arena-phase)
          11
          22
          33))]
    [len-after-generic : i64
      (array-ref
        (array-ref (array-ref ci.intern-core-slots active-state.core-slot) 0).structural-table-cell
        0).len]
    ;; Reset invalidates active cache entries and mints fresh distinct ids.
    [_reset : unit (ci.intern-compat-state-reset! (&mut active-state))]
    [stale-valid? : bool (cis.intern-structural-session-valid? active-session)]
    [way0-cleared : i64
      (ci.intern-active-i64-ref triple-addr (+ triple-base 3))]
    [way1-cleared : i64
      (ci.intern-active-i64-ref triple-addr (+ triple-base 7))]
    [fresh-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& active-state))]
    [find-a-after-reset : i64
      (cis.intern-structural-session-find-composite-triple-raw
        fresh-session
        left
        middle
        right-a)]
    [gen-a-after-reset : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-key
          fresh-session
          (ci.intern-structural-kind-macro-local)
          11
          22
          33))]
    (ci.intern-compat-state-install! (& saved))
    (test.assert-i64-eq way0-ab t-b "2-way triple way 0 holds newest entry")
    (test.assert-i64-eq way1-ab t-a "2-way triple way 1 holds previous entry")
    (test.assert-i64-eq
      find-a
      t-a
      "active find-composite-triple-raw hits way 1")
    (test.assert-i64-eq
      find-b
      t-b
      "active find-composite-triple-raw hits way 0")
    (test.assert-i64-eq
      inactive-miss-a
      -1
      "inactive session find bypasses active triple fast-cache on miss")
    (test.assert-false
      (= inactive-t-a t-a)
      "inactive session mints its own distinct triple id")
    (test.assert-i64-eq
      inactive-find-a
      inactive-t-a
      "inactive session find resolves its own authoritative triple")
    (test.assert-i64-eq
      way0-bc
      t-c
      "third same-set triple publishes into way 0")
    (test.assert-i64-eq
      way1-bc
      t-b
      "third same-set triple shifts previous way 0 into way 1")
    (test.assert-i64-eq
      find-a-after-evict
      t-a
      "evicted triple still resolves through authoritative probe")
    (test.assert-i64-eq
      t-a-rehit
      t-a
      "re-interning evicted triple returns canonical id")
    (test.assert-i64-eq
      len-after-triples
      3
      "triple hits and evictions do not duplicate table records")
    (test.assert-i64-eq
      gen-a-hit
      gen-a
      "generic session-key hit returns canonical id")
    (test.assert-false
      (= gen-a gen-b)
      "generic session-key distinguishes kinds with identical components")
    (test.assert-i64-eq
      len-after-generic
      5
      "generic session-key hit does not duplicate table records")
    (test.assert-false stale-valid? "reset invalidates previous active session")
    (test.assert-i64-eq way0-cleared 0 "reset clears triple fast-cache way 0")
    (test.assert-i64-eq way1-cleared 0 "reset clears triple fast-cache way 1")
    (test.assert-i64-eq
      find-a-after-reset
      -1
      "fresh session find misses cleared triple after reset")
    (test.assert-false
      (= gen-a-after-reset gen-a)
      "fresh session generic key mints a new owner id after reset")))

;; Verify 2-way pair FIFO eviction (way 1 never pins) and template-source
;; fast-cache hit, eviction, reset, and inactive-session isolation.
(test
  compiler-intern-pair-fifo-and-template-source-cache
  (let
    [saved : ci.InternCompatState (ci.intern-compat-state-capture-active)]
    [active-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [inactive-state : ci.InternCompatState (ci.intern-compat-state-new)]
    [left : i64 2029]
    [right-a : i64 5003]
    [pair-base : i64 (ci.intern-structural-pair-fast-cache-base left right-a)]
    [right-b : i64 (+ right-a 1)]
    [_find-b : unit
      (while (!=
        (ci.intern-structural-pair-fast-cache-base left right-b)
        pair-base)
        (+= right-b 1))]
    [right-c : i64 (+ right-b 1)]
    [_find-c : unit
      (while (!=
        (ci.intern-structural-pair-fast-cache-base left right-c)
        pair-base)
        (+= right-c 1))]
    [_inactive-reset : unit
      (ci.intern-compat-state-reset! (&mut inactive-state))]
    [_install : unit (ci.intern-compat-state-install! (& active-state))]
    [_active-reset : unit (ci.intern-compat-state-reset! (&mut active-state))]
    [active-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& active-state))]
    [inactive-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& inactive-state))]
    [p-a : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-pair-key
          active-session
          left
          right-a))]
    [p-b : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-pair-key
          active-session
          left
          right-b))]
    [p-c : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-pair-key
          active-session
          left
          right-c))]
    [pair-addr : u64
      (__tl-project-field
        (array-ref
          (array-ref ci.intern-core-slots ci.intern-active-core-slot)
          0)
        active-structural-pair-fast-cache-address)]
    [way0-bc : i64 (ci.intern-active-i64-ref pair-addr (+ pair-base 2))]
    [way1-bc : i64 (ci.intern-active-i64-ref pair-addr (+ pair-base 6))]
    [p-a-refill : i64
      (cis.intern-structural-key-raw
        (cis.intern-structural-session-composite-pair-key
          active-session
          left
          right-a))]
    [way0-ca : i64 (ci.intern-active-i64-ref pair-addr (+ pair-base 2))]
    [way1-ca : i64 (ci.intern-active-i64-ref pair-addr (+ pair-base 6))]
    [ts-a : i64
      (cis.intern-template-source-identity-raw
        (cis.intern-structural-session-template-source-identity
          active-session
          17))]
    [ts-a-hit : i64
      (cis.intern-template-source-identity-raw
        (cis.intern-structural-session-template-source-identity
          active-session
          17))]
    [ts-inactive : i64
      (cis.intern-template-source-identity-raw
        (cis.intern-structural-session-template-source-identity
          inactive-session
          17))]
    [ts-decoded : i64
      (cis.intern-structural-session-template-source-name-id-or
        active-session
        ts-a
        -1)]
    [_reset : unit (ci.intern-compat-state-reset! (&mut active-state))]
    [fresh-session : cis.InternStructuralSessionHandle
      (intern-identity-test-session (& active-state))]
    [ts-a-after-reset : i64
      (cis.intern-template-source-identity-raw
        (cis.intern-structural-session-template-source-identity
          fresh-session
          17))]
    (ci.intern-compat-state-install! (& saved))
    (test.assert-i64-eq way0-bc p-c "pair FIFO places newest entry in way 0")
    (test.assert-i64-eq way1-bc p-b "pair FIFO shifts prior way 0 into way 1")
    (test.assert-i64-eq p-a-refill p-a "evicted pair refills canonical id")
    (test.assert-i64-eq way0-ca p-a "refilled pair enters way 0")
    (test.assert-i64-eq way1-ca p-c "refill shifts prior way 0 into way 1")
    (test.assert-i64-eq ts-a-hit ts-a "template-source fast cache hits")
    (test.assert-false
      (= ts-inactive ts-a)
      "inactive session template-source bypasses active cache")
    (test.assert-i64-eq
      ts-decoded
      17
      "template-source record decodes source id")
    (test.assert-false
      (= ts-a-after-reset ts-a)
      "reset invalidates template-source fast cache")))