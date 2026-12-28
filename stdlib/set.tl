;# Generated hash set modules (collections v1).
;#
;# `(set T)` emits a module-scoped hash set. Import each instantiation with an
;# alias when more than one set type is used:
;#
;# ```typelisp
;# (import stdlib.set)
;# (import (set.set i64) as iset)
;#
;# (define (main) : i64
;#   (let
;#     [s : iset.Set (iset.new)]
;#     (begin
;#       (iset.insert! s 10)
;#       (if (iset.contains? (& s) 10)
;#         (iset.len (& s))
;#         0))))
;# ```
;#
;# Public bang mutators take a caller-owned storage place and expand to an
;# explicit `&mut` call to their `*-ref!` helper. Readers take `&`. Iteration is
;# deterministic bucket order for a fixed table state. It is not insertion
;# order, and it can change after resize/rehash. Walk by starting at
;# `(next-occupied (& set) 0)`, advancing with `(+ index 1)`, and reading each
;# key with `entry-at`.
(cfg test (import stdlib.clone))
(import stdlib.comptime)
(import stdlib.hashmap)

;: Emit a generated hash set module for key type `T`.
;:
;: `String` and `i64` keys share one open-addressing template. String keys
;: additionally get byte hashing, borrowed `(& str)` lookup/removal entry points
;: and set-owned key copies. Other keys use `hash.inline-hash` and
;: `eq.inline-eq`, so a nominal key uses its owner's
;: `hash-<kebab-name>` and `eq-<kebab-name>` hooks and its fields are never
;: reflected here. Such keys also get borrowed `(& T)` `contains-borrowed?` and
;: `remove-borrowed!` entry points and set-owned `clone.deep` key copies.
(defmacro (set [T : type]) : Module
  (let
    [type-key-name : String (type-key T)]
    [module-name-text : String
      (comptime.string-append "stdlib.set.generated." type-key-name)]
    [module-name : comptime.Expr (comptime.expr-var module-name-text)]
    [insert-helper-name : comptime.Expr
      (comptime.expr-string
        (comptime.string-append module-name-text ".insert-ref!"))]
    [remove-helper-name : comptime.Expr
      (comptime.expr-string
        (comptime.string-append module-name-text ".remove-ref!"))]
    [remove-borrowed-helper-name : comptime.Expr
      (comptime.expr-string
        (comptime.string-append module-name-text ".remove-borrowed-ref!"))]
    [scalar? : bool (string-eq type-key-name "i64")]
    [borrowed? : bool
      (if scalar?
        false
        (not (string-eq (type-kind T) "unit")))]
    [key-arg : comptime.Expr
      (if borrowed?
        `(& key)
        `key)]
    [query-type : comptime.Expr
      (if borrowed?
        (if (string-eq type-key-name "String")
          `(& key str)
          `(& key ,T))
        T)]
    [probe-name : comptime.Expr
      (if borrowed?
        `probe-borrowed
        `probe)]
    [probe-from-name : comptime.Expr
      (if borrowed?
        `probe-borrowed-from
        `probe-from)]
    [string-api : comptime.Expr
      (if (string-eq type-key-name "String")
        `(begin
          (define (key-length [key : (& key str)]) : i64
            (__tl_string_length key))
          (define (key-ref [key : (& key str)] [index : i64]) : char
            (__tl_string_ref key index))
          (define (key-eq-borrowed?
            [left : (& left str)]
            [right : (& right str)]) : bool
            (key-eq? left right)))
        `(begin))]
    [borrowed-api : comptime.Expr
      (if borrowed?
        `(begin
          (define (contains-borrowed? [s : (& Set)] [key : ,query-type]) : bool
            (>= (find-index s key) 0))
          (define (remove-borrowed-ref! [s : (&mut Set)] [key : ,query-type]) : unit
            (remove-key! s key)
            unit)
          (defmacro (remove-borrowed! [place : Expr] [key : Expr]) : unit
            (expr-mut-call1 (expr-var ,remove-borrowed-helper-name) place key)))
        `(begin))]
    [slot-deleted? : comptime.Expr
      (if scalar?
        `(!= (__tl-project-field-name (array-ref s.slots index) "key") 0)
        `(match (__tl-project-field-name (array-ref s.slots index) "state")
          [GeneratedHashmapSlotState.Tombstone true]
          [_ false]))]
    [clear-slot : comptime.Expr
      (if scalar?
        `(__tl-project-set-field-name (array-ref s.slots i) "key" 0)
        `(__tl-project-set-field-name
          (array-ref s.slots i)
          "state"
          (GeneratedHashmapSlotState.Empty)))]
    [store : comptime.Expr
      (if scalar?
        `(publish-occupied!
          (&mut s.slots)
          index
          (if (< index (bucket-count cap))
            key
            1)
          unit)
        `(publish-occupied! (&mut s.slots) index key unit hash))]
    (if (type-cleanup-owning? T)
      (comptime.comptime-error
        (comptime.string-append
          "set: unsupported cleanup-owning key "
          type-key-name))
      unit)
    `(begin
      (module ,module-name)
      (stdlib.hashmap.table ,(comptime.type-expr T) unit)
      ,string-api
      (define (new) : Set
        (with-capacity 8))
      (define (capacity [s : (& Set)]) : i64
        (__tl_array-length s.slots))
      (define (capacity-mut [s : (& Set)]) : i64
        (capacity s))
      (define (needs-grow? [s : (&mut Set)]) : bool
        (> (* (+ s.len s.deleted 1) 4) (* (bucket-count (capacity s)) 3)))
      (define (grow [s : (&mut Set)]) : unit
        (rehash! s false))
      (define (next-index [index : i64] [capacity : i64]) : i64
        (if (>= (+ index 1) capacity)
          0
          (+ index 1)))
      (define (bucket-index [hash : i64] [capacity : i64]) : i64
        (slot-index hash (- (bucket-count capacity) 1)))
      (define (,probe-from-name
        [s : (& Set)]
        [capacity : i64]
        [key : ,query-type]
        [hash : i64]
        [index : i64]
        [seen : i64]
        [first-tombstone : i64]) : Probe
        (probe-slots
          (& s.slots)
          (bucket-count capacity)
          key
          hash
          index
          seen
          first-tombstone))
      (define (,probe-name
        [s : (& Set)]
        [capacity : i64]
        [key : ,query-type]
        [hash : i64]) : Probe
        (,probe-from-name s capacity key hash (bucket-index hash capacity) 0 -1))
      (define (contains? [s : (& Set)] [key : ,T]) : bool
        (>= (find-index s ,key-arg) 0))
      (define (insert-ref! [s : (&mut Set)] [key : ,T]) : unit
        (if (needs-grow? s)
          (let
            [compact? : bool
              (and (> s.deleted 0) (<= (* s.len 2) (bucket-count (capacity s))))]
            (if (and compact? (= s.len 0))
              (let
                [i : i64 0]
                (while (< i (capacity s))
                  ,clear-slot
                  (+= i 1))
                (set! s.deleted 0))
              (rehash! s compact?)))
          unit)
        (let
          [hash : i64 (hash-key ,key-arg)]
          [cap : i64 (capacity s)]
          (match (,probe-name s cap ,key-arg hash)
            [(Probe.Found _) unit]
            [(Probe.Absent index)
              (if ,slot-deleted?
                (set! s.deleted (- s.deleted 1))
                unit)
              ,store
              (set! s.len (+ s.len 1))]
            [Probe.Full
              (grow s)
              (insert-ref! s key)])))
      (define (remove-ref! [s : (&mut Set)] [key : ,T]) : unit
        (remove-key! s ,key-arg)
        unit)
      (define (entry-key-or [entry : Entry] [fallback : ,T]) : ,T
        (match entry
          [(Entry.Some key) key]
          [Entry.None fallback]))
      (defmacro (insert! [place : Expr] [key : Expr]) : unit
        (expr-mut-call1 (expr-var ,insert-helper-name) place key))
      (defmacro (remove! [place : Expr] [key : Expr]) : unit
        (expr-mut-call1 (expr-var ,remove-helper-name) place key))
      ,borrowed-api)))

;; Inline test coverage.
(cfg test (import stdlib.eq))
(cfg test (import stdlib.hash))
(cfg test (import stdlib.test))
(cfg test (import (set String) as strset))
(cfg test (import (set i64) as i64set))
(cfg test (import (set i64) as i64set_again))

(cfg
  test
  (define (set-test-string-entry-len-or [entry : strset.Entry] [fallback : i64]) : i64
    (let
      [value : String (strset.entry-key-or entry "")]
      (if (__tl_string_eq value "")
        fallback
        (__tl_string_length (& value))))))

(cfg
  test
  (test
    set-string-module-family
    (begin
      ;; String key family: duplicate insert, borrowed contains/remove, forced
      ;; bucket collision at capacity 4, tombstone reuse, and resize.
      (let
        [borrowed-key : String "alpha"]
        [s : strset.Set (strset.with-capacity 4)]
        (strset.insert! s "alpha")
        (strset.insert! s "alpha")
        (test.assert-i64-eq
          (strset.len (& s))
          1
          "duplicate String insert is idempotent")
        (test.assert-true
          (strset.contains-borrowed? (& s) (& borrowed-key))
          "borrowed String contains finds owned key")
        (strset.insert! s "a")
        (strset.insert! s "e")
        (test.assert-true
          (strset.contains? (& s) "e")
          "String collision chain lookup")
        (strset.remove! s "a")
        (test.assert-false
          (strset.contains? (& s) "a")
          "String remove tombstones key")
        (test.assert-true
          (strset.contains? (& s) "e")
          "String tombstone preserves later collision")
        (strset.insert! s "i")
        (test.assert-true
          (strset.contains? (& s) "i")
          "String insert reuses tombstone slot")
        (strset.remove-borrowed! s (& borrowed-key))
        (test.assert-false
          (strset.contains-borrowed? (& s) (& borrowed-key))
          "borrowed String remove removes key")
        (let
          [len-before-missing : i64 (strset.len (& s))]
          (strset.remove! s "missing")
          (test.assert-i64-eq
            (strset.len (& s))
            len-before-missing
            "missing String remove is no-op"))
        (strset.insert! s "one")
        (strset.insert! s "two")
        (strset.insert! s "three")
        (test.assert-true
          (> (strset.capacity (& s)) 4)
          "String set grows and rehashes")
        (test.assert-true
          (strset.contains? (& s) "e")
          "String set keeps old key after resize")
        (let
          [iter-index : i64 (strset.next-occupied (& s) 0)]
          [iter-count : i64 0]
          [iter-monotonic : bool true]
          (while (< iter-index (strset.capacity (& s)))
            (let
              [next : i64 (strset.next-occupied (& s) (+ iter-index 1))]
              (set! iter-count (+ iter-count 1))
              (if (> next iter-index)
                unit
                (set! iter-monotonic false))
              (set! iter-index next)))
          (test.assert-i64-eq
            iter-count
            (strset.len (& s))
            "String set iteration visits every key")
          (test.assert-true
            iter-monotonic
            "String set iteration is ascending bucket order"))
        (test.assert-true
          (>
            (set-test-string-entry-len-or
              (strset.entry-at (& s) (strset.next-occupied (& s) 0))
              -1)
            0)
          "String set entry-at returns a live key")
        unit))))

(cfg
  test
  (test
    set-i64-module-family
    (begin
      ;; i64 key family: same-bucket collisions, tombstone correctness, duplicate
      ;; insert, missing remove, resize, bucket-order iteration, and duplicate
      ;; `(set i64)` requests sharing one generated nominal Set.
      (let
        [s : i64set.Set (i64set.with-capacity 4)]
        [initial-capacity : i64 (i64set.capacity (& s))]
        (i64set.insert! s 1)
        (i64set.insert! s 5)
        (i64set.insert! s 1)
        (test.assert-i64-eq
          (i64set.len (& s))
          2
          "duplicate i64 insert is idempotent")
        (test.assert-true (i64set.contains? (& s) 5) "i64 collision lookup")
        (i64set.remove! s 1)
        (test.assert-false
          (i64set.contains? (& s) 1)
          "i64 remove tombstones key")
        (test.assert-true
          (i64set.contains? (& s) 5)
          "i64 tombstone preserves later collision")
        (i64set.insert! s 9)
        (test.assert-true
          (i64set.contains? (& s) 9)
          "i64 tombstone slot reused")
        (let
          [len-before-missing : i64 (i64set.len (& s))]
          [sum-before-growth : i64 0]
          [sum-index : i64 (i64set.next-occupied (& s) 0)]
          (while (< sum-index (i64set.capacity (& s)))
            (set!
              sum-before-growth
              (+
                sum-before-growth
                (i64set.entry-key-or (i64set.entry-at (& s) sum-index) 0)))
            (set! sum-index (i64set.next-occupied (& s) (+ sum-index 1))))
          (i64set.remove! s 999)
          (test.assert-i64-eq
            (i64set.len (& s))
            len-before-missing
            "missing i64 remove is no-op")
          (test.assert-i64-eq
            sum-before-growth
            14
            "i64 set iteration exposes live keys"))
        (i64set.insert! s 10)
        (i64set.insert! s 11)
        (i64set.insert! s 12)
        (test.assert-true
          (> (i64set.capacity (& s)) initial-capacity)
          "i64 set grows and rehashes")
        (let
          [iter-index : i64 (i64set.next-occupied (& s) 0)]
          [iter-count : i64 0]
          (while (< iter-index (i64set.capacity (& s)))
            (set! iter-count (+ iter-count 1))
            (set! iter-index (i64set.next-occupied (& s) (+ iter-index 1))))
          (test.assert-i64-eq
            iter-count
            (i64set.len (& s))
            "i64 set iteration visits every key"))
        (test.assert-i64-eq
          (i64set_again.len (& s))
          (i64set.len (& s))
          "duplicate set macro requests share the generated type")
        unit))))

;: Nominal key fixture with generated owner equality and hash hooks.
(cfg
  test
  (defstruct SetTestKey
    (id i64)
    (label String)))

(cfg test (stdlib.clone.gen-clone SetTestKey))

(cfg test (stdlib.eq.gen SetTestKey))

(cfg test (stdlib.hash.gen SetTestKey))

(cfg test (import (set SetTestKey) as keyset))

(cfg
  test
  (test
    set-nominal-key-owner-hooks
    (let
      [s : keyset.Set (keyset.with-capacity 2)]
      [one-again : SetTestKey (SetTestKey 1 "one")]
      [two : SetTestKey (SetTestKey 2 "two")]
      [three : SetTestKey (SetTestKey 3 "three")]
      [id-sum : i64 0]
      (keyset.insert! s (SetTestKey 1 "one"))
      (keyset.insert! s (SetTestKey 2 "two"))
      (keyset.insert! s (SetTestKey 1 "one"))
      (test.assert-i64-eq
        (keyset.len (& s))
        2
        "equal nominal insert is idempotent")
      (test.assert-true
        (keyset.contains-borrowed? (& s) (& one-again))
        "distinct equal key is found through the owner hooks")
      (test.assert-false
        (keyset.contains-borrowed? (& s) (& three))
        "absent key is not found")
      (keyset.insert! s (SetTestKey 3 "three"))
      (test.assert-i64-eq (keyset.len (& s)) 3 "nominal set grows")
      (test.assert-true
        (keyset.contains? (& s) (SetTestKey 3 "three"))
        "owned lookup after growth")
      (keyset.remove-borrowed! s (& two))
      (test.assert-false
        (keyset.contains-borrowed? (& s) (& two))
        "borrowed remove tombstones the key")
      (test.assert-true
        (keyset.contains-borrowed? (& s) (& three))
        "remove keeps the other keys")
      (let
        [index : i64 (keyset.next-occupied (& s) 0)]
        (while (< index (keyset.capacity (& s)))
          (match (keyset.entry-at (& s) index)
            [(keyset.Entry.Some key) (+= id-sum key.id)]
            [keyset.Entry.None unit])
          (set! index (keyset.next-occupied (& s) (+ index 1)))))
      (test.assert-i64-eq id-sum 4 "bucket iteration sees the live keys"))))