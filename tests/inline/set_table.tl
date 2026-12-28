(import stdlib.debug)
(import stdlib.format)
(import stdlib.iterator)
(import stdlib.set)
(import stdlib.string)
(import stdlib.test)
(import (set.set i64) as ints)
(import (set.set String) as strings)

(test
  set-generated-helpers
  (let
    [a : String "ab"]
    [b : String "aa"]
    (test.assert-true (strings.key-eq-borrowed? (& a) (& a)) "equal bytes")
    (test.assert-false (strings.key-eq-borrowed? (& a) (& b)) "different bytes")
    (test.assert-i64-eq (strings.key-length (& a)) 2 "key length")
    (test.assert-i64-eq (cast (strings.key-ref (& a) 1) : i64) 98 "key byte")
    (test.assert-i64-eq (ints.next-index 41 64) 42 "advance")
    (test.assert-i64-eq (ints.next-index 63 64) 0 "wrap")
    (test.assert-i64-eq (ints.insert-slot 3 6) 3 "use tombstone")
    (test.assert-i64-eq (strings.insert-slot -1 6) 6 "use empty slot")
    (test.assert-i64-eq (ints.hash-normalize -1) 2147483646 "negative hash")
    (test.assert-i64-eq (strings.hash-normalize 2147483647) 0 "modulus")))

(test
  set-probe-from-sentinel-slots
  (let
    [s : ints.Set (ints.new)]
    [cap : i64 (ints.capacity (& s))]
    [minimum : i64 (- -9223372036854775807 1)]
    [start : i64 (- cap 2)]
    (ints.insert! s 0)
    (ints.insert! s minimum)
    (while (< start cap)
      (match (ints.probe-from (& s) cap 1 (ints.hash-key 1) start 0 -1)
        [(ints.Probe.Absent index) (test.assert-i64-eq index 0 "skip markers")]
        [_ (test.assert-true false "presence marker is not a key")])
      (match (ints.probe-from (& s) cap 0 (ints.hash-key 0) start 0 -1)
        [(ints.Probe.Found index) (test.assert-i64-eq index (- cap 2) "zero")]
        [_ (test.assert-true false "missing zero")])
      (match (ints.probe-from
        (& s)
        cap
        minimum
        (ints.hash-key minimum)
        start
        0
        -1)
        [(ints.Probe.Found index)
          (test.assert-i64-eq index (- cap 1) "minimum")]
        [_ (test.assert-true false "missing minimum")])
      (+= start 1))))

(test
  set-deleted-slot-cleanup
  (let
    [s : ints.Set (ints.with-capacity 8)]
    [t : strings.Set (strings.with-capacity 8)]
    [initial : i64 (ints.capacity (& s))]
    [text-initial : i64 (strings.capacity (& t))]
    [i : i64 1]
    (while (<= i 128)
      (when (= i 65) (ints.insert! s 0) (strings.insert! t "keep"))
      (ints.insert! s i)
      (ints.remove! s i)
      (strings.insert! t (string.int->string i))
      (strings.remove! t (string.int->string i))
      (test.assert-true (<= (+ s.len s.deleted) 6) "scalar slots reclaimed")
      (test.assert-true (<= (+ t.len t.deleted) 6) "String slots reclaimed")
      (+= i 1))
    (test.assert-i64-eq (ints.capacity (& s)) initial "bounded scalar capacity")
    (test.assert-i64-eq
      (strings.capacity (& t))
      text-initial
      "bounded String capacity")
    (test.assert-i64-eq (ints.len (& s)) 1 "scalar count")
    (test.assert-i64-eq (strings.len (& t)) 1 "String count")
    (test.assert-true (ints.contains? (& s) 0) "zero survives cleanup")
    (test.assert-true
      (strings.contains? (& t) "keep")
      "String survives cleanup")))

(define (check-probes [s : (& ints.Set)] [key : i64] [index : i64]) : unit
  (let
    [cap : i64 (ints.capacity s)]
    [hash : i64 (ints.hash-key key)]
    [start : i64 (ints.bucket-index hash cap)]
    (match (ints.probe s cap key hash)
      [(ints.Probe.Found found)
        (test.assert-i64-eq found index "probe agrees with iteration")]
      [_ (test.assert-true false "probe missed an occupied key")])
    (match (ints.probe-from s cap key hash start 0 -1)
      [(ints.Probe.Found found)
        (test.assert-i64-eq found index "probe-from agrees with iteration")]
      [_ (test.assert-true false "probe-from missed an occupied key")])))

(test
  set-sentinel-iteration
  (let
    [minimum : i64 (- -9223372036854775807 1)]
    [s : ints.Set (ints.with-capacity 4)]
    [initial : i64 (ints.capacity (& s))]
    (ints.insert! s 0)
    (ints.insert! s minimum)
    (ints.insert! s 0)
    (ints.insert! s -9)
    (ints.insert! s 7)
    (ints.remove! s minimum)
    (ints.remove! s 0)
    (test.assert-false (ints.contains? (& s) minimum) "minimum removed")
    (test.assert-false (ints.contains? (& s) 0) "zero removed")
    (ints.insert! s minimum)
    (ints.insert! s 0)
    (let
      [cap : i64 (ints.capacity (& s))]
      [index : i64 (ints.next-occupied (& s) -1)]
      [visited : i64 0]
      (test.assert-true (> cap initial) "iteration follows growth")
      (test.assert-i64-eq
        index
        (ints.next-occupied (& s) 0)
        "negative start clamps to zero")
      (while (< index cap)
        (match (ints.entry-at (& s) index)
          [(ints.Entry.Some key)
            (check-probes (& s) key index)
            (+=
              visited
              (cond
                [(= key 0) 1]
                [(= key minimum) 2]
                [(= key -9) 4]
                [(= key 7) 8]
                [else 0]))]
          [ints.Entry.None
            (test.assert-true false "iterator stopped at an empty slot")])
        (set! index (ints.next-occupied (& s) (+ index 1))))
      (test.assert-i64-eq (ints.len (& s)) 4 "sentinel cardinality")
      (test.assert-i64-eq visited 15 "each key visited once")
      (test.assert-i64-eq index cap "iteration stops at capacity")
      (test.assert-i64-eq
        (ints.next-occupied (& s) (+ cap 1))
        (+ cap 1)
        "past-end start")
      (test.assert-i64-eq
        (ints.entry-key-or (ints.entry-at (& s) -1) 3)
        3
        "negative entry")
      (test.assert-i64-eq
        (ints.entry-key-or (ints.entry-at (& s) cap) 3)
        3
        "past-end entry"))))

(defstruct Label
  (id i64)
  (text String))

(define clones : i64
  0)

(define (clone-label [key : (& Label)]) : Label
  (+= clones 1)
  (Label key.id (string.copy (& key.text))))

(define (eq-label [left : (& Label)] [right : (& Label)]) : bool
  (= left.id right.id))

(define (hash-label [_key : (& Label)]) : i64
  7)

(import (stdlib.debug.derive Label) as label-debug)
(import (set.set Label) as labels)

(test
  set-borrowed-collisions
  (let
    [s : labels.Set (labels.new)]
    [query : Label (Label 2 "other")]
    [first : Label (Label 1 "other")]
    (set! clones 0)
    (labels.insert! s (Label 1 "gone"))
    (labels.insert! s (Label 2 "original"))
    (labels.remove-borrowed! s (& first))
    (labels.insert! s (Label 2 "duplicate"))
    (test.assert-true
      (labels.contains-borrowed? (& s) (& query))
      "probe past tombstone")
    (test.assert-i64-eq (labels.len (& s)) 1 "equal key after tombstone")
    (test.assert-i64-eq clones 0 "borrowed operations do not clone")
    (labels.insert! s (Label 3 "next"))
    (test.assert-i64-eq s.deleted 0 "reuses first tombstone")
    (labels.remove! s (Label 3 "remove"))
    (labels.grow (&mut s))
    (test.assert-i64-eq clones 1 "growth clones live keys only")
    (test.assert-string-eq
      (format.format "{:?}" s)
      "{Label { id: 2, text: \"original\" }}"
      "Debug reads the surviving key")
    (test.assert-i64-eq clones 1 "Debug borrows the key")
    (match (labels.entry-at (& s) (labels.next-occupied (& s) 0))
      [(labels.Entry.Some key)
        (test.assert-string-eq
          (& key.text)
          "original"
          "first equal key retained")]
      [labels.Entry.None (test.assert-true false "missing key after growth")])
    (test.assert-i64-eq clones 2 "entry-at clones the returned key")))

(defstruct CallbackKey
  (id i64)
  (callback (-> i64 i64)))

(define (increment [value : i64]) : i64
  (+ value 1))

(define (clone-callback-key [key : (& CallbackKey)]) : CallbackKey
  (CallbackKey key.id key.callback))

(define (eq-callback-key [a : (& CallbackKey)] [b : (& CallbackKey)]) : bool
  (= a.id b.id))

(define (hash-callback-key [key : (& CallbackKey)]) : i64
  key.id)

(import (set.set CallbackKey) as callbacks)

(test
  set-nonzeroable-key
  (let
    [s : callbacks.Set (callbacks.new)]
    [key : CallbackKey (CallbackKey 41 increment)]
    (callbacks.insert! s (CallbackKey 41 increment))
    (callbacks.grow (&mut s))
    (test.assert-true
      (callbacks.contains-borrowed? (& s) (& key))
      "after growth")
    (callbacks.remove-borrowed! s (& key))
    (test.assert-false (callbacks.contains-borrowed? (& s) (& key)) "removed")
    (callbacks.insert! s (CallbackKey 41 increment))
    (test.assert-i64-eq s.deleted 0 "reused tombstone")
    (match (callbacks.entry-at (& s) (callbacks.next-occupied (& s) 0))
      [(callbacks.Entry.Some stored)
        (let
          [f : (-> i64 i64) stored.callback]
          (test.assert-i64-eq (f stored.id) 42 "stored callback"))]
      [callbacks.Entry.None (test.assert-true false "missing callback key")])))

(define (probe-code [result : ints.Probe]) : i64
  (match result
    [(ints.Probe.Found index) (+ index 1)]
    [(ints.Probe.Absent index) (- -1 index)]
    [ints.Probe.Full 0]))

(define (expected-probe
  [s : (& ints.Set)]
  [capacity : i64]
  [key : i64]
  [cursor : i64]
  [seen : i64]
  [first : i64]) : ints.Probe
  (when (>= seen capacity) (return (ints.Probe.Full)))
  (let
    [minimum : i64 (- -9223372036854775807 1)]
    [buckets : i64 (- (ints.capacity s) 2)]
    (when
      (or (= key 0) (= key minimum))
      (let
        [marker : i64
          (if (= key 0)
            buckets
            (+ buckets 1))]
        (return
          (if (ints.contains? s key)
            (ints.Probe.Found marker)
            (ints.Probe.Absent marker)))))
    (for [_step (iterator.range seen capacity)]
      (when
        (< cursor buckets)
        (match (ints.entry-at s cursor)
          [(ints.Entry.Some stored)
            (when (= key stored) (return (ints.Probe.Found cursor)))]
          [ints.Entry.None
            (when
              (= (array-ref s.slots cursor).key 0)
              (return
                (ints.Probe.Absent
                  (if (< first 0)
                    cursor
                    first))))
            (when (< first 0) (set! first cursor))]))
      (set! cursor (% (+ cursor 1) capacity)))
    (ints.Probe.Full)))

(define (check-probe-window [s : (& ints.Set)] [key : i64] [capacity : i64]) : unit
  (let
    [hash : i64 (ints.hash-key key)]
    [prior : (Array i64 2) (array -1 4)]
    (for [first prior]
      (for [seen (iterator.range 0 (+ capacity 2))]
        (for [start (iterator.range 0 capacity)]
          (test.assert-i64-eq
            (probe-code (ints.probe-from s capacity key hash start seen first))
            (probe-code (expected-probe s capacity key start seen first))
            "probe cursor, budget and first tombstone"))
        (when
          (>= seen capacity)
          (test.assert-i64-eq
            (probe-code (ints.probe-from s capacity key hash -1 seen first))
            0
            "exhaustion precedes negative index")
          (test.assert-i64-eq
            (probe-code
              (ints.probe-from s capacity key hash (ints.capacity s) seen first))
            0
            "exhaustion precedes past-end index"))))))

(test
  set-small-probe-capacities
  (let
    [s : ints.Set (ints.new)]
    [minimum : i64 (- -9223372036854775807 1)]
    [keys : (Array i64 7)
      (array 1 -1 0 minimum 42 9223372036854775807 (shl 1 48))]
    (for [pass (iterator.range 0 2)]
      (when
        (= pass 1)
        (ints.insert! s 0)
        (ints.insert! s minimum)
        (ints.insert! s 1))
      (for [cap (iterator.range 1 (+ (ints.capacity (& s)) 1))]
        (for [key keys]
          (let
            [hash : i64 (ints.hash-key key)]
            [home : i64 (ints.bucket-index hash cap)]
            (test.assert-true
              (and (>= home 0) (< home cap))
              "home in probe window")
            (test.assert-i64-eq
              (probe-code (ints.probe (& s) cap key hash))
              (probe-code (expected-probe (& s) cap key home 0 -1))
              "probe starts within the caller's capacity")))))))

(define (wrap-key [cap : i64] [after : i64]) : i64
  (let
    [key : i64 (+ after 1)]
    (while (!= (ints.bucket-index (ints.hash-key key) cap) (- cap 3))
      (+= key 1))
    key))

(test
  set-probe-from-windows
  (let
    [minimum : i64 (- -9223372036854775807 1)]
    [cap : i64 (ints.capacity (& (ints.new)))]
    [a : i64 (wrap-key cap 1)]
    [b : i64 (wrap-key cap a)]
    [c : i64 (wrap-key cap b)]
    [keys : (Array i64 6) (array 0 minimum 1 a b c)]
    (for [state (iterator.range 0 64)]
      (let
        [s : ints.Set (ints.new)]
        (for [key keys]
          (ints.insert! s key))
        (for [i (iterator.range 0 6)]
          (when
            (= (bit-and state (shl 1 i)) 0)
            (ints.remove! s (array-ref keys i))))
        (for [i (iterator.range 0 6)]
          (let
            [key : i64 (array-ref keys i)]
            (test.assert-true
              (= (ints.contains? (& s) key) (!= (bit-and state (shl 1 i)) 0))
              "membership after erase")
            (check-probe-window (& s) key cap)
            (check-probe-window (& s) key 6)))))))

(test
  set-probe-borrowed-budget
  (let
    [s : strings.Set (strings.new)]
    [key : String "present"]
    [cap : i64 (strings.capacity (& s))]
    [hash : i64 (strings.hash-key (& key))]
    [home : i64 (strings.bucket-index hash cap)]
    (strings.insert! s "present")
    (match (strings.probe-borrowed-from (& s) cap (& key) hash -1 cap 1)
      [strings.Probe.Full unit]
      [_ (test.assert-true false "no budget with a tombstone")])
    (match (strings.probe-borrowed-from (& s) cap (& key) hash home (- cap 1) 1)
      [(strings.Probe.Found index) (test.assert-i64-eq index home "last slot")]
      [_ (test.assert-true false "one probe remaining")])))

(test
  set-sequential-insert-erase
  (let
    [s : ints.Set (ints.with-capacity 128)]
    [cap : i64 (ints.capacity (& s))]
    [minimum : i64 (- -9223372036854775807 1)]
    (ints.insert! s minimum)
    (ints.insert! s 0)
    (for [i (iterator.range 1 4097)]
      (ints.insert! s i)
      (test.assert-true (ints.contains? (& s) i) "sequential insert")
      (ints.remove! s i)
      (test.assert-false (ints.contains? (& s) i) "sequential erase")
      (test.assert-true (ints.contains? (& s) 0) "retain zero")
      (test.assert-true (ints.contains? (& s) minimum) "retain minimum")
      (test.assert-i64-eq (ints.len (& s)) 2 "live after erase")
      (test.assert-i64-eq (ints.capacity (& s)) cap "recycle tombstones"))))