;# Generated hashmap modules (collections v1).
;#
;# `(hashmap K V)` emits a complete open-addressed, linear-probing map module.
;# Every instantiation owns its slot, probe, map, lookup, mutation, and
;# iteration declarations; there are no checked-in concrete backing families.
;#
;# String keys use borrowed lookup/contains/remove entry points and the stable
;# `hash.string-key`/`hash.key-string-eq?` rules. i64 keys hash to themselves
;# and use scalar equality; `slot-index` multiplies the bits under the capacity
;# mask and folds a multiply of the bits above it into the home slot, so dense
;# ids below the capacity stay collision-free and every key bit above the mask
;# reaches the home slot. That spread is a mix, not a guarantee: the inline
;# probe-bound tests pin it for the structured key families from #9555 and
;# #10640. Every insert, lookup, removal and rehash path finds its home slot
;# through that one helper. Other cloneable keys use the `(hash.hash K)`
;# and `(eq.eq K)` adapters through shared borrows; a nominal key (or one that
;# holds a nominal) needs its owner's `(eq.gen K)`/`(hash.gen K)` hooks or
;# hand-written `eq-<kebab-name>`/`hash-<kebab-name>` hooks, and its fields are
;# never reflected here.
;#
;# Slots for general families are interleaved tagged structs whose state is
;# `Empty | Tombstone | Occupied`. The stored hash makes a probe step cheap for
;# keys whose equality is expensive. The `i64 -> i64` scalar family omits both
;# the hash field and the 8-byte state tag: each slot is 16 bytes
;# (`{ key: i64, value: i64 }`, 4 slots per 64-byte cache line with no line
;# straddling). In the `cap` hash buckets `0..cap-1`, `key == 0` encodes Empty
;# (matching `tl_alloc_zeroed`) and `key == i64::MIN` encodes Tombstone, so
;# `(shl key 1) == 0` tests empty/tombstone in one shift without a 64-bit
;# immediate. Two out-of-band sentinel slots at `slots[cap]` (key `0`) and
;# `slots[cap + 1]` (key `i64::MIN`) store `{ key: 1, value }` when present and
;# `{ key: 0, value: 0 }` when absent, giving exact semantics for all `2^64`
;# `i64` keys across every lookup, mutation, `MutEntry`, iteration, and Debug
;# path while keeping `Map` at three words. Growth recomputes `hash-key` per
;# occupied slot and copies the two sentinel slots. The hash function,
;# capacity policy, probe order, first-tombstone rule, and growth condition are
;# shared.
;#
;# Read-only lookups go through one index-returning `find-index` helper rather
;# than the `GeneratedHashmapProbe` value: `Found`/`Absent`/`Full` is a payload
;# enum that the ABI returns through memory, and only the insert and mut-entry
;# paths need the absent slot or the first tombstone it carries. `find-index`
;# reports "no such key" as -1 and keeps the probe order, wrap rule and
;# terminating bound of `probe` exactly, so lookup, containment and removal see
;# the same slot for the same table state. The scalar `get`/`get-borrowed` pair
;# emits that same probe inline and yields the value from the slot it stopped
;# on: routing them through `find-index` paid a call, then re-derived the slot
;# array, repeated a bounds check and re-matched a state the probe had already
;# decided. The probe order and hash are shared with `find-index`, so the two
;# still agree on every slot, and no iteration order moves.
;#
;# The scalar scan loops bound themselves by wrap detection -- the cursor
;# returning to the slot it started at -- instead of a separate step counter.
;# The cursor is masked by a positive power-of-two capacity, so it visits every
;# slot exactly once before repeating: the loop still stops after at most the
;# slot-array length on a full table while carrying one less live value and one
;# less add/compare per collision step.
;# The map's third descriptor word caches `growth threshold - deleted`.
;# Removal decrements it and tombstone reuse restores it, making
;# `len >= growth-limit` the previous `len + deleted` condition while keeping
;# the descriptor at three words. The public deleted count is derived.
;#
;# Public capacities are positive powers of two. Probing visits at most the
;# slot-array length, remembers the first tombstone, and terminates on full
;# tables. Iteration is deterministic bucket order for a fixed table state.
;#
;# Usage:
;#
;# ```typelisp
;# (import stdlib.hashmap)
;# (import (hashmap.hashmap String i64) as map)
;# (define (main) : i64
;#   (let
;#     [m : map.Map (map.new)]
;#     (begin
;#       (map.insert! m "k" 42)
;#       (map.lookup-value-or (map.get (& m) "k") 0))))
;# ```
(import stdlib.comptime)

;; lint-allow: unused-import
(import stdlib.checked_size)

;; lint-allow: unused-import
(import stdlib.clone)
(import stdlib.eq)
(import stdlib.hash)

;; lint-allow: unused-import
(import stdlib.string)

;: Stable descriptor identity for generated `String`-key hashmap families.
(define (string-key-descriptor-key) : String
  "stdlib/hashmap/string-key-v1")

;: Stable descriptor identity for generated `i64`-key hashmap families.
(define (i64-key-descriptor-key) : String
  "stdlib/hashmap/i64-key-v1")

;: Stable descriptor identity for generated structural-key hashmap families.
(define (aggregate-key-descriptor-key) : String
  "stdlib/hashmap/aggregate-key-v1")

;: Emit a complete hashmap module for every supported key/value pair.
(defmacro (hashmap [K : type] [V : type]) : Module
  (let
    [key-kind : String
      (match (type-key K)
        ["String" "string"]
        ["i64" "i64"]
        ;; A unit value has no reference form, so unit keys are hashed and
        ;; compared by value.
        [_
          (if (string.eq (type-kind K) "unit")
            "unit"
            "generated")])]
    [value-kind : String
      (match (type-kind V)
        ["i64" "i64"]
        ["string" "string"]
        ["struct" "aggregate"]
        ["enum" "aggregate"]
        [_ "unsupported"])]
    [module-key-k : String (type-key K)]
    [module-key-v : String (type-key V)]
    [module-name-text : String
      (comptime.string-append
        "stdlib.hashmap.generated."
        (comptime.string-append
          module-key-k
          (comptime.string-append "." module-key-v)))]
    [module-name : comptime.Expr (comptime.expr-var module-name-text)]
    ;; Debug is rendered on demand by stdlib.format from the module's own
    ;; `len`, `next-occupied` and `slots`. Its format-free byte ordering
    ;; loads once, with the first collection a formatting program builds.
    [debug-decls : comptime.ExprList
      (if (if (comptime.module-value? "stdlib.format" "debug-hook-tail")
        (not (comptime.module-value? "stdlib.debug_unordered" "record-order"))
        false)
        (comptime.expr-list-cons
          `(import stdlib.debug_unordered)
          (comptime.expr-list-empty))
        (comptime.expr-list-empty))]
    [key-module-imports : comptime.ExprList
      (match key-kind
        ["generated"
          (comptime.expr-list-cons
            `(import (hash.hash ,K) as key_hash)
            (comptime.expr-list-cons
              `(import (eq.eq ,K) as key_eq)
              (comptime.expr-list-empty)))]
        ;; A bare `unit` is not a type argument; pass it as a type literal.
        ["unit"
          (let
            [unit-type : comptime.Expr (comptime.type-expr K)]
            (comptime.expr-list-cons
              `(import (hash.hash ,unit-type) as key_hash)
              (comptime.expr-list-cons
                `(import (eq.eq ,unit-type) as key_eq)
                (comptime.expr-list-empty))))]
        [_ (comptime.expr-list-empty)])]
    [insert-helper-name : comptime.Expr
      (comptime.expr-string
        (comptime.string-append module-name-text ".insert-ref!"))]
    [insert-or-update-helper-name : comptime.Expr
      (comptime.expr-string
        (comptime.string-append module-name-text ".insert-or-update-ref!"))]
    [insert-if-absent-helper-name : comptime.Expr
      (comptime.expr-string
        (comptime.string-append module-name-text ".insert-if-absent-ref!"))]
    [remove-helper-name : comptime.Expr
      (comptime.expr-string
        (comptime.string-append module-name-text ".remove-ref!"))]
    [remove-borrowed-helper-name : comptime.Expr
      (comptime.expr-string
        (comptime.string-append module-name-text ".remove-borrowed-ref!"))]
    [entry-or-insert-helper-name : comptime.Expr
      (comptime.expr-string
        (comptime.string-append module-name-text ".entry-or-insert-ref!"))]
    [query-key-type : comptime.Expr
      (if (string.eq key-kind "string")
        `(& key str)
        K)]
    [key-eq-left-type : comptime.Expr
      (match key-kind
        ["string" `(& left str)]
        ["generated" `(& left ,K)]
        [_ K])]
    [key-eq-right-type : comptime.Expr
      (if (string.eq key-kind "generated")
        `(& right ,K)
        query-key-type)]
    [hash-key-param-type : comptime.Expr
      (if (string.eq key-kind "generated")
        `(& key ,K)
        query-key-type)]
    [owned-query-key : comptime.Expr
      (match key-kind
        ["string" `(& key)]
        ["generated" `(stdlib.clone.deep key)]
        [_ `key])]
    [query-owned-key : comptime.Expr
      (match key-kind
        ["string" `(string_mod.copy key)]
        ["generated" `(stdlib.clone.deep key)]
        [_ `key])]
    [reusable-query-key : comptime.Expr
      (if (string.eq key-kind "generated")
        `(stdlib.clone.deep key)
        `key)]
    ;; Generated keys are hashed and compared through shared borrows, so
    ;; hashing a key and confirming a probed slot clone nothing.
    [owned-hash-arg : comptime.Expr
      (if (string.eq key-kind "generated")
        `(& key)
        owned-query-key)]
    [reusable-hash-arg : comptime.Expr
      (if (string.eq key-kind "generated")
        `(& key)
        reusable-query-key)]
    [borrowed-value-type : comptime.Expr
      (if (string.eq value-kind "string")
        (comptime.expr-var "str")
        V)]
    [copy-slot-key : comptime.Expr
      (match key-kind
        ["string" `(string_mod.copy (& (__tl-project-field-name slot "key")))]
        ["i64" `(__tl-project-field-name slot "key")]
        ["unit" `(__tl-project-field-name slot "key")]
        [_ `(stdlib.clone.deep (__tl-project-field-name slot "key"))])]
    [insert-key-copy : comptime.Expr
      (if (string.eq key-kind "generated")
        `(stdlib.clone.deep key)
        `key)]
    [copy-slot-value : comptime.Expr
      (match value-kind
        ["string" `(string_mod.copy (& (__tl-project-field-name slot "value")))]
        ["aggregate"
          `(stdlib.clone.deep (__tl-project-field-name slot "value"))]
        [_ `(__tl-project-field-name slot "value")])]
    [hash-key-body : comptime.Expr
      (match key-kind
        ["string" `(hash_mod.string-key key)]
        ["i64" `key]
        [_ `(key_hash.hash key)])]
    ;; Home slot of a hash in a table of `mask + 1` slots. For i64 keys the
    ;; bits under the mask take the multiplicative hash, so dense ids below the
    ;; capacity keep a collision-free permutation, and the bits above the mask
    ;; are multiplied and folded down: a bare odd multiply never carries high
    ;; key bits into low bucket bits, so keys that differ only there
    ;; (`source * places + target`, #9555) would share one probe chain. The
    ;; multiply's bits [32, 32 + s) (s = log2 of the capacity) only see its
    ;; input bits below 32 + s, so the high part first xors its top half onto
    ;; its bottom half; otherwise keys that differ only above bit 32 + s
    ;; (`j << 48`, #10640) share a home slot. The top half is multiplied by
    ;; the odd constant 0x61C88647 first: a bare xor cancels when the top half
    ;; equals the bottom half above the mask (`(j << 16) * (2^32 + 1)`) and
    ;; sends that whole family down one probe chain. The constant is below
    ;; 2^31, so it encodes as a sign-extended imul immediate and takes no
    ;; register in the probe loop. Below 2^32 the fold is the identity. The low multiply uses the multiplier's low 32 bits: they are
    ;; the only bits that reach the masked result, and a 32-bit immediate
    ;; multiplies without first loading a 64-bit constant.
    ;; String and adapter hashes are already reduced modulo a prime.
    [slot-index-body : comptime.Expr
      (if (string.eq key-kind "i64")
        `(let
          [high : i64 (bit-and hash (bit-not mask))]
          (bit-and
            (bit-xor
              (* hash 1284865837)
              (shr
                (*
                  (bit-xor high (* (shr high 32) 1640531527))
                  6364136223846793005)
                32))
            mask))
        `(bit-and hash mask))]
    [key-eq-body : comptime.Expr
      (match key-kind
        ["string" `(hash_mod.key-string-eq? left right)]
        ["i64" `(= left right)]
        [_ `(key_eq.eq left right)])]
    [probe-key-eq-body : comptime.Expr
      (if (string.eq key-kind "generated")
        `(key-eq? (& (__tl-project-field-name slot "key")) (& key))
        `(key-eq? (__tl-project-field-name slot "key") key))]
    ;; Keep the generated i64 -> i64 hot path as lean as the former concrete
    ;; family. Its raw reads are bounded by the positive power-of-two capacity;
    ;; growth finishes before a pointer is captured, and no scan reallocates.
    [scalar-family : bool
      (if (string.eq key-kind "i64")
        (string.eq value-kind "i64")
        false)]
    ;; Scalar slots are 16-byte bitwise-movable `{ key, value }` pairs. Rehash
    ;; through raw pointers so the capacity invariants discharge bounds once,
    ;; then copy each 16-byte slot with `ptr-write!` and preserve the two
    ;; out-of-band sentinel slots at `cap` (key 0) and `cap + 1` (key i64::MIN).
    ;; Other families reconstruct slots so String and aggregate keys/values
    ;; receive their required owned copies.
    [grow-rehash-body : comptime.Expr
      (if scalar-family
        `(let
          [old-ptr : (Ptr GeneratedHashmapSlot)
            (unsafe
              (ptr-cast
                (__tl_array-data map.slots)
                : (Ptr GeneratedHashmapSlot)))]
          [fresh-data : (MutPtr GeneratedHashmapSlot)
            (unsafe
              (ptr-cast (__tl_array-data fresh) : (MutPtr GeneratedHashmapSlot)))]
          (while (< scan old-capacity)
            (let
              [key : ,K
                (unsafe
                  (__tl-project-field-name (deref old-ptr) "key"))]
              (if (= (shl key 1) 0)
                unit
                (let
                  [index : i64 (slot-index (hash-key key) mask)]
                  (while (not
                    (=
                      (unsafe
                        (__tl-project-field-name
                          (deref (ptr-offset fresh-data index))
                          "key"))
                      0))
                    (set! index (bit-and (+ index 1) mask)))
                  (unsafe
                    (ptr-write!
                      (ptr-offset fresh-data index)
                      (ptr-read old-ptr))))))
            (set!
              old-ptr
              (unsafe
                (ptr-offset old-ptr 1)))
            (set! scan (+ scan 1)))
          (if (> old-capacity 0)
            (begin
              (unsafe
                (ptr-write! (ptr-offset fresh-data cap) (ptr-read old-ptr)))
              (unsafe
                (ptr-write!
                  (ptr-offset fresh-data (+ cap 1))
                  (ptr-read (ptr-offset old-ptr 1)))))
            unit))
        `(let
          [old-slots : (& map (__tl_dyn-array GeneratedHashmapSlot))
            (& map.slots)]
          [old-count : i64 (array-length old-slots)]
          (while (< scan old-count)
            (let
              [slot : (& map GeneratedHashmapSlot)
                (& (array-ref old-slots scan))]
              (match (__tl-project-field-name slot "state")
                [GeneratedHashmapSlotState.Occupied
                  (let
                    [hash : i64 (__tl-project-field-name slot "hash")]
                    [index : i64 (slot-index hash mask)]
                    (while (match (__tl-project-field-name
                      (array-ref fresh index)
                      "state")
                      [GeneratedHashmapSlotState.Empty false]
                      [_ true])
                      (set! index (bit-and (+ index 1) mask)))
                    (publish-occupied!
                      (&mut fresh)
                      index
                      ,copy-slot-key
                      ,copy-slot-value
                      hash))]
                [_ unit]))
            (set! scan (+ scan 1)))))]
    [get-value-or-body : comptime.Expr
      (if scalar-family
        `(let
          [slots : (& map (__tl_dyn-array GeneratedHashmapSlot)) (& map.slots)]
          [data : (Ptr GeneratedHashmapSlot)
            (unsafe
              (ptr-cast
                (__tl_array-data map.slots)
                : (Ptr GeneratedHashmapSlot)))]
          [cap : i64 (- (__tl_array-length slots) 2)]
          ;; A zero-length (or forged <= 2) table is reachable through a
          ;; ZII-initialized map, and its mask would be -1 -- the guard is what
          ;; keeps both the sentinel slots and the masked cursor in bounds.
          (if (<= cap 0)
            fallback
            (if (= (shl key 1) 0)
              (let
                [slot-ptr : (Ptr GeneratedHashmapSlot)
                  (unsafe
                    (ptr-offset data (+ cap (bit-and (shr key 63) 1))))]
                (if (=
                  (unsafe
                    (__tl-project-field-name (deref slot-ptr) "key"))
                  0)
                  fallback
                  (unsafe
                    (__tl-project-field-name (deref slot-ptr) "value"))))
              (let
                [mask : i64 (- cap 1)]
                [cursor : i64 (slot-index (hash-key key) mask)]
                [start : i64 cursor]
                (while true
                  ;; `key` is guaranteed neither 0 nor i64::MIN here, so a
                  ;; Tombstone (`i64::MIN`) fails both compares and advances
                  ;; without a separate tombstone branch.
                  (let
                    [slot-ptr : (Ptr GeneratedHashmapSlot)
                      (unsafe
                        (ptr-offset data cursor))]
                    [slot-key : i64
                      (unsafe
                        (__tl-project-field-name (deref slot-ptr) "key"))]
                    (if (= slot-key key)
                      (return
                        (unsafe
                          (__tl-project-field-name (deref slot-ptr) "value")))
                      (if (= slot-key 0)
                        (return fallback)
                        (set! cursor (bit-and (+ cursor 1) mask)))))
                  ;; Wrap detection is the walked bound: a masked cursor over
                  ;; a positive power-of-two capacity returns to `start` only
                  ;; after visiting all `cap` slots.
                  (if (= cursor start)
                    (return fallback)
                    unit))
                fallback))))
        `(lookup-value-or (get map key) fallback))]
    [update-slot-body : comptime.Expr
      `(set-occupied-value! (&mut map.slots) index value)]
    [growth-limit-body : comptime.Expr
      (if scalar-family
        `(- capacity (shr capacity 2))
        `(if (< capacity 4)
          (- capacity 1)
          (- capacity (shr capacity 2))))]
    [insert-sentinel-decl : comptime.Expr
      (if scalar-family
        `(define (insert-sentinel-ref!
          [map : (&mut map Map)]
          [key : ,K]
          [value : ,V])
          (:cold) : unit
          (let
            [cap : i64 (- (__tl_array-length map.slots) 2)]
            (if (<= cap 0)
              (begin
                (grow! map)
                (set! cap (- (__tl_array-length map.slots) 2)))
              unit)
            (let
              [data : (MutPtr GeneratedHashmapSlot)
                (unsafe
                  (ptr-cast
                    (__tl_array-data map.slots)
                    : (MutPtr GeneratedHashmapSlot)))]
              [slot-ptr : (MutPtr GeneratedHashmapSlot)
                (unsafe
                  (ptr-offset data (+ cap (bit-and (shr key 63) 1))))]
              [was-empty : bool
                (=
                  (unsafe
                    (__tl-project-field-name (deref slot-ptr) "key"))
                  0)]
              (unsafe
                (ptr-write! slot-ptr (GeneratedHashmapSlot 1 value)))
              (if was-empty
                (set! map.len (+ map.len 1))
                unit)
              unit)))
        `(begin))]
    [insert-absent-body : comptime.Expr
      (if scalar-family
        `(let
          [was-tombstone : bool
            (!= (__tl-project-field-name (array-ref map.slots index) "key") 0)]
          (publish-occupied! (&mut map.slots) index key value)
          (set! map.len (+ map.len 1))
          (if was-tombstone
            (set! map.growth-limit (+ map.growth-limit 1))
            unit))
        `(let
          [was-tombstone : bool
            (match (__tl-project-field-name (array-ref map.slots index) "state")
              [GeneratedHashmapSlotState.Tombstone true]
              [_ false])]
          (publish-occupied! (&mut map.slots) index ,insert-key-copy value hash)
          (set! map.len (+ map.len 1))
          (if was-tombstone
            (set! map.growth-limit (+ map.growth-limit 1))
            unit)))]
    [insert-if-absent-absent-body : comptime.Expr
      (if scalar-family
        `(if (>= index cap)
          (begin
            (publish-occupied! (&mut map.slots) index 1 value)
            (set! map.len (+ map.len 1))
            true)
          (if (needs-grow? map)
            (begin
              (grow! map)
              (insert-ref! map key value)
              true)
            (begin
              ,insert-absent-body
              true)))
        `(if (needs-grow? map)
          (begin
            (grow! map)
            (insert-ref! map key value)
            true)
          (begin
            ,insert-absent-body
            true)))]
    [insert-if-absent-ref-body : comptime.Expr
      `(let
        [cap : i64 (capacity-mut map)]
        [hash : i64 (hash-key ,owned-hash-arg)]
        (match (probe (& map.slots) cap ,owned-query-key hash)
          [(GeneratedHashmapProbe.Found _) false]
          [(GeneratedHashmapProbe.Absent index) ,insert-if-absent-absent-body]
          [GeneratedHashmapProbe.Full
            (grow! map)
            (insert-ref! map key value)
            true]))]
    [insert-ref-body : comptime.Expr
      (if scalar-family
        `(begin
          (if (= (shl key 1) 0)
            (return (insert-sentinel-ref! map key value))
            unit)
          (let
            [cap : i64 (- (__tl_array-length map.slots) 2)]
            ;; Preserve the pre-probe len + deleted condition through the
            ;; cached limit: below the threshold at least one Empty slot
            ;; remains in the table.
            ;; Perform this exactly once before deriving data or probing, so a
            ;; grow cannot invalidate the raw pointer used by the loop.
            ;; ORing `(shr cap 63)` turns negative `cap` (`raw-len < 2`) into
            ;; all-ones (`u64::MAX`), which is never `< (cast cap : u64)`, so
            ;; ZII and forged `<= 2` arrays always grow without extra blocks.
            (if (<
              (cast
                (bit-or (- (- map.growth-limit map.len) 1) (shr cap 63))
                : u64)
              (cast cap : u64))
              unit
              (begin
                (grow! map)
                (set! cap (- (__tl_array-length map.slots) 2))))
            (let
              [data : (MutPtr GeneratedHashmapSlot)
                (unsafe
                  (ptr-cast
                    (__tl_array-data map.slots)
                    : (MutPtr GeneratedHashmapSlot)))]
              ;; with-capacity and grow! preserve a positive power-of-two
              ;; capacity, and the guard above grows an empty table, making
              ;; the masked initial cursor in bounds.
              [hash : i64 (hash-key key)]
              [mask : i64 (- cap 1)]
              [cursor : i64 (slot-index hash mask)]
              [start : i64 cursor]
              ;; 0 means no tombstone seen yet; > 0 encodes `first_index + 1`.
              [first : i64 0]
              (while true
                (let
                  [slot-ptr : (MutPtr GeneratedHashmapSlot)
                    (unsafe
                      (ptr-offset data cursor))]
                  [slot-key : i64
                    (unsafe
                      (__tl-project-field-name (deref slot-ptr) "key"))]
                  (if (= slot-key 0)
                    (if (= first 0)
                      (begin
                        (unsafe
                          (ptr-write! slot-ptr (GeneratedHashmapSlot key value)))
                        (set! map.len (+ map.len 1))
                        (return unit))
                      (begin
                        (unsafe
                          (ptr-write!
                            (ptr-offset data (- first 1))
                            (GeneratedHashmapSlot key value)))
                        (set! map.len (+ map.len 1))
                        (set! map.growth-limit (+ map.growth-limit 1))
                        (return unit)))
                    (if (= slot-key key)
                      (begin
                        (unsafe
                          (ptr-write!
                            (ptr-offset (ptr-cast slot-ptr : (MutPtr i64)) 1)
                            value))
                        (return unit))
                      (begin
                        (if (= (bit-or (shl slot-key 1) first) 0)
                          (set! first (+ cursor 1))
                          unit)
                        (set! cursor (bit-and (+ cursor 1) mask))))))
                ;; Map values may be shallow-copied while sharing their
                ;; slot descriptor. Preserve the prior Full-table behavior
                ;; for a stale copied len without a per-probe counter.
                (if (= cursor start)
                  (if (= first 0)
                    (return unit)
                    (begin
                      (unsafe
                        (ptr-write!
                          (ptr-offset data (- first 1))
                          (GeneratedHashmapSlot key value)))
                      (set! map.len (+ map.len 1))
                      (set! map.growth-limit (+ map.growth-limit 1))
                      (return unit)))
                  unit))
              unit)))
        `(begin
          (if (needs-grow? map)
            (grow! map)
            unit)
          (let
            [hash : i64 (hash-key ,owned-hash-arg)]
            (match (probe (& map.slots) (capacity map) ,owned-query-key hash)
              [(GeneratedHashmapProbe.Found index) ,update-slot-body]
              [(GeneratedHashmapProbe.Absent index) ,insert-absent-body]
              [GeneratedHashmapProbe.Full
                (grow! map)
                (insert-ref! map key value)]))))]
    ;; Probe body. The scalar arm uses sentinel keys (0 = Empty, i64::MIN =
    ;; Tombstone) with out-of-band sentinel slots at `capacity` and
    ;; `capacity + 1`.
    [probe-decl : comptime.Expr
      (if scalar-family
        `(define (probe
          [slots : (& slots (__tl_dyn-array GeneratedHashmapSlot))]
          [capacity : i64]
          [key : ,query-key-type]
          [hash : i64]) : GeneratedHashmapProbe
          (if (<= capacity 0)
            (GeneratedHashmapProbe.Full)
            (if (= (shl key 1) 0)
              (let
                [idx : i64 (+ capacity (bit-and (shr key 63) 1))]
                (if (= (__tl-project-field-name (array-ref slots idx) "key") 0)
                  (GeneratedHashmapProbe.Absent idx)
                  (GeneratedHashmapProbe.Found idx)))
              (let
                [cursor : i64 (slot-index hash (- capacity 1))]
                [walked : i64 0]
                [first : i64 -1]
                [mask : i64 (- capacity 1)]
                (while (< walked capacity)
                  (let
                    [slot-key : i64
                      (__tl-project-field-name (array-ref slots cursor) "key")]
                    (if (= slot-key key)
                      (return (GeneratedHashmapProbe.Found cursor))
                      (if (= slot-key 0)
                        (return
                          (GeneratedHashmapProbe.Absent
                            (if (>= first 0)
                              first
                              cursor)))
                        (begin
                          (if (= (shl slot-key 1) 0)
                            (if (< first 0)
                              (set! first cursor)
                              unit)
                            unit)
                          (set! cursor (bit-and (+ cursor 1) mask))
                          (set! walked (+ walked 1)))))))
                (if (>= first 0)
                  (GeneratedHashmapProbe.Absent first)
                  (GeneratedHashmapProbe.Full))))))
        `(define (probe
          [slots : (& slots (__tl_dyn-array GeneratedHashmapSlot))]
          [capacity : i64]
          [key : ,query-key-type]
          [hash : i64]) : GeneratedHashmapProbe
          (if (<= capacity 0)
            (GeneratedHashmapProbe.Full)
            (let
              [cursor : i64 (slot-index hash (- capacity 1))]
              [walked : i64 0]
              [first : i64 -1]
              [mask : i64 (- capacity 1)]
              (while (< walked capacity)
                (let
                  [slot : (& slots GeneratedHashmapSlot)
                    (& (array-ref slots cursor))]
                  (match (__tl-project-field-name slot "state")
                    [GeneratedHashmapSlotState.Empty
                      (return
                        (GeneratedHashmapProbe.Absent
                          (if (>= first 0)
                            first
                            cursor)))]
                    [GeneratedHashmapSlotState.Tombstone
                      (if (< first 0)
                        (set! first cursor)
                        unit)
                      (set! cursor (bit-and (+ cursor 1) mask))
                      (set! walked (+ walked 1))]
                    [GeneratedHashmapSlotState.Occupied
                      (if (if (= (__tl-project-field-name slot "hash") hash)
                        ,probe-key-eq-body
                        false)
                        (return (GeneratedHashmapProbe.Found cursor))
                        (begin
                          (set! cursor (bit-and (+ cursor 1) mask))
                          (set! walked (+ walked 1))))])))
              (if (>= first 0)
                (GeneratedHashmapProbe.Absent first)
                (GeneratedHashmapProbe.Full))))))]
    ;; One index-returning lookup backs get/contains/remove for every family.
    ;; The scalar arm scans through the raw data pointer with sentinel keys;
    ;; the general arm keeps `probe` so the stored-hash pre-compare still
    ;; guards an expensive `key-eq?`. Absent is -1.
    [find-index-decl : comptime.Expr
      (if scalar-family
        `(define (find-index [map : (& map Map)] [key : ,query-key-type]) : i64
          (let
            [slots : (& map (__tl_dyn-array GeneratedHashmapSlot))
              (& map.slots)]
            [data : (Ptr GeneratedHashmapSlot)
              (unsafe
                (ptr-cast
                  (__tl_array-data map.slots)
                  : (Ptr GeneratedHashmapSlot)))]
            [cap : i64 (- (__tl_array-length slots) 2)]
            (if (<= cap 0)
              -1
              (if (= (shl key 1) 0)
                (let
                  [idx : i64 (+ cap (bit-and (shr key 63) 1))]
                  (if (=
                    (unsafe
                      (__tl-project-field-name
                        (deref (ptr-offset data idx))
                        "key"))
                    0)
                    -1
                    idx))
                (let
                  [mask : i64 (- cap 1)]
                  [cursor : i64 (slot-index (hash-key key) mask)]
                  [start : i64 cursor]
                  (while true
                    (let
                      [slot-key : i64
                        (unsafe
                          (__tl-project-field-name
                            (deref (ptr-offset data cursor))
                            "key"))]
                      (if (= slot-key key)
                        (return cursor)
                        (if (= slot-key 0)
                          (return -1)
                          (set! cursor (bit-and (+ cursor 1) mask)))))
                    (if (= cursor start)
                      (return -1)
                      unit))
                  -1)))))
        `(define (find-index [map : (& map Map)] [key : ,query-key-type]) : i64
          (match (probe
            (& map.slots)
            (capacity map)
            ,reusable-query-key
            (hash-key ,reusable-hash-arg))
            [(GeneratedHashmapProbe.Found index) index]
            [_ -1])))]
    ;; Scalar lookup walks the probe itself rather than routing through
    ;; `find-index` and then re-deriving the slot from the returned index.
    [scalar-lookup-body : comptime.Expr
      `(let
        [slots : (& map (__tl_dyn-array GeneratedHashmapSlot)) (& map.slots)]
        [data : (Ptr GeneratedHashmapSlot)
          (unsafe
            (ptr-cast (__tl_array-data map.slots) : (Ptr GeneratedHashmapSlot)))]
        [cap : i64 (- (__tl_array-length slots) 2)]
        (if (<= cap 0)
          (LookupMissing)
          (if (= (shl key 1) 0)
            (let
              [slot-ptr : (Ptr GeneratedHashmapSlot)
                (unsafe
                  (ptr-offset data (+ cap (bit-and (shr key 63) 1))))]
              (if (=
                (unsafe
                  (__tl-project-field-name (deref slot-ptr) "key"))
                0)
                (LookupMissing)
                (LookupFound
                  (unsafe
                    (__tl-project-field-name (deref slot-ptr) "value")))))
            (let
              [mask : i64 (- cap 1)]
              [cursor : i64 (slot-index (hash-key key) mask)]
              [start : i64 cursor]
              (while true
                (let
                  [slot-ptr : (Ptr GeneratedHashmapSlot)
                    (unsafe
                      (ptr-offset data cursor))]
                  [slot-key : i64
                    (unsafe
                      (__tl-project-field-name (deref slot-ptr) "key"))]
                  (if (= slot-key key)
                    (return
                      (LookupFound
                        (unsafe
                          (__tl-project-field-name (deref slot-ptr) "value"))))
                    (if (= slot-key 0)
                      (return (LookupMissing))
                      (set! cursor (bit-and (+ cursor 1) mask)))))
                (if (= cursor start)
                  (return (LookupMissing))
                  unit))
              (LookupMissing)))))]
    [get-borrowed-body : comptime.Expr
      (if scalar-family
        scalar-lookup-body
        `(let
          [index : i64 (find-index map key)]
          (if (< index 0)
            (LookupMissing)
            (let
              [slot : (& map GeneratedHashmapSlot)
                (& (array-ref map.slots index))]
              (match (__tl-project-field-name slot "state")
                [GeneratedHashmapSlotState.Occupied
                  (LookupFound ,copy-slot-value)]
                [_ (LookupMissing)])))))]
    ;; `get` and `get-borrowed` take the same argument for a scalar key, so the
    ;; owned entry point is the borrowed one; emitting the probe rather than a
    ;; forwarding call keeps the 31M-per-self-compile owned lookups off a frame
    ;; adjust and a jump that exist only to rename the parameter.
    [get-body : comptime.Expr
      (if scalar-family
        scalar-lookup-body
        `(get-borrowed map ,owned-query-key))]
    [get-value-borrowed-body : comptime.Expr
      (if scalar-family
        `(let
          [index : i64 (find-index map key)]
          (if (< index 0)
            (borrowed-value-missing map)
            (if (=
              (shl
                (__tl-project-field-name (array-ref map.slots index) "key")
                1)
              0)
              (borrowed-value-missing map)
              (borrowed-value-found (slot-value-borrowed map index)))))
        `(let
          [index : i64 (find-index map key)]
          (if (< index 0)
            (borrowed-value-missing map)
            (match (__tl-project-field-name (array-ref map.slots index) "state")
              [GeneratedHashmapSlotState.Occupied
                (borrowed-value-found (slot-value-borrowed map index))]
              [_ (borrowed-value-missing map)]))))]
    [mut-entry-value-or-body : comptime.Expr
      (if scalar-family
        `(if entry.present
          (let
            [slot (& (array-ref entry.slots entry.index))]
            (if (= (shl (__tl-project-field-name slot "key") 1) 0)
              fallback
              (__tl-project-field-name slot "value")))
          fallback)
        `(if entry.present
          (let
            [slot (& (array-ref entry.slots entry.index))]
            (match (__tl-project-field-name slot "state")
              [GeneratedHashmapSlotState.Occupied ,copy-slot-value]
              [_ fallback]))
          fallback))]
    [mut-entry-set-body : comptime.Expr
      `(if entry.present
        (set-occupied-value! entry.slots entry.index value)
        unit)]
    ;; Iteration walks every slot of the table (including the two trailing
    ;; sentinel slots for the scalar family), so the bounds check `array-ref`
    ;; repeats per slot is pure overhead against a cursor the loop condition
    ;; already bounds by the same length.
    [next-occupied-body : comptime.Expr
      (if scalar-family
        `(let
          [slots : (& map (__tl_dyn-array GeneratedHashmapSlot)) (& map.slots)]
          [data : (Ptr GeneratedHashmapSlot)
            (unsafe
              (ptr-cast
                (__tl_array-data map.slots)
                : (Ptr GeneratedHashmapSlot)))]
          [raw-len : i64 (__tl_array-length slots)]
          [index : i64
            (if (< from 0)
              0
              from)]
          (while (< index raw-len)
            (if (=
              (shl
                (unsafe
                  (__tl-project-field-name
                    (deref (ptr-offset data index))
                    "key"))
                1)
              0)
              (set! index (+ index 1))
              (return index)))
          index)
        `(let
          [index : i64
            (if (< from 0)
              0
              from)]
          [cap : i64 (capacity map)]
          [found : bool false]
          (while (and (not found) (< index cap))
            (match (__tl-project-field-name (array-ref map.slots index) "state")
              [GeneratedHashmapSlotState.Occupied (set! found true)]
              [_ (set! index (+ index 1))]))
          index))]
    [entry-at-body : comptime.Expr
      (if scalar-family
        `(let
          [raw-len : i64 (__tl_array-length map.slots)]
          (if (and (>= index 0) (< index raw-len))
            (let
              [data : (Ptr GeneratedHashmapSlot)
                (unsafe
                  (ptr-cast
                    (__tl_array-data map.slots)
                    : (Ptr GeneratedHashmapSlot)))]
              [slot-ptr : (Ptr GeneratedHashmapSlot)
                (unsafe
                  (ptr-offset data index))]
              [slot-key : i64
                (unsafe
                  (__tl-project-field-name (deref slot-ptr) "key"))]
              (if (= (shl slot-key 1) 0)
                (EntryNone)
                (let
                  [cap : i64 (- raw-len 2)]
                  [real-key : i64
                    (if (< index cap)
                      slot-key
                      (if (= index cap)
                        0
                        (- -9223372036854775807 1)))]
                  (EntrySome
                    real-key
                    (unsafe
                      (__tl-project-field-name (deref slot-ptr) "value"))))))
            (EntryNone)))
        `(if (and (>= index 0) (< index (capacity map)))
          (let
            [slot : (& map GeneratedHashmapSlot)
              (& (array-ref map.slots index))]
            (match (__tl-project-field-name slot "state")
              [GeneratedHashmapSlotState.Occupied
                (EntrySome ,copy-slot-key ,copy-slot-value)]
              [_ (EntryNone)]))
          (EntryNone)))]
    ;; The scalar family drops both the stored hash field and the 8-byte state
    ;; enum, using sentinel keys (0 = Empty, i64::MIN = Tombstone) in 16-byte
    ;; slots. Every other family keeps `state` and `hash`.
    [slot-payload-decl : comptime.Expr
      (if scalar-family
        `(defstruct GeneratedHashmapSlot
          (key ,K)
          (value ,V))
        `(begin
          (defenum GeneratedHashmapSlotState
            (Empty)
            (Tombstone)
            (Occupied))
          (defstruct GeneratedHashmapSlot
            (state GeneratedHashmapSlotState)
            (key ,K)
            (value ,V)
            (hash i64))))]
    [clone-occupied : comptime.Expr
      (if scalar-family
        `(publish-occupied! (&mut fresh) index ,copy-slot-key ,copy-slot-value)
        `(publish-occupied!
          (&mut fresh)
          index
          ,copy-slot-key
          ,copy-slot-value
          (__tl-project-field-name slot "hash")))]
    [publish-occupied-decl : comptime.Expr
      (if scalar-family
        `(define (publish-occupied!
          [slots : (&mut slots (__tl_dyn-array GeneratedHashmapSlot))]
          [index : i64]
          [key : ,K]
          [value : ,V]) : unit
          (let
            [slot : (&mut slots GeneratedHashmapSlot)
              (&mut (array-ref slots index))]
            (__tl-project-set-field-name slot "key" key)
            (__tl-project-set-field-name slot "value" value)))
        `(define (publish-occupied!
          [slots : (&mut slots (__tl_dyn-array GeneratedHashmapSlot))]
          [index : i64]
          [key : ,K]
          [value : ,V]
          [hash : i64]) : unit
          (let
            [slot : (&mut slots GeneratedHashmapSlot)
              (&mut (array-ref slots index))]
            (__tl-project-set-field-name slot "key" key)
            (__tl-project-set-field-name slot "value" value)
            (__tl-project-set-field-name slot "hash" hash)
            (__tl-project-set-field-name
              slot
              "state"
              (GeneratedHashmapSlotState.Occupied)))))]
    [set-occupied-value-body : comptime.Expr
      (if scalar-family
        `(let
          [slot : (&mut slots GeneratedHashmapSlot)
            (&mut (array-ref slots index))]
          (if (= (shl (__tl-project-field-name slot "key") 1) 0)
            unit
            (__tl-project-set-field-name slot "value" value))
          unit)
        `(let
          [slot : (&mut slots GeneratedHashmapSlot)
            (&mut (array-ref slots index))]
          (match (__tl-project-field-name slot "state")
            [GeneratedHashmapSlotState.Occupied
              (__tl-project-set-field-name slot "value" value)]
            [_ unit])
          unit))]
    [mark-occupied-tombstone-body : comptime.Expr
      (if scalar-family
        `(let
          [slot : (&mut slots GeneratedHashmapSlot)
            (&mut (array-ref slots index))]
          (__tl-project-set-field-name slot "key" (- -9223372036854775807 1)))
        `(let
          [slot : (&mut slots GeneratedHashmapSlot)
            (&mut (array-ref slots index))]
          (__tl-project-set-field-name
            slot
            "state"
            (GeneratedHashmapSlotState.Tombstone))))]
    [with-capacity-alloc-count : comptime.Expr
      (if scalar-family
        `(stdlib.checked_size.add cap 2)
        `cap)]
    [capacity-body : comptime.Expr
      (if scalar-family
        `(let
          [raw : i64 (__tl_array-length map.slots)]
          (if (> raw 2)
            (- raw 2)
            0))
        `(__tl_array-length map.slots))]
    [clone-map-body : comptime.Expr
      (if scalar-family
        `(let
          [raw-len : i64 (__tl_array-length map.slots)]
          [fresh : (__tl_dyn-array GeneratedHashmapSlot)
            (__tl_make-array GeneratedHashmapSlot raw-len)]
          [old-ptr : (Ptr GeneratedHashmapSlot)
            (unsafe
              (ptr-cast
                (__tl_array-data map.slots)
                : (Ptr GeneratedHashmapSlot)))]
          [fresh-ptr : (MutPtr GeneratedHashmapSlot)
            (unsafe
              (ptr-cast (__tl_array-data fresh) : (MutPtr GeneratedHashmapSlot)))]
          [index : i64 0]
          (while (< index raw-len)
            (unsafe
              (ptr-write!
                (ptr-offset fresh-ptr index)
                (ptr-read (ptr-offset old-ptr index))))
            (set! index (+ index 1)))
          (Map fresh map.len map.growth-limit))
        `(let
          [cap : i64 (capacity map)]
          [fresh : (__tl_dyn-array GeneratedHashmapSlot)
            (__tl_make-array GeneratedHashmapSlot cap)]
          [index : i64 0]
          (while (< index cap)
            (let
              [slot : (& map GeneratedHashmapSlot)
                (& (array-ref map.slots index))]
              (match (__tl-project-field-name slot "state")
                [GeneratedHashmapSlotState.Occupied ,clone-occupied]
                [GeneratedHashmapSlotState.Tombstone
                  (mark-occupied-tombstone! (&mut fresh) index)]
                [_ unit]))
            (set! index (+ index 1)))
          (Map fresh map.len map.growth-limit)))]
    [clear-ref-body : comptime.Expr
      (if scalar-family
        `(let
          [raw-len : i64 (__tl_array-length map.slots)]
          [cap : i64
            (if (> raw-len 2)
              (- raw-len 2)
              0)]
          [limit : i64 (growth-limit-for cap)]
          (if (and (= map.len 0) (= map.growth-limit limit))
            unit
            (let
              [data : (MutPtr GeneratedHashmapSlot)
                (unsafe
                  (ptr-cast
                    (__tl_array-data map.slots)
                    : (MutPtr GeneratedHashmapSlot)))]
              [index : i64 0]
              (while (< index raw-len)
                (unsafe
                  (ptr-write!
                    (ptr-cast (ptr-offset data index) : (MutPtr i64))
                    0))
                (set! index (+ index 1)))
              (set! map.len 0)
              (set! map.growth-limit limit))))
        `(let
          [cap : i64 (capacity-mut map)]
          [limit : i64 (growth-limit-for cap)]
          (if (and (= map.len 0) (= map.growth-limit limit))
            unit
            (let
              [index : i64 0]
              (while (< index cap)
                (__tl-project-set-field-name
                  (array-ref map.slots index)
                  "state"
                  (GeneratedHashmapSlotState.Empty))
                (set! index (+ index 1)))
              (set! map.len 0)
              (set! map.growth-limit limit)))))]
    [grow-alloc-count : comptime.Expr
      (if scalar-family
        `(stdlib.checked_size.add new-capacity 2)
        `new-capacity)]
    [grow-cap-expr : comptime.Expr
      (if scalar-family
        `(- (__tl_array-length fresh) 2)
        `(__tl_array-length fresh))]
    [remove-borrowed-ref-body : comptime.Expr
      (if scalar-family
        `(let
          [index : i64 (find-index (& map) key)]
          (if (< index 0)
            (RemoveMissing)
            (let
              [cap : i64 (capacity-mut map)]
              (if (< index cap)
                (begin
                  (mark-occupied-tombstone! (&mut map.slots) index)
                  (set! map.len (- map.len 1))
                  (set! map.growth-limit (- map.growth-limit 1))
                  (RemoveOk))
                (begin
                  (__tl-project-set-field-name
                    (array-ref map.slots index)
                    "key"
                    0)
                  (set! map.len (- map.len 1))
                  (RemoveOk))))))
        `(let
          [index : i64 (find-index (& map) key)]
          (if (< index 0)
            (RemoveMissing)
            (begin
              (mark-occupied-tombstone! (&mut map.slots) index)
              (set! map.len (- map.len 1))
              (set! map.growth-limit (- map.growth-limit 1))
              (RemoveOk)))))]
    [mut-entry-probe-cap : comptime.Expr
      (if scalar-family
        `(let
          [raw : i64 (array-length slots)]
          (if (> raw 2)
            (- raw 2)
            0))
        `(array-length slots))]
    (if (string.eq value-kind "unsupported")
      (comptime.comptime-error
        (comptime.string-append
          "hashmap: value type "
          (comptime.string-append
            (type-key V)
            (comptime.string-append
              " has unsupported value kind "
              (comptime.string-append
                (type-kind V)
                "; expected i64, String, struct, or enum")))))
      `(begin
        (module ,module-name)
        (import stdlib.hash as hash_mod)
        (import stdlib.string as string_mod)
        ,@key-module-imports
        ,@debug-decls
        ,slot-payload-decl
        (defenum GeneratedHashmapProbe
          (Found i64)
          (Absent i64)
          (Full))
        (defstruct Map
          (slots (__tl_dyn-array GeneratedHashmapSlot))
          (len i64)
          (growth-limit i64))
        (defenum Lookup
          (LookupMissing)
          (LookupFound ,V))
        (defenum BorrowedValueLookup
          (:lifetimes map)
          (BorrowedValueMissing)
          (BorrowedValueFound (& map ,borrowed-value-type)))
        (defenum RemoveResult
          (RemoveOk)
          (RemoveMissing))
        (defenum EntryOrInsertResult
          (EntryOrInsertFound ,V)
          (EntryOrInsertInserted ,V))
        (defstruct MutEntry
          (:lifetimes map)
          (slots (&mut map (__tl_dyn-array GeneratedHashmapSlot)))
          (index i64)
          (present bool)
          (key ,K)
          (hash i64))
        (defenum Entry
          (EntryNone)
          (EntrySome ,K ,V))
        (define (hash-key [key : ,hash-key-param-type]) : i64
          ,hash-key-body)
        (define (slot-index [hash : i64] [mask : i64]) : i64
          ,slot-index-body)
        (define (key-eq?
          [left : ,key-eq-left-type]
          [right : ,key-eq-right-type]) : bool
          ,key-eq-body)
        ,publish-occupied-decl
        (define (set-occupied-value!
          [slots : (&mut slots (__tl_dyn-array GeneratedHashmapSlot))]
          [index : i64]
          [value : ,V]) : unit
          ,set-occupied-value-body)
        (define (mark-occupied-tombstone!
          [slots : (&mut slots (__tl_dyn-array GeneratedHashmapSlot))]
          [index : i64]) : unit
          ,mark-occupied-tombstone-body)
        (define (round-capacity [capacity : i64]) : i64
          (if (and (>= capacity 1) (= (bit-and capacity (- capacity 1)) 0))
            capacity
            (let
              [rounded : i64 1]
              (while (< rounded capacity)
                (set! rounded (stdlib.checked_size.add rounded rounded)))
              rounded)))
        (define (growth-limit-for [capacity : i64]) : i64
          ,growth-limit-body)
        ,probe-decl
        (define (with-capacity [capacity : i64]) : Map
          (let
            [cap : i64
              (round-capacity
                (if (< capacity 1)
                  1
                  capacity))]
            (Map
              (__tl_make-array GeneratedHashmapSlot ,with-capacity-alloc-count)
              0
              (growth-limit-for cap))))
        (define (new) : Map
          (with-capacity 4))
        (define (len [map : (& map Map)]) : i64
          map.len)
        (define (capacity [map : (& map Map)]) : i64
          ,capacity-body)
        (define (iter-end [map : (& map Map)]) : i64
          (__tl_array-length map.slots))
        (define (clone-map [map : (& map Map)]) : Map
          ,clone-map-body)
        (define (capacity-mut [map : (&mut map Map)]) : i64
          ,capacity-body)
        (define (clear-ref! [map : (&mut map Map)]) : unit
          ,clear-ref-body)
        (define (deleted [map : (& map Map)]) : i64
          (- (growth-limit-for (capacity map)) map.growth-limit))
        (define (is-empty? [map : (& map Map)]) : bool
          (<= map.len 0))
        (define (lookup-value-or [lookup : Lookup] [fallback : ,V]) : ,V
          (match lookup
            [(LookupFound value) value]
            [(LookupMissing) fallback]))
        ,find-index-decl
        (define (get-borrowed [map : (& map Map)] [key : ,query-key-type]) : Lookup
          ,get-borrowed-body)
        (define (get [map : (& map Map)] [key : ,K]) : Lookup
          ,get-body)
        (define (get-value-or [map : (& map Map)] [key : ,K] [fallback : ,V]) : ,V
          ,get-value-or-body)
        (define (borrowed-value-missing [_map : (& map Map)]) : (BorrowedValueLookup
            map)
          (BorrowedValueMissing))
        (define (borrowed-value-found [value : (& map ,borrowed-value-type)]) : (BorrowedValueLookup
            map)
          (BorrowedValueFound value))
        (define (slot-value-borrowed [map : (& map Map)] [index : i64]) : (&
            map
            ,borrowed-value-type)
          (& (__tl-project-field-name (array-ref map.slots index) "value")))
        (define (get-value-borrowed [map : (& map Map)] [key : ,query-key-type]) : (BorrowedValueLookup
            map)
          ,get-value-borrowed-body)
        (define (borrowed-value-found? [lookup : (BorrowedValueLookup map)]) : bool
          (match lookup
            [(BorrowedValueFound _) true]
            [(BorrowedValueMissing) false]))
        (define (contains-borrowed? [map : (& map Map)] [key : ,query-key-type]) : bool
          (>= (find-index map key) 0))
        (define (contains? [map : (& map Map)] [key : ,K]) : bool
          (contains-borrowed? map ,owned-query-key))
        (define (grow! [map : (&mut map Map)]) : unit
          (let
            [old-capacity : i64 (capacity-mut map)]
            ;; `slots` is a public field, so the old length need not be a
            ;; power of two. Rounding keeps the rehash walk below a full cycle
            ;; over `fresh`, which holds more slots than the old table, so
            ;; each unbounded placement loop reaches an Empty slot.
            [new-capacity : i64
              (round-capacity
                (stdlib.checked_size.add old-capacity old-capacity))]
            [fresh : (__tl_dyn-array GeneratedHashmapSlot)
              (__tl_make-array GeneratedHashmapSlot ,grow-alloc-count)]
            [scan : i64 0]
            ;; Read the capacity back off `fresh` and mask with that, under an
            ;; explicit `cap >= 1` guard. `__tl_array-length fresh` is
            ;; `new-capacity` (or `new-capacity + 2` for scalar sentinel slots)
            ;; by construction, so the arithmetic is unchanged -- but it gives
            ;; the optimizer ONE value serving as both the mask base and the
            ;; bound on every `array-ref fresh`, which is what lets it prove
            ;; `hash & (cap - 1)` is in range and drop the probe-loop bounds
            ;; checks. Masking only bounds the index when `cap >= 1` (at
            ;; `cap = 0` the mask is -1 and masking bounds nothing), so the
            ;; guard is what makes the proof available rather than decoration.
            [cap : i64 ,grow-cap-expr]
            [mask : i64 (- cap 1)]
            (if (>= cap 1)
              ,grow-rehash-body
              unit)
            (set! map.slots fresh)
            (set! map.growth-limit (growth-limit-for cap))))
        (define (needs-grow? [map : (&mut map Map)]) : bool
          (>= map.len map.growth-limit))
        ,insert-sentinel-decl
        (define (insert-ref! [map : (&mut map Map)] [key : ,K] [value : ,V]) : unit
          ,insert-ref-body)
        (define (insert-or-update-ref!
          [map : (&mut map Map)]
          [key : ,K]
          [value : ,V]) : unit
          (insert-ref! map key value))
        (define (insert-if-absent-ref!
          [map : (&mut map Map)]
          [key : ,K]
          [value : ,V]) : bool
          ,insert-if-absent-ref-body)
        (define (remove-borrowed-ref!
          [map : (&mut map Map)]
          [key : ,query-key-type]) : RemoveResult
          ,remove-borrowed-ref-body)
        (define (remove-ref! [map : (&mut map Map)] [key : ,K]) : RemoveResult
          (remove-borrowed-ref! map ,owned-query-key))
        (define (remove-ok? [result : RemoveResult]) : bool
          (match result
            [(RemoveOk) true]
            [(RemoveMissing) false]))
        (define (entry-or-insert-ref!
          [map : (&mut map Map)]
          [key : ,K]
          [default-value : ,V]) : EntryOrInsertResult
          (match (get-borrowed (& map) ,owned-query-key)
            [(LookupFound value) (EntryOrInsertFound value)]
            [(LookupMissing)
              (insert-ref! map key (stdlib.clone.deep default-value))
              (EntryOrInsertInserted default-value)]))
        (define (entry-or-insert-inserted? [result : EntryOrInsertResult]) : bool
          (match result
            [(EntryOrInsertInserted _) true]
            [(EntryOrInsertFound _) false]))
        (define (entry-or-insert-value-or
          [result : EntryOrInsertResult]
          [fallback : ,V]) : ,V
          (match result
            [(EntryOrInsertFound value) value]
            [(EntryOrInsertInserted value) value]))
        (define (get-mut-entry-borrowed
          [map : (&mut map Map)]
          [key : ,query-key-type]) : (MutEntry map)
          (let
            [hash : i64 (hash-key ,reusable-hash-arg)]
            [slots : (&mut map (__tl_dyn-array GeneratedHashmapSlot))
              (&mut map.slots)]
            [result : GeneratedHashmapProbe
              (probe (& slots) ,mut-entry-probe-cap ,reusable-query-key hash)]
            (match result
              [(GeneratedHashmapProbe.Found index)
                (MutEntry slots index true ,query-owned-key hash)]
              [(GeneratedHashmapProbe.Absent index)
                (MutEntry slots index false ,query-owned-key hash)]
              [GeneratedHashmapProbe.Full
                (MutEntry slots -1 false ,query-owned-key hash)])))
        (define (get-mut-entry [map : (&mut map Map)] [key : ,K]) : (MutEntry
            map)
          (get-mut-entry-borrowed map ,owned-query-key))
        (define (mut-entry-present? [entry : (& entry (MutEntry map))]) : bool
          entry.present)
        (define (mut-entry-value-or
          [entry : (& entry (MutEntry map))]
          [fallback : ,V]) : ,V
          ,mut-entry-value-or-body)
        (define (mut-entry-set! [entry : (MutEntry map)] [value : ,V]) : unit
          ,mut-entry-set-body)
        (define (next-occupied [map : (& map Map)] [from : i64]) : i64
          ,next-occupied-body)
        (define (entry-at [map : (& map Map)] [index : i64]) : Entry
          ,entry-at-body)
        (define (entry-value-or [entry : Entry] [fallback : ,V]) : ,V
          (match entry
            [(EntrySome _ value) value]
            [(EntryNone) fallback]))
        (defmacro (insert! [place : Expr] [key : Expr] [value : Expr]) : unit
          (expr-mut-call2 (expr-var ,insert-helper-name) place key value))
        (defmacro (insert-or-update! [place : Expr] [key : Expr] [value : Expr]) : unit
          (expr-mut-call2
            (expr-var ,insert-or-update-helper-name)
            place
            key
            value))
        (defmacro (insert-if-absent! [place : Expr] [key : Expr] [value : Expr]) : bool
          (expr-mut-call2
            (expr-var ,insert-if-absent-helper-name)
            place
            key
            value))
        (defmacro (remove! [place : Expr] [key : Expr]) : RemoveResult
          (expr-mut-call1 (expr-var ,remove-helper-name) place key))
        (defmacro (remove-borrowed! [place : Expr] [key : Expr]) : RemoveResult
          (expr-mut-call1 (expr-var ,remove-borrowed-helper-name) place key))
        (defmacro (entry-or-insert!
          [place : Expr]
          [key : Expr]
          [default-value : Expr]) : EntryOrInsertResult
          (expr-mut-call2
            (expr-var ,entry-or-insert-helper-name)
            place
            key
            default-value))))))

;; Aggregate fixture types exercise generated struct/enum values and nested
;; nominal keys without retaining any concrete map implementation.
(cfg
  test
  (defstruct HashPayload
    (score i64)
    (weight i64)))

(cfg
  test
  (defenum HashState
    (HashReady i64)
    (HashFailed)
    (HashPaused i64)))

(cfg
  test
  (defstruct HashPoint
    (x i64)
    (enabled bool)
    (label String)
    (code char)))

(cfg
  test
  (defenum HashTag
    (HashTagNone)
    (HashTagNumber i64)
    (HashTagOtherNumber i64)
    (HashTagText bool String char)))

(cfg
  test
  (defstruct HashNestedKey
    (point HashPoint)
    (tag HashTag)))

(cfg test (stdlib.clone.gen-clone HashPoint))

(cfg test (stdlib.clone.gen-clone HashTag))

(cfg test (stdlib.clone.gen-clone HashNestedKey))

(cfg test (stdlib.eq.gen HashPoint))

(cfg test (stdlib.hash.gen HashPoint))

(cfg test (stdlib.eq.gen HashTag))

(cfg test (stdlib.hash.gen HashTag))

(cfg test (stdlib.eq.gen HashNestedKey))

(cfg test (stdlib.hash.gen HashNestedKey))

(cfg test (import stdlib.test))
(cfg test (import (hashmap String i64) as hashmap_string_i64))
(cfg test (import (hashmap String String) as hashmap_string_string))
(cfg test (import (hashmap i64 i64) as hashmap_i64_i64))
(cfg test (import (hashmap i64 String) as hashmap_i64_string))
(cfg test (import (hashmap String HashPayload) as hashmap_string_payload))
(cfg test (import (hashmap i64 HashState) as hashmap_i64_state))
(cfg test (import (hashmap HashNestedKey i64) as hashmap_nested_i64))

;: Compare an owned test string without borrowing a temporary call result.
(cfg
  test
  (define (hashmap-test-assert-string
    [actual : String]
    [expected : String]
    [message : String]) : unit
    (test.assert-string-eq (& actual) (& expected) message)))

;: Test helper for aggregate values.
(cfg
  test
  (define (hash-payload-score [value : HashPayload]) : i64
    (+ value.score value.weight)))

;: Test helper for aggregate enum values.
(cfg
  test
  (define (hash-state-score [value : HashState]) : i64
    (match value
      [(HashReady score) score]
      [(HashFailed) -1]
      [(HashPaused score) (- 0 score)])))

;: Stable nested-key fixture.
(cfg
  test
  (define (hash-key-alpha) : HashNestedKey
    (HashNestedKey (HashPoint 1 true "alpha" 'A') (HashTagNumber 7))))

;: Equal-but-distinct nested-key fixture.
(cfg
  test
  (define (hash-key-alpha-copy) : HashNestedKey
    (HashNestedKey (HashPoint 1 true "alpha" 'A') (HashTagNumber 7))))

;: Same payload with a distinct enum tag.
(cfg
  test
  (define (hash-key-beta) : HashNestedKey
    (HashNestedKey (HashPoint 1 true "alpha" 'A') (HashTagOtherNumber 7))))

;: Missing nested-key fixture.
(cfg
  test
  (define (hash-key-missing) : HashNestedKey
    (HashNestedKey (HashPoint 99 false "missing" 'M') (HashTagNumber 7))))

(cfg
  test
  (test
    hashmap-generated-string-and-i64-families
    (let
      [sm : hashmap_string_i64.Map (hashmap_string_i64.with-capacity 1)]
      [im : hashmap_i64_i64.Map (hashmap_i64_i64.with-capacity 1)]
      (hashmap_string_i64.insert! sm "alpha" 10)
      (hashmap_string_i64.insert! sm "beta" 20)
      (hashmap_i64_i64.insert! im 1 100)
      (hashmap_i64_i64.insert! im 2 200)
      (test.assert-i64-eq
        (hashmap_string_i64.lookup-value-or
          (hashmap_string_i64.get (& sm) "alpha")
          -1)
        10
        "generated string-key lookup")
      (test.assert-i64-eq
        (hashmap_i64_i64.get-value-or (& im) 2 -1)
        200
        "generated i64-key lookup")
      (test.assert-true
        (hashmap_string_i64.remove-ok? (hashmap_string_i64.remove! sm "beta"))
        "generated string-key remove")
      (test.assert-true
        (hashmap_i64_i64.insert-if-absent! im 3 300)
        "generated i64 insert-if-absent")
      (let
        [old-capacity : i64 (hashmap_i64_i64.capacity (& im))]
        (hashmap_i64_i64.remove! im 1)
        (hashmap_i64_i64.clear-ref! (&mut im))
        (test.assert-true
          (hashmap_i64_i64.is-empty? (& im))
          "generated i64 clear empties map")
        (test.assert-i64-eq
          (hashmap_i64_i64.capacity (& im))
          old-capacity
          "generated i64 clear retains capacity")
        (test.assert-i64-eq
          (hashmap_i64_i64.deleted (& im))
          0
          "generated i64 clear removes tombstones")
        (hashmap_i64_i64.insert! im 4 400)
        (test.assert-i64-eq
          (hashmap_i64_i64.get-value-or (& im) 4 -1)
          400
          "generated i64 insert after clear")))))

(cfg
  test
  (test
    hashmap-generated-string-values-and-mut-entry
    (let
      [key : String "alpha"]
      [sm : hashmap_string_string.Map (hashmap_string_string.new)]
      [im : hashmap_i64_string.Map (hashmap_i64_string.new)]
      (hashmap_string_string.insert! sm "alpha" "red")
      (hashmap_string_string.insert! sm "alpha" "blue")
      (hashmap_i64_string.insert! im 7 "seven")
      (let
        [entry : (hashmap_string_string.MutEntry sm)
          (hashmap_string_string.get-mut-entry-borrowed (&mut sm) (& key))]
        (test.assert-true
          (hashmap_string_string.mut-entry-present? entry)
          "generated mut entry present")
        (hashmap_string_string.mut-entry-set! entry "green"))
      (hashmap-test-assert-string
        (hashmap_string_string.lookup-value-or
          (hashmap_string_string.get (& sm) "alpha")
          "missing")
        "green"
        "generated string value update")
      (test.assert-true
        (hashmap_i64_string.borrowed-value-found?
          (hashmap_i64_string.get-value-borrowed (& im) 7))
        "generated borrowed string value"))))

(cfg
  test
  (test
    hashmap-generated-aggregate-families
    (let
      [alpha : HashNestedKey (hash-key-alpha)]
      [equal-alpha : HashNestedKey (hash-key-alpha-copy)]
      [beta : HashNestedKey (hash-key-beta)]
      [nested : hashmap_nested_i64.Map (hashmap_nested_i64.new)]
      [payloads : hashmap_string_payload.Map (hashmap_string_payload.new)]
      [states : hashmap_i64_state.Map (hashmap_i64_state.new)]
      (hashmap_nested_i64.insert! nested alpha 11)
      (hashmap_nested_i64.insert! nested beta 22)
      (hashmap_string_payload.insert! payloads "p" (HashPayload 3 4))
      (hashmap_i64_state.insert! states 1 (HashPaused 7))
      (hashmap_string_payload.insert! payloads "p" (HashPayload 5 6))
      (hashmap_i64_state.insert! states 1 (HashReady 9))
      (let
        [entry : (hashmap_string_payload.MutEntry payloads)
          (hashmap_string_payload.get-mut-entry (&mut payloads) "p")]
        (hashmap_string_payload.mut-entry-set! entry (HashPayload 7 8)))
      (let
        [entry : (hashmap_i64_state.MutEntry states)
          (hashmap_i64_state.get-mut-entry (&mut states) 1)]
        (hashmap_i64_state.mut-entry-set! entry (HashPaused 4)))
      (test.assert-i64-eq
        (hashmap_nested_i64.lookup-value-or
          (hashmap_nested_i64.get (& nested) equal-alpha)
          -1)
        11
        "generated aggregate key equality")
      (test.assert-i64-eq
        (hash-payload-score
          (hashmap_string_payload.lookup-value-or
            (hashmap_string_payload.get (& payloads) "p")
            (HashPayload 0 0)))
        15
        "generated aggregate struct update and mut entry")
      (test.assert-i64-eq
        (hash-state-score
          (hashmap_i64_state.lookup-value-or
            (hashmap_i64_state.get (& states) 1)
            (HashFailed)))
        -4
        "generated aggregate enum update and mut entry"))))

(cfg
  test
  (test
    hashmap-generated-insert-update-tombstone-grow-parity
    (let
      [scalar : hashmap_i64_i64.Map (hashmap_i64_i64.with-capacity 4)]
      [general : hashmap_string_i64.Map (hashmap_string_i64.with-capacity 4)]
      [inactive-scalar : hashmap_i64_i64.Map (hashmap_i64_i64.with-capacity 1)]
      [inactive-general : hashmap_string_i64.Map
        (hashmap_string_i64.with-capacity 1)]
      (let
        [entry : (hashmap_i64_i64.MutEntry inactive-scalar)
          (hashmap_i64_i64.MutEntry (&mut inactive-scalar.slots) 0 true 99 0)]
        (hashmap_i64_i64.mut-entry-set! entry 77))
      (test.assert-i64-eq
        (hashmap_i64_i64.len (& inactive-scalar))
        0
        "present bit cannot make an empty slot writable")
      (hashmap_string_i64.insert! inactive-general "stale" 1)
      (test.assert-true
        (hashmap_string_i64.remove-ok?
          (hashmap_string_i64.remove! inactive-general "stale"))
        "stale-entry fixture creates a tombstone")
      (let
        [entry : (hashmap_string_i64.MutEntry inactive-general)
          (hashmap_string_i64.MutEntry
            (&mut inactive-general.slots)
            0
            true
            "stale"
            0)]
        (hashmap_string_i64.mut-entry-set! entry 77))
      (test.assert-i64-eq
        (hashmap_string_i64.lookup-value-or
          (hashmap_string_i64.get (& inactive-general) "stale")
          -1)
        -1
        "present bit cannot make a tombstone payload writable")
      (hashmap_i64_i64.insert! scalar 1 10)
      (hashmap_string_i64.insert! general "one" 10)
      (hashmap_i64_i64.insert! scalar 1 11)
      (hashmap_string_i64.insert! general "one" 11)
      (let
        [entry : (hashmap_i64_i64.MutEntry scalar)
          (hashmap_i64_i64.get-mut-entry (&mut scalar) 1)]
        (hashmap_i64_i64.mut-entry-set! entry 13))
      (let
        [entry : (hashmap_string_i64.MutEntry general)
          (hashmap_string_i64.get-mut-entry (&mut general) "one")]
        (hashmap_string_i64.mut-entry-set! entry 13))
      (test.assert-i64-eq
        (hashmap_i64_i64.get-value-or (& scalar) 1 -1)
        13
        "scalar insert and mut entry update in place")
      (test.assert-i64-eq
        (hashmap_string_i64.lookup-value-or
          (hashmap_string_i64.get (& general) "one")
          -1)
        13
        "general insert and mut entry update in place")
      (test.assert-true
        (hashmap_i64_i64.remove-ok? (hashmap_i64_i64.remove! scalar 1))
        "scalar remove creates tombstone")
      (test.assert-true
        (hashmap_string_i64.remove-ok?
          (hashmap_string_i64.remove! general "one"))
        "general remove creates tombstone")
      (test.assert-i64-eq
        (hashmap_i64_i64.deleted (& scalar))
        1
        "scalar tombstone count after remove")
      (test.assert-i64-eq
        (hashmap_string_i64.deleted (& general))
        1
        "general tombstone count after remove")
      (hashmap_i64_i64.insert! scalar 1 12)
      (hashmap_string_i64.insert! general "one" 12)
      (test.assert-i64-eq
        (hashmap_i64_i64.deleted (& scalar))
        0
        "scalar insert reuses one tombstone")
      (test.assert-i64-eq
        (hashmap_string_i64.deleted (& general))
        0
        "general insert reuses one tombstone")
      (hashmap_i64_i64.insert! scalar 2 20)
      (hashmap_i64_i64.insert! scalar 3 30)
      (hashmap_i64_i64.insert! scalar 4 40)
      (hashmap_string_i64.insert! general "two" 20)
      (hashmap_string_i64.insert! general "three" 30)
      (hashmap_string_i64.insert! general "four" 40)
      (test.assert-i64-eq
        (hashmap_i64_i64.capacity (& scalar))
        8
        "scalar growth runs exactly once before probing")
      (test.assert-i64-eq
        (hashmap_string_i64.capacity (& general))
        8
        "general growth runs exactly once before probing")
      (test.assert-i64-eq
        (hashmap_i64_i64.len (& scalar))
        4
        "scalar insert parity after growth")
      (test.assert-i64-eq
        (hashmap_string_i64.len (& general))
        4
        "general insert parity after growth")
      (test.assert-i64-eq
        (hashmap_i64_i64.get-value-or (& scalar) 1 -1)
        12
        "scalar tombstone value survives growth")
      (test.assert-i64-eq
        (hashmap_string_i64.lookup-value-or
          (hashmap_string_i64.get (& general) "one")
          -1)
        12
        "general tombstone value survives growth"))))

;: Key `j` (0 <= j < n) of a probe-distribution family: 0 is the #9555
;: `source * places + target` family (places = 4n, target = 3), 1 and 2 are
;: `j << 40` and `j << 48` (#10640), 3 is dense ids, 4 is `j + (j << 32)`,
;: 5 is a fixed pseudo-random sequence, and 6 is `(j << 16) * (2^32 + 1)`,
;: whose top half equals its bottom half above the mask.
(cfg
  test
  (define (hashmap-test-family-key [family : i64] [n : i64] [j : i64]) : i64
    (match family
      [0 (+ (* (+ j 1) (* n 4)) 3)]
      [1 (shl j 40)]
      [2 (shl j 48)]
      [3 j]
      [4 (+ j (shl j 32))]
      [6 (* (shl j 16) 4294967297)]
      [_
        (let
          [x : i64 (* (+ j 1) -7046029254386353131)]
          (* (bit-xor x (shr x 29)) -4658895280553007687))])))

;: Insert n keys of a `hashmap-test-family-key` family and return the
;: linear-probe displacement summed over every key, replayed through the map's
;: own `slot-index` at its final capacity. Every key must round-trip through
;: the real map.
(cfg
  test
  (define (hashmap-test-family-probes [family : i64] [n : i64]) : i64
    (let
      [m : hashmap_i64_i64.Map (hashmap_i64_i64.new)]
      [occupied : (Array i64 8192) (make-array i64 8192)]
      [j : i64 0]
      [probes : i64 0]
      (while (< j n)
        (hashmap_i64_i64.insert! m (hashmap-test-family-key family n j) j)
        (set! j (+ j 1)))
      (test.assert-i64-eq
        (hashmap_i64_i64.len (& m))
        n
        "family keys are distinct")
      (set! j 0)
      (while (< j n)
        (test.assert-i64-eq
          (hashmap_i64_i64.get-value-or
            (& m)
            (hashmap-test-family-key family n j)
            -1)
          j
          "family key round-trips")
        (set! j (+ j 1)))
      (let
        [mask : i64 (- (hashmap_i64_i64.capacity (& m)) 1)]
        (test.assert-true (< mask 8192) "family table fits the replay array")
        (set! j 0)
        (while (< j n)
          (let
            [cursor : i64
              (hashmap_i64_i64.slot-index
                (hashmap_i64_i64.hash-key (hashmap-test-family-key family n j))
                mask)]
            (while (= (array-ref occupied cursor) 1)
              (set! cursor (bit-and (+ cursor 1) mask))
              (set! probes (+ probes 1)))
            (set! (array-ref occupied cursor) 1))
          (set! j (+ j 1))))
      probes)))

;: The #9555 family keeps its own bound: at most one probe per key.
(cfg
  test
  (test
    hashmap-i64-structured-keys-spread-across-buckets
    (let
      [small : i64 (hashmap-test-family-probes 0 1024)]
      [large : i64 (hashmap-test-family-probes 0 4096)]
      (test.assert-true (<= small 1024) "N=1024 structured keys probe linearly")
      (test.assert-true (<= large 4096) "N=4096 structured keys probe linearly"))))

;: The tables end at load factor 1/2, where uniform hashing displaces about
;: n/2 keys in total, so `4 * n` leaves a wide margin; a family that shares
;: one probe chain costs about n^2 / 2.
(cfg
  test
  (test
    hashmap-i64-key-families-spread-across-buckets
    (let
      [family : i64 1]
      (while (<= family 6)
        (let
          [small : i64 (hashmap-test-family-probes family 2048)]
          [large : i64 (hashmap-test-family-probes family 4096)]
          (test.assert-true (<= small 8192) "N=2048 family keys probe linearly")
          (test.assert-true
            (<= large 16384)
            "N=4096 family keys probe linearly"))
        (set! family (+ family 1))))))

;: Dense ids below the capacity take distinct home slots.
(cfg
  test
  (test
    hashmap-i64-dense-ids-take-distinct-slots
    (test.assert-i64-eq
      (+
        (hashmap-test-family-probes 3 2048)
        (hashmap-test-family-probes 3 4096))
      0
      "dense ids never probe")))

;: Exhaustive semantics for sentinel keys (`0` and `i64::MIN`) alongside
;: ordinary keys across every scalar i64 -> i64 API, growth, tombstones,
;: cloning, ZII, clearing, and iteration.
(cfg
  test
  (test
    hashmap-i64-sentinel-keys-exact-semantics
    (let
      [kmin : i64 (- -9223372036854775807 1)]
      [m : hashmap_i64_i64.Map (hashmap_i64_i64.with-capacity 4)]
      (test.assert-false (hashmap_i64_i64.contains? (& m) 0) "0 starts absent")
      (test.assert-false
        (hashmap_i64_i64.contains? (& m) kmin)
        "i64::MIN starts absent")
      (test.assert-i64-eq
        (hashmap_i64_i64.get-value-or (& m) 0 -99)
        -99
        "0 missing fallback")
      (test.assert-i64-eq
        (hashmap_i64_i64.get-value-or (& m) kmin -99)
        -99
        "i64::MIN missing fallback")
      (test.assert-false
        (hashmap_i64_i64.remove-ok? (hashmap_i64_i64.remove! m 0))
        "remove absent 0")
      (test.assert-false
        (hashmap_i64_i64.remove-ok? (hashmap_i64_i64.remove! m kmin))
        "remove absent i64::MIN")
      (hashmap_i64_i64.insert! m 0 100)
      (hashmap_i64_i64.insert! m kmin 200)
      (hashmap_i64_i64.insert! m -1 300)
      (hashmap_i64_i64.insert! m 1 400)
      (test.assert-i64-eq
        (hashmap_i64_i64.len (& m))
        4
        "len includes 0, i64::MIN, -1, 1")
      (test.assert-true (hashmap_i64_i64.contains? (& m) 0) "contains 0")
      (test.assert-true
        (hashmap_i64_i64.contains-borrowed? (& m) kmin)
        "contains-borrowed i64::MIN")
      (test.assert-i64-eq
        (hashmap_i64_i64.get-value-or (& m) 0 -1)
        100
        "get-value-or 0")
      (test.assert-i64-eq
        (hashmap_i64_i64.lookup-value-or (hashmap_i64_i64.get (& m) kmin) -1)
        200
        "get i64::MIN")
      (test.assert-i64-eq
        (hashmap_i64_i64.lookup-value-or
          (hashmap_i64_i64.get-borrowed (& m) 0)
          -1)
        100
        "get-borrowed 0")
      (test.assert-true
        (hashmap_i64_i64.borrowed-value-found?
          (hashmap_i64_i64.get-value-borrowed (& m) 0))
        "get-value-borrowed 0")
      (test.assert-true
        (hashmap_i64_i64.borrowed-value-found?
          (hashmap_i64_i64.get-value-borrowed (& m) kmin))
        "get-value-borrowed i64::MIN")
      ;; Overwrite and insert-if-absent on sentinel keys preserve len.
      (hashmap_i64_i64.insert-or-update! m 0 101)
      (hashmap_i64_i64.insert! m kmin 201)
      (test.assert-false
        (hashmap_i64_i64.insert-if-absent! m 0 999)
        "insert-if-absent 0 already present")
      (test.assert-false
        (hashmap_i64_i64.insert-if-absent! m kmin 999)
        "insert-if-absent i64::MIN already present")
      (test.assert-i64-eq
        (hashmap_i64_i64.len (& m))
        4
        "overwrites preserve len")
      (test.assert-i64-eq
        (hashmap_i64_i64.get-value-or (& m) 0 -1)
        101
        "overwrite 0")
      (test.assert-i64-eq
        (hashmap_i64_i64.get-value-or (& m) kmin -1)
        201
        "overwrite i64::MIN")
      ;; MutEntry reads and writes sentinel keys in place.
      (let
        [e0 : (hashmap_i64_i64.MutEntry m)
          (hashmap_i64_i64.get-mut-entry (&mut m) 0)]
        (test.assert-true
          (hashmap_i64_i64.mut-entry-present? (& e0))
          "mut-entry 0 present")
        (test.assert-i64-eq
          (hashmap_i64_i64.mut-entry-value-or (& e0) -1)
          101
          "mut-entry 0 value")
        (hashmap_i64_i64.mut-entry-set! e0 102))
      (let
        [em : (hashmap_i64_i64.MutEntry m)
          (hashmap_i64_i64.get-mut-entry (&mut m) kmin)]
        (test.assert-true
          (hashmap_i64_i64.mut-entry-present? (& em))
          "mut-entry i64::MIN present")
        (test.assert-i64-eq
          (hashmap_i64_i64.mut-entry-value-or (& em) -1)
          201
          "mut-entry i64::MIN value")
        (hashmap_i64_i64.mut-entry-set! em 202))
      (test.assert-i64-eq
        (hashmap_i64_i64.get-value-or (& m) 0 -1)
        102
        "mut-entry-set 0")
      (test.assert-i64-eq
        (hashmap_i64_i64.get-value-or (& m) kmin -1)
        202
        "mut-entry-set i64::MIN")
      ;; Iteration yields 0, i64::MIN, -1, and 1.
      (let
        [end : i64 (hashmap_i64_i64.iter-end (& m))]
        [idx : i64 (hashmap_i64_i64.next-occupied (& m) 0)]
        [seen : i64 0]
        [saw-zero : bool false]
        [saw-min : bool false]
        [val-sum : i64 0]
        (while (< idx end)
          (match (hashmap_i64_i64.entry-at (& m) idx)
            [(EntrySome k v)
              (set! seen (+ seen 1))
              (set! val-sum (+ val-sum v))
              (if (= k 0)
                (set! saw-zero true)
                unit)
              (if (= k kmin)
                (set! saw-min true)
                unit)]
            [(EntryNone) unit])
          (set! idx (hashmap_i64_i64.next-occupied (& m) (+ idx 1))))
        (test.assert-i64-eq seen 4 "iteration sees all 4 entries")
        (test.assert-true saw-zero "iteration yields key 0")
        (test.assert-true saw-min "iteration yields key i64::MIN")
        (test.assert-i64-eq val-sum 1004 "iteration sums all values"))
      ;; Remove, tombstone reuse, grow/rehash, and re-insert.
      (test.assert-true
        (hashmap_i64_i64.remove-ok? (hashmap_i64_i64.remove! m 0))
        "remove 0")
      (test.assert-false (hashmap_i64_i64.contains? (& m) 0) "0 gone")
      (test.assert-true (hashmap_i64_i64.contains? (& m) kmin) "i64::MIN kept")
      (test.assert-true
        (hashmap_i64_i64.remove-ok? (hashmap_i64_i64.remove-borrowed! m kmin))
        "remove i64::MIN")
      (test.assert-false (hashmap_i64_i64.contains? (& m) kmin) "i64::MIN gone")
      (test.assert-i64-eq
        (hashmap_i64_i64.len (& m))
        2
        "len after removing both sentinels")
      (test.assert-i64-eq
        (hashmap_i64_i64.deleted (& m))
        0
        "removing sentinels creates no table tombstones")
      (match (hashmap_i64_i64.entry-or-insert! m 0 555)
        [(EntryOrInsertInserted v)
          (test.assert-i64-eq v 555 "entry-or-insert inserts 0")]
        [_ (test.assert-true false "entry-or-insert should insert 0")])
      (match (hashmap_i64_i64.entry-or-insert! m kmin 666)
        [(EntryOrInsertInserted v)
          (test.assert-i64-eq v 666 "entry-or-insert inserts i64::MIN")]
        [_ (test.assert-true false "entry-or-insert should insert i64::MIN")])
      (test.assert-true
        (hashmap_i64_i64.remove-ok? (hashmap_i64_i64.remove! m -1))
        "remove -1 makes tombstone")
      (hashmap_i64_i64.insert! m 2 20)
      (hashmap_i64_i64.insert! m 3 30)
      (hashmap_i64_i64.insert! m 4 40)
      (hashmap_i64_i64.insert! m 5 50)
      (hashmap_i64_i64.insert! m 6 60)
      (hashmap_i64_i64.insert! m 7 70)
      (hashmap_i64_i64.grow! (&mut m))
      (test.assert-i64-eq
        (hashmap_i64_i64.get-value-or (& m) 0 -1)
        555
        "0 survives grow")
      (test.assert-i64-eq
        (hashmap_i64_i64.get-value-or (& m) kmin -1)
        666
        "i64::MIN survives grow")
      (test.assert-i64-eq
        (hashmap_i64_i64.get-value-or (& m) -1 -1)
        -1
        "removed -1 stays absent after grow")
      ;; Clone preserves sentinel keys.
      (let
        [copy : hashmap_i64_i64.Map (hashmap_i64_i64.clone-map (& m))]
        (test.assert-i64-eq
          (hashmap_i64_i64.get-value-or (& copy) 0 -1)
          555
          "clone preserves 0")
        (test.assert-i64-eq
          (hashmap_i64_i64.get-value-or (& copy) kmin -1)
          666
          "clone preserves i64::MIN")
        (test.assert-i64-eq
          (hashmap_i64_i64.len (& copy))
          (hashmap_i64_i64.len (& m))
          "clone preserves len"))
      ;; Clear removes sentinel keys as well as table slots.
      (hashmap_i64_i64.clear-ref! (&mut m))
      (test.assert-i64-eq (hashmap_i64_i64.len (& m)) 0 "clear resets len")
      (test.assert-false (hashmap_i64_i64.contains? (& m) 0) "clear drops 0")
      (test.assert-false
        (hashmap_i64_i64.contains? (& m) kmin)
        "clear drops i64::MIN")
      ;; ZII map supports inserting sentinel keys first.
      (let
        [zii : (Array hashmap_i64_i64.Map 1) (make-array hashmap_i64_i64.Map 1)]
        (hashmap_i64_i64.insert-ref! (&mut (array-ref zii 0)) 0 11)
        (hashmap_i64_i64.insert-ref! (&mut (array-ref zii 0)) kmin 22)
        (hashmap_i64_i64.insert-ref! (&mut (array-ref zii 0)) 3 33)
        (test.assert-i64-eq
          (hashmap_i64_i64.len (& (array-ref zii 0)))
          3
          "zii sentinel inserts len")
        (test.assert-i64-eq
          (hashmap_i64_i64.get-value-or (& (array-ref zii 0)) 0 -1)
          11
          "zii sentinel 0")
        (test.assert-i64-eq
          (hashmap_i64_i64.get-value-or (& (array-ref zii 0)) kmin -1)
          22
          "zii sentinel i64::MIN")
        (test.assert-i64-eq
          (hashmap_i64_i64.get-value-or (& (array-ref zii 0)) 3 -1)
          33
          "zii normal key after sentinels")))))