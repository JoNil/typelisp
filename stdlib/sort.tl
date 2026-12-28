;# Stable deterministic sort helpers for generated stdlib vectors.
;#
;# This module follows the generated concrete collection model. `(vec T)`
;# emits a module that sorts the matching `(vector T)` module's `Vec` in place.
;# Scalars expose `(sort! (&mut v))`; `String` exposes `(sort! (&mut v))` for
;# lexicographical byte order and `(sort-by! (&mut v) less?)` with a borrowed
;# `(-> (& str) (& str) bool)` comparator for custom ordering; `unit` exposes
;# `(sort! (&mut v) less?)` with `(-> unit unit bool)`; all other types
;# (including structs, enums, tuples, arrays, and `:cleanup`-owning types)
;# expose zero-clone `(sort! (&mut v) less?)` with a borrowed
;# `(-> (& T) (& T) bool)` comparator.
;#
;# Generated sorts use a stable bottom-up merge sort. Runs of at most 16
;# elements use insertion sort; larger inputs allocate O(n) scratch storage in
;# the active arena. Only the live prefix `[0, len)` of the existing backing
;# array is mutated; spare capacity `[len, capacity)` is never read or written.
;# For `:cleanup`-owning types, public `Vec` operations keep `live[0..len)`
;# densely true; `sort!` validates `0 <= len <= len(slots), len(live)` up front,
;# aborts via `tl_oob_abort` if `len` is out of bounds or any slot in `[0, len)`
;# has `live == false`, and moves elements without cloning or extra cleanups.
;#
;# Usage: `(import stdlib.sort)`
;#
;# ```typelisp
;# (import stdlib.vector)
;# (import stdlib.sort)
;#
;# (import (stdlib.vector.vector i64) as ivec)
;# (import (stdlib.sort.vec i64) as isort)
;#
;# (define (main) : i64
;#   (let
;#     [v : ivec.Vec (ivec.new)]
;#     (begin
;#       (ivec.push-ref! (&mut v) 3)
;#       (ivec.push-ref! (&mut v) 1)
;#       (ivec.push-ref! (&mut v) 2)
;#       (isort.sort! (&mut v))
;#       (+ (ivec.get (& v) 0 0) (ivec.get (& v) 2 0)))))
;# ```
(import stdlib.comptime)

;; lint-allow: unused-import
(import stdlib.string)

;; lint-allow: unused-import
(import stdlib.vector)

;: Return the character code at `idx` in borrowed text.
(define (char-code-at [text : (& text str)] [idx : i64]) : i64
  (cast (string-ref text idx) : i64))

;: Return true when `left` is lexicographically before `right` by character
;: code. Prefixes sort before longer strings with the same prefix.
(define (string-less-borrowed? [left : (& left str)] [right : (& right str)]) : bool
  (let
    [left-len : i64 (string-length left)]
    [right-len : i64 (string-length right)]
    [limit : i64
      (if (< left-len right-len)
        left-len
        right-len)]
    [idx : i64 0]
    [done : bool false]
    [less : bool false]
    (while (and (not done) (< idx limit))
      (let
        [lc : i64 (stdlib.sort.char-code-at left idx)]
        [rc : i64 (stdlib.sort.char-code-at right idx)]
        (if (= lc rc)
          (set! idx (+ idx 1))
          (begin
            (set! less (< lc rc))
            (set! done true)))))
    (if done
      less
      (< left-len right-len))))

;: Emit a stable ascending merge-sort module for `(vector T)`.
;:
;: Scalars expose `(sort! (&mut v))` using `<`. `String` exposes zero-clone
;: `(sort! (&mut v))` for lexicographical order (`string-less-borrowed?`) and
;: `(sort-by! (&mut v) less?)` taking `(-> (& str) (& str) bool)` for custom
;: ordering (use `sort-by!` instead of 2-arg `sort!` on `String`). `unit`
;: exposes `(sort! (&mut v) less?)` taking `(-> unit unit bool)`. Other types
;: (including `:cleanup`-owning types) expose zero-clone `(sort! (&mut v) less?)`
;: taking `(-> (& T) (& T) bool)`. Runs <= 16 use insertion sort; larger inputs
;: merge bottom-up in O(n log n) time. Spare slots `[len, capacity)` are never
;: touched; `:cleanup` vectors validate `len` and abort via `tl_oob_abort` if
;: `len` is forged out of bounds or any slot in `[0, len)` has `live == false`.
(defmacro (vec [T : type]) : Module
  (let
    [module-name : comptime.Expr
      (comptime.expr-var
        (comptime.string-append "stdlib.vector.generated." (type-key T)))]
    [kind : String (type-kind T)]
    [scalar? : bool
      (match kind
        ["i64" true]
        ["i32" true]
        ["i16" true]
        ["i8" true]
        ["u64" true]
        ["u32" true]
        ["u16" true]
        ["u8" true]
        ["f64" true]
        ["f32" true]
        [_ false])]
    [string? : bool (string.eq kind "string")]
    [unit? : bool (string.eq kind "unit")]
    [cleanup-owning? : bool (type-cleanup-owning? T)]
    [default-order? : bool
      (if scalar?
        true
        string?)]
    [direct-move? : bool
      (if scalar?
        true
        unit?)]
    [slot-ref : comptime.Expr
      (if cleanup-owning?
        `v.state.slots
        `slots)]
    [empty : comptime.Expr
      (if string?
        `""
        `(let
          [z : (Array ,T 1) (make-array ,T 1)]
          (array-ref z 0)))]
    [take-i : comptime.Expr
      (if cleanup-owning?
        `(let
          [t : (Tuple bool ,T) (__tl_array-take! v.state.slots v.state.live i)]
          (if (tuple-ref t 0)
            (tuple-ref t 1)
            (stdlib.vector.tl_oob_abort)))
        (if direct-move?
          `(array-ref slots i)
          (comptime.expr-replace `(array-ref slots i) empty)))]
    [shift-prev : comptime.Expr
      (if cleanup-owning?
        `(let
          [t : (Tuple bool ,T)
            (__tl_array-take! v.state.slots v.state.live (- j 1))]
          (set-ref!
            v
            j
            (if (tuple-ref t 0)
              (tuple-ref t 1)
              (stdlib.vector.tl_oob_abort))))
        (if direct-move?
          `(set! (array-ref slots j) (array-ref slots (- j 1)))
          `(let
            [shifted : ,T
              ,(comptime.expr-replace `(array-ref slots (- j 1)) empty)]
            (set! (array-ref slots j) shifted))))]
    [put-j : comptime.Expr
      (if cleanup-owning?
        `(set-ref! v j value)
        `(set! (array-ref slots j) value))]
    [take-left : comptime.Expr
      (if direct-move?
        `(array-ref slots left-index)
        (comptime.expr-replace `(array-ref slots left-index) empty))]
    [take-right : comptime.Expr
      (if direct-move?
        `(array-ref slots right-index)
        (comptime.expr-replace `(array-ref slots right-index) empty))]
    [take-scratch : comptime.Expr
      (if direct-move?
        `(array-ref scratch out)
        (comptime.expr-replace `(array-ref scratch out) empty))]
    [decls : comptime.ExprList (comptime.expr-list-empty)]
    [pass : i64
      (if string?
        1
        0)]
    (while (>= pass 0)
      (let
        [cmp : comptime.Expr
          (if (if string?
            (= pass 0)
            false)
            `stdlib.sort.string-less-borrowed?
            `less?)]
        [insertion-less : comptime.Expr
          (if scalar?
            `(< value (array-ref slots (- j 1)))
            (if unit?
              `(less? value (array-ref slots (- j 1)))
              `(,cmp (& value) (& (array-ref ,slot-ref (- j 1))))))]
        [boundary-less : comptime.Expr
          (if scalar?
            `(< (array-ref slots mid) (array-ref slots (- mid 1)))
            (if unit?
              `(less? (array-ref slots mid) (array-ref slots (- mid 1)))
              `(,cmp
                (& (array-ref ,slot-ref mid))
                (& (array-ref ,slot-ref (- mid 1))))))]
        [right-before-left : comptime.Expr
          (if scalar?
            `(< (array-ref slots right-index) (array-ref slots left-index))
            (if unit?
              `(less?
                (array-ref slots right-index)
                (array-ref slots left-index))
              `(,cmp
                (& (array-ref ,slot-ref right-index))
                (& (array-ref ,slot-ref left-index)))))]
        [insertion-loop : comptime.Expr
          `(while (< chunk-start n)
            (let
              [chunk-end : i64
                (if (> 16 (- n chunk-start))
                  n
                  (+ chunk-start 16))]
              [i : i64 (+ chunk-start 1)]
              (while (< i chunk-end)
                (let
                  [value : ,T ,take-i]
                  [j : i64 i]
                  (while (if (> j chunk-start)
                    ,insertion-less
                    false)
                    ,shift-prev
                    (set! j (- j 1)))
                  ,put-j
                  (set! i (+ i 1))))
              (set! chunk-start chunk-end)))]
        [merge-pair : comptime.Expr
          (if cleanup-owning?
            `(let
              [span : i64 (- right left)]
              [left-index : i64 left]
              [right-index : i64 mid]
              [out : i64 0]
              (while (< out span)
                (let
                  [take-l : bool
                    (and
                      (< left-index mid)
                      (or (>= right-index right) (not ,right-before-left)))]
                  [src : i64
                    (if take-l
                      left-index
                      right-index)]
                  [t : (Tuple bool ,T)
                    (__tl_array-take! v.state.slots v.state.live src)]
                  [elem : ,T
                    (if (tuple-ref t 0)
                      (tuple-ref t 1)
                      (stdlib.vector.tl_oob_abort))]
                  (if (< out scratch.len)
                    (set-ref! (&mut scratch) out elem)
                    (push-ref! (&mut scratch) elem))
                  (if take-l
                    (set! left-index (+ left-index 1))
                    (set! right-index (+ right-index 1)))
                  (set! out (+ out 1))))
              (set! out 0)
              (while (< out span)
                (let
                  [t : (Tuple bool ,T)
                    (__tl_array-take!
                      scratch.state.slots
                      scratch.state.live
                      out)]
                  (set-ref!
                    v
                    (+ left out)
                    (if (tuple-ref t 0)
                      (tuple-ref t 1)
                      (stdlib.vector.tl_oob_abort)))
                  (set! out (+ out 1)))))
            `(let
              [left-index : i64 left]
              [right-index : i64 mid]
              [out : i64 left]
              (while (< out right)
                (let
                  [take-left : bool
                    (if (< left-index mid)
                      (if (< right-index right)
                        (not ,right-before-left)
                        true)
                      false)]
                  (if take-left
                    (begin
                      (set! (array-ref scratch out) ,take-left)
                      (set! left-index (+ left-index 1)))
                    (begin
                      (set! (array-ref scratch out) ,take-right)
                      (set! right-index (+ right-index 1))))
                  (set! out (+ out 1))))
              (set! out left)
              (while (< out right)
                (set! (array-ref slots out) ,take-scratch)
                (set! out (+ out 1)))))]
        [merge-loop : comptime.Expr
          `(while (< width n)
            (let
              [left : i64 0]
              (while (< left n)
                (let
                  [mid : i64
                    (if (> width (- n left))
                      n
                      (+ left width))]
                  [right : i64
                    (if (> width (- n mid))
                      n
                      (+ mid width))]
                  (if (if (< mid right)
                    ,boundary-less
                    false)
                    ,merge-pair
                    unit)
                  (set! left right)))
              (set!
                width
                (if (>= width (- n width))
                  n
                  (* width 2)))))]
        [merge-section : comptime.Expr
          (if cleanup-owning?
            `(with
              ([scratch (with-capacity n) cleanup-vec])
              (let
                [width : i64 16]
                ,merge-loop))
            `(let
              [scratch : (__tl_dyn-array ,T) (__tl_make-array ,T n)]
              [width : i64 16]
              ,merge-loop))]
        [sort-body : comptime.Expr
          (if cleanup-owning?
            `(begin
              (when
                (or
                  (< v.len 0)
                  (> v.len (array-length v.state.slots))
                  (> v.len (array-length v.state.live)))
                (stdlib.vector.tl_oob_abort))
              (let
                [n : i64 v.len]
                [chunk-start : i64 0]
                ,insertion-loop
                (if (> n 16)
                  ,merge-section
                  unit)))
            `(let
              [n : i64 (len-mut v)]
              [slots (slots-mut v)]
              [chunk-start : i64 0]
              ,insertion-loop
              (if (> n 16)
                ,merge-section
                unit)))]
        [decl : comptime.Expr
          (if default-order?
            (if (= pass 1)
              `(define (sort-by!
                [v : (&mut v Vec)]
                [less? : (-> (& str) (& str) bool)]) : unit
                ,sort-body)
              `(define (sort! [v : (&mut v Vec)]) : unit
                ,sort-body))
            (if unit?
              `(define (sort! [v : (&mut v Vec)] [less? : (-> ,T ,T bool)]) : unit
                ,sort-body)
              `(define (sort!
                [v : (&mut v Vec)]
                [less? : (-> (& ,T) (& ,T) bool)]) : unit
                ,sort-body)))]
        (set! decls (comptime.expr-list-cons decl decls))
        (set! pass (- pass 1))))
    `(begin
      (module ,module-name)
      ,@decls)))

;; Inline test coverage.
(cfg
  test
  (defstruct SortTestItem
    (key i64)
    (order i64)))

(cfg
  test
  (defstruct SortTestOwned
    (key i64)
    (label String)
    (order i64)))

(cfg
  test
  (define sort-test-owned-clone-count : i64
    0))

(cfg
  test
  (define (clone-sort-test-owned [src : (& src SortTestOwned)]) : SortTestOwned
    (set! sort-test-owned-clone-count (+ sort-test-owned-clone-count 1))
    (SortTestOwned src.key (string.copy (& src.label)) src.order)))

(cfg
  test
  (define sort-test-cleanup-count : i64
    0))
(cfg
  test
  (define sort-test-cleanup-seen : (__tl_dyn-array i64)
    (__tl_make-array i64 0)))

(cfg
  test
  (define (sort-test-cleanup-reset! [n : i64]) : unit
    (set! sort-test-cleanup-count 0)
    (set! sort-test-cleanup-seen (__tl_make-array i64 n))))

(cfg
  test
  (define (sort-test-record-cleanup [id : i64]) : unit
    (set! sort-test-cleanup-count (+ sort-test-cleanup-count 1))
    (when
      (and (>= id 0) (< id (array-length sort-test-cleanup-seen)))
      (set!
        (array-ref sort-test-cleanup-seen id)
        (+ (array-ref sort-test-cleanup-seen id) 1)))))

(cfg
  test
  (defstruct SortTestTracked
    (:cleanup cleanup-sort-test-tracked)
    (key i64)
    (label String)
    (order i64)
    (id i64 (:cleanup sort-test-record-cleanup))))

(cfg test (import stdlib.clone))
(cfg test (import stdlib.eq))
(cfg test (import stdlib.profile))

(cfg test (stdlib.eq.gen SortTestItem))

(cfg test (stdlib.eq.gen SortTestOwned))

(cfg test (import stdlib.str_cat))
(cfg test (import stdlib.test))
(cfg test (import (stdlib.vector.vector i64) as i64v))
(cfg test (import (stdlib.sort.vec i64) as i64sort))
(cfg test (import (stdlib.sort.vec i64) as i64sort_again))
(cfg test (import (stdlib.vector.vector String) as strv))
(cfg test (import (stdlib.sort.vec String) as strsort))
(cfg test (import (stdlib.vector.vector SortTestItem) as itemv))
(cfg test (import (stdlib.sort.vec SortTestItem) as itemsort))
(cfg test (import (stdlib.vector.vector SortTestOwned) as ownedv))
(cfg test (import (stdlib.sort.vec SortTestOwned) as ownedsort))
(cfg test (import (stdlib.vector.vector SortTestTracked) as trkv))
(cfg test (import (stdlib.sort.vec SortTestTracked) as trksort))
(cfg test (import (stdlib.vector.vector unit) as unitv))
(cfg test (import (stdlib.sort.vec unit) as unitsort))

(cfg
  test
  (define (sort-test-first-char-less?
    [left : (& left str)]
    [right : (& right str)]) : bool
    (< (stdlib.sort.char-code-at left 0) (stdlib.sort.char-code-at right 0))))

(cfg
  test
  (define sort-test-comparison-count : i64
    0))

(cfg
  test
  (define (sort-test-counting-string-less?
    [left : (& left str)]
    [right : (& right str)]) : bool
    (set! sort-test-comparison-count (+ sort-test-comparison-count 1))
    (stdlib.sort.string-less-borrowed? left right)))

(cfg
  test
  (define (sort-test-always-true-less?
    [_left : (& _left str)]
    [_right : (& _right str)]) : bool
    true))

(cfg
  test
  (define (sort-test-contradictory-less?
    [left : (& left str)]
    [right : (& right str)]) : bool
    (not (stdlib.sort.string-less-borrowed? right left))))

(cfg
  test
  (define (sort-test-reference-string-sort!
    [v : (&mut v strv.Vec)]
    [less? : (-> (& str) (& str) bool)]) : unit
    (let
      [n : i64 (strv.len-mut v)]
      [slots (strv.slots-mut v)]
      [i : i64 1]
      (while (< i n)
        (let
          [value : String (replace! (array-ref slots i) "")]
          [j : i64 i]
          (while (if (> j 0)
            (less? (& value) (& (array-ref slots (- j 1))))
            false)
            (let
              [shifted : String (replace! (array-ref slots (- j 1)) "")]
              (set! (array-ref slots j) shifted))
            (set! j (- j 1)))
          (set! (array-ref slots j) value)
          (set! i (+ i 1)))))))

(cfg
  test
  (define (sort-test-item-less?
    [left : (& left SortTestItem)]
    [right : (& right SortTestItem)]) : bool
    (< left.key right.key)))

(cfg
  test
  (define (sort-test-make-i64-vec1 [a : i64]) : i64v.Vec
    (let
      [v : i64v.Vec (i64v.new)]
      (i64v.push-ref! (&mut v) a)
      v)))

(cfg
  test
  (define (sort-test-make-i64-vec3 [a : i64] [b : i64] [c : i64]) : i64v.Vec
    (let
      [v : i64v.Vec (i64v.new)]
      (i64v.push-ref! (&mut v) a)
      (i64v.push-ref! (&mut v) b)
      (i64v.push-ref! (&mut v) c)
      v)))

(cfg
  test
  (define (sort-test-make-i64-vec5
    [a : i64]
    [b : i64]
    [c : i64]
    [d : i64]
    [e : i64]) : i64v.Vec
    (let
      [v : i64v.Vec (i64v.new)]
      (i64v.push-ref! (&mut v) a)
      (i64v.push-ref! (&mut v) b)
      (i64v.push-ref! (&mut v) c)
      (i64v.push-ref! (&mut v) d)
      (i64v.push-ref! (&mut v) e)
      v)))

(cfg
  test
  (define (sort-test-assert-i64-vec1 [v : i64v.Vec] [a : i64]) : unit
    (test.assert-i64-eq (i64v.len (& v)) 1 "i64 vec1 len")
    (test.assert-i64-eq (i64v.get (& v) 0 9999) a "i64 vec1 0")))

(cfg
  test
  (define (sort-test-assert-i64-vec3
    [v : i64v.Vec]
    [a : i64]
    [b : i64]
    [c : i64]) : unit
    (test.assert-i64-eq (i64v.len (& v)) 3 "i64 vec3 len")
    (test.assert-i64-eq (i64v.get (& v) 0 9999) a "i64 vec3 0")
    (test.assert-i64-eq (i64v.get (& v) 1 9999) b "i64 vec3 1")
    (test.assert-i64-eq (i64v.get (& v) 2 9999) c "i64 vec3 2")))

(cfg
  test
  (define (sort-test-assert-i64-vec5
    [v : i64v.Vec]
    [a : i64]
    [b : i64]
    [c : i64]
    [d : i64]
    [e : i64]) : unit
    (test.assert-i64-eq (i64v.len (& v)) 5 "i64 vec5 len")
    (test.assert-i64-eq (i64v.get (& v) 0 9999) a "i64 vec5 0")
    (test.assert-i64-eq (i64v.get (& v) 1 9999) b "i64 vec5 1")
    (test.assert-i64-eq (i64v.get (& v) 2 9999) c "i64 vec5 2")
    (test.assert-i64-eq (i64v.get (& v) 3 9999) d "i64 vec5 3")
    (test.assert-i64-eq (i64v.get (& v) 4 9999) e "i64 vec5 4")))

(cfg
  test
  (define (sort-test-make-string-vec1 [a : String]) : strv.Vec
    (let
      [v : strv.Vec (strv.new)]
      (strv.push-ref! (&mut v) a)
      v)))

(cfg
  test
  (define (sort-test-make-string-vec4
    [a : String]
    [b : String]
    [c : String]
    [d : String]) : strv.Vec
    (let
      [v : strv.Vec (strv.new)]
      (strv.push-ref! (&mut v) a)
      (strv.push-ref! (&mut v) b)
      (strv.push-ref! (&mut v) c)
      (strv.push-ref! (&mut v) d)
      v)))

(cfg
  test
  (define (sort-test-assert-string-vec1 [v : strv.Vec] [a : String]) : unit
    (test.assert-i64-eq (strv.len (& v)) 1 "string vec1 len")
    (test.assert-owned-string-eq (strv.get (& v) 0 "missing") a "string vec1 0")))

(cfg
  test
  (define (sort-test-assert-string-vec4
    [v : strv.Vec]
    [a : String]
    [b : String]
    [c : String]
    [d : String]) : unit
    (test.assert-i64-eq (strv.len (& v)) 4 "string vec4 len")
    (test.assert-owned-string-eq (strv.get (& v) 0 "missing") a "string vec4 0")
    (test.assert-owned-string-eq (strv.get (& v) 1 "missing") b "string vec4 1")
    (test.assert-owned-string-eq (strv.get (& v) 2 "missing") c "string vec4 2")
    (test.assert-owned-string-eq (strv.get (& v) 3 "missing") d "string vec4 3")))

(cfg
  test
  (define (sort-test-assert-i64-sort-cases) : unit
    (let
      [empty : i64v.Vec (i64v.new)]
      (i64sort.sort! (&mut empty))
      (test.assert-i64-eq (i64v.len (& empty)) 0 "empty i64 sort len")
      (test.assert-true
        (>= (i64v.capacity (& empty)) 1)
        "empty i64 sort growable"))
    (let
      [single : i64v.Vec (sort-test-make-i64-vec1 7)]
      (i64sort.sort! (&mut single))
      (sort-test-assert-i64-vec1 single 7))
    (let
      [sorted : i64v.Vec (sort-test-make-i64-vec3 1 2 3)]
      (i64sort.sort! (&mut sorted))
      (sort-test-assert-i64-vec3 sorted 1 2 3))
    (let
      [reverse : i64v.Vec (sort-test-make-i64-vec5 5 4 3 2 1)]
      (i64sort.sort! (&mut reverse))
      (sort-test-assert-i64-vec5 reverse 1 2 3 4 5))
    (let
      [dupes : i64v.Vec (sort-test-make-i64-vec5 3 1 3 2 1)]
      (i64sort_again.sort! (&mut dupes))
      (sort-test-assert-i64-vec5 dupes 1 1 2 3 3))
    (let
      [negative : i64v.Vec (sort-test-make-i64-vec5 0 -10 5 -10 2)]
      (i64sort.sort! (&mut negative))
      (sort-test-assert-i64-vec5 negative -10 -10 0 2 5))))

(cfg
  test
  (define (sort-test-assert-large-i64-sort) : unit
    (let
      [items : i64v.Vec (i64v.new)]
      [i : i64 0]
      (while (< i 2049)
        (i64v.push-ref! (&mut items) (- 2048 i))
        (set! i (+ i 1)))
      (i64sort.sort! (&mut items))
      (test.assert-i64-eq (i64v.len (& items)) 2049 "large i64 sort len")
      (set! i 0)
      (while (< i 2049)
        (test.assert-i64-eq (i64v.get (& items) i -1) i "large i64 sort item")
        (set! i (+ i 1))))))

(cfg
  test
  (define (sort-test-assert-string-less-cases) : unit
    (test.assert-true (string-less-borrowed? "" "a") "empty string sorts first")
    (test.assert-true (string-less-borrowed? "a" "aa") "prefix sorts first")
    (test.assert-true
      (string-less-borrowed? "alpha" "beta")
      "alpha before beta")
    (test.assert-false
      (string-less-borrowed? "beta" "alpha")
      "beta after alpha")
    (test.assert-false
      (string-less-borrowed? "same" "same")
      "equal is not less")))

(cfg
  test
  (define (sort-test-assert-string-sort-cases) : unit
    (let
      [empty : strv.Vec (strv.new)]
      (strsort.sort! (&mut empty))
      (test.assert-i64-eq (strv.len (& empty)) 0 "empty string sort len"))
    (let
      [single : strv.Vec (sort-test-make-string-vec1 "solo")]
      (strsort.sort! (&mut single))
      (sort-test-assert-string-vec1 single "solo"))
    (let
      [sorted : strv.Vec
        (sort-test-make-string-vec4 "alpha" "bravo" "charlie" "delta")]
      (strsort.sort! (&mut sorted))
      (sort-test-assert-string-vec4 sorted "alpha" "bravo" "charlie" "delta"))
    (let
      [mixed : strv.Vec
        (sort-test-make-string-vec4 "delta" "alpha" "charlie" "bravo")]
      (strsort.sort! (&mut mixed))
      (sort-test-assert-string-vec4 mixed "alpha" "bravo" "charlie" "delta"))
    (let
      [prefixes : strv.Vec (sort-test-make-string-vec4 "b" "aa" "a" "")]
      (strsort.sort! (&mut prefixes))
      (sort-test-assert-string-vec4 prefixes "" "a" "aa" "b"))
    (let
      [dupes : strv.Vec
        (sort-test-make-string-vec4 "beta" "alpha" "beta" "alpha")]
      (strsort.sort! (&mut dupes))
      (sort-test-assert-string-vec4 dupes "alpha" "alpha" "beta" "beta"))))

(cfg
  test
  (define (sort-test-assert-string-sort-stable) : unit
    (let
      [items : strv.Vec (strv.new)]
      (strv.push-ref! (&mut items) "b0")
      (strv.push-ref! (&mut items) "a1")
      (strv.push-ref! (&mut items) "b2")
      (strv.push-ref! (&mut items) "a3")
      (strsort.sort-by! (&mut items) sort-test-first-char-less?)
      (sort-test-assert-string-vec4 items "a1" "a3" "b0" "b2"))))

(cfg
  test
  (define (sort-test-assert-merge-sort-stable) : unit
    (let
      [items : strv.Vec (strv.new)]
      (strv.push-ref! (&mut items) "b0")
      (strv.push-ref! (&mut items) "a1")
      (strv.push-ref! (&mut items) "b2")
      (strv.push-ref! (&mut items) "a3")
      (strv.push-ref! (&mut items) "b4")
      (strv.push-ref! (&mut items) "a5")
      (strv.push-ref! (&mut items) "b6")
      (strv.push-ref! (&mut items) "a7")
      (strv.push-ref! (&mut items) "b8")
      (strv.push-ref! (&mut items) "a9")
      (strv.push-ref! (&mut items) "b10")
      (strv.push-ref! (&mut items) "a11")
      (strv.push-ref! (&mut items) "b12")
      (strv.push-ref! (&mut items) "a13")
      (strv.push-ref! (&mut items) "b14")
      (strv.push-ref! (&mut items) "a15")
      (strv.push-ref! (&mut items) "b16")
      (strv.push-ref! (&mut items) "a17")
      (strv.push-ref! (&mut items) "b18")
      (strv.push-ref! (&mut items) "a19")
      (strv.push-ref! (&mut items) "b20")
      (strv.push-ref! (&mut items) "a21")
      (strv.push-ref! (&mut items) "b22")
      (strv.push-ref! (&mut items) "a23")
      (strv.push-ref! (&mut items) "b24")
      (strv.push-ref! (&mut items) "a25")
      (strv.push-ref! (&mut items) "b26")
      (strv.push-ref! (&mut items) "a27")
      (strv.push-ref! (&mut items) "b28")
      (strv.push-ref! (&mut items) "a29")
      (strv.push-ref! (&mut items) "b30")
      (strv.push-ref! (&mut items) "a31")
      (strsort.sort-by! (&mut items) sort-test-first-char-less?)
      (test.assert-i64-eq (strv.len (& items)) 32 "merge stability len")
      (test.assert-owned-string-eq
        (strv.get (& items) 0 "missing")
        "a1"
        "merge stability a first")
      (test.assert-owned-string-eq
        (strv.get (& items) 7 "missing")
        "a15"
        "merge stability a left run")
      (test.assert-owned-string-eq
        (strv.get (& items) 8 "missing")
        "a17"
        "merge stability a right run")
      (test.assert-owned-string-eq
        (strv.get (& items) 15 "missing")
        "a31"
        "merge stability a last")
      (test.assert-owned-string-eq
        (strv.get (& items) 16 "missing")
        "b0"
        "merge stability b first")
      (test.assert-owned-string-eq
        (strv.get (& items) 23 "missing")
        "b14"
        "merge stability b left run")
      (test.assert-owned-string-eq
        (strv.get (& items) 24 "missing")
        "b16"
        "merge stability b right run")
      (test.assert-owned-string-eq
        (strv.get (& items) 31 "missing")
        "b30"
        "merge stability b last"))))

(cfg
  test
  (define (sort-test-assert-comparison-growth) : unit
    (let
      [items : strv.Vec (strv.new)]
      [i : i64 0]
      (while (< i 512)
        (strv.push-ref!
          (&mut items)
          (if (< i 256)
            "b"
            "a"))
        (set! i (+ i 1)))
      (set! sort-test-comparison-count 0)
      (strsort.sort-by! (&mut items) sort-test-counting-string-less?)
      (test.assert-true
        (< sort-test-comparison-count 8192)
        "large sort comparison count stays subquadratic")
      (test.assert-owned-string-eq
        (strv.get (& items) 0 "missing")
        "a"
        "large comparator sort first")
      (test.assert-owned-string-eq
        (strv.get (& items) 511 "missing")
        "b"
        "large comparator sort last"))))

(cfg
  test
  (define (sort-test-make-string-pattern [n : i64]) : strv.Vec
    (let
      [items : strv.Vec (strv.new)]
      [i : i64 0]
      (while (< i n)
        (let
          [tag : i64 (% (+ (* i 7) 3) 5)]
          [prefix : String
            (match tag
              [0 "d"]
              [1 "a"]
              [2 "c"]
              [3 "b"]
              [_ "a"])]
          [item : String
            (if (= (% i 3) 0)
              prefix
              (str_cat.str-cat prefix (string.int->string i)))]
          (strv.push-ref! (&mut items) item))
        (set! i (+ i 1)))
      items)))

(cfg
  test
  (define (sort-test-assert-string-matches-reference [n : i64]) : unit
    (let
      [actual : strv.Vec (sort-test-make-string-pattern n)]
      [expected : strv.Vec (sort-test-make-string-pattern n)]
      [actual-by : strv.Vec (sort-test-make-string-pattern n)]
      [expected-by : strv.Vec (sort-test-make-string-pattern n)]
      [i : i64 0]
      (strsort.sort! (&mut actual))
      (sort-test-reference-string-sort! (&mut expected) string-less-borrowed?)
      (strsort.sort-by! (&mut actual-by) sort-test-first-char-less?)
      (sort-test-reference-string-sort!
        (&mut expected-by)
        sort-test-first-char-less?)
      (test.assert-i64-eq (strv.len (& actual)) n "ref sort len")
      (test.assert-i64-eq (strv.len (& actual-by)) n "ref sort-by len")
      (while (< i n)
        (test.assert-owned-string-eq
          (strv.get (& actual) i "missing")
          (strv.get (& expected) i "missing")
          "sort! matches reference")
        (test.assert-owned-string-eq
          (strv.get (& actual-by) i "missing")
          (strv.get (& expected-by) i "missing")
          "sort-by! matches stable reference")
        (set! i (+ i 1))))))

(cfg
  test
  (define (sort-test-assert-string-reference-lengths) : unit
    (sort-test-assert-string-matches-reference 0)
    (sort-test-assert-string-matches-reference 1)
    (sort-test-assert-string-matches-reference 2)
    (sort-test-assert-string-matches-reference 3)
    (sort-test-assert-string-matches-reference 15)
    (sort-test-assert-string-matches-reference 16)
    (sort-test-assert-string-matches-reference 17)
    (sort-test-assert-string-matches-reference 31)
    (sort-test-assert-string-matches-reference 33)
    (sort-test-assert-string-matches-reference 65)))

(cfg
  test
  (define (sort-test-assert-pathological-comparators) : unit
    (let
      [always-true : strv.Vec (sort-test-make-string-pattern 35)]
      [contradictory : strv.Vec (sort-test-make-string-pattern 35)]
      [baseline : strv.Vec (sort-test-make-string-pattern 35)]
      [i : i64 0]
      (strsort.sort-by! (&mut always-true) sort-test-always-true-less?)
      (strsort.sort-by! (&mut contradictory) sort-test-contradictory-less?)
      (test.assert-i64-eq (strv.len (& always-true)) 35 "always-true len")
      (test.assert-i64-eq (strv.len (& contradictory)) 35 "contradictory len")
      (strsort.sort! (&mut baseline))
      (strsort.sort! (&mut always-true))
      (strsort.sort! (&mut contradictory))
      (while (< i 35)
        (let
          [b : String (strv.get (& baseline) i "missing")]
          (test.assert-owned-string-eq
            (strv.get (& always-true) i "missing")
            (string.copy (& b))
            "always-true exact multiset")
          (test.assert-owned-string-eq
            (strv.get (& contradictory) i "missing")
            b
            "contradictory exact multiset"))
        (set! i (+ i 1))))))

(cfg
  test
  (define (sort-test-reentrant-less?
    [left : (& left str)]
    [right : (& right str)]) : bool
    (let
      [inner : strv.Vec (sort-test-make-string-pattern 18)]
      [inner-by : strv.Vec (sort-test-make-string-vec4 "b0" "a1" "b2" "a3")]
      (strsort.sort! (&mut inner))
      (strsort.sort-by! (&mut inner-by) sort-test-first-char-less?)
      (test.assert-i64-eq (strv.len (& inner)) 18 "reentrant inner len")
      (test.assert-owned-string-eq
        (strv.get (& inner-by) 0 "missing")
        "a1"
        "reentrant inner-by 0")
      (stdlib.sort.string-less-borrowed? left right))))

(cfg
  test
  (define (sort-test-assert-reentrant-comparator) : unit
    (let
      [actual : strv.Vec (sort-test-make-string-pattern 25)]
      [expected : strv.Vec (sort-test-make-string-pattern 25)]
      [i : i64 0]
      (strsort.sort-by! (&mut actual) sort-test-reentrant-less?)
      (sort-test-reference-string-sort! (&mut expected) string-less-borrowed?)
      (test.assert-i64-eq (strv.len (& actual)) 25 "reentrant outer len")
      (while (< i 25)
        (test.assert-owned-string-eq
          (strv.get (& actual) i "missing")
          (strv.get (& expected) i "missing")
          "reentrant comparator matches reference")
        (set! i (+ i 1))))))

(cfg
  test
  (define (sort-test-sort-by-first-char! [v : (&mut v strv.Vec)]) : unit
    (strsort.sort-by! v sort-test-first-char-less?)))

(cfg
  test
  (define (sort-test-assert-string-sort-arenas) : unit
    (let
      [expected : strv.Vec (sort-test-make-string-pattern 35)]
      [expected-by : strv.Vec (sort-test-make-string-pattern 35)]
      [scratch-sorted : strv.Vec
        (with-scratch
          (let
            [v : strv.Vec (sort-test-make-string-pattern 35)]
            (strsort.sort! (&mut v))
            v))]
      [scratch-sorted-by : strv.Vec
        (with-scratch
          (let
            [v : strv.Vec (sort-test-make-string-pattern 35)]
            (sort-test-sort-by-first-char! (&mut v))
            v))]
      [i : i64 0]
      (sort-test-reference-string-sort! (&mut expected) string-less-borrowed?)
      (sort-test-reference-string-sort!
        (&mut expected-by)
        sort-test-first-char-less?)
      (while (< i 35)
        (test.assert-owned-string-eq
          (strv.get (& scratch-sorted) i "missing")
          (strv.get (& expected) i "missing")
          "with-scratch sort! matches reference")
        (test.assert-owned-string-eq
          (strv.get (& scratch-sorted-by) i "missing")
          (strv.get (& expected-by) i "missing")
          "with-scratch sort-by! matches reference")
        (set! i (+ i 1)))
      (let
        [arena-matches : i64
          (with-arena
            scratch
            (let
              [a : strv.Vec (sort-test-make-string-pattern 35)]
              [b : strv.Vec (sort-test-make-string-pattern 35)]
              [matched : i64 0]
              [k : i64 0]
              (strsort.sort! (&mut a))
              (sort-test-sort-by-first-char! (&mut b))
              (while (< k 35)
                (when
                  (string.eq
                    (& (strv.get (& a) k "x"))
                    (& (strv.get (& expected) k "y")))
                  (set! matched (+ matched 1)))
                (when
                  (string.eq
                    (& (strv.get (& b) k "x"))
                    (& (strv.get (& expected-by) k "y")))
                  (set! matched (+ matched 1)))
                (set! k (+ k 1)))
              matched))]
        (test.assert-i64-eq arena-matches 70 "with-arena sort! and sort-by!")))))

(cfg
  test
  (define (sort-test-assert-string-with-capacity [cap : i64] [n : i64]) : unit
    (let
      [src : strv.Vec (sort-test-make-string-pattern n)]
      [actual : strv.Vec (strv.with-capacity cap)]
      [actual-by : strv.Vec (strv.with-capacity cap)]
      [expected : strv.Vec (sort-test-make-string-pattern n)]
      [expected-by : strv.Vec (sort-test-make-string-pattern n)]
      [i : i64 0]
      (while (< i n)
        (strv.push-ref! (&mut actual) (strv.get (& src) i ""))
        (strv.push-ref! (&mut actual-by) (strv.get (& src) i ""))
        (set! i (+ i 1)))
      (test.assert-true (>= (strv.capacity (& actual)) cap) "pre-sort cap")
      (strsort.sort! (&mut actual))
      (strsort.sort-by! (&mut actual-by) sort-test-first-char-less?)
      (sort-test-reference-string-sort! (&mut expected) string-less-borrowed?)
      (sort-test-reference-string-sort!
        (&mut expected-by)
        sort-test-first-char-less?)
      (test.assert-i64-eq (strv.len (& actual)) n "cap sort! len")
      (test.assert-i64-eq (strv.len (& actual-by)) n "cap sort-by! len")
      (test.assert-true (>= (strv.capacity (& actual)) cap) "post-sort cap")
      (test.assert-true
        (>= (strv.capacity (& actual-by)) cap)
        "post-sort-by cap")
      (set! i 0)
      (while (< i n)
        (test.assert-owned-string-eq
          (strv.get (& actual) i "missing")
          (strv.get (& expected) i "missing")
          "cap sort! prefix")
        (test.assert-owned-string-eq
          (strv.get (& actual-by) i "missing")
          (strv.get (& expected-by) i "missing")
          "cap sort-by! prefix")
        (set! i (+ i 1)))
      (strv.push-ref! (&mut actual) "zzz")
      (test.assert-i64-eq (strv.len (& actual)) (+ n 1) "trailing slot push")
      (test.assert-owned-string-eq
        (strv.get (& actual) n "missing")
        "zzz"
        "trailing slot value"))))

(cfg
  test
  (define (sort-test-assert-capacity-larger-than-len) : unit
    (sort-test-assert-string-with-capacity 64 0)
    (sort-test-assert-string-with-capacity 64 5)
    (sort-test-assert-string-with-capacity 64 17)
    (sort-test-assert-string-with-capacity 64 33)))

(cfg
  test
  (define (sort-test-assert-aggregate-merge-stable) : unit
    (let
      [items : itemv.Vec (itemv.new)]
      [i : i64 0]
      (while (< i 32)
        (itemv.push-ref! (&mut items) (SortTestItem (% i 4) i))
        (set! i (+ i 1)))
      (itemsort.sort! (&mut items) sort-test-item-less?)
      (test.assert-i64-eq (itemv.len (& items)) 32 "aggregate sort len")
      (set! i 0)
      (while (< i 32)
        (let
          [item : SortTestItem (itemv.get (& items) i (SortTestItem -1 -1))]
          [expected-key : i64 (/ i 8)]
          [expected-order : i64 (+ expected-key (* (% i 8) 4))]
          (test.assert-i64-eq item.key expected-key "aggregate sort key")
          (test.assert-i64-eq
            item.order
            expected-order
            "aggregate sort stable order")
          (set! i (+ i 1)))))))

(cfg
  test
  (define (sort-test-owned-key-less?
    [left : (& left SortTestOwned)]
    [right : (& right SortTestOwned)]) : bool
    (< left.key right.key)))

(cfg
  test
  (define (sort-test-owned-total-less?
    [left : (& left SortTestOwned)]
    [right : (& right SortTestOwned)]) : bool
    (if (= left.key right.key)
      (< left.order right.order)
      (< left.key right.key))))

(cfg
  test
  (define (sort-test-owned-always-true?
    [_left : (& _left SortTestOwned)]
    [_right : (& _right SortTestOwned)]) : bool
    true))

(cfg
  test
  (define (sort-test-owned-contradictory?
    [left : (& left SortTestOwned)]
    [right : (& right SortTestOwned)]) : bool
    (not (< right.key left.key))))

(cfg
  test
  (define (sort-test-make-owned-pattern [n : i64]) : ownedv.Vec
    (let
      [items : ownedv.Vec (ownedv.new)]
      [i : i64 0]
      (while (< i n)
        (let
          [key : i64 (% (+ (* i 7) 3) 5)]
          [label : String (str_cat.str-cat "k" (string.int->string i))]
          (ownedv.push-ref! (&mut items) (SortTestOwned key label i)))
        (set! i (+ i 1)))
      items)))

(cfg
  test
  (define (sort-test-reference-owned-sort!
    [v : (&mut v ownedv.Vec)]
    [less? : (-> (& SortTestOwned) (& SortTestOwned) bool)]) : unit
    (let
      [n : i64 (ownedv.len-mut v)]
      [slots (ownedv.slots-mut v)]
      [i : i64 1]
      (while (< i n)
        (let
          [value : SortTestOwned
            (replace!
              (array-ref slots i)
              (let
                [z : (Array SortTestOwned 1) (make-array SortTestOwned 1)]
                (array-ref z 0)))]
          [j : i64 i]
          (while (if (> j 0)
            (less? (& value) (& (array-ref slots (- j 1))))
            false)
            (let
              [shifted : SortTestOwned
                (replace!
                  (array-ref slots (- j 1))
                  (let
                    [z : (Array SortTestOwned 1) (make-array SortTestOwned 1)]
                    (array-ref z 0)))]
              (set! (array-ref slots j) shifted))
            (set! j (- j 1)))
          (set! (array-ref slots j) value)
          (set! i (+ i 1)))))))

(cfg
  test
  (define (sort-test-assert-owned-eq
    [actual : (& actual ownedv.Vec)]
    [expected : (& expected ownedv.Vec)]
    [label : (& label str)]) : unit
    (let
      [n : i64 (ownedv.len expected)]
      [a-view : (& actual (Slice SortTestOwned)) (ownedv.view actual)]
      [e-view : (& expected (Slice SortTestOwned)) (ownedv.view expected)]
      [i : i64 0]
      (test.assert-i64-eq (ownedv.len actual) n (string.copy label))
      (while (< i n)
        (let
          [a : (& actual SortTestOwned) (& (array-ref a-view i))]
          [e : (& expected SortTestOwned) (& (array-ref e-view i))]
          (test.assert-i64-eq a.key e.key (string.copy label))
          (test.assert-i64-eq a.order e.order (string.copy label))
          (test.assert-true
            (string.eq (& a.label) (& e.label))
            (string.copy label)))
        (set! i (+ i 1))))))

(cfg
  test
  (define (sort-test-assert-owned-matches-reference [n : i64]) : unit
    (let
      [actual : ownedv.Vec (sort-test-make-owned-pattern n)]
      [expected : ownedv.Vec (sort-test-make-owned-pattern n)]
      (set! sort-test-owned-clone-count 0)
      (ownedsort.sort! (&mut actual) sort-test-owned-key-less?)
      (test.assert-i64-eq
        sort-test-owned-clone-count
        0
        "owned struct sort zero clones")
      (sort-test-reference-owned-sort!
        (&mut expected)
        sort-test-owned-key-less?)
      (sort-test-assert-owned-eq (& actual) (& expected) "owned ref match"))))

(cfg
  test
  (define (sort-test-owned-reentrant-less?
    [left : (& left SortTestOwned)]
    [right : (& right SortTestOwned)]) : bool
    (let
      [inner : ownedv.Vec (sort-test-make-owned-pattern 18)]
      (ownedsort.sort! (&mut inner) sort-test-owned-key-less?)
      (test.assert-i64-eq (ownedv.len (& inner)) 18 "owned reentrant inner len")
      (< left.key right.key))))

(cfg
  test
  (define (sort-test-assert-owned-with-capacity [cap : i64] [n : i64]) : unit
    (let
      [actual : ownedv.Vec (ownedv.with-capacity cap)]
      [expected : ownedv.Vec (sort-test-make-owned-pattern n)]
      [i : i64 0]
      (while (< i n)
        (let
          [key : i64 (% (+ (* i 7) 3) 5)]
          [label : String (str_cat.str-cat "k" (string.int->string i))]
          (ownedv.push-ref! (&mut actual) (SortTestOwned key label i)))
        (set! i (+ i 1)))
      (test.assert-true (>= (ownedv.capacity (& actual)) cap) "owned pre cap")
      (set! sort-test-owned-clone-count 0)
      (ownedsort.sort! (&mut actual) sort-test-owned-key-less?)
      (test.assert-i64-eq sort-test-owned-clone-count 0 "owned cap zero clones")
      (sort-test-reference-owned-sort!
        (&mut expected)
        sort-test-owned-key-less?)
      (test.assert-true (>= (ownedv.capacity (& actual)) cap) "owned post cap")
      (sort-test-assert-owned-eq (& actual) (& expected) "owned cap prefix")
      (ownedv.push-ref! (&mut actual) (SortTestOwned 99 "tail" 99))
      (test.assert-i64-eq (ownedv.len (& actual)) (+ n 1) "owned trailing len")
      (let
        [v : (& actual (Slice SortTestOwned)) (ownedv.view (& actual))]
        (test.assert-i64-eq (array-ref v n).key 99 "owned trailing key")))))

(cfg
  test
  (define (sort-test-assert-owned-struct-cases) : unit
    (sort-test-assert-owned-matches-reference 0)
    (sort-test-assert-owned-matches-reference 1)
    (sort-test-assert-owned-matches-reference 2)
    (sort-test-assert-owned-matches-reference 3)
    (sort-test-assert-owned-matches-reference 15)
    (sort-test-assert-owned-matches-reference 16)
    (sort-test-assert-owned-matches-reference 17)
    (sort-test-assert-owned-matches-reference 31)
    (sort-test-assert-owned-matches-reference 33)
    (sort-test-assert-owned-matches-reference 65)
    (sort-test-assert-owned-with-capacity 64 0)
    (sort-test-assert-owned-with-capacity 64 5)
    (sort-test-assert-owned-with-capacity 64 17)
    (sort-test-assert-owned-with-capacity 64 33)
    (let
      [actual : ownedv.Vec (sort-test-make-owned-pattern 25)]
      [expected : ownedv.Vec (sort-test-make-owned-pattern 25)]
      (set! sort-test-owned-clone-count 0)
      (ownedsort.sort! (&mut actual) sort-test-owned-reentrant-less?)
      (test.assert-i64-eq
        sort-test-owned-clone-count
        0
        "owned reentrant zero clones")
      (sort-test-reference-owned-sort!
        (&mut expected)
        sort-test-owned-key-less?)
      (sort-test-assert-owned-eq (& actual) (& expected) "owned reentrant"))
    (let
      [always-true : ownedv.Vec (sort-test-make-owned-pattern 35)]
      [contradictory : ownedv.Vec (sort-test-make-owned-pattern 35)]
      [baseline : ownedv.Vec (sort-test-make-owned-pattern 35)]
      (set! sort-test-owned-clone-count 0)
      (ownedsort.sort! (&mut always-true) sort-test-owned-always-true?)
      (ownedsort.sort! (&mut contradictory) sort-test-owned-contradictory?)
      (ownedsort.sort! (&mut baseline) sort-test-owned-total-less?)
      (ownedsort.sort! (&mut always-true) sort-test-owned-total-less?)
      (ownedsort.sort! (&mut contradictory) sort-test-owned-total-less?)
      (test.assert-i64-eq
        sort-test-owned-clone-count
        0
        "owned pathological zero clones")
      (sort-test-assert-owned-eq
        (& always-true)
        (& baseline)
        "owned always-true multiset")
      (sort-test-assert-owned-eq
        (& contradictory)
        (& baseline)
        "owned contradictory multiset"))
    (let
      [small : ownedv.Vec (ownedv.new)]
      [large : ownedv.Vec (ownedv.new)]
      [long-pad : String
        "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"]
      [i : i64 0]
      (while (< i 16)
        (ownedv.push-ref!
          (&mut small)
          (SortTestOwned (- 15 i) (str_cat.str-cat (& long-pad) "s") i))
        (set! i (+ i 1)))
      (set! i 0)
      (while (< i 65)
        (ownedv.push-ref!
          (&mut large)
          (SortTestOwned (- 64 i) (str_cat.str-cat (& long-pad) "l") i))
        (set! i (+ i 1)))
      (set! sort-test-owned-clone-count 0)
      (let
        [before-small : i64 (profile.alloc-total)]
        (ownedsort.sort! (&mut small) sort-test-owned-key-less?)
        (test.assert-i64-eq
          (- (profile.alloc-total) before-small)
          0
          "owned insertion sort zero alloc"))
      (let
        [before-large : i64 (profile.alloc-total)]
        (ownedsort.sort! (&mut large) sort-test-owned-key-less?)
        (test.assert-true
          (< (- (profile.alloc-total) before-large) 4096)
          "owned merge sort allocates only scratch array"))
      (test.assert-i64-eq
        sort-test-owned-clone-count
        0
        "owned alloc check zero clones"))))

(cfg
  test
  (define (sort-test-tracked-key-less?
    [left : (& left SortTestTracked)]
    [right : (& right SortTestTracked)]) : bool
    (< left.key right.key)))

(cfg
  test
  (define (sort-test-tracked-total-less?
    [left : (& left SortTestTracked)]
    [right : (& right SortTestTracked)]) : bool
    (if (= left.key right.key)
      (< left.order right.order)
      (< left.key right.key))))

(cfg
  test
  (define (sort-test-tracked-always-true?
    [_left : (& _left SortTestTracked)]
    [_right : (& _right SortTestTracked)]) : bool
    true))

(cfg
  test
  (define (sort-test-tracked-contradictory?
    [left : (& left SortTestTracked)]
    [right : (& right SortTestTracked)]) : bool
    (not (< right.key left.key))))

(cfg
  test
  (define (sort-test-fill-tracked-pattern!
    [items : (&mut items trkv.Vec)]
    [n : i64]) : unit
    (let
      [i : i64 0]
      (while (< i n)
        (let
          [key : i64 (% (+ (* i 7) 3) 5)]
          [label : String (str_cat.str-cat "k" (string.int->string i))]
          (trkv.push-ref! items (SortTestTracked key label i i)))
        (set! i (+ i 1))))))

(cfg
  test
  (define (sort-test-assert-tracked-matches-owned
    [actual : (& actual trkv.Vec)]
    [expected : (& expected ownedv.Vec)]
    [label : (& label str)]) : unit
    (let
      [n : i64 (ownedv.len expected)]
      [a-view : (& actual (Slice SortTestTracked)) (trkv.view actual)]
      [e-view : (& expected (Slice SortTestOwned)) (ownedv.view expected)]
      [i : i64 0]
      (test.assert-i64-eq (trkv.len actual) n (string.copy label))
      (while (< i n)
        (let
          [a : (& actual SortTestTracked) (& (array-ref a-view i))]
          [e : (& expected SortTestOwned) (& (array-ref e-view i))]
          (test.assert-i64-eq a.key e.key (string.copy label))
          (test.assert-i64-eq a.order e.order (string.copy label))
          (test.assert-i64-eq a.id e.order (string.copy label))
          (test.assert-true
            (string.eq (& a.label) (& e.label))
            (string.copy label)))
        (set! i (+ i 1))))))

(cfg
  test
  (define (sort-test-assert-cleanup-exact-once
    [n : i64]
    [label : (& label str)]) : unit
    (let
      [i : i64 0]
      (test.assert-i64-eq sort-test-cleanup-count n (string.copy label))
      (while (< i n)
        (test.assert-i64-eq
          (array-ref sort-test-cleanup-seen i)
          1
          (string.copy label))
        (set! i (+ i 1))))))

(cfg
  test
  (define (sort-test-assert-tracked-matches-reference [n : i64]) : unit
    (let
      [expected : ownedv.Vec (sort-test-make-owned-pattern n)]
      (sort-test-reference-owned-sort!
        (&mut expected)
        sort-test-owned-key-less?)
      (sort-test-cleanup-reset! n)
      (with
        ([actual (trkv.new) trkv.cleanup-vec])
        (sort-test-fill-tracked-pattern! (&mut actual) n)
        (trksort.sort! (&mut actual) sort-test-tracked-key-less?)
        (test.assert-i64-eq
          sort-test-cleanup-count
          0
          "tracked sort zero extra cleanups")
        (sort-test-assert-tracked-matches-owned
          (& actual)
          (& expected)
          "tracked ref match"))
      (sort-test-assert-cleanup-exact-once n "tracked exact 1x cleanup"))))

(cfg
  test
  (define (sort-test-assert-tracked-with-capacity [cap : i64] [n : i64]) : unit
    (let
      [expected : ownedv.Vec (sort-test-make-owned-pattern n)]
      (sort-test-reference-owned-sort!
        (&mut expected)
        sort-test-owned-key-less?)
      (sort-test-cleanup-reset! (+ n 1))
      (with
        ([actual (trkv.with-capacity cap) trkv.cleanup-vec])
        (sort-test-fill-tracked-pattern! (&mut actual) n)
        (test.assert-true (>= (trkv.capacity (& actual)) cap) "tracked pre cap")
        (trksort.sort! (&mut actual) sort-test-tracked-key-less?)
        (test.assert-i64-eq
          sort-test-cleanup-count
          0
          "tracked cap zero extra cleanups")
        (test.assert-true
          (>= (trkv.capacity (& actual)) cap)
          "tracked post cap")
        (sort-test-assert-tracked-matches-owned
          (& actual)
          (& expected)
          "tracked cap prefix")
        (trkv.push-ref! (&mut actual) (SortTestTracked 99 "tail" n n))
        (test.assert-i64-eq
          (trkv.len (& actual))
          (+ n 1)
          "tracked trailing len"))
      (sort-test-assert-cleanup-exact-once
        (+ n 1)
        "tracked cap exact 1x cleanup"))))

(cfg
  test
  (define (sort-test-assert-tracked-cleanup-cases) : unit
    (sort-test-assert-tracked-matches-reference 0)
    (sort-test-assert-tracked-matches-reference 1)
    (sort-test-assert-tracked-matches-reference 2)
    (sort-test-assert-tracked-matches-reference 3)
    (sort-test-assert-tracked-matches-reference 15)
    (sort-test-assert-tracked-matches-reference 16)
    (sort-test-assert-tracked-matches-reference 17)
    (sort-test-assert-tracked-matches-reference 31)
    (sort-test-assert-tracked-matches-reference 33)
    (sort-test-assert-tracked-matches-reference 65)
    (sort-test-assert-tracked-with-capacity 64 0)
    (sort-test-assert-tracked-with-capacity 64 5)
    (sort-test-assert-tracked-with-capacity 64 17)
    (sort-test-assert-tracked-with-capacity 64 33)
    (let
      [baseline : ownedv.Vec (sort-test-make-owned-pattern 35)]
      (ownedsort.sort! (&mut baseline) sort-test-owned-total-less?)
      (sort-test-cleanup-reset! 35)
      (with
        ([always-true (trkv.new) trkv.cleanup-vec])
        (sort-test-fill-tracked-pattern! (&mut always-true) 35)
        (trksort.sort! (&mut always-true) sort-test-tracked-always-true?)
        (test.assert-i64-eq
          sort-test-cleanup-count
          0
          "tracked always-true 0 cleanups")
        (trksort.sort! (&mut always-true) sort-test-tracked-total-less?)
        (test.assert-i64-eq
          sort-test-cleanup-count
          0
          "tracked always-true resort 0 cleanups")
        (sort-test-assert-tracked-matches-owned
          (& always-true)
          (& baseline)
          "tracked always-true multiset"))
      (sort-test-assert-cleanup-exact-once
        35
        "tracked always-true exact 1x cleanup")
      (sort-test-cleanup-reset! 35)
      (with
        ([contradictory (trkv.new) trkv.cleanup-vec])
        (sort-test-fill-tracked-pattern! (&mut contradictory) 35)
        (trksort.sort! (&mut contradictory) sort-test-tracked-contradictory?)
        (test.assert-i64-eq
          sort-test-cleanup-count
          0
          "tracked contradictory 0 cleanups")
        (trksort.sort! (&mut contradictory) sort-test-tracked-total-less?)
        (test.assert-i64-eq
          sort-test-cleanup-count
          0
          "tracked contradictory resort 0 cleanups")
        (sort-test-assert-tracked-matches-owned
          (& contradictory)
          (& baseline)
          "tracked contradictory multiset"))
      (sort-test-assert-cleanup-exact-once
        35
        "tracked contradictory exact 1x cleanup"))))

(cfg
  test
  (define (sort-test-unit-less? [_a : unit] [_b : unit]) : bool
    false))

(cfg
  test
  (define (sort-test-assert-unit-sort) : unit
    (let
      [items : unitv.Vec (unitv.new)]
      [i : i64 0]
      (while (< i 20)
        (unitv.push-ref! (&mut items) unit)
        (set! i (+ i 1)))
      (unitsort.sort! (&mut items) sort-test-unit-less?)
      (test.assert-i64-eq (unitv.len (& items)) 20 "unit sort len"))))

(cfg
  test
  (test
    sort-api
    (sort-test-assert-i64-sort-cases)
    (sort-test-assert-large-i64-sort)
    (sort-test-assert-string-less-cases)
    (sort-test-assert-string-sort-cases)
    (sort-test-assert-string-sort-stable)
    (sort-test-assert-merge-sort-stable)
    (sort-test-assert-comparison-growth)
    (sort-test-assert-string-reference-lengths)
    (sort-test-assert-pathological-comparators)
    (sort-test-assert-reentrant-comparator)
    (sort-test-assert-string-sort-arenas)
    (sort-test-assert-capacity-larger-than-len)
    (sort-test-assert-aggregate-merge-stable)
    (sort-test-assert-owned-struct-cases)
    (sort-test-assert-tracked-cleanup-cases)
    (sort-test-assert-unit-sort)))