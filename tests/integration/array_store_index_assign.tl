;; #12580: an index may assign the variable that a store's place is in. The
;; place is that variable's own storage (SPEC 5.10), so the store lands in the
;; array the index assigned, and its bounds check uses that array's length. The
;; store used the storage the variable had before the index ran.
;; With no argument every store is in range (exit 42). An argument selects a
;; store whose index assigns a shorter array, which must trap (exit 134).
(import stdlib.io)
(import stdlib.test)
(import stdlib.vector)
(import (vector.vector i64) as ivec)

(defstruct Pair
  (a i64)
  (b i64))

(defstruct Wide
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(defstruct Holder
  (tag i64)
  (data (__tl_dyn-array i64)))

(defstruct Outer
  (tag i64)
  (holder Holder))

(defstruct Fixed
  (tag i64)
  (data (Array i64 6)))

(defstruct Records
  (pairs (__tl_dyn-array Pair))
  (tuples (__tl_dyn-array (Tuple i64 i64))))

(define (zeros [n : i64]) : (__tl_dyn-array i64)
  (__tl_make-array i64 n))

(define (holder [n : i64]) : Holder
  (Holder n (zeros n)))

(define (records [n : i64]) : Records
  (Records (__tl_make-array Pair n) (__tl_make-array (Tuple i64 i64) n)))

(define (rows [count : i64] [n : i64]) : (__tl_dyn-array (__tl_dyn-array i64))
  (let
    [made : (__tl_dyn-array (__tl_dyn-array i64))
      (__tl_make-array (__tl_dyn-array i64) count)]
    (set! (array-ref made 1) (zeros n))
    made))

(define (put! [slot : (&mut i64)] [value : i64])
  (:cold) : unit
  (set! (deref slot) value))

(define (variable) : unit
  (let
    [a : (__tl_dyn-array i64) (zeros 4)]
    (set!
      (array-ref
        a
        (begin
          (set! a (zeros 100))
          2))
      7)
    (test.assert-i64-eq (array-ref a 2) 7 "index")
    (test.assert-i64-eq (array-length a) 100 "assigned array kept"))
  (let
    [a : (__tl_dyn-array i64) (zeros 4)]
    (set!
      (array-ref
        a
        (begin
          (set! a (zeros 100))
          2))
      (begin
        (set! a (zeros 50))
        7))
    (test.assert-i64-eq (array-ref a 2) 7 "index and value")
    (test.assert-i64-eq (array-length a) 50 "last assigned array kept"))
  ;; In range only in the new array.
  (let
    [a : (__tl_dyn-array i64) (zeros 4)]
    (set!
      (array-ref
        a
        (begin
          (set! a (zeros 100))
          50))
      7)
    (test.assert-i64-eq (array-ref a 50) 7 "index past the old length")))

(define (parameter [a : (__tl_dyn-array i64)])
  (:cold) : i64
  (set!
    (array-ref
      a
      (begin
        (set! a (zeros 100))
        2))
    7)
  (array-ref a 2))

;; An array the index moved elsewhere stays apart from the variable's new one.
(define (moved-out) : unit
  (let
    [a : (__tl_dyn-array i64) (zeros 4)]
    [kept : i64 0]
    (set! (array-ref a 2) 1)
    (set!
      (array-ref
        a
        (let
          [old a]
          (set! a (zeros 100))
          (set! kept (array-ref old 2))
          2))
      7)
    (test.assert-i64-eq kept 1 "array bound by the index")
    (test.assert-i64-eq (array-ref a 2) 7 "store beside it"))
  (let
    [a : (__tl_dyn-array i64) (zeros 4)]
    [other : (__tl_dyn-array i64) (zeros 1)]
    (set! (array-ref a 2) 1)
    (set!
      (array-ref
        a
        (begin
          (set! other a)
          (set! a (zeros 100))
          2))
      7)
    (test.assert-i64-eq (array-ref other 2) 1 "array assigned by the index")
    (test.assert-i64-eq (array-ref a 2) 7 "store beside it")))

;; A receiver that selects its place through control flow, assigned by the index
;; or the value.
(define (selected) : unit
  (let
    [a : (__tl_dyn-array i64) (zeros 4)]
    [other : (__tl_dyn-array i64) (zeros 4)]
    (set!
      (array-ref
        (if (= (array-length a) 4)
          a
          other)
        (begin
          (set! a (zeros 100))
          2))
      7)
    (test.assert-i64-eq (array-ref a 2) 7 "if, index"))
  (let
    [a : (__tl_dyn-array i64) (zeros 4)]
    [other : (__tl_dyn-array i64) (zeros 4)]
    [selections : i64 0]
    (set!
      (array-ref
        (match (array-length a)
          [4 a]
          [_ other])
        2)
      (begin
        (set! a (zeros 50))
        8))
    (test.assert-i64-eq (array-ref a 2) 8 "match, value")
    (set!
      (array-ref
        (begin
          (+= selections 1)
          a)
        2)
      (begin
        (set! a (zeros 20))
        9))
    (test.assert-i64-eq (array-ref a 2) 9 "begin, value")
    (test.assert-i64-eq selections 1 "begin runs once")))

(define (fields) : unit
  (let
    [h : Holder (holder 4)]
    (set!
      (array-ref
        h.data
        (begin
          (set! h (holder 100))
          2))
      7)
    (test.assert-i64-eq (array-ref h.data 2) 7 "field")
    (+=
      (array-ref
        h.data
        (begin
          (set! h (holder 50))
          2))
      8)
    (test.assert-i64-eq (array-ref h.data 2) 8 "field +=")
    (test.assert-i64-eq
      (replace!
        (array-ref
          h.data
          (begin
            (set! h (holder 40))
            (set! (array-ref h.data 2) 5)
            2))
        9)
      5
      "field replace! result")
    (test.assert-i64-eq (array-ref h.data 2) 9 "field replace!")
    (put!
      (&mut
        (array-ref
          h.data
          (begin
            (set! h (holder 30))
            2)))
      10)
    (test.assert-i64-eq (array-ref h.data 2) 10 "field &mut")
    (test.assert-i64-eq h.tag 30 "sibling field"))
  (let
    [o : Outer (Outer 1 (holder 4))]
    (set!
      (array-ref
        o.holder.data
        (begin
          (set! o (Outer 2 (holder 100)))
          2))
      7)
    (test.assert-i64-eq (array-ref o.holder.data 2) 7 "nested field"))
  (let
    [v : ivec.Vec (ivec.with-capacity 4)]
    (set!
      (array-ref
        v.slots
        (begin
          (set! v (ivec.with-capacity 4))
          2))
      7)
    (test.assert-i64-eq (array-ref v.slots 2) 7 "vector slots")))

(define (elements) : unit
  (let
    [a : (__tl_dyn-array Pair) (__tl_make-array Pair 4)]
    (set!
      (array-ref
        a
        (begin
          (set! a (__tl_make-array Pair 100))
          2)).b
      7)
    (test.assert-i64-eq (array-ref a 2).b 7 "element field"))
  (let
    [a : (__tl_dyn-array (Tuple i64 i64)) (__tl_make-array (Tuple i64 i64) 4)]
    (set!
      (tuple-ref
        (array-ref
          a
          (begin
            (set! a (__tl_make-array (Tuple i64 i64) 100))
            2))
        1)
      7)
    (test.assert-i64-eq (tuple-ref (array-ref a 2) 1) 7 "element of a tuple"))
  (let
    [a : (__tl_dyn-array Wide) (__tl_make-array Wide 4)]
    (set!
      (array-ref
        a
        (begin
          (set! a (__tl_make-array Wide 100))
          2))
      (Wide 1 2 3 7))
    (test.assert-i64-eq (array-ref a 2).d 7 "constructed element"))
  (let
    [r : Records (records 4)]
    (+=
      (array-ref
        r.pairs
        (begin
          (set! r (records 100))
          2)).b
      7)
    (test.assert-i64-eq (array-ref r.pairs 2).b 7 "element field +=")
    (+=
      (tuple-ref
        (array-ref
          r.tuples
          (begin
            (set! r (records 50))
            2))
        1)
      8)
    (test.assert-i64-eq (tuple-ref (array-ref r.tuples 2) 1) 8 "tuple slot +=")))

(define (fixed-arrays) : unit
  (let
    [a : (Array i64 6) (make-array i64 6)]
    (set!
      (array-ref
        a
        (begin
          (set! a (make-array i64 6))
          2))
      7)
    (test.assert-i64-eq (array-ref a 2) 7 "fixed array"))
  (let
    [f : Fixed (Fixed 1 (make-array i64 6))]
    (set!
      (array-ref
        f.data
        (begin
          (set! f (Fixed 2 (make-array i64 6)))
          2))
      7)
    (test.assert-i64-eq (array-ref f.data 2) 7 "fixed array field")
    (+=
      (array-ref
        f.data
        (begin
          (set! f (Fixed 3 (make-array i64 6)))
          2))
      8)
    (test.assert-i64-eq (array-ref f.data 2) 8 "fixed array field +="))
  (let
    [a : (__tl_dyn-array (Array i64 3)) (__tl_make-array (Array i64 3) 4)]
    (set!
      (array-ref
        (array-ref
          a
          (begin
            (set! a (__tl_make-array (Array i64 3) 100))
            2))
        (begin
          (set! a (__tl_make-array (Array i64 3) 50))
          1))
      7)
    (test.assert-i64-eq
      (array-ref (array-ref a 2) 1)
      7
      "fixed array in an element")))

;; An array stored in an element of another array that moves.
(define (nested) : unit
  (let
    [a : (__tl_dyn-array (__tl_dyn-array i64)) (rows 4 4)]
    (set!
      (array-ref
        (array-ref
          a
          (begin
            (set! a (rows 9 100))
            1))
        2)
      7)
    (test.assert-i64-eq (array-ref (array-ref a 1) 2) 7 "inner index")
    (set!
      (array-ref
        (array-ref a 1)
        (begin
          (set! a (rows 8 50))
          2))
      8)
    (test.assert-i64-eq (array-ref (array-ref a 1) 2) 8 "outer index")
    (set!
      (array-ref (array-ref a 1) 2)
      (begin
        (set! a (rows 7 40))
        9))
    (test.assert-i64-eq (array-ref (array-ref a 1) 2) 9 "value")
    (+=
      (array-ref
        (array-ref a 1)
        (begin
          (set! a (rows 6 30))
          2))
      10)
    (test.assert-i64-eq (array-ref (array-ref a 1) 2) 10 "+=")
    ;; Growing both arrays moves the outer elements and the inner buffer.
    (set!
      (array-ref (array-ref a 1) 2)
      (begin
        (__tl_array-push! a (zeros 1))
        (__tl_array-push! (array-ref a 1) 5)
        11))
    (test.assert-i64-eq (array-ref (array-ref a 1) 2) 11 "growth"))
  ;; A branch selects an element of an array stored in an element.
  (let
    [a : (__tl_dyn-array (__tl_dyn-array (Array i64 3)))
      (__tl_make-array (__tl_dyn-array (Array i64 3)) 1)]
    [other : (Array i64 3) (make-array i64 3)]
    (set! (array-ref a 0) (__tl_make-array (Array i64 3) 2))
    (set!
      (array-ref
        (if (= (array-length a) 1)
          (array-ref (array-ref a 0) 1)
          other)
        2)
      12)
    (test.assert-i64-eq (array-ref (array-ref (array-ref a 0) 1) 2) 12 "if")))

;; A slice keeps the storage it selected: an index that rebinds it leaves the
;; borrow in the old slice.
(define (borrow-slice [s : (&mut r (Slice i64))] [t : (&mut r (Slice i64))])
  (:cold) : unit
  (let
    [slot : (&mut r i64)
      (&mut
        (array-ref
          s
          (begin
            (set! s t)
            2)))]
    (set! (deref slot) 7)))

(define (update-slice [s : (&mut r (Slice i64))] [t : (&mut r (Slice i64))])
  (:cold) : unit
  (+=
    (array-ref
      s
      (begin
        (set! s t)
        2))
    1))

(define (replace-slice [s : (&mut r (Slice i64))] [t : (&mut r (Slice i64))])
  (:cold) : i64
  (replace!
    (array-ref
      s
      (begin
        (set! s t)
        2))
    9))

(define (replace-row [s : (&mut r (Slice Wide))] [t : (&mut r (Slice Wide))])
  (:cold) : Wide
  (replace!
    (array-ref
      s
      (begin
        (set! s t)
        2))
    (Wide 5 6 7 8)))

(define (slices) : unit
  (let
    [a : (Array i64 4) (make-array i64 4)]
    [b : (Array i64 3) (make-array i64 3)]
    (borrow-slice (&mut a) (&mut b))
    (test.assert-i64-eq (array-ref a 2) 7 "slice &mut")
    (update-slice (&mut a) (&mut b))
    (test.assert-i64-eq (array-ref a 2) 8 "slice +=")
    (test.assert-i64-eq
      (replace-slice (&mut a) (&mut b))
      8
      "slice replace! result")
    (test.assert-i64-eq (array-ref a 2) 9 "slice replace!")
    (test.assert-i64-eq (array-ref b 2) 0 "slice the index assigned"))
  (let
    [a : (Array Wide 3) (make-array Wide 3)]
    [b : (Array Wide 3) (make-array Wide 3)]
    (set! (array-ref a 2) (Wide 1 2 3 4))
    (let
      [old : Wide (replace-row (&mut a) (&mut b))]
      (test.assert-i64-eq (+ old.a old.d) 5 "slice row replace! result"))
    (test.assert-i64-eq
      (+ (array-ref a 2).a (array-ref a 2).d)
      13
      "slice row replace!")
    (test.assert-i64-eq (array-ref b 2).d 0 "row slice the index assigned")))

(define (shorter) : i64
  (let
    [a : (__tl_dyn-array i64) (zeros 4)]
    (set!
      (array-ref
        a
        (begin
          (set! a (zeros 1))
          2))
      7)
    (array-length a)))

(define (main) : i64
  (if (> (io.arg-count) 1)
    (shorter)
    (begin
      (variable)
      (test.assert-i64-eq (parameter (zeros 4)) 7 "parameter")
      (moved-out)
      (selected)
      (fields)
      (elements)
      (fixed-arrays)
      (nested)
      (slices)
      42)))