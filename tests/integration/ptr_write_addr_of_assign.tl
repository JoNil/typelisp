;; #12968: a raw pointer taken by `ptr-addr-of` into a local's storage still
;; names that storage when a `ptr-write!` value or a later pointer subexpression
;; assigns the whole variable. The assignment writes the new value into the
;; variable's home rather than rebinding it away from the captured pointer.
(import stdlib.test)

(defstruct H
  (a i64)
  (b i64)
  (c i64)
  (d i64)
  (e i64))

(defstruct Outer
  (tag i64)
  (inner H))

(define (mkh [n : i64]) : H
  (H n n n n n))

(define g : H
  (mkh 1))

(define (mko [n : i64]) : Outer
  (Outer n (mkh n)))

(define (field-value-assign) : unit
  (let
    [h : H (mkh 1)]
    [s : i64 0]
    (unsafe
      (ptr-write!
        (ptr-addr-of h.b)
        (begin
          (set! h (mkh 2))
          7)))
    (set! s (+ h.b (* 10 h.a)))
    (set! h (mkh 3))
    (test.assert-i64-eq s 27 "assigned field keeps the write")
    (test.assert-i64-eq (+ s h.b) 30 "later assignment still replaces h")))

(define (nested-field-assign) : unit
  (let
    [o : Outer (mko 1)]
    (unsafe
      (ptr-write!
        (ptr-addr-of o.inner.b)
        (begin
          (set! o (mko 2))
          7)))
    (test.assert-i64-eq o.tag 2 "nested root assigned")
    (test.assert-i64-eq o.inner.a 2 "nested root value kept")
    (test.assert-i64-eq o.inner.b 7 "nested field write"))
  (let
    [o : Outer (mko 1)]
    (unsafe
      (ptr-write!
        (ptr-addr-of o.inner.b)
        (begin
          (set! o.inner (mkh 3))
          7)))
    (test.assert-i64-eq o.tag 1 "intermediate field tag kept")
    (test.assert-i64-eq o.inner.a 3 "intermediate field assigned")
    (test.assert-i64-eq o.inner.b 7 "intermediate field write")))

(define (fixed-array-assign) : unit
  (let
    [a : (Array H 3) (array (mkh 1) (mkh 2) (mkh 3))]
    (unsafe
      (ptr-write!
        (ptr-addr-of (array-ref a 1).b)
        (begin
          (set! a (array (mkh 4) (mkh 5) (mkh 6)))
          9)))
    (test.assert-i64-eq (array-ref a 0).b 4 "array element 0 after assign")
    (test.assert-i64-eq (array-ref a 1).a 5 "array element 1 assigned")
    (test.assert-i64-eq (array-ref a 1).b 9 "array element field written")
    (test.assert-i64-eq (array-ref a 2).b 6 "array element 2 after assign"))
  (let
    [a : (Array i64 4) (array 1 2 3 4)]
    (unsafe
      (ptr-write!
        (ptr-addr-of (array-ref a 2))
        (begin
          (set! a (array 9 8 7 6))
          5)))
    (test.assert-i64-eq (array-ref a 0) 9 "scalar array element 0")
    (test.assert-i64-eq (array-ref a 1) 8 "scalar array element 1")
    (test.assert-i64-eq (array-ref a 2) 5 "scalar array element 2 written")
    (test.assert-i64-eq (array-ref a 3) 6 "scalar array element 3"))
  ;; An assignment in the fixed-array index runs after the root is addressed.
  (let
    [a : (Array i64 4) (array 1 1 1 1)]
    (unsafe
      (ptr-write!
        (ptr-addr-of
          (array-ref
            a
            (begin
              (set! a (array 8 8 8 8))
              2)))
        6))
    (test.assert-i64-eq (array-ref a 1) 8 "index-assigned array kept")
    (test.assert-i64-eq (array-ref a 2) 6 "index-assigned array element")))

(define (pointer-chains) : unit
  (let
    [h : H (mkh 1)]
    (unsafe
      (ptr-write!
        (ptr-cast
          (ptr-offset (ptr-cast (ptr-addr-of h.b) : (MutPtr u8)) 0)
          : (MutPtr i64))
        (begin
          (set! h (mkh 3))
          8)))
    (test.assert-i64-eq h.a 3 "cast chain assigned root")
    (test.assert-i64-eq h.b 8 "cast chain field written"))
  (let
    [h : H (mkh 1)]
    (unsafe
      (ptr-write!
        (ptr-offset
          (ptr-addr-of h.b)
          (begin
            (set! h (mkh 2))
            0))
        7))
    (test.assert-i64-eq h.a 2 "offset-assigned root kept")
    (test.assert-i64-eq h.b 7 "offset pointer field written"))
  (let
    [h : H (mkh 1)]
    (test.assert-i64-eq
      (unsafe
        (ptr-read
          (ptr-offset
            (ptr-addr-of h.b)
            (begin
              (set! h (mkh 2))
              0))))
      2
      "ptr-read offset assignment reads assigned home")))

(define (pointer-expressions) : unit
  ;; Stored in a local first: the address escapes `ptr-addr-of` itself.
  (let
    [h : H (mkh 1)]
    (let
      [p : (MutPtr i64)
        (unsafe
          (ptr-addr-of h.b))]
      (set! h (mkh 4))
      (unsafe
        (ptr-write! p 5))
      (test.assert-i64-eq h.a 4 "local pointer root assigned")
      (test.assert-i64-eq h.b 5 "local pointer written")))
  (let
    [h : H (mkh 1)]
    (unsafe
      (ptr-write!
        (begin
          (ptr-addr-of h.b))
        (begin
          (set! h (mkh 2))
          7)))
    (test.assert-i64-eq h.a 2 "begin pointer root assigned")
    (test.assert-i64-eq h.b 7 "begin pointer field written"))
  (let
    [h : H (mkh 1)]
    [c : bool true]
    (unsafe
      (ptr-write!
        (if c
          (ptr-addr-of h.b)
          (ptr-addr-of h.a))
        (begin
          (set! h (mkh 2))
          7)))
    (test.assert-i64-eq h.a 2 "if pointer root assigned")
    (test.assert-i64-eq h.b 7 "if pointer selected field")))

(define (nested-writes-and-branches) : unit
  ;; The inner write's pin release must not release the outer write's pin.
  (let
    [h : H (mkh 1)]
    (unsafe
      (ptr-write!
        (ptr-addr-of h.b)
        (begin
          (set! h (mkh 5))
          (ptr-write!
            (ptr-addr-of h.c)
            (begin
              (set! h (mkh 2))
              6))
          7)))
    (test.assert-i64-eq h.a 2 "nested write root assigned")
    (test.assert-i64-eq h.b 7 "outer nested write field")
    (test.assert-i64-eq h.c 6 "inner nested write field"))
  (let
    [h : H (mkh 1)]
    [k : bool false]
    (unsafe
      (ptr-write!
        (ptr-addr-of h.b)
        (begin
          (if k
            (set! h (mkh 2))
            (set! h (mkh 4)))
          7)))
    (test.assert-i64-eq h.a 4 "branch assignment in value")
    (test.assert-i64-eq h.b 7 "branch value write field")))

(define (other-roots) : unit
  (unsafe
    (ptr-write!
      (ptr-addr-of g.b)
      (begin
        (set! g (mkh 2))
        7)))
  (test.assert-i64-eq g.a 2 "global assigned")
  (test.assert-i64-eq g.b 7 "global field written")
  (let
    [t : (Tuple i64 i64 i64 i64 i64) (tuple 1 1 1 1 1)]
    (unsafe
      (ptr-write!
        (ptr-addr-of (tuple-ref t 3))
        (begin
          (set! t (tuple 2 2 2 2 2))
          7)))
    (test.assert-i64-eq (tuple-ref t 2) 2 "tuple slot 2 assigned")
    (test.assert-i64-eq (tuple-ref t 3) 7 "tuple slot 3 written"))
  (let
    [h : H (mkh 1)]
    (unsafe
      (ptr-write!
        (ptr-addr-of h)
        (begin
          (set! h (mkh 2))
          (mkh 7))))
    (test.assert-i64-eq h.a 7 "whole slot write a")
    (test.assert-i64-eq h.b 7 "whole slot write b")))

(define (param-field [h : H]) : i64
  (unsafe
    (ptr-write!
      (ptr-addr-of h.b)
      (begin
        (set! h (mkh 2))
        7)))
  (+ (* 10 h.a) h.b))

(define (main) : i64
  (field-value-assign)
  (nested-field-assign)
  (fixed-array-assign)
  (pointer-chains)
  (pointer-expressions)
  (nested-writes-and-branches)
  (other-roots)
  (test.assert-i64-eq (param-field (mkh 1)) 27 "parameter field write")
  42)