;; #12830: an `if` or `match` receiver may select an array inside a nested
;; dynamic array. The index or the value may replace the outer array; the store
;; lands in the array the variable has then (SPEC 5.10). It used the buffer the
;; branch found before they ran, which another variable may own by then.
;; With no argument every store is in range (exit 42). An argument selects a
;; store whose value assigns a shorter array, which must trap (exit 134).
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.test)

(defstruct Cell
  (x i64)
  (y i64)
  (z i64)
  (w i64))

(defstruct Holder
  (tag i64)
  (rows (__tl_dyn-array (__tl_dyn-array (Array i64 3)))))

(defstruct Raw
  (tag i64)
  (data (Array i64 6)))

(define (fresh) : (Array i64 3)
  (make-array i64 3))

(define (row [n : i64]) : (__tl_dyn-array (Array i64 3))
  (__tl_make-array (Array i64 3) n))

(define (rows [n : i64]) : (__tl_dyn-array (__tl_dyn-array (Array i64 3)))
  (let
    [made : (__tl_dyn-array (__tl_dyn-array (Array i64 3)))
      (__tl_make-array (__tl_dyn-array (Array i64 3)) 2)]
    (for [i (iterator.range 0 2)]
      (set! (array-ref made i) (row n)))
    made))

(define (blocks [n : i64]) : (__tl_dyn-array
    (__tl_dyn-array (__tl_dyn-array (Array i64 3))))
  (let
    [made : (__tl_dyn-array (__tl_dyn-array (__tl_dyn-array (Array i64 3))))
      (__tl_make-array (__tl_dyn-array (__tl_dyn-array (Array i64 3))) 2)]
    (for [i (iterator.range 0 2)]
      (set! (array-ref made i) (rows n)))
    made))

(define shared-rows : (__tl_dyn-array (__tl_dyn-array (Array i64 3)))
  (__tl_make-array (__tl_dyn-array (Array i64 3)) 0))

;; The old array lives on in another variable, which the store must not reach.
(define (moved [pick : bool]) : unit
  (let
    [a (rows 2)]
    [old (rows 2)]
    [other : (Array i64 3) (make-array i64 3)]
    (set!
      (array-ref
        (if pick
          (array-ref (array-ref a 0) 1)
          other)
        2)
      (begin
        (set! old (replace! a (rows 4)))
        7))
    (test.assert-i64-eq
      (array-ref (array-ref (array-ref a 0) 1) 2)
      (if pick
        7
        0)
      "assigned array")
    (test.assert-i64-eq
      (array-ref (array-ref (array-ref old 0) 1) 2)
      0
      "moved array")
    (test.assert-i64-eq
      (array-ref other 2)
      (if pick
        0
        7)
      "other arm")))

(define (index-and-value) : unit
  (let
    [a (rows 2)]
    [other : (Array i64 3) (make-array i64 3)]
    (set!
      (array-ref
        (if (= (array-length a) 2)
          (array-ref (array-ref a 0) 1)
          other)
        (begin
          (set! a (rows 3))
          2))
      7)
    (test.assert-i64-eq (array-ref (array-ref (array-ref a 0) 1) 2) 7 "index")
    (set!
      (array-ref
        (if (= (array-length a) 2)
          (array-ref (array-ref a 0) 1)
          other)
        (begin
          (set! a (rows 4))
          2))
      (begin
        (set! a (rows 5))
        8))
    (test.assert-i64-eq (array-ref (array-ref (array-ref a 0) 1) 2) 8 "both")
    ;; Growth moves the outer elements and the inner buffer.
    (set!
      (array-ref
        (if (= (array-length a) 2)
          (array-ref (array-ref a 0) 1)
          other)
        2)
      (begin
        (__tl_array-push! a (row 1))
        (__tl_array-push! (array-ref a 0) (array 1 2 3))
        9))
    (test.assert-i64-eq (array-ref (array-ref (array-ref a 0) 1) 2) 9 "growth")))

;; Arms of different roots and depths, chosen by `match` around an `if`. Every
;; root is replaced, so each arm must name its own.
(define (mixed [pick : i64]) : i64
  (let
    [deep (blocks 2)]
    [held : Holder (Holder 1 (rows 2))]
    [flat (row 2)]
    [other : (Array i64 3) (make-array i64 3)]
    [selections : i64 0]
    (set! shared-rows (rows 2))
    (set!
      (array-ref
        (begin
          (+= selections 1)
          (match pick
            [0 (array-ref (array-ref (array-ref deep 1) 0) 1)]
            [1
              (let
                [at : i64 (- pick 1)]
                (array-ref (array-ref held.rows 1) at))]
            [_
              (if (= pick 2)
                (array-ref (array-ref shared-rows 0) 1)
                (cond
                  [(= pick 3) (array-ref flat 1)]
                  [(= pick 4) other]
                  [else (fresh)]))]))
        1)
      (begin
        (set! deep (blocks 3))
        (set! held (Holder 2 (rows 3)))
        (set! shared-rows (rows 3))
        (set! flat (row 3))
        (set! other (make-array i64 3))
        7))
    (test.assert-i64-eq selections 1 "receiver runs once")
    (+
      (array-ref (array-ref (array-ref (array-ref deep 1) 0) 1) 1)
      (+
        (* 10 (array-ref (array-ref (array-ref held.rows 1) 0) 1))
        (+
          (* 100 (array-ref (array-ref (array-ref shared-rows 0) 1) 1))
          (+
            (* 1000 (array-ref (array-ref flat 1) 1))
            (* 10000 (array-ref other 1))))))))

;; An inner array of the selected one, and a value built in place.
(define (projected) : unit
  (let
    [a : (__tl_dyn-array (__tl_dyn-array (Array (Array Cell 2) 2)))
      (__tl_make-array (__tl_dyn-array (Array (Array Cell 2) 2)) 1)]
    [other : (Array (Array Cell 2) 2) (make-array (Array Cell 2) 2)]
    (set! (array-ref a 0) (__tl_make-array (Array (Array Cell 2) 2) 2))
    (set!
      (array-ref
        (array-ref
          (match (array-length a)
            [1 (array-ref (array-ref a 0) 1)]
            [_ other])
          1)
        0)
      (Cell
        1
        (begin
          (set! a (__tl_make-array (__tl_dyn-array (Array (Array Cell 2) 2)) 1))
          (set! (array-ref a 0) (__tl_make-array (Array (Array Cell 2) 2) 3))
          7)
        3
        4))
    (test.assert-i64-eq
      (array-ref (array-ref (array-ref (array-ref a 0) 1) 1) 0).y
      7
      "constructor")))

;; A raw write of an element holds its variable's storage until the write.
(define (raw-element) : unit
  (let
    [made : Raw (Raw 1 (array 1 1 1 1 1 1))]
    (unsafe
      (ptr-write!
        (ptr-addr-of (array-ref made.data 1))
        (begin
          (set! made (Raw 2 (array 2 2 2 2 2 2)))
          7)))
    (test.assert-i64-eq (array-ref made.data 1) 7 "raw write")
    (test.assert-i64-eq made.tag 2 "raw write beside")))

;; The value leaves the function, so nothing is stored.
(define (left [out : (&mut (Array i64 3))] [pick : bool]) : i64
  (let
    [a (rows 2)]
    (set! shared-rows (rows 2))
    (set!
      (array-ref
        (if pick
          (array-ref (array-ref shared-rows 0) 1)
          (array-ref (array-ref a 0) 1))
        2)
      (begin
        (set! shared-rows (rows 3))
        (when pick (return (array-ref (deref out) 0)))
        7))
    (array-ref (array-ref (array-ref a 0) 1) 2)))

;; The selected element is gone from the array the value assigned, unless the
;; other arm was selected.
(define (shorter [pick : bool]) : i64
  (let
    [a (rows 2)]
    [other : (Array i64 3) (make-array i64 3)]
    (set!
      (array-ref
        (if pick
          (array-ref (array-ref a 0) 1)
          other)
        2)
      (begin
        (set! a (rows 1))
        7))
    (array-ref other 2)))

(define (main) : i64
  (if (> (io.arg-count) 1)
    (shorter true)
    (let
      [out : (Array i64 3) (array 5 0 0)]
      (moved true)
      (moved false)
      (index-and-value)
      (test.assert-i64-eq (mixed 0) 7 "three levels")
      (test.assert-i64-eq (mixed 1) 70 "field")
      (test.assert-i64-eq (mixed 2) 700 "global")
      (test.assert-i64-eq (mixed 3) 7000 "one level")
      (test.assert-i64-eq (mixed 4) 70000 "variable")
      (test.assert-i64-eq (mixed 5) 0 "temporary")
      (projected)
      (raw-element)
      (test.assert-i64-eq (left (&mut out) true) 5 "exit")
      (test.assert-i64-eq
        (array-ref (array-ref (array-ref shared-rows 0) 1) 2)
        0
        "nothing stored")
      (test.assert-i64-eq (left (&mut out) false) 7 "no exit")
      (test.assert-i64-eq (shorter false) 7 "other arm in range")
      42)))