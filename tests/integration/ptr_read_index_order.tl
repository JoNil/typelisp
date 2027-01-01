;; #13324: `(array-ref (ptr-read p) index)` reads the value before the index runs
;; (SPEC 5.20), so an index that writes the same storage does not change it: 10. A
;; place receiver (a local, `(deref p).arr`) is no value; it is read after the
;; index: 99. Exit 42.
(defstruct H
  (arr (Array i64 2))
  (nest (Array (Array i64 2) 2))
  (t (Tuple (Array i64 2) i64)))

(define g : H
  (make))

(define (make) : H
  (H (array 10 20) (array (array 10 20) (array 30 40)) (tuple (array 10 20) 1)))

(define (poke [p : (MutPtr (Array i64 2))]) : i64
  (unsafe
    (ptr-write! p (array 99 98)))
  0)

(define (poke-ref [a : (&mut (Array i64 2))]) : i64
  (set! (array-ref a 0) 99)
  0)

(define (direct) : i64
  (let
    [h (make)]
    (unsafe
      (array-ref
        (ptr-read (ptr-addr-of h.arr))
        (begin
          (set! (array-ref h.arr 0) 99)
          0)))))

(define (field) : i64
  (let
    [h (make)]
    (unsafe
      (array-ref
        (ptr-read (ptr-addr-of h)).arr
        (begin
          (set! (array-ref h.arr 0) 99)
          0)))))

(define (tuple-part) : i64
  (let
    [h (make)]
    (unsafe
      (array-ref
        (tuple-ref (ptr-read (ptr-addr-of h.t)) 0)
        (begin
          (set! (array-ref (tuple-ref h.t 0) 0) 99)
          0)))))

(define (outer-index) : i64
  (let
    [h (make)]
    (unsafe
      (array-ref
        (array-ref
          (ptr-read (ptr-addr-of h.nest))
          (begin
            (set! (array-ref (array-ref h.nest 0) 0) 99)
            0))
        0))))

(define (inner-index) : i64
  (let
    [h (make)]
    (unsafe
      (array-ref
        (array-ref (ptr-read (ptr-addr-of h.nest)) 0)
        (begin
          (set! (array-ref (array-ref h.nest 0) 0) 99)
          0)))))

(define (of-global) : i64
  (let
    [v
      (unsafe
        (array-ref
          (ptr-read (ptr-addr-of g.arr))
          (begin
            (set! (array-ref g.arr 0) 99)
            0)))]
    (set! (array-ref g.arr 0) 10)
    v))

(define (one-element) : i64
  (let
    [w : (Array i64 1) (array 10)]
    (unsafe
      (array-ref
        (ptr-read (ptr-addr-of w))
        (begin
          (set! (array-ref w 0) 99)
          0)))))

(define (tuple-element) : i64
  (let
    [w : (Array (Tuple i64 i64) 2) (array (tuple 10 1) (tuple 20 2))]
    (unsafe
      (tuple-ref
        (array-ref
          (ptr-read (ptr-addr-of w))
          (begin
            (set! (array-ref w 0) (tuple 99 1))
            0))
        0))))

(define (through-block) : i64
  (let
    [h (make)]
    (unsafe
      (array-ref
        (begin
          (ptr-read (ptr-addr-of h.arr)))
        (begin
          (set! (array-ref h.arr 0) 99)
          0)))))

(define (through-let) : i64
  (let
    [h (make)]
    (unsafe
      (array-ref
        (let
          [p (ptr-addr-of h.arr)]
          (ptr-read p))
        (begin
          (set! (array-ref h.arr 0) 99)
          0)))))

;; Only one arm reads through the pointer.
(define (through-if [c : bool]) : i64
  (let
    [h (make)]
    [o (make)]
    (unsafe
      (array-ref
        (if c
          (ptr-read (ptr-addr-of h.arr))
          o.arr)
        (begin
          (set! (array-ref h.arr 0) 99)
          0)))))

(define (through-match [c : i64]) : i64
  (let
    [h (make)]
    (unsafe
      (array-ref
        (match c
          [0 (ptr-read (ptr-addr-of h.arr))]
          [_ (ptr-read (ptr-addr-of g.arr))])
        (begin
          (set! (array-ref h.arr 0) 99)
          0)))))

(define (index-pointer-write) : i64
  (let
    [h (make)]
    [p
      (unsafe
        (ptr-addr-of h.arr))]
    (unsafe
      (array-ref
        (ptr-read p)
        (begin
          (ptr-write! p (array 99 98))
          0)))))

(define (index-call) : i64
  (let
    [h (make)]
    [p
      (unsafe
        (ptr-addr-of h.arr))]
    (unsafe
      (array-ref (ptr-read p) (poke p)))))

(define (index-call-reference) : i64
  (let
    [h (make)]
    (unsafe
      (array-ref (ptr-read (ptr-addr-of h.arr)) (poke-ref (&mut h.arr))))))

(define (local-place) : i64
  (let
    [h (make)]
    (array-ref
      h.arr
      (begin
        (set! (array-ref h.arr 0) 99)
        0))))

(define (pointer-field-place) : i64
  (let
    [h (make)]
    [p
      (unsafe
        (ptr-addr-of h))]
    (unsafe
      (array-ref
        (deref p).arr
        (begin
          (set! (array-ref h.arr 0) 99)
          0)))))

(define (main) : i64
  (let
    [values : (Array i64 16)
      (array
        (direct)
        (field)
        (tuple-part)
        (outer-index)
        (inner-index)
        (of-global)
        (one-element)
        (tuple-element)
        (through-block)
        (through-let)
        (through-if true)
        (through-if false)
        (through-match 0)
        (index-pointer-write)
        (index-call)
        (index-call-reference))]
    [i : i64 0]
    (while (< i 16)
      (when (!= (array-ref values i) 10) (return (+ 100 i)))
      (+= i 1))
    (when (!= (local-place) 99) (return 1))
    (when (!= (pointer-field-place) 99) (return 2))
    42))