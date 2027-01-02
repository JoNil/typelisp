;; Direct field reads on reference-holding struct temporaries: elided and
;; explicit lifetimes, returning a reference field, nested struct build,
;; call result, tuple projection into struct field, and non-aliasing scalar
;; read from a mutable-reference holder.
(defstruct V
  (:lifetimes r)
  (n i64)
  (xs (& r (Slice i64))))

(defstruct Outer
  (:lifetimes r)
  (tag i64)
  (v (V r)))

(defstruct MutHolder
  (:lifetimes r)
  (n i64)
  (p (&mut r (Slice i64))))

(define (read-elided [xs : (& (Slice i64))]) : i64
  (V (length xs) xs).n)

(define (read-explicit [xs : (& r (Slice i64))]) : i64
  (V (+ (length xs) 1) xs).n)

(define (return-ref [xs : (& r (Slice i64))]) : (& r (Slice i64))
  (V (length xs) xs).xs)

(define (make-v [xs : (& r (Slice i64))]) : (V r)
  (V (* (length xs) 2) xs))

(define (read-call [xs : (& r (Slice i64))]) : i64
  (+ (make-v xs).n (array-ref (make-v xs).xs 0)))

(define (unwrap-nested [xs : (& r (Slice i64))]) : (V r)
  (Outer 5 (V (length xs) xs)).v)

(define (read-nested [xs : (& r (Slice i64))]) : i64
  (+ (Outer 5 (V (length xs) xs)).v.n (array-ref (unwrap-nested xs).xs 2)))

(define (read-tuple-nested [xs : (& r (Slice i64))]) : i64
  (tuple-ref (tuple (V (length xs) xs) 1) 0).n)

(define (read-mut-holder-scalar) : i64
  (let
    [arr : (Array i64 2) (array 4 5)]
    [n : i64 (MutHolder 3 (&mut arr)).n]
    (set! (array-ref arr 0) (+ (array-ref arr 0) 2))
    (+ n (array-ref arr 0))))

(define (main) : i64
  (let
    [arr : (Array i64 3) (array 10 20 7)]
    [xs (slice-view arr 0 3)]
    [a : i64 (read-elided xs)]
    [b : i64 (read-explicit xs)]
    [c : i64 (array-ref (return-ref xs) 1)]
    [d : i64 (read-call xs)]
    [e : i64 (read-nested xs)]
    [f : i64 (read-tuple-nested xs)]
    [g : i64 (read-mut-holder-scalar)]
    ;; 3 + 4 + 20 + (6 + 10) + (3 + 7) + 3 + (3 + 6) = 65
    (+ a (+ b (+ c (+ d (+ e (+ f g))))))))