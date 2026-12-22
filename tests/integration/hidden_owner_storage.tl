;; #12572: storage the compiler names itself keeps its value: the array a `for`
;; or `any?` visits (SPEC: hidden loop state) and a borrowed temporary (SPEC
;; 3.10). `main` returns 42, or the number of the first case that failed.
(defstruct In
  (a i64)
  (b i64)
  (c i64))

;; Move-only.
(defstruct S
  (i In)
  (b (Box i64)))

(define failed : i64
  0)
(define steps : i64
  0)

;; Makes `(begin (step) s)` a temporary instead of the place `s`.
(define (step) : unit
  (set! steps (+ steps 1)))

(define (want [n : i64] [got : i64] [expected : i64]) : unit
  (when (and (= failed 0) (!= got expected)) (set! failed n)))

(define (mk) : S
  (S (In 1 2 3) (box 4)))

(define (write-in [p : (&mut In)]) : i64
  (set! p.a 5)
  p.a)

(define (write-ref [p : (&mut S)]) : i64
  (set! p.i.a 5)
  p.i.a)

(define (write-s [s : S]) : i64
  (set! s.i.a 5)
  2)

(define (read-in [p : (& In)] [n : i64]) : i64
  (+ (* 10 p.a) n))

(define (case-1) : i64
  (let
    [v : (Array i64 4) (array 1 1 1 1)]
    [t : i64 0]
    (for [o v]
      (set! (array-ref v 3) 7)
      (set! t (+ t o)))
    (+ (* 10 t) (array-ref v 3))))

(define (case-2) : i64
  (let
    [v : (Array i64 2) (array 1 1)]
    [t : i64 0]
    [_q : bool
      (any? [o v]
        (begin
          (set! (array-ref v 1) 7)
          (set! t (+ t o))
          false))]
    t))

;; The inner loop visits `v` as it is when that loop starts.
(define (case-3) : i64
  (let
    [v : (Array i64 2) (array 1 1)]
    [t : i64 0]
    (for [a v]
      (for [b v]
        (set! (array-ref v 1) 9)
        (set! t (+ t (* a b)))))
    t))

(define (case-4) : i64
  (let
    [a (make-array i64 32)]
    [t : i64 0]
    [v (array (slice-view a 0 32) (slice-view a 0 32))]
    (for [s v]
      (set! (array-ref v 1) (slice-view a 0 5))
      (set! t (+ t (array-length s))))
    t))

(define (case-5) : i64
  (let
    [v (array (In 1 2 3) (In 1 2 3))]
    [t : i64 0]
    (for [e v]
      (set! e.a 9))
    (for [e v]
      (set! t (+ t e.a)))
    t))

(define (case-6) : i64
  (let
    [v (array (mk) (mk))]
    [t (array-ref v 0).i]
    (for [e v]
      (set! e.i.a 5))
    t.a))

(define (case-7) : i64
  (let
    [v : (Array i64 2) (array 3 3)]
    [t : i64 0]
    (for [o
      (begin
        (set! v (array 1 1))
        v)]
      (set! (array-ref v 1) 9)
      (set! t (+ t o)))
    t))

(define (loops) : unit
  (want 1 (case-1) 47)
  (want 2 (case-2) 2)
  (want 3 (case-3) 12)
  (want 4 (case-4) 64)
  (want 5 (case-5) 2)
  (want 6 (case-6) 1)
  (want 7 (case-7) 2))

(define (case-10) : i64
  (let
    [s (In 1 2 3)]
    (+
      (*
        10
        (write-in
          (&mut
            (begin
              (step)
              s))))
      s.a)))

(define (case-11) : i64
  (let
    [s (mk)]
    (+
      (*
        10
        (write-in
          (&mut
            (begin
              (step)
              s.i))))
      s.i.a)))

(define (case-12) : i64
  (let
    [s (In 1 2 3)]
    (read-in
      (&
        (begin
          (step)
          s))
      (begin
        (set! s.a 7)
        0))))

(define (case-13) : i64
  (let
    [s (mk)]
    (read-in
      (&
        (begin
          (step)
          s.i))
      (let
        [o s]
        (set! o.i.a 5)
        2))))

(define (case-14) : i64
  (let
    [s (mk)]
    (read-in
      (&
        (begin
          (step)
          s.i))
      (write-s s))))

(define (case-15) : i64
  (let
    [s (mk)]
    [t s.i]
    (+
      (*
        10
        (write-ref
          (&mut
            (begin
              (step)
              s))))
      t.a)))

(define (case-16) : i64
  (let
    [s (In 1 2 3)]
    (+
      (*
        10
        (write-in
          (&mut
            (begin
              (set! s (In 6 2 3))
              s))))
      s.a)))

(define (temporaries) : unit
  (want 10 (case-10) 51)
  (want 11 (case-11) 51)
  (want 12 (case-12) 10)
  (want 13 (case-13) 12)
  (want 14 (case-14) 12)
  (want 15 (case-15) 51)
  (want 16 (case-16) 56))

(define (main) : i64
  (loops)
  (temporaries)
  (if (= failed 0)
    42
    failed))