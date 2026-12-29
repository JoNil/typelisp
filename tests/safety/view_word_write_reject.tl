;; #12723, #12730: writes that reach a copy of a viewed word or a part that
;; a copy still reads (found in the review of #12739). Each function but `main`
;; has one error.
(defenum U
  (P i64 (Box i64))
  (Q i64 i64))

(defstruct M
  (e U)
  (n i64))

(defenum O
  (Some M)
  (None))

(defstruct T
  (b (Box i64))
  (n i64))

(defstruct H
  (o O)
  (t (Box T))
  (b (Box i64)))

(define (put [p : (&mut (Box i64))] [n : i64]) : unit
  (set! (deref p) (box n)))

(define (take [p : (&mut (Box i64))] [n : i64]) : (Box i64)
  (replace! (deref p) (box n)))

(define (view [h : (&mut q H)]) : (in q (Box i64))
  h.b)

(define (copy-matched [h : (&mut q H)]) : i64
  (match h.o
    [(Some m)
      (let
        [t m]
        (match t.e
          [(P _ x)
            (begin
              (set! m.e (U.Q 1 1234567))
              (deref x))]
          [_ 1]))]
    [_ 2]))

(define (copy-projected [h : (&mut q H)]) : i64
  (match h.t
    [w
      (let
        [t w]
        [p (deref t).b]
        (begin
          (set! (deref w) (T (box 9) 2))
          (deref p)))]))

(define (call-lent [h : (&mut q H)]) : unit
  (put (&mut (view h)) 9))

(define (call-taken [h : (&mut q H)]) : i64
  (let
    [o (take (&mut (view h)) 9)]
    (deref o)))

(define (call-taken-written [h : (&mut q H)]) : i64
  (let
    [o (take (&mut (view h)) 9)]
    (begin
      (set! (deref o) 5)
      (deref h.b))))

(define (call-lent-in-begin [h : (&mut q H)]) : unit
  (put
    (&mut
      (begin
        (view h)))
    9))

(define (main) : i64
  0)