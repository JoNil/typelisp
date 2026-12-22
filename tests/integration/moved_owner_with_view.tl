;; Where #12571 and #12572 meet: a Copy value read in place, whose owner is then
;; moved into a `with`, or whose storage is written under the name of a view.
(import stdlib.io)

(defstruct S
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(defstruct M
  (s S)
  (xs (Array i64 3))
  (p (Box i64)))

(defstruct G
  (m M)
  (s S))

(define failures : i64
  0)
(define dropped : i64
  0)

(define (mk [n : i64]) : S
  (S n 2 3 4))

(define (mm [n : i64]) : M
  (M (mk n) (array n n n) (box n)))

(define (mg [n : i64]) : G
  (G (mm n) (mk n)))

(define (drop-m [m : M]) : unit
  (set! dropped (+ (* 10 dropped) m.s.a)))

(define (first [s : S]) : i64
  s.a)

(define (pair [s : S] [n : i64]) : i64
  (+ (* 10 s.a) n))

(define (lent [s : (& S)] [n : i64]) : i64
  (+ (* 10 s.a) n))

(define (write-m [m : M]) : i64
  (begin
    (set! m.s.a 9)
    (set! (array-ref m.xs 1) 9)
    m.s.a))

(define (write-g [g : G]) : i64
  (begin
    (set! g.m.s.a 9)
    g.m.s.a))

(define (check
  ;; Read by the format template. lint-allow: unused-variable
  [name : String]
  [got : i64]
  [want : i64]) : unit
  (when
    (!= got want)
    (io.println "{name}: got {got}, want {want}")
    (set! failures (+ failures 1))))

(define (with-takes-over) : i64
  (let
    [s (mm 5)]
    [t s.s]
    [w : i64 0]
    (with ([o s drop-m]) (set! o.s.a 9) (set! w (first t)))
    (+ (* 10 w) (first t))))

(define (with-takes-alias) : i64
  (let
    [s (mm 5)]
    [v s]
    [t v.s]
    (with ([o v drop-m]) (set! o.s.a 9))
    (first t)))

(define (with-in-argument) : i64
  (let
    [s (mm 5)]
    (pair s.s (with ([o s drop-m]) (set! o.s.a 9) o.s.a))))

(define (with-assigned [c : bool]) : i64
  (let
    [s (mm 5)]
    [t s.s]
    (with ([o s drop-m]) (when c (set! o (mm 7))) (set! o.s.a 9))
    (first t)))

(define (with-copy) : i64
  (let
    [s (mm 5)]
    [t (with ([o (mm 6) drop-m]) (+ o.s.a (first s.s)))]
    [u s.s]
    (+ (* 100 t) (+ (* 10 (write-m s)) (first u)))))

(define (with-then-call) : i64
  (let
    [s (mm 5)]
    (with
      ([o s drop-m])
      (let
        [t o.s]
        (set! o.s.a 9)
        (+ (* 10 (first t)) o.s.a)))))

(define (view-then-moved) : i64
  (let
    [g (mg 5)]
    [t
      (let
        [u (& g).m]
        u.s)]
    (+ (* 10 (write-g g)) t.a)))

(define (view-part-then-moved [c : bool]) : i64
  (let
    [g (mg 5)]
    [t
      (let
        [u (& g).m]
        (when c (set! u (mm 3)))
        u.s)]
    (+ (* 10 (write-g g)) t.a)))

(define (binder-then-moved) : i64
  (let
    [g (mg 5)]
    [t
      (match (& g)
        [(G m _) m.s])]
    (+ (* 10 (write-g g)) t.a)))

(define (for-view) : i64
  (let
    [g (mg 1)]
    [t : i64 0]
    (let
      [u (&mut g).m]
      (for [e u.xs]
        (set! (array-ref u.xs 1) 5)
        (set! (array-ref u.xs 2) 5)
        (set! t (+ (* 10 t) e))))
    (+ (* 10 t) (array-ref g.m.xs 2))))

(define (for-assigned-view) : i64
  (let
    [g (mg 1)]
    [t : i64 0]
    (let
      [u (& g).m]
      (for [e u.xs]
        (set! u (mm 5))
        (set! t (+ (* 10 t) e))))
    (+ (* 10 t) (array-ref g.m.xs 2))))

(define (for-with) : i64
  (let
    [s (mm 1)]
    [t : i64 0]
    (with
      ([o s drop-m])
      (for [e o.xs]
        (set! (array-ref o.xs 1) 5)
        (set! (array-ref o.xs 2) 5)
        (set! t (+ (* 10 t) e))))
    t))

(define (borrow-view) : i64
  (let
    [g (mg 5)]
    [u (&mut g).m]
    (lent
      (&
        (begin
          (set! dropped 0)
          u.s))
      (begin
        (set! u.s.a 9)
        u.s.a))))

(define (borrow-with) : i64
  (let
    [s (mm 5)]
    (with
      ([o s drop-m])
      (lent
        (&
          (begin
            (set! dropped 0)
            o.s))
        (begin
          (set! o.s.a 9)
          o.s.a)))))

(define (main) : i64
  (begin
    (check "with takes over" (with-takes-over) 55)
    (check "with takes alias" (with-takes-alias) 5)
    (check "with in argument" (with-in-argument) 59)
    (check "dropped" dropped 999)
    (check "with assigned" (with-assigned true) 5)
    (check "with not assigned" (with-assigned false) 5)
    (check "with copy" (with-copy) 1195)
    (check "with then call" (with-then-call) 59)
    (check "view then moved" (view-then-moved) 95)
    (check "view part then moved" (view-part-then-moved false) 95)
    (check "view part then moved, taken" (view-part-then-moved true) 93)
    (check "binder then moved" (binder-then-moved) 95)
    (check "for view" (for-view) 1115)
    (check "for assigned view" (for-assigned-view) 1111)
    (check "for with" (for-with) 111)
    (check "borrow view" (borrow-view) 59)
    (check "borrow with" (borrow-with) 59)
    (if (= failures 0)
      42
      1)))