;; #12628: a view bound from a join (an `if`, `cond` or `match` that may give an
;; assigned view's own value) keeps the value it was bound to.
(import stdlib.io)

(defstruct S
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(defstruct M
  (s S)
  (p (Box i64)))

(defstruct G
  (m M)
  (s S))

(defstruct One
  (p (Box i64)))

(defstruct Two
  (n i64)
  (p (Box i64)))

(defstruct Words
  (one One)
  (two Two)
  (n i64))

(defenum Choice
  (Left Two i64)
  (Right i64))

(defstruct Chooser
  (choice Choice)
  (n i64))

(define failures : i64
  0)

(define (mk [n : i64]) : S
  (S n 2 3 4))

(define (mm [n : i64]) : M
  (M (mk n) (box n)))

(define (mg [n : i64]) : G
  (G (mm n) (mk n)))

(define (mw [n : i64]) : Words
  (Words (One (box n)) (Two n (box n)) n))

(define (check
  ;; Read by the format template. lint-allow: unused-variable
  [name : String]
  [got : i64]
  [want : i64]) : unit
  (when
    (!= got want)
    (io.println "{name}: got {got}, want {want}")
    (set! failures (+ failures 1))))

(define (owner [c : bool]) : i64
  (let
    [g (mg 1)]
    [u (& g).m]
    (set! u (mm 3))
    (let
      [t
        (if c
          u
          (& g).m)]
      (set! u (mm 4))
      (+ (* 10 t.s.a) u.s.a))))

(define (other [c : bool]) : i64
  (let
    [g (mg 1)]
    [h (mg 2)]
    [u (& g).m]
    (set! u (mm 3))
    (let
      [t
        (if c
          u
          (& h).m)]
      (set! u (mm 4))
      t.s.a)))

(define (clauses [c : i64]) : i64
  (let
    [g (mg 1)]
    [h (mg 2)]
    [u (& g).m]
    (set! u (mm 3))
    (let
      [t (cond [(= c 1) u] [(= c 2) (& h).m] [else (& g).m])]
      (set! u (mm 4))
      t.s.a)))

(define (arms [c : i64]) : i64
  (let
    [g (mg 1)]
    [h (mg 2)]
    [u (& g).m]
    (set! u (mm 3))
    (let
      [t
        (match c
          [1 u]
          [_ (& h).m])]
      (set! u (mm 4))
      t.s.a)))

(define (inner-let [c : bool]) : i64
  (let
    [g (mg 1)]
    [u (& g).m]
    (set! u (mm 3))
    (let
      [t
        (let
          [w
            (if c
              u
              (& g).m)]
          w)]
      (set! u (mm 4))
      t.s.a)))

(define (inner-join [c : bool]) : i64
  (let
    [g (mg 1)]
    [h (mg 2)]
    [u (& g).m]
    (set! u (mm 3))
    (let
      [t
        (if c
          (if (not c)
            (& h).m
            u)
          (& g).m)]
      (set! u (mm 4))
      t.s.a)))

(define (mutable [c : bool]) : i64
  (let
    [g (mg 1)]
    [h (mg 2)]
    [u (&mut g).m]
    (set! u (mm 3))
    (let
      [t
        (if c
          u
          (& h).m)]
      (set! u (mm 4))
      t.s.a)))

(define (assigned [c : bool]) : i64
  (let
    [g (mg 1)]
    [h (mg 2)]
    [u (& g).m]
    (set! u (mm 3))
    (let
      [t
        (if c
          u
          (& h).m)]
      (set! u (mm 4))
      (let
        [r : i64 t.s.a]
        (set! t (mm 9))
        (+ (* 100 r) (+ (* 10 t.s.a) u.s.a))))))

(define (one-word [c : bool]) : i64
  (let
    [g (mw 1)]
    [h (mw 2)]
    [u (& g).one]
    (set! u (One (box 3)))
    (let
      [t
        (if c
          u
          (& h).one)]
      (set! u (One (box 4)))
      (deref t.p))))

(define (two-word [c : bool]) : i64
  (let
    [g (mw 1)]
    [h (mw 2)]
    [u (& g).two]
    (set! u (Two 3 (box 3)))
    (let
      [t
        (if c
          u
          (& h).two)]
      (set! u (Two 4 (box 4)))
      (+ (* 10 t.n) (deref t.p)))))

(define (two-n [t : (& Two)]) : i64
  t.n)

(define (binder [c : bool]) : i64
  (let
    [g (Chooser (Left (Two 1 (box 1)) 2) 1)]
    [h (mw 2)]
    (match (& g).choice
      [(Left k _)
        (set! k (Two 3 (box 3)))
        (let
          [t
            (if c
              k
              (& h).two)]
          (set! k (Two 4 (box 4)))
          (two-n (& t)))]
      [_ 0])))

;; The join gives the owner's storage: the `set!` leaves that alone as well.
(define (later [c : bool]) : i64
  (let
    [g (mg 1)]
    [h (mg 2)]
    [u (& g).m]
    [t
      (if c
        u
        (& h).m)]
    (set! u (mm 3))
    (+ (* 10 t.s.a) u.s.a)))

(define (main) : i64
  (begin
    (check "owner" (owner true) 34)
    (check "other" (other true) 3)
    (check "clauses" (clauses 1) 3)
    (check "arms" (arms 1) 3)
    (check "inner let" (inner-let true) 3)
    (check "inner join" (inner-join true) 3)
    (check "mutable" (mutable true) 3)
    (check "assigned" (assigned true) 394)
    (check "one word" (one-word true) 3)
    (check "two word" (two-word true) 33)
    (check "binder" (binder true) 3)
    (check "not assigned yet" (later true) 13)
    (if (= failures 0)
      42
      1)))