;; #12572: a Copy value read out of a place keeps its value when the place's
;; owner is moved and the new owner writes the storage. `main` returns 42, or
;; the number of the first case that failed.
(import stdlib.comptime)

(defstruct In
  (a i64)
  (b i64)
  (c i64))

;; Move-only.
(defstruct S
  (i In)
  (b (Box i64)))

(defstruct W
  (s S)
  (n i64))

(defstruct P
  (i In)
  (n i64))

(defstruct A
  (v (Array i64 4))
  (b (Box i64)))

(defenum E
  (Pair In S)
  (Only S)
  (None))

(defenum F
  (X In)
  (Y i64 i64 i64))

(defstruct T
  (f F)
  (b (Box i64)))

(define failed : i64
  0)

(define (want [n : i64] [got : i64] [expected : i64]) : unit
  (when (and (= failed 0) (!= got expected)) (set! failed n)))

(define (mk) : S
  (S (In 1 2 3) (box 4)))

(define (write-in [p : (&mut In)]) : i64
  (set! p.a 5)
  0)

(define (first-of [i : In] [n : i64]) : i64
  (+ (* 10 i.a) n))

;; Callees that write the storage of a parameter they own.
(define (write-s [s : S]) : i64
  (set! s.i.a 5)
  s.i.a)

(define (adopt-s [s : S]) : i64
  (let
    [o s]
    (set! o.i.a 5)
    o.i.a))

(define (forward-s [s : S]) : i64
  (write-s s))

(define (updated [s : S]) : S
  (set! s.i.a 5)
  s)

(define (both [i : In] [s : S]) : i64
  (set! s.i.a 5)
  (+ (* 10 i.a) s.i.a))

(define (both-of [s : S]) : i64
  (both s.i s))

(define (in-after [s : S]) : In
  (set! s.i.a 5)
  (In 1 2 3))

(define (write-t [t : T]) : i64
  (set! t.f (Y 9 9 9))
  0)

(define (write-pair [p : (Tuple In (Box i64))]) : i64
  (set! (tuple-ref p 0) (In 5 5 5))
  0)

(define (write-array [p : (Array S 2)]) : i64
  (set! (array-ref p 0).i.a 5)
  0)

;; A tail call forwards its parameter's storage past the end of this frame, on
;; one path only.
(define (tail-or-not [s : S] [f : (-> S i64)] [tail? : bool]) : i64
  (let
    [t s.i]
    (if tail?
      (f s)
      (begin
        (f s)
        t.a))))

(define (tail-direct [s : S] [n : i64] [acc : i64]) : i64
  (let
    [t s.i]
    (if (= n 0)
      (+ acc (+ (first-of t 0) (write-s s)))
      (tail-direct s (- n 1) (+ acc (- (first-of t 0) 10))))))

(define cleaned : i64
  0)

(define (record [digit : i64]) : unit
  (set! cleaned (+ (* 10 cleaned) digit)))

;; Move-only, with a declared cleanup.
(defstruct Token
  (:cleanup cleanup-token)
  (i In)
  (digit i64 (:cleanup record)))

(define (end-token [k : Token]) : i64
  (set! k.i.a 5)
  (cleanup-token k)
  0)

(define (drop-s [_s : S]) : unit
  unit)

(define (keep-in [s : S]) : In
  (let
    [t s.i]
    [o s]
    (set! o.i.a 5)
    t))

(defmacro (take-and-write! [x : comptime.Expr]) : comptime.Expr
  `(let
    [o ,x]
    (set! o.i.a 5)
    unit))

;; The owner moves into another binding.
(define (case-1) : i64
  (let
    [s (mk)]
    [t s.i]
    [o s]
    (set! o.i.a 5)
    t.a))

(define (case-2) : i64
  (let
    [s (mk)]
    [t s.i]
    [b s]
    [c b]
    [d c]
    (set! d.i.a 5)
    t.a))

(define (case-3) : i64
  (let
    [w (W (mk) 3)]
    [t w.s.i]
    [o w]
    (set! o.s.i.a 5)
    t.a))

(define (case-4) : i64
  (let
    [s : (Tuple In (Box i64)) (tuple (In 1 2 3) (box 4))]
    [t (tuple-ref s 0)]
    [o s]
    (set! (tuple-ref o 0) (In 5 5 5))
    t.a))

(define (case-5) : i64
  (let
    [s (A (array 1 1 1 1) (box 4))]
    [t s.v]
    [o s]
    (set! (array-ref o.v 0) 5)
    (array-ref t 0)))

(define (case-6) : i64
  (let
    [s (mk)]
    [t s.i]
    [o s]
    [_old (replace! o.i (In 5 5 5))]
    t.a))

(define (case-7) : i64
  (let
    [s (mk)]
    [t s.i]
    [o s]
    [_z (write-in (&mut o.i))]
    t.a))

(define (case-8) : i64
  (let
    [s (mk)]
    [t s.i]
    (take-and-write! s)
    t.a))

(define (case-9) : i64
  (let
    [s (mk)]
    [t s.i]
    [r (& t)]
    [t : i64 9]
    [o s]
    (set! o.i.a t)
    r.a))

(define (case-10) : i64
  (let
    [s (mk)]
    [t s.i]
    [f
      (lambda ([n : i64]) : i64
        (+ n t.a))]
    [o s]
    (set! o.i.a 5)
    (f 0)))

(define (case-11) : i64
  (let
    [r (keep-in (mk))]
    r.a))

(define (bindings) : unit
  (want 1 (case-1) 1)
  (want 2 (case-2) 1)
  (want 3 (case-3) 1)
  (want 4 (case-4) 1)
  (want 5 (case-5) 1)
  (want 6 (case-6) 1)
  (want 7 (case-7) 1)
  (want 8 (case-8) 1)
  (want 9 (case-9) 1)
  (want 10 (case-10) 1)
  (want 11 (case-11) 1))

;; A `with` takes the owner over from the binding it was moved into.
(define (case-15) : i64
  (let
    [s (mk)]
    [t s.i]
    [b s]
    [x : i64 (with ([o b drop-s]) (set! o.i.a 5) 0)]
    (+ x t.a)))

;; The copy is never cleaned, and the moved value exactly once.
(define (case-16) : i64
  (let
    [k (Token (In 1 2 3) 7)]
    [t k.i]
    [_q (end-token k)]
    (+ (* 10 t.a) cleaned)))

(define (case-17) : i64
  (let
    [k (Token (In 1 2 3) 8)]
    [t k.i]
    [o k]
    (set! o.i.a 5)
    (cleanup-token o)
    (+ (* 100 t.a) cleaned)))

(define (resources) : unit
  (want 15 (case-15) 1)
  (want 16 (case-16) 17)
  (want 17 (case-17) 178))

;; The move is on one path only.
(define (case-20 [yes : bool]) : i64
  (let
    [s (mk)]
    [t s.i]
    (if yes
      (let
        [o s]
        (set! o.i.a 5))
      unit)
    t.a))

(define (case-21 [yes : bool]) : i64
  (let
    [s (mk)]
    [t s.i]
    (if yes
      (write-s s)
      0)
    t.a))

(define (case-22) : i64
  (let
    [n : i64 0]
    [k : i64 0]
    (while (< k 2)
      (let
        [s (mk)]
        [t s.i]
        [o s]
        (when (= k 1) (set! o.i.a 5))
        (set! n (+ n t.a)))
      (set! k (+ k 1)))
    n))

(define (case-23) : i64
  (let
    [n : i64 0]
    [k : i64 0]
    (while (< k 2)
      (let
        [s (mk)]
        [t s.i]
        [_q
          (if (= k 1)
            (write-s s)
            0)]
        (set! n (+ n t.a)))
      (set! k (+ k 1)))
    n))

(define (case-24) : i64
  (let
    [s (mk)]
    [t s.i]
    (while true
      (let
        [o s]
        (set! o.i.a 5))
      (break))
    t.a))

(define (paths) : unit
  (want 20 (case-20 true) 1)
  (want 21 (case-21 true) 1)
  (want 22 (case-22) 2)
  (want 23 (case-23) 2)
  (want 24 (case-24) 1))

;; The owner moves into a callee, or while a call's operands are evaluated.
(define (case-30) : i64
  (let
    [s (mk)]
    [t s.i]
    [_q (write-s s)]
    t.a))

(define (case-31) : i64
  (let
    [s (mk)]
    [t s.i]
    [_q (adopt-s s)]
    t.a))

(define (case-32) : i64
  (let
    [s (mk)]
    [t s.i]
    [_q (forward-s s)]
    t.a))

(define (case-33) : i64
  (let
    [s (mk)]
    (both s.i s)))

(define (case-35) : i64
  (let
    [s (mk)]
    [t s.i]
    [f : (-> S i64) write-s]
    [_q (f s)]
    t.a))

(define (case-36) : i64
  (let
    [s (mk)]
    [k : i64 5]
    [t s.i]
    [f
      (lambda ([p : S]) : i64
        (begin
          (set! p.i.a k)
          k))]
    [_q (f s)]
    t.a))

(define (case-37) : i64
  (let
    [s (mk)]
    [t s.i]
    [u (updated s)]
    (+ (* 10 t.a) u.i.a)))

(define (case-38) : i64
  (let
    [w (W (mk) 3)]
    [t w.s.i]
    [_q (write-s w.s)]
    t.a))

(define (case-39) : i64
  (let
    [s : (Tuple In (Box i64)) (tuple (In 1 2 3) (box 4))]
    [t (tuple-ref s 0)]
    [_q (write-pair s)]
    t.a))

(define (case-40) : i64
  (let
    [s (array (mk) (mk))]
    [t (array-ref s 0).i]
    [_q (write-array s)]
    t.a))

(define (case-41) : i64
  (let
    [s (mk)]
    (first-of
      s.i
      (let
        [o s]
        (set! o.i.a 5)
        3))))

(define (case-43) : i64
  (let
    [s (mk)]
    (first-of
      s.i
      (let
        [b s]
        [o b]
        (set! o.i.a 5)
        3))))

(define (case-44) : i64
  (let
    [s (mk)]
    (first-of s.i (write-s s))))

(define (case-45) : i64
  (let
    [s (mk)]
    [p
      (P
        s.i
        (let
          [o s]
          (set! o.i.a 5)
          3))]
    p.i.a))

(define (case-46) : i64
  (let
    [s (mk)]
    (if (=
      s.i
      (let
        [o s]
        (set! o.i.a 5)
        (In 1 2 3)))
      1
      0)))

(define (case-47) : i64
  (let
    [s (mk)]
    (if (= s.i (in-after s))
      1
      0)))

;; An earlier copy inside another aggregate.
(define (case-48) : i64
  (let
    [s (mk)]
    [p (P s.i 3)]
    [e (X s.i)]
    [v (array s.i s.i)]
    [_q (write-s s)]
    (+
      p.i.a
      (+
        (array-ref v 1).a
        (match e
          [(X i) i.a]
          [(Y _ _ _) 9])))))

(define (calls) : unit
  (want 30 (case-30) 1)
  (want 31 (case-31) 1)
  (want 32 (case-32) 1)
  (want 33 (case-33) 15)
  (want 34 (both-of (mk)) 15)
  (want 35 (case-35) 1)
  (want 36 (case-36) 1)
  (want 37 (case-37) 15)
  (want 38 (case-38) 1)
  (want 39 (case-39) 1)
  (want 40 (case-40) 1)
  (want 41 (case-41) 13)
  (want 43 (case-43) 13)
  (want 44 (case-44) 15)
  (want 45 (case-45) 1)
  (want 46 (case-46) 1)
  (want 47 (case-47) 1)
  (want 49 (tail-or-not (mk) write-s true) 5)
  (want 60 (tail-or-not (mk) write-s false) 1)
  (want 61 (tail-direct (mk) 1000000 0) 15)
  (want 48 (case-48) 3))

;; An operand of a tail call returns early after moving the parameter that a later
;; operand forwards. That move happens in this frame, so it asks like any other.
(define (after [_n : i64] [s : S]) : i64
  s.i.a)

(define (early-operand [s : S]) : i64
  (after
    (if (> s.i.b 0)
      (return (first-of s.i (write-s s)))
      1)
    s))

(define (early-self [n : i64] [s : S]) : i64
  (let
    [t s.i]
    (early-self
      (if (> n 0)
        (return (first-of t (write-s s)))
        (+ n 1))
      s)))

(define (early-lambda [s : S]) : i64
  (let
    [t s.i]
    [k : i64 5]
    ((lambda ([n : i64] [_p : S]) : i64
        (+ n k))
      (if (> t.b 0)
        (return (first-of t (write-s s)))
        1)
      s)))

;; The early return is an operand of a tail call inside another one's operand.
(define (early-nested [s : S]) : i64
  (let
    [t s.i]
    (after
      (if (> t.b 0)
        (return
          (after
            (if (> t.c 0)
              (return (first-of t (write-s s)))
              1)
            s))
        1)
      s)))

;; An operand has a tail call of its own that forwards the same parameter, and a
;; later operand still moves it in this frame.
(define (after-two [n : i64] [_m : i64] [s : S]) : i64
  (+ n s.i.a))

(define (early-own-tail [s : S] [pick : i64]) : i64
  (let
    [t s.i]
    (after-two
      (if (= pick 1)
        (return (write-s s))
        1)
      (if (= pick 2)
        (return (first-of t (write-s s)))
        1)
      s)))

(define (early-returns) : unit
  (want 62 (early-operand (mk)) 15)
  (want 63 (early-self 0 (mk)) 15)
  (want 64 (early-lambda (mk)) 15)
  (want 65 (early-nested (mk)) 15)
  (want 66 (early-own-tail (mk) 1) 5)
  (want 67 (early-own-tail (mk) 2) 15)
  (want 68 (early-own-tail (mk) 3) 2))

;; The copy or the owner is a pattern binding.
(define (case-50) : i64
  (let
    [e (Pair (In 1 2 3) (mk))]
    (match e
      [(Pair i s)
        (let
          [t s.i]
          (write-s s)
          (+ (* 10 i.a) t.a))]
      [_ 0])))

(define (case-51) : i64
  (let
    [e (Only (mk))]
    (match e
      [(Only s)
        (let
          [t s.i]
          [o s]
          (set! o.i.a 5)
          t.a)]
      [_ 0])))

(define (case-52) : i64
  (let
    [w (W (mk) 3)]
    [t w.s.i]
    (match w
      [(W s _)
        (begin
          (write-s s)
          t.a)])))

(define (case-53) : i64
  (let
    [s (T (X (In 1 2 3)) (box 4))]
    (match s.f
      [(X v)
        (let
          [o s]
          (set! o.f (Y 9 9 9))
          v.a)]
      [(Y n _ _) n])))

(define (case-54) : i64
  (let
    [s (T (X (In 1 2 3)) (box 4))]
    [t s.f]
    [_z (write-t s)]
    (match t
      [(X v) v.a]
      [(Y n _ _) n])))

(define (patterns) : unit
  (want 50 (case-50) 11)
  (want 51 (case-51) 1)
  (want 52 (case-52) 1)
  (want 53 (case-53) 1)
  (want 54 (case-54) 1))

(define (main) : i64
  (bindings)
  (resources)
  (paths)
  (calls)
  (early-returns)
  (patterns)
  (if (= failed 0)
    42
    failed))