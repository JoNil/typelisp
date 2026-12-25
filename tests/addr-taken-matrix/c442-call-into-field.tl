;; A call that returns a struct by value may build it in the field it is copied
;; to. Between the call and the copy stands the storage of the next call's result,
;; which is another object. The copy has to stay when the call can read the field,
;; and what a round of a loop builds must not show the round before.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(defstruct Tri
  (a i64)
  (b i64)
  (c i64))

(defstruct Two
  (left Tri)
  (right Tri)
  (tail i64))

(define (tri [n : i64])
  (:cold) : Tri
  (Tri n (+ n 1) (+ n 2)))

;; Both results go straight to their fields.
(define (two [n : i64]) : Two
  (Two (tri n) (tri (* n 2)) n))

(define (sum-of [w : (& w Two)])
  (:cold) : i64
  (+
    (+ (* w.left.a 100000) (+ (* w.left.b 10000) (* w.left.c 1000)))
    (+ (+ (* w.right.a 100) (* w.right.b 10)) (+ w.right.c w.tail))))

;; Reads the field its result is assigned to.
(define (turned [w : (& w Two)])
  (:cold) : Tri
  (Tri w.left.c (+ w.left.a 1) (+ w.left.a w.right.b)))

;; The same storage starts again in every round, and `kept` outlives it.
(define (rounds [n : i64]) : i64
  (let
    [kept : Two (two 0)]
    [sum : i64 0]
    [i : i64 0]
    (while (< i n)
      (let
        [next : Two (Two (tri (+ i kept.right.a)) (tri (- i kept.left.c)) i)]
        (set! kept next))
      (set! sum (+ (* sum 3) (sum-of (& kept))))
      (set! i (+ i 1)))
    sum))

;; The destination's address is known to the call.
(define (escaped [n : i64]) : i64
  (let
    [w : Two (two n)]
    (set! w.left (turned (& w)))
    (set! w.right (turned (& w)))
    (sum-of (& w))))

;; The destination's storage starts after the call.
(define (late [n : i64]) : i64
  (let
    [first : Tri (tri n)]
    [w : Two (Two first (tri (+ n 4)) n)]
    (sum-of (& w))))

(define (main) : i64
  (let
    [w : Two (two 3)]
    (cond
      [(!= (sum-of (& w)) 345681) 1]
      [(!= (late 2) 234680) 2]
      [(!= (escaped 1) 324447) 3]
      [(!= (rounds 5) 1211308) 4]
      [else 42])))