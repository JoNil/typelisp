;; Two facts the peephole needs at a call (#11769, #11774). An argument that is
;; only forwarded stays in its incoming register, which the function's text
;; never names, so a zero-store run must not borrow that register. A callee may
;; write a local whose address was taken, so a register loaded from the local
;; before the call no longer mirrors it afterwards.
(define (take-linux
  [_i0 : i64]
  [_i1 : i64]
  [_i2 : i64]
  [_i3 : i64]
  [_i4 : i64]
  [_i5 : i64]
  [a : f64]
  [b : f64]
  [c : f64]
  [d : f64]
  [e : f64]
  [y : i64]
  [z : i64])
  (:cold) : i64
  (+ (cast (+ (+ a (* b 10.0)) (* e (+ c d))) : i64) (+ y z)))

;; Six integer arguments fill the System V bank, so the two zeros go on the
;; stack while %xmm0..%xmm4 hold the forwarded floats.
(define (forward-linux
  [f : (-> i64 i64 i64 i64 i64 i64 f64 f64 f64 f64 f64 i64 i64 i64)]
  [a : f64]
  [b : f64]
  [c : f64]
  [d : f64]
  [e : f64])
  (:cold) : i64
  (+ 1 (f 1 2 3 4 5 6 a b c d e 0 0)))

(define (take-win64
  [a : f64]
  [b : f64]
  [c : f64]
  [d : f64]
  [x : i64]
  [y : i64]
  [z : i64])
  (:cold) : i64
  (+ (cast (+ (+ a (* b 10.0)) (* d c)) : i64) (+ x (+ y z))))

;; Win64 argument positions are shared by both banks and the closure
;; environment takes the first, so `_i` keeps the floats in %xmm1..%xmm4.
(define (forward-win64
  [_i : i64]
  [a : f64]
  [b : f64]
  [c : f64]
  [d : f64]
  [f : (-> f64 f64 f64 f64 i64 i64 i64 i64)])
  (:cold) : i64
  (+ 1 (f a b c d 0 0 0)))

(define (write-through [a : i64])
  (:cold) : i64
  (let
    [v : i64 a]
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of v))]
    [f : (-> i64 i64)
      (lambda ([x : i64]) : i64
        (unsafe
          (ptr-write! p x))
        x)]
    [before : i64 v]
    [_r : i64 (f 7)]
    (+ before (* v (+ v 1)))))

;; The same write once per iteration.
(define (write-through-loop [a : i64] [n : i64])
  (:cold) : i64
  (let
    [v : i64 a]
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of v))]
    [f : (-> i64 i64)
      (lambda ([x : i64]) : i64
        (unsafe
          (ptr-write! p (+ x 1)))
        x)]
    [sum : i64 0]
    [i : i64 0]
    (while (< i n)
      (let
        [before : i64 v]
        [_r : i64 (f (* before 2))]
        (set! sum (+ (* sum 3) (+ before (* v (+ v 1))))))
      (set! i (+ i 1)))
    sum))

(define (main) : i64
  (cond
    [(!= (forward-linux take-linux 1.0 2.0 3.0 4.0 5.0) 57) 1]
    [(!= (forward-win64 9 1.0 2.0 3.0 4.0 take-win64) 34) 2]
    [(!= (write-through 3) 59) 3]
    [(!= (write-through-loop 3 3) 2279) 4]
    [else 42]))