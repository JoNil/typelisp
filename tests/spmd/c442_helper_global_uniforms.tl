;; Globals that change between calls, passed as uniform arguments to the helpers: each
;; call has to take the value the global holds then.
;;
;; Calls of out-of-line foreach helpers: in tail position of another helper, as
;; arguments of each other, and with uniforms passed on the stack beside varying
;; ones. `s` and the array live across all of them. `want` computes the same
;; value from closed forms of the helpers.
(define (leaf [x : i64] [k : i64]) : i64
  (+ (+ (+ (+ (+ (+ (+ x k) 1) 2) 3) 4) 5) (* x 2)))

(define (tail [x : i64] [k : i64]) : i64
  (if (= (bit-and k 3) 1)
    (leaf x 1)
    (leaf (+ x (leaf k x)) k)))

(define (nine
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [f : i64]
  [g : i64]
  [h : i64]
  [v : i64]) : i64
  (+
    a
    (+
      (* b 2)
      (+
        (* c 3)
        (+ (* d 5) (+ (* e 7) (+ (* f 11) (+ (* g 13) (+ (* h 17) (* v 19))))))))))

(define gs : i64
  0)
(define gn : i64
  29)

(define (step [v : i64])
  (:cold) : unit
  (set! gs v))

(define (fill [out : (&mut out (__tl_dyn-array i64))] [_n : i64]) : unit
  (foreach
    ([i : i64 0 gn])
    (set!
      (array-ref out i)
      (nine
        gs
        2
        (leaf i gs)
        4
        (tail i gs)
        6
        7
        gs
        (nine 1 i 3 (leaf i 4) 5 gs 7 8 (tail gs i))))))

(define (leaf-of [x : i64] [k : i64]) : i64
  (+ (+ (* x 3) k) 15))

(define (tail-of [x : i64] [k : i64]) : i64
  (if (= (bit-and k 3) 1)
    (+ (* x 3) 16)
    (leaf-of (+ x (leaf-of k x)) k)))

(define (nine-of [a : i64] [c : i64] [d : i64] [e : i64] [h : i64] [v : i64]) : i64
  (+ a (+ (* c 3) (+ (* d 5) (+ (* e 7) (+ (* h 17) (* v 19)))))))

;; The terms `nine-of` leaves out stand beside each call.
(define (want [i : i64] [s : i64]) : i64
  (+
    (+ 4 (+ 66 91))
    (nine-of
      s
      (leaf-of i s)
      4
      (tail-of i s)
      s
      (+
        (+ (* i 2) (+ (* s 11) 91))
        (nine-of 1 3 (leaf-of i 4) 5 8 (tail-of s i))))))

(define (check [out : (& (__tl_dyn-array i64))] [s : i64]) : i64
  (let
    [k : i64 0]
    (while (< k 29)
      (when (!= (array-ref out k) (want k s)) (return (+ 50 k)))
      (+= k 1))
    0))

(define (main) : i64
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 29)]
    [t : i64 0]
    [r : i64 0]
    (while (< t 4)
      (step (+ 5 (* t 3)))
      (let
        [x gs]
        [y x]
        (fill (&mut out) 29)
        (step (+ y 100))
        (when (= r 0) (set! r (check (& out) x))))
      (fill (&mut out) 29)
      (when (= r 0) (set! r (check (& out) gs)))
      (+= t 1))
    (if (= r 0)
      42
      r)))