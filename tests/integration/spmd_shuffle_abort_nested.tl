; #7497: a shuffle's selector abort fires three calls below main. The fatal
; backtrace must name every caller: a frame-pointer walk (Linux) and the unwind
; tables (Windows) both recover the caller chain.
; Every element is 99, a selector that is invalid for every gang width, scalar included.
(import stdlib.vector)
(import (vector.vector i64) as i64v)
(import spmd_vec_support as spmdv)
(import (spmdv.zeroed i64 99) as i64n)

(define (permute-kernel
  [xs : (& xs i64v.Vec)]
  [out : (&mut out i64v.Vec)]
  [n : i64]) : unit
  (let
    [xs-slots (i64v.slots xs)]
    [out-slots (i64v.slots-mut out)]
    (foreach
      ([i : i64 0 n])
      (set!
        (array-ref out-slots i)
        (spmd-shuffle (array-ref xs-slots i) (array-ref xs-slots i))))))

(define (middle [xs : (& xs i64v.Vec)] [out : (&mut out i64v.Vec)] [n : i64]) : i64
  (permute-kernel xs out n)
  n)

(define (outer [n : i64]) : i64
  (let
    [xs : i64v.Vec (i64n.make n)]
    [out : i64v.Vec (i64n.make n)]
    (+ (middle (& xs) (&mut out) n) 1)))

(define (main) : i64
  (- (outer 16) 1))