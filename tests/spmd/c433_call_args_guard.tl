;; With `--cfg call` a loop has a `while`, so that it calls its helper. Without it the loop
;; takes in the helper's code.
;; The varying index that guards a store is an argument beside eight uniform
;; floats. A lost index made the store run past the end of `out` (#12513).
(define (store
  [out : (&mut (Slice f64))]
  [len : i64]
  [a : f64]
  [b : f64]
  [c : f64]
  [d : f64]
  [e : f64]
  [f : f64]
  [g : f64]
  [h : f64]
  [i : i64]
  [v : f64]) : unit
  (if (< i len)
    (set! (array-ref out i) (+ v (+ a (+ b (+ c (+ d (+ e (+ f (+ g h)))))))))
    unit))

(define (forward
  [out : (&mut (Slice f64))]
  [len : i64]
  [a : f64]
  [b : f64]
  [c : f64]
  [d : f64]
  [e : f64]
  [f : f64]
  [g : f64]
  [h : f64]
  [i : i64]
  [v : f64]) : unit
  (store out len h g f e d c b a i v))

(define (run
  [out : (&mut (Slice f64))]
  [len : i64]
  [x : (& (Slice f64))]
  [a : f64]
  [n : i64]) : unit
  (let
    [b : f64 (* a (cast 2 : f64))]
    [c : f64 (* a (cast 3 : f64))]
    [d : f64 (* a (cast 4 : f64))]
    [e : f64 (* a (cast 5 : f64))]
    [f : f64 (* a (cast 6 : f64))]
    [g : f64 (* a (cast 7 : f64))]
    [h : f64 (* a (cast 8 : f64))]
    (foreach
      ([i : i64 0 n])
      (let
        [_
          (cfg
            call
            (begin
              (while (< (program-index) 0)
                unit)
              (program-index))
            0)]
        (forward out len a b c d e f g h i (array-ref x i))))))

(define (main) : i64
  (let
    [before (make-array f64 64)]
    [out (make-array f64 11)]
    [after (make-array f64 64)]
    [x (make-array f64 64)]
    [k : i64 0]
    (while (< k 64)
      (set! (array-ref x k) (cast (* 100 k) : f64))
      (set! k (+ k 1)))
    (run (&mut out) 11 (& x) (cast 1 : f64) 32)
    (set! k 0)
    (while (< k 64)
      (when (!= (cast (array-ref before k) : i64) 0) (return 100))
      (when (!= (cast (array-ref after k) : i64) 0) (return 101))
      (set! k (+ k 1)))
    (set! k 0)
    (while (< k 11)
      (when
        (!= (cast (array-ref out k) : i64) (+ 36 (* 100 k)))
        (return (+ k 1)))
      (set! k (+ k 1)))
    42))