;; A global f32 or f64 passed to a TypeLisp function, called directly, in tail
;; position or through a function value. Its type decides which argument
;; registers the other arguments take (#11767).
(import stdlib.io)

(define global-f64 : f64
  9.0)
(define global-f32 : f32
  (cast 8.0 : f32))

(define (note [k : i64])
  (:cold) : i64
  (io.print "{}\n" k)
  k)

(define (fold [a : i64] [b : i64] [c : f64] [d : f32] [e : i64])
  (:cold) : i64
  (note
    (+
      (* 1000 (+ (* 10 a) b))
      (+ (* 10 (+ (* 10 (cast c : i64)) (cast d : i64))) e))))

(define (swap [a : i64] [b : i64] [e : i64])
  (:cold) : i64
  (+ 1 (fold b e global-f64 global-f32 a)))

(define (swap-tail [a : i64] [b : i64] [e : i64])
  (:cold) : i64
  (fold b e global-f64 global-f32 a))

;; The closure environment takes the first argument register.
(define (swap-closure
  [a : i64]
  [b : i64]
  [e : i64]
  [k : (-> i64 i64 f64 f32 i64 i64)])
  (:cold) : i64
  (+ 1 (k e b global-f64 global-f32 a)))

(define (main) : i64
  (cond
    [(!= (swap 1 2 3) 23982) 1]
    [(!= (swap-tail 1 2 3) 23981) 2]
    [(!= (swap-closure 1 2 3 fold) 32982) 3]
    [else 0]))