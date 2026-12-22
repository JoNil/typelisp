;; #12587: a raw pointer cannot vary in a `foreach`, so its offset is either
;; uniform there or one lane's value inside `foreach-active`. Both extend a
;; narrow offset by its own signedness before scaling it. The exit code is 42.
(define (add-uniform
  [p : (Ptr i64)]
  [i : i8]
  [j : i8]
  [out : (&mut (__tl_dyn-array i64))]
  [n : i64])
  (:cold) : unit
  (foreach
    ([k : i64 0 n])
    (set!
      (array-ref out k)
      (+
        k
        (unsafe
          (ptr-read (ptr-offset p (- i j))))))))

(define (sum-signed [p : (Ptr i64)] [n : i64])
  (:cold) : i64
  (let
    [sum : i64 0]
    (foreach
      ([k : i64 0 n])
      (foreach-active
        [lane : i64]
        (set!
          sum
          (+
            sum
            (unsafe
              (ptr-read (ptr-offset p (cast (lane-value k) : i8))))))))
    sum))

(define (sum-unsigned [p : (Ptr i64)] [n : i64])
  (:cold) : i64
  (let
    [sum : i64 0]
    (foreach
      ([k : i64 0 n])
      (foreach-active
        [lane : i64]
        (set!
          sum
          (+
            sum
            (unsafe
              (ptr-read (ptr-offset p (cast (lane-value k) : u8))))))))
    sum))

(define (main) : i64
  (let
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 600)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 19)]
    [k : i64 0]
    (while (< k 600)
      (set! (array-ref xs k) (- k 200))
      (+= k 1))
    (let
      [p : (Ptr i64)
        (unsafe
          (ptr-cast (ptr-offset (__tl_array-data xs) 200) : (Ptr i64)))]
      (cond
        ;; Lanes 0 to 298 read 0 to 127, -128 to -1, then 0 to 42.
        [(!= (sum-signed p 299) 775) 1]
        ;; Lanes 0 to 298 read 0 to 255, then 0 to 42.
        [(!= (sum-unsigned p 299) 33543) 2]
        [else
          (add-uniform p 1 100 (&mut out) 19)
          (set! k 0)
          (while (< k 19)
            (when (!= (array-ref out k) (- k 99)) (return 3))
            (+= k 1))
          42]))))