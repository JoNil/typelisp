(import stdlib.iterator)

;; Byte arrays of 9, 11, 24 and 40 bytes passed by value between words that
;; must not change: each copy is exactly as long as its type, the callee's
;; writes stay in its own copy, and a call inside passes the copies on in
;; another order. Exits 42.
(define seen : i64
  0)

(define (touch [x : i64])
  (:cold) : i64
  (set! seen (+ seen x))
  x)

(defmacro (define-sum [name : Expr] [n : Expr]) : Decls
  `(define (,name [xs : (& (Array u8 ,n))])
    (:cold) : i64
    (let
      [h : i64 0]
      (for [i (iterator.range 0 ,n)]
        (set! h (bit-and (+ (* h 31) (cast (array-ref xs i) : i64)) 0xffffffff)))
      h)))

(define-sum sum-9 9)

(define-sum sum-11 11)

(define-sum sum-24 24)

(define-sum sum-40 40)

(define (inner
  [p : i64]
  [a : (Array u8 11)]
  [q : i64]
  [b : (Array u8 9)]
  [r : i64]
  [c : (Array u8 40)]
  [d : (Array u8 24)]
  [s : i64])
  (:cold) : i64
  (let
    [t : i64 (touch 1)]
    (set! (array-ref a 10) (cast 1 : u8))
    (set! (array-ref b 8) (cast 2 : u8))
    (set! (array-ref c 39) (cast 3 : u8))
    (set! (array-ref d 23) (cast 4 : u8))
    (+
      (+ (sum-11 (& a)) (* 3 (sum-9 (& b))))
      (+
        (+ (* 5 (sum-40 (& c))) (* 7 (sum-24 (& d))))
        (+ (+ p (* 11 q)) (+ (* 13 r) (+ (* 17 s) t)))))))

(define (outer
  [f
    : (->
      i64
      (Array u8 11)
      i64
      (Array u8 9)
      i64
      (Array u8 40)
      (Array u8 24)
      i64
      i64)]
  [a : (Array u8 9)]
  [p : i64]
  [b : (Array u8 11)]
  [c : (Array u8 24)]
  [q : i64]
  [d : (Array u8 40)]
  [r : i64]
  [s : i64])
  (:cold) : i64
  (let
    [x : i64 (f p b q a r d c s)]
    (+
      x
      (+
        (+ (sum-9 (& a)) (sum-11 (& b)))
        (+ (+ (sum-24 (& c)) (sum-40 (& d))) (+ (+ p q) (+ r s)))))))

(define (main) : i64
  (for [k (iterator.range 0 8)]
    (let
      [a : (Array u8 9) (make-array u8 9)]
      [b : (Array u8 11) (make-array u8 11)]
      [c : (Array u8 24) (make-array u8 24)]
      [d : (Array u8 40) (make-array u8 40)]
      (for [i (iterator.range 0 40)]
        (let
          [v : u8 (cast (bit-and (+ (* i 7) (* k 29)) 255) : u8)]
          (when (< i 9) (set! (array-ref a i) v))
          (when (< i 11) (set! (array-ref b i) (bit-xor v (cast 85 : u8))))
          (when (< i 24) (set! (array-ref c i) (bit-xor v (cast 170 : u8))))
          (set! (array-ref d i) (bit-xor v (cast 255 : u8)))))
      (let
        [plain : i64
          (+ (+ (sum-9 (& a)) (sum-11 (& b))) (+ (sum-24 (& c)) (sum-40 (& d))))]
        [got : i64 (outer inner a (+ k 1) b c (+ k 2) d (+ k 3) (+ k 4))]
        (unless
          (=
            plain
            (+
              (+ (sum-9 (& a)) (sum-11 (& b)))
              (+ (sum-24 (& c)) (sum-40 (& d)))))
          (return 1))
        (set! (array-ref b 10) (cast 1 : u8))
        (set! (array-ref a 8) (cast 2 : u8))
        (set! (array-ref d 39) (cast 3 : u8))
        (set! (array-ref c 23) (cast 4 : u8))
        (unless
          (=
            got
            (+
              (+ plain (+ (* 4 k) 10))
              (+
                (+ (sum-11 (& b)) (* 3 (sum-9 (& a))))
                (+
                  (+ (* 5 (sum-40 (& d))) (* 7 (sum-24 (& c))))
                  (+
                    (+ (+ k 1) (* 11 (+ k 2)))
                    (+ (* 13 (+ k 3)) (+ (* 17 (+ k 4)) 1)))))))
          (return 2)))))
  (if (= seen 8)
    42
    3))