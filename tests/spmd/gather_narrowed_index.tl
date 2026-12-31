;; A gather whose `i64` index goes through 32 bits, against the scalar loop: each
;; lane reads at the low half of its key, whatever the high half is. The lengths
;; cover no iteration, a tail alone, and whole gangs with every tail.
(import stdlib.io)
(import stdlib.iterator)

(define failures : i64
  0)
(define checks : i64
  0)

(defmacro (shape
  [run : Expr]
  [check : Expr]
  [ty : Expr]
  [wide : Expr]
  [narrow : Expr]) : Decls
  `(begin
    (define (,run
      [simd : bool]
      [ks : (& ks (Slice ,wide))]
      [xs : (& xs (Slice ,ty))]
      [out : (&mut out (Slice ,ty))]
      [n : i64]) : unit
      (if simd
        (foreach
          ([i : i64 0 n])
          (set!
            (array-ref out i)
            (array-ref xs (cast (cast (array-ref ks i) : ,narrow) : i64))))
        (for [i (iterator.range 0 n)]
          (set!
            (array-ref out i)
            (array-ref xs (cast (cast (array-ref ks i) : ,narrow) : i64))))))
    (define (,check) : unit
      (let
        [ks : (Array ,wide 50) (make-array ,wide 50)]
        [xs : (Array ,ty 50) (make-array ,ty 50)]
        (for [i (iterator.range 0 50)]
          (set!
            (array-ref ks i)
            (cast (+ (% (* i 37) 50) (* (- i 20) 4294967296)) : ,wide))
          (set! (array-ref xs i) (cast (+ i 1) : ,ty)))
        (for [n (iterator.range 0 51)]
          (let
            [got : (Array ,ty 50) (make-array ,ty 50)]
            [want : (Array ,ty 50) (make-array ,ty 50)]
            (,run true (& ks) (& xs) (&mut got) n)
            (,run false (& ks) (& xs) (&mut want) n)
            (for [i (iterator.range 0 50)]
              (+= checks 1)
              (when (!= (array-ref got i) (array-ref want i)) (+= failures 1)))))))))

(shape run-i32 check-i32 i32 i64 i32)

(shape run-f32 check-f32 f32 u64 u32)

(define (main) : i64
  (check-i32)
  (check-f32)
  (io.println "{} checks, {} failures" checks failures)
  (if (= failures 0)
    0
    1))