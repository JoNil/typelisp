;; Elements at an index that each lane computes, against the scalar loop: for every
;; element width with an index of every width, whole gangs and all tails. An index that
;; no lane may read is out of range: all from N on, or all when a branch is not taken.
(import stdlib.io)
(import stdlib.iterator)

(define failures : i64
  0)
(define checks : i64
  0)
(define room : i64
  132)

;; Form 0 reads two tables of different lengths by one index, 1 reads in a branch,
;; 2 computes the index, 3 stores before it reads, 4 reads on both sides of a branch,
;; 5 narrows the index of the loop, and 6 does so in the lanes that a condition of each
;; lane picks. TAKEN is the condition of the branches.
(defmacro (shape
  [run : Expr]
  [check : Expr]
  [ty : Expr]
  [name : Expr]
  [key : Expr]
  [far : Expr]) : Decls
  `(begin
    (define (,run
      [wide : bool]
      [form : i64]
      [taken : bool]
      [tbl : (& tbl (Slice ,ty))]
      [big : (& big (Slice ,ty))]
      [ks : (& ks (Slice ,key))]
      [on : (& on (Slice ,ty))]
      [out : (&mut out (Slice ,ty))]
      [n : i64])
      (:cold) : unit
      (cond
        [(and wide (= form 0))
          (foreach
            ([i : i64 0 n])
            (set!
              (array-ref out i)
              (+
                (array-ref
                  tbl
                  (cast (bit-and (array-ref ks i) (cast 15 : ,key)) : i64))
                (array-ref
                  big
                  (cast (bit-and (array-ref ks i) (cast 15 : ,key)) : i64)))))]
        [(= form 0)
          (for [i (iterator.range 0 n)]
            (set!
              (array-ref out i)
              (+
                (array-ref
                  tbl
                  (cast (bit-and (array-ref ks i) (cast 15 : ,key)) : i64))
                (array-ref
                  big
                  (cast (bit-and (array-ref ks i) (cast 15 : ,key)) : i64)))))]
        [(and wide (= form 1))
          (foreach
            ([i : i64 0 n])
            (when
              taken
              (set!
                (array-ref out i)
                (array-ref tbl (cast (array-ref ks i) : i64)))))]
        [(= form 1)
          (for [i (iterator.range 0 n)]
            (when
              taken
              (set!
                (array-ref out i)
                (array-ref tbl (cast (array-ref ks i) : i64)))))]
        [(and wide (= form 2))
          (foreach
            ([i : i64 0 n])
            (set!
              (array-ref out i)
              (array-ref
                big
                (bit-and (+ (* i 7) (shr (cast (array-ref ks i) : i64) 1)) 31))))]
        [(= form 2)
          (for [i (iterator.range 0 n)]
            (set!
              (array-ref out i)
              (array-ref
                big
                (bit-and (+ (* i 7) (shr (cast (array-ref ks i) : i64) 1)) 31))))]
        [(and wide (= form 3))
          (foreach
            ([i : i64 0 n])
            (begin
              (set! (array-ref out i) (array-ref on i))
              (when
                taken
                (set!
                  (array-ref out i)
                  (+
                    (array-ref out i)
                    (array-ref tbl (cast (array-ref ks i) : i64)))))))]
        [(= form 3)
          (for [i (iterator.range 0 n)]
            (set! (array-ref out i) (array-ref on i))
            (when
              taken
              (set!
                (array-ref out i)
                (+
                  (array-ref out i)
                  (array-ref tbl (cast (array-ref ks i) : i64))))))]
        [(and wide (= form 4))
          (foreach
            ([i : i64 0 n])
            (set!
              (array-ref out i)
              (if taken
                (array-ref tbl (cast (array-ref ks i) : i64))
                (array-ref big (- 31 (bit-and i 31))))))]
        [(= form 4)
          (for [i (iterator.range 0 n)]
            (set!
              (array-ref out i)
              (if taken
                (array-ref tbl (cast (array-ref ks i) : i64))
                (array-ref big (- 31 (bit-and i 31))))))]
        [(and wide (= form 5))
          (foreach
            ([i : i64 0 n])
            (set!
              (array-ref out i)
              (array-ref big (bit-and (cast (cast (+ i 3) : ,key) : i64) 31))))]
        [(= form 5)
          (for [i (iterator.range 0 n)]
            (set!
              (array-ref out i)
              (array-ref big (bit-and (cast (cast (+ i 3) : ,key) : i64) 31))))]
        [wide
          (foreach
            ([i : i64 0 n])
            (when
              (> (array-ref on i) (cast 0 : ,ty))
              (set!
                (array-ref out i)
                (array-ref tbl (cast (cast i : ,key) : i64)))))]
        [else
          (for [i (iterator.range 0 n)]
            (when
              (> (array-ref on i) (cast 0 : ,ty))
              (set!
                (array-ref out i)
                (array-ref tbl (cast (cast i : ,key) : i64)))))]))
    (define (,check) : unit
      (let
        [tbl : (Array ,ty 16) (make-array ,ty 16)]
        [big : (Array ,ty 32) (make-array ,ty 32)]
        [ks : (Array ,key 132) (make-array ,key 132)]
        [on : (Array ,ty 132) (make-array ,ty 132)]
        (for [i (iterator.range 0 32)]
          (set! (array-ref big i) (cast (+ i 40) : ,ty))
          (when (< i 16) (set! (array-ref tbl i) (cast (+ i 1) : ,ty))))
        (for [i (iterator.range 0 room)]
          (set!
            (array-ref on i)
            (cast
              (if (< (% i 256) 16)
                (% i 3)
                0)
              : ,ty)))
        (for [form (iterator.range 0 7)]
          (for [n (iterator.range 0 room)]
            (let
              [got : (Array ,ty 132) (make-array ,ty 132)]
              [want : (Array ,ty 132) (make-array ,ty 132)]
              [taken : bool (!= (% n 3) 1)]
              (for [i (iterator.range 0 room)]
                (set!
                  (array-ref ks i)
                  (if (and taken (< i n))
                    (cast (% (* i 5) 16) : ,key)
                    (cast ,far : ,key))))
              (,run true form taken (& tbl) (& big) (& ks) (& on) (&mut got) n)
              (,run
                false
                form
                taken
                (& tbl)
                (& big)
                (& ks)
                (& on)
                (&mut want)
                n)
              (+= checks 1)
              (for [i (iterator.range 0 room)]
                (when
                  (!= (array-ref got i) (array-ref want i))
                  (+= failures 1)
                  (io.println "{} form {} of {} at {}" ,name form n i)
                  (break))))))))))

(shape run-i32-i64 check-i32-i64 i32 "i32 by i64" i64 -1)

(shape run-i32-i32 check-i32-i32 i32 "i32 by i32" i32 -1)

(shape run-i32-u32 check-i32-u32 i32 "i32 by u32" u32 4294967295)

(shape run-i32-i16 check-i32-i16 i32 "i32 by i16" i16 16)

(shape run-i32-u8 check-i32-u8 i32 "i32 by u8" u8 200)

(shape run-f32-i64 check-f32-i64 f32 "f32 by i64" i64 -1)

(shape run-f32-i32 check-f32-i32 f32 "f32 by i32" i32 -1)

(shape run-f32-u32 check-f32-u32 f32 "f32 by u32" u32 4294967295)

(shape run-f32-i16 check-f32-i16 f32 "f32 by i16" i16 16)

(shape run-f32-u8 check-f32-u8 f32 "f32 by u8" u8 200)

(shape run-i64-i64 check-i64-i64 i64 "i64 by i64" i64 -1)

(shape run-i64-i32 check-i64-i32 i64 "i64 by i32" i32 -1)

(shape run-i64-u32 check-i64-u32 i64 "i64 by u32" u32 4294967295)

(shape run-i64-i16 check-i64-i16 i64 "i64 by i16" i16 16)

(shape run-i64-u8 check-i64-u8 i64 "i64 by u8" u8 200)

(shape run-f64-i64 check-f64-i64 f64 "f64 by i64" i64 -1)

(shape run-f64-i32 check-f64-i32 f64 "f64 by i32" i32 -1)

(shape run-f64-u32 check-f64-u32 f64 "f64 by u32" u32 4294967295)

(shape run-f64-i16 check-f64-i16 f64 "f64 by i16" i16 16)

(shape run-f64-u8 check-f64-u8 f64 "f64 by u8" u8 200)

(shape run-i16-i64 check-i16-i64 i16 "i16 by i64" i64 -1)

(shape run-i16-i32 check-i16-i32 i16 "i16 by i32" i32 -1)

(shape run-i16-u32 check-i16-u32 i16 "i16 by u32" u32 4294967295)

(shape run-i16-i16 check-i16-i16 i16 "i16 by i16" i16 16)

(shape run-i16-u8 check-i16-u8 i16 "i16 by u8" u8 200)

(shape run-u8-i64 check-u8-i64 u8 "u8 by i64" i64 -1)

(shape run-u8-i32 check-u8-i32 u8 "u8 by i32" i32 -1)

(shape run-u8-u32 check-u8-u32 u8 "u8 by u32" u32 4294967295)

(shape run-u8-i16 check-u8-i16 u8 "u8 by i16" i16 16)

(shape run-u8-u8 check-u8-u8 u8 "u8 by u8" u8 200)

(define (main) : i64
  (begin
    (check-i32-i64)
    (check-i32-i32)
    (check-i32-u32)
    (check-i32-i16)
    (check-i32-u8)
    (check-f32-i64)
    (check-f32-i32)
    (check-f32-u32)
    (check-f32-i16)
    (check-f32-u8)
    (check-i64-i64)
    (check-i64-i32)
    (check-i64-u32)
    (check-i64-i16)
    (check-i64-u8)
    (check-f64-i64)
    (check-f64-i32)
    (check-f64-u32)
    (check-f64-i16)
    (check-f64-u8)
    (check-i16-i64)
    (check-i16-i32)
    (check-i16-u32)
    (check-i16-i16)
    (check-i16-u8)
    (check-u8-i64)
    (check-u8-i32)
    (check-u8-u32)
    (check-u8-i16)
    (check-u8-u8)
    (io.println "{} checks, {} failures" checks failures)
    (if (= failures 0)
      0
      1)))