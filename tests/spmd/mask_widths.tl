;; Conditions on `i64` lanes in the `foreach` of a body with narrower elements,
;; against the scalar loop. The masks are all true, all false, alternating, and
;; true or false in a single lane; the lengths cover no iteration, a tail alone,
;; and whole gangs with every tail.
(import stdlib.io)
(import stdlib.iterator)

(define failures : i64
  0)
(define checks : i64
  0)
(define room : i64
  132)

;; Masks 0 to 2 are false, true and alternating; mask 3 + 2 * l is true in lane
;; `l` alone, and the next one false there alone. A true lane has 4 or 8, a false
;; one 0.
(define (key [mask : i64] [i : i64]) : i64
  (let
    [lane : i64 (/ (- mask 3) 2)]
    [on? : bool
      (cond
        [(= mask 0) false]
        [(= mask 1) true]
        [(= mask 2) (= (% i 2) 0)]
        [(= (% mask 2) 1) (= (% i 64) lane)]
        [else (!= (% i 64) lane)])]
    (cond [(not on?) 0] [(= (% i 3) 0) 8] [else 4])))

;; One body per element type: a compare, one below another of the body's own
;; width, one below another in `i64`, and a mix with the index. The second and the
;; third read `near`, which ends inside a gang, in lanes that their conditions
;; leave.
(defmacro (shape [run : Expr] [check : Expr] [ty : Expr]) : Decls
  `(begin
    (define (,run
      [wide : bool]
      [form : i64]
      [ks : (& ks (Slice i64))]
      [near : (& near (Slice i64))]
      [short : i64]
      [xs : (& xs (Slice ,ty))]
      [out : (&mut out (Slice ,ty))]
      [n : i64]) : unit
      (cond
        [(and wide (= form 0))
          (foreach
            ([i : i64 0 n])
            (when
              (> (array-ref ks i) 3)
              (set! (array-ref out i) (+ (array-ref xs i) (cast 1 : ,ty)))))]
        [(= form 0)
          (for [i (iterator.range 0 n)]
            (when
              (> (array-ref ks i) 3)
              (set! (array-ref out i) (+ (array-ref xs i) (cast 1 : ,ty)))))]
        [(and wide (= form 1))
          (foreach
            ([i : i64 0 n])
            (when
              (> (array-ref xs i) (cast 9 : ,ty))
              (if (= (array-ref near i) 8)
                (set! (array-ref out i) (array-ref xs i))
                (set! (array-ref out i) (cast 7 : ,ty)))))]
        [(= form 1)
          (for [i (iterator.range 0 n)]
            (when
              (> (array-ref xs i) (cast 9 : ,ty))
              (if (= (array-ref near i) 8)
                (set! (array-ref out i) (array-ref xs i))
                (set! (array-ref out i) (cast 7 : ,ty)))))]
        [(and wide (= form 2))
          (foreach
            ([i : i64 0 n])
            (when
              (and
                (and (< i short) (> (array-ref ks i) 0))
                (or (= (array-ref near i) 4) (> i 40)))
              (set! (array-ref out i) (array-ref xs i))))]
        [(= form 2)
          (for [i (iterator.range 0 n)]
            (when
              (and
                (and (< i short) (> (array-ref ks i) 0))
                (or (= (array-ref near i) 4) (> i 40)))
              (set! (array-ref out i) (array-ref xs i))))]
        [wide
          (foreach
            ([i : i64 0 n])
            (if (or (< i 5) (not (< (array-ref ks i) 4)))
              (set! (array-ref out i) (array-ref xs i))
              (set! (array-ref out i) (cast 3 : ,ty))))]
        [else
          (for [i (iterator.range 0 n)]
            (if (or (< i 5) (not (< (array-ref ks i) 4)))
              (set! (array-ref out i) (array-ref xs i))
              (set! (array-ref out i) (cast 3 : ,ty))))]))
    (define (,check [ks : (& ks (Slice i64))] [form : i64] [n : i64]) : unit
      (let
        [short : i64 (- n (% n 7))]
        [xs : (Array ,ty 132) (make-array ,ty 132)]
        [got : (Array ,ty 132) (make-array ,ty 132)]
        [want : (Array ,ty 132) (make-array ,ty 132)]
        (for [i (iterator.range 0 room)]
          (set!
            (array-ref xs i)
            (if (or (>= i short) (= (array-ref ks i) 0))
              (cast 5 : ,ty)
              (cast (+ 10 (% i 90)) : ,ty))))
        (,run true form ks (slice-view ks 0 short) short (& xs) (&mut got) n)
        (,run false form ks (slice-view ks 0 short) short (& xs) (&mut want) n)
        (+= checks 1)
        (for [i (iterator.range 0 room)]
          (when
            (!= (array-ref got i) (array-ref want i))
            (+= failures 1)
            (break)))))))

(shape run-i32 check-i32 i32)

(shape run-f32 check-f32 f32)

(shape run-i16 check-i16 i16)

(shape run-u8 check-u8 u8)

(define (main) : i64
  (let
    [ks : (Array i64 132) (make-array i64 132)]
    (for [mask (iterator.range 0 131)]
      (for [i (iterator.range 0 room)]
        (set! (array-ref ks i) (key mask i)))
      (for [form (iterator.range 0 4)]
        ;; Every length for the first masks, and those around a gang for the rest.
        (for [n (iterator.range 0 room)]
          (when
            (or (< mask 3) (= n 64) (= n 65) (and (= (% (+ n 1) 4) 0) (< n 36)))
            (check-i32 (& ks) form n)
            (check-f32 (& ks) form n)
            (check-i16 (& ks) form n)
            (check-u8 (& ks) form n)))))
    (io.println "{} checks, {} failures" checks failures)
    (if (= failures 0)
      0
      1)))