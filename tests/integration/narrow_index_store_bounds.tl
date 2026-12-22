;; #12533: the check of `(set! (array-ref a i) v)` into a dynamic array read a
;; narrow index register without extending it, while the address used the
;; extended index. A negative index passed the check and wrote before the
;; buffer; a valid one trapped when its register held stale upper bits.
;; With no argument every index is valid (exit 42). Otherwise the argument picks
;; one out-of-range access, which must trap (exit 134).
(import stdlib.io)
(import stdlib.string)

(defstruct Pair
  (x i64)
  (y i64))

(defstruct Holder
  (narrow i8)
  (data (__tl_dyn-array i64)))

(define (set-i8 [a : (&mut (__tl_dyn-array i64))] [k : i64])
  (:cold) : unit
  (set! (array-ref a (cast k : i8)) 7))

(define (set-u8 [a : (&mut (__tl_dyn-array i64))] [k : i64])
  (:cold) : unit
  (set! (array-ref a (cast k : u8)) 7))

(define (set-i16 [a : (&mut (__tl_dyn-array i64))] [k : i64])
  (:cold) : unit
  (set! (array-ref a (cast k : i16)) 7))

(define (set-u16 [a : (&mut (__tl_dyn-array i64))] [k : i64])
  (:cold) : unit
  (set! (array-ref a (cast k : u16)) 7))

(define (set-i32 [a : (&mut (__tl_dyn-array i64))] [k : i64])
  (:cold) : unit
  (set! (array-ref a (cast k : i32)) 7))

(define (set-u32 [a : (&mut (__tl_dyn-array i64))] [k : i64])
  (:cold) : unit
  (set! (array-ref a (cast k : u32)) 7))

(define (set-param [a : (&mut (__tl_dyn-array i64))] [i : i8])
  (:cold) : unit
  (set! (array-ref a i) 7))

(define (set-sum [a : (&mut (__tl_dyn-array i64))] [i : i8] [j : i8])
  (:cold) : unit
  (set! (array-ref a (+ i j)) 7))

(define (set-field [h : (&mut Holder)])
  (:cold) : unit
  (set! (array-ref h.data h.narrow) 7))

(define (set-pair-field [a : (&mut (__tl_dyn-array Pair))] [k : i64])
  (:cold) : unit
  (set! (array-ref a (cast k : i8)).y 7))

(define (set-nested [a : (&mut (__tl_dyn-array (Array i64 2)))] [k : i64])
  (:cold) : unit
  (set! (array-ref (array-ref a (cast k : i8)) 1) 7))

(define (add-i8 [a : (&mut (__tl_dyn-array i64))] [k : i64])
  (:cold) : unit
  (set! (array-ref a (cast k : i8)) (+ (array-ref a (cast k : i8)) 7)))

(define (replace-i8 [a : (&mut (__tl_dyn-array i64))] [k : i64])
  (:cold) : i64
  (replace! (array-ref a (cast k : i8)) 7))

(define (get-i8 [a : (& (__tl_dyn-array i64))] [k : i64])
  (:cold) : i64
  (array-ref a (cast k : i8)))

(define (set-fixed [a : (&mut (Array i64 300))] [k : i64])
  (:cold) : unit
  (set! (array-ref a (cast k : i8)) 7))

(define (set-slice [a : (&mut (Slice i64))] [k : i64])
  (:cold) : unit
  (set! (array-ref a (cast k : i8)) 7))

(define (view-start [a : (& (Slice i64))] [k : i64])
  (:cold) : i64
  (length (slice-view a (cast k : i8) 1)))

(define (view-length [a : (& (Slice i64))] [k : i64])
  (:cold) : i64
  (length (slice-view a 0 (cast k : i8))))

;; The upper bits differ from the extended index in every call.
(define (valid) : i64
  (let
    [a : (__tl_dyn-array i64) (__tl_make-array i64 40000)]
    [pairs : (__tl_dyn-array Pair) (__tl_make-array Pair 300)]
    [nested : (__tl_dyn-array (Array i64 2))
      (__tl_make-array (Array i64 2) 300)]
    [holder : Holder (Holder 5 (__tl_make-array i64 300))]
    [stale : i64 (shl (string.>int "3735928559") 32)]
    [sum : i64 0]
    [k : i64 0]
    (set-i8 (&mut a) (+ 1280 1))
    (set-i8 (&mut a) (+ stale 127))
    (set-u8 (&mut a) (- 0 56))
    (set-u8 (&mut a) (+ stale 255))
    (set-i16 (&mut a) (+ 65536 300))
    (set-i16 (&mut a) (+ stale 32767))
    (set-u16 (&mut a) (- 0 30000))
    (set-i32 (&mut a) (+ stale 39998))
    (set-u32 (&mut a) (+ stale 39999))
    (set-param (&mut a) 2)
    (set-sum (&mut a) -128 -125)
    (set-field (&mut holder))
    (set-pair-field (&mut pairs) 1286)
    (set-nested (&mut nested) 1287)
    (while (< k 40000)
      (+= sum (* k (array-ref a k)))
      (+= k 1))
    (if (and
      (= sum (* 7 (+ 1 127 200 255 300 32767 35536 39998 39999 2 3)))
      (= (array-ref holder.data 5) 7)
      (= (array-ref pairs 6).y 7)
      (= (array-ref (array-ref nested 7) 1) 7))
      42
      1)))

(define (main) : i64
  (if (< (io.arg-count) 2)
    (valid)
    (let
      [which : i64 (string.>int (io.arg 1))]
      [before : (__tl_dyn-array i64) (__tl_make-array i64 40000)]
      [a : (__tl_dyn-array i64) (__tl_make-array i64 40000)]
      [small : (__tl_dyn-array i64) (__tl_make-array i64 100)]
      [pairs : (__tl_dyn-array Pair) (__tl_make-array Pair 300)]
      [nested : (__tl_dyn-array (Array i64 2))
        (__tl_make-array (Array i64 2) 300)]
      [holder : Holder (Holder -5 (__tl_make-array i64 300))]
      [fixed : (Array i64 300) (make-array i64 300)]
      [i : i64 0]
      (cond
        [(= which 1)
          (while (< i 256)
            (set-i8 (&mut a) i)
            (+= i 1))]
        [(= which 2) (set-param (&mut a) (cast 255 : i8))]
        [(= which 3) (set-i16 (&mut a) 35000)]
        [(= which 4) (set-i32 (&mut a) 4294967293)]
        [(= which 5) (set-u32 (&mut a) 2147483653)]
        [(= which 6) (set-u8 (&mut small) 100)]
        [(= which 7) (set-sum (&mut a) 127 1)]
        [(= which 8) (set-field (&mut holder))]
        [(= which 9) (set-pair-field (&mut pairs) 200)]
        [(= which 10) (set-nested (&mut nested) 200)]
        [(= which 11) (add-i8 (&mut a) 200)]
        [(= which 12) (io.println "{}" (replace-i8 (&mut a) 200))]
        [(= which 13) (io.println "{}" (get-i8 (& a) 200))]
        [(= which 14) (set-fixed (&mut fixed) 200)]
        [(= which 15) (set-slice (&mut fixed) 200)]
        [(= which 16) (io.println "{}" (view-start (& fixed) 200))]
        [(= which 17) (io.println "{}" (view-length (& fixed) 200))]
        [else unit])
      (array-ref before 0))))