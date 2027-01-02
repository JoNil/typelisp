;; Array headers read again after something may have replaced the array: a
;; callee, a store through a reference, a global `set!`, a nested array, a loop
;; edge or one arm of a large branch. Each case returns what a compiler that
;; reloads every header computes. Exit 42, or the number of the first wrong
;; case. With the argument `abort`, an index the replaced array no longer has
;; must stop the program.
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)

(defstruct Holder
  (xs (__tl_dyn-array i64))
  (tag i64))

(defstruct Window
  (items (Array i64 4))
  (count i64))

(define g-items : (__tl_dyn-array i64)
  (__tl_make-array i64 3))

(define (filled [n : i64] [v : i64]) : (__tl_dyn-array i64)
  (let
    [out (__tl_make-array i64 n)]
    (for [i (iterator.range 0 n)]
      (set! (array-ref out i) (+ v i)))
    out))

(define (replace-xs! [h : (&mut Holder)] [n : i64] [v : i64])
  (:cold) : unit
  (set! h.xs (filled n v)))

;; 1: a callee replaces the array between the reads.
(define (across-callee [h : (&mut Holder)] [i : i64]) : i64
  (let
    [before (+ (array-length h.xs) (array-ref h.xs i))]
    (replace-xs! h 7 50)
    (+ (* 1000 before) (+ (array-length h.xs) (array-ref h.xs i)))))

;; 2: a store through a reference to the field replaces it.
(define (put-array! [r : (&mut (__tl_dyn-array i64))] [n : i64])
  (:cold) : unit
  (set! (deref r) (filled n 20)))

(define (across-reference [h : (&mut Holder)] [i : i64]) : i64
  (let
    [before (+ (array-length h.xs) (array-ref h.xs i))]
    (set! (array-ref h.xs i) 9)
    (when (> before 0) (put-array! (&mut h.xs) 5))
    (+ (* 1000 before) (+ (array-length h.xs) (array-ref h.xs i)))))

;; 3: the array of a global is replaced in one arm, an element in the other.
(define (across-global [i : i64] [swap? : bool]) : i64
  (let
    [before (+ (array-length g-items) (array-ref g-items i))]
    (if swap?
      (set! g-items (filled 6 30))
      (set! (array-ref g-items i) 4))
    (+ (* 1000 before) (+ (array-length g-items) (array-ref g-items i)))))

;; 4: an element store that is itself an array header.
(define (across-rows
  [rows : (&mut (__tl_dyn-array (__tl_dyn-array i64)))]
  [i : i64]
  [j : i64]) : i64
  (let
    [before (array-length (array-ref rows i))]
    (when (> before 0) (set! (array-ref rows j) (filled 8 1)))
    (+
      (* 1000 before)
      (+ (array-length (array-ref rows i)) (array-ref (array-ref rows i) 0)))))

;; 5: the loop's own edge replaces the array the next round reads.
(define (across-edge [h : (&mut Holder)] [rounds : i64]) : i64
  (let
    [sum : i64 0]
    (for [r (iterator.range 0 rounds)]
      (for [i (iterator.range 0 (array-length h.xs))]
        (set! sum (+ sum (array-ref h.xs i))))
      (when (= (bit-and r 1) 1) (set! h.xs (filled (+ r 2) r))))
    (+ (* 100 sum) (array-length h.xs))))

;; 6: a read after a loop that replaces the array in a nested branch.
(define (after-loop [h : (&mut Holder)] [n : i64] [at : i64]) : i64
  (let
    [before (array-length h.xs)]
    [i : i64 0]
    (while (< i n)
      (if (= i at)
        (when (> h.tag 0) (set! h.xs (filled 2 70)))
        (set! (array-ref h.xs 0) i))
      (set! i (+ i 1)))
    (+ (* 1000 before) (+ (array-length h.xs) (array-ref h.xs 0)))))

;; 7: a write through the raw pointer of a new array the holder already owns.
(define (through-new-array [h : (&mut Holder)] [rounds : i64]) : i64
  (let
    [sum : i64 0]
    (for [r (iterator.range 0 rounds)]
      (let
        [old (array-ref h.xs 0)]
        [fresh : (__tl_dyn-array i64) (__tl_make-array i64 4)]
        [raw : (MutPtr i64)
          (unsafe
            (ptr-cast (__tl_array-data fresh) : (MutPtr i64)))]
        (set! h.xs fresh)
        (let
          [first (array-ref h.xs 0)]
          (unsafe
            (ptr-write! raw (+ old 5)))
          (set! sum (+ sum (+ first (* 10 (array-ref h.xs 0))))))))
    sum))

;; 8: a local object a callee changes through its address, beside a new array.
(define (fill-window! [w : (&mut Window)] [v : i64])
  (:cold) : unit
  (set! w.count (+ w.count 1))
  (set! (array-ref w.items w.count) v))

(define (local-object [i : i64] [n : i64]) : i64
  (let
    [w : Window (Window (array 1 2 3 4) 0)]
    [before (+ w.count (array-ref w.items i))]
    [scratch : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    (set! (array-ref scratch 0) before)
    (fill-window! (&mut w) 60)
    (set! (array-ref scratch 1) (+ w.count (array-ref w.items i)))
    (+ (* 1000 (array-ref scratch 0)) (array-ref scratch 1))))

;; 9: many blocks of element stores, one of which replaces the array.
(define (large-branch [h : (&mut Holder)] [k : i64]) : i64
  (let
    [before (array-length h.xs)]
    [last (array-ref h.xs (- before 1))]
    (cond
      [(= k 0) (set! (array-ref h.xs 0) 1)]
      [(= k 1) (set! (array-ref h.xs 1) 2)]
      [(= k 2)
        (if (> last 2)
          (set! (array-ref h.xs 2) 3)
          (set! (array-ref h.xs 0) 3))]
      [(= k 3) (when (> last 1) (set! h.xs (filled 9 80)))]
      [else (set! h.tag k)])
    (+ (* 1000 before) (+ (array-length h.xs) (array-ref h.xs (- before 1))))))

(define (first-wrong) : i64
  (let
    [h : Holder (Holder (filled 3 10) 1)]
    [rows : (__tl_dyn-array (__tl_dyn-array i64))
      (__tl_make-array (filled 2 5) (filled 3 6))]
    (unless (= (across-callee (&mut h) 1) 14058) (return 1))
    (unless (= (across-reference (&mut h) 2) 59027) (return 2))
    (unless (= (across-global 1 false) 3007) (return 3))
    (unless (= (across-global 1 true) 7037) (return 4))
    (unless (= (across-rows (&mut rows) 1 0) 3009) (return 5))
    (unless (= (across-rows (&mut rows) 1 1) 3009) (return 6))
    (set! h.xs (filled 2 1))
    (unless (= (across-edge (&mut h) 5) 4305) (return 7))
    (unless (= (after-loop (&mut h) 4 9) 5008) (return 8))
    (unless (= (after-loop (&mut h) 4 3) 5072) (return 9))
    (unless (= (after-loop (&mut h) 4 1) 2005) (return 10))
    (unless (= (through-new-array (&mut h) 3) 390) (return 11))
    (unless (= (local-object 1 2) 2061) (return 12))
    (unless (= (local-object 2 2) 3004) (return 13))
    (set! h.xs (filled 4 3))
    (unless (= (large-branch (&mut h) 0) 4010) (return 14))
    (unless (= (large-branch (&mut h) 2) 4010) (return 15))
    (unless (= (large-branch (&mut h) 3) 4092) (return 16))
    (unless (= (large-branch (&mut h) 7) 9097) (return 17))
    42))

;; The check of the second read must use the new length.
(define (past-the-new-end [h : (&mut Holder)] [i : i64]) : i64
  (let
    [before (array-ref h.xs i)]
    (if (> before 0)
      (replace-xs! h 2 1)
      (set! (array-ref h.xs 0) 1))
    (+ before (array-ref h.xs i))))

(define (main) : i64
  (if (and (> (io.arg-count) 1) (string.eq (io.arg 1) "abort"))
    (let
      [h : Holder (Holder (filled 5 10) 1)]
      (past-the-new-end (&mut h) 3))
    (first-wrong)))