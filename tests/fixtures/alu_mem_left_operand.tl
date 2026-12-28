;; One loaded word and one register word per operation; the load is the left
;; operand, except in `and-right`.
(define (and-left [p : (Ptr i64)] [i : i64] [x : i64])
  (:export-symbol "and_left") : i64
  (unsafe
    (bit-and (ptr-read (ptr-offset p i)) x)))

(define (and-right [p : (Ptr i64)] [i : i64] [x : i64])
  (:export-symbol "and_right") : i64
  (unsafe
    (bit-and x (ptr-read (ptr-offset p i)))))

(define (or-left [p : (Ptr i64)] [i : i64] [x : i64])
  (:export-symbol "or_left") : i64
  (unsafe
    (bit-or (ptr-read (ptr-offset p i)) x)))

(define (xor-left [p : (Ptr i64)] [i : i64] [x : i64])
  (:export-symbol "xor_left") : i64
  (unsafe
    (bit-xor (ptr-read (ptr-offset p i)) x)))

(define (add-left [p : (Ptr i64)] [i : i64] [x : i64])
  (:export-symbol "add_left") : i64
  (unsafe
    (+ (ptr-read (ptr-offset p i)) x)))