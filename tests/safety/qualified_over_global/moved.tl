;; `m.s` is the imported module's String (#12861): 97 is its first character,
;; and never a read through the integer `64` of the own global.
(import dep as m)
(import stdlib.string)

(defstruct Own
  (s i64)
  (len i64))

(define m : Own
  (Own 64 10))

(define (first [text : (& str)]) : i64
  (cast (string.string-ref text 0) : i64))

(define (code) : i64
  (- (+ (first (& m.s)) (first m.s)) (+ m.len 87)))