;; A comptime argument is evaluated from its checked integer kinds (#12106):
;; `1` is an i64, so the i8 shift amount does not narrow the shift.
(define (g [comptime n : i64]) : i64
  n)

(define (main) : i64
  (let
    [narrow : i64 (g (+ 2 (shr (bit-not 0) (ann 3 : u8))))]
    [wide : i64
      (g
        (cast
          (match 0
            [0 (shl 1 (ann 7 : i8))]
            [_ 0])
          : i64))]
    (if (and (= narrow 1) (= wide 128))
      42
      1)))