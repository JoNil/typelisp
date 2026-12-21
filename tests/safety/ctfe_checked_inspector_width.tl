;; A comptime body under an inspector condition, or beside an untaken helper
;; call, keeps its checked shift width (#12270).
(define (dummy) : i64
  6)

(define (main) : i64
  (let
    [a : i64
      (comptime
        (if (expr-string? (expr-string "x"))
          (cast
            (match 0
              [0 (shl 1 (ann 7 : i8))]
              [_ 0])
            : i64)
          0))]
    [b : i64
      (comptime
        (if true
          (cast
            (match 0
              [0 (shl 1 (ann 7 : i8))]
              [_ 0])
            : i64)
          (dummy)))]
    (if (and (= a 128) (= b 128))
      42
      1)))