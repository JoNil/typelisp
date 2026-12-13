;; Every importer reaches these only as `decoy.name`.
(define directory : i64
  7)
(define step : i64
  7)

(define (lane [x : i64]) : i64
  (* x 99))

(define (shift [x : i64]) : i64
  (* x 98))