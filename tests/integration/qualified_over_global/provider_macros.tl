(define (pick) : i64
  4)

(define picked : i64
  40)

(defmacro (user [_T : type]) : Module
  `(begin
    (module provided.generated.user)
    (import prov.*)
    (import prov as pv)
    (define (use) : i64
      (+ (pick) picked (* 100 (+ (pv.pick) pv.picked))))))