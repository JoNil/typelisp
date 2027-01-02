;; #13417: `try` cannot propagate a view of another parameter's Result carrier.
(defenum Res
  (Ok i64)
  (Err (Box i64)))

(defstruct RH
  (r Res))

(define (f [_g : (& x RH)] [q : (& y RH)]) : (in x Res)
  (let
    [v : i64 (try q.r)]
    (Res.Ok v)))

(define (main) : i64
  0)