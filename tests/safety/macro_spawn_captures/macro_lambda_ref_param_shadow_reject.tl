(defmacro (make-shadow-fn [body : Expr]) : Expr
  `(lambda ([r : i64]) : i64
    (+ r ,body)))

(define (escape-ref) : (-> i64 i64)
  (let
    [v : i64 41]
    [r : (& v i64) (& v)]
    (make-shadow-fn (deref r))))

(define (main) : i64
  (let
    [f : (-> i64 i64) (escape-ref)]
    (f 1)))