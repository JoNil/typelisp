(defmacro (with-shadow-f [body : Expr]) : Expr
  `(let
    [f : i64 0]
    (let
      [_ : i64 f]
      ,body)))

(define (consume-box [b : (Box i64)]) : i64
  (deref b))

(define (call-twice [g : (-> i64)]) : i64
  (+ (g) (g)))

(define (main) : i64
  (let
    [b : (Box i64) (box 21)]
    [f
      (lambda () : i64
        (consume-box b))]
    (with-shadow-f (call-twice f))))