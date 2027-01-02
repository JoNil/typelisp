(defmacro (with-shadow-f [body : Expr]) : Expr
  `(let
    [f : i64 0]
    (let
      [_ : i64 f]
      ,body)))

(define (id-fn [g : (-> i64)]) : (-> i64)
  g)

(define (escape-ref-closure) : (-> i64)
  (let
    [v : i64 42]
    [r : (& v i64) (& v)]
    [f
      (lambda () : i64
        (deref r))]
    (with-shadow-f (id-fn f))))

(define (main) : i64
  (let
    [g : (-> i64) (escape-ref-closure)]
    (g)))