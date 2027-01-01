(defmacro (with-local-ref-f [body : Expr]) : Expr
  `(let
    [v : i64 10]
    [r : (& v i64) (& v)]
    [f
      (lambda () : i64
        (deref r))]
    (let
      [_ : i64 (f)]
      ,body)))

(define (id-fn [g : (-> i64)]) : (-> i64)
  g)

(define (main) : i64
  (let
    [f
      (lambda () : i64
        42)]
    [g : (-> i64) (with-local-ref-f (id-fn f))]
    (g)))