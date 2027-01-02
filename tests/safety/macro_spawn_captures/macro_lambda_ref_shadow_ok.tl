(defmacro (make-hygienic-fn) : Expr
  `(let
    [r : i64 42]
    (lambda () : i64
      r)))

(define (make-closure) : (-> i64)
  (let
    [v : i64 1]
    [r : (& v i64) (& v)]
    (if (= (deref r) 1)
      (make-hygienic-fn)
      (lambda () : i64
        0))))

(define (main) : i64
  (let
    [f : (-> i64) (make-closure)]
    (f)))