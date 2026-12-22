;; A local that starts with two underscores is an ordinary innermost binding for
;; a function-valued field with lifetime formals (#12591).
(defstruct Ops
  (:lifetimes a)
  (get (-> (& a i64) i64)))

(define (read-it [p : (& v i64)]) : i64
  (deref p))

(define (main) : i64
  (let
    [__x : i64 42]
    [ops (Ops read-it)]
    (ops.get (& __x))))