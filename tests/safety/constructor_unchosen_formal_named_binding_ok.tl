;; A lifetime no argument chooses, spelled like a binding in scope, keeps its
;; declared name and so that binding's lifetime. The innermost binding `b` is
;; not chosen for it.
(defstruct OpsR
  (:lifetimes a)
  (get (-> (& a i64) (& a i64))))

(define (ident [p : (& v i64)]) : (& v i64)
  p)

(define (main) : i64
  (let
    [a : i64 40]
    [b : i64 2]
    [ops (OpsR ident)]
    [r : (& a i64) (ops.get (& a))]
    (+ b (deref r))))