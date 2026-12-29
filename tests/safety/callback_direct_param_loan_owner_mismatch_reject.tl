(defstruct Wrapped
  (text String))

(define (swap-direct-param-loan
  [f : (-> (& k Wrapped) (& m Wrapped) (in m String) i64)]) : (->
    (& k Wrapped)
    (& m Wrapped)
    (in k String)
    i64)
  f)

(define (main) : i64
  0)