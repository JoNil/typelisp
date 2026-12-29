(defstruct Wrapped
  (text String))

(define (swap-direct-ret-loan
  [f : (-> (& k Wrapped) (& m Wrapped) (in m String))]) : (->
    (& k Wrapped)
    (& m Wrapped)
    (in k String))
  f)

(define (main) : i64
  0)