(defstruct Wrapped
  (text String))

(define (swap-param-loan
  [s : (&mut r (Array (-> (& k Wrapped) (& m Wrapped) (in m String) i64) 1))]) : (&mut
    r
    (Array (-> (& k Wrapped) (& m Wrapped) (in k String) i64) 1))
  s)

(define (main) : i64
  0)