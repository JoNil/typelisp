(defstruct Wrapped
  (text String))

(define (swap-ret-loan
  [s : (&mut r (Array (-> (& k Wrapped) (& m Wrapped) (in m String)) 1))]) : (&mut
    r
    (Array (-> (& k Wrapped) (& m Wrapped) (in k String)) 1))
  s)

(define (main) : i64
  0)