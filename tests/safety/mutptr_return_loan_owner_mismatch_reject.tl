(defstruct Wrapped
  (text String))

(define (swap-mutptr-loan
  [p : (MutPtr (-> (& k Wrapped) (& m Wrapped) (in m String)))]) : (MutPtr
    (-> (& k Wrapped) (& m Wrapped) (in k String)))
  p)

(define (main) : i64
  0)