(defstruct Wrapped
  (text String))

(define (take-nested-mut [_m : (&mut a (&mut b (-> (& k Wrapped) String i64)))]) : i64
  0)

(define (forward-nested-mut
  [m : (&mut a (&mut b (-> (& k Wrapped) (in k String) i64)))]) : i64
  (take-nested-mut m))

(define (main) : i64
  0)