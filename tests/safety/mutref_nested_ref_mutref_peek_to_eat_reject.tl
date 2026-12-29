(defstruct Wrapped
  (text String))

(define (take-shared-over-mut
  [_m : (& a (&mut b (Array (-> (& k Wrapped) String i64) 1)))]) : i64
  0)

(define (forward-shared-over-mut
  [m : (& a (&mut b (Array (-> (& k Wrapped) (in k String) i64) 1)))]) : i64
  (take-shared-over-mut m))

(define (main) : i64
  0)