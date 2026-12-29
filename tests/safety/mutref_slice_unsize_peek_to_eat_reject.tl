(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (peek [_w : (& k Wrapped)] [item : (in k String)]) : i64
  (string.string-length (& item)))

(define (take-eat-slice-mut
  [_m : (&mut r (Slice (-> (& k Wrapped) String i64)))]) : i64
  0)

(define (main) : i64
  (let
    [arr : (Array (-> (& k Wrapped) (in k String) i64) 1) (array peek)]
    (take-eat-slice-mut (&mut arr))))