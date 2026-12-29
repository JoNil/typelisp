(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (eat [_w : (& k Wrapped)] [item : String]) : i64
  (string.string-length (& item)))

(define (take-peek-mut
  [_m : (&mut r (Array (-> (& k Wrapped) (in k String) i64) 1))]) : i64
  0)

(define (main) : i64
  (let
    [arr : (Array (-> (& k Wrapped) String i64) 1) (array eat)]
    (take-peek-mut (&mut arr))))