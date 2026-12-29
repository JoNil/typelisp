(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (eat [_w : (& k Wrapped)] [item : String]) : i64
  (string.string-length (& item)))

(define (take-peek-slice-mut
  [_m : (&mut r (Slice (-> (& k Wrapped) (in k String) i64)))]) : i64
  0)

(define (main) : i64
  (let
    [arr : (Array (-> (& k Wrapped) String i64) 1) (array eat)]
    (take-peek-slice-mut (&mut arr))))