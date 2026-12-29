(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (peek [_w : (& k Wrapped)] [item : (in k String)]) : i64
  (string.string-length (& item)))

(define (take-tuple-box-mut
  [_m : (&mut r (Tuple (Box (-> (& k Wrapped) String i64)) i64))]) : i64
  0)

(define (main) : i64
  (let
    [pair : (Tuple (Box (-> (& k Wrapped) (in k String) i64)) i64)
      (tuple (box peek) 1)]
    (take-tuple-box-mut (&mut pair))))