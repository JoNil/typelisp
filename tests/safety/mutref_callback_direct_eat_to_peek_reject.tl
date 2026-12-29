(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (take-peek-cb [_m : (&mut r (-> (& k Wrapped) (in k String) i64))]) : i64
  0)

(define (main) : i64
  (let
    [cb : (-> (& k Wrapped) String i64)
      (lambda ([_w : (& k Wrapped)] [item : String]) : i64
        (string.string-length (& item)))]
    (take-peek-cb (&mut cb))))