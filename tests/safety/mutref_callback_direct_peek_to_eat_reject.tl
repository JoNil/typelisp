(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (take-eat-cb [_m : (&mut r (-> (& k Wrapped) String i64))]) : i64
  0)

(define (main) : i64
  (let
    [cb : (-> (& k Wrapped) (in k String) i64)
      (lambda ([_w : (& k Wrapped)] [item : (in k String)]) : i64
        (string.string-length (& item)))]
    (take-eat-cb (&mut cb))))