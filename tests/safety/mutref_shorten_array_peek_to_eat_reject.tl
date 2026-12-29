(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (peek [_w : (& k Wrapped)] [item : (in k String)]) : i64
  (string.string-length (& item)))

(define (take-shortened
  [_anchor : (& r i64)]
  [_m : (&mut r (Array (-> (& k Wrapped) String i64) 1))]) : i64
  0)

(define (shorten-coerce
  [outer : (&mut a (Array (-> (& k Wrapped) (in k String) i64) 1))]) : i64
  (let
    [anchor : i64 0]
    (take-shortened (& anchor) outer)))

(define (main) : i64
  (let
    [arr : (Array (-> (& k Wrapped) (in k String) i64) 1) (array peek)]
    (shorten-coerce (&mut arr))))