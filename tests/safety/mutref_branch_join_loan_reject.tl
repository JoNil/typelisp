(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (borrow-in [_w : (& k Wrapped)] [item : (in k String)]) : String
  (string.copy (& item)))

(define (borrow-out [w : (& k Wrapped)] [_item : String]) : (in k String)
  w.text)

(define (join-mut
  [cond : bool]
  [a : (&mut r (Array (-> (& k Wrapped) (in k String) String) 1))]
  [b : (&mut r (Array (-> (& k Wrapped) String (in k String)) 1))]) : i64
  (let
    [_m
      (if cond
        a
        b)]
    0))

(define (main) : i64
  (let
    [a : (Array (-> (& k Wrapped) (in k String) String) 1) (array borrow-in)]
    [b : (Array (-> (& k Wrapped) String (in k String)) 1) (array borrow-out)]
    (join-mut true (&mut a) (&mut b))))