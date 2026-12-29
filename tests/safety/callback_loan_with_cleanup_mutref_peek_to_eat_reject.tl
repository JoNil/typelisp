(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (peek [_w : (& k Wrapped)] [item : (in k String)]) : i64
  (string.string-length (& item)))

(define (clean-eat [_m : (&mut r (-> (& k Wrapped) String i64))]) : unit
  unit)

(define (trigger [m : (&mut r (-> (& k Wrapped) (in k String) i64))]) : i64
  (with ([_x m clean-eat]) 0))

(define (main) : i64
  (let
    [cb : (-> (& k Wrapped) (in k String) i64) peek]
    (trigger (&mut cb))))