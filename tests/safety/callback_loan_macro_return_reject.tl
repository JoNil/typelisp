(defstruct Token
  (:cleanup close-token)
  (id i64 (:cleanup drop-token)))

(define (drop-token [_t : i64]) : unit
  unit)

(defstruct Holder
  (:cleanup close-holder)
  (tok Token (:owned)))

(define (eat [_h : (& k Holder)] [t : Token]) : i64
  (with ([tok t close-token]) tok.id))

(defmacro (make-peek [x : (-> (& k Holder) Token i64)]) : (->
    (& k Holder)
    (in k Token)
    i64)
  x)

(define (main) : i64
  (let
    [_f (make-peek eat)]
    0))