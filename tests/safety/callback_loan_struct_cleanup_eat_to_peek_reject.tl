(defstruct Token
  (:cleanup close-token)
  (id i64 (:cleanup drop-token)))

(define (drop-token [_t : i64]) : unit
  unit)

(defstruct Holder
  (:cleanup close-holder)
  (tok Token (:owned)))

(define (clean-peek [_m : (&mut r (-> (& k Holder) (in k Token) i64))]) : unit
  unit)

(defstruct BadHolder
  (:lifetimes r)
  (:cleanup close-bad-holder)
  (cb (&mut r (-> (& k Holder) Token i64)) (:cleanup clean-peek)))

(define (main) : i64
  0)