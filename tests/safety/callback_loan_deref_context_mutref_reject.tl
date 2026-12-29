(defstruct Token
  (:cleanup close-token)
  (id i64 (:cleanup drop-token)))

(define cleaned : i64
  0)

(define (drop-token [_t : i64]) : unit
  (set! cleaned (+ cleaned 1))
  unit)

(defstruct Holder
  (:cleanup close-holder)
  (tok Token (:owned)))

(define (eat [_h : (& k Holder)] [t : Token]) : i64
  (with ([tok t close-token]) tok.id))

(define (run-deref
  [m : (&mut r (-> (& k Holder) Token i64))]
  [h : (& q Holder)]) : i64
  (let
    [b (box m)]
    [arr : (Array (&mut r (-> (& k Holder) (in k Token) i64)) 1)
      (array (deref b))]
    ((deref (array-ref arr 0)) h h.tok)))

(define (main) : i64
  (let
    [cb : (-> (& k Holder) Token i64) eat]
    (with ([h (Holder (Token 7)) close-holder]) (run-deref (&mut cb) (& h))))
  cleaned)