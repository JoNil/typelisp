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

(defenum Choice
  (:lifetimes r)
  (A (&mut r (-> (& k Holder) (in k Token) i64)))
  (B (&mut r (-> (& k Holder) Token i64))))

(define (boom [m : (&mut r (-> (& k Holder) Token i64))] [h : (& q Holder)]) : i64
  (match (Choice.B m)
    [(or (Choice.A x) (Choice.B x)) ((deref x) h h.tok)]))

(define (main) : i64
  (let
    [cb : (-> (& k Holder) Token i64) eat]
    (with ([h (Holder (Token 7)) close-holder]) (boom (&mut cb) (& h))))
  cleaned)