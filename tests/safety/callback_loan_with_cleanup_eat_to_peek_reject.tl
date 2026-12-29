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

(define (call-peek
  [m : (&mut r (-> (& k Holder) (in k Token) i64))]
  [h : (& q Holder)]) : i64
  ((deref m) h h.tok))

(define (clean-peek [m : (&mut r (-> (& k Holder) (in k Token) i64))]) : unit
  (with ([h (Holder (Token 7)) close-holder]) (call-peek m (& h)))
  unit)

(define (trigger [m : (&mut r (-> (& k Holder) Token i64))]) : i64
  (with ([_x m clean-peek]) 0))

(define (main) : i64
  (let
    [cb : (-> (& k Holder) Token i64) eat]
    (trigger (&mut cb)))
  cleaned)