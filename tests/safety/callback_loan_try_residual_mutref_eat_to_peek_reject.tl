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

(defenum BadRes
  (:lifetimes r)
  (Ok i64)
  (Err (&mut r (-> (& r Holder) Token i64))))

(defenum MyRes
  (:lifetimes r)
  (Ok i64)
  (Err (&mut r (-> (& r Holder) (in r Token) i64))))

(define (coerce [slot : (&mut r (-> (& r Holder) Token i64))]) : (MyRes r)
  (let
    [_ (try (BadRes.Err slot))]
    (MyRes.Ok 0)))

(define (boom [slot : (&mut r (-> (& r Holder) Token i64))] [h : (& r Holder)]) : i64
  (match (coerce slot)
    [(MyRes.Ok _) 0]
    [(MyRes.Err x) ((deref x) h h.tok)]))

(define (main) : i64
  (with
    ([h (Holder (Token 7)) close-holder])
    (let
      [cb : (-> (& cb Holder) Token i64) eat]
      (boom (&mut cb) (& h))))
  cleaned)