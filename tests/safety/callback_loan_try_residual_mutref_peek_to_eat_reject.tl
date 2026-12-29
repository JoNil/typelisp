(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (peek [_w : (& k Wrapped)] [item : (in k String)]) : i64
  (string.string-length (& item)))

(defenum BadRes
  (:lifetimes r)
  (Ok i64)
  (Err (&mut r (-> (& r Wrapped) (in r String) i64))))

(defenum MyRes
  (:lifetimes r)
  (Ok i64)
  (Err (&mut r (-> (& r Wrapped) String i64))))

(define (coerce [slot : (&mut r (-> (& r Wrapped) (in r String) i64))]) : (MyRes
    r)
  (let
    [_ (try (BadRes.Err slot))]
    (MyRes.Ok 0)))

(define (run-try [slot : (&mut r (-> (& r Wrapped) (in r String) i64))]) : i64
  (match (coerce slot)
    [(MyRes.Ok v) v]
    [(MyRes.Err _) 0]))

(define (main) : i64
  (let
    [cb : (-> (& cb Wrapped) (in cb String) i64) peek]
    (run-try (&mut cb))))