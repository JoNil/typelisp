(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (eat [_w : (& k Wrapped)] [item : String]) : i64
  (string.string-length (& item)))

(defenum BadRes
  (Ok i64)
  (Err (-> (& k Wrapped) String i64)))

(defenum MyRes
  (Ok i64)
  (Err (-> (& k Wrapped) (in k String) i64)))

(define (coerce [f : (-> (& k Wrapped) String i64)] [_w : (& k Wrapped)]) : MyRes
  (let
    [_ (try (BadRes.Err f))]
    (MyRes.Ok 0)))

(define (main) : i64
  (let
    [w (Wrapped (string.copy "hi"))]
    (match (coerce eat (& w))
      [(MyRes.Ok v) v]
      [(MyRes.Err _) 0])))