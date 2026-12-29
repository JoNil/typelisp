(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (peek [_w : (& k Wrapped)] [item : (in k String)]) : i64
  (string.string-length (& item)))

(defenum Choice
  (A (-> (& k Wrapped) String i64))
  (B (-> (& k Wrapped) (in k String) i64)))

(define (main) : i64
  (let
    [w (Wrapped (string.copy "hi"))]
    (match (Choice.B peek)
      [(or (Choice.A x) (Choice.B x)) (x (& w) (string.copy "ok"))])))