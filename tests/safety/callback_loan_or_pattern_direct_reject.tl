(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (eat [_w : (& k Wrapped)] [item : String]) : i64
  (string.string-length (& item)))

(defenum Choice
  (A (-> (& k Wrapped) (in k String) i64))
  (B (-> (& k Wrapped) String i64)))

(define (boom [w : (& q Wrapped)]) : i64
  (match (Choice.B eat)
    [(or (Choice.A x) (Choice.B x)) (x w w.text)]))

(define (main) : i64
  (let
    [w (Wrapped (string.copy "hi"))]
    (boom (& w))))