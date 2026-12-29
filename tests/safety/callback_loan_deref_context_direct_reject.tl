(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (eat [_w : (& k Wrapped)] [item : String]) : i64
  (string.string-length (& item)))

(define (run-deref
  [b : (Box (-> (& k Wrapped) String i64))]
  [w : (& q Wrapped)]) : i64
  (let
    [arr : (Array (-> (& k Wrapped) (in k String) i64) 1) (array (deref b))]
    ((array-ref arr 0) w w.text)))

(define (main) : i64
  (let
    [w (Wrapped (string.copy "hi"))]
    (run-deref (box eat) (& w))))