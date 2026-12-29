(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (make [_w : (& k Wrapped)]) : String
  (string.copy "hi"))

(define (main) : i64
  (let
    [arr : (Array (-> (& k Wrapped) String) 1) (array make)]
    [_m : (&mut arr (Array (-> (& k Wrapped) (in k String)) 1)) (&mut arr)]
    0))