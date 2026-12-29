(defstruct Wrapped
  (text String))

(define (get [w : (& k Wrapped)]) : (in k String)
  w.text)

(define (main) : i64
  (let
    [arr : (Array (-> (& k Wrapped) (in k String)) 1) (array get)]
    [_m : (&mut arr (Array (-> (& k Wrapped) String) 1)) (&mut arr)]
    0))