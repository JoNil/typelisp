(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (get-k [a : (& k Wrapped)] [_b : (& m Wrapped)]) : (in k String)
  a.text)

(define (get-m [_a : (& k Wrapped)] [b : (& m Wrapped)]) : (in m String)
  b.text)

(define (pick [flag : bool]) : i64
  (let
    [a : (Array (-> (& k Wrapped) (& m Wrapped) (in k String)) 1) (array get-k)]
    [b : (Array (-> (& k Wrapped) (& m Wrapped) (in m String)) 1) (array get-m)]
    [joined
      (if flag
        (&mut a)
        (&mut b))]
    (let
      [w1 (Wrapped (string.copy "aa"))]
      [w2 (Wrapped (string.copy "bbb"))]
      [f (array-ref (deref joined) 0)]
      (string.string-length (& (f (& w1) (& w2)))))))

(define (main) : i64
  (pick true))