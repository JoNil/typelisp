(import stdlib.arena)

(defstruct Wrapped
  (text String))

(define (get [w : (& k Wrapped)]) : (in k String)
  w.text)

(define (run
  [a : (& v (arena.Arena r))]
  [q : (& r Wrapped)]
  [fs : (Array (-> (& k Wrapped) String) 1)]) : (in r (Array String 1))
  (let
    [f (array-ref fs 0)]
    (in-arena a (array (f q)))))

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : (in
    owner
    (Array String 1))
  (let
    [g (array get)]
    (run scratch w g)))