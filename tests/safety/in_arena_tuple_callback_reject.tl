(import stdlib.arena)

(defstruct Wrapped
  (text String))

(define (get [w : (& k Wrapped)]) : (in k String)
  w.text)

(define (run
  [a : (& v (arena.Arena r))]
  [q : (& r Wrapped)]
  [fs : (Tuple (-> (& k Wrapped) String) i32)]) : (in r (Array String 1))
  (let
    [f (tuple-ref fs 0)]
    (in-arena a (array (f q)))))

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : (in
    owner
    (Array String 1))
  (let
    [g (tuple get 1)]
    (run scratch w g)))