(import stdlib.arena)

(defstruct Wrapped
  (text String))

(define (get [w : (& k Wrapped)]) : (in k String)
  w.text)

(define (run
  [a : (& v (arena.Arena r))]
  [q : (& r Wrapped)]
  [fs : (Box (-> (& k Wrapped) String))]) : (in r (Array String 1))
  (let
    [f (deref fs)]
    (in-arena a (array (f q)))))

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : (in
    owner
    (Array String 1))
  (let
    [g (box get)]
    (run scratch w g)))