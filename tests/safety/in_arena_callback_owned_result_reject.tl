(import stdlib.arena)

(defstruct Wrapped
  (text String))

(define (pick [_arena : (& a (arena.Arena r))] [w : (& k Wrapped)]) : (in
    k
    String)
  w.text)

(define (run
  [scratch : (& t (arena.Arena x))]
  [q : (& x Wrapped)]
  [f : (-> (& a (arena.Arena r)) (& k Wrapped) String)]) : (in
    x
    (Array String 1))
  (in-arena scratch (array (f scratch q))))

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : (in
    owner
    (Array String 1))
  (in-arena scratch (run scratch w pick)))

(define (main) : i64
  0)