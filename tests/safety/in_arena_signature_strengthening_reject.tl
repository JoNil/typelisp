(import stdlib.arena)

(defstruct Wrapped
  (text String))

(define (pick [_arena : (& a (arena.Arena r))] [w : (& k Wrapped)]) : (in
    k
    String)
  w.text)

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : (in
    owner
    (Array String 1))
  (in-arena
    scratch
    (let
      [f : (-> (& aa (arena.Arena rr)) (& rr Wrapped) (in rr String)) pick]
      (array (f scratch w)))))

(define (main) : i64
  0)