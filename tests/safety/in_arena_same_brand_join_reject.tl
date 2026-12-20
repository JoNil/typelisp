(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (pick [_arena : (& a (arena.Arena r))] [w : (& k Wrapped)]) : (in
    k
    String)
  w.text)

(define (fresh [arena : (& a (arena.Arena r))] [w : (& k Wrapped)]) : (in
    r
    String)
  (in-arena arena (string.copy (& w.text))))

(define (caller
  [scratch : (& s (arena.Arena owner))]
  [w : (& owner Wrapped)]
  [flag : bool]) : (in owner (Array String 1))
  (in-arena
    scratch
    (let
      [t
        (if flag
          (fresh scratch w)
          (pick scratch w))]
      (array t))))

(define (main) : i64
  0)