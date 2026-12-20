(import stdlib.arena)

(defstruct Wrapped
  (text String))

(defstruct Both
  (:lifetimes a k)
  (arena (& a (arena.Arena k)))
  (src (& k Wrapped)))

(define (read [holder : (Both q u)]) : (in u String)
  holder.src.text)

(define (caller [scratch : (& s (arena.Arena owner))] [h : (Both t owner)]) : (in
    owner
    (Array String 1))
  (in-arena scratch (array (read h))))

(define (main) : i64
  0)