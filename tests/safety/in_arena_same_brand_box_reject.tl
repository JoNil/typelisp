(import stdlib.arena)

(defstruct Wrapped
  (text String))

(define (get [input : (& k Wrapped)]) : (in k String)
  input.text)

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : (in
    owner
    (Array (Box String) 1))
  (in-arena scratch (array (box (get w)))))

(define (main) : i64
  0)