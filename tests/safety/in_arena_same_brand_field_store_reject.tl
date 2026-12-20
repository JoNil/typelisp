(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (get [input : (& k Wrapped)]) : (in k String)
  input.text)

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : unit
  (in-arena
    scratch
    (let
      [item (Wrapped (string.copy "old"))]
      (set! item.text (get w)))))

(define (main) : i64
  0)