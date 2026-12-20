(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (get [input : (& k Wrapped)]) : (in k String)
  input.text)

(define (caller
  [scratch : (& s (arena.Arena owner))]
  [w : (& owner Wrapped)]
  [arg : (& v str)]) : (in owner (Array String 2))
  (in-arena
    scratch
    (let
      [t (get w)]
      (array t (string.copy arg)))))

(define (main) : i64
  0)