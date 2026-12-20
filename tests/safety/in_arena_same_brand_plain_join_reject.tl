(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (get [w : (& k Wrapped)]) : (in k String)
  w.text)

(define (caller
  [scratch : (& s (arena.Arena owner))]
  [w : (& owner Wrapped)]
  [other : (& owner Wrapped)]
  [flag : bool]) : i64
  (in-arena
    scratch
    (let
      [text : String
        (if flag
          (get w)
          (get other))]
      (string.string-length (& text)))))

(define (main) : i64
  0)