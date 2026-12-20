(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (get [input : (& k Wrapped)]) : (in k String)
  input.text)

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : (in
    owner
    String)
  (in-arena
    scratch
    (let
      [item (string.copy "old")]
      (replace! item (get w)))))

(define (main) : i64
  0)