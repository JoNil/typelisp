(import stdlib.arena)
(import stdlib.string)

(defenum Choice
  (Some String)
  (None))

(defstruct Source
  (choice Choice))

(define (get [input : (& k Source)]) : (in k Choice)
  input.choice)

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Source)]) : (in
    owner
    (Array String 1))
  (in-arena
    scratch
    (match (get w)
      [(Choice.Some t) (array t)]
      [(Choice.None) (array (string.copy "none"))])))

(define (main) : i64
  0)