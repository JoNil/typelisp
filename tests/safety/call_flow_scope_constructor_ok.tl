;; Without `stdlib.arena` there is no `arena.current` a constructor in a scope
;; could be taken for, so what it makes may leave the scope.
(defstruct Small
  (n i64))

(defenum Choice
  (Empty)
  (Number i64))

(define (main) : i64
  (with-arena
    r
    (let
      [n : (in r i64) 3]
      [local : (in r Small) (Small 0)]
      [choice : (in r Choice) (Choice.Empty)]
      (with-scratch (set! local (Small n)) (set! choice (Choice.Number n)))
      (+
        local.n
        (match choice
          [Choice.Empty 0]
          [(Choice.Number v) (+ v 1)])))))