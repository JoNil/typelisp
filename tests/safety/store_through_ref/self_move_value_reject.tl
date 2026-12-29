(defenum Node
  (Leaf i64)
  (Wrap (Box Node)))

(define (main) : i64
  (let
    [b : (Box Node) (box (Node.Leaf 1))]
    (set! (deref b) (Node.Wrap b))
    0))