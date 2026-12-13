;; A callee matches on the value it takes out of the reference.
(import stdlib.arena)
(import stdlib.string)

(define (use [s : String]) : i64
  (string.string-length (string.append s "x")))

(defenum E1
  (A String)
  (B))

(define (tk [e : (&mut E1)]) : String
  (match (replace! (deref e) (B))
    [(A s) s]
    [(B) ""]))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (A (string.append "ab" "cd")))]
    [t (tk (&mut h))]
    (arena.destroy-safe! o)
    (use t)))