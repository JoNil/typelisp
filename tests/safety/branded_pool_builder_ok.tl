;; #12869 repro 2: helper function constructs and returns a branded Pool.
(import stdlib.arena)
(import stdlib.string)

(defstruct Pool
  (:lifetimes r)
  (last (in r String))
  (n i64))

(define (mk [home : (arena.Arena r)]) : (Pool r)
  (Pool (in-arena home (string.append "a" "b")) 42))

(define (main) : i64
  (let
    [home (arena.make)]
    [p (mk home)]
    (if (string-eq p.last "ab")
      p.n
      1)))