;; A bare name that no expected type claims is the visible value, though its
;; type is an enum with a variant of that name.
(import enums)
(import imported)
(import own)
(import shared.*)

(define (main) : i64
  (let
    [c C]
    [a (A 1)]
    (cond
      [(!= (+ (enums.score c) (enums.score a)) 16) 1]
      [(!= (own.run) 16) 2]
      [(!= (imported.run) 16) 3]
      [else 42])))