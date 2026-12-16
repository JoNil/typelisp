;; #11921: a region-tagged string a wrapper pushes into an outer vector through `&mut` stays a store.
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as svec)

(define (keep [v : (&mut svec.Vec)] [s : String]) : unit
  (svec.push-ref! v s))

(define (main) : i64
  (let
    [v (svec.new)]
    (with-scratch
      (begin
        (keep (&mut v) (string.append "ab" "cd"))
        unit))
    (string.string-length (svec.get (& v) 0 ""))))