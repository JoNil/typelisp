;; #12626: a Vec prints its elements, not their private fields.
(import stdlib.vector)
(import stdlib.debug)
(import c431_private_element as element)
(import (vector.vector element.Owner) as owners)
(import (stdlib.debug.derive owners.Vec) as printed)

(define (main) : i64
  0)