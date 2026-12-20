;; A constructor named like a compile-time helper is a declaration inside
;; comptime, as at run time, never the helper (the runtime twin is a Shape and
;; does not add).
(defenum Shape
  (length String)
  (Other))

(define (main) : i64
  (let
    [v (comptime (length "abcd"))]
    (+ v 38)))