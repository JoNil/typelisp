;; A comptime-generated generic type with an unsafe define cleanup hook is
;; sealed outside its generated module (#12885).
(import generic_provider)
(import (generic_provider.wrapper-family (type i64)) as gen)

(define (main) : i64
  (let
    [b : gen.Boxed (gen.Boxed 1)]
    (gen.close-boxed b)
    0))