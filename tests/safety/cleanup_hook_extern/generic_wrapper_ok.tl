;; A comptime-generated generic type may wrap an unsafe extern in an unsafe
;; define hook of its own generated module; constructing inside stays safe
;; (#12885).
(import generic_provider)
(import (generic_provider.wrapper-family (type i64)) as gen)

(define (main) : i64
  (let
    [b : gen.Boxed (gen.make 42)]
    [v : i64 b.v]
    (gen.close-boxed b)
    v))