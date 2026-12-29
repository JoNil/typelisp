;; A comptime-generated generic type cannot name an unsafe extern as its
;; :cleanup hook (#12885).
(import generic_provider)
(import (generic_provider.extern-family (type i64)) as gen)

(define (main) : i64
  0)