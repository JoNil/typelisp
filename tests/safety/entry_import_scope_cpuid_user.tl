;; The caller’s selected, renamed or wildcard import is out of scope.
;; This module needs its own import.
(define (user-leaf) : i64
  (cast (tuple-ref (cpuid 0 0) 0) : i64))