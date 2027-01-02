;; `read` reads the borrowed global through an alias that is also the name of
;; another loaded module.
(import pair as spare)
(import uses_spare)

(define (read) : i64
  spare.g.a)

(define (main) : i64
  (spare.go read))