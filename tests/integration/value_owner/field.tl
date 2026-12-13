(import decoy)
(import funs)

(define (main) : i64
  (when (!= decoy.directory 7) (return 1))
  (funs.run-field))