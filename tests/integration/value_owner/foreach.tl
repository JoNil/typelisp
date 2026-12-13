(import decoy)
(import loop)

(define (main) : i64
  (when (!= (+ (decoy.lane 1) (decoy.shift 1)) 197) (return 2))
  (when (!= (loop.run-nested) 42) (return 1))
  (loop.run))