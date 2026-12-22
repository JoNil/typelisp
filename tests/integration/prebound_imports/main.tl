;; The entry module leaves both CPU names unbound so the dependency has to
;; select its own imports for calls and function values (#12382).
(import dep)

(define (main) : i64
  (dep.answer))