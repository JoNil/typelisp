;; Only `reach.tl` imports the enums here; a `.*` import of them in the entry
;; module would hide what its names mean by themselves.
(import reach)

(define (main) : i64
  (if (= (reach.check) 0)
    42
    (reach.check)))