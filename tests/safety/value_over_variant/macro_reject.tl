(import owned)
(import template)

(define (main) : i64
  (+ (owned.open (template.take)) (owned.open (template.take))))