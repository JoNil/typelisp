;; The templates' `right` and `r` name other modules here.
(import third as right)
(import left as r)
(import template_host as host)

(define (main) : i64
  (if (and
    (= (right.answer) 3)
    (= (r.answer) 1)
    (= (host.via-left) 1)
    (= (host.via-right) 42)
    (= (host.via-nested) 42))
    42
    1))