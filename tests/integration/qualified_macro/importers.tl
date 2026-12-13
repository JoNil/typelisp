(import right)
(import third as left)
(import importer)

(define (main) : i64
  (if (and
    (= (right.answer) 42)
    (= (left.answer) 3)
    (= (importer.template-left) 1)
    (= (importer.template-right) 42)
    (= (importer.call-left) 1)
    (= (importer.call-right) 42))
    42
    1))