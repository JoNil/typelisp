;; A let binding shadowing a stdlib helper is refused at expansion time.
(defmacro (size) : i64
  (let
    [string-append : i64 5]
    (expr-int (string-length (string-append 1 2)))))

(define (main) : i64
  (size))