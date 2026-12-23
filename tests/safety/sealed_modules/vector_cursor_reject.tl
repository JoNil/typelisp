;; #12626: only the stdlib's own vector module names an iterator anyone may zero.
(import vector_cursor_lib as fake)

(define (main) : i64
  (let
    [zeroed (make-array fake.IntoIter 1)]
    (fake.get (& (array-ref zeroed 0)))))