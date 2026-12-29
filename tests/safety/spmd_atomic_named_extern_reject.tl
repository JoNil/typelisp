;: An extern spelled like a stdlib atomic operation but linked elsewhere is an
;: ordinary call, also when the program imports stdlib.atomic.
(import stdlib.atomic)

(unsafe
  (extern (atomic-i64-load [a : i64] [b : i64]) : i64 (:symbol "my_load")))

(define (main [out : (&mut (Slice i64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (unsafe
        (atomic-i64-load i 1)))))