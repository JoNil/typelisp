;; The entry module's `length` is not visible in its dependency, which calls
;; the builtin at run time and in comptime (#12358).
(import call_head_builtin_dep as dep)

(define (length [_x : String]) : i64
  42)

(define (string-length [_x : String]) : i64
  42)

(define (main) : i64
  (if (and (= (dep.own 0) (dep.own-ct 0)) (= (dep.own 0) (dep.own-string 0)))
    (dep.own 0)
    (+ (length "x") (string-length "x"))))