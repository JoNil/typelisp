(module stdlib.vector.generated.cursor)

;; #12626: a fake vector module. A zeroed `IntoIter` would hold a null pointer
;; behind a safe interface.
(defstruct IntoIter
  (n i64)
  (at (MutPtr i64) (:opaque)))

(define cell : (Array i64 1)
  (array 7))

(define (make) : IntoIter
  (IntoIter
    1
    (unsafe
      (ptr-addr-of (array-ref cell 0)))))

(define (get [iter : (& IntoIter)]) : i64
  (unsafe
    (ptr-read iter.at)))