;; Not `stdlib/runtime.tl`, although the path ends like it.
(define (atomic-i64-load-ptr [p : (MutPtr i64)])
  (:cold) : i64
  (+
    5
    (unsafe
      (atomic-load p))))