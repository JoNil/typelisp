;; Regression (#12518): `main` cannot be declared `unsafe`.
(unsafe
  (define (main) : i64
    (unsafe
      (ptr-read (ptr-null : (Ptr i64))))))