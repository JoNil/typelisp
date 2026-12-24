;; The Windows loader's unsafe extern is no function value outside `unsafe`.
(import stdlib.crypto_random)

(define (main) : i64
  (let
    [_release : (-> i64 i32) crypto_random.windows-free-library]
    0))