;; Unsafe raw-copy effects cannot be erased into an ordinary function value
;; outside `unsafe`.
(import stdlib.runtime)

(define (main) : i64
  (let
    [_copy : (-> (MutPtr u8) (Ptr u8) i64 unit) runtime.mem-copy-fwd]
    0))