;; An unsafe volatile extern may be called but is no function value (#11809).
(unsafe
  (extern (load64 [p : (MutPtr i64)]) : i64 (:symbol "tl_volatile_i64_load_ptr")))

(define (call [f : (-> (MutPtr i64) i64)] [p : (MutPtr i64)]) : i64
  (f p))

(define (main) : i64
  (let
    [x : i64 42]
    (unsafe
      (call load64 (ptr-addr-of x)))))