;; An unsafe volatile extern is no function value outside `unsafe` (#11809).
(unsafe
  (extern (load64 [p : (MutPtr i64)]) : i64 (:symbol "tl_volatile_i64_load_ptr")))

(define (call [f : (-> (MutPtr i64) i64)] [p : (MutPtr i64)]) : i64
  (f p))

(define (main) : i64
  (let
    [x : i64 42]
    (call
      load64
      (unsafe
        (ptr-addr-of x)))))