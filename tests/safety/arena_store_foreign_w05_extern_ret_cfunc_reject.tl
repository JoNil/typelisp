;; C281 review probe w05: a callback passed to a C function pointer a C extern
;; returns; must stay E0205.
(import stdlib.string)

(define leaked : String
  "")

(define (leak [x : i64]) : i64
  (set! leaked (string.append "leak-" "x"))
  x)

(define (mkf) : (CFunc non-null (-> i32 i32))
  (c-fn-check (ptr-null : (CFunc nullable (-> i32 i32)))))

(unsafe
  (extern (probe-get) : (CFunc non-null (-> (MutPtr (-> i64 i64)) i32)) (:symbol "probe_get")))

(define (go2 [f : (CFunc non-null (-> i32 i32))] [e : (-> i64 i64)]) : i32
  ((unsafe
      (probe-get))
    (unsafe
      (ptr-addr-of e))))

(define (main) : i64
  (with-scratch (go2 (mkf) leak))
  0)