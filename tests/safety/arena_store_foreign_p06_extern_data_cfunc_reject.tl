;; C281 review probe p06: a function passed to a C function pointer held in
;; extern data; must stay E0205.
(import stdlib.string)

(define leaked : String
  "")

(define (leak [x : i64]) : i64
  (set! leaked (string.append "leak-" "x"))
  x)

(define (go [f : (CFunc non-null (-> i32 i32))]) : i32
  (f (cast 1 : i32)))

(define (mkf) : (CFunc non-null (-> i32 i32))
  (c-fn-check (ptr-null : (CFunc nullable (-> i32 i32)))))

(unsafe
  (extern reg (:symbol "probe_reg") : (CFunc
    non-null
    (-> (MutPtr (-> i64 i64)) i32))))

(define (main) : i64
  (let
    [slot : (-> i64 i64) leak]
    ((unsafe
        reg)
      (unsafe
        (ptr-addr-of slot))))
  (with-scratch (go (mkf)))
  0)