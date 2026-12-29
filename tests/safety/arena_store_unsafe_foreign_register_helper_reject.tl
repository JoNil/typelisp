;; A helper handing its function parameter to a C extern inside `unsafe` stays
;; rejected with E0205 when foreign code runs under `with-scratch`.
(import stdlib.string)

(define leaked : String
  "")

(define (leak [x : i64]) : i64
  (set! leaked (string.append "leak-" "x"))
  x)

(define (mkf) : (CFunc non-null (-> i32 i32))
  (c-fn-check (ptr-null : (CFunc nullable (-> i32 i32)))))

(unsafe
  (extern (probe-reg [cb : (MutPtr (-> i64 i64))]) : unit (:symbol "probe_reg")))

(define (register [cb : (-> i64 i64)]) : unit
  (unsafe
    (probe-reg (ptr-addr-of cb))))

(define (go [f : (CFunc non-null (-> i32 i32))]) : i32
  (unsafe
    (f (cast 1 : i32))))

(define (main) : i64
  (register leak)
  (with-scratch (go (mkf)))
  0)