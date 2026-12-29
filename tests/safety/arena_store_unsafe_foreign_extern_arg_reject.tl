;; A function passed to a C extern inside `unsafe` outside the scratch call
;; stays rejected with E0205 when a C function pointer runs under `with-scratch`.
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

(define (main) : i64
  (let
    [slot : (-> i64 i64) leak]
    (unsafe
      (probe-reg (ptr-addr-of slot))))
  (with-scratch
    (let
      [f (mkf)]
      (unsafe
        (f (cast 1 : i32)))))
  0)