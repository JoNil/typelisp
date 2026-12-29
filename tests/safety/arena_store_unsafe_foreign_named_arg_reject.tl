;; A callee passing a named function to a C extern inside `unsafe` stays
;; rejected with E0205 under `with-scratch`.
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

(define (go2 [f : (CFunc non-null (-> i32 i32))] [e : (-> i64 i64)]) : i32
  (let
    [slot : (-> i64 i64) leak]
    (unsafe
      (probe-reg (ptr-addr-of slot))))
  (unsafe
    (f (cast 1 : i32))))

(define (main) : i64
  (with-scratch (go2 (mkf) leak))
  0)