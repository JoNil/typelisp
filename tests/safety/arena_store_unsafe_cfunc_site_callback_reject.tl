;; A leaking callback handed to an extern-data C function pointer called inside
;; `unsafe` under `with-scratch` stays rejected with E0205.
(import stdlib.string)

(define leaked : String
  "")

(define (leak [x : i64]) : i64
  (set! leaked (string.append "leak-" "x"))
  x)

(unsafe
  (extern cbx (:symbol "probe_cbx") : (CFunc
    non-null
    (-> (MutPtr (-> i64 i64)) i32))))

(define (main) : i64
  (with-scratch
    (let
      [slot : (-> i64 i64) leak]
      (unsafe
        (cbx (ptr-addr-of slot)))))
  0)