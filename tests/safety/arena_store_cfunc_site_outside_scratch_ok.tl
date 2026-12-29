;; C292 control: a leaking callback handed to a C function pointer outside
;; any arena scope; admitted.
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
  (let
    [slot : (-> i64 i64) leak]
    ((unsafe
        cbx)
      (unsafe
        (ptr-addr-of slot))))
  0)