;; C292 control: a callback that stores nothing, handed to a C function
;; pointer called directly inside `with-scratch`; admitted.
(import stdlib.string)

(define leaked : String
  "")

(define (leak [x : i64]) : i64
  (set! leaked (string.append "leak-" "x"))
  x)

(define (pure [x : i64]) : i64
  (+ x 1))

(unsafe
  (extern cbx (:symbol "probe_cbx") : (CFunc
    non-null
    (-> (MutPtr (-> i64 i64)) i32))))

(define (main) : i64
  (with-scratch
    (let
      [slot : (-> i64 i64) pure]
      ((unsafe
          cbx)
        (unsafe
          (ptr-addr-of slot)))))
  0)