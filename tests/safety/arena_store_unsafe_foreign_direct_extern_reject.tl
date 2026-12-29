;; A leaking callback handed to a direct C-ABI extern inside `unsafe` under
;; `with-scratch` stays rejected with E0205.
(import stdlib.string)

(define leaked : String
  "")

(define (leak [x : i64]) : i64
  (set! leaked (string.append "leak-" "cb"))
  x)

(unsafe
  (extern (apply-cb [f : (MutPtr (-> i64 i64))]) : i64 (:abi c)))

(define (main) : i64
  (with-scratch
    (let
      [slot : (-> i64 i64) leak]
      (unsafe
        (apply-cb (ptr-addr-of slot)))))
  0)