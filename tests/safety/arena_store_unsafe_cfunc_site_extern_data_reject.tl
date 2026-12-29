;; Extern data of C function pointer type called inside `unsafe` under
;; `with-scratch` while a leaker reaches foreign code stays rejected with E0205.
(import stdlib.string)

(define leaked : String
  "")

(define (leak [x : i64]) : i64
  (set! leaked (string.append "leak-" "x"))
  x)

(define (stash) : u64
  (unsafe
    (cast leak : u64)))

(unsafe
  (extern cb (:symbol "probe_cb") : (CFunc non-null (-> i32 i32))))

(define (main) : i64
  (stash)
  (with-scratch
    (unsafe
      (cb (cast 1 : i32))))
  0)