;; A named C-ABI extern taking a C function pointer called inside `unsafe` under
;; `with-scratch` while a leaker reaches foreign code stays rejected with E0205.
(import stdlib.string)

(define leaked : String
  "")

(define (leak [x : i64]) : i64
  (set! leaked (string.append "leak-" "cfn"))
  x)

(define (stash) : u64
  (unsafe
    (cast leak : u64)))

(define (mkf) : (CFunc non-null (-> i64 i64))
  (c-fn-check (ptr-null : (CFunc nullable (-> i64 i64)))))

(unsafe
  (extern (ext-run [cb : (CFunc non-null (-> i64 i64))]) : i64 (:abi c)))

(define (main) : i64
  (stash)
  (with-scratch
    (let
      [f (mkf)]
      (unsafe
        (ext-run f))))
  0)