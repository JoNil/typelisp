;; A function passed as a C varargs argument inside `unsafe` stays rejected
;; with E0205 when foreign code is called under `with-scratch`.
(import stdlib.string)

(define leaked : String
  "")

(define (leak [x : i64]) : i64
  (set! leaked (string.append "leak-" "x"))
  x)

(define (go [f : (CFunc non-null (-> i32 i32))]) : i32
  (unsafe
    (f (cast 1 : i32))))

(define (mkf) : (CFunc non-null (-> i32 i32))
  (c-fn-check (ptr-null : (CFunc nullable (-> i32 i32)))))

(unsafe
  (extern (probe-printf [fmt : (Ptr u8)] ...) : i32 (:symbol "printf")))

(define (stash) : unit
  (let
    [slot : (-> i64 i64) leak]
    (unsafe
      (probe-printf (ptr-null : (Ptr u8)) (ptr-addr-of slot))))
  unit)

(define (main) : i64
  (stash)
  (with-scratch (go (mkf)))
  0)