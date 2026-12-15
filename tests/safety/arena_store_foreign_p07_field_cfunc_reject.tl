;; C281 review probe p07: a function passed to a C function pointer held in a
;; struct field; must stay E0205.
(import stdlib.string)

(define leaked : String
  "")

(define (leak [x : i64]) : i64
  (set! leaked (string.append "leak-" "x"))
  x)

(define (go [f : (CFunc non-null (-> i32 i32))]) : i32
  (f (cast 1 : i32)))

(define (mkf) : (CFunc non-null (-> i32 i32))
  (c-fn-check (ptr-null : (CFunc nullable (-> i32 i32)))))

(defstruct Api
  (reg (CFunc non-null (-> (MutPtr (-> i64 i64)) i32))))

(define (register [api : Api]) : i32
  (let
    [slot : (-> i64 i64) leak]
    (api.reg
      (unsafe
        (ptr-addr-of slot)))))

(define (main) : i64
  (let
    [api : Api
      (Api
        (c-fn-check
          (ptr-null : (CFunc nullable (-> (MutPtr (-> i64 i64)) i32)))))]
    (register api)
    (with-scratch (go (mkf)))
    0))