;; C281 review probe p05: a function stored into extern data; must stay E0205.
(defstruct Hooks
  (on-step (MutPtr (-> i64 i64))))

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

(extern hooks (:symbol "probe_hooks") : Hooks)

(define (main) : i64
  (let
    [slot : (-> i64 i64) leak]
    (set!
      hooks
      (Hooks
        (unsafe
          (ptr-addr-of slot)))))
  (with-scratch (go (mkf)))
  0)