;; C281 review probe p05: a function stored into extern data; must stay E0205.
(defstruct Hooks
  (on-step (Box (-> i64 i64))))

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

(unsafe
  (extern hooks (:symbol "probe_hooks") : Hooks))

(define (main) : i64
  (let
    [value (Hooks (box leak))]
    (unsafe
      (set! hooks value)))
  (with-scratch (go (mkf)))
  0)