;; C281 review probe v05: the callee stores its function parameter into extern
;; data; must stay E0205.
(import stdlib.string)

(define leaked : String
  "")

(define (leak [x : i64]) : i64
  (set! leaked (string.append "leak-" "x"))
  x)

(define (mkf) : (CFunc non-null (-> i32 i32))
  (c-fn-check (ptr-null : (CFunc nullable (-> i32 i32)))))

(defstruct Hooks
  (on-step (MutPtr (-> i64 i64))))

(extern hooks (:symbol "probe_hooks") : Hooks)

(define (go2 [f : (CFunc non-null (-> i32 i32))] [e : (-> i64 i64)]) : i32
  (let
    [slot : (-> i64 i64) e]
    (set!
      hooks
      (Hooks
        (unsafe
          (ptr-addr-of slot)))))
  (f (cast 1 : i32)))

(define (main) : i64
  (with-scratch (go2 (mkf) leak))
  0)