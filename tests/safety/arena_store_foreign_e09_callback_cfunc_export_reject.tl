;; C281 probe e09: a callback-taking C function pointer may call a leaking C
;; export; must stay E0205.
(import stdlib.string)

(define leaked : String
  "")

(define (leak [x : i64])
  (:export-symbol "tl_probe_leak_cb") : i64
  (set! leaked (string.append "leak-" "x"))
  x)

(define (quiet [x : i64]) : i64
  x)

(define (go [f : (CFunc non-null (-> (MutPtr (-> i64 i64)) i64))]) : i64
  (let
    [slot : (-> i64 i64) quiet]
    (f
      (unsafe
        (ptr-addr-of slot)))))

(define (main) : i64
  (let
    [f : (CFunc non-null (-> (MutPtr (-> i64 i64)) i64))
      (c-fn-check (ptr-null : (CFunc nullable (-> (MutPtr (-> i64 i64)) i64))))]
    (with-scratch (go f))
    0))