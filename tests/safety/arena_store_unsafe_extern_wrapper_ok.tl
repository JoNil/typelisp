;; Calling an ordinary TypeLisp helper inside `unsafe` under `with-scratch`
;; keeps the arena-store exemption even when the helper calls an extern, a
;; C function pointer, or stores into a global.
(import stdlib.string)

(define leaked : String
  "")

(define (leak [x : i64]) : i64
  (set! leaked (string.append "leak-" "wrap"))
  x)

(define (stash) : u64
  (unsafe
    (cast leak : u64)))

(define (mkf) : (CFunc non-null (-> i64 i64))
  (c-fn-check (ptr-null : (CFunc nullable (-> i64 i64)))))

(unsafe
  (extern cb (:symbol "probe_cb") : (CFunc non-null (-> i32 i32))))

(unsafe
  (extern (ext-run [cb : (CFunc non-null (-> i64 i64))]) : i64 (:abi c)))

(define (wrap-cfunc) : i32
  (unsafe
    (cb (cast 1 : i32))))

(define (wrap-c-extern [f : (CFunc non-null (-> i64 i64))]) : i64
  (unsafe
    (ext-run f)))

(define (wrap-helper [x : i64]) : i64
  (leak x))

(define (main) : i64
  (stash)
  (let
    [f (mkf)]
    (with-scratch
      (unsafe
        (wrap-cfunc))
      (unsafe
        (wrap-c-extern f))
      (unsafe
        (wrap-helper 1))))
  0)