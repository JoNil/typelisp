;; A wrapped `(unsafe (extern ... ...))` C varargs declaration resolves its
;; CVarargsOpen ABI cleanly and typechecks variadic calls inside `unsafe`.
(unsafe
  (extern (vfn [x : i64] ...) : i64 (:symbol "probe_vfn")))

(define (main) : i64
  (unsafe
    (vfn 1 2 3)))