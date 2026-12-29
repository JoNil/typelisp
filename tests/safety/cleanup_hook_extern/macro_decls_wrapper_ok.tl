;; A macro-made struct may name a same-module unsafe define wrapper as its
;; :cleanup hook (#12885).
(unsafe
  (extern (c-close [x : i64]) : unit (:symbol "tl_arena_poison_enable")))

(unsafe
  (define (close [x : i64]) : unit
    (unsafe
      (c-close x))))

(defmacro (make-handle) : Decls
  `(begin
    (defstruct MHandle
      (:cleanup close-mhandle)
      (fd i64 (:cleanup close)))))

(make-handle)

(define (main) : i64
  (let
    [h : MHandle (MHandle 42)]
    [v : i64 h.fd]
    (close-mhandle h)
    v))