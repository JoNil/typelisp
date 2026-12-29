;; #12870 safe twin: `__tl_array-push!` inside `in-arena` over a global's handle
;; is accepted inside `with-scratch` and `with-escape` over an unescaped local
;; `arena.make` owner.
(import stdlib.arena)

(define global-arena : arena.Arena
  (arena.make))
(define gvec : (__tl_dyn-array i64)
  (__tl_make-array i64 0))
(define gstrs : (__tl_dyn-array String)
  (__tl_make-array String 0))

(define (hide-i64) : unit
  (in-arena global-arena (__tl_array-push! gvec 11111111)))

(define (hide-lit) : unit
  (in-arena global-arena (__tl_array-push! gstrs "literal")))

(define (hide-ref [v : (&mut (__tl_dyn-array i64))]) : unit
  (in-arena global-arena (__tl_array-push! (deref v) 22222222)))

(define (main) : i64
  (let
    [local (arena.make)]
    (with-escape
      local
      (begin
        (hide-i64)
        (hide-lit)
        (hide-ref (&mut gvec))))
    (with-scratch
      (begin
        (hide-i64)
        (hide-lit)
        (hide-ref (&mut gvec))))
    (arena.destroy-safe! local)
    (+ (array-length gvec) (array-length gstrs))))