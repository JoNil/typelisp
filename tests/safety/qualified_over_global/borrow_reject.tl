;; `m.n` is the imported module's global, which only that module may write,
;; although the own global `m` has a field `n` too (SPEC 4.4.2, 4.4.3).
(import dep as m)

(defstruct Own
  (n i64))

(define m : Own
  (Own 1))

(define (bump! [value : (&mut i64)]) : unit
  (set! (deref value) (+ (deref value) 1)))

(define (main) : i64
  (bump! (&mut m.n))
  0)