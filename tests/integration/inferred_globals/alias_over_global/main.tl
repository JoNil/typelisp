;; SPEC 4.4.3: a qualified module item wins over an own global's field, also in
;; inferred global initializers and across references (#12280, #12861).
(import dep as m)

(defstruct P
  (x bool)
  (y bool)
  (r i64)
  (only i64))

(define m
  (P
    (let
      [_g
        (lambda ()
          p-y)]
      true)
    false
    64
    28))
(define p-x
  m.x)
(define p-x-ann : i64
  m.x)
(define p-y
  m.y)
(define p-r
  m.r)
(define p-only
  m.only)

(define (main) : i64
  (+ (+ p-x p-x-ann) (+ (+ p-y p-r.v) p-only)))