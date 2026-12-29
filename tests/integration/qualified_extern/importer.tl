;; The entry module binds both of these spellings to other modules.
(import left as tl_right)
(import tl_right as x)

(defmacro (call-x [p : Expr]) : Expr
  `((unsafe
      (x.fetch))
    ,p))

(define (check [p : (Ptr u8)]) : bool
  (and
    (=
      ((unsafe
          (tl_right.fetch))
        p)
      42)
    (=
      ((unsafe
          (x.fetch))
        p)
      1)))