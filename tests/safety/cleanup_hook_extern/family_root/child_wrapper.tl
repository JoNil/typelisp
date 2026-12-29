(module family_root.child_wrapper)

(import family_root)

(defstruct ChildHandle
  (:cleanup close-child)
  (fd i64 (:cleanup family_root/fn-close)))

(define (make-child [fd : i64]) : ChildHandle
  (ChildHandle fd))