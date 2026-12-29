;; An unsafe define wrapper of the type's own module family is accepted as a
;; :cleanup hook, and building the struct inside the family stays safe (#12885).
(import family_root as root)
(import family_root.child_wrapper as child)

(define (main) : i64
  (let
    [w : root.WrappedHandle (root.make-wrapped 20)]
    [c : child.ChildHandle (child.make-child 22)]
    [a : i64 w.fd]
    [b : i64 c.fd]
    (root.close-wrapped w)
    (child.close-child c)
    (+ a b)))