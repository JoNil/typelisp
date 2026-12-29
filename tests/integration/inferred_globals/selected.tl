;; Inferred globals over selected imports, renamed and not, in a module that is
;; not the entry. The last import follows the initializers that use it.
(import defs.count-down)
(import defs.count-down as again)
(import defs.base)
(import defs.base as renamed-base)
(import defs.Second)
(import defs.Second as produce)
(import defs.Right)
(import defs.Right as none)
(import defs.Point as Place)
(import defs.point as renamed-point)

(define called
  (count-down 1))
(define called-again
  (again 1))
(define copied
  base)
(define chained
  (+ renamed-base (- copied called)))
(define payload
  (Second 42))
(define renamed-payload
  (produce 42))
(define nullary
  Right)
(define renamed-nullary
  none)
(define place
  (Place 42))
(define field
  renamed-point.x)
(define deferred
  (lambda ([n : i64])
    (+ n shadowed)))
(define shadowed
  (let
    [deferred base]
    (+ deferred 0)))
(define function
  again)
(define nested
  (if (= called 42)
    (forward)
    0))
(define follows
  last-import)

(define (forward) : i64
  42)

(define (payload-of [choice : (& defs.Choice)]) : i64
  (match choice
    [(defs.Second n) n]
    [defs.Right 42]
    [_ 0]))

;; The number of the first wrong global, or 0.
(define (check) : i64
  (cond
    [(!= called 42) 1]
    [(!= called-again 42) 2]
    [(!= copied 42) 3]
    [(!= chained 42) 4]
    [(!= (payload-of (& payload)) 42) 5]
    [(!= (payload-of (& renamed-payload)) 42) 6]
    [(!= (payload-of (& nullary)) 42) 7]
    [(!= (payload-of (& renamed-nullary)) 42) 8]
    [(!= place.x 42) 9]
    [(!= (function 1) 42) 10]
    [(!= nested 42) 11]
    [(!= follows 42) 12]
    [(!= field 42) 13]
    [(!= (deferred 0) 42) 14]
    [else 0]))

(import defs.late as last-import)