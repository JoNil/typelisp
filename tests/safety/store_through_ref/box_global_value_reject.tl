(defstruct S
  (x i64))

(define gb : (Box S)
  (box (S 1)))

(define (rebind!) : i64
  (set! gb (box (S 2)))
  9)

(define (main) : i64
  (set! (deref gb).x (rebind!))
  (deref gb).x)