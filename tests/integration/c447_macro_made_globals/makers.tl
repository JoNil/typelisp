;; Templates whose names are this module's own, imported and inferred ones.
(import other.h as renamed)
(import other.*)

(define (helper [n : i64]) : i64
  (+ n 1))
(define seed
  (helper 2))
(define late-seed
  (lambda ([n : i64])
    (+ n (tail 0))))
(define tail
  (lambda ([n : i64])
    (+ n 1)))

(defmacro (make [name : Expr] [value : Expr]) : Decls
  `(begin
    (define ,name
      (+
        (+ (helper ,value) seed)
        (+ (renamed 1) (+ (star-fn 1) (late-seed 0)))))))

(defmacro (family [T : type]) : Module
  `(module family
    (define (own [n : ,T]) : ,T
      n)
    (define start
      (helper 20))
    (define value
      (own start))
    (define (get) : ,T
      value)))
