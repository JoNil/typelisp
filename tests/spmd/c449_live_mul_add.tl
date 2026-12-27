(import stdlib.iterator)
(import stdlib.math)

;; `a * b + c` with the result in the place of each operand, each operand read
;; again behind it, and between more live floats than there are registers, so
;; that operands also come from the frame. `exact-*` runs the same steps on the
;; integer implementation. Exits 42.
(defmacro (steps [mul-add : Expr] [p : Expr] [x : Expr] [y : Expr] [z : Expr]) : Expr
  `(let
    [v0 (array-ref ,p 0)]
    [v1 (array-ref ,p 1)]
    [v2 (array-ref ,p 2)]
    [v3 (array-ref ,p 3)]
    [v4 (array-ref ,p 4)]
    [v5 (array-ref ,p 5)]
    [v6 (array-ref ,p 6)]
    [v7 (array-ref ,p 7)]
    [v8 (array-ref ,p 8)]
    [v9 (array-ref ,p 9)]
    [v10 (array-ref ,p 10)]
    [v11 (array-ref ,p 11)]
    [v12 (array-ref ,p 12)]
    [v13 (array-ref ,p 13)]
    [v14 (array-ref ,p 14)]
    [v15 (array-ref ,p 15)]
    [v16 (array-ref ,p 16)]
    [v17 (array-ref ,p 17)]
    [a ,x]
    [b ,y]
    [c ,z]
    (set! (array-ref ,p 0) v1)
    (set! (array-ref ,p 1) v2)
    (set! (array-ref ,p 2) v3)
    (set! (array-ref ,p 3) v4)
    (set! (array-ref ,p 4) v5)
    (set! (array-ref ,p 5) v6)
    (set! (array-ref ,p 6) v7)
    (set! (array-ref ,p 7) v8)
    (set! (array-ref ,p 8) v9)
    (set! (array-ref ,p 9) v10)
    (set! (array-ref ,p 10) v11)
    (set! (array-ref ,p 11) v12)
    (set! (array-ref ,p 12) v13)
    (set! (array-ref ,p 13) v14)
    (set! (array-ref ,p 14) v15)
    (set! (array-ref ,p 15) v16)
    (set! (array-ref ,p 16) v17)
    (set! (array-ref ,p 17) v0)
    (set! a (,mul-add a b c))
    (set! b (,mul-add a b c))
    (set! c (,mul-add a b c))
    (let
      [d (,mul-add c a b)]
      [e (,mul-add b c (array-ref ,p 0))]
      [g (,mul-add (array-ref ,p 1) a b)]
      (set! a (,mul-add a a d))
      (set! b (,mul-add e b b))
      (set! c (,mul-add g d c)))
    (set! a (,mul-add v0 a v1))
    (set! b (,mul-add b v2 a))
    (set! c (,mul-add v4 v7 c))
    (set! a (,mul-add v3 a v4))
    (set! b (,mul-add b v5 a))
    (set! c (,mul-add v7 v10 c))
    (set! a (,mul-add v6 a v7))
    (set! b (,mul-add b v8 a))
    (set! c (,mul-add v10 v13 c))
    (set! a (,mul-add v9 a v10))
    (set! b (,mul-add b v11 a))
    (set! c (,mul-add v13 v16 c))
    (set! a (,mul-add v12 a v13))
    (set! b (,mul-add b v14 a))
    (set! c (,mul-add v16 v1 c))
    (set! a (,mul-add v15 a v16))
    (set! b (,mul-add b v17 a))
    (set! c (,mul-add v1 v4 c))
    (- (- a b) c)))

(defmacro (define-kernels
  [fused : Expr]
  [exact : Expr]
  [check : Expr]
  [mul-add : Expr]
  [mul-add-exact : Expr]
  [bits : Expr]
  [ty : type]) : Decls
  `(begin
    (define (,fused [p : (&mut (Array ,ty 18))] [x : ,ty] [y : ,ty] [z : ,ty]) : ,ty
      (steps ,mul-add p x y z))
    (define (,exact [p : (&mut (Array ,ty 18))] [x : ,ty] [y : ,ty] [z : ,ty])
      (:cold) : ,ty
      (steps ,mul-add-exact p x y z))
    (define (,check)
      (:cold) : bool
      (for [s (iterator.range 0 64)]
        (let
          [p : (Array ,ty 18) (make-array ,ty 18)]
          [q : (Array ,ty 18) (make-array ,ty 18)]
          [x : ,ty (/ (cast (- (* s 37) 900) : ,ty) (cast 512.0 : ,ty))]
          [y : ,ty (/ (cast (- 700 (* s 29)) : ,ty) (cast 768.0 : ,ty))]
          [z : ,ty (/ (cast (+ s 1) : ,ty) (cast 33.0 : ,ty))]
          (for [i (iterator.range 0 18)]
            (let
              [v : ,ty
                (/ (cast (- (* (+ i 3) (+ s 5)) 200) : ,ty) (cast 321.0 : ,ty))]
              (set! (array-ref p i) v)
              (set! (array-ref q i) v)))
          (unless
            (= (,bits (,fused (&mut p) x y z)) (,bits (,exact (&mut q) x y z)))
            (return false))))
      true)))

(define-kernels
  fused-f64
  exact-f64
  f64-ok?
  math.f64-mul-add
  math.f64-mul-add-exact
  math.f64-to-bits
  f64)

(define-kernels
  fused-f32
  exact-f32
  f32-ok?
  math.f32-mul-add
  math.f32-mul-add-exact
  math.f32-to-bits
  f32)

(define (main) : i64
  (cond [(not (f64-ok?)) 1] [(not (f32-ok?)) 2] [else 42]))