;; A match binding of a copyable value keeps the value it had when it was bound
;; (#11763): a later write of the matched variable does not change it, and a
;; write of the binding does not change the matched variable. A binding through
;; a reference follows the reference.
(import stdlib.string)
(import stdlib.test)

(defstruct One
  (x i64))

(defstruct Float
  (x f64))

(defstruct Narrow
  (x i32))

(defstruct Two
  (x i64)
  (y i64))

(defstruct Outer
  (one One))

(defstruct Wide
  (a i64)
  (b i64)
  (c i64))

(defenum Cell
  (Empty)
  (Full i64))

(defstruct Held
  (cell Cell))

(defmacro (bound-then [value : Expr] [effect : Expr]) : Expr
  `(match ,value
    [bound
      (begin
        ,effect
        bound)]))

(define (poke! [one : (&mut One)])
  (:cold) : unit
  (set! one.x 99))

(define (first)
  (:cold) : i64
  1)

(define (second)
  (:cold) : i64
  2)

(define (field-set [one : One])
  (:cold) : i64
  (let
    [p : One one]
    (match p
      [(One x)
        (set! p.x 99)
        x])))

(define (whole-set [one : One])
  (:cold) : i64
  (let
    [p : One one]
    (match p
      [(One x)
        (set! p (One 99))
        x])))

(define (param-set [p : One])
  (:cold) : i64
  (match p
    [(One x)
      (set! p.x 99)
      x]))

(define (borrow-set [one : One])
  (:cold) : i64
  (let
    [p : One one]
    (match p
      [(One x)
        (poke! (&mut p))
        x])))

(define (address-set [one : One])
  (:cold) : i64
  (let
    [p : One one]
    (match p
      [(One x)
        (unsafe
          (ptr-write! (ptr-cast (ptr-addr-of p) : (MutPtr i64)) 99))
        x])))

(define (replace-set [one : One])
  (:cold) : i64
  (let
    [p : One one]
    (match p
      [(One x)
        (let
          [old : One (replace! p (One 99))]
          (+ (* 100 x) old.x))])))

(define (binding-set [one : One])
  (:cold) : i64
  (let
    [p : One one]
    (match p
      [(One x)
        (set! x 99)
        p.x])))

(define (fields-set [one : One])
  (:cold) : i64
  (let
    [p : One one]
    (match p
      [(fields [y x])
        (set! p.x 99)
        y])))

(define (nested-set [one : One])
  (:cold) : i64
  (let
    [p : Outer (Outer one)]
    (match p
      [(Outer (One x))
        (set! p.one.x 99)
        x])))

(define (struct-binder [one : One])
  (:cold) : i64
  (let
    [p : One one]
    (match p
      [q
        (set! p.x 99)
        q.x])))

(define (two-word-binder [a : i64])
  (:cold) : i64
  (let
    [p : Two (Two a 1)]
    (match p
      [q
        (set! p.x 99)
        (set! p.y 7)
        (+ q.x q.y)])))

(define (wide-binder [a : i64])
  (:cold) : i64
  (let
    [p : Wide (Wide a 1 2)]
    (match p
      [q
        (set! p.a 99)
        (set! p.c 7)
        (+ q.a (+ q.b q.c))])))

(define (float-set [value : f64])
  (:cold) : f64
  (let
    [p : Float (Float value)]
    (match p
      [(Float x)
        (set! p.x 99.0)
        x])))

(define (narrow-set [value : i32])
  (:cold) : i32
  (let
    [p : Narrow (Narrow value)]
    (match p
      [(Narrow x)
        (set! p.x (cast 99 : i32))
        x])))

(define (scalar-binder [a : i64])
  (:cold) : i64
  (let
    [p : i64 a]
    (match p
      [0 1]
      [x
        (set! p 99)
        x])))

(define (bool-binder [a : bool])
  (:cold) : i64
  (let
    [p : bool a]
    (match p
      [x
        (set! p false)
        (if x
          42
          99)])))

(define (string-binder [text : String])
  (:cold) : i64
  (let
    [p : String text]
    (match p
      [x
        (set! p "longer text")
        (string.string-length x)])))

(define (box-binder [a : i64])
  (:cold) : i64
  (let
    [p : (Box i64) (box a)]
    (match p
      [x
        (set! p (box 99))
        (deref x)])))

(define (function-binder)
  (:cold) : i64
  (let
    [f first]
    (match f
      [g
        (set! f second)
        (+ (* 10 (g)) (f))])))

(define (reference-binder [a : (& r i64)] [b : (& r i64)])
  (:cold) : i64
  (let
    [p a]
    (match p
      [x
        (set! p b)
        (+ (* 100 (deref x)) (deref p))])))

(define (tuple-set [a : i64])
  (:cold) : i64
  (let
    [p : (Tuple i64 i64) (tuple a 1)]
    (match p
      [(tuple x y)
        (set! p (tuple 99 7))
        (+ x y)])))

(define (array-element-set [a : i64])
  (:cold) : i64
  (let
    [p : (Array i64 1) (array a)]
    (match p
      [(array x)
        (set! (array-ref p 0) 99)
        x])))

(define (enum-set [a : i64])
  (:cold) : i64
  (let
    [p : Cell (Cell.Full a)]
    (match p
      [(Full x)
        (set! p (Cell.Full 99))
        x]
      [(Empty) 0])))

(define (enum-field-set [a : i64])
  (:cold) : i64
  (let
    [p : Held (Held (Cell.Full a))]
    (match p
      [(Held cell)
        (set! p.cell (Cell.Full 99))
        (match cell
          [(Full x) x]
          [(Empty) 0])])))

(define (block-scrutinee [one : One])
  (:cold) : i64
  (let
    [p : One one]
    (match (begin
      unit
      p)
      [(One x)
        (set! p.x 99)
        x])))

(define (branch-scrutinee [one : One])
  (:cold) : i64
  (let
    [p : One one]
    (match (if (> p.x 0)
      p
      (One 1))
      [(One x)
        (set! p.x 99)
        x])))

;; Each name in a chain of bindings of one value is written after all are bound.
(define (chain [one : One])
  (:cold) : i64
  (let
    [p : One one]
    (match p
      [q
        (match q
          [(One x)
            (match x
              [y
                (set! p.x 5)
                (set! q.x 6)
                (set! x 7)
                (+ (* 1000 p.x) (+ (* 100 q.x) (+ (* 10 x) y)))])])])))

(define (previous-value [limit : i64])
  (:cold) : i64
  (let
    [p : One (One 0)]
    [previous : i64 0]
    (while (< p.x limit)
      (match p
        [(One x)
          (set! p (One (+ x 1)))
          (set! previous x)]))
    previous))

(define (inner-loop [a : i64])
  (:cold) : i64
  (let
    [p : i64 a]
    [last : i64 0]
    (match p
      [x
        (while (< p 99)
          (set! last x)
          (+= p 1))
        last])))

(define (lambda-param [one : One])
  (:cold) : i64
  (let
    [f
      (lambda ([p : One]) : i64
        (match p
          [(One x)
            (set! p.x 99)
            x]))]
    (f one)))

(define (lambda-capture [one : One])
  (:cold) : i64
  (let
    [p : One one]
    (match p
      [(One x)
        (let
          [f
            (lambda () : i64
              x)]
          (set! p.x 99)
          (f))])))

(define (macro-value [a : i64])
  (:cold) : i64
  (let
    [p : i64 a]
    (bound-then p (set! p 99))))

(define (add [a : i64] [b : i64])
  (:cold) : i64
  (+ a b))

(define (argument [one : One])
  (:cold) : i64
  (let
    [p : One one]
    (add
      (match p
        [(One x) x])
      (begin
        (set! p.x 99)
        0))))

;; `p` refers to `one`, so a write through `p` is seen by a read through it, and
;; the bound copy of the field is not changed.
(define (through-reference [p : (&mut One)])
  (:cold) : i64
  (match (deref p)
    [(One x)
      (set! p.x 99)
      (+ (* 100 x) p.x)]))

(define (reference-follows [two : (& Two)])
  (:cold) : i64
  (match two
    [q (+ q.x q.y)]))

(define (main) : i64
  (test.assert-i64-eq (field-set (One 42)) 42 "field-set")
  (test.assert-i64-eq (whole-set (One 42)) 42 "whole-set")
  (test.assert-i64-eq (param-set (One 42)) 42 "param-set")
  (test.assert-i64-eq (borrow-set (One 42)) 42 "borrow-set")
  (test.assert-i64-eq (address-set (One 42)) 42 "address-set")
  (test.assert-i64-eq (replace-set (One 42)) 4242 "replace-set")
  (test.assert-i64-eq (binding-set (One 42)) 42 "binding-set")
  (test.assert-i64-eq (fields-set (One 42)) 42 "fields-set")
  (test.assert-i64-eq (nested-set (One 42)) 42 "nested-set")
  (test.assert-i64-eq (struct-binder (One 42)) 42 "struct-binder")
  (test.assert-i64-eq (two-word-binder 42) 43 "two-word-binder")
  (test.assert-i64-eq (wide-binder 42) 45 "wide-binder")
  (test.assert-f64-eq (float-set 42.0) 42.0 "float-set")
  (test.assert-i64-eq (cast (narrow-set (cast 42 : i32)) : i64) 42 "narrow-set")
  (test.assert-i64-eq (scalar-binder 42) 42 "scalar-binder")
  (test.assert-i64-eq (bool-binder true) 42 "bool-binder")
  (test.assert-i64-eq (string-binder "abc") 3 "string-binder")
  (test.assert-i64-eq (box-binder 42) 42 "box-binder")
  (test.assert-i64-eq (function-binder) 12 "function-binder")
  (let
    [a : i64 4]
    [b : i64 7]
    (test.assert-i64-eq (reference-binder (& a) (& b)) 407 "reference-binder"))
  (test.assert-i64-eq (tuple-set 42) 43 "tuple-set")
  (test.assert-i64-eq (array-element-set 42) 42 "array-element-set")
  (test.assert-i64-eq (enum-set 42) 42 "enum-set")
  (test.assert-i64-eq (enum-field-set 42) 42 "enum-field-set")
  (test.assert-i64-eq (block-scrutinee (One 42)) 42 "block-scrutinee")
  (test.assert-i64-eq (branch-scrutinee (One 42)) 42 "branch-scrutinee")
  (test.assert-i64-eq (chain (One 4)) 5674 "chain")
  (test.assert-i64-eq (previous-value 43) 42 "previous-value")
  (test.assert-i64-eq (inner-loop 42) 42 "inner-loop")
  (test.assert-i64-eq (lambda-param (One 42)) 42 "lambda-param")
  (test.assert-i64-eq (lambda-capture (One 42)) 42 "lambda-capture")
  (test.assert-i64-eq (macro-value 42) 42 "macro-value")
  (test.assert-i64-eq (argument (One 42)) 42 "argument")
  (let
    [one : One (One 42)]
    [two : Two (Two 1 2)]
    (test.assert-i64-eq (through-reference (&mut one)) 4299 "through-reference")
    (test.assert-i64-eq one.x 99 "through-reference write")
    (set! two.x 5)
    (test.assert-i64-eq (reference-follows (& two)) 7 "reference-follows"))
  42)