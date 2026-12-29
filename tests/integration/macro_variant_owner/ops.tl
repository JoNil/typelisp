;; A macro's `Op.A` is this module's variant wherever the macro expands. Each
;; local below is spelled like the head of the template's dotted name, and the
;; entry modules declare the same enums with the variants in another order.
(import stdlib.string)
(import stdlib.iterator)
(import stdlib.option)
(import (option.option i64) as opt)
(import far)
(import far.Far as Q)

(defenum Op
  (A i64)
  (B String)
  (C))

(defstruct Holder
  (op Op)
  (n i64))

(defenum Outer
  (Bare)
  (Wrap Op))

(defstruct Maker
  (A (-> i64 Op))
  (C Op))

(defmacro (mk-a) : Expr
  `(Op.A 3))

(defmacro (mk-c) : Expr
  `Op.C)

(defmacro (mk-q) : Expr
  `(Q.X 4))

(defmacro (mk-some) : Expr
  `(opt.Some 8))

(defmacro (mk-none) : Expr
  `opt.None)

(define (score [o : Op]) : i64
  (match o
    [(A x) x]
    [(B s) (+ (string-length s) 100)]
    [(C) 7]))

;; lint-allow: local-name-case -- shadows the enum
(define (untyped-let [Op : i64]) : i64
  (let
    [v (mk-a)]
    (+ (score v) Op)))

;; lint-allow: local-name-case -- shadows the enum
(define (untyped-let-nullary [Op : i64]) : i64
  (let
    [v (mk-c)]
    (+ (score v) Op)))

;; lint-allow: local-name-case -- shadows the enum
(define (untyped-if [Op : i64]) : i64
  (let
    [v
      (if (= Op 0)
        (mk-a)
        (mk-c))]
    (score v)))

;; lint-allow: local-name-case -- shadows the enum
(define (argument [Op : i64]) : i64
  (+ (score (mk-a)) (* 10 (score (mk-c))) Op))

;; lint-allow: local-name-case -- shadows the enum
(define (returned [Op : i64]) : Op
  (if (= Op 0)
    (mk-a)
    (mk-c)))

;; lint-allow: local-name-case -- shadows the enum
(define (field [Op : i64]) : i64
  (let
    [a (Holder (mk-a) Op)]
    [c (Holder (mk-c) Op)]
    (+ (score a.op) (* 10 (score c.op)))))

;; lint-allow: local-name-case -- shadows the enum
(define (nested [Op : i64]) : i64
  (let
    [w (Outer.Wrap (mk-a))]
    (match w
      [(Wrap o) (+ (score o) Op)]
      [(Bare) 50])))

;; lint-allow: local-name-case -- shadows the enum
(define (scrutinee [Op : i64]) : i64
  (match (mk-a)
    [(A x) (+ x Op)]
    [(B _) 60]
    [(C) 61]))

;; lint-allow: local-name-case -- shadows the enum
(define (scrutinee-nullary [Op : i64]) : i64
  (match (mk-c)
    [(A x) (+ x Op)]
    [(B _) 60]
    [(C) 7]))

(define (under-let) : i64
  (let
    ;; lint-allow: local-name-case -- shadows the enum
    [Op : i64 0]
    [v (mk-a)]
    (+ (score v) Op)))

(define (under-binder [o : Op]) : i64
  (match o
    ;; lint-allow: local-name-case -- shadows the enum
    [(A Op)
      (let
        [v (mk-a)]
        (+ (score v) Op))]
    [_ 70]))

(define (under-lambda) : i64
  (let
    [f
      ;; lint-allow: local-name-case -- shadows the enum
      (lambda ([Op : i64]) : i64
        (let
          [v (mk-a)]
          (+ (score v) Op)))]
    (f 0)))

(define (under-for) : i64
  (let
    [total : i64 0]
    (for [Op (iterator.range 0 2)]
      (let
        [a (mk-a)]
        [c (mk-c)]
        (+= total (+ (score a) (score c) Op))))
    total))

(define (under-foreach) : i64
  (let
    [out : (Array i64 4) (array 0 0 0 0)]
    (foreach
      ;; lint-allow: local-name-case -- shadows the enum
      ([Op : i64 0 4])
      (let
        [v (mk-a)]
        (set!
          (array-ref out Op)
          (+
            Op
            (match v
              [(A x) x]
              [(B _) 80]
              [(C) 81])))))
    (+ (array-ref out 0) (array-ref out 3))))

(define (generated-enum [opt : i64]) : i64
  (let
    [some (mk-some)]
    [none (mk-none)]
    (+
      (match some
        [(Some x) (+ x opt)]
        [(None) 92])
      (match none
        [(Some _) 93]
        [(None) 1]))))

;; lint-allow: local-name-case -- shadows the enum
(define (third-module [Op : i64] [Far : i64]) : i64
  (let
    [o (far.mk-op)]
    [f (far.mk-far)]
    (+ (far.op-score o) (* 10 (far.far-score f)) Op Far)))

;; lint-allow: local-name-case -- shadows the enum
(define (named-import [Q : i64]) : i64
  (let
    [v (mk-q)]
    (+ (far.far-score v) Q)))

(define (make-b [_ : i64]) : Op
  (Op.B "xy"))

;; A dotted name the user writes under a local is a projection of that local.
;; lint-allow: local-name-case -- shadows the enum
(define (projection [Op : Maker]) : i64
  (let
    [v (Op.A 1)]
    [c Op.C]
    (+ (score v) (score c) (score (Op.A 1)))))

;; 42, or the number of the first wrong form.
(define (run) : i64
  (cond
    [(!= (untyped-let 0) 3) 1]
    [(!= (untyped-let-nullary 0) 7) 2]
    [(!= (untyped-if 0) 3) 3]
    [(!= (untyped-if 1) 7) 4]
    [(!= (argument 0) 73) 5]
    [(!= (score (returned 0)) 3) 6]
    [(!= (score (returned 1)) 7) 7]
    [(!= (field 0) 73) 8]
    [(!= (nested 0) 3) 9]
    [(!= (scrutinee 0) 3) 10]
    [(!= (scrutinee-nullary 0) 7) 11]
    [(!= (under-let) 3) 12]
    [(!= (under-binder (Op.A 0)) 3) 13]
    [(!= (under-lambda) 3) 14]
    [(!= (under-for) 21) 15]
    [(!= (under-foreach) 9) 16]
    [(!= (generated-enum 0) 9) 17]
    [(!= (third-module 0 0) 65) 18]
    [(!= (named-import 0) 4) 19]
    [(!= (projection (Maker make-b (Op.A 9))) 213) 20]
    [else 42]))