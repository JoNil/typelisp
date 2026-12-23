;; #12788: a macro may use one operand of its caller several times, and each use
;; is an expression of its own: here `g.m` is a value moved into `u` in one use
;; and a view in the other. A fact about one use must not hold for the other.
(import stdlib.comptime)

(defstruct M
  (a i64)
  (b i64)
  (c i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (z i64))

(define (mk [n : i64]) : M
  (M n 2 3 (box n)))

(define (new-g [n : i64]) : G
  (G (mk n) 0))

;; A copy torn between two owners has an `a` and a box that differ.
(define (num [x : (& M)]) : i64
  (if (= x.a (deref x.p))
    x.a
    99))

(defmacro (bind-one [b : ExprBindingClause] [body : Expr]) : i64
  (comptime.expr-let-scope
    (comptime.expr-binding-clause-name b)
    (comptime.expr-binding-clause-init b)
    body))

;; The operand twice in a template, once in each scope.
(defmacro (view-then-value [g : Expr] [h : Expr] [k : Expr] [e : Expr]) : i64
  `(+
    (bind-one
      [,g (& ,h)]
      (let
        [u ,e]
        (num (& u))))
    (bind-one
      [,g ,k]
      (let
        [u ,e]
        (set! ,e (mk 2))
        (+ (* 10 (num (& u))) (num (& ,e)))))))

(defmacro (value-then-view [g : Expr] [h : Expr] [k : Expr] [e : Expr]) : i64
  `(+
    (bind-one
      [,g ,h]
      (let
        [u ,e]
        (set! ,e (mk 2))
        (+ (* 10 (num (& u))) (num (& ,e)))))
    (bind-one
      [,g (&mut ,k)]
      (let
        [u ,e]
        (set! u.a 5)
        (set! (deref u.p) 5)
        (num (& ,e))))))

;; The initializer of a clause twice, put in place by the macro's own code.
(defmacro (in-both-scopes
  [b1 : ExprBindingClause]
  [b2 : ExprBindingClause]
  [u : ExprBindingClause]
  [s1 : Expr]
  [s2 : Expr]) : i64
  (let
    [name (comptime.expr-binding-clause-name u)]
    [in1
      (comptime.expr-let-scope name (comptime.expr-binding-clause-init u) s1)]
    [in2
      (comptime.expr-let-scope name (comptime.expr-binding-clause-init u) s2)]
    [o1
      (comptime.expr-let-scope
        (comptime.expr-binding-clause-name b1)
        (comptime.expr-binding-clause-init b1)
        in1)]
    [o2
      (comptime.expr-let-scope
        (comptime.expr-binding-clause-name b2)
        (comptime.expr-binding-clause-init b2)
        in2)]
    `(+ ,o1 ,o2)))

;; The operand twice as the scrutinee of a `match`.
(defmacro (matched-twice
  [b1 : ExprBindingClause]
  [b2 : ExprBindingClause]
  [i : Expr]) : i64
  (let
    [o1
      (comptime.expr-let-scope
        (comptime.expr-binding-clause-name b1)
        (comptime.expr-binding-clause-init b1)
        `(match ,i
          [(M _ _ _ p) (deref p)]))]
    [o2
      (comptime.expr-let-scope
        (comptime.expr-binding-clause-name b2)
        (comptime.expr-binding-clause-init b2)
        `(match ,i
          [(M _ _ _ p)
            (begin
              (set! ,i (mk 2))
              (+ (* 10 (deref p)) (num (& ,i))))]))]
    `(+ ,o1 ,o2)))

;; The operand used twice is itself a macro call.
(defmacro (same [e : Expr]) : Expr
  e)

(define (through-view) : i64
  (let
    [h (new-g 1)]
    [k (new-g 1)]
    (view-then-value g h k g.m)))

(define (through-value) : i64
  (let
    [h (new-g 1)]
    [k (new-g 1)]
    (value-then-view g h k g.m)))

(define (through-macro) : i64
  (let
    [h (new-g 1)]
    [k (new-g 1)]
    (view-then-value g h k (same g.m))))

(define (clause-view) : i64
  (let
    [h (new-g 1)]
    (in-both-scopes
      [g (& h)]
      [g h]
      [u g.m]
      (num (& u))
      (begin
        (set! g.m (mk 2))
        (+ (* 10 (num (& u))) (num (& g.m)))))))

(define (clause-value) : i64
  (let
    [h (new-g 1)]
    [k (new-g 1)]
    (in-both-scopes
      [g h]
      [g (& k)]
      [u g.m]
      (begin
        (set! g.m (mk 2))
        (+ (* 10 (num (& u))) (num (& g.m))))
      (num (& u)))))

(define (clause-written) : i64
  (let
    [h (new-g 1)]
    [k (new-g 1)]
    (in-both-scopes
      [g h]
      [g (&mut k)]
      [u g.m]
      (begin
        (set! g.m (mk 2))
        (+ (* 10 (num (& u))) (num (& g.m))))
      (begin
        (set! u.a 5)
        (set! (deref u.p) 5)
        (num (& g.m))))))

(define (scrutinee) : i64
  (let
    [h (new-g 1)]
    [k (new-g 1)]
    (matched-twice [g (& h)] [g k] g.m)))

;; Each use has its own type as well.
(defstruct N8
  (n u8))

(defstruct N64
  (n i64))

(defmacro (summed [g : Expr] [h : Expr] [k : Expr] [e : Expr]) : i64
  `(+
    (bind-one [,g ,h] (cast (+ ,e ,e) : i64))
    (bind-one [,g ,k] (cast (+ ,e ,e) : i64))))

(define (typed) : i64
  (summed g (N8 (cast 200 : u8)) (N64 200) g.n))

;; The instances of a generic function share what their types do not change:
;; `u` is a view of the first referent in one and a value of its own in the other.
(define (instance [comptime T : type] [g : T] [g2 : T]) : i64
  (let
    [u g.m]
    (set! u.a 5)
    (set! (deref u.p) 5)
    (set! g g2)
    (+ (num (& u)) g.z)))

(define (instance-of-reference [a : (&mut q G)] [b : (&mut q G)]) : i64
  (instance (type (&mut q G)) a b))

(define (generic-instances) : i64
  (let
    [k (new-g 1)]
    [l (new-g 2)]
    (+
      (* 10 (instance-of-reference (&mut k) (&mut l)))
      (instance (type G) (new-g 3) (new-g 4)))))

(define (main) : i64
  (cond
    [(!= (through-view) 13) 1]
    [(!= (through-value) 17) 2]
    [(!= (through-macro) 13) 3]
    [(!= (clause-view) 13) 4]
    [(!= (clause-value) 13) 5]
    [(!= (clause-written) 17) 6]
    [(!= (scrutinee) 13) 7]
    [(!= (typed) 544) 8]
    [(!= (generic-instances) 55) 9]
    [else 42]))