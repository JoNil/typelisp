;; #12717: a value that lives in an arena and a view of arena storage have the
;; same type, `(in a T)`. A value is its taker's own: refilling where it came
;; from, or writing it, does not show in the other. A view is the storage itself.
(import stdlib.arena)
(import stdlib.comptime)

(defstruct M
  (a i64)
  (b i64)
  (c i64)
  (p (Box i64)))

(defstruct G
  (m M)
  (n M)
  (z i64))

(defenum E
  (A M)
  (B i64 i64))

(defstruct GE
  (e E)
  (z i64))

(define (mk [n : i64]) : M
  (M n 2 3 (box n)))

(define (new-g [n : i64]) : G
  (G (mk n) (mk (+ n 1)) 0))

;; A copy torn between two owners has an `a` and a box that differ.
(define (num [x : (& M)]) : i64
  (if (= x.a (deref x.p))
    x.a
    99))

(define (end [_n : i64]) : unit
  unit)

(define (drop [_u : M]) : unit
  unit)

;; Each trip's `u` keeps its value when `w` is refilled.
(define (moved-variable [a : (& (arena.Arena x))]) : i64
  (let
    [w (in-arena a (mk 1))]
    [r : i64 0]
    [i : i64 0]
    (while (< i 2)
      (let
        [u w]
        (set! w (in-arena a (mk (+ i 2))))
        (set! r (+ (* 10 r) (num (& u)))))
      (set! i (+ i 1)))
    r))

(define (moved-field [a : (& (arena.Arena x))]) : i64
  (let
    [w (in-arena a (new-g 1))]
    [u w.m]
    (set! w.m (in-arena a (mk 2)))
    (+ (* 10 (num (& u))) (num (& w.m)))))

;; A refill of another variant does not change the moved one.
(define (moved-enum [a : (& (arena.Arena x))]) : i64
  (let
    [w (in-arena a (GE (E.A (mk 7)) 0))]
    [u w.e]
    (set! w.e (in-arena a (E.B 1234567 1)))
    (match (& u)
      [(E.A m) (num m)]
      [(E.B _ _) 3])))

(define (moved-into-arena [a : (& (arena.Arena x))]) : i64
  (let
    [w (new-g 1)]
    [u (in-arena a w.m)]
    (set! w.m (mk 2))
    (+ (* 10 (num (& u))) (num (& w.m)))))

(define (moved-parameter [a : (& (arena.Arena x))] [w : (in x M)]) : i64
  (let
    [u w]
    (set! w (in-arena a (mk 2)))
    (+ (* 10 (num (& u))) (num (& w)))))

(define (pass [_a : (& (arena.Arena x))] [v : (in x M)]) : (in x M)
  v)

(define (moved-through-call [a : (& (arena.Arena x))]) : i64
  (let
    [w (in-arena a (mk 1))]
    [u (pass a w)]
    (set! w (in-arena a (mk 2)))
    (+ (* 10 (num (& u))) (num (& w)))))

(define (moved-from-join [a : (& (arena.Arena x))] [first? : bool]) : i64
  (let
    [v (in-arena a (mk 1))]
    [w (in-arena a (mk 3))]
    [u
      (if first?
        v
        (begin
          (end 1)
          w))]
    (set! v (in-arena a (mk 2)))
    (+ (* 10 (num (& u))) (num (& v)))))

(define (moved-between-arenas
  [a : (& (arena.Arena x))]
  [b : (& (arena.Arena y))]) : i64
  (let
    [v (in-arena a (mk 1))]
    [u v]
    [w (in-arena b (mk 5))]
    [k w]
    (set! v (in-arena a (mk 2)))
    (set! w (in-arena b (mk 6)))
    (if (and (= (num (& k)) 5) (= (num (& w)) 6))
      (+ (* 10 (num (& u))) (num (& v)))
      98)))

;; A raw read is a copy (SPEC 5.20) under any pointer type and in an arena.
(define (raw-in-arena [a : (& (arena.Arena x))]) : i64
  (let
    [w (mk 1)]
    [q
      (unsafe
        (ptr-addr-of w))]
    [u
      (in-arena
        a
        (unsafe
          (ptr-read q)))]
    (set! u (in-arena a (mk 2)))
    (+ (* 10 (num (& w))) (num (& u)))))

(define (raw-field-in-arena [a : (& (arena.Arena x))]) : i64
  (let
    [w (new-g 1)]
    [q
      (unsafe
        (ptr-addr-of w))]
    [u
      (in-arena
        a
        (unsafe
          (deref q).m))]
    (set! u (in-arena a (mk 2)))
    (+ (* 10 (num (& w.m))) (num (& u)))))

(define (raw-write [p : (MutPtr G)]) : unit
  (unsafe
    (set! (deref p).m.a 2)))

(define (raw-with-lifetime [_g : (& r G)] [p : (MutPtr G)]) : i64
  (let
    [z
      (unsafe
        (ptr-read (ptr-cast p : (MutPtr (in r G)))))]
    (raw-write p)
    (+
      (* 10 (num (& z.m)))
      (unsafe
        (deref p).m.a))))

;; `keep` refers to what the first trip's `v` stands for.
(define (shared-view) : i64
  (with-arena
    q
    (let
      [g (new-g 1)]
      [h (new-g 5)]
      [i : i64 0]
      [keep (& h.m.a)]
      (while (< i 2)
        (let
          [r
            (if (= i 0)
              (& g)
              (& h))]
          [v r.m]
          (when (= i 0) (set! keep (& v.a))))
        (set! i (+ i 1)))
      (deref keep))))

(define (shared-view-through-with) : i64
  (with-arena
    q
    (let
      [g (new-g 1)]
      [h (new-g 5)]
      [i : i64 0]
      [keep (& h.m.a)]
      (while (< i 2)
        (let
          [r
            (if (= i 0)
              (& g)
              (& h))]
          [v (with ([_k 1 end]) r.m)]
          (when (= i 0) (set! keep (& v.a))))
        (set! i (+ i 1)))
      (deref keep))))

(define (mutable-view [a : (& (arena.Arena x))]) : i64
  (let
    [g (in-arena a (new-g 1))]
    (let
      [r (&mut g)]
      [v r.m]
      (set! v.a 9))
    (+ (* 10 g.m.a) (deref g.m.p))))

(define (annotated-view [g : (&mut r G)]) : unit
  (let
    [v (ann g.m : (in r M))]
    (set! v.a 9)))

;; Code after a diverging initializer is lowered, though it never runs.
(define (unreachable-view [g : (& r G)]) : i64
  (let
    [_never (return 7)]
    [v g.m]
    (match g.m
      [(M a _ _ _) (+ a v.a)])))

;; A part of a pattern's view whose type holds a reference is a view as well,
;; under a second name and as the result of a `with` too.
(defstruct K
  (:lifetimes p)
  (g (& p i64))
  (e M)
  (n i64))

(defenum EK
  (:lifetimes p)
  (Y (K p))
  (N))

(defstruct HK
  (:lifetimes p)
  (e (EK p))
  (z i64))

(define (part-of-matched-view [h : (&mut x (HK x))]) : i64
  (match h.e
    [(EK.Y p)
      (begin
        (let
          [t p.e]
          (set! t.a 9))
        (let
          [t (with ([_k 1 end]) p.e)]
          (set! t.b 8))
        (let
          [u p]
          (+ (* 100 u.e.a) (+ (* 10 u.e.b) (deref u.e.p)))))]
    [(EK.N) 0]))

(define (joined-views [a : (& (arena.Arena x))] [first? : bool]) : i64
  (let
    [g (in-arena a (new-g 1))]
    [r (& g)]
    [v
      (if first?
        r.m
        r.n)]
    [w v]
    (num (& w))))

(define (matched-view [a : (& (arena.Arena x))]) : i64
  (let
    [g (in-arena a (GE (E.A (mk 1)) 0))]
    [r (&mut g)]
    (match r.e
      [(E.A m) (set! m.a 9)]
      [(E.B _ _) unit])
    (match (& g.e)
      [(E.A m) (+ (* 10 m.a) (deref m.p))]
      [(E.B _ _) 0])))

(define (view-of [g : (& r G)]) : (in r M)
  g.m)

(define (called-view) : i64
  (let
    [g (new-g 1)]
    [h (new-g 2)]
    [v (view-of (& g))]
    [w (view-of (& h))]
    (+ (* 10 (num (& v))) (num (& w)))))

;; An initializer of a module value is checked like a body.
(define initialized : i64
  (let
    [g (new-g 1)]
    (let
      [r (&mut g)]
      [v r.m]
      (set! v.a 9))
    g.m.a))

;; Arms after a diverging scrutinee never run.
(define (unreachable-arm [g : (& r G)]) : i64
  (match (return 7)
    [_
      (let
        [v g.m]
        (num (& v)))]))

(define (unreachable-arm-in-let [g : (& r G)]) : i64
  (let
    [x : i64
      (match (return 7)
        [_
          (let
            [v g.m]
            v.a)])]
    x))

;; One operand, once a value of the arena and once a view of its storage.
(defmacro (bind-one [b : ExprBindingClause] [body : Expr]) : i64
  (comptime.expr-let-scope
    (comptime.expr-binding-clause-name b)
    (comptime.expr-binding-clause-init b)
    body))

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

(define (operand-in-arena [a : (& (arena.Arena x))]) : i64
  (let
    [h (in-arena a (new-g 1))]
    [k (in-arena a (new-g 1))]
    (value-then-view g h k g.m)))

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

(define (clause-in-arena [a : (& (arena.Arena x))]) : i64
  (let
    [k (in-arena a (new-g 1))]
    (in-both-scopes
      [g (&mut k)]
      [g (in-arena a (new-g 1))]
      [u g.m]
      (begin
        (set! u.a 5)
        (set! (deref u.p) 5)
        (+ 9 (num (& g.m))))
      (begin
        (set! g.m (in-arena a (mk 2)))
        (+ (* 10 (num (& u))) (num (& g.m)))))))

(define (main) : i64
  (let
    [ar (arena.make)]
    [br (arena.make)]
    [a (& ar)]
    [b (& br)]
    [g (new-g 1)]
    (cond
      [(!= (moved-variable a) 12) 1]
      [(!= (moved-field a) 12) 2]
      [(!= (moved-enum a) 7) 3]
      [(!= (moved-into-arena a) 12) 4]
      [(!= (moved-parameter a (in-arena a (mk 1))) 12) 5]
      [(!= (moved-through-call a) 12) 6]
      [(!= (moved-from-join a true) 12) 7]
      [(!= (moved-from-join a false) 32) 8]
      [(!= (moved-between-arenas a b) 12) 9]
      [(!= (raw-in-arena a) 12) 10]
      [(!= (raw-field-in-arena a) 12) 11]
      [(!=
          (raw-with-lifetime
            (& g)
            (unsafe
              (ptr-addr-of g)))
          12)
        12]
      [(!= (shared-view) 1) 13]
      [(!= (shared-view-through-with) 1) 14]
      [(!= (mutable-view a) 91) 15]
      [(!= (joined-views a true) 1) 16]
      [(!= (joined-views a false) 2) 17]
      [(!= (matched-view a) 91) 18]
      [(!= (called-view) 12) 19]
      [(!= initialized 9) 20]
      [(!=
          (begin
            (annotated-view (&mut g))
            g.m.a)
          9)
        21]
      [(!= (unreachable-view (& g)) 7) 22]
      [(!=
          (let
            [n (in-arena a (box (cast 5 : i64)))]
            [h (in-arena a (box (HK (EK.Y (K (& (deref n)) (mk 1) 0)) 0)))]
            (part-of-matched-view (&mut (deref h))))
          981)
        23]
      [(!= (unreachable-arm (& g)) 7) 24]
      [(!= (unreachable-arm-in-let (& g)) 7) 25]
      [(!= (operand-in-arena a) 17) 26]
      [(!= (clause-in-arena a) 26) 27]
      [else 42])))