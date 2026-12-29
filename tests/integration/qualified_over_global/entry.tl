;; A qualified name wins over a field of an own global (#12861), here in the
;; entry file, and in `module.tl` in an imported module.
(import module)
(import dep as m)
(import dep)
(import sub.dep as deep)
(import stdlib.string)

;; Own globals that share a name with an import. Their fields differ in type
;; from the module's items of the same name, so a wrong choice cannot pass.
(defstruct Own
  (n bool)
  (s i64)
  (pair i64)
  (f i64)
  (k i64))

(define m : Own
  (Own true 64 1 1 5))
(define dep : Own
  (Own true 64 1 1 6))
(define deep : Own
  (Own true 64 1 1 7))
(define annotated : i64
  (+ m.n m.k))
(define inferred
  (+ m.n m.pair.x))

(defmacro (template-value) : Expr
  `(+ m.n m.pair.y))

(defmacro (twice [e : Expr]) : Expr
  `(+ ,e ,e))

(define (read [value : (& i64)]) : i64
  (deref value))

(define (bump! [value : (&mut i64)]) : unit
  (set! (deref value) (+ (deref value) 1)))

;; A local comes first, also over the import.
(define (parameter-field [m : Own]) : i64
  (+ m.s m.k))

;; 0 when every name means what SPEC 4.4.3 says, else the failed line.
(define (failed-line) : i64
  (when (!= (+ m.n dep.n deep.n) 19) (return 1))
  (when (!= (m.f 1) 101) (return 2))
  (when (!= (m.text-length (& m.s)) 3) (return 3))
  (when (!= (cast (string.string-ref m.s 0) : i64) 97) (return 4))
  (when (!= (+ (read (& m.n)) (read (& m.pair.x))) 10) (return 5))
  (when (!= m.pair.y 8) (return 6))
  (when (!= (+ annotated inferred) 18) (return 7))
  (when (!= (+ (template-value) (twice m.n)) 17) (return 8))
  (when
    (!=
      ((lambda ([z : i64]) : i64
          (+ z m.n (m.f z)))
        1)
      105)
    (return 9))
  (let
    [items : (Array i64 4) (make-array i64 4)]
    (foreach ([i : i64 0 4]) (set! (array-ref items i) (+ i m.n)))
    (when (!= (array-ref items 2) 5) (return 10)))
  (when (!= (m.pick (type i64) 4 m.pair) 4) (return 15))
  ;; The module has no `k`: the own global's field, for reads and writes.
  (set! m.k 8)
  (bump! (&mut m.k))
  (when (!= (+ m.k (read (& dep.k)) deep.k) 22) (return 11))
  (let
    [m : Own (Own false 1 2 3 4)]
    (set! m.s 9)
    (bump! (&mut m.f))
    (when (or m.n (!= (+ m.s m.pair m.f m.k) 19)) (return 12)))
  (let
    [m : i64 (+ m.n 1)]
    (when (!= m 4) (return 13)))
  (when (!= (parameter-field (Own true 30 1 1 2)) 32) (return 14))
  0)

(define (main) : i64
  (let
    [own : i64 (failed-line)]
    [imported : i64 (module.failed-line)]
    (cond [(!= own 0) own] [(!= imported 0) (+ 20 imported)] [else 42])))