;; `Local` and `Absent` are enums here and aliases of modules that only import, or
;; lack, values of the variants' names.
(import reach_item as Local)
(import reach_none as Absent)

(defenum Local
  (C)
  (T (Box i64)))

(defenum Absent
  (D)
  (U i64))

(defmacro (make-local) : Expr
  `Local.C)

(defmacro (box-local [n : Expr]) : Expr
  `(Local.T (box ,n)))

(define (local-score [l : (& _ Local)]) : i64
  (match l
    [(Local.C) 300]
    [(Local.T n) (deref n)]))

(define (absent-score [a : (& _ Absent)]) : i64
  (match a
    [(Absent.D) 400]
    [(Absent.U n) n]))

(define (move-local) : i64
  (let
    [l Local.C]
    [t (Local.T (box 6))]
    [m (make-local)]
    (+ (local-score (& l)) (+ (local-score (& t)) (local-score (& m))))))

;; The number of the first wrong form, or 0.
(define (check) : i64
  (cond
    [(!= (local-score (& Local.C)) 300) 1]
    [(!= (local-score (& (box-local 8))) 8) 2]
    [(!= (move-local) 606) 3]
    [(!= (absent-score (& Absent.D)) 400) 4]
    [(!= (absent-score (& (Absent.U 2))) 2) 5]
    [(!= (+ (Local.width) (Absent.width)) 8) 6]
    [else 0]))