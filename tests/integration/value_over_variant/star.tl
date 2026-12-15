;; An enum imported with `.*` and an import alias share a name. In an
;; expression the module's value wins; a pattern names the enum's variant.
(import star_enums.*)
(import star_plain as Plain)
(import star_owned as Owned)

(defmacro (borrow-plain) : Expr
  `(& Plain.C))

(defmacro (borrow-owned) : Expr
  `(& Owned.D))

(define (copied) : i64
  (let
    [c Plain.C]
    (plain-score (& c))))

(define (call-owned) : i64
  (let
    [o (Owned.U 1)]
    (finish o)))

(define (call-plain) : i64
  (let
    [p (Plain.T 1)]
    (plain-score (& p))))

(define (plain-pattern [p : (& _ Plain)]) : i64
  (match p
    [(Plain.C) 1]
    [(Plain.T n) n]))

(define (owned-pattern [o : (& _ Owned)]) : i64
  (match o
    [(Owned.D) 1]
    [(Owned.U n) n]))

;; 42, or the number of the first wrong form.
(define (run) : i64
  (cond
    [(!= (plain-score (& Plain.C)) 5) 1]
    [(!= (owned-score (& Owned.D)) 7) 2]
    [(!= (copied) 5) 3]
    [(!= (call-plain) 21) 4]
    [(!= (call-owned) 31) 5]
    [(!= (plain-score (borrow-plain)) 5) 6]
    [(!= (owned-score (borrow-owned)) 7) 7]
    [(!= (plain-pattern (& C)) 1) 8]
    [(!= (plain-pattern (& Plain.C)) 5) 9]
    [(!= (owned-pattern (& D)) 1) 10]
    [(!= (owned-pattern (& Owned.D)) 7) 11]
    [else 42]))