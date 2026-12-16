;; The same forms in the entry module, with the aliases imported first, and in
;; an imported module.
(import star_plain as Plain)
(import star_owned as Owned)
(import star_enums.*)
(import star)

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

(define (main) : i64
  (cond
    [(!= (plain-score (& Plain.C)) 5) 51]
    [(!= (owned-score (& Owned.D)) 7) 52]
    [(!= (copied) 5) 53]
    [(!= (call-plain) 21) 54]
    [(!= (call-owned) 31) 55]
    [(!= (plain-score (borrow-plain)) 5) 56]
    [(!= (owned-score (borrow-owned)) 7) 57]
    [(!= (plain-pattern (& C)) 1) 58]
    [(!= (plain-pattern (& Plain.C)) 5) 59]
    [(!= (owned-pattern (& D)) 1) 60]
    [(!= (owned-pattern (& Owned.D)) 7) 61]
    [(!= (plain-score (star.borrow-plain)) 5) 62]
    [(!= (owned-score (star.borrow-owned)) 7) 63]
    [else (star.run)]))