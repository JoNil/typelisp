(defstruct V
  (n i64))

(defstruct HM
  (:lifetimes p)
  (m (&mut p V)))

(defenum EM
  (:lifetimes p)
  (YM (HM p))
  (NM))

(defstruct GM
  (:lifetimes p)
  (e (EM p)))

(define (make-v [n : i64]) : V
  (V n))

(define (id [n : i64]) : i64
  n)

(define (write-whole [g : (&mut x (GM p))] [n : i64]) : unit
  (match g.e
    [(YM h) (set! (deref h.m) (make-v n))]
    [(NM) unit]))

(define (write-field [g : (&mut x (GM p))] [n : i64]) : unit
  (match g.e
    [(YM h) (set! (deref h.m).n (id n))]
    [(NM) unit]))

(define (run-whole [r : (&mut p V)] [n : i64]) : unit
  (let
    [g (GM (EM.YM (HM r)))]
    (write-whole (&mut g) n)))

(define (run-field [r : (&mut p V)] [n : i64]) : unit
  (let
    [g (GM (EM.YM (HM r)))]
    (write-field (&mut g) n)))

(define (main) : i64
  (let
    [v1 (V 1)]
    [v2 (V 2)]
    (run-whole (&mut v1) 20)
    (run-field (&mut v2) 22)
    (+ v1.n v2.n)))