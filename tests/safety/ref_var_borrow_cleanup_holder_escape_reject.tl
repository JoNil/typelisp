;; #12657: a non-Copy holder with an active `:cleanup` (`with`) still conflicts
;; with a live escaping ref-pin borrow on its reference field when cleanup runs.
(defstruct M
  (a i64))

(defstruct Holder
  (:lifetimes a)
  (x i64)
  (r (&mut a M)))

(define (drop-holder [h : (Holder a)]) : unit
  (set! h.r.a 0))

(define (id [m : (& a M)]) : (& a M)
  m)

(define (rm [m : (& M)]) : i64
  m.a)

(define (bad [m : (&mut a M)]) : i64
  (let
    [out (with ([h (Holder 10 m) drop-holder]) (id (& h.r)))]
    (rm out)))

(define (main) : i64
  (let
    [m (M 42)]
    (bad (&mut m))))