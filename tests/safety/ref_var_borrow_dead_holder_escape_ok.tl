;; #12657: a dead borrow on a holder struct, nested ancestor, or tuple must not
;; cause a false E0205 when an escaping ref-pin borrow of a reference field lives
;; past the holder's scope.
(defstruct M
  (a i64))

(defstruct Holder
  (:lifetimes a)
  (x i64)
  (r (& a M)))

(defstruct Outer
  (:lifetimes a)
  (mid (Holder a)))

(define (id [m : (& a M)]) : (& a M)
  m)

(define (rm [m : (& M)]) : i64
  m.a)

(define (holder-case [m : (& a M)]) : i64
  (let
    [out
      (let
        [h (Holder 10 m)]
        [dead (& h)]
        [_ dead.x]
        (id (& h.r)))]
    (rm out)))

(define (nested-case [m : (& a M)]) : i64
  (let
    [out
      (let
        [o (Outer (Holder 10 m))]
        [dead (& o.mid)]
        [_ dead.x]
        (id (& o.mid.r)))]
    (rm out)))

(define (tuple-case [m : (& a M)]) : i64
  (let
    [out
      (let
        [t (tuple 10 m)]
        [dead (& t)]
        [_ (tuple-ref dead 0)]
        (id (& (tuple-ref t 1))))]
    (rm out)))

(define (main) : i64
  (let
    [m (M 14)]
    (+ (holder-case (& m)) (nested-case (& m)) (tuple-case (& m)))))