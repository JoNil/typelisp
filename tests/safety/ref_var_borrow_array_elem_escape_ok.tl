;; #12657: borrowing a reference field inside an indexed array element
;; dereferences to the referent and may escape the local array's scope.
(defstruct M
  (a i64))

(defstruct Wrap
  (:lifetimes a)
  (r (& a M)))

(define (id [m : (& a M)]) : (& a M)
  m)

(define (rm [m : (& M)]) : i64
  m.a)

(define (escape-indexed [m : (& a M)] [i : i64]) : i64
  (let
    [out
      (let
        [arr (array (Wrap m) (Wrap m))]
        (id (& (array-ref arr i).r)))]
    (rm out)))

(define (main) : i64
  (let
    [m (M 42)]
    (escape-indexed (& m) 1)))