;; #12628, #12639: a view cannot be assigned: this read a payload the `set!`
;; had overwritten on the second trip (a crash).
(defstruct T
  (b (Box i64))
  (x i64)
  (y i64))

(defenum E
  (A T)
  (B i64 i64 i64))

(defstruct N
  (e E)
  (z i64))

(defstruct H
  (n N)
  (z i64))

(define (mkn) : N
  (N (A (T (box 7) 1 2)) 0))

(define (read-t [t : (& T)]) : i64
  (deref t.b))

(define (main) : i64
  (let
    [g (H (mkn) 0)]
    [k : i64 0]
    [r : i64 0]
    [u (& g).n]
    (while (< k 2)
      (match (& u.e)
        [(A q)
          (set!
            u
            (if (= k 0)
              (mkn)
              (N (B 4096 4096 4096) 3)))
          (set! r (read-t q))
          (set! k (+ k 1))]
        [(B _ _ _) (set! k 2)]))
    r))