;; #13323: accesses of elements of an array of `&mut` holders that stay valid
;; beside each other, including distinct named elements/fields when an unnamed
;; element access also appears in the same function (T1, T3, T4, T5, T9, d4).
;; Exit 42.
(defstruct S
  (p (Box i64)))

(defenum V
  (Small i64)
  (Big S))

(defstruct Q
  (:lifetimes p)
  (b (&mut p V))
  (n i64))

(defstruct Q2
  (:lifetimes p)
  (b (&mut p V))
  (c (&mut p V)))

(defstruct I
  (:lifetimes p)
  (c (&mut p V)))

(defstruct J
  (:lifetimes p q)
  (b (&mut q (I p))))

(define (read [r : (& V)]) : i64
  (match r
    [(V.Big s) (deref s.p)]
    [(V.Small n) n]))

(define (put! [w : (&mut V)] [n : i64]) : unit
  (set! (deref w) (V.Big (S (box n)))))

(define (swp [a : (&mut V)] [b : (&mut V)]) : unit
  (let
    [t (replace! (deref a) (V.Small 0))]
    [u (replace! (deref b) t)]
    (set! (deref a) u)))

(define (touch [r : (& V)]) : unit
  (let
    [_k (read r)]
    unit))

(define (referent [q : (& t (Q r))]) : (& t V)
  (& (deref (deref q).b)))

(define (two-literals [x : (&mut r V)] [y : (&mut r V)]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v 0).b))]
    (put! (&mut (deref (array-ref v 1).b)) 50)
    (+ (* 100 (read z)) (read (& (deref (array-ref v 1).b))))))

(define (shared [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v 0).b))]
    [w (& (deref (array-ref v i).b))]
    (+ (* 100 (read z)) (read w))))

(define (after-the-last-use [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [k (read (& (deref (array-ref v 0).b)))]
    (put! (&mut (deref (array-ref v i).b)) 50)
    (+ (* 100 k) (read (& (deref (array-ref v 0).b))))))

(define (stored-over-a-literal
  [x : (&mut r V)]
  [y : (&mut r V)]
  [c : (&mut r V)]
  [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v i).b))]
    (set! (array-ref v 0) (Q c 3))
    (+ (* 100 (read z)) (read (& (deref (array-ref v 0).b))))))

(define (stored-over-an-index
  [x : (&mut r V)]
  [y : (&mut r V)]
  [c : (&mut r V)]
  [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v 0).b))]
    (set! (array-ref v i).b c)
    (+ (* 100 (read z)) (read (& (deref (array-ref v 0).b))))))

(define (copy-field-borrowed [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [n (& (array-ref v 0).n)]
    (put! (&mut (deref (array-ref v i).b)) 50)
    (+ (* 100 (deref n)) (read (& (deref (array-ref v 0).b))))))

;; T1: named pair stays disjoint after a dynamic read in the same function.
(define (named-pair-after-dyn-read [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [k (read (& (deref (array-ref v i).b)))]
    [z (& (deref (array-ref v 0).b))]
    (put! (&mut (deref (array-ref v 1).b)) 50)
    (+ (* 100 k) (read z))))

;; T3: two named elements swapped, then summed with a dynamic index loop.
(define (swap-named-then-loop [x : (&mut r V)] [y : (&mut r V)]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [t : i64 0]
    [k : i64 0]
    (swp (&mut (deref (array-ref v 0).b)) (&mut (deref (array-ref v 1).b)))
    (while (< k 2)
      (+= t (read (& (deref (array-ref v k).b))))
      (+= k 1))
    t))

;; T4: two distinct `&mut` fields of the same named element beside a dynamic read.
(define (two-fields-named [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v (array (Q2 x y))]
    [k (read (& (deref (array-ref v i).b)))]
    [z (& (deref (array-ref v 0).b))]
    (put! (&mut (deref (array-ref v 0).c)) 50)
    (+ (* 100 k) (read z))))

;; T5: dynamic access in another branch does not make named elements conflict.
(define (other-branch [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    (if (= i 7)
      (read (& (deref (array-ref v i).b)))
      (let
        [z (& (deref (array-ref v 0).b))]
        (put! (&mut (deref (array-ref v 1).b)) 50)
        (+ (* 100 (read z)) (read (& (deref (array-ref v 1).b))))))))

;; T9: nested arrays with distinct named outer indices beside an outer dynamic loop.
(define (nested-distinct-named-outer
  [x : (&mut r V)]
  [y : (&mut r V)]
  [i : i64]) : i64
  (let
    [v (array (array (Q x 1)) (array (Q y 2)))]
    [k : i64 0]
    [t : i64 0]
    [z (& (deref (array-ref (array-ref v 0) i).b))]
    (put! (&mut (deref (array-ref (array-ref v 1) i).b)) 50)
    (set! t (read z))
    (while (< k 2)
      (touch (& (deref (array-ref (array-ref v k) 0).b)))
      (+= k 1))
    t))

;; d4: two-hop `&mut` named pair stays disjoint beside a dynamic read.
(define (deep-named-pair-helper [v : (&mut (Array (J r q) 2))] [i : i64]) : i64
  (let
    [k (read (& (deref (deref (array-ref (deref v) i).b).c)))]
    [z (& (deref (deref (array-ref (deref v) 0).b).c))]
    (put! (&mut (deref (deref (array-ref (deref v) 1).b).c)) 50)
    (+ (* 100 k) (read z))))

(define (deep-named-pair-with-dyn [x : (&mut r V)] [y : (&mut r V)]) : i64
  (let
    [a : (I r) (I x)]
    [b : (I r) (I y)]
    [v (array (J (&mut a)) (J (&mut b)))]
    (deep-named-pair-helper (&mut v) 0)))

(define (named-element-borrowed [x : (&mut r V)] [y : (&mut r V)]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [q (& (array-ref v 0))]
    (put! (&mut (deref (array-ref v 1).b)) 50)
    (+ (* 100 (read (referent q))) (read (& (deref (array-ref v 1).b))))))

(define (main) : i64
  (let
    [ok : i64 0]
    [i : i64 0]
    (while (< i 13)
      (let
        [x : V (V.Big (S (box 7)))]
        [y : V (V.Small 8)]
        [c : V (V.Small 9)]
        [got : i64
          (match i
            [0 (two-literals (&mut x) (&mut y))]
            [1 (shared (&mut x) (&mut y) 0)]
            [2 (after-the-last-use (&mut x) (&mut y) 0)]
            [3 (stored-over-a-literal (&mut x) (&mut y) (&mut c) 0)]
            [4 (stored-over-an-index (&mut x) (&mut y) (&mut c) 0)]
            [5 (copy-field-borrowed (&mut x) (&mut y) 0)]
            [6 (named-pair-after-dyn-read (&mut x) (&mut y) 0)]
            [7 (swap-named-then-loop (&mut x) (&mut y))]
            [8 (two-fields-named (&mut x) (&mut y) 0)]
            [9 (other-branch (&mut x) (&mut y) 0)]
            [10 (nested-distinct-named-outer (&mut x) (&mut y) 0)]
            [11 (deep-named-pair-with-dyn (&mut x) (&mut y))]
            [_ (named-element-borrowed (&mut x) (&mut y))])]
        [want : i64
          (match i
            [0 750]
            [1 707]
            [2 750]
            [3 709]
            [4 709]
            [5 150]
            [6 707]
            [7 15]
            [8 707]
            [9 750]
            [10 7]
            [11 707]
            [_ 750])]
        (when (= got want) (+= ok 1)))
      (+= i 1))
    (if (= ok 13)
      42
      ok)))