;; #13323: accesses of elements of an array of `&mut` holders that stay valid
;; beside each other: named elements, shared borrows, borrows that ended, and new
;; references stored over borrowed ones. Exit 42.
(defstruct S
  (p (Box i64)))

(defenum V
  (Small i64)
  (Big S))

(defstruct Q
  (:lifetimes p)
  (b (&mut p V))
  (n i64))

(define (read [r : (& V)]) : i64
  (match r
    [(V.Big s) (deref s.p)]
    [(V.Small n) n]))

(define (put! [w : (&mut V)] [n : i64]) : unit
  (set! (deref w) (V.Big (S (box n)))))

(define (two-literals [x : (&mut r V)] [y : (&mut r V)]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [z (& (deref (array-ref v 0).b))]
    (put! (&mut (deref (array-ref v 1).b)) 50)
    (+ (* 100 (read z)) (read (& (deref (array-ref v 1).b))))))

(define (nested-literals [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Array (Q r) 1) 2) (array (array (Q x 1)) (array (Q y 2)))]
    [z (& (deref (array-ref (array-ref v 0) i).b))]
    (put! (&mut (deref (array-ref (array-ref v 1) i).b)) 50)
    (+ (* 100 (read z)) (read (& (deref (array-ref (array-ref v 1) 0).b))))))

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

(define (other-field [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [w (&mut (deref (array-ref v 0).b))]
    [n (array-ref v i).n]
    (put! w 50)
    (+ (* 100 n) (read (& (deref (array-ref v 0).b))))))

(define (referent [q : (& t (Q r))]) : (& t V)
  (& (deref (deref q).b)))

(define (named-element-borrowed [x : (&mut r V)] [y : (&mut r V)]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [q (& (array-ref v 0))]
    (put! (&mut (deref (array-ref v 1).b)) 50)
    (+ (* 100 (read (referent q))) (read (& (deref (array-ref v 1).b))))))

(define (element-borrow-ended [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [k (read (referent (& (array-ref v 0))))]
    (put! (&mut (deref (array-ref v i).b)) 50)
    (+ (* 100 k) (read (referent (& (array-ref v 0)))))))

(define (copy-field-borrowed [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [n (& (array-ref v 0).n)]
    (put! (&mut (deref (array-ref v i).b)) 50)
    (+ (* 100 (deref n)) (read (& (deref (array-ref v 0).b))))))

(define (elements-shared [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : i64
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    [q (& (array-ref v 0))]
    [k (read (& (deref (array-ref v i).b)))]
    (+ (* 100 k) (read (referent q)))))

(define (returned [x : (&mut r V)] [y : (&mut r V)] [i : i64]) : (&mut r V)
  (let
    [v : (Array (Q r) 2) (array (Q x 1) (Q y 2))]
    (&mut (deref (array-ref v i).b))))

(define (main) : i64
  (let
    [ok : i64 0]
    [i : i64 0]
    (while (< i 12)
      (let
        [x : V (V.Big (S (box 7)))]
        [y : V (V.Small 8)]
        [c : V (V.Small 9)]
        [got : i64
          (match i
            [0 (two-literals (&mut x) (&mut y))]
            [1 (nested-literals (&mut x) (&mut y) 0)]
            [2 (shared (&mut x) (&mut y) 0)]
            [3 (after-the-last-use (&mut x) (&mut y) 0)]
            [4 (stored-over-a-literal (&mut x) (&mut y) (&mut c) 0)]
            [5 (stored-over-an-index (&mut x) (&mut y) (&mut c) 0)]
            [6 (other-field (&mut x) (&mut y) 0)]
            [7 (named-element-borrowed (&mut x) (&mut y))]
            [8 (element-borrow-ended (&mut x) (&mut y) 0)]
            [9 (copy-field-borrowed (&mut x) (&mut y) 0)]
            [10 (elements-shared (&mut x) (&mut y) 0)]
            [_
              (begin
                (put! (returned (&mut x) (&mut y) 1) 5)
                (+ (* 100 (read (& x))) (read (& y))))])]
        [want : i64
          (match i
            [0 750]
            [1 750]
            [2 707]
            [3 750]
            [4 709]
            [5 709]
            [6 150]
            [7 750]
            [8 750]
            [9 150]
            [10 707]
            [_ 705])]
        (when (= got want) (+= ok 1)))
      (+= i 1))
    (if (= ok 12)
      42
      ok)))