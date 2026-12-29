;; An index that only reads what its borrow goes through, writes something else,
;; or swaps the box on a path that leaves the borrow, is accepted.
(import stdlib.arena)

(defstruct S
  (v (Box (Array i64 2)))
  (n i64))

(defstruct R
  (:lifetimes r)
  (s (&mut r (Array i64 2))))

(define (next! [n : (&mut i64)]) : i64
  (+= (deref n) 1)
  (deref n))

(define (pick [b : (& (Box (Array i64 2)))]) : i64
  (+ 1 (array-ref (deref (deref b)) 0)))

;; Its length.
(define (last [v : (&mut (Slice i64))]) : i64
  (let
    [x (&mut (array-ref v (- (array-length v) 1)))]
    (set! (deref x) 1)
    (deref x)))

;; Its elements, for two indexes.
(define (nested) : i64
  (let
    [m : (Box (Array (Array i64 2) 2)) (box (array (array 1 0) (array 1 0)))]
    (let
      [x
        (&mut
          (array-ref
            (array-ref (deref m) (array-ref (array-ref (deref m) 0) 0))
            (array-ref (array-ref (deref m) 1) 0)))]
      (set! (deref x) 2))
    (array-ref (array-ref (deref m) 1) 1)))

;; The box, in a function that borrows it shared.
(define (shared-call) : i64
  (let
    [b : (Box (Array i64 2)) (box (array 0 0))]
    (let
      [x (&mut (array-ref (deref b) (pick (& b))))]
      (set! (deref x) 3))
    (array-ref (deref b) 1)))

;; A sibling field of the box, behind a reference.
(define (sibling [s : (&mut S)]) : i64
  (let
    [x (&mut (array-ref (deref s.v) (next! (&mut s.n))))]
    (set! (deref x) 4)
    (deref x)))

;; A reference in a field.
(define (field [h : (&mut (R r))]) : i64
  (let
    [x (&mut (array-ref h.s (+ (array-ref h.s 0) 1)))]
    (set! (deref x) 5)
    (deref x)))

;; The last use of a `&mut` into the box.
(define (last-use) : i64
  (let
    [b : (Box (Array i64 2)) (box (array 0 6))]
    (let
      [r (&mut (array-ref (deref b) 0))]
      (set! (deref r) 1)
      (let
        [x (& (array-ref (deref b) (+ (deref r) 0)))]
        (deref x)))))

;; A path that leaves the borrow swaps the box.
(define (leaves [early? : bool]) : i64
  (let
    [b : (Box (Array i64 2)) (box (array 0 7))]
    (let
      [x
        (&
          (array-ref
            (deref b)
            (if early?
              (return
                (begin
                  (set! b (box (array 0 0)))
                  0))
              1)))]
      (deref x))))

;; An arena box, while the index allocates in its arena.
(define (in-an-arena) : i64
  (with-arena
    a
    (let
      [b : (in a (Box (Array i64 2))) (box (array 0 14))]
      (let
        [x
          (&
            (array-ref
              (deref b)
              (let
                [t : (in a (Box i64)) (box 1)]
                (deref t))))]
        (deref x)))))

(define (main) : i64
  (let
    [v : (Array i64 2) (array 0 0)]
    [s (S (box (array 0 0)) 0)]
    [m : (Array i64 2) (array 0 0)]
    (let
      [h (R (&mut m))]
      (+
        (last (&mut v))
        (+
          (nested)
          (+
            (shared-call)
            (+
              (sibling (&mut s))
              (+
                (field (&mut h))
                (+ (last-use) (+ (leaves false) (in-an-arena)))))))))))