;; #12628: a match reads the payload of a view bound from an `if` that gave an
;; assigned view's own value. The next `set!` must not replace that payload:
;; its box became an integer and the read crashed.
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

(define (make-n) : N
  (N (A (T (box 7) 1 2)) 0))

(define (boxed [t : (& T)]) : i64
  (deref t.b))

(define (before-match [c : bool]) : i64
  (let
    [g (H (make-n) 0)]
    [u (& g).n]
    (set! u (make-n))
    (let
      [t
        (if c
          u
          (& g).n)]
      (set! u (N (B 4096 4096 4096) 3))
      (match (& t.e)
        [(A q) (+ (boxed q) (- u.z 3))]
        [(B _ _ _) 97]))))

(define (in-match [c : bool]) : i64
  (let
    [g (H (make-n) 0)]
    [u (& g).n]
    (set! u (make-n))
    (let
      [t
        (match c
          [true u]
          [false (& g).n])]
      (match (& t.e)
        [(A q)
          (set! u (N (B 4096 4096 4096) 3))
          (+ (boxed q) (- u.z 3))]
        [(B _ _ _) 97]))))

(define (main) : i64
  (if (and (= (in-match true) 7) (= (before-match true) 7))
    42
    1))