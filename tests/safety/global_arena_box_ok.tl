;; #12823: what stays valid with a global box in an arena. Exit 42.
(import stdlib.arena)

(defstruct K
  (b (Box i64))
  (n i64))

(defstruct I
  (k K)
  (n i64))

(defenum V
  (A K)
  (B i64 i64))

(define g-owner
  (arena.make-atomic))
(define one
  (in-arena g-owner (box (I (K (box 1) 1) 1))))
(define two
  (in-arena g-owner (box (box (I (K (box 2) 2) 2)))))
(define variant
  (in-arena g-owner (box (V.A (K (box 3) 3)))))

(define (one!) : unit
  (begin
    (set! (deref one).k.n 4)
    (set! (deref (deref one).k.b) 4)))

(define (put! [k : (&mut K)] [n : i64]) : unit
  (begin
    (set! k.n n)
    (set! (deref k.b) n)))

(define (count) : i64
  (+ (deref one).k.n (deref (deref one).k.b)))

(define (sum [k : (& K)]) : i64
  (+ k.n (deref k.b)))

(define (run [f : (-> unit)]) : unit
  (f))

(define (one-cleanup! [_x : i64]) : unit
  (one!))

;; 2 + 2 + 1 + 1
(define (read-under-a-borrow) : i64
  (let
    [z (& (deref one).k)]
    [n (count)]
    (+ (+ n (sum z)) (+ z.n (deref one).n))))

;; 2 + 8
(define (write-after-a-borrow) : i64
  (let
    [n
      (let
        [z (& (deref one).k)]
        (sum z))]
    (one!)
    (+ n (count))))

;; 8 - 8 + 4
(define (write-before-a-borrow) : i64
  (begin
    (run one!)
    (let
      [n (count)]
      [z (& (deref one).k)]
      (+ (- n (sum z)) z.n))))

;; 4 + 6
(define (write-another-global) : i64
  (let
    [z (& (deref (deref two)).k)]
    [y z]
    (one!)
    (match (& (deref variant))
      [(A k)
        (let
          [x k]
          (run one!)
          (+ (sum y) (sum x)))]
      [(B _ _) 0])))

;; 5 + 5
(define (lend-then-read) : i64
  (begin
    (put! (&mut (deref (deref two)).k) 5)
    (sum (& (deref (deref two)).k))))

;; 2
(define (replace-a-number) : i64
  (let
    [_old (replace! (deref one).n 2)]
    (deref one).n))

;; The cleanup runs after the borrow's scope.
(define (cleanup-outside) : i64
  (let
    [n : i64 0]
    (with
      ([x 0 one-cleanup!])
      (let
        [z (& (deref one).k)]
        (set! n (- (+ x (sum z)) 8))))
    n))

;; Two-phase call argument may read the global before activation: 8 - 8 = 0.
(define (two-phase-read) : i64
  (begin
    (put! (&mut (deref one).k) (count))
    (- (deref one).k.n 8)))

(define (main) : i64
  (+
    (+ (read-under-a-borrow) (write-after-a-borrow))
    (+
      (+ (write-before-a-borrow) (write-another-global))
      (+
        (+ (lend-then-read) (replace-a-number))
        (+ (cleanup-outside) (two-phase-read))))))