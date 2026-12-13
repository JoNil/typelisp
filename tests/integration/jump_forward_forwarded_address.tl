;; A block holding only a jump still has work to do when the phi it feeds takes
;; the address of a local: the address is recomputed on that edge with a `leaq`,
;; even when the phi and the address share a register. The jump-forwarding table
;; used to call such a block empty, and the build stopped with "jump-forward
;; drift on a jump-only block" at -O2 and -Os (#11695).
(defstruct P
  (x i64)
  (y i64))

(defstruct N
  (p P)
  (k i64)
  (q P))

(define (make-p [k : i64]) : P
  (P k (+ k 1)))

(define (make-n [k : i64]) : N
  (N (make-p k) (+ k 40) (make-p (+ k 30))))

;; Every field holds a different value, so a wrong or missing edge copy changes
;; the result.
(define (pick [seed : i64] [t : i64]) : i64
  (let
    [z : P (P seed 100)]
    [n : N (make-n 1)]
    [v : i64
      (unsafe
        (ptr-read
          (if (< (ptr-read (ptr-addr-of z.x)) t)
            (ptr-addr-of n.k)
            (if (< t t)
              (ptr-addr-of n.q.x)
              (ptr-addr-of z.x)))))]
    (if (< v 10)
      (* v 3)
      (make-p v).x)))

;; The program from the issue: the selected address is only compared with null.
(define (null-probe) : i64
  (let
    [z : P (P 1 1)]
    [t : i64 1]
    [n : N (make-n 1)]
    (if (=
      0
      (unsafe
        (ptr->int
          (if (< (ptr-read (ptr-addr-of z.x)) t)
            (ptr-addr-of n.k)
            (if (< t t)
              (ptr-addr-of n.q.x)
              (ptr-addr-of z.x))))))
      1
      0)))

(define (main) : i64
  (if (and (= (pick 7 5) 21) (= (pick 3 5) 41) (= (null-probe) 0))
    42
    1))