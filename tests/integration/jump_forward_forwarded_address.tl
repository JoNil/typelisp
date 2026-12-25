;; A block holding only a jump still has work to do when the phi it feeds takes
;; the address of a local: the address is recomputed on that edge with a `leaq`,
;; even when the phi and the address share a register. The jump-forwarding table
;; used to call such a block empty, and the build stopped with "jump-forward
;; drift on a jump-only block" at -O2 and -Os (#11695).
(import stdlib.iterator)
(import stdlib.math)
(import stdlib.string)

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
;; the result. `ptr-addr-of` gives `z` storage of its own, whose one address is
;; made at the entry, so no edge has to recompute it.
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

;; `s` is only lent to shared borrows, so it stays a value and the edge that
;; chooses it recomputes the address of its storage. Only the text generator has
;; a jump-forwarding table: `f64` lanes read as integer bits keep `lend` there in
;; avx512, off the typed MIR path that `pick` takes.
(defstruct Titles
  (a i64)
  (name String)
  (b i64)
  (title String)
  (c i64))

(define (make-titles [k : i64]) : Titles
  (Titles k "four" (+ k 40) "sixsix" (+ k 30)))

(define (lend
  [s : String]
  [xs : (& (__tl_dyn-array f64))]
  [out : (&mut (__tl_dyn-array u64))]
  [seed : i64]
  [t : i64]) : i64
  (let
    [n : Titles (make-titles 1)]
    [add : u64 (cast (+ (* seed 10) (* t 100)) : u64)]
    [r
      (if (< seed t)
        (& n.title)
        (if (< t t)
          (& n.name)
          (& s)))]
    (foreach
      ([i : i64 0 (array-length xs)])
      (set! (array-ref out i) (+ add (math.f64-to-bits (array-ref xs i)))))
    (string.string-length r)))

(define (lend-is? [n : i64] [seed : i64] [want : i64] [cell : u64]) : bool
  (let
    [xs : (__tl_dyn-array f64) (__tl_make-array f64 9)]
    [out : (__tl_dyn-array u64) (__tl_make-array u64 9)]
    [got : i64
      (lend
        (if (> n 5)
          "eleven chars"
          "one")
        (& xs)
        (&mut out)
        seed
        5)]
    [ok : bool (= got want)]
    (for [i (iterator.range 0 9)]
      (when (!= (array-ref out i) cell) (set! ok false)))
    ok))

(define (main) : i64
  (if (and
    (= (pick 7 5) 21)
    (= (pick 3 5) 41)
    (= (null-probe) 0)
    (lend-is? 7 7 12 570)
    (lend-is? 3 7 3 570)
    (lend-is? 3 3 6 530))
    42
    1))