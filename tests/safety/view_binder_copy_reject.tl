;; #12723: a copy of a `match` binder borrows all of the part the binder stands
;; for, so no part of it is written while the copy is still used. The error
;; names the binder and shows the way out; view_owned_rewrites_ok.tl has it.
(defstruct K
  (b (Box i64))
  (n i64))

(defenum E
  (Y K)
  (N))

(defstruct I
  (k K)
  (n i64))

(defstruct H
  (e E)
  (i I))

(define (enum-binder [h : (&mut q H)]) : i64
  (match h.e
    [(Y p)
      (let
        [t p]
        (begin
          (set! p.n 5)
          (+ (deref t.b) p.n)))]
    [(N) 0]))

(define (struct-binder [h : (&mut q H)]) : i64
  (match h.i
    [(I p _)
      (let
        [t p]
        (begin
          (set! (deref p.b) 5)
          (deref t.b)))]))

(define (joined-copy [h : (&mut q H)]) : i64
  (match h.e
    [(Y p)
      (let
        [t
          (if (> p.n 0)
            p
            h.i.k)]
        (begin
          (set! (deref p.b) 5)
          (deref t.b)))]
    [(N) 0]))

(define (written-copy [h : (&mut q H)]) : i64
  (match h.e
    [(Y p)
      (let
        [t p]
        (begin
          (set! t.n 5)
          p.n))]
    [(N) 0]))

(define (main) : i64
  0)