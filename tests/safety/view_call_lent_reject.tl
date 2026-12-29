;; #12730: what a call or another form gives as a view is read-only, also
;; through `&mut`: the write would be lost. The error shows the forms that work (view_match_ok.tl).
(defstruct K
  (b (Box i64))
  (n i64))

(defstruct I
  (k K)
  (t (Tuple K i64)))

(define (add [k : (&mut K)]) : unit
  (set! k.n (+ k.n 1)))

(define (view [i : (&mut r I)]) : (in r K)
  i.k)

(define (lent [i : (&mut q I)]) : unit
  (add (&mut (view i))))

(define (formed [i : (&mut q I)]) : unit
  (add
    (&mut
      (begin
        (add (&mut i.k))
        (tuple-ref i.t 0)))))

(define (main) : i64
  0)