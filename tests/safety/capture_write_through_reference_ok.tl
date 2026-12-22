;; #12474: a write through a captured `&mut` reaches the referent, not the
;; capture, so every form of it stays valid.
(defstruct Wide
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(define (bump [p : (&mut i64)]) : unit
  (set! (deref p) (+ (deref p) 1)))

(define (write-all [s : (&mut Wide)] [xs : (&mut (Slice i64))]) : unit
  (let
    [f
      (lambda ([n : i64]) : unit
        (set! s.a (+ s.a n))
        (bump (&mut s.b))
        (replace! s.c n)
        (set! (array-ref xs 0) (+ (array-ref xs 0) n)))]
    (f 1)
    (f 2)))

(define (write-nested [s : (&mut Wide)]) : unit
  ((lambda () : unit
      (let
        [put
          (lambda ([n : i64]) : unit
            (set! s.d n))]
        (put 3)))))

(define (main) : i64
  (let
    [s (Wide 10 0 0 0)]
    [xs : (Array i64 2) (array 5 0)]
    (write-all (&mut s) (&mut xs))
    (write-nested (&mut s))
    ; 14 + 13 + 2 + 2 + 3 + 8
    (+ 14 s.a s.b s.c s.d (array-ref xs 0))))