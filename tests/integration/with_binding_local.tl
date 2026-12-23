;; #12541: writing a `with` binding leaves the local it was read from as it was.
(defstruct S
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(define (drop-s [_s : S]) : unit
  unit)

(define (main) : i64
  (let
    [s (S 1 2 3 4)]
    (with
      ([o s drop-s])
      (let
        [p (& s)]
        (set! o.a 5)
        p.a))))