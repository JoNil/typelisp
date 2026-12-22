;; #12474: a write through a captured raw pointer goes to its pointee, not to
;; the captured copy of the pointer.
(defstruct Cell
  (n i64))

(define (capture [p : (MutPtr Cell)]) : (-> unit)
  (lambda () : unit
    (unsafe
      (set! (deref p).n (+ (deref p).n 1)))))

(define (main) : i64
  (let
    [cell (Cell 40)]
    [f
      (capture
        (unsafe
          (ptr-addr-of cell)))]
    (f)
    (f)
    cell.n))