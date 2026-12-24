;; A global's address in an owner that a loop lends. The optimizer goes over a loop more than
;; once: after the first time the `lend` is the owner's only reader left, and forwarding the
;; global's address must not delete the owner's definition then.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(define cell : i64
  7)

(define (close-at [_p : (MutPtr i64)]) : unit
  unit)

(defstruct Own
  (:cleanup drop-own)
  (at (MutPtr i64) (:cleanup close-at)))

;; Not inlined: recursive. Reads the owner, not what it points to.
(define (names? [o : (& Own)] [p : (MutPtr i64)] [n : i64]) : i64
  (if (> n 1000)
    (names? o p (- n 1))
    (if (unsafe
      (= (ptr->int o.at) (ptr->int p)))
      14
      1)))

(define (main) : i64
  (let
    [own : Own
      (Own
        (unsafe
          (ptr-addr-of cell)))]
    [sum : i64 0]
    [i : i64 0]
    (while (< i 3)
      (set!
        sum
        (+
          sum
          (names?
            (& own)
            (unsafe
              (ptr-addr-of cell))
            i)))
      (set! i (+ i 1)))
    (drop-own own)
    sum))