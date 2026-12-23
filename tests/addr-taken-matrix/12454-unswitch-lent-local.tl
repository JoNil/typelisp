;; #12454 for a value: a local defined in the loop and lent to a shared borrow
;; only on the way out. An unswitched copy that renamed `o` must not leave the
;; borrow at a variable the copy never set.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(import stdlib.io)

(define (close-code [_code : i64]) : unit
  unit)

(defstruct Owner
  (:cleanup cleanup-owner)
  (code i64 (:cleanup close-code)))

(define (code-of [o : (& o Owner)] [n : i64]) : i64
  (if (> n 1000)
    (code-of o (- n 1))
    o.code))

(define (find
  [xs : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [flag : bool]
  [q : i64]) : i64
  (let
    [i : i64 0]
    (while (< i n)
      (when flag (set! (array-ref xs (bit-and i 7)) q))
      (let
        [o : Owner (Owner (+ (* i 7) q))]
        (when
          (> o.code 20)
          (let
            [seen : i64 (code-of (& o) q)]
            (cleanup-owner o)
            (return seen)))
        (cleanup-owner o))
      (when flag (set! (array-ref xs (bit-and i 3)) i))
      (set! i (+ i 1)))
    0))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (cond
      [(!= (find (&mut xs) (+ a 6) (> a 1) a) 22) 1]
      [(!= (find (&mut xs) (+ a 6) (> a 0) a) 22) 2]
      [else 42])))