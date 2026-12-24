;; guarded_safe_div_hoist.tl - a guard-proved division stays below its guard (#10320).
;;
;; Each loop divides by `b` only under a guard that proves `b` nonzero. The
;; divisor is loop-invariant and the divide says that it can fault, so no pass
;; may hoist or speculate it above the guard, where it divides by zero when `b`
;; is 0. Its check is dropped only after the last pass that moves code.
;;
;;   mode 0  `(!= b 0)` guard, dividend masked to 16 bits;
;;   mode 1  `(> b 0)` guard.
;;
;; Argument 2 is `b`. With b = 0 neither loop divides and the result is 42.
;; The result is masked to a byte so the exit status is the same on every host.
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)

(define (ne-guard-probe [x : i64] [b : i64] [n : i64]) : i64
  (let
    [a : i64 (bit-and x 65535)]
    [s : i64 0]
    (begin
      (for [i (iterator.range 0 n)]
        (when (!= b 0) (+= s (+ (/ a b) i))))
      s)))

(define (gt-guard-probe [a : i64] [b : i64] [n : i64]) : i64
  (let
    [s : i64 0]
    (begin
      (for [i (iterator.range 0 n)]
        (when (> b 0) (set! s (+ s (/ a b)))))
      s)))

(define (main) : i64
  (let
    [mode : i64 (string.>int (io.arg 1))]
    [b : i64 (string.>int (io.arg 2))]
    [s : i64
      (if (= mode 0)
        (ne-guard-probe 100000 b 8)
        (gt-guard-probe 100000 b 8))]
    (bit-and (+ 42 s) 255)))