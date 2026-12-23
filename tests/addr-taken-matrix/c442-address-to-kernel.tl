;; The kernel writes a local through an address that left as an integer. The
;; local has one definition, and a shared borrow besides, so nothing but the
;; `ptr-addr-of` says that it can change: every later read by name and through
;; a borrow has to see what the kernel stored.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(import stdlib.io)

(define (close-code [_code : i64]) : unit
  unit)

(defstruct Owner
  (:cleanup cleanup-owner)
  (code i64 (:cleanup close-code)))

(defstruct Wide
  (:cleanup cleanup-wide)
  (code i64 (:cleanup close-code))
  (extra i64))

(define (owner-code [o : (& o Owner)] [n : i64]) : i64
  (if (> n 1000)
    (owner-code o (- n 1))
    o.code))

(define (wide-extra [w : (& w Wide)] [n : i64]) : i64
  (if (> n 1000)
    (wide-extra w (- n 1))
    w.extra))

;; rt_sigprocmask(SIG_BLOCK, set, old, 8), with `set` null for a query.
(define (block-signals [set : u64] [old : u64]) : i64
  (unsafe
    (syscall 14 0 set old 8)))

(define (scalar [n : i64]) : i64
  (let
    [previous : i64 0]
    [status : i64
      (block-signals
        (cast 0 : u64)
        (unsafe
          (ptr->int (ptr-addr-of previous))))]
    (+ (* status 1000) (+ previous n))))

(define (whole [n : i64]) : i64
  (let
    [o : Owner (Owner n)]
    [before : i64 (owner-code (& o) n)]
    [status : i64
      (block-signals
        (cast 0 : u64)
        (unsafe
          (ptr->int (ptr-addr-of o))))]
    [named : i64 o.code]
    [lent : i64 (owner-code (& o) n)]
    (cleanup-owner o)
    (+ (* status 100000) (+ (* before 10000) (+ (* named 10) lent)))))

(define (field [n : i64]) : i64
  (let
    [w : Wide (Wide 7 n)]
    [before : i64 (wide-extra (& w) n)]
    [status : i64
      (block-signals
        (cast 0 : u64)
        (unsafe
          (ptr->int (ptr-addr-of w.extra))))]
    [named : i64 (+ w.extra w.code)]
    [lent : i64 (wide-extra (& w) n)]
    (cleanup-wide w)
    (+ (* status 100000) (+ (* before 10000) (+ (* named 10) lent)))))

;; The first call blocks SIGUSR1 (signal 10, bit 9), so each query stores 512.
(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [mask : i64 (* a 512)]
    [blocked : i64
      (block-signals
        (unsafe
          (ptr->int (ptr-addr-of mask)))
        (cast 0 : u64))]
    (cond
      [(!= blocked 0) 1]
      [(!= (bit-and (scalar 0) 512) 512) 2]
      [(!= (whole a) (+ 10000 (* 512 11))) 3]
      [(!= (field a) (+ 10000 (+ (* 519 10) 512))) 4]
      [else 42])))