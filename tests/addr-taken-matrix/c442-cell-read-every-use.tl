;; Expected exit 42 at --opt-level 0, 1, 2 and s.
;;
;; A global that nothing writes may be read again at each use of a value loaded from it.
;; Each global here looks like one, but something writes it, and the second use must
;; still see the value of the one load. The exit is the first wrong one. (C442 PR 5)
(import stdlib.io)

(define by-function : i64
  5)
(define by-callee : i64
  5)
(define by-pointer : i64
  5)
(define by-number : i64
  5)
(define by-borrow : i64
  5)
(define by-kept-pointer : i64
  5)
(define at-startup : i64
  (+ (io.arg-count) 4))
(define after-startup : i64
  (+ at-startup 1))
(define constant : i64
  5)
(define kept : (MutPtr i64)
  (unsafe
    (ptr-addr-of by-kept-pointer)))

(define (write-function)
  (:cold) : unit
  (set! by-function 90))

(define (write-deep [k : i64])
  (:cold) : unit
  (if (> k 0)
    (write-deep (- k 1))
    (set! by-callee 90)))

(define (write-pointer [p : (MutPtr i64)])
  (:cold) : unit
  (unsafe
    (ptr-write! p 90)))

(define (write-number [a : u64])
  (:cold) : unit
  (unsafe
    (ptr-write! (int->ptr a : (MutPtr i64)) 90)))

(define (write-borrow [p : (&mut i64)])
  (:cold) : unit
  (set! (deref p) 90))

(define (write-kept)
  (:cold) : unit
  (unsafe
    (ptr-write! kept 90)))

(define (nothing [n : i64])
  (:cold) : i64
  n)

;; Each reads its global once: x * n + x, with the write in between, is 5n + 5.
(define (function-case [n : i64])
  (:cold) : i64
  (let
    [x by-function]
    [a (* x n)]
    (write-function)
    (+ a x)))

(define (callee-case [n : i64])
  (:cold) : i64
  (let
    [x by-callee]
    [a (* x n)]
    (write-deep 2)
    (+ a x)))

(define (pointer-case [n : i64])
  (:cold) : i64
  (let
    [x by-pointer]
    [a (* x n)]
    (write-pointer
      (unsafe
        (ptr-addr-of by-pointer)))
    (+ a x)))

(define (number-case [n : i64])
  (:cold) : i64
  (let
    [x by-number]
    [a (* x n)]
    (write-number
      (unsafe
        (ptr->int (ptr-addr-of by-number))))
    (+ a x)))

(define (borrow-case [n : i64])
  (:cold) : i64
  (let
    [x by-borrow]
    [a (* x n)]
    (write-borrow (&mut by-borrow))
    (+ a x)))

(define (kept-case [n : i64])
  (:cold) : i64
  (let
    [x by-kept-pointer]
    [a (* x n)]
    (write-kept)
    (+ a x)))

(define (branch-case [n : i64])
  (:cold) : i64
  (let
    [x by-callee]
    [a (* x n)]
    (if (> n 3)
      (begin
        (write-deep 1)
        (+ a x))
      (- a x))))

(define (startup-case [n : i64])
  (:cold) : i64
  (let
    [x at-startup]
    [a (* x n)]
    (+ (nothing a) (+ x after-startup))))

(define (constant-case [n : i64])
  (:cold) : i64
  (let
    [x constant]
    [a (nothing (* x n))]
    (if (> n 3)
      (+ a x)
      (- a x))))

(define (main) : i64
  (let
    [n (+ (io.arg-count) 6)]
    (cond
      [(!= (function-case n) 40) 1]
      [(!= (callee-case n) 40) 2]
      [(!= (pointer-case n) 40) 3]
      [(!= (number-case n) 40) 4]
      [(!= (borrow-case n) 40) 5]
      [(!= (kept-case n) 40) 6]
      [(!=
          (begin
            (set! by-callee 5)
            (branch-case n))
          40)
        7]
      [(!= (startup-case n) 46) 8]
      [(!= (constant-case n) 40) 9]
      [else 42])))