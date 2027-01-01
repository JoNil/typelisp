(import stdlib.atomic as atomics)
(import stdlib.comptime)
(import stdlib.io)
(import stdlib.string)

;; A trap reports the line it was written on, also when a macro made the
;; function or the node, when the register allocator renamed the result, and in
;; both copies of an unswitched loop.
(defmacro (define-ops) : Decls
  `(begin
    (define (pick [a : (& (Array i64 4))] [i : i64]) : i64
      (array-ref a i))
    (define (halve [a : i64] [b : i64]) : i64
      (/ a b))
    (define (move-up [a : i64] [b : i64]) : i64
      (shl a b))
    (define (fail [a : i64]) : i64
      (begin
        (when (> a 5) (io.panic "boom"))
        a))))

(define-ops)

(define values : (Array i64 2)
  (array 4 5))
(define place : i64
  0)

(defmacro (pick-made) : Expr
  (comptime.expr-array-ref
    (comptime.expr-var "values")
    (comptime.expr-var "place")))

(define (seen [x : i64]) : i64
  (if (> x 200)
    (+ 1 (seen (- x 7)))
    (string.>int (io.arg (+ 1 (bit-and x 1))))))

;; Seven remainders live across a call: more than the registers a call keeps,
;; so some of them move into other registers before it.
(define (crowded [d : i64]) : i64
  (let
    [sum : i64 0]
    [q0 : i64 (% 70 (- d 0))]
    [q1 : i64 (% 71 (- d 1))]
    [q2 : i64 (% 72 (- d 2))]
    [q3 : i64 (% 73 (- d 3))]
    [q4 : i64 (% 74 (- d 4))]
    [q5 : i64 (% 75 (- d 5))]
    [q6 : i64 (% 76 (- d 6))]
    (set! sum (bit-xor (+ sum q0) 3))
    (set! sum (bit-xor (+ sum q1) 4))
    (set! sum (bit-xor (+ sum q2) 5))
    (set! sum (bit-xor (+ sum q3) 6))
    (set! sum (bit-xor (+ sum q4) 7))
    (set! sum (bit-xor (+ sum q5) 8))
    (set! sum (bit-xor (+ sum q6) 9))
    (set! sum (bit-xor (+ sum q0) 3))
    (set! sum (bit-xor (+ sum q1) 4))
    (set! sum (bit-xor (+ sum q2) 5))
    (set! sum (bit-xor (+ sum q3) 6))
    (set! sum (bit-xor (+ sum q4) 7))
    (set! sum (bit-xor (+ sum q5) 8))
    (set! sum (bit-xor (+ sum q6) 9))
    (+= sum (seen 0))
    (set! sum (bit-xor (+ sum q0) 4))
    (set! sum (bit-xor (+ sum q1) 5))
    (set! sum (bit-xor (+ sum q2) 6))
    (set! sum (bit-xor (+ sum q3) 7))
    (set! sum (bit-xor (+ sum q4) 8))
    (set! sum (bit-xor (+ sum q5) 9))
    (set! sum (bit-xor (+ sum q6) 10))
    sum))

;; `flag` is fixed for the whole loop, so -O2 makes one loop per value of it.
(define (switched
  [xs : (&mut (__tl_dyn-array i64))]
  [n : i64]
  [flag : bool]
  [d : i64]) : i64
  (let
    [i : i64 0]
    [t : i64 1]
    (while (< i n)
      (when flag (set! (array-ref xs (bit-and i 7)) t))
      (set! t (+ t (/ 100 (- d i))))
      (when flag (set! (array-ref xs (+ i d)) i))
      (set! i (+ i 1)))
    t))

;; A builtin used as a value is a function that the compiler writes.
(define (load-with
  [load : (-> (& atomics.AtomicI64Buffer) i64 i64)]
  [buf : (& atomics.AtomicI64Buffer)]
  [i : i64]) : i64
  (load buf i))

;; Views in a function a macro made: one from 0, whose two checks share an abort,
;; and one from anywhere.
(defmacro (define-views) : Decls
  `(begin
    (define (front [a : (& (__tl_dyn-array i64))] [n : i64]) : i64
      (array-length (slice-view a 0 n)))
    (define (rest-from [a : (& (__tl_dyn-array i64))] [n : i64]) : i64
      (array-length (slice-view a n 2)))))

(define-views)

(define (main) : i64
  (let
    [mode : i64 (string.>int (io.arg 1))]
    [n : i64 (string.>int (io.arg 2))]
    [four : (Array i64 4) (make-array i64 4)]
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 8)]
    (cond
      [(= mode 0) (pick (& four) n)]
      [(= mode 1) (halve 7 n)]
      [(= mode 2) (move-up 1 n)]
      [(= mode 3) (fail n)]
      [(= mode 4)
        (begin
          (set! place n)
          (pick-made))]
      [(= mode 5) (crowded n)]
      [(= mode 6) (switched (&mut xs) 8 false n)]
      [(= mode 7) (switched (&mut xs) 8 true n)]
      [(= mode 9) (front (& xs) n)]
      [(= mode 10) (rest-from (& xs) n)]
      [else
        (let
          [buf (atomics.i64-buffer 2)]
          (load-with atomics.atomic-i64-load (& buf) n))])))