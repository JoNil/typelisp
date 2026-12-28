;; Expected exit 42 at --opt-level 0, 1, 2 and s.
;;
;; Below -O2 the one use of a loaded global reads the global itself. Here something
;; changes the global between the load and that use, and the use must see the old value.
;; Each function has one kind of change and one kind of use; the exit is the number of
;; the first wrong one. The last ones have nothing in between. (C442 PR 5)
(import stdlib.io)

(define g : i64
  12)
(define d : i64
  4)
(define f : f64
  2.5)
(define out : i64
  0)
(define fixed : i64
  7)

(define (set-g! [v : i64])
  (:cold) : i64
  (begin
    (set! g v)
    v))

(define (set-d! [v : i64])
  (:cold) : i64
  (begin
    (set! d v)
    v))

(define (poke! [p : (MutPtr i64)] [v : i64])
  (:cold) : i64
  (unsafe
    (begin
      (ptr-write! p v)
      v)))

(define (three [a : i64] [b : i64] [c : i64])
  (:cold) : i64
  (+ (* a 10000) (+ (* b 100) c)))

;; a direct store
(define (store-add [n : i64])
  (:cold) : i64
  (let
    [x g]
    (set! g 90)
    (+ n x)))

(define (store-div [n : i64])
  (:cold) : i64
  (let
    [x d]
    (set! d 0)
    (/ n x)))

(define (store-mod [n : i64])
  (:cold) : i64
  (let
    [x d]
    (set! d 0)
    (% n x)))

(define (store-return)
  (:cold) : i64
  (let
    [x g]
    (set! g 90)
    x))

(define (store-less [n : i64])
  (:cold) : i64
  (let
    [x g]
    (set! g 90)
    (if (< n x)
      1
      0)))

(define (store-float [n : f64])
  (:cold) : i64
  (let
    [x f]
    (set! f 99.0)
    (cast (* n x) : i64)))

(define (store-float-return)
  (:cold) : f64
  (let
    [x f]
    (set! f 99.0)
    x))

(define (store-store)
  (:cold) : i64
  (let
    [x g]
    (set! g 90)
    (set! out x)
    (+ out g)))

(define (store-argument)
  (:cold) : i64
  (let
    [x g]
    (set! g 90)
    (three 1 x 2)))

;; through a pointer
(define (pointer-add [p : (MutPtr i64)] [n : i64])
  (:cold) : i64
  (let
    [x g]
    (unsafe
      (ptr-write! p 90))
    (+ n x)))

(define (pointer-div [p : (MutPtr i64)] [n : i64])
  (:cold) : i64
  (let
    [x d]
    (unsafe
      (ptr-write! p 0))
    (/ n x)))

;; by a callee, also as a later operand of the same expression
(define (callee-add [n : i64])
  (:cold) : i64
  (+ g (set-g! n)))

(define (callee-div [n : i64])
  (:cold) : i64
  (let
    [x d]
    (/ (set-d! n) x)))

(define (callee-argument [n : i64])
  (:cold) : i64
  (three g (set-g! n) g))

(define (callee-pointer [p : (MutPtr i64)] [n : i64])
  (:cold) : i64
  (- g (poke! p n)))

;; by the same expression
(define (same-add)
  (:cold) : i64
  (+
    g
    (begin
      (set! g 90)
      g)))

(define (same-set)
  (:cold) : i64
  (begin
    (set!
      g
      (+
        g
        (begin
          (set! g 90)
          g)))
    g))

(define (same-div)
  (:cold) : i64
  (/
    (begin
      (set! d 3)
      g)
    d))

;; in a loop, and past a branch
(define (loop-sum [n : i64])
  (:cold) : i64
  (let
    [i : i64 0]
    [s : i64 0]
    (while (< i n)
      (let
        [x g]
        (set! g (+ g 1))
        (set! s (+ (* s 3) x)))
      (+= i 1))
    s))

(define (branch-add [n : i64])
  (:cold) : i64
  (let
    [x g]
    (when (> n 3) (set! g 90))
    (+ n x)))

;; nothing in between; `fixed` is never written, and a store goes elsewhere
(define (plain [n : i64])
  (:cold) : i64
  (+ (/ n d) (+ (* n g) (% n d))))

(define (elsewhere [p : (MutPtr i64)] [n : i64])
  (:cold) : i64
  (let
    [x fixed]
    (unsafe
      (ptr-write! p n))
    (+ (* n x) out)))

(define (float-plain [n : f64])
  (:cold) : f64
  (/ (+ n f) f))

(define (reset)
  (:cold) : unit
  (begin
    (set! g 12)
    (set! d 4)
    (set! f 2.5)
    (set! out 0)))

(define (is? [got : i64] [right : i64])
  (:cold) : bool
  (begin
    (reset)
    (= got right)))

(define (main) : i64
  (let
    [n (+ (io.arg-count) 8)]
    [pg
      (unsafe
        (ptr-addr-of g))]
    [pd
      (unsafe
        (ptr-addr-of d))]
    [po
      (unsafe
        (ptr-addr-of out))]
    (cond
      [(not (is? (store-add n) 21)) 1]
      [(not (is? (store-div n) 2)) 2]
      [(not (is? (store-mod n) 1)) 3]
      [(not (is? (store-return) 12)) 4]
      [(not (is? (store-less n) 1)) 5]
      [(not (is? (store-float 4.0) 10)) 6]
      [(not (is? (cast (* 2.0 (store-float-return)) : i64) 5)) 7]
      [(not (is? (store-store) 102)) 8]
      [(not (is? (store-argument) 11202)) 9]
      [(not (is? (pointer-add pg n) 21)) 10]
      [(not (is? (pointer-div pd n) 2)) 11]
      [(not (is? (callee-add n) 21)) 12]
      [(not (is? (callee-div n) 2)) 13]
      [(not (is? (callee-argument n) 120909)) 14]
      [(not (is? (callee-pointer pg n) 3)) 15]
      [(not (is? (same-add) 102)) 16]
      [(not (is? (same-set) 102)) 17]
      [(not (is? (same-div) 4)) 18]
      [(not (is? (loop-sum 4) 498)) 19]
      [(not (is? (branch-add n) 21)) 20]
      [(not (is? (plain n) 111)) 21]
      [(not (is? (elsewhere po n) 72)) 22]
      [(not (is? (cast (float-plain 5.0) : i64) 3)) 23]
      [else 42])))