;; Conditions that read a local which is written through its address.
;;
;; A local whose address is taken is memory: an operand that writes through a
;; `&mut` borrow or a pointer changes what the later operands, both branches and
;; the code after the `if` read. An operand that short-circuiting skips writes
;; nothing.
;;
;; Each function runs with `a` and `b` from 0 to 2. The result packs the side
;; taken, the local as that side read it, and the local afterwards.
(import stdlib.io)

(defstruct Pair
  (low i64)
  (high i64))

(define (result [side : i64] [inside : i64] [after : i64]) : i64
  (+ (* side 10000) (* inside 100) after))

(define (digit [flag : bool]) : i64
  (if flag
    1
    0))

;; Add `step` and answer whether the cell is above 5.
(define (raise [cell : (&mut i64)] [step : i64]) : bool
  (set! (deref cell) (+ (deref cell) step))
  (> (deref cell) 5))

(define (raise-far [cell : (&mut i64)] [step : i64])
  (:cold) : bool
  (raise cell step))

(define (store-flag [cell : (&mut bool)] [value : bool]) : bool
  (set! (deref cell) value)
  false)

;; The low field moves up by 2 as the two change places.
(define (swap-pair [pair : (&mut Pair)]) : bool
  (let
    [low : i64 pair.low]
    (set! pair.low pair.high)
    (set! pair.high (+ low 2)))
  (> pair.low 0))

(define (store-item [items : (&mut (Array i64 3))] [at : i64]) : bool
  (set! (array-ref items at) 9)
  true)

;; An earlier operand writes `n` through its address, later ones read it.
(define (pointer-write [a : i64] [b : i64]) : i64
  (let
    [n : i64 a]
    [side : i64 0]
    [inside : i64 0]
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of n))]
    (if (and
      (> n 0)
      (begin
        (unsafe
          (ptr-write! p (+ n 10)))
        (> n (+ b 10)))
      (!= n 13))
      (begin
        (set! side 1)
        (set! inside n))
      (begin
        (set! side 2)
        (set! inside n)))
    (result side inside n)))

;; A callee writes `n` through a `&mut` borrow. Both branches write again.
(define (borrow-write [a : i64] [b : i64]) : i64
  (let
    [n : i64 a]
    [side : i64 0]
    [inside : i64 0]
    (if (or (= n 1) (not (raise (&mut n) 5)) (= n (+ b 6)))
      (begin
        (set! side 1)
        (set! inside n)
        (raise (&mut n) 20)
        unit)
      (begin
        (set! side 2)
        (set! inside n)
        (raise (&mut n) 30)
        unit))
    (result side inside n)))

;; The same through a call that stays out of line.
(define (far-write [a : i64] [b : i64]) : i64
  (let
    [n : i64 a]
    [side : i64 0]
    [inside : i64 0]
    (if (not (or (= n b) (and (raise-far (&mut n) 4) (> n 5)) (= n 4)))
      (begin
        (set! side 1)
        (set! inside n))
      (begin
        (set! side 2)
        (set! inside n)
        (raise-far (&mut n) 7)
        unit))
    (result side inside n)))

;; The flag is an operand twice, and the operand between clears it.
(define (flag-cleared [a : i64] [b : i64]) : i64
  (let
    [flag : bool (> a 0)]
    [side : i64 0]
    [inside : i64 0]
    [p : (MutPtr bool)
      (unsafe
        (ptr-addr-of flag))]
    (if (and
      flag
      (begin
        (unsafe
          (ptr-write! p (> a b)))
        true)
      flag)
      (begin
        (set! side 1)
        (set! inside (digit flag)))
      (begin
        (set! side 2)
        (set! inside (digit flag))
        (unsafe
          (ptr-write! p (= b 2)))))
    (result side inside (digit flag))))

;; The mirror: `or` reads the flag, sets it, and reads it again under `not`.
(define (flag-set [a : i64] [b : i64]) : i64
  (let
    [flag : bool (= a 1)]
    [side : i64 0]
    [inside : i64 0]
    (if (or flag (store-flag (&mut flag) (>= b 1)) (not flag))
      (begin
        (set! side 1)
        (set! inside (digit flag)))
      (begin
        (set! side 2)
        (set! inside (digit flag))
        (store-flag (&mut flag) (= a 2))
        unit))
    (result side inside (digit flag))))

;; Both arms of a nested condition write the flag and then answer with it.
(define (nested-arms [a : i64] [b : i64]) : i64
  (let
    [flag : bool (= a b)]
    [side : i64 0]
    [inside : i64 0]
    [p : (MutPtr bool)
      (unsafe
        (ptr-addr-of flag))]
    (if (if flag
      (begin
        (unsafe
          (ptr-write! p (= a 2)))
        flag)
      (begin
        (unsafe
          (ptr-write! p (> a b)))
        (not flag)))
      (begin
        (set! side 1)
        (set! inside (digit flag)))
      (begin
        (set! side 2)
        (set! inside (digit flag))))
    (result side inside (digit flag))))

;; The same comparison before and after a write has two answers.
(define (same-test-twice [a : i64] [b : i64]) : i64
  (let
    [n : i64 (+ a 2)]
    [before : bool (> n 2)]
    [side : i64 0]
    [inside : i64 0]
    (if (and (> n 2) (raise-far (&mut n) (- 0 b)) (> n 2) before)
      (begin
        (set! side 1)
        (set! inside n))
      (if (> n 2)
        (begin
          (set! side 2)
          (set! inside n))
        (begin
          (set! side 3)
          (set! inside n))))
    (result side inside n)))

;; The condition is a value, and the local is read after it.
(define (stored-value [a : i64] [b : i64]) : i64
  (let
    [n : i64 a]
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of n))]
    [value : bool
      (or
        (and
          (= n b)
          (begin
            (unsafe
              (ptr-write! p 8))
            (= n b)))
        (begin
          (unsafe
            (ptr-write! p (+ n 1)))
          (> n 2)))]
    [seen : i64 n]
    (unsafe
      (ptr-write! p 40))
    (result
      (if value
        1
        2)
      seen
      n)))

;; Each trip's condition moves the counter that it tests again.
(define (loop [a : i64] [b : i64]) : i64
  (let
    [n : i64 a]
    [trips : i64 0]
    [sum : i64 0]
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of n))]
    (while (and
      (< n 9)
      (begin
        (unsafe
          (ptr-write! p (+ n b 1)))
        true)
      (!= n 7))
      (+= trips 1)
      (+= sum n))
    (result trips sum n)))

;; A field and its neighbour, written through a borrow of the whole struct.
(define (fields [a : i64] [b : i64]) : i64
  (let
    [pair : Pair (Pair a b)]
    [side : i64 0]
    [inside : i64 0]
    (if (or
      (and (= pair.low 1) (swap-pair (&mut pair)) (= pair.high 3))
      (> pair.low 1))
      (begin
        (set! side 1)
        (set! inside pair.low))
      (begin
        (set! side 2)
        (set! inside pair.low)
        (swap-pair (&mut pair))
        unit))
    (result side inside (+ (* 10 pair.low) pair.high))))

;; An array element, written through a borrow of the array.
(define (element [a : i64] [b : i64]) : i64
  (let
    [items : (Array i64 3) (array a 5 6)]
    [side : i64 0]
    [inside : i64 0]
    (if (and
      (!= (array-ref items a) 5)
      (store-item (&mut items) b)
      (= (array-ref items a) 9))
      (begin
        (set! side 1)
        (set! inside (array-ref items a)))
      (begin
        (set! side 2)
        (set! inside (array-ref items b))))
    (result side inside (array-ref items a))))

;; The pointer names one of two locals, chosen at run time.
(define (either-local [a : i64] [b : i64]) : i64
  (let
    [x : i64 1]
    [y : i64 2]
    [side : i64 0]
    [inside : i64 0]
    [p : (MutPtr i64)
      (unsafe
        (if (= a 0)
          (ptr-addr-of x)
          (ptr-addr-of y)))]
    (if (or
      (> x 1)
      (begin
        (unsafe
          (ptr-write! p (+ b 1)))
        (= x 2))
      (and (= y 2) (!= b 1)))
      (begin
        (set! side 1)
        (set! inside (+ (* 10 x) y)))
      (begin
        (set! side 2)
        (set! inside (+ (* 10 x) y))
        (unsafe
          (ptr-write! p 7))))
    (result side inside (+ (* 10 x) y))))

;; The write stands when a later operand leaves the function.
(define (leave [cell : (&mut i64)] [b : i64]) : i64
  (if (and (= (deref cell) 5) (raise cell 1) (> b 0))
    1
    (if (or (not (raise cell 2)) (= b 1) (return 3))
      2
      4)))

(define (early-return [a : i64] [b : i64]) : i64
  (let
    [n : i64 (+ a 3)]
    [side : i64 (leave (&mut n) b)]
    (result side 0 n)))

(define checks : i64
  0)
(define failures : i64
  0)

;; `want` lists b = 0, 1, 2 for a = 0, then for 1 and 2.
(define (check
  [name : (& name str)]
  [run : (-> i64 i64 i64)]
  [want : (Array i64 9)]) : unit
  (let
    [row : i64 0]
    (while (< row 9)
      (let
        [got : i64 (run (/ row 3) (% row 3))]
        (+= checks 1)
        (when
          (!= got (array-ref want row))
          (+= failures 1)
          (io.println
            "{} {} {}: got {}, want {}"
            name
            (/ row 3)
            (% row 3)
            got
            (array-ref want row))))
      (+= row 1))))

(define (main) : i64
  (check
    "pointer-write"
    pointer-write
    (array 20000 20000 20000 11111 21111 21111 11212 11212 21212))
  (check
    "borrow-write"
    borrow-write
    (array 10525 10525 10525 10121 10121 10121 20737 10727 20737))
  (check
    "far-write"
    far-write
    (array 20007 20411 20411 10505 20108 10505 20613 20613 20209))
  (check
    "flag-cleared"
    flag-cleared
    (array 20000 20000 20001 10101 20000 20001 10101 10101 20001))
  (check
    "flag-set"
    flag-set
    (array 10000 20100 20100 10101 10101 10101 10000 20101 20101))
  (check
    "nested-arms"
    nested-arms
    (array 20000 10000 10000 20101 20000 10000 20101 20101 10101))
  (check
    "same-test-twice"
    same-test-twice
    (array 30202 30202 30202 20303 30202 30101 20404 20303 30202))
  (check
    "stored-value"
    stored-value
    (array 10940 20140 20140 20240 10940 20240 10340 10340 10940))
  (check
    "loop"
    loop
    (array 62107 53010 31809 52007 20807 10407 41807 42810 32411))
  (check
    "fields"
    fields
    (array 20002 20012 20022 20032 10113 10223 10220 10221 10222))
  (check
    "element"
    element
    (array 10909 20900 20900 20105 20505 20605 20906 20906 10909))
  (check
    "either-local"
    either-local
    (array 11212 12222 13232 21117 21217 21317 21117 21217 21317))
  (check
    "early-return"
    early-return
    (array 20005 20005 20005 30006 20006 30006 30008 10006 10006))
  (io.println "{} checks, {} failures" checks failures)
  (if (= failures 0)
    0
    1))