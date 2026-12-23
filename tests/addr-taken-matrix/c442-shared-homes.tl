;; A local whose address only shared borrows take stays a value, and the borrows
;; read the storage that holds it. The programs here either stay within that rule
;; or leave it, by writing the local by name, through `&mut` or through
;; `ptr-addr-of`, before or after the shared borrow: every read by name and
;; every read through a borrow has to see the latest value.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(import stdlib.io)
(import stdlib.string)

(define (close-code [_code : i64]) : unit
  unit)

;; A cleanup owner of one register word, and one of two.
(defstruct Owner
  (:cleanup cleanup-owner)
  (code i64 (:cleanup close-code)))

(defstruct Wide
  (:cleanup cleanup-wide)
  (code i64 (:cleanup close-code))
  (extra i64))

(defstruct Holder
  (:lifetimes r)
  (text (& r str))
  (bias i64))

;; The calls below stay calls: a recursive body is not inlined.
(define (length-of [s : (& s str)] [n : i64]) : i64
  (if (> n 1000)
    (length-of s (- n 1))
    (string.string-length s)))

(define (keep [s : (& r str)] [n : i64]) : (& r str)
  (if (> n 1000)
    (keep s (- n 1))
    s))

(define (owner-code [o : (& o Owner)]) : i64
  o.code)

(define (wide-sum [w : (& w Wide)]) : i64
  (+ w.code w.extra))

(define (set-owner! [o : (&mut o Owner)] [n : i64]) : unit
  (if (> n 1000)
    (set-owner! o (- n 1))
    (set! o.code (+ o.code 5))))

(define (set-wide! [w : (&mut w Wide)] [n : i64]) : unit
  (if (> n 1000)
    (set-wide! w (- n 1))
    (set! w.extra (+ w.extra 7))))

(define (text-of [n : i64]) : String
  (if (> n 1)
    "three"
    "one"))

;; Only shared borrows: the read by name and the reads through the borrows
;; agree.
(define (shared-only [n : i64]) : i64
  (let
    [s : String (text-of n)]
    [r (& s)]
    (+ (length-of r n) (+ (string.string-length s) (length-of (& s) n)))))

(define (mutable-after-shared [n : i64]) : i64
  (let
    [o : Owner (Owner n)]
    [w : Wide (Wide n (+ n 1))]
    [before : i64 (+ (owner-code (& o)) (wide-sum (& w)))]
    (set-owner! (&mut o) n)
    (set-wide! (&mut w) n)
    (let
      [named : i64 (+ o.code w.extra)]
      [lent : i64 (+ (owner-code (& o)) (wide-sum (& w)))]
      (cleanup-owner o)
      (cleanup-wide w)
      (+ (* before 10000) (+ (* named 100) lent)))))

(define (raw-after-shared [n : i64]) : i64
  (let
    [s : String (text-of n)]
    [before : i64 (length-of (& s) n)]
    (unsafe
      (ptr-write! (ptr-addr-of s) "four"))
    (+ (* before 100) (+ (* (string.string-length s) 10) (length-of (& s) n)))))

(define (set-after-shared [n : i64]) : i64
  (let
    [s : String (text-of n)]
    [before : i64 (length-of (& s) n)]
    (set! s "four")
    (+ (* before 100) (+ (* (string.string-length s) 10) (length-of (& s) n)))))

;; One definition that runs once per round: each round's borrow sees its value.
(define (defined-in-loop [n : i64]) : i64
  (let
    [i : i64 0]
    [sum : i64 0]
    (while (< i n)
      (let
        [s : String (text-of i)]
        (set! sum (+ (* sum 10) (length-of (& s) n)))
        (set! sum (+ sum (string.string-length s))))
      (set! i (+ i 1)))
    sum))

;; Defined before the loop, borrowed in it and written at the end of a round.
(define (written-in-loop [n : i64]) : i64
  (let
    [s : String (text-of n)]
    [i : i64 0]
    [sum : i64 0]
    (while (< i 3)
      (set! sum (+ (* sum 10) (length-of (& s) n)))
      (if (= i 0)
        (set! s "sixsix")
        unit)
      (set! i (+ i 1)))
    (+ (* sum 10) (string.string-length s))))

(define (kept-borrow [n : i64]) : i64
  (let
    [s : String (text-of n)]
    [r (keep (& s) n)]
    [more : i64 (length-of (& s) n)]
    (+ (* (length-of r n) 10) (+ more (string.string-length s)))))

(define (held-borrow [n : i64]) : i64
  (let
    [s : String (text-of n)]
    [holder (Holder (& s) n)]
    [sum : i64 (+ (length-of holder.text n) holder.bias)]
    (+ sum (string.string-length s))))

(define (parameter [s : String] [n : i64]) : i64
  (+ (* (length-of (& s) n) 10) (string.string-length s)))

(define (written-parameter [s : String] [n : i64]) : i64
  (let
    [before : i64 (length-of (& s) n)]
    (set! s "four")
    (+ (* before 10) (length-of (& s) n))))

;; The tail call gives the parameter a new value for the next round.
(define (tail-parameter [s : String] [n : i64] [sum : i64]) : i64
  (let
    [next : i64 (+ (* sum 10) (length-of (& s) 1))]
    (if (<= n 0)
      (+ next (string.string-length s))
      (tail-parameter (text-of n) (- n 1) next))))

;; The definition is a join of two values.
(define (joined [n : i64]) : i64
  (let
    [s : String
      (if (> n 1)
        (text-of n)
        (text-of (+ n 1)))]
    (+ (* (length-of (& s) n) 10) (string.string-length s))))

(define (owners [n : i64]) : i64
  (let
    [o : Owner (Owner (+ n 1))]
    [w : Wide (Wide (+ n 2) (+ n 3))]
    [seen : i64 (+ (* (owner-code (& o)) 100) (wide-sum (& w)))]
    [code : i64 (+ o.code w.extra)]
    (cleanup-owner o)
    (cleanup-wide w)
    (+ (* seen 10) code)))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [n : i64 (+ a 1)]
    (cond
      [(!= (shared-only n) 15) 1]
      [(!= (mutable-after-shared n) 71719) 2]
      [(!= (raw-after-shared n) 544) 3]
      [(!= (set-after-shared n) 544) 4]
      [(!= (defined-in-loop (+ n 1)) 670) 5]
      [(!= (written-in-loop n) 5666) 6]
      [(!= (kept-borrow n) 60) 7]
      [(!= (held-borrow n) 12) 8]
      [(!= (parameter (text-of n) n) 55) 9]
      [(!= (written-parameter (text-of n) n) 54) 10]
      [(!= (tail-parameter (text-of a) n 0) 356) 11]
      [(!= (joined a) 55) 12]
      [(!= (owners n) 3098) 13]
      [else 42])))