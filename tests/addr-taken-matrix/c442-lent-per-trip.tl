;; A lent local defined in a loop has one definition and a new value on every
;; trip, at one address. The address must not count as a constant of the loop:
;; an `addr_of` moved above the definition, or a load through it, would read the
;; last trip's value. Each trip lends its local to a callee that is inlined and
;; to one that is not. The tail-recursive functions become loops whose header
;; joins the values of the lent parameter.
;; Expected exit 42 at --opt-level 0, 1, 2 and s.
(import stdlib.io)
(import stdlib.string)

(define (close-code [_code : i64]) : unit
  unit)

(defstruct Owner
  (:cleanup cleanup-owner)
  (code i64 (:cleanup close-code)))

(defstruct Wide
  (:cleanup cleanup-wide)
  (code i64 (:cleanup close-code))
  (extra i64))

;; Inlined.
(define (peek [o : (& o Owner)]) : i64
  o.code)

(define (peek-wide [w : (& w Wide)]) : i64
  (+ (* w.code 3) w.extra))

;; Not inlined: recursive.
(define (far [o : (& o Owner)] [n : i64]) : i64
  (if (> n 1000)
    (far o (- n 1))
    o.code))

(define (far-wide [w : (& w Wide)] [n : i64]) : i64
  (if (> n 1000)
    (far-wide w (- n 1))
    (+ (* w.code 3) w.extra)))

(define (far-text [s : (& s str)] [n : i64]) : i64
  (if (> n 1000)
    (far-text s (- n 1))
    (string.string-length s)))

(define (text-of [n : i64]) : String
  (cond
    [(= (bit-and n 3) 0) "a"]
    [(= (bit-and n 3) 1) "bcd"]
    [(= (bit-and n 3) 2) "efghi"]
    [else "jklmnop"]))

;; No call is left in this loop, so nothing but the definition itself keeps the
;; address and the load in it.
(define (inlined-only [n : i64]) : i64
  (let
    [i : i64 0]
    [sum : i64 0]
    (while (< i n)
      (let
        [o : Owner (Owner (* i i))]
        [w : Wide (Wide (+ i 1) sum)]
        [r (& o)]
        (set! sum (+ (+ r.code (peek (& o))) (peek-wide (& w))))
        (cleanup-owner o)
        (cleanup-wide w))
      (set! i (+ i 1)))
    sum))

;; The borrow is taken and read before the trip's local of the same shape is
;; defined, and across a second local of the same type.
(define (two-locals [n : i64]) : i64
  (let
    [i : i64 0]
    [sum : i64 0]
    (while (< i n)
      (let
        [a : Owner (Owner i)]
        [ra (& a)]
        [first : i64 ra.code]
        [b : Owner (Owner (+ i 100))]
        [rb (& b)]
        (set! sum (+ sum (- (* (peek rb) 2) (+ first ra.code))))
        (cleanup-owner a)
        (cleanup-owner b))
      (set! i (+ i 1)))
    sum))

(define (both-callees [n : i64]) : i64
  (let
    [i : i64 0]
    [sum : i64 0]
    (while (< i n)
      (let
        [o : Owner (Owner (+ i 5))]
        [w : Wide (Wide i (+ i 2))]
        [s : String (text-of i)]
        [near : i64 (+ (peek (& o)) (peek-wide (& w)))]
        [away : i64 (+ (far (& o) i) (far-wide (& w) i))]
        [text : i64 (+ (far-text (& s) i) (string.string-length (& s)))]
        (set! sum (+ (* sum 3) (+ (- near away) (+ near text))))
        (cleanup-owner o)
        (cleanup-wide w))
      (set! i (+ i 1)))
    sum))

;; Only some trips lend, and the local outlives the branch that does.
(define (sometimes [n : i64]) : i64
  (let
    [i : i64 0]
    [sum : i64 0]
    (while (< i n)
      (let
        [o : Owner (Owner (* i 7))]
        (if (= (bit-and i 1) 0)
          (set! sum (+ sum (peek (& o))))
          (set! sum (- sum o.code)))
        (when (> i 3) (set! sum (+ sum (far (& o) i))))
        (cleanup-owner o))
      (set! i (+ i 1)))
    sum))

;; Lent on the way out, with a new value from the self tail call.
(define (tail-exit [s : String] [n : i64] [sum : i64]) : i64
  (if (> n 0)
    (tail-exit (text-of n) (- n 1) (+ sum (string.string-length s)))
    (+ (* sum 10) (+ (far-text (& s) n) (string.string-length s)))))

;; One site gives a new value, the other passes the parameter on.
(define (tail-some [s : String] [n : i64]) : i64
  (cond
    [(<= n 0) (+ (* 10 (far-text (& s) n)) (string.string-length s))]
    [(= n 3) (tail-some (text-of n) (- n 1))]
    [else (tail-some s (- n 1))]))

;; Two lent parameters change places on every trip.
(define (tail-swap [s : String] [t : String] [n : i64]) : i64
  (if (> n 0)
    (tail-swap t s (- n 1))
    (+ (* 10 (far-text (& s) n)) (far-text (& t) n))))

;; Lent and read on every trip, without handing the address out.
(define (tail-each [code : i64] [n : i64] [sum : i64]) : i64
  (let
    [o : Owner (Owner (+ code 1))]
    [r (& o)]
    [seen : i64 r.code]
    (cleanup-owner o)
    (if (> n 0)
      (tail-each (* seen 2) (- n 1) (+ sum seen))
      (+ sum seen))))

;; Handing the address out on every trip keeps the call a call.
(define (tail-call-out [s : String] [n : i64] [sum : i64]) : i64
  (let
    [next : i64 (+ (* sum 3) (far-text (& s) n))]
    (if (<= n 0)
      (+ next (string.string-length s))
      (tail-call-out (text-of n) (- n 1) next))))

(define (main) : i64
  (let
    [a : i64 (io.arg-count)]
    [n : i64 (+ a 5)]
    (cond
      [(!= (inlined-only n) 173) 1]
      [(!= (two-locals n) 1200) 2]
      [(!= (both-callees n) 4823) 3]
      [(!= (sometimes n) 42) 4]
      [(!= (tail-exit (text-of a) n 0) 246) 5]
      [(!= (tail-some (text-of a) n) 77) 6]
      [(!= (tail-swap (text-of a) (text-of 2) (+ n 1)) 53) 7]
      [(!= (tail-each a n 0) 374) 8]
      [(!= (tail-call-out (text-of a) n 0) 3756) 9]
      [else 42])))