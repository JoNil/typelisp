;; A trap in one operand of a condition. The arguments are the form and the
;; three values its operands use, so a run picks the operand that traps.
;;
;; Each operand writes its number once it has run, so a trap leaves the numbers
;; of the operands before it. A run without a trap ends with the side taken.
(import stdlib.io)
(import stdlib.string)
(import trap_macros as macros)

(define (ran [operand : i64] [answer : bool]) : bool
  (io.print "{}" operand)
  answer)

(define (took [side : (& side str)]) : i64
  (io.println "{}" side)
  0)

;; Array bounds, one operand on each line.
(define (bounds-and
  [items : (& items (Slice i64))]
  [a : i64]
  [b : i64]
  [c : i64]) : i64
  (if (and
    (ran 1 (= (array-ref items a) 0))
    (ran 2 (= (array-ref items b) 0))
    (ran 3 (= (array-ref items c) 0)))
    (took "then")
    (took "else")))

;; Division by zero under `or`, as a plain value.
(define (divide-or [a : i64] [b : i64] [c : i64]) : i64
  (let
    [value : bool
      (or
        (ran 1 (= (/ 600001 a) 600001))
        (ran 2 (= (% 600002 b) 1))
        (ran 3 (= (/ 600003 c) 600003)))]
    (if value
      (took "then")
      (took "else"))))

;; The quotient of the smallest i64 and -1 does not fit.
(define (overflow-nested [a : i64] [b : i64] [c : i64]) : i64
  (let
    [least : i64 (shl 1 63)]
    (when
      (if (not (ran 1 (< (/ least a) 0)))
        (ran 2 (< (/ least b) 0))
        (ran 3 (< (/ least c) 0)))
      (return (took "then")))
    (took "else")))

;; A shift count, in the condition of a loop.
(define (shift-while [a : i64] [b : i64] [c : i64]) : i64
  (while (and
    (ran 1 (!= (shl 1 a) 0))
    (or
      (ran 2 (= (shr 700064 b) 700064))
      (not (ran 3 (= (shl 700003 c) 700003)))))
    (return (took "then")))
  (took "else"))

;; No operand has a side effect, and all three share a line.
(define (one-line [items : (& items (Slice i64))] [a : i64] [b : i64] [c : i64]) : i64
  (if (and (= (array-ref items a) 0) (= (/ 60 b) 60) (= (array-ref items c) 0))
    (took "then")
    (took "else")))

;; The same without calls around the operands, each on its own line.
(define (bare-lines
  [items : (& items (Slice i64))]
  [a : i64]
  [b : i64]
  [c : i64]) : i64
  (unless
    (or
      (!= (array-ref items a) 0)
      (!= (/ 8000060 b) 8000060)
      (!= (array-ref items c) 0))
    (return (took "else")))
  (took "then"))

(define (macro-and
  [items : (& items (Slice i64))]
  [a : i64]
  [b : i64]
  [c : i64]) : i64
  (if (macros.all-of-three items a (= (% 60 b) 0) c)
    (took "then")
    (took "else")))

(define (macro-or [items : (& items (Slice i64))] [a : i64] [b : i64] [c : i64]) : i64
  (cond
    [(macros.any-of-three items a (!= (array-ref items b) 0) c) (took "then")]
    [else (took "else")]))

;; Zero panics. The message names the operand.
(define (panics [a : i64] [b : i64] [c : i64]) : i64
  (if (and
    (or (!= a 0) (io.panic "first operand\n"))
    (or (= b 2) (!= b 0) (io.panic "second operand\n"))
    (not (and (= c 0) (io.panic "third operand\n"))))
    (took "then")
    (took "else")))

(define (main) : i64
  (let
    [items : (Array i64 4) (make-array i64 4)]
    [form : i64 (string.>int (io.arg 1))]
    [a : i64 (string.>int (io.arg 2))]
    [b : i64 (string.>int (io.arg 3))]
    [c : i64 (string.>int (io.arg 4))]
    (match form
      [0 (bounds-and (& items) a b c)]
      [1 (divide-or a b c)]
      [2 (overflow-nested a b c)]
      [3 (shift-while a b c)]
      [4 (one-line (& items) a b c)]
      [5 (bare-lines (& items) a b c)]
      [6 (macro-and (& items) a b c)]
      [7 (macro-or (& items) a b c)]
      [_ (panics a b c)])))