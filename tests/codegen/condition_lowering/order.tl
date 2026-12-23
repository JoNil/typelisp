;; Which operands of a condition run, in which order, and where control goes.
;;
;; Every operand is a numbered leaf that appends its number to `trace` and
;; answers one bit of `inputs`. A shape states its condition twice: as source,
;; and as a table with two digits for each leaf in order, where control goes
;; when that leaf is true and when it is false. 1 to 8 name the next leaf, 9 is
;; the then side and 0 the else side. `walk` follows the table, so an expected
;; trace never comes from compiled `and`, `or`, `not` or nested `if` code.
;; Each shape runs in every position with every combination of leaf answers.
(import stdlib.io)

(define inputs : i64
  0)
(define trace : i64
  0)
(define failures : i64
  0)
(define checks : i64
  0)

(define (leaf [n : i64]) : bool
  (set! trace (+ (* trace 10) n))
  (= (bit-and (shr inputs (- n 1)) 1) 1))

(define (power [n : i64]) : i64
  (let
    [result : i64 1]
    [left : i64 n]
    (while (> left 0)
      (set! result (* result 10))
      (set! left (- left 1)))
    result))

;; Follow `table` for a condition of `leaves` leaves, tracing as `leaf` does.
(define (walk [leaves : i64] [table : i64]) : bool
  (let
    [at : i64 1]
    (while (!= (% at 9) 0)
      (let
        [answer : i64 (bit-and (shr inputs (- at 1)) 1)]
        [place : i64 (+ (* 2 (- leaves at)) answer)]
        (set! trace (+ (* trace 10) at))
        (set! at (% (/ table (power place)) 10))))
    (= at 9)))

(define (report
  [name : (& name str)]
  [position : i64]
  [mask : i64]
  [got : i64]
  [got-trace : i64]
  [want : i64]
  [want-trace : i64])
  (:cold) : unit
  (io.println
    "{} position {} inputs {}: got {} trace {}, want {} trace {}"
    name
    position
    mask
    got
    got-trace
    want
    want-trace))

;; 10 for the then side and 20 for the else side.
(define (side [taken : bool]) : i64
  (if taken
    10
    20))

(define stored : bool
  false)

;; Positions 0 to 9 of one condition. Position 6 asks again on every trip and
;; shifts the inputs between trips, for at most three trips.
(defmacro (shape [run : Expr] [condition : Expr]) : Decls
  `(begin
    (define (,run [position : i64]) : i64
      (match position
        [0
          (if ,condition
            10
            20)]
        [1
          (let
            [result : i64 20]
            (when ,condition (set! result 10))
            result)]
        [2
          (let
            [result : i64 10]
            (unless ,condition (set! result 20))
            result)]
        [3 (cond [,condition 10] [else 20])]
        [4
          (let
            [value : bool ,condition]
            (side value))]
        [5 (side ,condition)]
        [6
          (let
            [trips : i64 0]
            (while ,condition
              (+= trips 1)
              (when (= trips 3) (break))
              (set! inputs (shr inputs 1)))
            trips)]
        [7
          (set! stored ,condition)
          (side stored)]
        [8
          (if ,condition
            (return 10)
            unit)
          20]
        [_
          (if (= ,condition true)
            10
            20)]))))

;; The same positions, from the table.
(define (expected [leaves : i64] [table : i64] [position : i64]) : i64
  (if (= position 6)
    (let
      [trips : i64 0]
      (while (walk leaves table)
        (+= trips 1)
        (when (= trips 3) (break))
        (set! inputs (shr inputs 1)))
      trips)
    (side (walk leaves table))))

(define (check
  [name : (& name str)]
  [run : (-> i64 i64)]
  [leaves : i64]
  [table : i64]
  [traced : bool]) : unit
  (let
    [mask : i64 0]
    [masks : i64 (shl 1 leaves)]
    (while (< mask masks)
      (let
        [position : i64 0]
        (while (< position 10)
          (set! inputs mask)
          (set! trace 0)
          (let
            [want : i64 (expected leaves table position)]
            [want-trace : i64
              (if traced
                trace
                0)]
            (set! inputs mask)
            (set! trace 0)
            (let
              [got : i64 (run position)]
              [got-trace : i64 trace]
              (+= checks 1)
              (when
                (!= got want)
                (+= failures 1)
                (report name position mask got got-trace want want-trace))
              (when
                (!= got-trace want-trace)
                (+= failures 1)
                (report name position mask got got-trace want want-trace))))
          (+= position 1)))
      (+= mask 1))))

(shape and-2 (and (leaf 1) (leaf 2)))

(shape and-3 (and (leaf 1) (leaf 2) (leaf 3)))

(shape or-2 (or (leaf 1) (leaf 2)))

(shape or-3 (or (leaf 1) (leaf 2) (leaf 3)))

(shape not-1 (not (leaf 1)))

(shape not-not (not (not (leaf 1))))

(shape not-and (not (and (leaf 1) (leaf 2))))

(shape not-or (not (or (leaf 1) (leaf 2))))

(shape and-nots (and (not (leaf 1)) (not (leaf 2))))

(shape or-nots (or (not (leaf 1)) (not (leaf 2)) (leaf 3)))

(shape and-of-or (and (leaf 1) (or (leaf 2) (leaf 3))))

(shape or-of-and (or (leaf 1) (and (leaf 2) (leaf 3))))

(shape or-first (and (or (leaf 1) (leaf 2)) (leaf 3)))

(shape and-first (or (and (leaf 1) (leaf 2)) (leaf 3)))

(shape
  if-if
  (if (leaf 1)
    (leaf 2)
    (leaf 3)))

(shape
  if-not
  (if (not (leaf 1))
    (leaf 2)
    (leaf 3)))

(shape
  if-and
  (if (and (leaf 1) (leaf 2))
    (leaf 3)
    (leaf 4)))

(shape
  if-if-if
  (if (if (leaf 1)
    (leaf 2)
    (leaf 3))
    (leaf 4)
    (leaf 5)))

(shape
  if-true
  (if (leaf 1)
    true
    (leaf 2)))

(shape
  if-false
  (if (leaf 1)
    false
    (leaf 2)))

(shape
  if-else-true
  (if (leaf 1)
    (leaf 2)
    true))

(shape
  if-swap
  (if (leaf 1)
    false
    true))

(shape cond-arms (cond [(leaf 1) (leaf 2)] [(leaf 3) (leaf 4)] [else (leaf 5)]))

(shape
  deep-or
  (or
    (and (leaf 1) (not (or (leaf 2) (leaf 3))))
    (if (leaf 4)
      (not (leaf 5))
      (leaf 6))))

(shape
  deep-and
  (and
    (or (and (leaf 1) (leaf 2)) (not (leaf 3)))
    (or (leaf 4) (and (leaf 5) (leaf 6)))))

(shape
  deep-not
  (not
    (if (not (and (leaf 1) (not (leaf 2))))
      (or (leaf 3) (not (and (leaf 4) (leaf 5))))
      (not (not (leaf 6))))))

;; Other forms as operands.
(define ignored : bool
  false)

(defenum Answer
  (Yes bool)
  (No))

(define (ask [n : i64]) : Answer
  (if (leaf n)
    (Yes true)
    (No)))

(define (second-of [_first : bool] [second : bool]) : bool
  second)

(define (two-or-three) : bool
  (or (leaf 2) (leaf 3)))

(defmacro (implies [premise : Expr] [conclusion : Expr]) : Expr
  `(or (not ,premise) ,conclusion))

(shape
  let-operand
  (and
    (let
      [first : bool (leaf 1)]
      (or first (leaf 2)))
    (leaf 3)))

(shape
  begin-operand
  (or
    (begin
      (set! ignored (leaf 1))
      (leaf 2))
    (begin
      (set! ignored (leaf 3))
      (not (leaf 4)))))

(shape
  match-bool
  (and
    (match (leaf 1)
      [true (leaf 2)]
      [false (not (leaf 3))])
    (leaf 4)))

(shape
  match-enum
  (or
    (match (ask 1)
      [(Yes yes) (and yes (leaf 2))]
      [(No) (leaf 3)])
    (leaf 4)))

(shape call-arguments (and (second-of (leaf 1) (leaf 2)) (leaf 3)))

(shape call-inside (and (leaf 1) (two-or-three) (not (leaf 4))))

(shape macro-operand (and (implies (leaf 1) (leaf 2)) (leaf 3)))

(shape macro-nested (implies (implies (leaf 1) (leaf 2)) (not (leaf 3))))

(define low-leaves : (Array i64 2)
  (array 1 2))
(define high-leaves : (Array i64 2)
  (array 3 4))

(shape
  loop-operands
  (and
    (any? [n (& low-leaves)]
      (leaf (deref n)))
    (not
      (all? [n (& high-leaves)]
        (leaf (deref n))))))

;; Operands without side effects, which an optimizer may merge or reorder.
(defmacro (pure [bit : Expr]) : Expr
  `(!= (bit-and inputs ,bit) 0))

(shape pure-and (and (pure 1) (pure 2) (pure 4)))

(shape pure-or (or (pure 1) (not (pure 2)) (pure 4)))

(shape
  pure-if
  (if (pure 1)
    (not (pure 2))
    (or (pure 4) (pure 8))))

(shape
  pure-deep
  (not
    (or
      (and (pure 1) (not (pure 2)))
      (if (pure 4)
        (pure 8)
        (not (pure 16))))))

(define (check-shapes) : unit
  (check "and-2" and-2 2 2090 true)
  (check "and-3" and-3 3 203090 true)
  (check "or-2" or-2 2 9290 true)
  (check "or-3" or-3 3 929390 true)
  (check "not-1" not-1 1 09 true)
  (check "not-not" not-not 1 90 true)
  (check "not-and" not-and 2 2909 true)
  (check "not-or" not-or 2 0209 true)
  (check "and-nots" and-nots 2 0209 true)
  (check "or-nots" or-nots 3 293990 true)
  (check "and-of-or" and-of-or 3 209390 true)
  (check "or-of-and" or-of-and 3 923090 true)
  (check "or-first" or-first 3 323090 true)
  (check "and-first" and-first 3 239390 true)
  (check "if-if" if-if 3 239090 true)
  (check "if-not" if-not 3 329090 true)
  (check "if-and" if-and 4 24349090 true)
  (check "if-if-if" if-if-if 5 2345459090 true)
  (check "if-true" if-true 2 9290 true)
  (check "if-false" if-false 2 0290 true)
  (check "if-else-true" if-else-true 2 2990 true)
  (check "if-swap" if-swap 1 09 true)
  (check "cond-arms" cond-arms 5 2390459090 true)
  (check "deep-or" deep-or 6 244349560990 true)
  (check "deep-and" deep-and 6 234304956090 true)
  (check "deep-not" deep-not 6 233604509009 true)
  (check "let-operand" let-operand 3 323090 true)
  (check "begin-operand" begin-operand 4 22934409 true)
  (check "match-bool" match-bool 4 23400490 true)
  (check "match-enum" match-enum 4 23949490 true)
  (check "call-arguments" call-arguments 3 223090 true)
  (check "call-inside" call-inside 4 20434009 true)
  (check "macro-operand" macro-operand 3 233090 true)
  (check "macro-nested" macro-nested 3 233909 true)
  (check "loop-operands" loop-operands 4 32304909 true)
  (check "pure-and" pure-and 3 203090 false)
  (check "pure-or" pure-or 3 923990 false)
  (check "pure-if" pure-if 4 23099490 false)
  (check "pure-deep" pure-deep 5 2330450990 false))

;; Operands whose value is used twice or that all run have no table. Each row
;; gives the inputs, the result and the trace.
(define (check-row
  [name : (& name str)]
  [run : (-> i64)]
  [inputs-in : i64]
  [want : i64]
  [want-trace : i64]) : unit
  (set! inputs inputs-in)
  (set! trace 0)
  (let
    [got : i64 (run)]
    [got-trace : i64 trace]
    (+= checks 1)
    (when
      (or (!= got want) (!= got-trace want-trace))
      (+= failures 1)
      (report name -1 inputs-in got got-trace want want-trace))))

(define (compare-operands) : i64
  (if (= (and (leaf 1) (leaf 2)) (or (leaf 3) (leaf 4)))
    10
    20))

(define (argument-list [a : bool] [b : bool] [c : bool]) : i64
  (+
    (if a
      100
      200)
    (if b
      10
      20)
    (if c
      1
      2)))

(define (bool-arguments) : i64
  (argument-list (and (leaf 1) (leaf 2)) (not (leaf 3)) (or (leaf 4) (leaf 5))))

(defstruct Flags
  (low bool)
  (high bool))

(define (bool-fields) : i64
  (let
    [flags : Flags (Flags (or (leaf 1) (leaf 2)) (and (leaf 3) (leaf 4)))]
    [held : (Array bool 2) (array (not flags.low) (and flags.high (leaf 5)))]
    (argument-list flags.low (array-ref held 0) (array-ref held 1))))

;; The operand reads `n` before a later operand changes it.
(define (write-between-operands) : i64
  (let
    [n : i64 1]
    (if (and
      (= n 1)
      (begin
        (+= n 1)
        (leaf 1))
      (= n 2)
      (or
        (begin
          (+= n 1)
          (leaf 2))
        (= n 3)))
      (+ 100 n)
      (+ 200 n))))

(define (return-in-and) : i64
  (if (and (leaf 1) (or (leaf 2) (return 30)) (leaf 3))
    10
    20))

(define (return-in-nested) : i64
  (if (or
    (if (leaf 1)
      (return 31)
      (leaf 2))
    (not
      (begin
        (when (leaf 3) (return 32))
        (leaf 4))))
    10
    20))

(define (return-in-value) : i64
  (let
    [value : bool (or (leaf 1) (and (leaf 2) (return 33)))]
    (side value)))

;; Two inputs for each trip. Counts the trips and the trips that got past the
;; condition's body.
(define (break-in-condition) : i64
  (let
    [trips : i64 0]
    [passed : i64 0]
    (while (< trips 5)
      (+= trips 1)
      (when (or (leaf 1) (and (leaf 2) (break))) (+= passed 1))
      (set! inputs (shr inputs 2)))
    (+ (* 10 trips) passed)))

(define (continue-in-condition) : i64
  (let
    [trips : i64 0]
    [passed : i64 0]
    [ends : i64 0]
    (while (< trips 4)
      (+= trips 1)
      (set! inputs (shr inputs 2))
      (unless (and (leaf 1) (or (leaf 2) (continue))) (+= passed 1))
      (+= ends 1))
    (+ (* 100 trips) (* 10 passed) ends)))

;; The condition of a `while` is outside its body, so this break leaves the
;; outer loop.
(define (break-in-while-condition) : i64
  (let
    [trips : i64 0]
    [inner : i64 0]
    [ends : i64 0]
    (while (< trips 3)
      (+= trips 1)
      (while (and (leaf 1) (or (leaf 2) (break)))
        (+= inner 1)
        (set! inputs (shr inputs 2)))
      (set! inputs (shr inputs 2))
      (+= ends 1))
    (+ (* 100 trips) (* 10 inner) ends)))

(define (check-rows) : unit
  (check-row "compare-operands" compare-operands 0 10 134)
  (check-row "compare-operands" compare-operands 1 10 1234)
  (check-row "compare-operands" compare-operands 3 20 1234)
  (check-row "compare-operands" compare-operands 4 20 13)
  (check-row "compare-operands" compare-operands 7 10 123)
  (check-row "compare-operands" compare-operands 11 10 1234)
  (check-row "bool-arguments" bool-arguments 0 212 1345)
  (check-row "bool-arguments" bool-arguments 3 112 12345)
  (check-row "bool-arguments" bool-arguments 12 221 134)
  (check-row "bool-arguments" bool-arguments 19 111 12345)
  (check-row "bool-fields" bool-fields 0 212 123)
  (check-row "bool-fields" bool-fields 1 122 13)
  (check-row "bool-fields" bool-fields 14 122 12345)
  (check-row "bool-fields" bool-fields 28 211 12345)
  (check-row "write-between-operands" write-between-operands 0 202 1)
  (check-row "write-between-operands" write-between-operands 1 103 12)
  (check-row "write-between-operands" write-between-operands 3 103 12)
  (check-row "return-in-and" return-in-and 0 20 1)
  (check-row "return-in-and" return-in-and 1 30 12)
  (check-row "return-in-and" return-in-and 3 20 123)
  (check-row "return-in-and" return-in-and 7 10 123)
  (check-row "return-in-nested" return-in-nested 0 10 1234)
  (check-row "return-in-nested" return-in-nested 1 31 1)
  (check-row "return-in-nested" return-in-nested 2 10 12)
  (check-row "return-in-nested" return-in-nested 4 32 123)
  (check-row "return-in-nested" return-in-nested 8 20 1234)
  (check-row "return-in-value" return-in-value 0 20 12)
  (check-row "return-in-value" return-in-value 1 10 1)
  (check-row "return-in-value" return-in-value 2 33 12)
  (check-row "break-in-condition" break-in-condition 0 50 1212121212)
  (check-row "break-in-condition" break-in-condition 33 31 11212)
  (check-row "continue-in-condition" continue-in-condition 720 423 112121)
  (check-row "break-in-while-condition" break-in-while-condition 0 303 111)
  (check-row "break-in-while-condition" break-in-while-condition 7 110 1212))

(define (main) : i64
  (check-shapes)
  (check-rows)
  (io.println "{} checks, {} failures" checks failures)
  (if (= failures 0)
    0
    1))