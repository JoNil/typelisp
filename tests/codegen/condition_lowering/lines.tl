;; Conditions over several lines, for a debugger that stops on each operand.
;; `ask-operand` stays a call, so every operand line keeps an instruction.
(define answers : i64
  0)

(define (ask-operand [n : i64])
  (:cold) : bool
  (set! answers (shr answers 1))
  (= (bit-and answers 1) (% n 2)))

(define (branch) : i64
  (if (and
    (ask-operand 11)
    (or
      (ask-operand 12)
      (not (ask-operand 13))
      (and (ask-operand 14) (ask-operand 15)))
    (if (ask-operand 16)
      (ask-operand 17)
      (ask-operand 18)))
    1
    2))

(define (repeat) : i64
  (let
    [trips : i64 0]
    (while (or
      (and (< trips 1000) (ask-operand 21))
      (and (> trips 2000) (ask-operand 22))
      (ask-operand 23))
      (+= trips 1))
    trips))

(define (value) : bool
  (not
    (or
      (and
        (ask-operand 31)
        (let
          [first : bool (ask-operand 32)]
          (or first (ask-operand 33))))
      (ask-operand 34))))

(define (main) : i64
  (set! answers 123456789)
  (let
    [first : i64 (branch)]
    [trips : i64 (repeat)]
    (if (value)
      first
      (+ first trips))))