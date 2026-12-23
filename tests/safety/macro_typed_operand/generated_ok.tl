;; Valid operands keep their run count and the value of the `x` they name.
;; The exit code is the number of the first case that fails, or 42.
(import operand_log)
(import operand_macros_generated)
(import (operand_macros_generated.make) as ops)

(define (main) : i64
  (let
    [x : i64 5]
    (cond
      [(operand_log.wrong? (ops.drop-i64 (operand_log.i64-operand x)) 1 0 0) 1]
      [(operand_log.wrong? (ops.dup-i64 (operand_log.i64-operand x)) 2 2 5) 2]
      [(operand_log.wrong? (ops.lambda-i64 (operand_log.i64-operand x)) 4 1 5)
        3]
      [(operand_log.wrong?
          (ops.under-i64 x (cast 7 : i64) (operand_log.i64-operand x))
          3
          1
          7)
        4]
      [(operand_log.wrong?
          (ops.under-i64
            x
            "seven"
            (let
              [_y x]
              (operand_log.i64-operand 6)))
          3
          1
          6)
        5]
      [(operand_log.wrong? (ops.hide-i64 (operand_log.i64-operand x)) 5 1 5) 6]
      [(operand_log.wrong? (ops.unsafe-i64 (operand_log.i64-operand x)) 6 1 5)
        7]
      [(operand_log.wrong? (ops.own-i64 (operand_log.i64-operand x)) 8 1 5) 8]
      [(operand_log.wrong?
          (ops.drop-string (operand_log.string-operand x))
          1
          0
          0)
        9]
      [(operand_log.wrong?
          (ops.dup-string (operand_log.string-operand x))
          2
          2
          5)
        10]
      [(operand_log.wrong?
          (ops.lambda-string (operand_log.string-operand x))
          4
          1
          5)
        11]
      [(operand_log.wrong?
          (ops.under-string x (cast 7 : i64) (operand_log.string-operand x))
          3
          1
          7)
        12]
      [(operand_log.wrong?
          (ops.under-string
            x
            "seven"
            (let
              [_y x]
              (operand_log.string-operand 6)))
          3
          1
          6)
        13]
      [(operand_log.wrong?
          (ops.hide-string (operand_log.string-operand x))
          5
          1
          5)
        14]
      [(operand_log.wrong?
          (ops.unsafe-string (operand_log.string-operand x))
          6
          1
          5)
        15]
      [(operand_log.wrong?
          (ops.own-string (operand_log.string-operand x))
          8
          1
          5)
        16]
      [(operand_log.wrong? (ops.drop-unit (operand_log.unit-operand x)) 1 0 0)
        17]
      [(operand_log.wrong? (ops.dup-unit (operand_log.unit-operand x)) 2 2 5)
        18]
      [(operand_log.wrong? (ops.lambda-unit (operand_log.unit-operand x)) 4 1 5)
        19]
      [(operand_log.wrong?
          (ops.under-unit x (cast 7 : i64) (operand_log.unit-operand x))
          3
          1
          7)
        20]
      [(operand_log.wrong?
          (ops.under-unit
            x
            "seven"
            (let
              [_y x]
              (operand_log.unit-operand 6)))
          3
          1
          6)
        21]
      [(operand_log.wrong? (ops.hide-unit (operand_log.unit-operand x)) 5 1 5)
        22]
      [(operand_log.wrong? (ops.unsafe-unit (operand_log.unit-operand x)) 6 1 5)
        23]
      [(operand_log.wrong? (ops.own-unit (operand_log.unit-operand x)) 8 1 5)
        24]
      [(operand_log.wrong? (ops.retype-i64 5) 5 0 0) 25]
      [else (ops.retype-string (return 42))])))