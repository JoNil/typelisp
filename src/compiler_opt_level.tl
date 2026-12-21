;; Optimization levels shared by CLI, optimizer, and backend dispatch.
(define (opt-level-size? [level : i64]) : bool
  (= level 3))

(define (opt-level-full? [level : i64]) : bool
  (>= level 2))

(define (opt-level-speed? [level : i64]) : bool
  (= level 2))

;; Every level emits through typed MIR except -O0 with debug info, whose DWARF
;; parameter locations only the legacy text backend writes.
(define (opt-level-mir-asm? [level : i64] [debug? : bool]) : bool
  (or (>= level 1) (not debug?)))