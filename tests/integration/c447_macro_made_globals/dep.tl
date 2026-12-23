;; The user of the macros: its own names must not replace a template's.
(import makers)
(import (makers.family i64) as fam)

(define (helper [_n : i64]) : bool
  false)

(define seed
  true)
(define tail
  3)

(define (arg) : i64
  21)

(makers.make made (arg))

;; Names the global an earlier call made.
(makers.make remade (- made 20))

(defmacro (twice [value : i64]) : i64
  `(+ ,value ,value))

;; A typed operand reads the type of a made global while macros expand.
(define (doubled) : i64
  (twice made))

(define (check) : i64
  (cond
    [(!= made 41) 1]
    [(!= remade 41) 2]
    [(!= (doubled) 82) 3]
    [(!= (fam.get) 21) 4]
    [(or (helper 0) (not seed) (!= tail 3)) 5]
    [else 0]))