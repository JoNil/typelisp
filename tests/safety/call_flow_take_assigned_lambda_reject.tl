;; #11653: a local that named a lambda may, once assigned, be any function.
(import stdlib.arena)
(import stdlib.string)

(defstruct HS
  (s String)
  (n i64))

(define g : String
  "")

(define (keep [s : String]) : unit
  (set! g s))

(define (pass [m : (&mut HS)]) : unit
  (let
    [f : (-> String unit)
      (lambda ([s : String]) : unit
        unit)]
    (set! f keep)
    (f (replace! m.s ""))))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (HS (string.append "ab" "cd") 1))]
    (pass (&mut h))
    (arena.destroy-safe! o)
    (string.string-length (string.append (string.copy (& g)) "x"))))