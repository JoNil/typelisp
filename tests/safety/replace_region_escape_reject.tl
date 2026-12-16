;; #11916: what replace! takes out of a field of a temporary allocated inside
;; with-escape still lives there and cannot be stored in a global.
(import stdlib.arena)
(import stdlib.string)

(defstruct W
  (v String)
  (n i64))

(defstruct AH
  (a arena.Arena)
  (n i64))

(define (mks [o : arena.Arena]) : String
  (let
    [h (AH o 1)]
    (in-arena h.a (string.append "ab" "cd"))))

(define g : String
  "")

(define (main) : i64
  (let
    [o : arena.Arena (arena.make)]
    (with-escape
      o
      (begin
        (set!
          g
          (let
            [t (W (mks o) 1)]
            (replace! t.v "lit")))
        unit))
    (string.string-length (string.append g "x"))))