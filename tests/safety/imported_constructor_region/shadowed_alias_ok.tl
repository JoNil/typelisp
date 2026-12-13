;; #11675: a value named like the import alias hides it (SPEC 4.4.3). `h.Named`
;; then calls the function in its field, which may borrow a lent arena's value.
(import stdlib.arena)
(import stdlib.string)
(import holders as h)

(defstruct Calls
  (Named (-> String i64 i64))
  (n i64))

(define (size [text : String] [n : i64]) : i64
  (+ n (string.string-length text)))

(define (lend [h : Calls] [a : arena.Arena]) : i64
  (let
    [text (in-arena a (string.append "x" "y"))]
    (h.Named text 4)))

(define (main) : i64
  (let
    [a : arena.Arena (arena.make)]
    [n : i64 (lend (Calls size 1) a)]
    (arena.destroy-safe! a)
    n))