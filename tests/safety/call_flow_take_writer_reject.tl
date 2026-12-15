;; #11653: a stdlib function hands content of an arena to a writer that keeps it.
(import stdlib.arena)
(import stdlib.string)
(import stdlib.format as format)

(defstruct HS
  (s String)
  (n i64))

(define gs : String
  "")

(define (w [c : i64] [d : String]) : i64
  (set! gs d)
  0)

(define (steal [s : (&mut HS)]) : String
  (replace! s.s ""))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (HS (string.append "ab" "cd") 1))]
    [f (format.formatter-writer 0 w)]
    (format.formatter-write-string! (&mut f) (steal (&mut h)))
    (arena.destroy-safe! o)
    (string.string-length (string.append gs "x"))))