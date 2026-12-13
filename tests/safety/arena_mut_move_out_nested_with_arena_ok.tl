;; Under a nested `with-arena` the result names only the inner region, so it may be passed by value.
(import stdlib.arena)
(import stdlib.string)

(defstruct Lx
  (src String)
  (pos i64))

(defstruct Tok
  (text String)
  (k i64))

(define (next-tok [l : (&mut Lx)]) : Tok
  (begin
    (set! l.pos (+ l.pos 1))
    (Tok (string.int->string l.pos) 1)))

(define (handle [t : Tok]) : i64
  (string.string-length (& t.text)))

(define (main) : i64
  (with-arena
    outer
    (let
      [lx (Lx (string.append "ab" "cd") 0)]
      [n (cast 0 : i64)]
      (while (< n 3)
        (with-arena
          inner
          (let
            [t (next-tok (&mut lx))]
            (set! n (+ n (handle t))))))
      n)))