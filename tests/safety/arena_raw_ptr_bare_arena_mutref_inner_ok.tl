;; Valid neighbor for #13450: `feed` over a bare `&arena.Arena` writing into a
;; `&mut Cell` whose lifetime ends before `arena.destroy-safe! a` is sound.
(import stdlib.arena)
(import stdlib.string)

(defstruct Cell
  (text String))

(define (cb [c : (&mut Cell)]) : unit
  (set! c.text (string.append "aaaaaaaa" "bbbbbbbb")))

(define (feed [h : (& arena.Arena)] [c : (&mut Cell)]) : unit
  (in-arena (deref h) (cb c)))

(define (main) : i64
  (let
    [a (arena.make)]
    (let
      [c (Cell "k")]
      (feed (& a) (&mut c))
      (let
        [ok (string.string=? c.text "aaaaaaaabbbbbbbb")]
        (arena.destroy-safe! a)
        (if ok
          42
          7)))))