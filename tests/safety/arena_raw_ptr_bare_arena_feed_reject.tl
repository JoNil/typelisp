;; #13450: helper entering `(in-arena (deref h) ...)` over a bare `&arena.Arena`
;; and storing into a `(MutPtr String)` parameter must be rejected with E0205.
(import stdlib.arena)
(import stdlib.string)

(defstruct Cell
  (text String))

(define (cb [p : (MutPtr String)]) : unit
  (unsafe
    (ptr-write! p (string.append "aaaaaaaa" "bbbbbbbb"))))

(define (feed [h : (& arena.Arena)] [p : (MutPtr String)]) : unit
  (in-arena (deref h) (cb p)))

(define (main) : i64
  (let
    [c (Cell "k")]
    (let
      [a (arena.make)]
      (feed
        (& a)
        (unsafe
          (ptr-addr-of c.text)))
      (arena.destroy-safe! a))
    (with-arena
      q
      (let
        [_s (string.append "XXXXXXXX" "YYYYYYYY")]
        (if (string.string=? c.text "aaaaaaaabbbbbbbb")
          0
          7)))))