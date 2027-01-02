;; #13450 sibling: type-punned `(MutPtr u8)` cast to `(MutPtr String)` inside
;; `(in-arena (deref h) ...)` must be rejected with E0205.
(import stdlib.arena)
(import stdlib.string)

(defstruct Cell
  (text String))

(define (cb [p : (MutPtr u8)]) : unit
  (unsafe
    (ptr-write!
      (ptr-cast p : (MutPtr String))
      (string.append "aaaaaaaa" "bbbbbbbb"))))

(define (feed [h : (& arena.Arena)] [p : (MutPtr u8)]) : unit
  (in-arena (deref h) (cb p)))

(define (main) : i64
  (let
    [c (Cell "k")]
    (let
      [a (arena.make)]
      (feed
        (& a)
        (unsafe
          (ptr-cast (ptr-addr-of c.text) : (MutPtr u8))))
      (arena.destroy-safe! a))
    (with-arena
      q
      (let
        [_s (string.append "XXXXXXXX" "YYYYYYYY")]
        (if (string.string=? c.text "aaaaaaaabbbbbbbb")
          0
          7)))))