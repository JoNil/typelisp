;; #13450 sibling: shared `& Holder` containing a `(MutPtr String)` has
;; interior mutability and must be rejected with E0205 under bare `in-arena`.
(import stdlib.arena)
(import stdlib.string)

(defstruct Cell
  (text String))

(defstruct Holder
  (p (MutPtr String)))

(define (cb [h : (& Holder)]) : unit
  (unsafe
    (ptr-write! h.p (string.append "aaaaaaaa" "bbbbbbbb"))))

(define (feed [a : (& arena.Arena)] [h : (& Holder)]) : unit
  (in-arena (deref a) (cb h)))

(define (main) : i64
  (let
    [c (Cell "k")]
    [h
      (Holder
        (unsafe
          (ptr-addr-of c.text)))]
    (let
      [a (arena.make)]
      (feed (& a) (& h))
      (arena.destroy-safe! a))
    (with-arena
      q
      (let
        [_s (string.append "XXXXXXXX" "YYYYYYYY")]
        (if (string.string=? c.text "aaaaaaaabbbbbbbb")
          0
          7)))))