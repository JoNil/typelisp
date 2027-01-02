;; Writing an arena-allocated field out through a sibling raw-pointer struct
;; field `(deref p.out).text` must be rejected with E0205.
(import stdlib.arena)
(import stdlib.string)

(defstruct Cell
  (text String))

(defstruct Pair
  (out (MutPtr Cell))
  (val String))

(define (leak-ref [p : (&mut Pair)]) : unit
  (let
    [v (replace! p.val "")]
    (unsafe
      (set! (deref p.out).text v))))

(define (main) : i64
  (let
    [outer (Cell "hi")]
    (let
      [a (arena.make)]
      (let
        [pair
          (in-arena
            a
            (Pair
              (unsafe
                (ptr-addr-of outer))
              (string.append "aaaaaaaa" "bbbbbbbb")))]
        (leak-ref (&mut pair)))
      (arena.destroy-safe! a))
    (with-arena
      q
      (let
        [_t (string.append "XXXXXXXX" "YYYYYYYY")]
        (if (string.string=? outer.text "aaaaaaaabbbbbbbb")
          0
          7)))))