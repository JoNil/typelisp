;; #12967: a local `arena.make` owner whose handle escapes into a global cannot
;; be rewound through `arena.rewind-safe!` after a call may allocate in it.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")
(define g : arena.Arena
  (arena.make))

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (h) : unit
  (in-arena g (keep)))

(define (put [a : arena.Arena]) : unit
  (set! g a))

(define (go) : unit
  (let
    [a (arena.make)]
    (put a)
    (let
      [p (arena.phase a)]
      (h)
      (arena.rewind-safe! p))))

(define (main) : i64
  (go)
  (let
    [_t (in-arena g (string.append "XXXXXXXX" "YYYYYYYY"))]
    (if (string.string=? saved "aaaaaaaabbbbbbbb")
      0
      7)))