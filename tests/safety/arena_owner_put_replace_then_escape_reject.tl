;; #12967: escaping a local `arena.make` handle via `replace!` on a global
;; rejects a subsequent `with-escape` over that local owner.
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
  (let
    [_old (replace! g a)]
    unit))

(define (go) : unit
  (let
    [a (arena.make)]
    (put a)
    (with-escape a (h))))

(define (main) : i64
  (go)
  (string.string-length (& saved)))