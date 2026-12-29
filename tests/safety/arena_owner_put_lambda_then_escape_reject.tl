;; #12967: escaping a local `arena.make` handle via a local lambda into a
;; global rejects a subsequent `with-escape` over that local owner.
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

(define (go) : unit
  (let
    [a (arena.make)]
    [f
      (lambda ([x : arena.Arena]) : unit
        (set! g x))]
    (f a)
    (with-escape a (h))))

(define (main) : i64
  (go)
  (string.string-length (& saved)))