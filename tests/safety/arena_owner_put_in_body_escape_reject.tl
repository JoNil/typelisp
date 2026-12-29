;; #12967: escaping a local `arena.make` handle inside the `with-escape` body
;; itself is rejected.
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
    (with-escape
      a
      (begin
        (put a)
        (h)))))

(define (main) : i64
  (go)
  (string.string-length (& saved)))