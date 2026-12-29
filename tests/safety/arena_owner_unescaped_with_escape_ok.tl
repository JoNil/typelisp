;; #12967 safe twin: a local unescaped `arena.make` owner can be passed to a
;; read-only helper that does not store the handle and then used with `with-escape`.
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

(define (inspect [_a : (& arena.Arena)]) : i64
  1)

(define (main) : i64
  (let
    [a (arena.make)]
    [_n (inspect (& a))]
    (with-escape a (h))
    (arena.destroy-safe! a)
    (string.string-length (& saved))))