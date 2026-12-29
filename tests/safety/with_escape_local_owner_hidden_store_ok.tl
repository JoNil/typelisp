;; #12870 safe twin: a local non-escaping `arena.make` owner cannot be aliased
;; by a global, so `with-escape` over it accepts calls with hidden stores.
(import stdlib.arena)
(import stdlib.string)

(define saved : String
  "")
(define global-arena : arena.Arena
  (arena.make))

(define (keep) : unit
  (set! saved (string.append "aaaaaaaa" "bbbbbbbb")))

(define (hide) : unit
  (in-arena global-arena (keep)))

(define (main) : i64
  (let
    [local (arena.make)]
    (with-escape local (hide))
    (arena.destroy-safe! local)
    (string.string-length (& saved))))