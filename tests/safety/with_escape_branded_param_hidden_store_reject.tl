;; #12870: `with-escape` does not trust a branded reference parameter, because
;; a caller can pass a global's handle through a bare parameter into it.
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

(define (run-branded [s : (& (arena.Arena r))]) : unit
  (with-escape (deref s) (hide)))

(define (forward [a : arena.Arena]) : unit
  (run-branded (& a)))

(define (main) : i64
  (forward global-arena)
  (string.string-length (& saved)))