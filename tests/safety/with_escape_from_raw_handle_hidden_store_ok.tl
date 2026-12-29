;; #12870 safe twin: `(unsafe (arena.from-raw-handle ...))` is explicitly
;; trusted by `with-escape` when unsafe code answers for the raw handle.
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
    [raw (arena.raw-handle local)]
    (with-escape
      (unsafe
        (arena.from-raw-handle raw))
      (hide))
    (arena.destroy-safe! local)
    (string.string-length (& saved))))