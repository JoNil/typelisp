;; `pool-grown` of `call_flow_valid_ok`, with the global's handle from a helper:
;; the checker does not look for it there.
(import stdlib.arena)
(import stdlib.string)

(define kept : String
  "")
(define pool : arena.Arena
  (arena.make))

(define (pool-arena) : arena.Arena
  pool)

(define (grow) : unit
  (set! kept (in-arena (pool-arena) (string.append "ab" "cd"))))

(define (main) : i64
  (let
    [o (arena.make)]
    (in-arena o (grow))
    (arena.destroy-safe! o)
    (string.string-length kept)))