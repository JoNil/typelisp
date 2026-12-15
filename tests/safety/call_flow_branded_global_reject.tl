;; #11653: a parameter that names its arena does not name the phase its content
;; was allocated in: what `put` leaves in a global ends with the phase.
(import stdlib.arena)
(import stdlib.string)

(define kept : String
  "")

(define (put [_a : (& x (arena.Arena r))] [s : (in r String)]) : unit
  (set! kept s))

(define (main) : i64
  (let
    [o (arena.make)]
    [phase (arena.phase o)]
    (put (& o) (in-arena o (string.append "ab" "cd")))
    (arena.rewind-safe! phase)
    (string.string-length kept)))