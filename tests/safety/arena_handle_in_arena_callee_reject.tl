;; #11921: a callee storing `arena.current` inside `in-arena`: what it keeps of its own there is the
;; active arena's; rejected though safe (SPEC 5.16), as the arena may end later (arena_handle_in_arena_global_reject).
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define (put2 [k : (&mut H)]) : unit
  (set! k.a (arena.current)))

(define (main) : i64
  (let
    [k (H (arena.make) 0)]
    [o (arena.make)]
    (in-arena o (put2 (&mut k)))
    (if (= (string.string-length (in-arena k.a (string.append "ab" "cd"))) 4)
      0
      1)))