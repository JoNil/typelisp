;; Twin of `arena_cleanup_dispatch_reference_reject`: it stores a literal.
(import stdlib.arena)
(import stdlib.string)

(defstruct Text
  (s String))

(defstruct Slot
  (:lifetimes r)
  (to (&mut r Text))
  (n i64))

(define (narrow [x : (Slot r)]) : unit
  (set! x.to.s "aaaaaaaabbbbbbbb"))

(define (wide [x : (Slot r)]) : unit
  (set! x.to.s "aaaaaaaabbbbbbbb"))

(defdispatch fill (scalar narrow) (avx2 wide))

(define (feed [h : (& arena.Arena)] [to : (&mut Text)]) : unit
  (in-arena (deref h) (with ([_x (Slot (&mut (deref to)) 1) fill]) unit)))

(define (main) : i64
  (let
    [out (Text "")]
    [a (arena.make)]
    (feed (& a) (&mut out))
    (arena.destroy-safe! a)
    (with-arena
      z
      (let
        [t (string.append "XXXXXXXX" "YYYYYYYY")]
        (if (string.string=? out.s "aaaaaaaabbbbbbbb")
          42
          7)))))