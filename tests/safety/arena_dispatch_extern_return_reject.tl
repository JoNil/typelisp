;; #12938: defdispatch over an unfollowed extern returning a String allocates in the selected arena.
(import stdlib.arena)
(import stdlib.string)

(unsafe
  (extern (ext-make-str [n : i64]) : String (:symbol "ext_make_str") (:safe)))

(defdispatch make-str (scalar ext-make-str) (avx2 ext-make-str))

(define (get-s [h : (& arena.Arena)]) : String
  (in-arena (deref h) (make-str 1)))

(define (main) : i64
  (let
    [a (arena.make)]
    [s : String (get-s (& a))]
    (arena.destroy-safe! a)
    (string.string-length s)))