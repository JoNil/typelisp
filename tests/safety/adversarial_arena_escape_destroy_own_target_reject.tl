;; A with-escape body may not destroy its own scratch arena.
(import stdlib.arena)
(import stdlib.string)

(unsafe
  (extern (tl_arena_poison_enable) : unit (:safe)))

(define (main) : i64
  (tl_arena_poison_enable)
  (let
    [s (arena.make)]
    [n : i64
      (with-escape
        s
        (begin
          (arena.destroy-safe! s)
          7))]
    (+ n (string.string-length (string.append "ABCDEFGHIJKLMNOP" "QRSTUVWXYZ")))))