;; As `arena_reject`, but no scoped arena is active.
(import parts)
(import stdlib.iterator)
(import stdlib.string)

(define (main) : i64
  (drain)
  (if (string.eq (& parts.text) "helloworld")
    42
    7))

(parts.far-apart)

(define (drain) : unit
  (for [_item (array (parts.Keeper 1) (parts.Keeper 2))]
    [_i (iterator.range 0 0)]
    (parts.stop)))