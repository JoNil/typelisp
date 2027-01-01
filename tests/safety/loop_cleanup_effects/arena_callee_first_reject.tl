;; Twin of `arena_reject`: the callee comes first.
(import parts)
(import stdlib.iterator)
(import stdlib.string)

(define (drain) : unit
  (for [_item (array (parts.Keeper 1) (parts.Keeper 2))]
    [_i (iterator.range 0 0)]
    (parts.stop)))

(parts.far-apart)

(define (main) : i64
  (with-arena r (drain))
  (if (string.eq (& parts.text) "helloworld")
    42
    7))