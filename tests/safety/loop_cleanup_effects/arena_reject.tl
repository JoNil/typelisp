;; The items an array loop leaves behind are cleaned up in the active arena, and
;; their cleanup stores an allocation of it in a global. The caller is far before
;; the callee.
(import parts)
(import stdlib.iterator)
(import stdlib.string)

(define (main) : i64
  (with-arena r (drain))
  (if (string.eq (& parts.text) "helloworld")
    42
    7))

(parts.far-apart)

(define (drain) : unit
  (for [_item (array (parts.Keeper 1) (parts.Keeper 2))]
    [_i (iterator.range 0 0)]
    (parts.stop)))