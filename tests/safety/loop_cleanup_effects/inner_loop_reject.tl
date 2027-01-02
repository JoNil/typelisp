;; A view of a global is used after a call whose array loop replaces the global:
;; a `return` from a loop inside the array loop cleans up the items left. The caller is far before the callee.
(import parts)
(import stdlib.iterator)
(import stdlib.vector)
(import (vector.vector parts.Tok) as toks)

(define (read-after [view : (& r parts.Place)] [kept : (&mut toks.Vec)]) : i64
  (drain kept)
  view.a)

(define (main) : i64
  (let
    [kept (parts.new-toks)]
    [seen (read-after (& parts.place) (&mut kept))]
    (parts.close-toks kept)
    seen))

(parts.far-apart)

(define (drain [kept : (&mut toks.Vec)]) : unit
  (for [tok (array (parts.Tok 7) (parts.Tok 8))]
    (parts.keep! kept tok)
    (for [i (iterator.range 0 3)]
      (when (= i 1) (return unit)))))