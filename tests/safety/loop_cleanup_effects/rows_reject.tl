;; A view of a global is used after a call whose array loop replaces the global:
;; leaving a loop over rows cleans up the rows left. The caller is far before the callee.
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
  (for [row
    (array
      (array (parts.Tok 7) (parts.Tok 8))
      (array (parts.Tok 7) (parts.Tok 8)))]
    (for [tok row]
      (parts.keep! kept tok))
    (break)))