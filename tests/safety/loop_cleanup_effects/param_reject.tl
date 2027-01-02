;; A view of a global is used after a call whose array loop replaces the global:
;; the array is a parameter. The caller is far before the callee.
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

(define (fill [kept : (&mut toks.Vec)] [items : (Array parts.Tok 2)]) : unit
  (for [tok items]
    (parts.keep! kept tok)
    (break)))

(define (drain [kept : (&mut toks.Vec)]) : unit
  (fill kept (array (parts.Tok 7) (parts.Tok 8))))