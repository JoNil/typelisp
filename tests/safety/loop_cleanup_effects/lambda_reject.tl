;; A view of a global is used after a call whose array loop replaces the global:
;; the loop is in a lambda. The caller is far before the callee.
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
  (let
    [f
      (lambda ([out : (&mut toks.Vec)]) : unit
        (for [tok (array (parts.Tok 7) (parts.Tok 8))]
          (parts.keep! out tok)
          (break)))]
    (f kept)))