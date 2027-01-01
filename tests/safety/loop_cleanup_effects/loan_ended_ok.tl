;; The view is last used before the call whose array loop replaces the global.
(import parts)
(import stdlib.iterator)
(import stdlib.vector)
(import (vector.vector parts.Tok) as toks)

(define (read-before [kept : (&mut toks.Vec)]) : i64
  (let
    [view (& parts.place)]
    [seen view.a]
    (drain kept)
    (+ seen parts.place.a)))

(define (main) : i64
  (let
    [kept (parts.new-toks)]
    [seen (read-before (&mut kept))]
    (parts.close-toks kept)
    (+ (* 4 seen) 6)))

(parts.far-apart)

(define (drain [kept : (&mut toks.Vec)]) : unit
  (for [tok (array (parts.Tok 7) (parts.Tok 8))]
    (parts.keep! kept tok)
    (break)))