;; A view of a global is used after a call whose array loop replaces the global:
;; a failing `try` cleans up the items the loop did not reach. The caller is far before the callee.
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

(defenum Step
  (Ok i64)
  (Err i64))

(define (fail) : Step
  (Err 3))

(define (fill [kept : (&mut toks.Vec)]) : Step
  (for [tok (array (parts.Tok 7) (parts.Tok 8))]
    (parts.keep! kept tok)
    (try (fail)))
  (Ok 1))

(define (drain [kept : (&mut toks.Vec)]) : unit
  (match (fill kept)
    [_ unit]))