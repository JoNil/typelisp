;; Twin of `spmd_helper_reject`: the callee comes first.
(import parts)
(import stdlib.iterator)

(define (helper [x : i64]) : i64
  (begin
    (for [_tok (array (parts.Tok 7) (parts.Tok 8))]
      [_i (iterator.range 0 0)]
      (parts.stop))
    (+ x 1)))

(parts.far-apart)

(define (read-after [view : (& r parts.Place)] [out : (&mut (Slice i64))]) : i64
  (foreach ([i : i64 0 (length out)]) (set! (array-ref out i) (helper i)))
  view.a)

(define (main) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    (read-after (& parts.place) (&mut out))))