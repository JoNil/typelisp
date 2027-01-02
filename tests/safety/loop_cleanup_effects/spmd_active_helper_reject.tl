;; A `foreach-active` calls a helper whose array loop leaves items to clean up,
;; which replaces the global a view is of. The caller is far before the
;; callee.
(import parts)
(import stdlib.iterator)

(define (read-after [view : (& r parts.Place)] [out : (&mut (Slice i64))]) : i64
  (foreach
    ([i : i64 0 (length out)])
    (foreach-active
      [lane : i64]
      (set! (array-ref out (lane-value i)) (helper (lane-value i)))))
  view.a)

(define (main) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    (read-after (& parts.place) (&mut out))))

(parts.far-apart)

(define (helper [x : i64]) : i64
  (begin
    (for [_tok (array (parts.Tok 7) (parts.Tok 8))]
      [_i (iterator.range 0 0)]
      (parts.stop))
    (+ x 1)))