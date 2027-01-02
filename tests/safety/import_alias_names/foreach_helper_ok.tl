;; The helper of a `foreach`, named through an alias that is also the name of
;; another loaded module.
(import stdlib.string)
(import kept)
(import quiet as writer)
(import uses_writer)

(define (fill [v : (& r kept.Big)] [out : (&mut (Slice i64))]) : i64
  (let
    [view : (& r str) (& v.s)]
    (foreach
      ([i : i64 0 (length out)])
      (set! (array-ref out i) (writer.lane i)))
    (string.string-length view)))

(define (main) : i64
  (let
    [out : (Array i64 4) (make-array i64 4)]
    (kept.init)
    (fill (& kept.g) (&mut out))))