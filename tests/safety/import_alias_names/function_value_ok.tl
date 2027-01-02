;; `writer` is an alias of `quiet` here, whatever module is named so elsewhere:
;; the function value has no effect.
(import stdlib.string)
(import kept)
(import quiet as writer)
(import uses_writer)

(define (run [h : (-> i64)]) : i64
  (h))

(define (show [v : (& r kept.Big)]) : i64
  (let
    [view : (& r str) (& v.s)]
    [_k : i64 (run writer.f)]
    (string.string-length view)))

(define (main) : i64
  (begin
    (kept.init)
    (show (& kept.g))))