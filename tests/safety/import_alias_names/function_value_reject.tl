;; `quiet` is an alias of `writer` here, whatever module is named so elsewhere:
;; the function value replaces the global that `view` is of.
(import stdlib.string)
(import kept)
(import writer as quiet)
(import uses_quiet)

(define (run [h : (-> i64)]) : i64
  (h))

(define (show [v : (& r kept.Big)]) : i64
  (let
    [view : (& r str) (& v.s)]
    [_k : i64 (run quiet.f)]
    (string.string-length view)))

(define (main) : i64
  (begin
    (kept.init)
    (show (& kept.g))))