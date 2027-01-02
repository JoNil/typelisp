;; `quiet` is an alias of `writer` here, whatever module is named so elsewhere:
;; the close replaces the global that `view` is of.
(import stdlib.string)
(import kept)
(import writer as quiet)
(import uses_quiet)

(define (show [v : (& r kept.Big)]) : i64
  (let
    [view : (& r str) (& v.s)]
    [_k : i64
      (let
        [t (quiet.make)]
        (begin
          (quiet.close t)
          0))]
    (string.string-length view)))

(define (main) : i64
  (begin
    (kept.init)
    (show (& kept.g))))