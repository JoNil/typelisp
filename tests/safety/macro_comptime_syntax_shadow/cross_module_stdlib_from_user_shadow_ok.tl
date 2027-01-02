(import comptime)
(import stdlib_provider)

(define (main) : i64
  (let
    [u : comptime.Expr (comptime.Expr 41)]
    (stdlib_provider.add-one u.v)))