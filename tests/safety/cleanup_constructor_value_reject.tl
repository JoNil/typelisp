(import cleanup_function_provider as provider)

(define (main) : i64
  (let
    [make provider.Handle]
    (provider.close-h (make 3))
    0))