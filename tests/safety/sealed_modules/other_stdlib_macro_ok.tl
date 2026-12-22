;; Control of other_stdlib_macro_reject.tl: under any other name it is legal.
(import stdlib.ssh_credentials as credentials)
(import other_stdlib_macro_adapter as h)
(import (credentials.backend
  other_stdlib_macro_adapter
  adapter.Context
  adapter.enumerate!
  adapter.sign!
  adapter.close!
  user.provider) as provider)

(define (main) : i64
  (match (provider.open (h.Context 1) (credentials.default-limits))
    [(Opened owner) (with ([_provider owner provider.release-provider]) 42)]
    [_ 2]))