;; #12644: nor may another stdlib macro, whose caller chooses the module name
;; and the hooks it runs there.
(import stdlib.ssh_credentials as credentials)
(import other_stdlib_macro_adapter as h)
(import (credentials.backend
  other_stdlib_macro_adapter
  adapter.Context
  adapter.enumerate!
  adapter.sign!
  adapter.close!
  stdlib.thread.generated.provider) as provider)

(define (main) : i64
  (match (provider.open (h.Context 1) (credentials.default-limits))
    [(Opened owner) (with ([_provider owner provider.release-provider]) 1)]
    [_ 2]))