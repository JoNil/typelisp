;; Bypassing the unsafe admission function must also fail.
(import package_git_refs as refs)
(import stdlib.net)

(define (forge [adapter : net.NetAdapter]) : refs.CheckoutSockets
  (refs.CheckoutSockets adapter))

(define (main) : i64
  0)