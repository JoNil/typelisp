;; A dispatch may normally save request.limits.canceled. It cannot safely
;; accept the checkout's stack-backed callback under that contract.
(import package_git_refs as refs)
(import stdlib.net)

(define (inject [adapter : net.NetAdapter]) : refs.CheckoutSockets
  (refs.checkout-sockets adapter))

(define (main) : i64
  0)