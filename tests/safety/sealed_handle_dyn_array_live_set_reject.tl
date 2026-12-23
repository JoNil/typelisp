;: Clearing a bit in the liveness bitmap of a foreign sealed handle mutates the
;; handle (#9783, #10004).
(import sealed_handle_dep as dep)

(define (main) : i64
  (let
    [h : dep.Vecs (dep.null-vecs)]
    (set! (array-ref h.live 0) false)
    (array-ref h.items 0)))
