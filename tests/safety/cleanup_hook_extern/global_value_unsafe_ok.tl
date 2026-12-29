;; A global function value bound from an unsafe extern through a covering
;; (unsafe ...) expression is an ordinary safe callable and works as :cleanup
;; (#12885).
(unsafe
  (extern (c-close [x : i64]) : unit (:symbol "tl_arena_poison_enable")))

(define close-val : (-> i64 unit)
  (unsafe
    c-close))

(defstruct Handle
  (:cleanup close-handle)
  (fd i64 (:cleanup close-val)))

(define (main) : i64
  (let
    [h : Handle (Handle 42)]
    [v : i64 h.fd]
    (close-handle h)
    v))