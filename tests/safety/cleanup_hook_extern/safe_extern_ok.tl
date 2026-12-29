;; A (:safe) extern is accepted directly as a struct field and enum payload
;; :cleanup hook (#12885).
(unsafe
  (extern (safe-close [x : i64]) : unit (:safe) (:symbol "tl_arena_poison_enable")))

(defstruct SafeHandle
  (:cleanup close-safe-handle)
  (fd i64 (:cleanup safe-close)))

(defenum SafeRes
  (:cleanup close-safe-res)
  (Open i64 (:cleanup safe-close))
  (Closed))

(define (main) : i64
  (let
    [h : SafeHandle (SafeHandle 20)]
    [r : SafeRes (SafeRes.Open 22)]
    [a : i64 h.fd]
    [b : i64
      (match (& r)
        [(SafeRes.Open n) n]
        [(SafeRes.Closed) 0])]
    (close-safe-handle h)
    (close-safe-res r)
    (+ a b)))