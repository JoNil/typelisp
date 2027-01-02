;; Reading a non-cleanup field from a temporary holding struct that owns a
;; cleanup sibling must reject the undischarged cleanup obligation (E0211).
(define (close-fd [fd : i64]) : unit
  (let
    [_ fd]
    unit))

(defstruct Handle
  (:cleanup close-handle)
  (fd i64 (:cleanup close-fd)))

(defstruct CleanupAndRef
  (:lifetimes r)
  (:cleanup close-cleanup-and-ref)
  (h Handle (:owned))
  (n i64)
  (xs (& r (Slice i64))))

(define (bad [xs : (& (Slice i64))]) : i64
  (CleanupAndRef (Handle 1) (length xs) xs).n)

(define (main) : i64
  0)