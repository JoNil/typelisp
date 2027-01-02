;; Extracting a move-only owned field or the sole cleanup-owning field from a
;; temporary reference-holding struct leaves no leaked cleanup or double-free.
(define cleaned : i64
  0)

(define (close-fd [fd : i64]) : unit
  (set! cleaned (+ cleaned fd)))

(defstruct Handle
  (:cleanup close-handle)
  (fd i64 (:cleanup close-fd)))

(defstruct BoxAndRef
  (:lifetimes r)
  (cell (Box i64))
  (xs (& r (Slice i64))))

(defstruct CleanupAndRef
  (:lifetimes r)
  (:cleanup close-cleanup-and-ref)
  (h Handle (:owned))
  (xs (& r (Slice i64))))

(define (take-box [xs : (& (Slice i64))]) : (Box i64)
  (BoxAndRef (box (+ (length xs) 10)) xs).cell)

(define (take-handle [xs : (& (Slice i64))]) : Handle
  (CleanupAndRef (Handle (+ (length xs) 20)) xs).h)

(define (main) : i64
  (let
    [arr : (Array i64 3) (array 1 2 3)]
    [xs (slice-view arr 0 3)]
    [b : (Box i64) (take-box xs)]
    [h : Handle (take-handle xs)]
    (close-handle h)
    ;; (3 + 10) + (3 + 20) = 36
    (+ (deref b) cleaned)))