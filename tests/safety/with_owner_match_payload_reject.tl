;; A `match` arm may not move a payload out of a `with` owner.
(define closed : i64
  0)

(define (close-fd [fd : i64]) : unit
  (set! closed (+ closed fd)))

(defstruct Handle
  (:cleanup close-handle)
  (fd i64 (:cleanup close-fd)))

(defenum Entry
  (:cleanup close-entry)
  (Empty)
  (Open Handle (:owned)))

(define (main) : i64
  (begin
    (with
      ([owner (Entry.Open (Handle 1)) close-entry])
      (match owner
        [(Entry.Empty) unit]
        [(Entry.Open handle) (close-handle handle)]))
    closed))