;; A struct field :cleanup hook cannot name an unsafe extern, even in its own
;; module (#12885).
(unsafe
  (extern (rewind [m : i64]) : unit (:symbol "tl_region_reset")))

(defstruct Handle
  (:cleanup close-handle)
  (h i64 (:cleanup rewind)))

(define (main) : i64
  0)