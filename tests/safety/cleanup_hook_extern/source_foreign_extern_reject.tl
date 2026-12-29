;; A :cleanup hook cannot name an unsafe extern from another source module
;; (#12885).
(import family_root as root)

(defstruct Handle
  (:cleanup close-handle)
  (fd i64 (:cleanup root/c-close)))

(define (main) : i64
  0)