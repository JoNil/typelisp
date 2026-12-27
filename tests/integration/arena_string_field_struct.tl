;; A struct around one `(in k String)` is held through an address, not in two
;; registers, also when -O1 or higher rebuilds the register facts.
(import stdlib.arena)
(import stdlib.string)

(defstruct Outer
  (:lifetimes k)
  (t (in k String)))

(define (copy-text
  [s : (& s (arena.Arena owner))]
  [w : (& owner (Outer owner))]) : (in owner String)
  (in-arena s (string.copy (& w.t))))

(define (main) : i64
  (let
    [owner (arena.make)]
    [w (in-arena owner (Outer (string.copy "field")))]
    [first (copy-text (& owner) (& w))]
    [second (copy-text (& owner) (& w))]
    (if (and (string.eq (& first) "field") (string.eq (& second) "field"))
      42
      1)))