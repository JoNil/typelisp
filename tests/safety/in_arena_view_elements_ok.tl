;; A borrowed field and a returned view can both be copied. A helper
;; allocating in the destination arena already supplies an owned element.
(import stdlib.arena)
(import stdlib.string)

(defstruct Outer
  (:lifetimes k)
  (t (in k String)))

(defstruct Wrapped
  (text String))

(define (get [input : (& k Wrapped)]) : (in k String)
  input.text)

(define (allocate [scratch : (& s (arena.Arena k))] [input : (& p str)]) : (in
    k
    String)
  (in-arena scratch (string.copy input)))

(define (collect
  [scratch : (& s (arena.Arena owner))]
  [w : (& w (Outer w))]
  [other : (& input Wrapped)]) : (in owner (Array String 3))
  (in-arena
    scratch
    (let
      [t w.t]
      [view (get other)]
      (array
        (string.copy (& t))
        (allocate scratch "owned")
        (string.copy (& view))))))

(define (main) : i64
  (let
    [owner (arena.make)]
    [w (in-arena owner (Outer (string.copy "field")))]
    [other (Wrapped "helper")]
    [items (collect (& owner) (& w) (& other))]
    [ok
      (and
        (string.eq (& (array-ref items 0)) "field")
        (string.eq (& (array-ref items 1)) "owned")
        (string.eq (& (array-ref items 2)) "helper"))]
    (arena.destroy-safe! owner)
    (if ok
      42
      1)))