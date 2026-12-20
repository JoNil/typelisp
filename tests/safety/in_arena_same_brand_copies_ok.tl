;; Both helpers receive the same input lifetime. The alias of `fresh`
;; promises an allocation while `get` lends its result.
(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(defstruct Outer
  (:lifetimes k)
  (t (in k String)))

(define (get [w : (& k Wrapped)]) : (in k String)
  w.text)

(define (fresh [a : (& alloc (arena.Arena r))] [w : (& k Wrapped)]) : (in
    r
    String)
  (in-arena a (string.copy (& w.text))))

(define (collect
  [scratch : (& s (arena.Arena owner))]
  [w : (& owner (Outer owner))]
  [other : (& owner Wrapped)]) : (in owner (Array String 4))
  (in-arena
    scratch
    (let
      [t w.t]
      [u : String t]
      [copy : (-> (& aa (arena.Arena rr)) (& kk Wrapped) (in rr String)) fresh]
      [held (get other)]
      (array
        (string.copy (& u))
        (copy scratch other)
        (string.copy (& held))
        (string.copy (& (get other)))))))

(define (main) : i64
  (let
    [owner (arena.make)]
    [w (in-arena owner (Outer (string.copy "field")))]
    [other (in-arena owner (Wrapped (string.copy "loan")))]
    [items (collect (& owner) (& w) (& other))]
    [ok
      (and
        (string.eq (& (array-ref items 0)) "field")
        (string.eq (& (array-ref items 1)) "loan")
        (string.eq (& (array-ref items 2)) "loan")
        (string.eq (& (array-ref items 3)) "loan"))]
    (if ok
      42
      1)))