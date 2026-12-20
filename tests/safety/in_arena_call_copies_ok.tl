;; Copying a field view gives the array its own element in either order.
(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (field-first
  [scratch : (& s (arena.Arena owner))]
  [w : (& a Wrapped)]
  [arg : (& v str)]) : (in owner (Array String 2))
  (in-arena
    scratch
    (let
      [t w.text]
      (array (string.copy (& t)) (string.copy arg)))))

(define (field-last
  [scratch : (& s (arena.Arena owner))]
  [w : (& a Wrapped)]
  [arg : (& v str)]) : (in owner (Array String 2))
  (in-arena
    scratch
    (let
      [t w.text]
      (array (string.copy arg) (string.copy (& t))))))

(define (main) : i64
  (let
    [owner (arena.make)]
    [w (Wrapped "field")]
    [left (field-first (& owner) (& w) "arg")]
    [right (field-last (& owner) (& w) "arg")]
    [ok
      (and
        (string.eq (& (array-ref left 0)) "field")
        (string.eq (& (array-ref left 1)) "arg")
        (string.eq (& (array-ref right 0)) "arg")
        (string.eq (& (array-ref right 1)) "field"))]
    (arena.destroy-safe! owner)
    (if ok
      42
      1)))