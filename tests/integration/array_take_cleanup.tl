(import stdlib.iterator)
(import stdlib.profile)
(import stdlib.sort)
(import stdlib.vector)

(define releases : (Array i64 16)
  (make-array i64 16))

(define (release [id : i64]) : unit
  (set! (array-ref releases id) (+ (array-ref releases id) 1)))

(defstruct Item
  (:cleanup cleanup-item)
  (:align 64)
  (key i64)
  (id i64 (:cleanup release)))

(import (vector.vector Item) as items)
(import (sort.vec Item) as order)

(define (less? [a : (& Item)] [b : (& Item)]) : bool
  (< a.key b.key))

(define (main) : i64
  (with
    ([v (items.with-capacity 16) items.cleanup-vec])
    (for [i (iterator.range 0 16)]
      (items.push-ref! (&mut v) (Item (- 15 i) i)))
    (let
      [before : i64 (profile.alloc-total)]
      (order.sort! (&mut v) less?)
      (unless (= (profile.alloc-total) before) (return 1)))
    (let
      [sorted (items.view (& v))]
      (for [i (iterator.range 0 16)]
        (unless (= (array-ref sorted i).key i) (return 2))
        (unless (= (array-ref sorted i).id (- 15 i)) (return 3))
        (unless (= (array-ref releases i) 0) (return 4)))))
  (for [i (iterator.range 0 16)]
    (unless (= (array-ref releases i) 1) (return 5)))
  42)