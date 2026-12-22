;; #12562: a plain IntoIter whose cursor and bitmap are reset yields one move-only element twice.
(import stdlib.vector)
(import stdlib.eq)

(defstruct Cell
  (n (__tl_dyn-array i64)))

(define (clone-cell [_cell : (& c Cell)]) : Cell
  (Cell (__tl_make-array i64 1)))

(define (eq-cell [left : (& left Cell)] [right : (& right Cell)]) : bool
  (= (array-length left.n) (array-length right.n)))

(import (vector.vector Cell) as cells)

(define (step [iter : (&mut cells.IntoIter)]) : Cell
  (match (cells.into-next iter)
    [(cells.IntoNext.Item cell) cell]
    [(cells.IntoNext.Done) (Cell (__tl_make-array i64 1))]))

(define (main) : i64
  (let
    [v : cells.Vec (cells.new)]
    (cells.push-ref! (&mut v) (Cell (__tl_make-array i64 1)))
    (let
      [iter : cells.IntoIter (cells.into-iterator v)]
      [first : Cell (step (&mut iter))]
      (set! iter.index 0)
      (set! (array-ref iter.live 0) true)
      (let
        [second : Cell (step (&mut iter))]
        (set! (array-ref first.n 0) 42)
        (array-ref second.n 0)))))