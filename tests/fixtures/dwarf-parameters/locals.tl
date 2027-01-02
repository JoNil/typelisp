(import stdlib.option)
(import (option.option i64) as oi)
(import (option.option bool) as ob)
(import stdlib.string)

(defstruct Point
  (x i64)
  (y i64))

(defenum Shape
  (Circle f64)
  (Rect Point Point)
  (Empty))

(defenum Tree
  (Leaf i64)
  (Branch (Box Tree) (Box Tree)))

(define (consume-box [b : (Box i64)]) : i64
  (deref b))

(define (probe [n : i64]) : i64
  (let
    [p : Point (Point 10 20)]
    [t : (Tuple u8 i64 bool) (tuple (cast 7 : u8) 99 true)]
    [arr : (Array i64 3) (array 11 22 33)]
    [sl (slice-view (& arr) 0 3)]
    [s : String "hello"]
    [sr (& s)]
    [sh : Shape (Shape.Rect (Point 1 2) (Point 3 4))]
    [empty : Shape (Shape.Empty)]
    [opt-i : oi.Option (oi.Option.Some 42)]
    [opt-b : ob.Option (ob.Option.None)]
    [tr : Tree (Tree.Branch (box (Tree.Leaf 5)) (box (Tree.Leaf 6)))]
    [bx : (Box i64) (box 777)]
    [reassigned : i64 10]
    [shadow : i64 100]
    [inner-sum : i64
      (let
        [shadow : i64 200]
        (+ shadow n))]
    [match-val : i64
      (match sh
        [(Circle r) (cast r : i64)]
        [(Rect a b) (+ a.x b.y)]
        [(Empty) 0])]
    [lam : (-> i64 i64)
      (lambda ([k : i64]) : i64
        (let
          [doubled : i64 (+ k k)]
          (+ doubled n)))]
    [lam-val : i64 (lam 9)]
    [before-move : i64 (+ (deref bx) shadow)]
    [consumed : i64 (consume-box bx)]
    (set! reassigned (+ reassigned 35))
    (let
      [after-move : i64
        (+ before-move consumed inner-sum match-val lam-val reassigned)]
      (+
        after-move
        p.x
        (tuple-ref t 1)
        (array-ref arr 1)
        (length sl)
        (string.string-length sr)
        (match empty
          [(Empty) 0]
          [_ 1])
        (match opt-i
          [(Some v) v]
          [(None) 0])
        (match opt-b
          [(Some _) 1]
          [(None) 0])
        (match tr
          [(Leaf v) v]
          [(Branch l _)
            (match (deref l)
              [(Leaf v) v]
              [_ 0])])))))

(define (main) : i64
  (let
    [r : i64 (probe 5)]
    (if (= r 2118)
      0
      1)))