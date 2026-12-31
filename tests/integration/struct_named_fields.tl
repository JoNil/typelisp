;; Structs built and matched by field name (SPEC 3.5.2 and 5.13). `trace` keeps
;; the order the operands ran in.
(import stdlib.string)
(import stdlib.iterator)
(import struct_named_fields_geo as geo)

(geo.def-pair Pair i64)

(defstruct P
  (a i64)
  (b i64)
  (c i64))

(defstruct Line
  (from P)
  (to P)
  (name String))

(defstruct Boxes
  (left (Box i64))
  (right (Box i64)))

(defstruct View
  (:lifetimes r)
  (n i64)
  (xs (& r (Slice i64)))
  (ys (& r (Slice i64))))

(defstruct In
  (x i64)
  (y i64))

(defstruct Out
  (x In)
  (y i64)
  (z In))

(defenum Shape
  (Dot P)
  (Seg i64 Line)
  (Nil))

(define trace : i64
  0)

(define (note! [digit : i64])
  (:cold) : i64
  (set! trace (+ (* trace 10) digit))
  digit)

(define (digits [p : P]) : i64
  (+ (* p.a 10000) (* p.b 100) p.c))

(define (built! [p : P] [value : i64] [order : i64])
  (:cold) : bool
  (let
    [ok? (and (= (digits p) value) (= trace order))]
    (set! trace 0)
    ok?))

(define (view-rest [v : (View v)] [n : i64]) : (View v)
  (View [n] & v))

(define (view-of [xs : (& s (Slice i64))] [ys : (& s (Slice i64))]) : (View s)
  (View [ys] [xs] [n (+ (length xs) (length ys))]))

(define (shape-value [s : (& Shape)]) : i64
  (match s
    [(Dot (P [c] & _)) c]
    [(Seg k (Line [to (P [a from-a] & _)] & _)) (+ k from-a)]
    [(Nil) 0]))

(define (line-name [l : Line]) : String
  (match l
    [(Line [name] & _) name]))

(define (box-value [b : (Box P)]) : i64
  (match b
    [(box (P [b middle] [c _] [a _])) middle]))

(define (last-two [t : (Tuple P i64)]) : i64
  (match t
    [(tuple (P [c] & _) k) (+ c k)]))

(define (order-test) : i64
  (let
    [base (P 1 2 3)]
    [ps (array (P 1 2 3) (P 4 5 6))]
    [x : i64 5]
    (unless
      (built! (P [a (note! 1)] [b (note! 2)] [c (note! 3)]) 10203 123)
      (return 1))
    (unless
      (built! (P [c (note! 1)] [b (note! 2)] [a (note! 3)]) 30201 123)
      (return 2))
    (unless (built! (P [b (note! 1)] [a (note! 2)] & base) 20103 12) (return 3))
    ;; The operand of `&` runs once, after the named ones.
    (unless
      (built! (P [c (note! 7)] & (array-ref ps (note! 1))) 40507 71)
      (return 4))
    ;; A write in one operand is seen by the operands written after it only.
    (unless
      (built!
        (P
          [c x]
          [b
            (begin
              (set! x 9)
              x)]
          [a x])
        90905
        0)
      (return 5))
    (unless
      (built!
        (P
          [a
            (begin
              (set! base.b 77)
              1)]
          & base)
        17703
        0)
      (return 6))
    (match (Boxes [right (box (note! 1))] [left (box (note! 2))])
      [(Boxes [left] [right])
        (unless
          (and (= (deref left) 2) (= (deref right) 1) (= trace 12))
          (return 7))])
    0))

;; `In` and `Out` share the field names `x` and `y`; both levels run out of
;; declaration order.
(define (nested! [o : Out] [value : i64] [order : i64])
  (:cold) : bool
  (let
    [seen : i64
      (+ (* o.x.x 10000) (* o.x.y 1000) (* o.y 100) (* o.z.x 10) o.z.y)]
    [ok? (and (= seen value) (= trace order))]
    (set! trace 0)
    ok?))

(define (nested-test) : i64
  (let
    [base (Out (In 6 7) 8 (In 9 5))]
    [sum : i64 0]
    (set! trace 0)
    (unless
      (nested!
        (Out
          [z (In [y (note! 1)] [x (note! 2)])]
          [y (note! 3)]
          [x (In [y (note! 4)] [x (note! 5)])])
        54321
        12345)
      (return 41))
    ;; A named value after `&`, at both levels.
    (unless
      (nested!
        (Out
          [y (note! 1)]
          [x (In [y (note! 2)] & (In [y (note! 3)] [x (note! 4)]))]
          & base)
        42195
        1234)
      (return 42))
    (unless
      (nested!
        (Out
          [z (In [x (note! 1)] & base.x)]
          & (Out [y (note! 2)] [x (In [y (note! 3)] [x (note! 4)])] & base))
        43217
        1234)
      (return 43))
    (for [i (iterator.range 0 4)]
      (let
        [p (In [y i] [x (+ sum 1)])]
        (match (In [y (* 2 p.y)] & p)
          [(In [y] [x]) (set! sum (+ sum x y))])))
    (if (= sum 37)
      0
      44)))

(define (owner-test) : i64
  (let
    ;; Reading `o.name` before `& o` moves it out is no use after move.
    [o (geo.Tag "hello" 3)]
    [r (geo.Tag [n (string.string-length (& o.name))] & o)]
    [q (geo.Tag [n (+ r.n o.n)] [name r.name])]
    (unless (and (string.eq q.name "hello") (= q.n 8)) (return 11))
    (let
      [low (P 1 2 3)]
      [line (Line [name "edge"] [to (P [b 0] & low)] [from low])]
      (unless
        (= (+ (digits line.from) (digits line.to)) (+ 10203 10003))
        (return 12))
      (unless (string.eq (line-name line) "edge") (return 13)))
    0))

;; Elements after `&`: only the fields not named are read.
(define (retag [tags : (& (Slice geo.Tag))] [i : i64]) : geo.Tag
  (geo.Tag [name "new"] & (array-ref tags i)))

(define (first-retagged [tags : (& (Slice geo.Tag))]) : geo.Tag
  (geo.Tag [name "first"] & (array-ref tags 0)))

(define (used-up [tag : geo.Tag]) : i64
  tag.n)

(define (place-test) : i64
  (let
    [tags : (Array geo.Tag 2) (array (geo.Tag "a" 7) (geo.Tag "bb" 8))]
    [pair (tuple (geo.Tag "abc" 5) 9)]
    [ps : (Array P 2) (array (P 1 2 3) (P 4 5 6))]
    (unless
      (= (+ (* 10 (first-retagged (& tags)).n) (retag (& tags) 1).n) 78)
      (return 51))
    (let
      [made (geo.Tag [name "x"] & (tuple-ref pair 0))]
      (unless
        (= (+ made.n (string.string-length (& (tuple-ref pair 0).name))) 8)
        (return 52)))
    ;; Any other index runs once, after the named values.
    (set! trace 0)
    (let
      [made (P [a (note! 7)] & (array-ref ps (note! 1)))]
      (unless (and (= (digits made) 70506) (= trace 71)) (return 53)))
    ;; With every field named, a place is only borrowed, after the values.
    (set! trace 0)
    (let
      [old (geo.Tag "old" 4)]
      [made (geo.Tag [n (note! 1)] [name "kept"] & old)]
      [swapped
        (P [c (note! 2)] [b (note! 3)] [a (note! 4)] & (array-ref ps made.n))]
      (unless
        (and
          (string.eq made.name "kept")
          (string.eq old.name "old")
          (= (+ (* 10 (used-up old)) made.n) 41)
          (= (digits swapped) 40302)
          (= trace 1234))
        (return 54)))
    ;; A value is still evaluated.
    (set! trace 0)
    (let
      [made (In [x (note! 1)] [y (note! 2)] & (In 0 (note! 3)))]
      (unless (= (+ (* 1000 (+ made.x made.y)) trace) 3123) (return 55)))
    0))

(define (match-test) : i64
  (let
    [p (P 1 2 3)]
    [xs : (Array i64 3) (array 7 8 9)]
    (unless (= (shape-value (& (Dot p))) 3) (return 21))
    (unless
      (= (shape-value (& (Seg 100 (Line [from p] [to p] [name "s"])))) 101)
      (return 22))
    (unless (= (box-value (box p)) 2) (return 23))
    (unless (= (last-two (tuple p 4)) 7) (return 24))
    (match (view-rest (view-of (& xs) (& xs)) 1)
      [(View [ys] [n] [xs seen])
        (unless (= (+ n (length seen) (array-ref ys 2)) 13) (return 25))])
    (match (Pair [b 4] [a 9])
      [(Pair [b] [a]) (unless (= (- a b) 5) (return 26))])
    (match p
      [(P & _) 0])))

(define (macro-test) : i64
  (let
    [p (geo.point-at 6)]
    [q (geo.raised 9 p)]
    (unless (= (geo.z-less-x p) 5) (return 31))
    (unless (= (geo.z-less-x q) 8) (return 32))
    (match (geo.Point [z 1] & q)
      [(geo.Point [z] [y] [x])
        (unless (= (+ (* x 100) (* y 10) z) 121) (return 33))])
    (unless (= (geo.forwarded [x 1] [z 3] [y 2]).z 3) (return 34))
    0))

(define (main) : i64
  (let
    [code (order-test)]
    (when (= code 0) (set! code (nested-test)))
    (when (= code 0) (set! code (owner-test)))
    (when (= code 0) (set! code (place-test)))
    (when (= code 0) (set! code (match-test)))
    (when (= code 0) (set! code (macro-test)))
    (if (= code 0)
      42
      code)))