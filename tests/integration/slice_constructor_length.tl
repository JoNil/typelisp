;; A whole fixed-array borrow given to a struct or enum constructor for a Slice
;; field, or to a call in tail position, carries the array's length (#12487).
;; Each check returns its own number when a length or an element is wrong.
(defstruct View
  (:lifetimes r)
  (s (& r (Slice i64)))
  (n i64))

(defstruct ViewMut
  (:lifetimes r)
  (s (&mut r (Slice i64)))
  (n i64))

(defstruct Only
  (:lifetimes r)
  (s (& r (Slice i64))))

(defstruct Two
  (:lifetimes r)
  (s (& r (Slice i64)))
  (t (& r (Slice i64))))

(defstruct Outer
  (:lifetimes r)
  (v (View r))
  (k i64))

(defenum Choice
  (:lifetimes r)
  (Some (& r (Slice i64)) i64)
  (Whole (View r))
  (None))

(defenum ChoiceMut
  (:lifetimes r)
  (Some (&mut r (Slice i64)) i64)
  (None))

(defstruct Point
  (x i64)
  (y i64)
  (z i64))

(defstruct Points
  (:lifetimes r)
  (s (& r (Slice Point)))
  (n i64))

(defstruct Bytes8
  (:lifetimes r)
  (s (&mut r (Slice u8)))
  (n i64))

(defstruct Floats32
  (:lifetimes r)
  (s (& r (Slice f32)))
  (n i64))

(defstruct Holder
  (z i64)
  (a (Array i64 7)))

(define table : (Array i64 6)
  (make-array i64 6))

(define (last [s : (& (Slice i64))]) : i64
  (let
    [n : i64 (array-length s)]
    (+ (* n 100) (array-ref s (- n 1)))))

(define (view-last [v : (View r)]) : i64
  (last v.s))

(define (view-length [v : (View r)]) : i64
  (array-length v.s))

(define (only-last [v : (Only r)]) : i64
  (last v.s))

(define (two-first [v : (Two r)]) : i64
  (last v.s))

(define (two-second [v : (Two r)]) : i64
  (last v.t))

(define (outer-last [v : (Outer r)]) : i64
  (last v.v.s))

(define (choice-last [e : (Choice r)]) : i64
  (match e
    [(Choice.Some s n) (+ (last s) n)]
    [(Choice.Whole v) (+ (last v.s) v.n)]
    [(Choice.None) 0]))

(define (make-view [r : (& r (Array i64 4))]) : (View r)
  (View r 5))

(define (make-choice [r : (& r (Array i64 4))]) : (Choice r)
  (Choice.Some r 5))

(define (same [r : (& (Array i64 4))]) : (& (Array i64 4))
  r)

(define (tail-call [r : (& (Array i64 4))]) : i64
  (last r))

(define (tail-indirect [r : (& (Array i64 4))] [f : (-> (& (Slice i64)) i64)]) : i64
  (f r))

(define (tail-self [s : (& (Slice i64))] [r : (& (Array i64 4))] [k : i64]) : i64
  (if (= k 0)
    (last s)
    (tail-self r r (- k 1))))

(defmacro (view-of [place : Expr] [n : Expr]) : Expr
  `(View (& ,place) ,n))

(define (check-struct [a : (& r (Array i64 4))] [b : (& r (Array i64 2))]) : i64
  (cond
    [(!= (view-last (View a 1)) 404) 1]
    [(!= (view-last (View (same a) 1)) 404) 2]
    [(!= (view-last (View (& (deref a)) 1)) 404) 3]
    [(!= (only-last (Only a)) 404) 4]
    [(!= (two-first (Two a b)) 404) 5]
    [(!= (two-second (Two a b)) 206) 6]
    [(!= (outer-last (Outer (View a 1) 2)) 404) 7]
    [(!= (view-last (make-view a)) 404) 8]
    [(!= (view-last (view-of table 1)) 600) 9]
    [else 0]))

(define (check-enum [a : (& (Array i64 4))]) : i64
  (cond
    [(!= (choice-last (Choice.Some a 5)) 409) 11]
    [(!= (choice-last (make-choice a)) 409) 12]
    [(!= (choice-last (Choice.Whole (View a 5))) 409) 13]
    [else 0]))

(define (check-tail [a : (& (Array i64 4))] [b : (& (Array i64 2))]) : i64
  (cond
    [(!= (tail-call a) 404) 21]
    [(!= (tail-indirect a last) 404) 22]
    [(!= (tail-self b a 3) 404) 23]
    [(!= (match-operand a 0) 404) 24]
    [else 0]))

(define (match-operand [a : (& (Array i64 4))] [pick : i64]) : i64
  (let
    [view
      (View
        (match pick
          [0 a]
          [_ a])
        9)]
    (last view.s)))

;; Local places, operands with their own control flow, and stores into storage
;; that already holds a value.
(define (check-local [pick : i64]) : i64
  (let
    [a : (Array i64 4) (array 1 2 3 4)]
    [b : (Array i64 4) (array 5 6 7 8)]
    [rows : (Array (Array i64 3) 2) (array (array 1 2 3) (array 4 5 9))]
    [held : Holder (Holder 1 (make-array i64 7))]
    [pair (tuple (make-array i64 5) 3)]
    [one : (Array i64 1) (array 6)]
    [empty : (Array i64 0) (make-array i64 0)]
    [reference (& a)]
    [x : i64 1]
    [chosen
      (View
        (if (= pick 0)
          (& a)
          (& b))
        9)]
    [ordered
      (View
        (begin
          (set! x (* x 3))
          (& a))
        (begin
          (set! x (+ x 4))
          x))]
    [views (array (View (& a) 1) (View (& one) 2))]
    [stored (View (slice-view a 0 2) 1)]
    [outer (Outer (View (slice-view a 0 2) 1) 2)]
    (set! stored (View (& a) 3))
    (set! outer.v (View (& a) 3))
    (let
      [old (replace! stored (View (& a) 4))]
      (cond
        [(!= (last chosen.s) 404) 31]
        [(!= (last ordered.s) 404) 33]
        [(!= ordered.n 7) 34]
        [(!= (last (array-ref views (+ pick 1)).s) 106) 35]
        [(!= (last old.s) 404) 36]
        [(!= (last stored.s) 404) 37]
        [(!= (last outer.v.s) 404) 38]
        [(!= (view-last (View reference 1)) 404) 39]
        [(!= (view-last (View (& (array-ref rows (+ pick 1))) 1)) 309) 40]
        [(!= (view-last (View (& held.a) 1)) 700) 41]
        [(!= (view-last (View (& (tuple-ref pair 0)) 1)) 500) 43]
        [(!= (view-length (View (& empty) 1)) 0) 44]
        [else 0]))))

(define (check-elements [i : i64]) : i64
  (let
    [points : (Array Point 3) (array (Point 1 2 3) (Point 4 5 6) (Point 7 8 9))]
    [bytes : (Array u8 5) (make-array u8 5)]
    [floats : (Array f32 3) (make-array f32 3)]
    [words : (Array i64 4) (array 1 2 3 4)]
    [p (Points (& points) 1)]
    [f (Floats32 (& floats) 1)]
    (let
      [w (Bytes8 (&mut bytes) 1)]
      (set! (array-ref w.s (+ i 4)) (cast 200 : u8)))
    (let
      [w (ViewMut (&mut words) 1)]
      (set! (array-ref w.s (+ i 3)) 77))
    (match (ChoiceMut.Some (&mut words) 1)
      [(ChoiceMut.Some s _) (set! (array-ref s i) 88)]
      [(ChoiceMut.None) unit])
    (cond
      [(!= (array-ref p.s (+ i 2)).z 9) 51]
      [(!= (array-length p.s) 3) 52]
      [(!= (array-length f.s) 3) 53]
      [(!= (array-ref bytes 4) (cast 200 : u8)) 54]
      [(!= (array-ref words 3) 77) 55]
      [(!= (array-ref words 0) 88) 56]
      [else 0])))

(define (main) : i64
  (let
    [a : (Array i64 4) (array 1 2 3 4)]
    [b : (Array i64 2) (array 5 6)]
    [failed : i64
      (cond
        [(!= (check-struct (& a) (& b)) 0) (check-struct (& a) (& b))]
        [(!= (check-enum (& a)) 0) (check-enum (& a))]
        [(!= (check-tail (& a) (& b)) 0) (check-tail (& a) (& b))]
        [(!= (check-local 0) 0) (check-local 0)]
        [else (check-elements 0)])]
    (if (= failed 0)
      42
      failed)))