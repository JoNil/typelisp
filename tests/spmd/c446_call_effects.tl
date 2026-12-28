;; #12855, #12903: a call in a `foreach` body whose arguments are the same in every
;; lane, but whose effect each iteration must repeat. `body` runs once in a `foreach`
;; and once in a `while`; both must leave the same state, for exit code 42. One cfg
;; tells what `change` does (`do-*`), one how the body calls it (`via-*`, or as a plain
;; form). `late` calls it after the access, `read` reads the array instead of writing
;; it, and `flat` leaves out the `if` around the access.
(import stdlib.iterator)

(defstruct State
  (items (__tl_dyn-array i64))
  (out (__tl_dyn-array i64))
  (count i64))

(define total : i64
  0)

(define (filled [n : i64] [value : i64]) : (__tl_dyn-array i64)
  (let
    [items : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    (for [k (iterator.range 0 n)]
      (set! (array-ref items k) (+ value k)))
    items))

;; The `while` keeps the call from being inlined.
(define (change [_a : (&mut (__tl_dyn-array i64))] [count : (&mut i64)])
  (:cold) : i64
  (begin
    (while (< (deref count) 0)
      unit)
    (cfg
      do-grow
      (when (< (array-length (deref _a)) 64) (set! (deref _a) (filled 64 5)))
      unit)
    (cfg
      do-shrink
      (when (> (array-length (deref _a)) 3) (set! (deref _a) (filled 3 5)))
      unit)
    (cfg do-swap (set! (deref _a) (filled 16 (* 2 (array-ref _a 0)))) unit)
    (cfg do-push (__tl_array-push! (deref _a) 9) unit)
    (cfg do-element (set! (array-ref _a 1) (+ (array-ref _a 1) 1)) unit)
    (cfg do-count (set! (deref count) (+ (deref count) 1)) unit)
    (cfg do-global (set! total (+ total 1)) unit)
    7))

;; Too big to be inlined.
(define (change-big
  [a : (&mut (__tl_dyn-array i64))]
  [count : (&mut i64)]
  [x : i64]) : i64
  (let
    [t : i64 (+ (* x 3) (+ (* x 5) (+ (* x 7) (+ (* x 9) (+ (* x 11) x)))))]
    [u : i64 (+ (* t 3) (+ (* t 5) (+ (* t 7) (+ (* t 9) (+ (* t 11) t)))))]
    [v : i64 (+ (* u 3) (+ (* u 5) (+ (* u 7) (+ (* u 9) (+ (* u 11) u)))))]
    (change a count)
    (+ 7 (- v v))))

(defmacro (store [a : Expr] [_out : Expr] [i : Expr] [value : Expr]) : Expr
  `(cfg
    read
    (set! (array-ref ,_out ,i) (+ (array-ref ,a ,i) ,value))
    (set! (array-ref ,a ,i) ,value)))

(defmacro (access [a : Expr] [out : Expr] [i : Expr] [value : Expr]) : Expr
  `(cfg
    flat
    (store ,a ,out ,i ,value)
    (if (> ,i 0)
      (store ,a ,out ,i ,value)
      unit)))

;; The call is one deeper, in a helper that takes the index.
(define (change-access
  [a : (&mut (__tl_dyn-array i64))]
  [out : (&mut (__tl_dyn-array i64))]
  [count : (&mut i64)]
  [i : i64]) : unit
  (begin
    (change a count)
    (access a out i 7)))

(defmacro (body [a : Expr] [out : Expr] [count : Expr] [i : Expr] [_on : Expr]) : Expr
  `(begin
    (cfg
      via-if
      (if ,_on
        (begin
          (change ,a ,count)
          unit)
        unit)
      unit)
    (cfg
      via-while
      (begin
        (while (not ,_on)
          (begin
            (change ,a ,count)
            unit))
        (change ,a ,count))
      unit)
    (cfg via-nested (change-access ,a ,out ,count ,i) unit)
    (cfg via-big (change-big ,a ,count 1) unit)
    (cfg
      (any via-if via-while via-nested via-big via-let via-match late)
      unit
      (change ,a ,count))
    (cfg
      via-let
      (let
        [v : i64 (change ,a ,count)]
        (access ,a ,out ,i v))
      (cfg
        via-match
        (match ,i
          [-1 (store ,a ,out ,i 7)]
          [_
            (begin
              (change ,a ,count)
              (store ,a ,out ,i 7))])
        (cfg via-nested unit (access ,a ,out ,i 7))))
    (cfg late (change ,a ,count) unit)
    unit))

(define (run
  [a : (&mut (__tl_dyn-array i64))]
  [out : (&mut (__tl_dyn-array i64))]
  [count : (&mut i64)]
  [n : i64]) : unit
  (let
    [on : bool (> n 3)]
    (cfg
      rows
      (foreach
        ([y : i64 0 1] [i : i64 0 n])
        (body a out count (+ (* y n) i) on))
      (foreach ([i : i64 0 n]) (body a out count i on)))))

(define (reference
  [a : (&mut (__tl_dyn-array i64))]
  [out : (&mut (__tl_dyn-array i64))]
  [count : (&mut i64)]
  [n : i64]) : unit
  (let
    [on : bool (> n 3)]
    [i : i64 0]
    (while (< i n)
      (body a out count i on)
      (set! i (+ i 1)))))

(define (same? [a : (& (__tl_dyn-array i64))] [b : (& (__tl_dyn-array i64))]) : bool
  (begin
    (when (!= (array-length (deref a)) (array-length (deref b))) (return false))
    (for [k (iterator.range 0 (array-length (deref a)))]
      (when (!= (array-ref a k) (array-ref b k)) (return false)))
    true))

(define (start) : State
  (State (filled (cfg do-grow 8 16) 1) (filled 16 0) 0))

(define (main) : i64
  (let
    [x : State (start)]
    [y : State (start)]
    [once : i64 0]
    (run (&mut x.items) (&mut x.out) (&mut x.count) 15)
    (set! once total)
    (reference (&mut y.items) (&mut y.out) (&mut y.count) 15)
    (cond
      [(not (same? (& x.items) (& y.items))) 1]
      [(not (same? (& x.out) (& y.out))) 2]
      [(!= x.count y.count) 3]
      [(!= total (* 2 once)) 4]
      [else 42])))