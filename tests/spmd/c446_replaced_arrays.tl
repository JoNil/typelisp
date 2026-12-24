;; #12855: a call in a `foreach` body replaces an array that the body also reads or
;; writes. Each access must use the array of that moment. One cfg picks the call's
;; form (`via-*`), one what `change` does (`do-*`), one where the array is kept
;; (`in-*`), and `read` reads it instead of writing it. A store or read through an old
;; pointer lands in `near`, behind the first array. A shrunk array must trap at
;; element 3.
(import stdlib.iterator)

(define elements : i64
  (cfg do-grow 8 16))

(define (change [a : (&mut (__tl_dyn-array i64))]) : i64
  (begin
    (when
      (cfg
        do-same
        (= (array-ref a 0) 0)
        (!= (array-length (deref a)) (cfg do-grow 64 3)))
      (set! (deref a) (__tl_make-array i64 (cfg do-same 16 (cfg do-grow 64 3))))
      (cfg
        do-same
        (for [k (iterator.range 0 16)]
          (set! (array-ref a k) 5))))
    7))

(define (pick [a : (&mut (__tl_dyn-array i64))]) : (&mut (__tl_dyn-array i64))
  a)

;; Too big to be inlined, so the call stays and the body needs no `if` to be masked.
(define (change-big [a : (&mut (__tl_dyn-array i64))] [x : i64]) : i64
  (let
    [t : i64 (+ (* x 3) (+ (* x 5) (+ (* x 7) (+ (* x 9) (+ (* x 11) x)))))]
    [u : i64 (+ (* t 3) (+ (* t 5) (+ (* t 7) (+ (* t 9) (+ (* t 11) t)))))]
    [v : i64 (+ (* u 3) (+ (* u 5) (+ (* u 7) (+ (* u 9) (+ (* u 11) u)))))]
    (change a)
    (+ 7 (- v v))))

(defmacro (access [a : Expr] [_out : Expr] [i : Expr] [value : Expr]) : Expr
  `(cfg
    read
    (set! (array-ref ,_out ,i) (+ (array-ref ,a ,i) ,value))
    (set! (array-ref ,a ,i) ,value)))

(define (run
  [a : (&mut (__tl_dyn-array i64))]
  [_out : (&mut (__tl_dyn-array i64))]
  [n : i64]) : unit
  (cfg
    (not
      (any via-if via-match via-let via-while via-nested via-big via-varying))
    (foreach
      ([i : i64 0 n])
      (begin
        (change a)
        (if (> i 0)
          (access a _out i 7)
          unit))))
  (cfg
    via-if
    (let
      [on : bool (> n 3)]
      (foreach
        ([i : i64 0 n])
        (begin
          (if on
            (begin
              (change a)
              unit)
            unit)
          (if (> i 0)
            (access a _out i 7)
            unit)))))
  (cfg
    via-match
    (foreach
      ([i : i64 0 n])
      (match i
        [-1 (access a _out i 7)]
        [_
          (begin
            (change a)
            (access a _out i 7))])))
  (cfg
    via-let
    (foreach
      ([i : i64 0 n])
      (let
        [v : i64 (change a)]
        (if (> i 0)
          (access a _out i v)
          unit))))
  (cfg
    via-while
    (let
      [on : bool false]
      (foreach
        ([i : i64 0 n])
        (begin
          (while on
            (begin
              (change a)
              unit))
          (change a)
          (if (> i 0)
            (access a _out i 7)
            unit)))))
  (cfg
    via-nested
    (foreach
      ([i : i64 0 n])
      (begin
        (change (pick a))
        (if (> i 0)
          (access a _out i 7)
          unit))))
  (cfg
    via-big
    (foreach
      ([i : i64 0 n])
      (begin
        (change-big a 1)
        (access a _out i 7))))
  (cfg
    via-varying
    (foreach
      ([i : i64 0 n])
      (begin
        (change-big a i)
        (access a _out i 7))))
  unit)

(defstruct Holder
  (items (__tl_dyn-array i64)))

(define global : (__tl_dyn-array i64)
  (__tl_make-array i64 elements))

(define (main) : i64
  (let
    [h : Holder (Holder (__tl_make-array i64 elements))]
    [rows : (__tl_dyn-array (__tl_dyn-array i64))
      (__tl_make-array (__tl_dyn-array i64) 1)]
    [near : (__tl_dyn-array i64) (__tl_make-array i64 64)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 16)]
    [k : i64 0]
    (set! (array-ref rows 0) (__tl_make-array i64 elements))
    (for [i (iterator.range 0 64)]
      (set! (array-ref near i) 3))
    (run
      (&mut (cfg in-global global (cfg in-row (array-ref rows 0) h.items)))
      (&mut out)
      16)
    (while (< k 64)
      (when (!= (array-ref near k) 3) (return 1))
      (set! k (+ k 1)))
    (set! k 1)
    (while (< k 16)
      (when
        (!=
          (cfg
            read
            (array-ref out k)
            (array-ref
              (cfg in-global global (cfg in-row (array-ref rows 0) h.items))
              k))
          (cfg (all read do-same) 12 7))
        (return 2))
      (set! k (+ k 1)))
    42))