;; Elements of `bool` arrays in loops with gangs: as the value of a reduction, compared
;; with another condition, as a condition of a store, and past an offset. One flag moves through every
;; lane of a gang and of the tail.
(import stdlib.iterator)

(define (all-set [flags : (& (Slice bool))] [start : i64] [end : i64]) : bool
  (spmd-reduce all ([i : i64 start end]) true (array-ref flags i)))

(define (any-set-after [flags : (& (Slice bool))] [start : i64] [end : i64]) : bool
  (spmd-reduce any ([i : i64 start end]) false (array-ref flags (+ i 1))))

(define (any-agrees
  [flags : (& (Slice bool))]
  [xs : (& (Slice i64))]
  [start : i64]
  [end : i64]) : bool
  (spmd-reduce
    any
    ([i : i64 start end])
    false
    (= (array-ref flags i) (> (array-ref xs i) 5))))

(define (choose
  [out : (&mut (Slice u8))]
  [flags : (& (Slice bool))]
  [xs : (& (Slice u8))]
  [start : i64]
  [end : i64]) : unit
  (foreach
    ([i : i64 start end])
    (set!
      (array-ref out i)
      (if (array-ref flags i)
        (+ (array-ref xs i) (cast 1 : u8))
        (cast 9 : u8)))))

(define (check [at : i64]) : bool
  (let
    [one (make-array bool 160)]
    [others (make-array bool 160)]
    [wide (make-array i64 160)]
    [bytes (make-array u8 160)]
    [out (make-array u8 160)]
    [ok : bool true]
    (for [i (iterator.range 0 160)]
      (set! (array-ref one i) (= i at))
      (set! (array-ref others i) (!= i at))
      (set!
        (array-ref wide i)
        (if (= i at)
          2
          9))
      (set! (array-ref bytes i) (cast i : u8)))
    (for [start (iterator.range 0 3)]
      (for [end (iterator.range 140 143)]
        (let
          [inside : bool (and (>= at start) (< at end))]
          [after : bool (and (>= at (+ start 1)) (< at (+ end 1)))]
          (when (= (all-set (& others) start end) inside) (set! ok false))
          (when (!= (any-set-after (& one) start end) after) (set! ok false))
          (when (any-agrees (& one) (& wide) start end) (set! ok false))
          (when
            (not (any-agrees (& others) (& wide) start end))
            (set! ok false)))))
    (choose (&mut out) (& others) (& bytes) 1 142)
    (for [i (iterator.range 0 160)]
      (when
        (!=
          (cast (array-ref out i) : i64)
          (cond [(or (< i 1) (>= i 142)) 0] [(= i at) 9] [else (+ i 1)]))
        (set! ok false)))
    ok))

(define (main) : i64
  (let
    [result : i64 42]
    (for [at (iterator.range 0 150)]
      (unless (check at) (set! result 1)))
    result))