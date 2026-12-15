; `spmd-compact` evaluates its start, end and slot seed in the enclosing scope,
; like `foreach`, `spmd-scan` and `spmd-reduce` (#11817). An index or slot
; spelled like an outer local must not capture those operands.
; The end bound names the index spelling: with outer `i` = 8 the body runs 8
; times, not 0.
(define (end-names-index [i : i64] [out : (&mut out (__tl_dyn-array i64))]) : i64
  (spmd-compact
    ([i : i64 0 i] [s : i64 0])
    true
    (set! (array-ref out s) (+ i 5))))

; The slot seed names the index spelling: it starts at the outer `i`.
(define (seed-names-index [i : i64] [out : (&mut out (__tl_dyn-array i64))]) : i64
  (spmd-compact
    ([i : i64 0 4] [s : i64 i])
    true
    (set! (array-ref out s) (+ i 20))))

; Start, end and seed all name the index spelling.
(define (all-name-index [i : i64] [out : (&mut out (__tl_dyn-array i64))]) : i64
  (spmd-compact
    ([i : i64 (+ i 1) (+ i 6)] [s : i64 (- i 2)])
    (= (% i 2) 0)
    (set! (array-ref out s) i)))

; The slot is spelled like an outer local that the end and seed read.
(define (slot-names-outer [s : i64] [out : (&mut out (__tl_dyn-array i64))]) : i64
  (spmd-compact ([i : i64 0 s] [s : i64 s]) true (set! (array-ref out s) i)))

; The index is spelled like the outer slot local and the slot like the outer
; index local.
(define (swapped-names
  [i : i64]
  [s : i64]
  [out : (&mut out (__tl_dyn-array i64))]) : i64
  (spmd-compact
    ([s : i64 i s] [i : i64 (+ i s)])
    true
    (set! (array-ref out i) s)))

; Control: the same loops with distinct names.
(define (distinct-names [n : i64] [out : (&mut out (__tl_dyn-array i64))]) : i64
  (spmd-compact
    ([k : i64 0 n] [s : i64 n])
    true
    (set! (array-ref out s) (+ k 20))))

(define (filled [n : i64]) : (__tl_dyn-array i64)
  (let
    [out : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [k : i64 0]
    (while (< k n)
      (set! (array-ref out k) -1)
      (set! k (+ k 1)))
    out))

(define (case-end-names-index) : bool
  (let
    [out : (__tl_dyn-array i64) (filled 9)]
    (and
      (= (end-names-index 8 (&mut out)) 8)
      (= (array-ref out 0) 5)
      (= (array-ref out 7) 12)
      (= (array-ref out 8) -1))))

(define (case-seed-names-index) : bool
  (let
    [out : (__tl_dyn-array i64) (filled 15)]
    (and
      (= (seed-names-index 10 (&mut out)) 14)
      (= (array-ref out 9) -1)
      (= (array-ref out 10) 20)
      (= (array-ref out 13) 23)
      (= (array-ref out 14) -1))))

(define (case-all-name-index) : bool
  (let
    [out : (__tl_dyn-array i64) (filled 12)]
    (and
      (= (all-name-index 7 (&mut out)) 8)
      (= (array-ref out 4) -1)
      (= (array-ref out 5) 8)
      (= (array-ref out 6) 10)
      (= (array-ref out 7) 12)
      (= (array-ref out 8) -1))))

(define (case-slot-names-outer) : bool
  (let
    [out : (__tl_dyn-array i64) (filled 12)]
    (and
      (= (slot-names-outer 5 (&mut out)) 10)
      (= (array-ref out 4) -1)
      (= (array-ref out 5) 0)
      (= (array-ref out 9) 4)
      (= (array-ref out 10) -1))))

(define (case-swapped-names) : bool
  (let
    [out : (__tl_dyn-array i64) (filled 12)]
    (and
      (= (swapped-names 2 6 (&mut out)) 12)
      (= (array-ref out 7) -1)
      (= (array-ref out 8) 2)
      (= (array-ref out 11) 5))))

(define (case-distinct-names) : bool
  (let
    [out : (__tl_dyn-array i64) (filled 21)]
    (and
      (= (distinct-names 10 (&mut out)) 20)
      (= (array-ref out 9) -1)
      (= (array-ref out 10) 20)
      (= (array-ref out 19) 29)
      (= (array-ref out 20) -1))))

(define (main) : i64
  (cond
    [(not (case-end-names-index)) 1]
    [(not (case-seed-names-index)) 2]
    [(not (case-all-name-index)) 3]
    [(not (case-slot-names-outer)) 4]
    [(not (case-swapped-names)) 5]
    [(not (case-distinct-names)) 6]
    [else 42]))