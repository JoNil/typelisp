;; #12480 audit: each place that lowers a `foreach`, `spmd-reduce` or `spmd-scan`
;; access without a bounds check of its own relies on a check made elsewhere (a
;; gang loop's length guard, a row guard or a lane check). Each `trap-*` cfg runs
;; one such access past the 21 elements of `short`, past an empty lane table or
;; outside its gang, and must trap. `partial-gang` ends the loop one index later.
(define (run-masked-read
  [out : (&mut out (__tl_dyn-array i64))]
  [short : (& short (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (if (> i 2)
      (set! (array-ref out i) (array-ref short i))
      (set! (array-ref out i) 1))))

(define (run-masked-write
  [out : (&mut out (__tl_dyn-array i64))]
  [short : (&mut short (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (if (> i 2)
      (set! (array-ref short i) (array-ref out i))
      (set! (array-ref short i) 1))))

(define (run-masked-offset
  [out : (&mut out (__tl_dyn-array i64))]
  [short : (& short (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (if (> i 2)
      (set! (array-ref out i) (array-ref short (+ i 3)))
      (set! (array-ref out i) 1))))

(define (run-masked-condition
  [out : (&mut out (__tl_dyn-array i64))]
  [short : (& short (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (if (> (array-ref short i) 2)
      (set! (array-ref out i) 3)
      (set! (array-ref out i) 1))))

(define (run-masked-match
  [out : (&mut out (__tl_dyn-array i64))]
  [short : (& short (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (match (array-ref short i)
        [0 4]
        [1 (array-ref short i)]
        [_ 6]))))

(define (run-gather-table
  [out : (&mut out (__tl_dyn-array i64))]
  [short : (& short (__tl_dyn-array i64))]
  [full : (& full (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (array-ref full (array-ref short i)))))

(define (run-gather-computed-table
  [out : (&mut out (__tl_dyn-array i64))]
  [short : (& short (__tl_dyn-array i64))]
  [full : (& full (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (array-ref full (+ (array-ref short i) 2)))))

(define (run-lane-table
  [out : (&mut out (__tl_dyn-array i64))]
  [none : (& none (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (array-ref none (program-index)))))

(define (run-broadcast-lane
  [out : (&mut out (__tl_dyn-array i64))]
  [full : (& full (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (spmd-broadcast (array-ref full i) 99))))

(define (run-shuffle-source
  [out : (&mut out (__tl_dyn-array i64))]
  [short : (& short (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (spmd-shuffle (array-ref short i) (program-index)))))

(define (run-shuffle-selectors
  [out : (&mut out (__tl_dyn-array i64))]
  [short : (& short (__tl_dyn-array i64))]
  [full : (& full (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (spmd-shuffle (array-ref full i) (array-ref short i)))))

(define (run-scan-input
  [out : (&mut out (__tl_dyn-array i64))]
  [short : (& short (__tl_dyn-array i64))]
  [n : i64]) : unit
  (spmd-scan
    sum
    ([i : i64 0 n] [prefix : i64 0])
    (array-ref short i)
    (set! (array-ref out i) prefix)))

(define (run-reduce-mapped
  [out : (&mut out (__tl_dyn-array i64))]
  [short : (& short (__tl_dyn-array i64))]
  [full : (& full (__tl_dyn-array i64))]
  [n : i64]) : unit
  (set!
    (array-ref out 0)
    (spmd-reduce
      sum
      ([i : i64 0 n])
      0
      (* (array-ref short i) (array-ref full i)))))

(define (run-reduce-gather
  [out : (&mut out (__tl_dyn-array i64))]
  [short : (& short (__tl_dyn-array i64))]
  [full : (& full (__tl_dyn-array i64))]
  [n : i64]) : unit
  (set!
    (array-ref out 0)
    (spmd-reduce sum ([i : i64 0 n]) 0 (array-ref full (array-ref short i)))))

(define (run-masked-row
  [out : (&mut out (__tl_dyn-array i64))]
  [short : (& short (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([y : i64 0 2] [x : i64 0 n])
    (if (> x 2)
      (set! (array-ref out (+ (* y n) x)) (array-ref short (+ (* y n) x)))
      (set! (array-ref out (+ (* y n) x)) 1))))

;; An i64 condition over i32 lanes is evaluated in narrower pieces.
(define (run-masked-pieces
  [out : (&mut out (__tl_dyn-array i32))]
  [short : (& short (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (if (> (array-ref short i) 3)
      (set! (array-ref out i) (cast 1 : i32))
      (set! (array-ref out i) (cast 2 : i32)))))

(define (run-reduce-bool [short : (& short (__tl_dyn-array bool))] [n : i64]) : bool
  (spmd-reduce any ([i : i64 0 n]) false (array-ref short i)))

(define (run-fixed-write
  [short : (&mut short (Array i64 21))]
  [full : (& full (__tl_dyn-array i64))]
  [n : i64]) : unit
  (foreach ([i : i64 0 n]) (set! (array-ref short i) (+ (array-ref full i) 1))))

(define (run-slice-read
  [out : (&mut out (Slice i64))]
  [short : (& short (Slice i64))]
  [n : i64]) : unit
  (foreach ([i : i64 0 n]) (set! (array-ref out i) (+ (array-ref short i) 1))))

;; Lanes of an enum array select match arms.
(defenum Item
  (Some i64)
  (None))

(define (run-masked-enum
  [out : (&mut out (__tl_dyn-array i64))]
  [short : (& short (__tl_dyn-array Item))]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (match (array-ref short i)
      [(Some x) (set! (array-ref out i) x)]
      [(None) (set! (array-ref out i) 2)])))

(define (main) : i64
  (let
    [n : i64 (cfg partial-gang 22 40)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 80)]
    [short : (__tl_dyn-array i64) (__tl_make-array i64 21)]
    [full : (__tl_dyn-array i64) (__tl_make-array i64 80)]
    [none : (__tl_dyn-array i64) (__tl_make-array i64 0)]
    [out32 : (__tl_dyn-array i32) (__tl_make-array i32 80)]
    [bools : (__tl_dyn-array bool) (__tl_make-array bool 21)]
    [fixed : (Array i64 21) (make-array i64 21)]
    (when
      (= (cfg trap-masked-read 1 0) 1)
      (run-masked-read (&mut out) (& short) n))
    (when
      (= (cfg trap-masked-write 1 0) 1)
      (run-masked-write (&mut out) (&mut short) n))
    (when
      (= (cfg trap-masked-offset 1 0) 1)
      (run-masked-offset (&mut out) (& short) n))
    (when
      (= (cfg trap-masked-condition 1 0) 1)
      (run-masked-condition (&mut out) (& short) n))
    (when
      (= (cfg trap-masked-match 1 0) 1)
      (run-masked-match (&mut out) (& short) n))
    (when
      (= (cfg trap-gather-table 1 0) 1)
      (run-gather-table (&mut out) (& short) (& full) n))
    (when
      (= (cfg trap-gather-computed-table 1 0) 1)
      (run-gather-computed-table (&mut out) (& short) (& full) n))
    (when
      (= (cfg trap-lane-table 1 0) 1)
      (run-lane-table (&mut out) (& none) n))
    (when
      (= (cfg trap-broadcast-lane 1 0) 1)
      (run-broadcast-lane (&mut out) (& full) n))
    (when
      (= (cfg trap-shuffle-source 1 0) 1)
      (run-shuffle-source (&mut out) (& short) n))
    (when
      (= (cfg trap-shuffle-selectors 1 0) 1)
      (run-shuffle-selectors (&mut out) (& short) (& full) n))
    (when
      (= (cfg trap-scan-input 1 0) 1)
      (run-scan-input (&mut out) (& short) n))
    (when
      (= (cfg trap-reduce-mapped 1 0) 1)
      (run-reduce-mapped (&mut out) (& short) (& full) n))
    (when
      (= (cfg trap-reduce-gather 1 0) 1)
      (run-reduce-gather (&mut out) (& short) (& full) n))
    (when
      (= (cfg trap-masked-row 1 0) 1)
      (run-masked-row (&mut out) (& short) n))
    (when
      (= (cfg trap-masked-pieces 1 0) 1)
      (run-masked-pieces (&mut out32) (& short) n))
    (when
      (= (cfg trap-masked-enum 1 0) 1)
      (run-masked-enum (&mut out) (& (__tl_make-array Item 21)) n))
    (when
      (= (cfg trap-reduce-bool 1 0) 1)
      (when (run-reduce-bool (& bools) n) (return 2)))
    (when
      (= (cfg trap-fixed-write 1 0) 1)
      (run-fixed-write (&mut fixed) (& full) n))
    (when
      (= (cfg trap-slice-read 1 0) 1)
      (let
        [o (slice-mut-view out 0 80)]
        [x (slice-view full 3 21)]
        (run-slice-read o x n)))
    7))