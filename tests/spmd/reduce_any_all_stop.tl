;; `any` and `all` stop at the element that decides them, in every mode: what
;; lies past it may be out of range, and what is out of range before it traps
;; with its own index.
(define (any-equal [xs : (& (Slice i64))] [n : i64] [init : bool] [x : i64]) : bool
  (spmd-reduce any ([i : i64 0 n]) init (= (array-ref xs i) x)))

(define (all-other [xs : (& (Slice i32))] [n : i64] [init : bool] [x : i32]) : bool
  (spmd-reduce all ([i : i64 0 n]) init (!= (array-ref xs i) x)))

(define (any-flag [xs : (& (Slice bool))] [n : i64] [init : bool]) : bool
  (spmd-reduce any ([i : i64 0 n]) init (array-ref xs i)))

(define (all-flags [xs : (& (Slice bool))] [n : i64] [init : bool]) : bool
  (spmd-reduce all ([i : i64 0 n]) init (array-ref xs i)))

(define (main) : i64
  (let
    [len : i64 70]
    [wide (make-array i64 70)]
    [narrow (make-array i32 70)]
    [clear (make-array bool 70)]
    [set (make-array bool 70)]
    [at : i64 0]
    (while (< at len)
      (set! (array-ref set at) true)
      (+= at 1))
    (when
      (= (cfg trap-any 1 0) 1)
      (return
        (if (any-equal (& wide) 200 false 1)
          1
          2)))
    (when
      (= (cfg trap-all 1 0) 1)
      (return
        (if (all-other (& narrow) 200 true 1)
          1
          2)))
    (when
      (= (cfg trap-any-flag 1 0) 1)
      (return
        (if (any-flag (& clear) 200 false)
          1
          3)))
    (when
      (= (cfg trap-all-flags 1 0) 1)
      (return
        (if (all-flags (& set) 200 true)
          1
          4)))
    ;; Decided before the first element.
    (unless (any-equal (& wide) 200 true 1) (return 5))
    (when (all-other (& narrow) 200 false 1) (return 6))
    (unless (any-flag (& clear) 200 true) (return 7))
    (when (all-flags (& set) 200 false) (return 8))
    (unless
      (spmd-reduce any ([i : i64 0 200]) true (= (array-ref wide i) 1))
      (return 17))
    (when
      (spmd-reduce all ([i : i64 0 200]) false (= (array-ref wide i) 0))
      (return 18))
    (set! at 0)
    (while (< at len)
      (set! (array-ref wide at) 1)
      (set! (array-ref narrow at) 1)
      (set! (array-ref clear at) true)
      (set! (array-ref set at) false)
      ;; One range ends in front of the element, the other far past the array.
      (when (any-equal (& wide) at false 1) (return 9))
      (unless (all-other (& narrow) at true 1) (return 10))
      (when (any-flag (& clear) at false) (return 11))
      (unless (all-flags (& set) at true) (return 12))
      (unless (any-equal (& wide) 200 false 1) (return 13))
      (when (all-other (& narrow) 200 true 1) (return 14))
      (unless (any-flag (& clear) 200 false) (return 15))
      (when (all-flags (& set) 200 true) (return 16))
      (set! (array-ref wide at) 0)
      (set! (array-ref narrow at) 0)
      (set! (array-ref clear at) false)
      (set! (array-ref set at) true)
      (+= at 1))
    42))