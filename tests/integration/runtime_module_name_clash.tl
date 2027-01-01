;; The runtime's arena module is compiled apart from the program, so a program may
;; define the names that module uses inside and the symbols it exports there.
(import stdlib.iterator)

(defstruct Segment
  (next i64)
  (end i64))

(define (map-segment [size : i64] [mask : i64])
  (:export-symbol "rt_alloc") : i64
  (+ size mask))

(define (alloc-slow [size : i64])
  (:export-symbol "L_rt_alloc_slow") : i64
  (- size 1))

(define (claim [s : Segment])
  (:export-symbol "_tl_linux_arena_claim") : i64
  (- s.end s.next))

(define rt_current_arena : i64
  5)

(define (main) : i64
  (let
    [sum : i64 0]
    (for [i (iterator.range 1 200)]
      (let
        [block : (__tl_dyn-array i64) (__tl_make-array i64 (* i 100))]
        (set! (array-ref block (- (* i 100) 1)) 1)
        (+= sum (array-ref block (- (* i 100) 1)))))
    (if (and
      (= sum 199)
      (= (map-segment 30 5) 35)
      (= (alloc-slow 8) 7)
      (= (claim (Segment 3 9)) 6)
      (= rt_current_arena 5))
      42
      1)))