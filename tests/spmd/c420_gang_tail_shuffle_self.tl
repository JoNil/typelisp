;; An in-place shuffle whose gang tail must read every lane before the first
;; store (#12407). SSE2 has no shuffle plan and rejects it (#12426), so it is not
;; part of c420_gang_tail.tl. The kernel is compared with a per-element model of
;; its gang, over all trips from one lane to two gangs and three lanes. Returns 42.
(define slots : i64
  64)

(define (gang-width) : i64
  (let
    [count (make-array i64 1)]
    (foreach ([i : i64 0 1]) (set! (array-ref count i) (program-count)))
    (array-ref count 0)))

(defmacro (shuffle-self-suite
  [suite : Expr]
  [shuffle-self : Expr]
  [reset : Expr]
  [matches : Expr]
  [ty : type]) : Decls
  `(begin
    ;; Odd lanes select their even neighbour, which every partial gang contains.
    (define (,shuffle-self [out : (&mut (Slice ,ty))] [start : i64] [end : i64])
      (:cold) : unit
      (foreach
        ([i : i64 start end])
        (set!
          (array-ref out i)
          (+
            (spmd-shuffle (array-ref out i) (bit-and (program-index) -2))
            (cast 1 : ,ty)))))
    ;; Element j starts as 3j + 1, which every lane type represents exactly.
    (define (,reset [values : (&mut (Slice ,ty))]) : unit
      (let
        [j : i64 0]
        (while (< j slots)
          (set! (array-ref values j) (cast (+ (* j 3) 1) : ,ty))
          (set! j (+ j 1)))))
    ;; Elements outside the range keep their reset value.
    (define (,matches
      [values : (& (Slice ,ty))]
      [start : i64]
      [end : i64]
      [width : i64]) : bool
      (let
        [j : i64 0]
        [ok : bool true]
        (while (< j slots)
          (let
            [lane : i64
              (if (< j start)
                0
                (% (- j start) width))]
            [active : bool (and (>= j start) (< j end))]
            [source : i64
              (if active
                (+ (- j lane) (bit-and lane -2))
                j)]
            [expected : i64
              (+
                (+ (* source 3) 1)
                (if active
                  1
                  0))]
            (when
              (!= (array-ref values j) (cast expected : ,ty))
              (set! ok false)))
          (set! j (+ j 1)))
        ok))
    (define (,suite [width : i64]) : bool
      (let
        [first (make-array ,ty 64)]
        [start : i64 0]
        [ok : bool true]
        (while (< start 6)
          (let
            [trip : i64 1]
            (while (<= trip (+ (* width 2) 3))
              (,reset (&mut first))
              (,shuffle-self (&mut first) start (+ start trip))
              (unless
                (,matches (& first) start (+ start trip) width)
                (set! ok false))
              (set! trip (+ trip 1))))
          (set! start (+ start 5)))
        ok))))

(shuffle-self-suite suite-i64 shuffle-self-i64 reset-i64 matches-i64 i64)

(shuffle-self-suite suite-i32 shuffle-self-i32 reset-i32 matches-i32 i32)

(shuffle-self-suite suite-f32 shuffle-self-f32 reset-f32 matches-f32 f32)

(define (main) : i64
  (let
    [width : i64 (gang-width)]
    [narrow-width : i64
      (if (= width 1)
        1
        (* width 2))]
    (cond
      [(not (suite-i64 width)) 1]
      [(not (suite-i32 narrow-width)) 2]
      [(not (suite-f32 narrow-width)) 3]
      [else 42])))