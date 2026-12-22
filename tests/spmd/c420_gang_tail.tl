;; Gang tails of direct maps whose plan observes the gang (#12407). A view that
;; ends just past the last gang's base is legal for a lane-zero broadcast but too
;; short for a vector or masked gang, so that gang runs lane by lane. Every
;; kernel is compared with a per-element model of its gang, over all trips from
;; one lane to two gangs and three lanes, so in-place kernels must read every
;; lane before the first store. Returns 42.
(define slots : i64
  64)

(define (gang-width) : i64
  (let
    [count (make-array i64 1)]
    (foreach ([i : i64 0 1]) (set! (array-ref count i) (program-count)))
    (array-ref count 0)))

;; Odd lanes select their even neighbour, which every partial gang contains.
(define (selector [lane : i64]) : i64
  (bit-and lane -2))

(define (gather-index [i : i64]) : i64
  (% (+ (* i 5) 3) slots))

(define (lane-offset [lane : i64]) : i64
  (% (* lane 3) 7))

(defmacro (gang-tail-suite
  [suite : Expr]
  [broadcast-short : Expr]
  [shuffle-short : Expr]
  [broadcast-self : Expr]
  [shuffle-self : Expr]
  [with-shuffle : Expr]
  [with-gather : Expr]
  [with-lane-offset : Expr]
  [with-lane-array : Expr]
  [reset : Expr]
  [matches : Expr]
  [ty : type]) : Decls
  `(begin
    (define (,broadcast-short
      [short : (& (Slice ,ty))]
      [out : (&mut (Slice ,ty))]
      [start : i64]
      [end : i64])
      (:cold) : unit
      (foreach
        ([i : i64 start end])
        (set! (array-ref out i) (spmd-broadcast (array-ref short i) 0))))
    (define (,shuffle-short
      [short : (& (Slice ,ty))]
      [zeros : (& (Slice i64))]
      [out : (&mut (Slice ,ty))]
      [start : i64]
      [end : i64])
      (:cold) : unit
      (foreach
        ([i : i64 start end])
        (set!
          (array-ref out i)
          (spmd-shuffle (array-ref short i) (array-ref zeros i)))))
    (define (,broadcast-self
      [out : (&mut (Slice ,ty))]
      [start : i64]
      [end : i64])
      (:cold) : unit
      (foreach
        ([i : i64 start end])
        (set!
          (array-ref out i)
          (+ (spmd-broadcast (array-ref out i) 0) (cast 1 : ,ty)))))
    (define (,shuffle-self [out : (&mut (Slice ,ty))] [start : i64] [end : i64])
      (:cold) : unit
      (foreach
        ([i : i64 start end])
        (set!
          (array-ref out i)
          (+
            (spmd-shuffle (array-ref out i) (bit-and (program-index) -2))
            (cast 1 : ,ty)))))
    (define (,with-shuffle
      [short : (& (Slice ,ty))]
      [source : (& (Slice ,ty))]
      [first : (&mut (Slice ,ty))]
      [second : (&mut (Slice ,ty))]
      [start : i64]
      [end : i64])
      (:cold) : unit
      (foreach
        ([i : i64 start end])
        (begin
          (set! (array-ref first i) (spmd-broadcast (array-ref short i) 0))
          (set!
            (array-ref second i)
            (spmd-shuffle (array-ref source i) (bit-and (program-index) -2))))))
    (define (,with-gather
      [short : (& (Slice ,ty))]
      [source : (& (Slice ,ty))]
      [indexes : (& (Slice i64))]
      [first : (&mut (Slice ,ty))]
      [second : (&mut (Slice ,ty))]
      [start : i64]
      [end : i64])
      (:cold) : unit
      (foreach
        ([i : i64 start end])
        (begin
          (set! (array-ref first i) (spmd-broadcast (array-ref short i) 0))
          (set! (array-ref second i) (array-ref source (array-ref indexes i))))))
    (define (,with-lane-offset
      [short : (& (Slice ,ty))]
      [source : (& (Slice ,ty))]
      [offsets : (& (Slice i64))]
      [first : (&mut (Slice ,ty))]
      [second : (&mut (Slice ,ty))]
      [start : i64]
      [end : i64])
      (:cold) : unit
      (foreach
        ([i : i64 start end])
        (begin
          (set! (array-ref first i) (spmd-broadcast (array-ref short i) 0))
          (set!
            (array-ref second i)
            (array-ref source (+ i (array-ref offsets (program-index))))))))
    (define (,with-lane-array
      [short : (& (Slice ,ty))]
      [table : (& (Slice ,ty))]
      [first : (&mut (Slice ,ty))]
      [second : (&mut (Slice ,ty))]
      [start : i64]
      [end : i64])
      (:cold) : unit
      (foreach
        ([i : i64 start end])
        (begin
          (set! (array-ref first i) (spmd-broadcast (array-ref short i) 0))
          (set! (array-ref second i) (array-ref table (program-index))))))
    ;; Element j starts as 3j + 1, which every lane type represents exactly.
    (define (,reset [values : (&mut (Slice ,ty))]) : unit
      (let
        [j : i64 0]
        (while (< j slots)
          (set! (array-ref values j) (cast (+ (* j 3) 1) : ,ty))
          (set! j (+ j 1)))))
    ;; kind 0 lane-zero source, 1 selected lane, 2 gather, 3 lane offset,
    ;; 4 lane table. Elements outside the range keep their reset value.
    (define (,matches
      [values : (& (Slice ,ty))]
      [kind : i64]
      [bias : i64]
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
            [base : i64 (- j lane)]
            [active : bool (and (>= j start) (< j end))]
            [source : i64
              (cond
                [(not active) j]
                [(= kind 0) base]
                [(= kind 1) (+ base (selector lane))]
                [(= kind 2) (gather-index j)]
                [(= kind 3) (+ j (lane-offset lane))]
                [else lane])]
            [expected : i64
              (+
                (+ (* source 3) 1)
                (if active
                  bias
                  0))]
            (when
              (!= (array-ref values j) (cast expected : ,ty))
              (set! ok false)))
          (set! j (+ j 1)))
        ok))
    (define (,suite [width : i64] [permute-width : i64]) : i64
      (let
        [source (make-array ,ty 64)]
        [first (make-array ,ty 64)]
        [second (make-array ,ty 64)]
        [zeros (make-array i64 64)]
        [indexes (make-array i64 64)]
        [offsets (make-array i64 64)]
        [start : i64 0]
        [failed : i64 0]
        [j : i64 0]
        (,reset (&mut source))
        (while (< j slots)
          (set! (array-ref zeros j) 0)
          (set! (array-ref indexes j) (gather-index j))
          (set! (array-ref offsets j) (lane-offset j))
          (set! j (+ j 1)))
        (while (< start 6)
          (let
            [trip : i64 1]
            (while (<= trip (+ (* width 2) 3))
              (let
                [end : i64 (+ start trip)]
                [last-base : i64 (+ start (* (/ (- trip 1) width) width))]
                [limit : i64 (+ last-base 1)]
                ;; Every view length from the shortest legal one to a full one.
                (while (<= limit end)
                  (let
                    [short (slice-view source 0 limit)]
                    [wide-short
                      (slice-view
                        source
                        0
                        (if (= permute-width width)
                          limit
                          end))]
                    (,reset (&mut first))
                    (,broadcast-short short (&mut first) start end)
                    (unless
                      (,matches (& first) 0 0 start end width)
                      (set! failed 1))
                    (,reset (&mut first))
                    (,shuffle-short wide-short (& zeros) (&mut first) start end)
                    (unless
                      (,matches (& first) 0 0 start end permute-width)
                      (set! failed 2))
                    (,reset (&mut first))
                    (,reset (&mut second))
                    (,with-shuffle
                      wide-short
                      (& source)
                      (&mut first)
                      (&mut second)
                      start
                      end)
                    (unless
                      (,matches (& first) 0 0 start end permute-width)
                      (set! failed 3))
                    (unless
                      (,matches (& second) 1 0 start end permute-width)
                      (set! failed 4))
                    (,reset (&mut second))
                    (,with-gather
                      wide-short
                      (& source)
                      (& indexes)
                      (&mut first)
                      (&mut second)
                      start
                      end)
                    (unless
                      (,matches (& second) 2 0 start end permute-width)
                      (set! failed 5))
                    (,reset (&mut second))
                    (,with-lane-offset
                      wide-short
                      (& source)
                      (& offsets)
                      (&mut first)
                      (&mut second)
                      start
                      end)
                    (unless
                      (,matches (& second) 3 0 start end permute-width)
                      (set! failed 6))
                    (,reset (&mut second))
                    (,with-lane-array
                      short
                      (& source)
                      (&mut first)
                      (&mut second)
                      start
                      end)
                    (unless
                      (,matches (& second) 4 0 start end width)
                      (set! failed 7)))
                  (set! limit (+ limit 1)))
                (,reset (&mut first))
                (,broadcast-self (&mut first) start end)
                (unless
                  (,matches (& first) 0 1 start end width)
                  (set! failed 8))
                (,reset (&mut first))
                (,shuffle-self (&mut first) start end)
                (unless
                  (,matches (& first) 1 1 start end permute-width)
                  (set! failed 9)))
              (set! trip (+ trip 1))))
          (set! start (+ start 5)))
        failed))))

(gang-tail-suite
  suite-i64
  broadcast-short-i64
  shuffle-short-i64
  broadcast-self-i64
  shuffle-self-i64
  with-shuffle-i64
  with-gather-i64
  with-lane-offset-i64
  with-lane-array-i64
  reset-i64
  matches-i64
  i64)

(gang-tail-suite
  suite-i32
  broadcast-short-i32
  shuffle-short-i32
  broadcast-self-i32
  shuffle-self-i32
  with-shuffle-i32
  with-gather-i32
  with-lane-offset-i32
  with-lane-array-i32
  reset-i32
  matches-i32
  i32)

(gang-tail-suite
  suite-f32
  broadcast-short-f32
  shuffle-short-f32
  broadcast-self-f32
  shuffle-self-f32
  with-shuffle-f32
  with-gather-f32
  with-lane-offset-f32
  with-lane-array-f32
  reset-f32
  matches-f32
  f32)

(define (identity-fill
  [short : (& (Slice i64))]
  [first : (&mut (Slice i64))]
  [out : (&mut (Slice i64))]
  [end : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 end])
    (begin
      (set! (array-ref first i) (spmd-broadcast (array-ref short i) 0))
      (set! (array-ref out i) (+ (* (program-count) 100) (program-index))))))

(define (identity-ok? [width : i64]) : bool
  (let
    [source (make-array i64 64)]
    [first (make-array i64 64)]
    [out (make-array i64 64)]
    [end : i64 (+ (* width 3) 1)]
    [j : i64 0]
    [ok : bool true]
    (identity-fill
      (slice-view source 0 (+ (* width 3) 1))
      (&mut first)
      (&mut out)
      end)
    (identity-fill
      (slice-view source 0 (+ (* width 2) 1))
      (&mut first)
      (&mut out)
      (* width 3))
    (while (< j end)
      (when
        (!= (array-ref out j) (+ (* width 100) (% j width)))
        (set! ok false))
      (set! j (+ j 1)))
    ok))

;; SSE2 has no native shuffle or gather: a loop using one has one-lane gangs.
(define (permute-width [width : i64]) : i64
  (if (= (gang-width) 2)
    1
    width))

(define (main) : i64
  (let
    [width : i64 (gang-width)]
    [narrow-width : i64
      (if (= width 1)
        1
        (* width 2))]
    [wide : i64 (suite-i64 width (permute-width width))]
    [narrow : i64 (suite-i32 narrow-width (permute-width narrow-width))]
    [float : i64 (suite-f32 narrow-width (permute-width narrow-width))]
    (cond
      [(!= wide 0) wide]
      [(!= narrow 0) (+ 10 narrow)]
      [(!= float 0) (+ 20 float)]
      [(not (identity-ok? width)) 30]
      [else 42])))