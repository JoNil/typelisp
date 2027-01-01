;; What a loop sees of its gangs: the number of a lane, how many there are, and elements of
;; other lanes. Each result is compared with the definition of the form, in plain loops. The
;; ranges end in a part of a gang, start anywhere and also below 0.
(define (mix [x : i64] [y : i64]) : i64
  (+ (* x x) y))

;; How many lanes the gangs of a loop over elements of `i64` have.
(define (gang-width [o : (&mut (Slice i64))]) : i64
  (begin
    (foreach ([i : i64 0 1]) (set! (array-ref o i) (program-count)))
    (array-ref o 0)))

(define (run
  [form : i64]
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [s : (& (Slice i64))]
  [o : (&mut (Slice i64))]
  [lo : i64]
  [hi : i64]
  [k : i64])
  (:cold) : unit
  (cond
    [(= form 0)
      (foreach
        ([i : i64 lo hi])
        (set! (array-ref o i) (+ (* (program-count) 100) (program-index))))]
    [(= form 1)
      (foreach
        ([i : i64 lo hi])
        (when
          (> (array-ref b i) (array-ref a i))
          (set! (array-ref o i) (program-index))))]
    [(= form 2)
      (foreach
        ([i : i64 lo hi])
        (set!
          (array-ref o i)
          (array-ref a (- (- (program-count) 1) (program-index)))))]
    [(= form 3)
      (foreach
        ([i : i64 lo hi])
        (set! (array-ref o i) (array-ref a (+ i (program-index)))))]
    [(= form 4)
      (foreach
        ([i : i64 lo hi])
        (set!
          (array-ref o i)
          (+ (array-ref a i) (spmd-broadcast (array-ref a i) k))))]
    [(= form 5)
      (foreach
        ([i : i64 lo hi])
        (set! (array-ref o i) (mix (array-ref a i) (program-index))))]
    [(= form 6)
      (foreach
        ([i : i64 lo hi])
        (let
          [x : i64 (array-ref a i)]
          (set! (array-ref o i) (+ x (spmd-shuffle x (array-ref s i))))))]
    [(= form 7)
      ;; The element that another lane stores indexes A.
      (foreach
        ([i : i64 lo hi])
        (set! (array-ref o i) (array-ref a (spmd-broadcast (array-ref o i) k))))]
    [(= form 8)
      (foreach
        ([i : i64 lo hi])
        (set!
          (array-ref o i)
          (array-ref a (spmd-shuffle (array-ref o i) (array-ref s i)))))]
    [(= form 9)
      (foreach
        ([i : i64 lo hi])
        (let
          [x : i64 (spmd-shuffle (array-ref o i) (array-ref s i))]
          (when (< i 20) (set! (array-ref o i) (+ x (array-ref a i))))))]
    [(= form 10)
      (set!
        (array-ref o 0)
        (spmd-reduce
          sum
          ([i : i64 lo hi])
          7
          (+ (* (array-ref a i) (program-index)) (program-count))))]
    [(= form 11)
      (set!
        (array-ref o 0)
        (spmd-reduce
          sum
          ([i : i64 lo hi])
          7
          (- (spmd-shuffle (array-ref a i) (array-ref s i)) (array-ref b i))))]
    [else
      (set!
        (array-ref o 0)
        (spmd-reduce
          sum
          ([i : i64 lo hi])
          7
          (* (spmd-broadcast (array-ref a i) k) (array-ref b i))))]))

;; What iteration I of FORM leaves in element I, or adds to the sum. OLD is O before the
;; loop, LANE the lane of I, and FIRST the index of its gang's lane 0.
(define (wanted
  [form : i64]
  [a : (& (Slice i64))]
  [b : (& (Slice i64))]
  [s : (& (Slice i64))]
  [old : (& (Slice i64))]
  [i : i64]
  [lane : i64]
  [width : i64]
  [k : i64]) : i64
  (let
    [first : i64 (- i lane)]
    (cond
      [(= form 0) (+ (* width 100) lane)]
      [(= form 1)
        (if (> (array-ref b i) (array-ref a i))
          lane
          (array-ref old i))]
      [(= form 2) (array-ref a (- (- width 1) lane))]
      [(= form 3) (array-ref a (+ i lane))]
      [(= form 4) (+ (array-ref a i) (array-ref a (+ first k)))]
      [(= form 5) (+ (* (array-ref a i) (array-ref a i)) lane)]
      [(= form 6) (+ (array-ref a i) (array-ref a (+ first (array-ref s i))))]
      [(= form 7) (array-ref a (array-ref old (+ first k)))]
      [(= form 8) (array-ref a (array-ref old (+ first (array-ref s i))))]
      [(= form 9)
        (if (< i 20)
          (+ (array-ref old (+ first (array-ref s i))) (array-ref a i))
          (array-ref old i))]
      [(= form 10) (+ (* (array-ref a i) lane) width)]
      [(= form 11) (- (array-ref a (+ first (array-ref s i))) (array-ref b i))]
      [else (* (array-ref a (+ first k)) (array-ref b i))])))

(define (right? [form : i64] [width : i64] [lo : i64] [hi : i64] [k : i64]) : bool
  (let
    [a (make-array i64 64)]
    [b (make-array i64 64)]
    [s (make-array i64 64)]
    [o (make-array i64 64)]
    [old (make-array i64 64)]
    [sum : i64 7]
    [i : i64 0]
    (while (< i 64)
      (set! (array-ref a i) (+ 3 (% (* i 37) 41)))
      (set! (array-ref b i) (% (* i 11) 47))
      (set! (array-ref old i) (% (* i 13) 64))
      (set! (array-ref o i) (array-ref old i))
      (set! i (+ i 1)))
    ;; Neighbours swap, and a lane that has none keeps its own.
    (set! i lo)
    (while (< i hi)
      (let
        [lane : i64 (% (- i lo) width)]
        [other : i64 (bit-xor lane 1)]
        (set!
          (array-ref s i)
          (if (and (< other width) (< (+ (- i lane) other) hi))
            other
            lane)))
      (set! i (+ i 1)))
    (run form (& a) (& b) (& s) (&mut o) lo hi k)
    (set! i 0)
    (while (< i 64)
      (if (and (>= i lo) (< i hi))
        (let
          [want : i64
            (wanted form (& a) (& b) (& s) (& old) i (% (- i lo) width) width k)]
          (if (>= form 10)
            (set! sum (+ sum want))
            (when (!= (array-ref o i) want) (return false))))
        (when
          (and (< form 10) (!= (array-ref o i) (array-ref old i)))
          (return false)))
      (set! i (+ i 1)))
    (or (< form 10) (= (array-ref o 0) sum))))

(define (below
  [a : (& (Slice i64))]
  [o : (&mut (Slice i64))]
  [lo : i64]
  [hi : i64])
  (:cold) : unit
  (foreach
    ([i : i64 lo hi])
    (set!
      (array-ref o (+ i 30))
      (+
        (* (array-ref a (+ i 30)) 100)
        (+ (* (program-index) 10) (array-ref a (- (+ i 30) (program-index))))))))

(define (below-right? [width : i64] [lo : i64] [hi : i64]) : bool
  (let
    [a (make-array i64 64)]
    [o (make-array i64 64)]
    [i : i64 0]
    (while (< i 64)
      (set! (array-ref a i) (% (* i 7) 9))
      (set! i (+ i 1)))
    (below (& a) (&mut o) lo hi)
    (set! i lo)
    (while (< i hi)
      (let
        [lane : i64 (% (- i lo) width)]
        (when
          (!=
            (array-ref o (+ i 30))
            (+
              (* (array-ref a (+ i 30)) 100)
              (+ (* lane 10) (array-ref a (+ (- i lane) 30)))))
          (return false)))
      (set! i (+ i 1)))
    true))

(define (main) : i64
  (let
    [one (make-array i64 1)]
    [width : i64 (gang-width (&mut one))]
    [form : i64 0]
    (while (< form 13)
      (let
        [lo : i64 0]
        (while (< lo 6)
          (let
            [hi : i64 lo]
            (while (< hi 40)
              (unless (right? form width lo hi 0) (return (+ form 1)))
              (set! hi (+ hi 1))))
          ;; Lane 1 of whole gangs.
          (when
            (and (> width 1) (not (right? form width lo (+ lo (* width 3)) 1)))
            (return (+ form 1)))
          (set! lo (+ lo 1))))
      (set! form (+ form 1)))
    (set! form -11)
    (while (< form 2)
      (unless (below-right? width form (+ form 23)) (return 20))
      (set! form (+ form 1)))
    42))