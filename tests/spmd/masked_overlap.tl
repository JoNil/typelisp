;; #12426: a masked foreach whose lanes reach each other's elements of one array
;; through different offsets from the index. `ahead` and `apart` only read what
;; no earlier lane stored, or reach further than a gang, so they stay gangs.
(define (copy-right [a : (&mut (Slice i64))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i 100)
      (set! (array-ref a (+ i 1)) (array-ref a i))
      unit)))

(define (copy-right-i32 [a : (&mut (Slice i32))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (!= (array-ref a i) (cast -1 : i32))
      (set! (array-ref a (+ i 1)) (array-ref a i))
      unit)))

(define (copy-right-f32 [a : (&mut (Slice f32))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< (array-ref a i) 1000.0)
      (set! (array-ref a (+ i 1)) (array-ref a i))
      unit)))

;; Bool lanes take the masked plan without a branch.
(define (copy-right-bool [a : (&mut (Slice bool))] [n : i64])
  (:cold) : unit
  (foreach ([i : i64 0 n]) (set! (array-ref a (+ i 1)) (array-ref a i))))

;; The next element must be read before the next lane clears it.
(define (clear-then-read
  [a : (&mut (Slice i64))]
  [b : (&mut (Slice i64))]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i 100)
      (begin
        (set! (array-ref a i) 7)
        (set! (array-ref b i) (array-ref a (+ i 1))))
      unit)))

;; Too large to inline, so the gang calls it out of line.
(define (step [x : i64]) : i64
  (let
    [a : i64 (+ (* x 3) 1)]
    [b : i64 (- (* x 5) 2)]
    [c : i64 (+ (* a 7) (* b 11))]
    [d : i64 (- (* c 13) (* a 5))]
    [e : i64 (- (+ d (* b 3)) (* c 13))]
    (+ 1 (- (- (+ x e) (* b 3)) (- 0 (* a 5))))))

;; The element an earlier lane stored is read inside a call argument.
(define (step-right [a : (&mut (Slice i64))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i 100)
      (set! (array-ref a (+ i 1)) (step (array-ref a i)))
      unit)))

;; Two stores of one element by neighbouring lanes: the later lane wins. This pins
;; today's result. SPEC rejects overlapping masked stores, so the loop becomes an
;; error with #12595.
(define (store-twice [a : (&mut (Slice i64))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i 100)
      (begin
        (set! (array-ref a i) 7)
        (set! (array-ref a (+ i 1)) 9))
      unit)))

(define (ahead [a : (&mut (Slice i64))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i 100)
      (set! (array-ref a i) (+ (array-ref a (+ i 1)) 1))
      unit)))

(define (apart [a : (&mut (Slice i64))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (if (< i 100)
      (set! (array-ref a (+ i 8)) (+ (array-ref a i) 1))
      unit)))

(define (check [n : i64]) : bool
  (let
    [a (make-array i64 50)]
    [b (make-array i32 50)]
    [c (make-array f32 50)]
    [d (make-array bool 50)]
    [cleared (make-array i64 50)]
    [read (make-array i64 50)]
    [twice (make-array i64 50)]
    [next (make-array i64 50)]
    [steps (make-array i64 50)]
    [far (make-array i64 50)]
    [far-want (make-array i64 50)]
    [k : i64 0]
    [ok : bool true]
    (while (< k 50)
      (set! (array-ref a k) (+ k 100))
      (set! (array-ref b k) (cast (+ k 100) : i32))
      (set! (array-ref c k) (cast (+ k 100) : f32))
      (set! (array-ref cleared k) (+ k 100))
      (set! (array-ref next k) (+ k 100))
      (set! (array-ref far k) k)
      (set! (array-ref far-want k) k)
      (set! k (+ k 1)))
    (set! (array-ref d 0) true)
    (copy-right (&mut a) n)
    (copy-right-i32 (&mut b) n)
    (copy-right-f32 (&mut c) n)
    (copy-right-bool (&mut d) n)
    (clear-then-read (&mut cleared) (&mut read) n)
    (store-twice (&mut twice) n)
    (ahead (&mut next) n)
    (apart (&mut far) n)
    (step-right (&mut steps) n)
    (set! k 0)
    (while (< k n)
      (set! (array-ref far-want (+ k 8)) (+ (array-ref far-want k) 1))
      (set! k (+ k 1)))
    (set! k 0)
    (while (< k 50)
      (let
        [copied : i64
          (if (<= k n)
            100
            (+ k 100))]
        [inside : bool (< k n)]
        (set!
          ok
          (and
            ok
            (= (array-ref a k) copied)
            (= (array-ref b k) (cast copied : i32))
            (= (array-ref c k) (cast copied : f32))
            (= (array-ref d k) (<= k n))
            (=
              (array-ref read k)
              (if inside
                (+ k 101)
                0))
            (=
              (array-ref twice k)
              (cond [inside 7] [(and (= k n) (> n 0)) 9] [else 0]))
            (=
              (array-ref next k)
              (if inside
                (+ k 102)
                (+ k 100)))
            (=
              (array-ref steps k)
              (if (<= k n)
                k
                0))
            (= (array-ref far k) (array-ref far-want k)))))
      (set! k (+ k 1)))
    ok))

(define (main) : i64
  (let
    [sizes : (Array i64 14) (array 0 1 2 3 4 5 7 8 9 15 16 17 33 40)]
    [k : i64 0]
    (while (< k 14)
      (unless (check (array-ref sizes k)) (return (+ 60 k)))
      (set! k (+ k 1)))
    42))