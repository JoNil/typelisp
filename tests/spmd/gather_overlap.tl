;; #12426: a foreach that gathers from the array it stores to. A later lane must
;; see the store of an earlier lane, in every mode and at every range length.
(define cells : i64
  40)
(define table : (Array i64 40)
  (make-array i64 40))

;; a[i] = a[ix[i]]
(define (gang-i64 [a : (&mut (Slice i64))] [ix : (& (Slice i64))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref a i) (array-ref a (array-ref ix i)))))

(define (gang-i32 [a : (&mut (Slice i32))] [ix : (& (Slice i64))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref a i) (array-ref a (array-ref ix i)))))

(define (gang-f32 [a : (&mut (Slice f32))] [ix : (& (Slice i64))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref a i) (array-ref a (array-ref ix i)))))

;; The index is computed, and the gathered value feeds more arithmetic.
(define (gang-computed
  [a : (&mut (Slice i64))]
  [ix : (& (Slice i64))]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref a i)
      (+ (array-ref a i) (array-ref a (+ (array-ref ix i) 1))))))

;; The gathered array is its own index table.
(define (gang-self [a : (&mut (Slice i64))] [n : i64])
  (:cold) : unit
  (foreach ([i : i64 0 n]) (set! (array-ref a i) (array-ref a (array-ref a i)))))

;; One uniform element, which one of the lanes stores.
(define (gang-uniform [a : (&mut (Slice i32))] [at : i64] [n : i64])
  (:cold) : unit
  (foreach ([i : i64 0 n]) (set! (array-ref a i) (+ (array-ref a at) 1))))

;; A global fixed array, reached without a parameter.
(define (gang-global [ix : (& (Slice i64))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref table i) (array-ref table (array-ref ix i)))))

;; Every element reads its left neighbour, so the seed at 0 moves through the
;; whole range and a stale gang shows at any width.
(define (left-neighbour [k : i64]) : i64
  (if (= k 0)
    0
    (- k 1)))

(define (check-widths [n : i64]) : bool
  (let
    [ix (make-array i64 40)]
    [a (make-array i64 40)]
    [b (make-array i32 40)]
    [c (make-array f32 40)]
    [k : i64 0]
    [ok : bool true]
    (while (< k cells)
      (set! (array-ref ix k) (left-neighbour k))
      (set! (array-ref a k) (+ k 100))
      (set! (array-ref b k) (cast (+ k 100) : i32))
      (set! (array-ref c k) (cast (+ k 100) : f32))
      (set! (array-ref table k) (+ k 100))
      (set! k (+ k 1)))
    (gang-i64 (&mut a) (& ix) n)
    (gang-i32 (&mut b) (& ix) n)
    (gang-f32 (&mut c) (& ix) n)
    (gang-global (& ix) n)
    (set! k 0)
    (while (< k cells)
      (let
        [want : i64
          (if (< k n)
            100
            (+ k 100))]
        (set!
          ok
          (and
            ok
            (= (array-ref a k) want)
            (= (array-ref table k) want)
            (= (array-ref b k) (cast want : i32))
            (= (array-ref c k) (cast want : f32)))))
      (set! k (+ k 1)))
    ok))

(define (check-shapes [n : i64]) : bool
  (let
    [ix (make-array i64 40)]
    [sum (make-array i64 40)]
    [sum-want (make-array i64 40)]
    [self (make-array i64 40)]
    [self-want (make-array i64 40)]
    [one (make-array i32 40)]
    [one-want (make-array i32 40)]
    [k : i64 0]
    [ok : bool true]
    (while (< k cells)
      (set! (array-ref ix k) (- (left-neighbour k) 1))
      (set! (array-ref self k) (left-neighbour k))
      (set! (array-ref self-want k) (left-neighbour k))
      (set! (array-ref sum k) k)
      (set! (array-ref sum-want k) k)
      (set! k (+ k 1)))
    (gang-computed (&mut sum) (& ix) n)
    (gang-self (&mut self) n)
    (gang-uniform (&mut one) 1 n)
    (set! k 0)
    (while (< k n)
      (set!
        (array-ref sum-want k)
        (+ (array-ref sum-want k) (array-ref sum-want (+ (array-ref ix k) 1))))
      (set!
        (array-ref self-want k)
        (array-ref self-want (array-ref self-want k)))
      (set! (array-ref one-want k) (+ (array-ref one-want 1) 1))
      (set! k (+ k 1)))
    (set! k 0)
    (while (< k cells)
      (set!
        ok
        (and
          ok
          (= (array-ref sum k) (array-ref sum-want k))
          (= (array-ref self k) (array-ref self-want k))
          (= (array-ref one k) (array-ref one-want k))))
      (set! k (+ k 1)))
    ok))

(define (main) : i64
  (let
    [sizes : (Array i64 14) (array 0 1 2 3 4 5 7 8 9 15 16 17 33 40)]
    [k : i64 0]
    (while (< k 14)
      (unless (check-widths (array-ref sizes k)) (return (+ 60 k)))
      (unless (check-shapes (array-ref sizes k)) (return (+ 80 k)))
      (set! k (+ k 1)))
    42))