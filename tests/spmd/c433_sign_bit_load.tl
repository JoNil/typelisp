;; A load whose `bit-and` only feeds a planned sign-bit compare (#12421): the
;; plan skips the and and shifts the loaded value itself, so the load must not
;; fold into it. Either operand order and every polarity, over a full vector
;; body and a tail. Exits 42.
(define (rhs-eq1 [a : (& (Slice i64))] [dst : (&mut (Slice i64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref dst i)
      (if (= (bit-and 1 (array-ref a i)) 1)
        3
        6))))

(define (rhs-eq0 [a : (& (Slice i64))] [dst : (&mut (Slice i64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref dst i)
      (if (= (bit-and 1 (array-ref a i)) 0)
        3
        6))))

(define (rhs-ne1 [a : (& (Slice i64))] [dst : (&mut (Slice i64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref dst i)
      (if (!= (bit-and 1 (array-ref a i)) 1)
        3
        6))))

(define (rhs-ne0 [a : (& (Slice i64))] [dst : (&mut (Slice i64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref dst i)
      (if (!= (bit-and 1 (array-ref a i)) 0)
        3
        6))))

(define (lhs-eq1 [a : (& (Slice i64))] [dst : (&mut (Slice i64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref dst i)
      (if (= (bit-and (array-ref a i) 1) 1)
        3
        6))))

(define (lhs-eq0 [a : (& (Slice i64))] [dst : (&mut (Slice i64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref dst i)
      (if (= (bit-and (array-ref a i) 1) 0)
        3
        6))))

(define (lhs-ne1 [a : (& (Slice i64))] [dst : (&mut (Slice i64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref dst i)
      (if (!= (bit-and (array-ref a i) 1) 1)
        3
        6))))

(define (lhs-ne0 [a : (& (Slice i64))] [dst : (&mut (Slice i64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref dst i)
      (if (!= (bit-and (array-ref a i) 1) 0)
        3
        6))))

(define (bit5 [a : (& (Slice i64))] [dst : (&mut (Slice i64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref dst i)
      (if (= (bit-and 32 (array-ref a i)) 32)
        3
        6))))

;; Whether `dst` is `odd` where `a` is odd and `even` elsewhere.
(define (blend-ok?
  [a : (& (Slice i64))]
  [dst : (& (Slice i64))]
  [odd : i64]
  [even : i64]) : bool
  (let
    [ok : bool true]
    [k : i64 0]
    (while (< k 19)
      (when
        (!=
          (array-ref dst k)
          (if (= (% (array-ref a k) 2) 1)
            odd
            even))
        (set! ok false))
      (+= k 1))
    ok))

(define (main) : i64
  (let
    [a : (Array i64 19) (array 1 0 3 2 4 5 6 7 32 33 1 1 0 0 9 8 11 13 10)]
    [dst (make-array i64 19)]
    [k : i64 0]
    (rhs-eq1 (& a) (&mut dst) 19)
    (unless (blend-ok? (& a) (& dst) 3 6) (return 1))
    (rhs-eq0 (& a) (&mut dst) 19)
    (unless (blend-ok? (& a) (& dst) 6 3) (return 2))
    (rhs-ne1 (& a) (&mut dst) 19)
    (unless (blend-ok? (& a) (& dst) 6 3) (return 3))
    (rhs-ne0 (& a) (&mut dst) 19)
    (unless (blend-ok? (& a) (& dst) 3 6) (return 4))
    (lhs-eq1 (& a) (&mut dst) 19)
    (unless (blend-ok? (& a) (& dst) 3 6) (return 5))
    (lhs-eq0 (& a) (&mut dst) 19)
    (unless (blend-ok? (& a) (& dst) 6 3) (return 6))
    (lhs-ne1 (& a) (&mut dst) 19)
    (unless (blend-ok? (& a) (& dst) 6 3) (return 7))
    (lhs-ne0 (& a) (&mut dst) 19)
    (unless (blend-ok? (& a) (& dst) 3 6) (return 8))
    (bit5 (& a) (&mut dst) 19)
    (while (< k 19)
      (when
        (!=
          (array-ref dst k)
          (if (or (= k 8) (= k 9))
            3
            6))
        (return 9))
      (+= k 1))
    42))