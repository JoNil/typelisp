;; #12426: foreach bodies that keep their gang plan. A gather from an array the
;; body does not store to has no order to keep, and a body that evaluates a lane
;; identity form is defined by its gang, which reads every lane before it stores.
(define (gather-i64
  [out : (&mut (Slice i64))]
  [a : (& (Slice i64))]
  [ix : (& (Slice i64))]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (+ (array-ref out i) (array-ref a (array-ref ix i))))))

(define (gather-i32
  [out : (&mut (Slice i32))]
  [a : (& (Slice i32))]
  [ix : (& (Slice i64))]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (array-ref a (array-ref ix i)))))

(define (gather-f32
  [out : (&mut (Slice f32))]
  [a : (& (Slice f32))]
  [ix : (& (Slice i64))]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set! (array-ref out i) (array-ref a (array-ref ix i)))))

;; The destination is also the index table, but each lane reads only its own
;; element of it.
(define (index-in-place
  [p : (&mut (Slice i64))]
  [a : (& (Slice i64))]
  [n : i64])
  (:cold) : unit
  (foreach ([i : i64 0 n]) (set! (array-ref p i) (array-ref a (array-ref p i)))))

;; The two halves of a mutable split never overlap.
(define (split-gather [v : (&mut (Slice i64))] [ix : (& (Slice i64))] [n : i64])
  (:cold) : unit
  (match (slice-split-at-mut v 20)
    [(tuple left right)
      (foreach
        ([i : i64 0 n])
        (set! (array-ref right i) (array-ref left (array-ref ix i))))]))

(define (lane-offset
  [a : (&mut (Slice i64))]
  [offsets : (& (Slice i64))]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref a i)
      (array-ref a (+ i (array-ref offsets (program-index)))))))

(define (lane-tagged [a : (&mut (Slice i64))] [ix : (& (Slice i64))] [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref a i)
      (+ (array-ref a (array-ref ix i)) (* 0 (program-index))))))

(define (main) : i64
  (let
    [ix (make-array i64 20)]
    [a (make-array i64 20)]
    [a32 (make-array i32 20)]
    [af (make-array f32 20)]
    [out (make-array i64 20)]
    [out32 (make-array i32 20)]
    [outf (make-array f32 20)]
    [p (make-array i64 20)]
    [halves (make-array i64 40)]
    [zeros (make-array i64 20)]
    [shifted (make-array i64 20)]
    [tagged (make-array i64 20)]
    [lanes (make-array i64 20)]
    [k : i64 0]
    (while (< k 20)
      (set! (array-ref ix k) (% (+ (* k 7) 3) 20))
      (set! (array-ref p k) (% (+ (* k 7) 3) 20))
      (set! (array-ref a k) (* k 3))
      (set! (array-ref a32 k) (cast (* k 3) : i32))
      (set! (array-ref af k) (cast (* k 3) : f32))
      (set! (array-ref halves k) (* k 3))
      (set! (array-ref shifted k) k)
      (set! (array-ref tagged k) (+ k 1))
      (set! k (+ k 1)))
    (gather-i64 (&mut out) (& a) (& ix) 20)
    (gather-i32 (&mut out32) (& a32) (& ix) 20)
    (gather-f32 (&mut outf) (& af) (& ix) 20)
    (index-in-place (&mut p) (& a) 20)
    (split-gather (&mut halves) (& ix) 20)
    (lane-offset (&mut shifted) (& zeros) 20)
    (set! k 0)
    (while (< k 20)
      (let
        [want : i64 (* (array-ref ix k) 3)]
        (unless
          (and
            (= (array-ref out k) want)
            (= (array-ref out32 k) (cast want : i32))
            (= (array-ref outf k) (cast want : f32))
            (= (array-ref p k) want)
            (= (array-ref halves (+ k 20)) want)
            (= (array-ref shifted k) k))
          (return (+ 60 k))))
      (set! k (+ k 1)))
    ;; Lane 0 reads element 0 and every other lane its left neighbour. A gang
    ;; reads before it stores, so the last lane of the first gang of W lanes
    ;; ends with W - 1.
    (set! k 0)
    (while (< k 20)
      (set!
        (array-ref ix k)
        (if (= k 0)
          0
          (- k 1)))
      (set! k (+ k 1)))
    (lane-tagged (&mut tagged) (& ix) 16)
    (foreach ([i : i64 0 16]) (set! (array-ref lanes i) (program-count)))
    (let
      [width : i64 (array-ref lanes 0)]
      (if (or (= width 1) (= (array-ref tagged (- width 1)) (- width 1)))
        42
        1))))