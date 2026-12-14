;; A register chosen for a loop must be free of values the call-hole pass moved
;; there (#11779). That pass can move a value to another register without saving
;; it anywhere; the loop pass then read the old register map and gave `q6` the
;; register that already held the payload address of the inlined `res`, so
;; `note` stored a stack address into `seen`.
(import stdlib.iterator as it)

(defstruct Pair
  (x i64)
  (y i64))

(defstruct Tri
  (u i64)
  (v i64)
  (w i64))

(defenum Res
  (Ok Tri)
  (Err i64))

(define seen : i64
  1)

(define (m [k : i64]) : i64
  (bit-and k 0xfffff))

(define (note [k : i64]) : i64
  (begin
    (if (> k 100000)
      (set! seen k)
      unit)
    seen))

(define (tick [k : i64]) : unit
  (begin
    (note k)
    unit))

(define (mk [k : i64]) : Pair
  (Pair 1 (* k 7)))

(define (tri [k : i64]) : Tri
  (if (> k 30)
    (Tri k seen 4)
    (Tri 3 1 k)))

(define (res [k : i64]) : Res
  (if (= (% k 3) 0)
    (Err k)
    (Ok (tri k))))

(define (tl [_s : (& str)] [_k : i64]) : i64
  (note 1))

(define (f0
  [q1 : (&mut i64)]
  [_q2 : i64]
  [_q3 : i64]
  [q4 : i64]
  [q5 : i64]
  [q6 : i64]
  [_q7 : String]
  [q8 : i64]
  [q9 : i64]
  [_q10 : i64]) : i64
  (let
    [v11 : Pair (mk (tl "de" 5))]
    (let
      [w12 : i64 0]
      (while (< w12 4)
        (set! w12 (+ w12 1))
        (match (res q8)
          [(Ok tv) unit]
          [(Err ev) unit])
        (set! v11.x q5)
        (for [k13 (it.range 0 5)]
          (let
            [w14 : i64 0]
            (while (< w14 4)
              (set! w14 (+ w14 1))
              (when (> (m q9) (deref q1)) (break))
              (set! _q2 (shl (m q4) (bit-and w12 15)))
              (set! v11.y v11.y)))
          (tick
            (if (> q5 7)
              q6
              63))
          (tick (* q4 1)))))
    (tick q9)
    1))

(define (main) : i64
  (let
    [z : i64 5]
    [o : i64 (f0 (&mut z) 63 0 15 64 52 "" 47 40 48)]
    (if (and (= o 1) (= seen 1) (= z 5))
      42
      1)))