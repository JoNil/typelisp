;; Dead code containing move-only aggregates after any diverging operand must
;; pass both ordinary compilation and `--verify-ir` without losing reachability
;; in sibling live branches (#13471).
(defstruct S
  (n i64)
  (b (Box i64)))

(defenum Opt
  (Some i64)
  (None))

(define (drop-box [_b : (Box i64)]) : unit
  unit)

(define (after-set-return) : i64
  (let
    [z : i64 0]
    (begin
      (set! z (return 1))
      (let
        [s (S 1 (box 1))]
        s.n))))

(define (after-replace-return) : i64
  (let
    [z : i64 0]
    (begin
      (replace! z (return 2))
      (let
        [s (S 2 (box 2))]
        s.n))))

(define (after-deref-set-return) : i64
  (let
    [b : (Box i64) (box 0)]
    (begin
      (set! (deref b) (return 3))
      (let
        [s (S 3 (box 3))]
        s.n))))

(define (after-array-set-val-return) : i64
  (let
    [a : (Array i64 2) (array 0 0)]
    (begin
      (set! (array-ref a 0) (return 4))
      (let
        [s (S 4 (box 4))]
        s.n))))

(define (after-array-set-idx-return) : i64
  (let
    [a : (Array i64 2) (array 0 0)]
    (begin
      (set! (array-ref a (return 5)) 1)
      (let
        [s (S 5 (box 5))]
        s.n))))

(define (after-tuple-return) : i64
  (begin
    (let
      [_t
        (tuple
          (return 6)
          (let
            [s (S 6 (box 6))]
            s.n))]
      unit)
    (let
      [s (S 6 (box 6))]
      s.n)))

(define (after-tuple-second-return) : i64
  (begin
    (let
      [_t (tuple 1 (return 7))]
      unit)
    (let
      [s (S 7 (box 7))]
      s.n)))

(define (after-box-return) : i64
  (begin
    (let
      [_b (box (return 8))]
      unit)
    (let
      [s (S 8 (box 8))]
      s.n)))

(define (after-struct-ctor-return) : i64
  (begin
    (let
      [_s (S (return 9) (box 9))]
      unit)
    (let
      [s (S 9 (box 9))]
      s.n)))

(define (after-enum-ctor-return) : i64
  (begin
    (let
      [_o (Opt.Some (return 10))]
      unit)
    (let
      [s (S 10 (box 10))]
      s.n)))

(define (after-array-ref-return) : i64
  (let
    [a : (Array i64 2) (array 10 20)]
    (begin
      (let
        [_x (array-ref a (return 11))]
        unit)
      (let
        [s (S 11 (box 11))]
        s.n))))

(define (after-while-cond-return) : i64
  (begin
    (while (return 12)
      (let
        [s (S 12 (box 12))]
        (begin
          (let
            [_n s.n]
            unit)
          unit)))
    (let
      [s (S 12 (box 12))]
      s.n)))

(define (after-if-cond-return) : i64
  (begin
    (let
      [_x
        (if (return 13)
          (let
            [s (S 13 (box 13))]
            s.n)
          0)]
      unit)
    (let
      [s (S 13 (box 13))]
      s.n)))

(define (after-match-scrut-return) : i64
  (begin
    (let
      [_x
        (match (ann (return 14) : Opt)
          [(Opt.Some n)
            (let
              [s (S n (box n))]
              s.n)]
          [(Opt.None) 0])]
      unit)
    (let
      [s (S 14 (box 14))]
      s.n)))

(define (after-let-set-return) : i64
  (let
    [z : i64 0]
    (let
      [_a (set! z (return 15))]
      [s (S 15 (box 15))]
      s.n)))

(define (after-with-box-return) : i64
  (with
    ([a (box (return 16)) drop-box])
    (let
      [s (S 16 (box 16))]
      (+ s.n (deref a)))))

(define (break-siblings) : i64
  (let
    [z : i64 0]
    [b : (Box i64) (box 0)]
    [a : (Array i64 2) (array 1 2)]
    [sum : i64 0]
    (begin
      (while true
        (begin
          (set! z (break))
          (let
            [s (S 1 (box 1))]
            (set! sum (+ sum s.n)))))
      (while true
        (begin
          (replace! z (break))
          (let
            [s (S 2 (box 2))]
            (set! sum (+ sum s.n)))))
      (while true
        (begin
          (set! (deref b) (break))
          (let
            [s (S 3 (box 3))]
            (set! sum (+ sum s.n)))))
      (while true
        (begin
          (let
            [_t (tuple (break) 1)]
            unit)
          (let
            [s (S 4 (box 4))]
            (set! sum (+ sum s.n)))))
      (while true
        (begin
          (let
            [_x (box (break))]
            unit)
          (let
            [s (S 5 (box 5))]
            (set! sum (+ sum s.n)))))
      (while true
        (begin
          (let
            [_x (S (break) (box 6))]
            unit)
          (let
            [s (S 6 (box 6))]
            (set! sum (+ sum s.n)))))
      (while true
        (begin
          (let
            [_x (array-ref a (break))]
            unit)
          (let
            [s (S 7 (box 7))]
            (set! sum (+ sum s.n)))))
      (+ sum z))))

;; Sibling live branches after a diverging branch must remain reachable.
(define (live-sibling-after-diverging-arm [flag : bool] [opt : Opt]) : i64
  (let
    [a : i64
      (if flag
        (let
          [z : i64 0]
          (begin
            (set! z (return 99))
            (let
              [s (S 1 (box 1))]
              s.n)))
        (let
          [s (S 20 (box 20))]
          s.n))]
    [b : i64
      (match opt
        [(Opt.Some n) (return n)]
        [(Opt.None)
          (let
            [s (S 22 (box 22))]
            s.n)])]
    (+ a b)))

(define (main) : i64
  (let
    [total : i64
      (+
        (+
          (+ (after-set-return) (after-replace-return))
          (+ (after-deref-set-return) (after-array-set-val-return)))
        (+
          (+
            (+ (after-array-set-idx-return) (after-tuple-return))
            (+ (after-tuple-second-return) (after-box-return)))
          (+
            (+
              (+ (after-struct-ctor-return) (after-enum-ctor-return))
              (+ (after-array-ref-return) (after-while-cond-return)))
            (+
              (+ (after-if-cond-return) (after-match-scrut-return))
              (+ (after-let-set-return) (after-with-box-return))))))]
    [b : i64 (break-siblings)]
    [live : i64 (live-sibling-after-diverging-arm false (Opt.None))]
    (if (and (= total 136) (= b 0) (= live 42))
      0
      1)))