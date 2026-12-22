;; #12628: assigning a view never rewrites a payload that is still viewed.
;; Generated combinations. `main` returns 42, or the number of the first case
;; that failed. The line above a case lists its combination (via and bind only
;; when they aren't direct and let):
;; view, assign, value, reader, made, pre, post, read, after, payload, use, via, bind.
(define four : i64
  4)

(defstruct S
  (a (Box i64))
  (b i64)
  (c i64))

(defenum F
  (FA S)
  (FB i64 i64 i64))

(defstruct M
  (s F)
  (p (Box i64)))

(defstruct G
  (m M)
  (o M))

(define (make-part [n : i64]) : F
  (FA (S (box n) 2 3)))

(define (make-item [n : i64]) : M
  (M (make-part n) (box n)))

(define (make-variant [n : i64]) : M
  (M (FB 4096 n 4096) (box n)))

(define (make-owner [n : i64]) : G
  (G (make-item n) (make-variant 2)))

(define (drop-part [_s : F]) : unit
  unit)

(define (payload-sum [q0 : (& S)]) : i64
  (+ (deref q0.a) (* 2 q0.b) (* 3 q0.c)))

(define (part-sum [s0 : (& F)]) : i64
  (match s0
    [(FA w0) (+ (deref w0.a) (* 2 w0.b) (* 3 w0.c))]
    [(FB _ b0 _) (+ 40 b0)]))

(define (item-sum [m0 : (& M)]) : i64
  (+ (part-sum (& m0.s)) (* 5 (deref m0.p))))

(define (run [_early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner 1)]
      (let
        [u (& g).m]
        (let
          [k : i64 0]
          (while (< k 3)
            (begin
              (match (& g.m.s)
                [(FA q)
                  (begin
                    (when
                      (= k trips)
                      (set!
                        u
                        (make-variant (% (+ (part-sum (& u.s)) (+ 3 k)) 50))))
                    (set! total (% (+ (* 7 total) (payload-sum q)) 113)))]
                [(FB _ b1 _)
                  (begin
                    (begin
                      (when
                        (= k trips)
                        (set!
                          u
                          (make-variant (% (+ (part-sum (& u.s)) (+ 3 k)) 50))))
                      (set! total (% (+ (* 7 total) b1) 113)))
                    unit)])
              (set! k (+ k 1)))))
        (set! g.m.s (FB 7 9 7)))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113)))
    total))

;; shared looparm part payload trip none none none part enumbox direct
(define (case-1) : i64
  (let
    [n : i64 1]
    (run true n)))

(define (drop-owner [_g : G]) : unit
  unit)

(define (run-2 [_early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (with
      ([g (make-owner 1) drop-owner])
      (let
        [u (&mut g).m]
        (let
          [k : i64 0]
          (while (< k (- trips -1))
            (begin
              (match u.s
                [(FA q)
                  (begin
                    (set!
                      u
                      (make-variant (% (+ (part-sum (& u.s)) (+ 3 k)) 50)))
                    (set! total (% (+ (* 7 total) (payload-sum (& q))) 113)))]
                [(FB _ b1 _)
                  (begin
                    (begin
                      (set!
                        u
                        (make-variant (% (+ (part-sum (& u.s)) (+ 3 k)) 50)))
                      (set! total (% (+ (* 7 total) b1) 113)))
                    unit)])
              (set! k (+ k 1)))))
        (set!
          total
          (%
            (+
              (* 7 total)
              (+
                (match u.s
                  [(FA w0) (+ (deref w0.a) (* 2 w0.b) (* 3 w0.c))]
                  [(FB _ b0 _) (+ 40 b0)])
                (* 5 (deref u.p))))
            113))
        (set! g.m.s (FB 7 9 7)))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113)))
    total))

;; mutwith loop2 part selfpayload trip none none direct part enumbox direct
(define (case-2) : i64
  (let
    [n : i64 1]
    (run-2 true n)))

(define (run-3 [_early : bool] [_trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner 1)]
      (let
        [u (& g).m]
        (match (& g.m.s)
          [(FA q)
            (begin
              (set! u (& g).o)
              (set!
                total
                (%
                  (+
                    (* 7 total)
                    (+
                      (match u.s
                        [(FA w0) (+ (deref w0.a) (* 2 w0.b) (* 3 w0.c))]
                        [(FB _ b0 _) (+ 40 b0)])
                      (* 5 (deref u.p))))
                  113))
              (set! total (% (+ (* 7 total) (payload-sum q)) 113)))]
          [(FB _ b1 _)
            (begin
              (begin
                (set! u (& g).o)
                (set!
                  total
                  (%
                    (+
                      (* 7 total)
                      (+
                        (match u.s
                          [(FA w0) (+ (deref w0.a) (* 2 w0.b) (* 3 w0.c))]
                          [(FB _ b0 _) (+ 40 b0)])
                        (* 5 (deref u.p))))
                    113))
                (set! total (% (+ (* 7 total) b1) 113)))
              unit)]))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113))
      (set! total (% (+ (* 7 total) (item-sum (& g.o))) 113)))
    total))

;; shared straight view payload before none none direct none enumbox byref
(define (case-3) : i64
  (let
    [n : i64 1]
    (run-3 true n)))

(defstruct S2
  (:lifetimes r)
  (a (& r i64))
  (b i64)
  (c i64))

(defenum F2
  (:lifetimes r)
  (FA2 (S2 r))
  (FB2 i64 i64 i64))

(defstruct M2
  (:lifetimes r)
  (s (F2 r))
  (p (Box i64)))

(defstruct G2
  (:lifetimes r)
  (m (M2 r))
  (o (M2 r)))

(define (make-part-2 [_n : i64] [rn : (& r i64)]) : (F2 r)
  (FA2 (S2 rn 2 3)))

(define (make-item-2 [n : i64] [rn : (& r i64)]) : (M2 r)
  (M2 (make-part-2 n rn) (box n)))

(define (make-variant-2 [n : i64] [_rn : (& r i64)]) : (M2 r)
  (M2 (FB2 4096 n 4096) (box n)))

(define (make-owner-2 [n : i64] [rn : (& r i64)]) : (G2 r)
  (G2 (make-item-2 n rn) (make-variant-2 2 rn)))

(define (drop-part-2 [_s : (F2 r)]) : unit
  unit)

(defenum X
  (:lifetimes r)
  (X1 (G2 r))
  (X2))

(define (payload-sum-2 [q0 : (& (S2 r))]) : i64
  (+ (deref q0.a) (* 2 q0.b) (* 3 q0.c)))

(define (part-sum-2 [s0 : (& (F2 r))]) : i64
  (match s0
    [(FA2 w0) (+ (deref w0.a) (* 2 w0.b) (* 3 w0.c))]
    [(FB2 _ b0 _) (+ 40 b0)]))

(define (item-sum-2 [m0 : (& (M2 r))]) : i64
  (+ (part-sum-2 (& m0.s)) (* 5 (deref m0.p))))

(define (run-4 [_early : bool] [trips : i64] [rn : (& r i64)]) : i64
  (let
    [total : i64 1]
    (let
      [w (X1 (make-owner-2 1 rn))]
      (match (& w)
        [(X1 g1)
          (begin
            (let
              [u g1.m]
              (match (& g1.m.s)
                [(FA2 q)
                  (begin
                    (let
                      [k : i64 0]
                      (while (< k (- trips 0))
                        (begin
                          (set! u (make-variant-2 (+ 3 k) rn))
                          (set! k (+ k 1)))))
                    (set!
                      total
                      (%
                        (+
                          (* 7 total)
                          (+
                            (match u.s
                              [(FA2 w0) (+ (deref w0.a) (* 2 w0.b) (* 3 w0.c))]
                              [(FB2 _ b0 _) (+ 40 b0)])
                            (* 5 (deref u.p))))
                        113))
                    (set! total (% (+ (* 7 total) (payload-sum-2 (& q))) 113)))]
                [(FB2 _ b1 _)
                  (begin
                    (begin
                      (let
                        [k : i64 0]
                        (while (< k (- trips 0))
                          (begin
                            (set! u (make-variant-2 (+ 3 k) rn))
                            (set! k (+ k 1)))))
                      (set!
                        total
                        (%
                          (+
                            (* 7 total)
                            (+
                              (match u.s
                                [(FA2 w0)
                                  (+ (deref w0.a) (* 2 w0.b) (* 3 w0.c))]
                                [(FB2 _ b0 _) (+ 40 b0)])
                              (* 5 (deref u.p))))
                          113))
                      (set! total (% (+ (* 7 total) b1) 113)))
                    unit)]))
            (set! total (% (+ (* 7 total) (item-sum-2 (& g1.m))) 113)))]
        [(X2) unit]))
    total))

;; payload loop1 fresh payload before none none direct none enumref direct
(define (case-4) : i64
  (let
    [n : i64 1]
    (run-4 true n (& n))))

(define (through-parameter
  [early : bool]
  [_trips : i64]
  [start : i64]
  [g0 : (& a (G2 r))]
  [rn : (& r i64)]) : i64
  (let
    [total start]
    (let
      [u : (in a (M2 r)) g0.m]
      (if early
        (set! u g0.o)
        (set! u (make-variant-2 4 rn)))
      (set!
        total
        (%
          (+
            (* 7 total)
            (+
              (match u.s
                [(FA2 w0) (+ (deref w0.a) (* 2 w0.b) (* 3 w0.c))]
                [(FB2 _ b0 _) (+ 40 b0)])
              (* 5 (deref u.p))))
          113)))
    (set! total (% (+ (* 7 total) (item-sum-2 (& g0.m))) 113))
    (set! total (% (+ (* 7 total) (item-sum-2 (& g0.o))) 113))
    total))

(define (run-5 [early : bool] [trips : i64] [rn : (& r i64)]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner-2 1 rn)]
      (set! total (through-parameter early trips total (& g) rn))
      (set! total (% (+ (* 7 total) (item-sum-2 (& g.m))) 113))
      (set! total (% (+ (* 7 total) (item-sum-2 (& g.o))) 113)))
    total))

;; param eitherarm view none before none none direct none enumref direct
(define (case-5) : i64
  (let
    [n : i64 1]
    (run-5 true n (& n))))

(define (run-6 [_early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner 1)]
      (let
        [u (& g).m]
        (set! u (make-item 3))
        (let
          [v
            (if (= trips 1)
              u
              (& g).o)]
          (match (& v.s)
            [(FA q)
              (begin
                (set! u (make-variant 6))
                (set! total (% (+ (* 7 total) (payload-sum q)) 113)))]
            [(FB _ b1 _)
              (begin
                (begin
                  (set! u (make-variant 6))
                  (set! total (% (+ (* 7 total) b1) 113)))
                unit)])))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113)))
    total))

;; shared reassign fresh selfpayload before none none none none enumbox byref ifother let
(define (case-6) : i64
  (let
    [n : i64 1]
    (run-6 true n)))

(defstruct S3
  (a (Box i64)))

(defenum F3
  (FA3 S3)
  (FB3 i64))

(defstruct M3
  (s F3)
  (p (Box i64)))

(defstruct G3
  (m M3)
  (o M3))

(define (make-part-3 [n : i64]) : F3
  (FA3 (S3 (box n))))

(define (make-item-3 [n : i64]) : M3
  (M3 (make-part-3 n) (box n)))

(define (make-variant-3 [n : i64]) : M3
  (M3 (FB3 n) (box n)))

(define (make-owner-3 [n : i64]) : G3
  (G3 (make-item-3 n) (make-variant-3 2)))

(define (drop-part-3 [_s : F3]) : unit
  unit)

(define (payload-sum-3 [q0 : (& S3)]) : i64
  (deref q0.a))

(define (part-sum-3 [s0 : (& F3)]) : i64
  (match s0
    [(FA3 w0) (deref w0.a)]
    [(FB3 b0) (+ 40 b0)]))

(define (item-sum-3 [m0 : (& M3)]) : i64
  (+ (part-sum-3 (& m0.s)) (* 5 (deref m0.p))))

(define (run-7 [early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner-3 1)]
      (let
        [u (& g).m]
        (set! u (make-item-3 3))
        (let
          [v
            (if (= trips 1)
              (if early
                u
                (& g).o)
              (return total))]
          (match (& v.s)
            [(FA3 q)
              (begin
                (set! u (make-variant-3 6))
                (set! total (% (+ (* 7 total) (payload-sum-3 q)) 113)))]
            [(FB3 b1)
              (begin
                (begin
                  (set! u (make-variant-3 6))
                  (set! total (% (+ (* 7 total) b1) 113)))
                unit)])))
      (set! total (% (+ (* 7 total) (item-sum-3 (& g.m))) 113)))
    total))

;; shared reassign fresh selfpayload before none none none none enumword byref joinreturn let
(define (case-7) : i64
  (let
    [n : i64 1]
    (run-7 true n)))

(define failed : i64
  0)

(define (want [n : i64] [got : i64] [expected : i64]) : unit
  (when (and (= failed 0) (!= got expected)) (set! failed n)))

(define (main) : i64
  (want 1 (case-1) 18)
  (want 2 (case-2) 18)
  (want 3 (case-3) 90)
  (want 4 (case-4) 25)
  (want 5 (case-5) 54)
  (want 6 (case-6) 67)
  (want 7 (case-7) 76)
  (if (= failed 0)
    42
    failed))