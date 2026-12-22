;; #12628: assigning a view gives it a new value and never changes the owner.
;; Generated combinations. `main` returns 42, or the number of the first case
;; that failed. The line above a case lists its combination (via and bind only
;; when they aren't direct and let):
;; view, assign, value, reader, made, pre, post, read, after, payload, use, via, bind.
(define four : i64
  4)

(defstruct S
  (a i64)
  (b i64)
  (c i64))

(defstruct M
  (s S)
  (p (Box i64)))

(defstruct G
  (m M)
  (o M))

(define (make-part [n : i64]) : S
  (S n 2 3))

(define (make-item [n : i64]) : M
  (M (make-part n) (box n)))

(define (make-owner [n : i64]) : G
  (G (make-item n) (make-item 2)))

(define (drop-part [_s : S]) : unit
  unit)

(defenum X
  (X1 G)
  (X2))

(define (part-sum [s0 : (& S)]) : i64
  (+ s0.a (* 2 s0.b) (* 3 s0.c)))

(define (item-sum [m0 : (& M)]) : i64
  (+ (part-sum (& m0.s)) (* 5 (deref m0.p))))

(define (run [_early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [w (X1 (make-owner 1))]
      (match (& w)
        [(X1 g1)
          (begin
            (let
              [u g1.m]
              (let
                [k : i64 0]
                (while (< k (- trips 0))
                  (begin
                    (set! u (make-item (+ 3 k)))
                    (set! k (+ k 1)))))
              (set!
                total
                (%
                  (+
                    (* 7 total)
                    (+ (+ u.s.a (* 2 u.s.b) (* 3 u.s.c)) (* 5 (deref u.p))))
                  113)))
            (set! total (% (+ (* 7 total) (item-sum (& g1.m))) 113)))]
        [(X2) unit]))
    total))

;; payload loop1 fresh none before none none direct none i64 direct
(define (case-1) : i64
  (let
    [n : i64 1]
    (run true n)))

(define (write-through [m0 : (&mut M)] [n : i64]) : unit
  (begin
    (set! m0.s.a n)
    (set! (deref m0.p) n)))

(define (run-2 [_early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner 1)]
      (let
        [o
          (let
            [u (&mut g).m]
            (write-through (&mut u) 5)
            (match trips
              [2
                (set!
                  u
                  (begin
                    (set! total (+ total 1))
                    (make-item 3)))]
              [_ unit])
            u.s)]
        (set! g.m.s (S 9 2 3))
        (set! total (% (+ (* 7 total) (+ o.a (* 2 o.b) (* 3 o.c))) 113)))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113)))
    total))

;; mut matcharm begin outerlet before lend none none part i64 direct
(define (case-2) : i64
  (let
    [n : i64 1]
    (run-2 true n)))

(define (run-3 [early : bool] [_trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner 1)]
      (let
        [u (& g).m]
        (set!
          u
          (if early
            (make-item 3)
            (make-item 4)))
        (let
          [k : i64 0]
          (while (< k 2)
            (begin
              (let
                [p u.s]
                (begin
                  (set! u (make-item (+ 6 k)))
                  (set!
                    total
                    (% (+ (* 7 total) (+ p.a (* 2 p.b) (* 3 p.c))) 113))))
              (set! k (+ k 1))))))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113)))
    total))

;; shared ifvalueloop fresh copy trip none none none none i64 direct
(define (case-3) : i64
  (let
    [n : i64 1]
    (run-3 true n)))

(define (run-4 [_early : bool] [_trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner 1)]
      (let
        [u (&mut g).m]
        (set! u.s.a 5)
        (set! u (make-item 3))
        (set!
          total
          (%
            (+
              (* 7 total)
              (+ (+ u.s.a (* 2 u.s.b) (* 3 u.s.c)) (* 5 (deref u.p))))
            113)))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113)))
    total))

;; mut straight fresh none before field none direct none i64 direct
(define (case-4) : i64
  (let
    [n : i64 1]
    (run-4 true n)))

(define (run-5 [early : bool] [_trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner 1)]
      (let
        [u (& g).m]
        (set!
          u
          (if early
            (make-item (+ (deref u.p) 3))
            (make-item (+ (deref u.p) 4))))
        (let
          [k : i64 0]
          (while (< k 2)
            (begin
              (let
                [v u]
                (begin
                  (set! u (make-item (+ (deref u.p) (+ 6 k))))
                  (set! total (% (+ (* 7 total) (item-sum (& v))) 113))))
              (set! k (+ k 1)))))
        (set! g.m.s (S 9 2 3)))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113)))
    total))

;; shared ifvalueloop self viewcopy trip none none none part i64 direct
(define (case-5) : i64
  (let
    [n : i64 1]
    (run-5 true n)))

(define (drop-owner [_g : G]) : unit
  unit)

(define (run-6 [early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (with
      ([g (make-owner 1) drop-owner])
      (let
        [u (& g).m]
        (when
          (= trips 2)
          (set!
            u
            (if early
              (make-item 3)
              (make-item 4))))
        (let
          [k : i64 0]
          (while (< k 2)
            (begin
              (let
                [p u.s]
                (begin
                  (set! u (make-item (+ 6 k)))
                  (set! total (% (+ (* 7 total) (part-sum (& p))) 113))))
              (set! k (+ k 1)))))
        (set! total (% (+ (* 7 total) (item-sum (& u))) 113)))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113)))
    total))

;; with armloop fresh copy trip none none ref none i64 byref
(define (case-6) : i64
  (let
    [n : i64 1]
    (run-6 true n)))

(defstruct H
  (xs (Array M 2))
  (n i64))

(define (run-7 [_early : bool] [_trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [hs (H (array (make-item 1) (make-item 2)) 0)]
      (let
        [u (array-ref (& hs).xs 0)]
        (let
          [k : i64 0]
          (while (< k 2)
            (begin
              (let
                [v (array-ref (& hs).xs 0)]
                (begin
                  (let
                    [j : i64 0]
                    (while (< j 2)
                      (begin
                        (set! u (make-item (+ 3 k j)))
                        (set! j (+ j 1)))))
                  (set! total (% (+ (* 7 total) (item-sum (& v))) 113))))
              (set! k (+ k 1)))))
        (set!
          total
          (%
            (+
              (* 7 total)
              (+ (+ u.s.a (* 2 u.s.b) (* 3 u.s.c)) (* 5 (deref u.p))))
            113)))
      (set! total (% (+ (* 7 total) (item-sum (& (array-ref hs.xs 0)))) 113)))
    total))

;; elem nested fresh second trip none none direct none i64 byref
(define (case-7) : i64
  (let
    [n : i64 1]
    (run-7 true n)))

(defenum F
  (FA S)
  (FB i64 i64 i64))

(defstruct M2
  (s F)
  (p (Box i64)))

(defstruct G2
  (m M2)
  (o M2))

(define (make-part-2 [n : i64]) : F
  (FA (S n 2 3)))

(define (make-item-2 [n : i64]) : M2
  (M2 (make-part-2 n) (box n)))

(define (make-variant [n : i64]) : M2
  (M2 (FB 4096 n 4096) (box n)))

(define (make-owner-2 [n : i64]) : G2
  (G2 (make-item-2 n) (make-variant 2)))

(define (drop-part-2 [_s : F]) : unit
  unit)

(defstruct W
  (g G2)
  (n i64))

(define (part-sum-2 [s0 : (& F)]) : i64
  (match s0
    [(FA w0) (+ w0.a (* 2 w0.b) (* 3 w0.c))]
    [(FB _ b0 _) (+ 40 b0)]))

(define (item-sum-2 [m0 : (& M2)]) : i64
  (+ (part-sum-2 (& m0.s)) (* 5 (deref m0.p))))

(define (run-8 [_early : bool] [_trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [w (W (make-owner-2 1) 3)]
      [v0 (& w).g]
      (let
        [u v0.m]
        (with
          ([p u.s drop-part-2])
          (let
            [k : i64 0]
            (while (< k 9)
              (begin
                (set! u (make-variant (+ 3 k)))
                (when (= k 1) (break))
                (set! k (+ k 1)))))
          (set! w.g.m.s (FB 7 9 7))
          (set! total (% (+ (* 7 total) (part-sum-2 (& p))) 113))))
      (set! total (% (+ (* 7 total) (item-sum-2 (& w.g.m))) 113)))
    total))

;; nested break fresh withcopy before none none none part enum byref
(define (case-8) : i64
  (let
    [n : i64 1]
    (run-8 true n)))

(define (through-parameter
  [_early : bool]
  [_trips : i64]
  [start : i64]
  [g0 : (&mut a G)]) : i64
  (let
    [total start]
    (let
      [u : (in a M) g0.m]
      (let
        [k : i64 0]
        (while (< k 9)
          (begin
            (set! u (make-item (+ 3 k)))
            (when
              (= k 1)
              (return
                (begin
                  (let
                    [p9 u.s]
                    (set! total (% (+ (* 7 total) (part-sum (& p9))) 113)))
                  (set! g0.m.s (S 9 2 3))
                  (set! total (% (+ (* 7 total) (item-sum (& g0.m))) 113))
                  total)))
            (set! k (+ k 1)))))
      (let
        [p9 u.s]
        (set! total (% (+ (* 7 total) (part-sum (& p9))) 113)))
      (set! g0.m.s (S 9 2 3)))
    (set! total (% (+ (* 7 total) (item-sum (& g0.m))) 113))
    total))

(define (run-9 [early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner 1)]
      (set! total (through-parameter early trips total (&mut g)))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113)))
    total))

;; mutparam loopreturn fresh none before none none copy part i64 byref
(define (case-9) : i64
  (let
    [n : i64 1]
    (run-9 true n)))

(defstruct Y
  (x X)
  (n i64))

(define (run-10 [_early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [w (Y (X1 (make-owner 1)) 3)]
      [w1 (&mut w).x]
      (match w1
        [(X1 g1)
          (begin
            (let
              [u g1.m]
              [pv u.s]
              (let
                [k : i64 0]
                (while (< k (- trips -1))
                  (begin
                    (write-through (&mut u) 5)
                    (when (= k 1) (set! pv u.s))
                    (set! u (make-item (+ 3 k)))
                    (set! k (+ k 1)))))
              (set!
                total
                (% (+ (* 7 total) (+ pv.a (* 2 pv.b) (* 3 pv.c))) 113)))
            (set! total (% (+ (* 7 total) (item-sum (& g1.m))) 113)))]
        [(X2) unit]))
    total))

;; mutpayload loop2 fresh collected before triplend none none none i64 direct
(define (case-10) : i64
  (let
    [n : i64 1]
    (run-10 true n)))

(defstruct W2
  (g G)
  (n i64))

(define (run-11 [_early : bool] [_trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [w (W2 (make-owner 1) 3)]
      [v0 (& w).g]
      (let
        [u v0.m]
        [v u]
        (set! u v0.o)
        (set!
          total
          (%
            (+
              (* 7 total)
              (+ (+ u.s.a (* 2 u.s.b) (* 3 u.s.c)) (* 5 (deref u.p))))
            113))
        (set! total (% (+ (* 7 total) (item-sum (& v))) 113)))
      (set! total (% (+ (* 7 total) (item-sum (& w.g.m))) 113))
      (set! total (% (+ (* 7 total) (item-sum (& w.g.o))) 113)))
    total))

;; nested straight view viewcopy before none none direct none i64 direct
(define (case-11) : i64
  (let
    [n : i64 1]
    (run-11 true n)))

(define (first-plus [s0 : (& S)] [n : i64]) : i64
  (+ n (+ s0.a (* 2 s0.b) (* 3 s0.c))))

(define (run-12 [_early : bool] [_trips : i64]) : i64
  (let
    [total : i64 1]
    (with
      ([g (make-owner 1) drop-owner])
      (let
        [x1
          (first-plus
            (&
              (let
                [u (&mut g).m]
                [v2 (&mut g).o]
                (set! u v2)
                (set! u v2)
                u.s))
            (begin
              (set! g.m.s (S 9 2 3))
              1))]
        (set! total (% (+ (* 7 total) x1) 113)))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113))
      (set! total (% (+ (* 7 total) (item-sum (& g.o))) 113)))
    total))

;; mutwith twice viewname outerarg before none none none part i64 direct
(define (case-12) : i64
  (let
    [n : i64 1]
    (run-12 true n)))

(define (run-13 [_early : bool] [_trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [w (W2 (make-owner 1) 3)]
      [v0 (&mut w).g]
      (let
        [o
          (array
            (let
              [u v0.m]
              (for [k (array four 6)]
                (begin
                  (set! u.s.a 5)
                  (set! u (make-item k))))
              u.s))]
        (set!
          total
          (%
            (+
              (* 7 total)
              (+
                (array-ref o 0).a
                (* 2 (array-ref o 0).b)
                (* 3 (array-ref o 0).c)))
            113)))
      (set! total (% (+ (* 7 total) (item-sum (& w.g.m))) 113)))
    total))

;; mutnested forloop fresh outerarray before tripfield none none none i64 direct
(define (case-13) : i64
  (let
    [n : i64 1]
    (run-13 true n)))

(define (run-14 [early : bool] [_trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner 1)]
      [u0 (&mut g).m]
      (let
        [o
          (let
            [u1 u0]
            u1.s)]
        (set!
          o
          (let
            [u u0]
            (let
              [r1 (replace! u.p (box 5))]
              (set! total (% (+ (* 7 total) (deref r1)) 113)))
            (when early (set! u (make-item 3)))
            u.s))
        (set! g.m.s (S 9 2 3))
        (set! total (% (+ (* 7 total) (+ o.a (* 2 o.b) (* 3 o.c))) 113)))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113)))
    total))

;; mutname untaken fresh outerset before replace none none part i64 direct
(define (case-14) : i64
  (let
    [n : i64 1]
    (run-14 false n)))

(define (run-15 [_early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [bx (box (make-owner 1))]
      (let
        [x1
          (first-plus
            (&
              (let
                [u (& (deref bx)).m]
                (let
                  [k : i64 0]
                  (while (< k (- trips 1))
                    (begin
                      (set! u (make-item (+ 3 k)))
                      (set! k (+ k 1)))))
                (set!
                  total
                  (%
                    (+
                      (* 7 total)
                      (+ (+ u.s.a (* 2 u.s.b) (* 3 u.s.c)) (* 5 (deref u.p))))
                    113))
                u.s))
            (begin
              (set! (deref bx).m.s (S 9 2 3))
              1))]
        (set! total (% (+ (* 7 total) x1) 113)))
      (set! total (% (+ (* 7 total) (item-sum (& (deref bx).m))) 113)))
    total))

;; box loop0 fresh outerarg before none none direct part i64 direct
(define (case-15) : i64
  (let
    [n : i64 1]
    (run-15 true n)))

(define (run-16 [early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [hs (H (array (make-item 1) (make-item 2)) 0)]
      (let
        [u (array-ref (& hs).xs (- trips 1))]
        [p (array u.s u.s)]
        (when
          (= trips 2)
          (set!
            u
            (if early
              (begin
                (set! total (+ total 1))
                (make-item 3))
              (begin
                (set! total (+ total 1))
                (make-item 4)))))
        (let
          [k : i64 0]
          (while (< k 2)
            (begin
              (set!
                u
                (begin
                  (set! total (+ total 1))
                  (make-item (+ 6 k))))
              (set! k (+ k 1)))))
        (set!
          total
          (%
            (+
              (* 7 total)
              (+ (+ u.s.a (* 2 u.s.b) (* 3 u.s.c)) (* 5 (deref u.p))))
            113))
        (set! (array-ref hs.xs (- trips 1)).s (S 9 2 3))
        (set!
          total
          (%
            (+
              (* 7 total)
              (+
                (array-ref p 1).a
                (* 2 (array-ref p 1).b)
                (* 3 (array-ref p 1).c)))
            113)))
      (set!
        total
        (% (+ (* 7 total) (item-sum (& (array-ref hs.xs (- trips 1))))) 113)))
    total))

;; elemvar armloop begin holder before none none direct part i64 direct
(define (case-16) : i64
  (let
    [n : i64 1]
    (run-16 true n)))

(define (run-17 [_early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner 1)]
      (with
        ([o
            (let
              [u (&mut g).m]
              (match trips
                [2 (set! u (make-item 3))]
                [_ unit])
              (set!
                total
                (%
                  (+
                    (* 7 total)
                    (+ (+ u.s.a (* 2 u.s.b) (* 3 u.s.c)) (* 5 (deref u.p))))
                  113))
              u.s)
            drop-part])
        (set! g.m (make-item 9))
        (set! total (% (+ (* 7 total) (+ o.a (* 2 o.b) (* 3 o.c))) 113)))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113)))
    total))

;; mut matcharm fresh outerwith before none none direct whole i64 direct
(define (case-17) : i64
  (let
    [n : i64 1]
    (run-17 true n)))

(define (run-18 [_early : bool] [_trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner 1)]
      (let
        [o
          (let
            [u (&mut g).m]
            (set! u.s.a 5)
            (let
              [k : i64 0]
              (while (< k 9)
                (begin
                  (set! u (make-item (+ 3 k)))
                  (when (= k 1) (break))
                  (set! k (+ k 1)))))
            (set!
              total
              (%
                (+
                  (* 7 total)
                  (+ (+ u.s.a (* 2 u.s.b) (* 3 u.s.c)) (* 5 (deref u.p))))
                113))
            u.s)]
        (set! total (% (+ (* 7 total) (+ o.a (* 2 o.b) (* 3 o.c))) 113)))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113)))
    total))

;; mut break fresh outerlet before field none direct none i64 direct
(define (case-18) : i64
  (let
    [n : i64 1]
    (run-18 true n)))

(define (run-19 [early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner 1)]
      [u0 (& g).m]
      (let
        [u u0]
        (when
          (= trips 2)
          (set!
            u
            (if early
              (make-item 3)
              (make-item 4))))
        (let
          [k : i64 0]
          (while (< k 2)
            (begin
              (set! u (make-item (+ 6 k)))
              (set! k (+ k 1)))))
        (set!
          total
          (%
            (+
              (* 7 total)
              (+ (+ u.s.a (* 2 u.s.b) (* 3 u.s.c)) (* 5 (deref u.p))))
            113))
        (set! g.m.s (S 9 2 3)))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113)))
    total))

;; name armloop fresh none before none none direct part i64 direct
(define (case-19) : i64
  (let
    [n : i64 1]
    (run-19 true n)))

(define (run-20 [_early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [w (W2 (make-owner 1) 3)]
      [v0 (&mut w).g]
      (let
        [u v0.m]
        (let
          [k : i64 0]
          (while (< k (- trips -1))
            (begin
              (let
                [r1 (replace! u.p (box 5))]
                (set! total (% (+ (* 7 total) (deref r1)) 113)))
              (let
                [p u.s]
                (begin
                  (set! u (make-item (+ 3 k)))
                  (set!
                    total
                    (% (+ (* 7 total) (+ p.a (* 2 p.b) (* 3 p.c))) 113))))
              (set! k (+ k 1)))))
        (let
          [p9 u.s]
          (set! total (% (+ (* 7 total) (+ p9.a (* 2 p9.b) (* 3 p9.c))) 113)))
        (set! w.g.m.s (S 9 2 3)))
      (set! total (% (+ (* 7 total) (item-sum (& w.g.m))) 113)))
    total))

;; mutnested loop2 fresh copy trip tripreplace none copy part i64 direct
(define (case-20) : i64
  (let
    [n : i64 1]
    (run-20 true n)))

(define (run-21 [early : bool] [_trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner 1)]
      (let
        [u (& g).m]
        [v2 (& g).o]
        (when
          early
          (set! u v2)
          (return
            (begin
              (set!
                total
                (%
                  (+
                    (* 7 total)
                    (+ (+ u.s.a (* 2 u.s.b) (* 3 u.s.c)) (* 5 (deref u.p))))
                  113))
              (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113))
              (set! total (% (+ (* 7 total) (item-sum (& g.o))) 113))
              total)))
        (set!
          total
          (%
            (+
              (* 7 total)
              (+ (+ u.s.a (* 2 u.s.b) (* 3 u.s.c)) (* 5 (deref u.p))))
            113)))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113))
      (set! total (% (+ (* 7 total) (item-sum (& g.o))) 113)))
    total))

;; shared return viewname none before none none direct none i64 direct
(define (case-21) : i64
  (let
    [n : i64 1]
    (run-21 true n)))

(define (run-22 [early : bool] [_trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [gs (array (make-owner-2 1) (make-owner-2 2))]
      (for [x (& gs)]
        (let
          [u x.m]
          (set!
            u
            (if early
              (make-variant (% (+ (part-sum-2 (& u.s)) 3) 50))
              (make-variant (% (+ (part-sum-2 (& u.s)) 4) 50)))))
        (set! total (% (+ (* 7 total) (item-sum-2 (& x.m))) 113))))
    total))

;; for ifvalue part none before none none none none enum direct
(define (case-22) : i64
  (let
    [n : i64 1]
    (run-22 true n)))

(define (run-23 [_early : bool] [trips : i64]) : i64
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
          (set! u (make-item 6))
          (set!
            total
            (%
              (+
                (* 7 total)
                (+ (+ v.s.a (* 2 v.s.b) (* 3 v.s.c)) (* 5 (deref v.p))))
              113))))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113)))
    total))

;; shared reassign fresh viewcopy before none none none none i64 direct ifother let
(define (case-23) : i64
  (let
    [n : i64 1]
    (run-23 true n)))

(defstruct S2
  (a (Box i64)))

(defstruct M3
  (s S2))

(defstruct G3
  (m M3)
  (o M3))

(define (make-part-3 [n : i64]) : S2
  (S2 (box n)))

(define (make-item-3 [n : i64]) : M3
  (M3 (make-part-3 n)))

(define (make-owner-3 [n : i64]) : G3
  (G3 (make-item-3 n) (make-item-3 2)))

(define (drop-part-3 [_s : S2]) : unit
  unit)

(define (part-sum-3 [s0 : (& S2)]) : i64
  (deref s0.a))

(define (item-sum-3 [m0 : (& M3)]) : i64
  (part-sum-3 (& m0.s)))

(define (run-24 [_early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner-3 1)]
      (let
        [u (& g).m]
        (set! u (make-item-3 3))
        (let
          [v
            (let
              [y1
                (if (= trips 1)
                  u
                  (& g).o)]
              y1)]
          (set! u (make-item-3 6))
          (set! total (% (+ (* 7 total) (deref v.s.a)) 113))))
      (set! total (% (+ (* 7 total) (item-sum-3 (& g.m))) 113)))
    total))

;; shared reassign fresh viewcopy before none none none none word direct letjoin let
(define (case-24) : i64
  (let
    [n : i64 1]
    (run-24 true n)))

(define (run-25 [_early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner-3 1)]
      (let
        [u (& g).m]
        [k : i64 0]
        (while (< k (- trips -1))
          (begin
            (let
              [v
                (if (= trips 1)
                  (match trips
                    [1 u]
                    [_ (& g).o])
                  (& g).o)]
              (begin
                (set! u (make-item-3 (+ 3 k)))
                (set! total (% (+ (* 7 total) (item-sum-3 (& v))) 113))))
            (set! k (+ k 1)))))
      (set! total (% (+ (* 7 total) (item-sum-3 (& g.m))) 113)))
    total))

;; shared loop2 fresh viewcopy trip none none none none word byref joinjoin let
(define (case-25) : i64
  (let
    [n : i64 1]
    (run-25 true n)))

(defmacro (pick! [n : Expr] [x : Expr] [y : Expr]) : Expr
  `(if (= ,n 1)
    ,x
    ,y))

(define (run-26 [early : bool] [trips : i64]) : i64
  (let
    [total : i64 1]
    (let
      [g (make-owner 1)]
      (let
        [u (&mut g).m]
        (when early (set! u (make-item 3)))
        (let
          [v (pick! trips u (&mut g).o)]
          (set! u (make-item 6))
          (set!
            total
            (%
              (+
                (* 7 total)
                (+ (+ v.s.a (* 2 v.s.b) (* 3 v.s.c)) (* 5 (deref v.p))))
              113))))
      (set! total (% (+ (* 7 total) (item-sum (& g.m))) 113)))
    total))

;; mut armreassign fresh viewcopy before none none none none i64 direct macrojoin let
(define (case-26) : i64
  (let
    [n : i64 1]
    (run-26 true n)))

(define failed : i64
  0)

(define (want [n : i64] [got : i64] [expected : i64]) : unit
  (when (and (= failed 0) (!= got expected)) (set! failed n)))

(define (main) : i64
  (want 1 (case-1) 59)
  (want 2 (case-2) 109)
  (want 3 (case-3) 36)
  (want 4 (case-4) 63)
  (want 5 (case-5) 95)
  (want 6 (case-6) 63)
  (want 7 (case-7) 112)
  (want 8 (case-8) 88)
  (want 9 (case-9) 36)
  (want 10 (case-10) 105)
  (want 11 (case-11) 87)
  (want 12 (case-12) 98)
  (want 13 (case-13) 92)
  (want 14 (case-14) 85)
  (want 15 (case-15) 50)
  (want 16 (case-16) 7)
  (want 17 (case-17) 83)
  (want 18 (case-18) 38)
  (want 19 (case-19) 9)
  (want 20 (case-20) 97)
  (want 21 (case-21) 31)
  (want 22 (case-22) 94)
  (want 23 (case-23) 59)
  (want 24 (case-24) 71)
  (want 25 (case-25) 75)
  (want 26 (case-26) 59)
  (if (= failed 0)
    42
    failed))