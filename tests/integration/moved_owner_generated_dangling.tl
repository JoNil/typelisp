;; #12572: a copy never shows a dead box or another variant's bytes.
;; Generated from combinations of how a copy is read and held, how its owner
;; moves, who writes, and the control flow between. `main` returns 42, or the
;; number of the first case that failed. The line above a case lists its
;; combination: read, held, place, move, writer, flow, payload, own, ctx, use.
(define four : i64
  4)

(defstruct In
  (:lifetimes r)
  (a (& r i64))
  (b i64)
  (c i64))

(defstruct S
  (:lifetimes r)
  (i (In r))
  (k (Box i64)))

(define (make-owner [n : (& r i64)] [_q : (& r i64)]) : (S r)
  (S (In n 2 3) (box 4)))

(define (clobber [x0 : i64]) : i64
  (let
    [e1 : (Box i64) (box 66)]
    [e2 : (Box i64) (box 77)]
    [u0 : (Array i64 64) (make-array i64 64)]
    [i : i64 0]
    (while (< i 64)
      (begin
        (set! (array-ref u0 i) x0)
        (set! i (+ i 1))))
    (+ (array-ref u0 3) (deref e1) (deref e2))))

(defenum Y
  (:lifetimes r)
  (Y1 (In r) i64)
  (Y2))

(define (write-parameter [o : (S r)] [_n : (& r i64)] [q : (& r i64)]) : i64
  (begin
    (set! o.i.a q)
    (set! o.i.b 5)
    (+ (deref o.i.a) o.i.b o.i.c)))

(define (finish [x : i64] [p : (S r)] [_n : (& r i64)] [_q : (& r i64)]) : i64
  (+ x (+ (deref p.i.a) p.i.b p.i.c)))

(define (run [early : bool] [s : (S r)] [n : (& r i64)] [q : (& r i64)]) : i64
  (finish
    (if early
      (return
        (match (Y1
          s.i
          (let
            [short : (Box i64) (box 25)]
            (write-parameter s n (& (deref short)))))
          [(Y1 h m)
            (+
              (+ (* 5 (+ (deref h.a) (* 2 h.b) (* 3 h.c))) m)
              (* 0 (clobber 9)))]
          [(Y2) 15]))
      1)
    s
    n
    q))

;; field plain enumop call owner retcall dead box param direct
(define (case-1) : i64
  (let
    [n : i64 1]
    [q : i64 9]
    [other : i64 (run false (make-owner (& n) (& q)) (& n) (& q))]
    [result : i64 (run true (make-owner (& n) (& q)) (& n) (& q))]
    (if (= other 7)
      result
      119)))

(defenum E
  (:lifetimes r)
  (A (In r))
  (B i64 i64 i64))

(defstruct S2
  (:lifetimes r)
  (i (E r))
  (k (Box i64)))

(define (make-owner-2 [n : (& r i64)] [_q : (& r i64)]) : (S2 r)
  (S2 (A (In n 2 3)) (box 4)))

(define (weigh-first [h : (In r)] [m : i64]) : i64
  (+ (* 5 (+ (deref h.a) (* 2 h.b) (* 3 h.c))) m))

(define (finish-2 [x : i64] [p : (S2 r)] [_n : (& r i64)] [_q : (& r i64)]) : i64
  (+
    x
    (match p.i
      [(A w0) (+ (deref w0.a) w0.b w0.c)]
      [(B b0 _ _) (+ 3 (% b0 7))])))

(define (run-2 [early : bool] [s : (S2 r)] [n : (& r i64)] [q : (& r i64)]) : i64
  (match s.i
    [(A v0)
      (finish-2
        (if early
          (return
            (weigh-first
              v0
              (let
                [k0 : i64 8]
                ((lambda ([o : (S2 r)]) : i64
                    (+
                      (- k0 k0)
                      (let
                        [_r (replace! o.i (B 4096 4096 4096))]
                        (match o.i
                          [(A w0) (+ (deref w0.a) w0.b w0.c)]
                          [(B b0 _ _) (+ 3 (% b0 7))]))))
                  s))))
          1)
        s
        n
        q)]
    [(B _ _ _) 13]))

;; payload plain arg calllam replace retcall enumref box param direct
(define (case-2) : i64
  (let
    [n : i64 1]
    [q : i64 9]
    [other : i64 (run-2 false (make-owner-2 (& n) (& q)) (& n) (& q))]
    [result : i64 (run-2 true (make-owner-2 (& n) (& q)) (& n) (& q))]
    (if (= other 7)
      result
      119)))

(define (weigh [h0 : (In r)]) : i64
  (+ (deref h0.a) (* 2 h0.b) (* 3 h0.c)))

(define (write-owner [p : (S r)] [_n : (& r i64)] [q : (& r i64)]) : i64
  (begin
    (set! p.i.a q)
    (set! p.i.b 5)
    (+ (deref p.i.a) p.i.b p.i.c)))

(define (run-3 [early : bool] [_s0 : (S r)] [n : (& r i64)] [_q : (& r i64)]) : i64
  (let
    [s (S (In n 2 3) (box 4))]
    [h s.i]
    (begin
      (when
        early
        (return
          (let
            [k0 : i64 8]
            [f2
              (lambda ([h : (In r)] [o : (S r)]) : i64
                (+
                  (- k0 k0)
                  (let
                    [short : (Box i64) (box 25)]
                    [o3 : (S short) o]
                    [m : i64 (write-owner o3 n (& (deref short)))]
                    (+ (+ (* 5 (weigh h)) m) (* 0 (clobber 9))))))]
            (f2 h s))))
      4)))

;; field plain let tailclo callee earlyret dead box fresh byval
(define (case-3) : i64
  (let
    [n : i64 1]
    [q : i64 9]
    [other : i64 (run-3 false (make-owner (& n) (& q)) (& n) (& q))]
    [result : i64 (run-3 true (make-owner (& n) (& q)) (& n) (& q))]
    (if (= other 4)
      result
      119)))

(define (write-parameter-2 [o : (S r)] [n : (& r i64)] [q : (& r i64)]) : i64
  (write-owner o n q))

(define (run-4 [early : bool] [_s0 : (S r)] [n : (& r i64)] [_q : (& r i64)]) : i64
  (let
    [s (S (In n 2 3) (box 4))]
    [h s.i]
    [w (& h)]
    [rest
      (begin
        (if early
          (return
            (let
              [m : i64
                (let
                  [short : (Box i64) (box 25)]
                  (write-parameter-2 s n (& (deref short))))]
              (+
                (+
                  (*
                    5
                    (+ (deref (deref w).a) (* 2 (deref w).b) (* 3 (deref w).c)))
                  m)
                (* 0 (clobber 9)))))
          1)
        s)]
    (+ (deref rest.i.a) rest.i.b rest.i.c)))

;; field plain letref call callee retlet dead box fresh direct
(define (case-4) : i64
  (let
    [n : i64 1]
    [q : i64 9]
    [other : i64 (run-4 false (make-owner (& n) (& q)) (& n) (& q))]
    [result : i64 (run-4 true (make-owner (& n) (& q)) (& n) (& q))]
    (if (= other 6)
      result
      119)))

(defstruct S3
  (:lifetimes r)
  (v (Array (E r) 2))
  (k (Box i64)))

(define index : i64
  0)

(define (make-owner-3 [n : (& r i64)] [_q : (& r i64)]) : (S3 r)
  (begin
    (set! index 1)
    (S3 (array (A (In n 7 1)) (A (In n 2 3))) (box 4))))

(define (make-other [n : (& r i64)] [_q : (& r i64)]) : (S3 r)
  (S3 (array (A (In n 7 1)) (A (In n 7 1))) (box 4)))

(define (run-5 [_early : bool] [s : (S3 r)] [n : (& r i64)] [q : (& r i64)]) : i64
  (let
    [m : i64 0]
    [u : i64 0]
    [_q2
      (begin
        (for [h s.v]
          (begin
            (when
              (= m 0)
              (begin
                (set!
                  m
                  (let
                    [total : i64 0]
                    (while true
                      (begin
                        (set!
                          total
                          (let
                            [o0 (box s)]
                            (begin
                              (set!
                                (array-ref (deref o0).v index)
                                (B 4096 4096 4096))
                              (match (array-ref (deref o0).v index)
                                [(A w0) (+ (deref w0.a) w0.b w0.c)]
                                [(B b0 _ _) (+ 3 (% b0 7))]))))
                        (break)))
                    total))
                (set! s (make-other n q))))
            (set!
              u
              (match h
                [(A w0) (+ (deref w0.a) (* 2 w0.b) (* 3 w0.c))]
                [(B b0 _ _) 17]))))
        0)]
    (+ (* 5 u) m)))

;; elemvar plain forstate box owner while enumref box param direct
(define (case-5) : i64
  (let
    [n : i64 1]
    [q : i64 9]
    (run-5 true (make-owner-3 (& n) (& q)) (& n) (& q))))

(define (pass-owner [p : (S r)] [z0 : i64] [n : (& r i64)] [q : (& r i64)]) : (S
    r)
  (begin
    (when (> z0 0) (return p))
    (make-owner n q)))

(define (run-6 [early : bool] [s : (S r)] [n : (& r i64)] [q : (& r i64)]) : i64
  (match (deref (& s.i))
    [h
      (let
        [extra : i64 2]
        [last-step
          (lambda ([x : i64] [p : (S r)]) : i64
            (+ x extra (+ (deref p.i.a) p.i.b p.i.c)))]
        (last-step
          (if early
            (return
              (let
                [m : i64
                  (let
                    [short : (Box i64) (box 25)]
                    [o : (S short) (pass-owner s 1 n q)]
                    (begin
                      (set! o.i.a (& (deref short)))
                      (set! o.i.b 5)
                      (+ (deref o.i.a) o.i.b o.i.c)))]
                (+ (+ (* 5 (weigh h)) m) (* 0 (clobber 9)))))
            1)
          s))]))

;; derefd plain pattern returnearly owner retclo dead box param byval
(define (case-6) : i64
  (let
    [n : i64 1]
    [q : i64 9]
    [other : i64 (run-6 false (make-owner (& n) (& q)) (& n) (& q))]
    [result : i64 (run-6 true (make-owner (& n) (& q)) (& n) (& q))]
    (if (= other 9)
      result
      119)))

(defstruct S4
  (:lifetimes r)
  (v (Array (In r) 2))
  (k (Box i64)))

(define (make-owner-4 [n : (& r i64)] [_q : (& r i64)]) : (S4 r)
  (S4 (array (In n 7 1) (In n 2 3)) (box 4)))

(define (write-through [m0 : (&mut (In r))] [_n : (& r i64)] [q : (& r i64)]) : i64
  (begin
    (set! m0.a q)
    (set! m0.b 5)
    0))

(define (make-other-2 [n : (& r i64)] [_q : (& r i64)]) : (S4 r)
  (S4 (array (In n 7 1) (In n 7 1)) (box 4)))

(define (run-7 [early : bool] [s : (S4 r)] [n : (& r i64)] [q : (& r i64)]) : i64
  (let
    [m : i64 0]
    [u : i64 0]
    [_q2
      (any? [h s.v]
        (begin
          (when
            (= m 0)
            (begin
              (set!
                m
                (if early
                  (let
                    [short : (Box i64) (box 25)]
                    [o0 : (Tuple (S4 short) i64) (tuple s four)]
                    (begin
                      (write-through
                        (&mut (array-ref (tuple-ref o0 0).v 1))
                        n
                        (& (deref short)))
                      (+
                        (deref (array-ref (tuple-ref o0 0).v 1).a)
                        (array-ref (tuple-ref o0 0).v 1).b
                        (array-ref (tuple-ref o0 0).v 1).c)))
                  4))
              (set! s (make-other-2 n q))))
          (set! u (+ (deref h.a) (* 2 h.b) (* 3 h.c)))
          false))]
    (+ (+ (* 5 u) m) (* 0 (clobber 9)))))

;; elem plain anystate tuplector mutref branch dead box param direct
(define (case-7) : i64
  (let
    [n : i64 1]
    [q : i64 9]
    [other : i64 (run-7 false (make-owner-4 (& n) (& q)) (& n) (& q))]
    [result : i64 (run-7 true (make-owner-4 (& n) (& q)) (& n) (& q))]
    (if (= other 74)
      result
      119)))

(define failed : i64
  0)

(define (want [n : i64] [got : i64] [expected : i64]) : unit
  (when (and (= failed 0) (!= got expected)) (set! failed n)))

(define (main) : i64
  (want 1 (case-1) 103)
  (want 2 (case-2) 74)
  (want 3 (case-3) 103)
  (want 4 (case-4) 103)
  (want 5 (case-5) 74)
  (want 6 (case-6) 103)
  (want 7 (case-7) 103)
  (if (= failed 0)
    42
    failed))