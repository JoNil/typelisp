;; #12572: a Copy value keeps its value when its owner moves and is written.
;; Generated from combinations of how a copy is read and held, how its owner
;; moves, who writes, and the control flow between. `main` returns 42, or the
;; number of the first case that failed. The line above a case lists its
;; combination: read, held, place, move, writer, flow, payload, own, ctx, use.
(define four : i64
  4)

(defstruct In
  (a i64)
  (b i64)
  (c i64))

(defstruct S
  (i In)
  (k (Box i64)))

(define (make-owner) : S
  (S (In 1 2 3) (box 4)))

(define (weigh [h0 : In]) : i64
  (+ h0.a (* 2 h0.b) (* 3 h0.c)))

(define (write-owner [p : S]) : i64
  (begin
    (set! p.i.a 5)
    (+ p.i.a p.i.b p.i.c)))

(define (finish [x : i64] [p : S]) : i64
  (+ x (+ p.i.a p.i.b p.i.c)))

(define (run [early : bool] [_s0 : S]) : i64
  (let
    [s (S (In 1 2 3) (box 4))]
    [total : i64 0]
    (while true
      (begin
        (set!
          total
          (finish
            (if early
              (begin
                (set!
                  total
                  (let
                    [h s.i]
                    [w (& h)]
                    [m : i64
                      (let
                        [o s]
                        (write-owner o))]
                    (+ (* 5 (weigh (deref w))) m)))
                (break)
                1)
              1)
            s))
        (break)))
    total))

;; field plain letref let callee breakop i64 box fresh byval
(define (case-1) : i64
  (let
    [other : i64 (run false (make-owner))]
    [result : i64 (run true (make-owner))]
    (if (= other 7)
      result
      119)))

(defenum E
  (A In)
  (B i64 i64 i64))

(define (make-owner-2) : (Tuple E (Box i64))
  (tuple (A (In 1 2 3)) (box four)))

(define (weigh-2 [h0 : E]) : i64
  (match h0
    [(A w0) (+ w0.a (* 2 w0.b) (* 3 w0.c))]
    [(B b0 _ _) 17]))

(define (weigh-first [h : E] [m : i64]) : i64
  (+ (* 5 (weigh-2 h)) m))

(define (run-2 [early : bool] [_s0 : (Tuple E (Box i64))]) : i64
  (let
    [s (tuple (A (In 1 2 3)) (box four))]
    (weigh-first
      (tuple-ref s 0)
      (if early
        (let
          [o1 s]
          [o o1]
          (begin
            (set! (tuple-ref o 0) (B 5 5 5))
            (match (tuple-ref o 0)
              [(A w0) (+ w0.a w0.b w0.c)]
              [(B b0 _ _) (+ 3 (% b0 7))])))
        4))))

;; tuple plain arg let2 owner branch enum box fresh byval
(define (case-2) : i64
  (let
    [other : i64 (run-2 false (make-owner-2))]
    [result : i64 (run-2 true (make-owner-2))]
    (if (= other 74)
      result
      119)))

(defenum V
  (V1 In (Box i64))
  (V2 i64 i64 i64))

(define (make-owner-3) : V
  (V1 (In 1 2 3) (box 4)))

(define (sum-variant [p0 : (& V)]) : i64
  (match p0
    [(V1 w0 _) (+ w0.a w0.b w0.c)]
    [(V2 b0 _ _) (+ 3 (% b0 7))]))

(define (write-parameter [o : V]) : i64
  (let
    [j : i64 0]
    (while (< j 3)
      (begin
        (set! o (V2 5 5 5))
        (set! j (+ j 1))))
    (sum-variant (& o))))

(define (run-3 [_early : bool] [s : V]) : i64
  (match s
    [(V1 v0 _)
      (let
        [h v0]
        [m : i64 (write-parameter s)]
        (+ (* 5 (+ h.a (* 2 h.b) (* 3 h.c))) m))]
    [(V2 _ _ _) 13]))

;; variant plain let call loop straight i64 box param direct
(define (case-3) : i64
  (run-3 true (make-owner-3)))

(defstruct S2
  (v (Array In 2))
  (k (Box i64)))

(define index : i64
  0)

(define (make-owner-4) : S2
  (begin
    (set! index 1)
    (S2 (array (In 6 7 1) (In 1 2 3)) (box 4))))

(define (write-through [m0 : (&mut In)]) : i64
  (begin
    (set! m0.a 5)
    0))

(define (take-both [o : S2] [h : (& In)]) : i64
  (let
    [m : i64
      (begin
        (write-through (&mut (array-ref o.v index)))
        (+
          (array-ref o.v index).a
          (array-ref o.v index).b
          (array-ref o.v index).c))]
    (+ (* 5 (+ (deref h).a (* 2 (deref h).b) (* 3 (deref h).c))) m)))

(defenum O
  (O1 i64)
  (O2))

(define (run-4 [early : bool] [s : S2]) : i64
  (let
    [h (array-ref s.v index)]
    [w (& h)]
    (match (if early
      (O1 1)
      (O2))
      [(O1 _) (take-both s w)]
      [(O2) 4])))

;; elemvar plain letref tailrev mutref match i64 box param direct
(define (case-4) : i64
  (let
    [other : i64 (run-4 false (make-owner-4))]
    [result : i64 (run-4 true (make-owner-4))]
    (if (= other 4)
      result
      119)))

(define (weigh-view [h0 : (& In)]) : i64
  (+ h0.a (* 2 h0.b) (* 3 h0.c)))

(define (forward-binding [p : S]) : i64
  (let
    [p2 p]
    [r0 : i64 (write-owner p2)]
    r0))

(define (step) : unit
  (set! index (+ index 1)))

(define (run-5 [early : bool] [s : S]) : i64
  (finish
    (if early
      (return
        (let
          [h
            (let
              [y0 s.i]
              y0)]
          [w (& h)]
          [m : i64
            (let
              [o
                (begin
                  (step)
                  s)]
              (forward-binding o))]
          (+ (* 5 (weigh-view (& (deref w)))) m)))
      1)
    s))

;; letin plain letref letbegin forwardlet retcall_in i64 box param byref
(define (case-5) : i64
  (let
    [other : i64 (run-5 false (make-owner))]
    [result : i64 (run-5 true (make-owner))]
    (if (= other 7)
      result
      119)))

(define (take-both-2 [h : In] [o : S]) : i64
  (let
    [m : i64
      (begin
        (set! o.i.a 5)
        (+ o.i.a o.i.b o.i.c))]
    (+ (* 5 (+ h.a (* 2 h.b) (* 3 h.c))) m)))

(define (run-6 [early : bool] [start : i64] [s : S]) : i64
  (if (> start 3)
    (+ start 40)
    (let
      [h s.i]
      (run-6
        early
        (if early
          (return
            (let
              [f2 : (-> In S i64) take-both-2]
              (f2 h s)))
          (+ start 4))
        s))))

;; begin plain let tailfn owner retself i64 box param direct
(define (case-6) : i64
  (let
    [other : i64 (run-6 false 1 (make-owner))]
    [result : i64 (run-6 true 1 (make-owner))]
    (if (= other 45)
      result
      119)))

(defstruct S3
  (v (Array In 2))
  (k i64))

(define (make-owner-5) : S3
  (S3 (array (In 6 7 1) (In 1 2 3)) 4))

(define (make-other) : S3
  (S3 (array (In 6 7 1) (In 6 7 1)) 4))

(define (finish-2 [x : i64] [p : S3]) : i64
  (+ x (+ (array-ref p.v 1).a (array-ref p.v 1).b (array-ref p.v 1).c)))

(define (run-7 [early : bool] [_s0 : S3] [ff : (-> i64 S3 i64)]) : i64
  (let
    [s (S3 (array (In 6 7 1) (In 1 2 3)) 4)]
    (ff
      (if early
        (return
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
                          (match s
                            [o
                              (begin
                                (set! o (S3 (array (In 6 7 1) (In 5 5 3)) 4))
                                (+
                                  (array-ref o.v 1).a
                                  (array-ref o.v 1).b
                                  (array-ref o.v 1).c))]))
                        (set! s (make-other))))
                    (set! u (weigh h))))
                0)]
            (+ (* 5 u) m)))
        1)
      s)))

;; elem plain forstate bind reset retfn i64 copy fresh byval
(define (case-7) : i64
  (let
    [other : i64 (run-7 false (make-owner-5) finish-2)]
    [result : i64 (run-7 true (make-owner-5) finish-2)]
    (if (= other 7)
      result
      119)))

(define (read-then-move [_early : bool] [s : S]) : In
  (let
    [h s.i]
    (set! index (write-owner s))
    h))

(define (run-8 [early : bool] [s : S]) : i64
  (begin
    (when early (set! s (make-owner)))
    (let
      [extra : i64 2]
      ((lambda ([x : i64] [p : S]) : i64
          (+ x extra (+ p.i.a p.i.b p.i.c)))
        (if early
          (return
            (let
              [h (read-then-move early s)]
              (+ (* 5 (+ h.a (* 2 h.b) (* 3 h.c))) index)))
          1)
        s))))

;; field plain retval inplace callee retlam i64 box reinit direct
(define (case-8) : i64
  (let
    [other : i64 (run-8 false (make-owner))]
    [result : i64 (run-8 true (make-owner))]
    (if (= other 9)
      result
      119)))

(define (make-owner-6) : S2
  (S2 (array (In 6 7 1) (In 1 2 3)) (box 4)))

(define (make-other-2) : S2
  (S2 (array (In 6 7 1) (In 6 7 1)) (box 4)))

(defenum Q
  (Q1 S2)
  (Q2))

(define (run-9 [early : bool] [s0 : S2]) : i64
  (match (Q1 s0)
    [(Q1 s)
      (let
        [rest
          (array
            (if early
              (return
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
                                  [o
                                    (if early
                                      s
                                      (make-owner-6))]
                                  (begin
                                    (write-through (&mut (array-ref o.v 1)))
                                    (+
                                      (array-ref o.v 1).a
                                      (array-ref o.v 1).b
                                      (array-ref o.v 1).c))))
                              (set! s (make-other-2))))
                          (set! u (+ h.a (* 2 h.b) (* 3 h.c)))))
                      0)]
                  (+ (* 5 u) m)))
              (make-owner-6))
            s)]
        (+
          (array-ref (array-ref rest 1).v 1).a
          (array-ref (array-ref rest 1).v 1).b
          (array-ref (array-ref rest 1).v 1).c))]
    [(Q2) 12]))

;; elem plain forstate letif mutref retarray i64 box pattern direct
(define (case-9) : i64
  (let
    [other : i64 (run-9 false (make-owner-6))]
    [result : i64 (run-9 true (make-owner-6))]
    (if (= other 6)
      result
      119)))

(defstruct In2
  (:lifetimes r)
  (a (& r i64))
  (b i64)
  (c i64))

(defstruct S4
  (:lifetimes r)
  (v (Array (In2 r) 2))
  (k (Box i64)))

(define (make-owner-7 [n : (& r i64)] [_q : (& r i64)]) : (S4 r)
  (S4 (array (In2 n 7 1) (In2 n 2 3)) (box 4)))

(define (write-owner-2 [p : (S4 r)] [_n : (& r i64)] [q : (& r i64)]) : i64
  (begin
    (set! (array-ref p.v 1).a q)
    (set! (array-ref p.v 1).b 5)
    (+ (deref (array-ref p.v 1).a) (array-ref p.v 1).b (array-ref p.v 1).c)))

(define (make-other-3 [n : (& r i64)] [_q : (& r i64)]) : (S4 r)
  (S4 (array (In2 n 7 1) (In2 n 7 1)) (box 4)))

(define (run-10 [early : bool] [s : (S4 r)] [n : (& r i64)] [q : (& r i64)]) : i64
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
                (match (if early
                  (O1 1)
                  (O2))
                  [(O1 _)
                    (let
                      [o0 (array s (make-owner-7 n q))]
                      (write-owner-2 (array-ref o0 0) n q))]
                  [(O2) 4]))
              (set! s (make-other-3 n q))))
          (set! u (+ (deref h.a) (* 2 h.b) (* 3 h.c)))
          false))]
    (+ (* 5 u) m)))

;; elem plain anystate array callee match ref box param direct
(define (case-10) : i64
  (let
    [n : i64 1]
    [q : i64 9]
    [other : i64 (run-10 false (make-owner-7 (& n) (& q)) (& n) (& q))]
    [result : i64 (run-10 true (make-owner-7 (& n) (& q)) (& n) (& q))]
    (if (= other 74)
      result
      119)))

(defstruct S5
  (i In)
  (k i64))

(define (make-owner-8) : S5
  (S5 (In 1 2 3) 4))

(define (write-temporary [o : (&mut S5)]) : i64
  (begin
    (set! o.i.a 5)
    (+ o.i.a o.i.b o.i.c)))

(define (run-11 [_early : bool] [_s0 : S5]) : i64
  (let
    [s (S5 (In 1 2 3) 4)]
    [m : i64
      (write-temporary
        (&mut
          (begin
            (step)
            s)))]
    [h s.i]
    (+ (* 5 (+ h.a (* 2 h.b) (* 3 h.c))) m)))

;; field plain after tmpmut2 owner straight i64 copy fresh direct
(define (case-11) : i64
  (run-11 true (make-owner-8)))

(define (weigh-first-view [w1 : (& In)] [m : i64]) : i64
  (+ (* 5 (+ (deref w1).a (* 2 (deref w1).b) (* 3 (deref w1).c))) m))

(define (forward-owner [p : S]) : i64
  (write-owner p))

(define (run-12 [early : bool] [s : S]) : i64
  (weigh-first-view
    (&
      (let
        [y0 (& s.i)]
        (deref y0)))
    (match (if early
      (O1 1)
      (O2))
      [(O1 _)
        (match s
          [o (forward-owner o)])]
      [(O2) 4])))

;; viaref plain argref bind forward match i64 box param direct
(define (case-12) : i64
  (let
    [other : i64 (run-12 false (make-owner))]
    [result : i64 (run-12 true (make-owner))]
    (if (= other 74)
      result
      119)))

(define (weigh-view-2 [h0 : (& S5)]) : i64
  (+ h0.i.a (* 2 h0.i.b) (* 3 h0.i.c)))

(define (make-other-4) : S5
  (S5 (In 6 7 1) 4))

(define (run-13 [_early : bool] [s0 : S5]) : i64
  (let
    [last : i64 0]
    (for [s (array s0)]
      (set!
        last
        (let
          [h (box (S5 (In 6 7 1) 4))]
          [k : i64 0]
          [m : i64 0]
          (while (< k 2)
            (begin
              (when
                (= k 1)
                (begin
                  (set!
                    m
                    (let
                      [o (make-owner-8)]
                      [_r1 (replace! o s)]
                      (begin
                        (set! o (S5 (In 5 5 3) 4))
                        (+ o.i.a o.i.b o.i.c))))
                  (set! s (make-other-4))))
              (when (= k 0) (set! h (box s)))
              (set! k (+ k 1))))
          (+ (* 5 (weigh-view-2 (& (deref (deref (& h)))))) m))))
    last))

;; whole box letref replace reset looplate i64 copy loopvar byref
(define (case-13) : i64
  (run-13 true (make-owner-8)))

(define (make-owner-9) : (Array S 2)
  (array (S (In 1 2 3) (box 4)) (S (In 6 7 1) (box 4))))

(defstruct P
  (p In)
  (n i64))

(defstruct ZB
  (h P)
  (o (Array S 2)))

(define (finish-3 [x : i64] [p : (Array S 2)]) : i64
  (+ x (+ (array-ref p 0).i.a (array-ref p 0).i.b (array-ref p 0).i.c)))

(define (run-14
  [early : bool]
  [s : (Array S 2)]
  [ff : (-> i64 (Array S 2) i64)]) : i64
  (ff
    (if early
      (return
        (let
          [h1 (P (array-ref s 0).i 3)]
          [h h1]
          [z (ZB h s)]
          [m : i64
            (let
              [j : i64 0]
              (while (< j 3)
                (begin
                  (set! (array-ref z.o 0).i.a 5)
                  (set! j (+ j 1))))
              (+
                (array-ref z.o 0).i.a
                (array-ref z.o 0).i.b
                (array-ref z.o 0).i.c))]
          (+ (* 5 (weigh-view (& z.h.p))) m)))
      1)
    s))

;; ownerelem struct rebind bothctor loop retfn_in i64 box param byref
(define (case-14) : i64
  (let
    [other : i64 (run-14 false (make-owner-9) finish-3)]
    [result : i64 (run-14 true (make-owner-9) finish-3)]
    (if (= other 7)
      result
      119)))

(define (run-15 [early : bool] [s0 : S]) : i64
  (let
    [s s0]
    [h s.i]
    (+
      1
      (finish
        (if early
          (return
            (weigh-first-view
              (& h)
              (let
                [k0 : i64 8]
                [f1
                  (lambda ([o : S]) : i64
                    (+
                      (- k0 k0)
                      (begin
                        (set! o.i.a 5)
                        (+ o.i.a o.i.b o.i.c))))]
                (f1 s))))
          1)
        s))))

;; field plain view callclo owner retmid i64 box local direct
(define (case-15) : i64
  (let
    [other : i64 (run-15 false (make-owner))]
    [result : i64 (run-15 true (make-owner))]
    (if (= other 8)
      result
      119)))

(defstruct S6
  (i E)
  (k (Box i64)))

(defstruct N
  (s S6)
  (n i64))

(define (make-owner-10) : N
  (N (S6 (A (In 1 2 3)) (box 4)) 3))

(define (write-owner-3 [p : N]) : i64
  (begin
    (set! p.s.i (B 5 5 5))
    (match p.s.i
      [(A w0) (+ w0.a w0.b w0.c)]
      [(B b0 _ _) (+ 3 (% b0 7))])))

(define (take-swapped [t0 : i64] [h : E] [o : N] [o2 : N]) : i64
  (if (= t0 0)
    (let
      [m : i64 (write-owner-3 o)]
      (+ (* 5 (weigh-2 h)) m))
    (take-swapped (- t0 1) h o2 o)))

(define (make-other-5) : N
  (N (S6 (A (In 6 7 1)) (box 4)) 3))

(define (run-16 [early : bool] [start : i64] [s : N]) : i64
  (if (> start 3)
    (+ start 40)
    (run-16
      early
      (if early
        (return
          (let
            [h s.s.i]
            (take-swapped 2 h s (make-other-5))))
        (+ start 4))
      s)))

;; nested plain let tailswap callee retself_in enum box param byval
(define (case-16) : i64
  (let
    [other : i64 (run-16 false 1 (make-owner-10))]
    [result : i64 (run-16 true 1 (make-owner-10))]
    (if (= other 45)
      result
      119)))

(define (write-parameter-2 [o : S]) : i64
  (write-owner o))

(define (run-17 [_early : bool] [_s0 : S]) : i64
  (let
    [s (S (In 1 2 3) (box 4))]
    [k : i64 0]
    [total : i64 0]
    (while (< k 2)
      (begin
        (set!
          total
          (let
            [f1 : (-> S i64) write-parameter-2]
            (f1 s)))
        (set! s (make-owner))
        (set!
          total
          (let
            [z
              (tuple
                (match s.i
                  [y0 y0])
                (let
                  [f1 : (-> S i64) write-parameter-2]
                  (f1 s)))]
            (+ (* 5 (weigh (tuple-ref z 0))) (tuple-ref z 1))))
        (set! s (make-owner))
        (set! k (+ k 1))))
    total))

;; matchin plain tupleop callfn callee loopearly i64 box fresh byval
(define (case-17) : i64
  (run-17 true (make-owner)))

(defenum X
  (X1 In)
  (X2 i64))

(define (weigh-first-view-2 [w1 : (& X)] [m : i64]) : i64
  (+
    (*
      5
      (match (deref w1)
        [(X1 x0) (+ x0.a (* 2 x0.b) (* 3 x0.c))]
        [(X2 _) 16]))
    m))

(defstruct R
  (x i64)
  (s S))

(define (run-18 [early : bool] [_s0 : S]) : i64
  (let
    [s (S (In 1 2 3) (box 4))]
    [rest
      (R
        (if early
          (return
            (weigh-first-view-2
              (&
                (begin
                  (step)
                  (X1 s.i)))
              (let
                [sum : i64 0]
                [_q1 : bool
                  (any? [o (array s)]
                    (begin
                      (set!
                        sum
                        (+
                          sum
                          (begin
                            (set! o.i.a 5)
                            (+ o.i.a o.i.b o.i.c))))
                      false))]
                sum)))
          1)
        s)]
    (+ rest.x (+ rest.s.i.a rest.s.i.b rest.s.i.c))))

;; field enum argtmp any owner retctor i64 box fresh direct
(define (case-18) : i64
  (let
    [other : i64 (run-18 false (make-owner))]
    [result : i64 (run-18 true (make-owner))]
    (if (= other 7)
      result
      119)))

(define (write-parameter-3 [o : S]) : i64
  (begin
    (set! o.i.a 5)
    (+ o.i.a o.i.b o.i.c)))

(define (run-19 [early : bool] [_s0 : S]) : i64
  (let
    [s (S (In 1 2 3) (box 4))]
    [k : i64 0]
    [total : i64 0]
    (while (< k 2)
      (begin
        (set!
          total
          (+
            total
            (let
              [h
                (tuple
                  four
                  (if early
                    s.i
                    (In 6 7 1)))]
              [m : i64 (write-parameter-3 s)]
              (+
                (*
                  5
                  (+
                    (tuple-ref h 1).a
                    (* 2 (tuple-ref h 1).b)
                    (* 3 (tuple-ref h 1).c)))
                m))))
        (set! s (make-owner))
        (set! k (+ k 1))))
    (/ total 2)))

;; if tuple let call owner loop i64 box fresh direct
(define (case-19) : i64
  (run-19 true (make-owner)))

(defenum V3
  (V12 In i64)
  (V22 i64 i64 i64))

(define (make-owner-11) : V3
  (V12 (In 1 2 3) 4))

(define (sum-variant-2 [p0 : (& V3)]) : i64
  (match p0
    [(V12 w0 _) (+ w0.a w0.b w0.c)]
    [(V22 b0 _ _) (+ 3 (% b0 7))]))

(define (pass-owner [p : V3] [_z0 : i64]) : V3
  p)

(define (run-20 [early : bool] [s : V3]) : i64
  (let
    [extra : i64 2]
    [last-step
      (lambda ([x : i64] [p : V3]) : i64
        (+ x extra (sum-variant-2 (& p))))]
    (last-step
      (if early
        (return
          (match s
            [(V12 v0 _)
              (let
                [h (array v0 v0)]
                [w (& h)]
                [m : i64
                  (let
                    [o (pass-owner s 1)]
                    (begin
                      (set! o (V22 5 5 5))
                      (sum-variant-2 (& o))))]
                (+ (* 5 (weigh-view (& (array-ref (deref w) 1)))) m))]
            [(V22 _ _ _) 13]))
        1)
      s)))

;; variant array letref return reset retclo_in i64 copy param byref
(define (case-20) : i64
  (let
    [other : i64 (run-20 false (make-owner-11))]
    [result : i64 (run-20 true (make-owner-11))]
    (if (= other 9)
      result
      119)))

(define (make-owner-12) : S3
  (begin
    (set! index 1)
    (S3 (array (In 6 7 1) (In 1 2 3)) 4)))

(define (sum-view [p : (& S3)]) : i64
  (+ (array-ref p.v index).a (array-ref p.v index).b (array-ref p.v index).c))

(define (run-21 [early : bool] [_s0 : S3]) : i64
  (let
    [s (S3 (array (In 6 7 1) (In 1 2 3)) 4)]
    (sum-view
      (&
        (begin
          (if early
            (return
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
                                [sum : i64 0]
                                (for [o (array s)]
                                  (set!
                                    sum
                                    (+
                                      sum
                                      (let
                                        [j : i64 0]
                                        (while (< j 3)
                                          (begin
                                            (set! (array-ref o.v index).a 5)
                                            (set! j (+ j 1))))
                                        (+
                                          (array-ref o.v index).a
                                          (array-ref o.v index).b
                                          (array-ref o.v index).c)))))
                                sum))
                            (set! s (make-other))))
                        (set! u (+ h.a (* 2 h.b) (* 3 h.c)))))
                    0)]
                (+ (* 5 u) m)))
            1)
          s)))))

;; elemvar plain forstate for loop rettmp i64 copy fresh direct
(define (case-21) : i64
  (let
    [other : i64 (run-21 false (make-owner-12))]
    [result : i64 (run-21 true (make-owner-12))]
    (if (= other 6)
      result
      119)))

(define (take-both-3 [h : In] [o : S]) : i64
  (let
    [m : i64 (write-owner o)]
    (+ (* 5 (weigh h)) m)))

(define (run-22 [early : bool] [_s0 : S]) : i64
  (let
    [s (S (In 1 2 3) (box 4))]
    [rest
      (R
        (if early
          (return
            (let
              [h s.i]
              (take-both-3 h s)))
          1)
        s)]
    (+ rest.x (+ rest.s.i.a rest.s.i.b rest.s.i.c))))

;; field plain let tail callee retctor_in i64 box fresh byval
(define (case-22) : i64
  (let
    [other : i64 (run-22 false (make-owner))]
    [result : i64 (run-22 true (make-owner))]
    (if (= other 7)
      result
      119)))

(define (take-again [t0 : i64] [h : In] [o : S]) : i64
  (if (= t0 0)
    (let
      [m : i64 (write-owner o)]
      (+ (* 5 (+ h.a (* 2 h.b) (* 3 h.c))) m))
    (let
      [h3 o.i]
      (take-again (- t0 1) h3 o))))

(define (run-23 [early : bool] [s : S]) : i64
  (let
    [h s.i]
    (begin
      (when early (return (take-again 2 h s)))
      (finish 1 s))))

;; field plain let tailself callee retfall i64 box param direct
(define (case-23) : i64
  (let
    [other : i64 (run-23 false (make-owner))]
    [result : i64 (run-23 true (make-owner))]
    (if (= other 7)
      result
      119)))

(defstruct Z
  (h In)
  (m i64))

(define (run-24 [early : bool] [s : S]) : i64
  (let
    [extra : i64 2]
    ((lambda ([x : i64] [p : S]) : i64
        (+ x extra (+ p.i.a p.i.b p.i.c)))
      (if early
        (return
          (let
            [z
              (Z
                s.i
                (let
                  [o
                    (begin
                      (step)
                      s)]
                  (write-owner o)))]
            (+ (* 5 (+ z.h.a (* 2 z.h.b) (* 3 z.h.c))) z.m)))
        1)
      s)))

;; begin plain ctor letbegin callee retlam i64 box param direct
(define (case-24) : i64
  (let
    [other : i64 (run-24 false (make-owner))]
    [result : i64 (run-24 true (make-owner))]
    (if (= other 9)
      result
      119)))

(define (run-25 [early : bool] [start : i64] [_s0 : S5]) : i64
  (let
    [s (S5 (In 1 2 3) 4)]
    (if (> start 3)
      (+ start 40)
      (let
        [h
          (let
            [y1 s.i]
            (lambda () : i64
              (+ y1.a (* 2 y1.b) (* 3 y1.c))))]
        (run-25
          early
          (if early
            (return
              (let
                [m : i64
                  (match s
                    [(S5 i1 k1)
                      (begin
                        (set! i1.a 5)
                        (+ i1.a i1.b i1.c))])]
                (+ (* 5 (h)) m)))
            (+ start 4))
          s)))))

;; field closure let destructw owner retself i64 copy fresh direct
(define (case-25) : i64
  (let
    [other : i64 (run-25 false 1 (make-owner-8))]
    [result : i64 (run-25 true 1 (make-owner-8))]
    (if (= other 45)
      result
      119)))

(define (write-owner-4 [p : S2]) : i64
  (begin
    (set! (array-ref p.v index).a 5)
    (+ (array-ref p.v index).a (array-ref p.v index).b (array-ref p.v index).c)))

(defstruct G
  (g S2)
  (n i64))

(define (run-26 [early : bool] [s : S2]) : i64
  (let
    [extra : i64 2]
    ((lambda ([x : i64] [p : S2]) : i64
        (+
          x
          extra
          (+
            (array-ref p.v index).a
            (array-ref p.v index).b
            (array-ref p.v index).c)))
      (if early
        (return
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
                            [o0 (G s 3)]
                            (write-owner-4 o0.g)))
                        (set! s (make-other-2))))
                    (set! u (weigh h))))
                0)]
            (+ (* 5 u) m)))
        1)
      s)))

;; elemvar plain forstate struct callee retlam i64 box param byval
(define (case-26) : i64
  (let
    [other : i64 (run-26 false (make-owner-4))]
    [result : i64 (run-26 true (make-owner-4))]
    (if (= other 9)
      result
      119)))

(define (write-parameter-4 [o : S2]) : i64
  (let
    [j : i64 0]
    (while (< j 3)
      (begin
        (set! (array-ref o.v 1).a 5)
        (set! j (+ j 1))))
    (+ (array-ref o.v 1).a (array-ref o.v 1).b (array-ref o.v 1).c)))

(define (run-27 [early : bool] [_s0 : S2]) : i64
  (let
    [s (S2 (array (In 6 7 1) (In 1 2 3)) (box 4))]
    [rest
      (array
        (if early
          (return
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
                              [f1
                                (lambda () : i64
                                  (write-parameter-4 s))]
                              (f1)))
                          (set! s (make-other-2))))
                      (set! u (+ h.a (* 2 h.b) (* 3 h.c)))))
                  0)]
              (+ (* 5 u) m)))
          (make-owner-6))
        s)]
    (+
      (array-ref (array-ref rest 1).v 1).a
      (array-ref (array-ref rest 1).v 1).b
      (array-ref (array-ref rest 1).v 1).c)))

;; elem plain forstate capturecall loop retarray i64 box fresh direct
(define (case-27) : i64
  (let
    [other : i64 (run-27 false (make-owner-6))]
    [result : i64 (run-27 true (make-owner-6))]
    (if (= other 6)
      result
      119)))

(define (weigh-first-view-3 [w1 : (& In)] [m : i64]) : i64
  (+ (* 5 (weigh-view (& (deref w1)))) m))

(define (write-temporary-2 [o : (&mut S)]) : i64
  (begin
    (set! o.i.a 5)
    (+ o.i.a o.i.b o.i.c)))

(define (run-28 [_early : bool] [_s0 : S]) : i64
  (let
    [s (S (In 1 2 3) (box 4))]
    (weigh-first-view-3
      (&
        (begin
          (step)
          s.i))
      (write-temporary-2
        (&mut
          (begin
            (step)
            s))))))

;; field plain argtmp tmpmut2 owner straight i64 box fresh byref
(define (case-28) : i64
  (run-28 true (make-owner)))

(define failed : i64
  0)

(define (want [n : i64] [got : i64] [expected : i64]) : unit
  (when (and (= failed 0) (!= got expected)) (set! failed n)))

(define (main) : i64
  (want 1 (case-1) 80)
  (want 2 (case-2) 78)
  (want 3 (case-3) 78)
  (want 4 (case-4) 80)
  (want 5 (case-5) 80)
  (want 6 (case-6) 80)
  (want 7 (case-7) 83)
  (want 8 (case-8) 80)
  (want 9 (case-9) 80)
  (want 10 (case-10) 87)
  (want 11 (case-11) 80)
  (want 12 (case-12) 80)
  (want 13 (case-13) 83)
  (want 14 (case-14) 80)
  (want 15 (case-15) 80)
  (want 16 (case-16) 78)
  (want 17 (case-17) 80)
  (want 18 (case-18) 80)
  (want 19 (case-19) 80)
  (want 20 (case-20) 78)
  (want 21 (case-21) 80)
  (want 22 (case-22) 80)
  (want 23 (case-23) 80)
  (want 24 (case-24) 80)
  (want 25 (case-25) 80)
  (want 26 (case-26) 80)
  (want 27 (case-27) 80)
  (want 28 (case-28) 80)
  (if (= failed 0)
    42
    failed))