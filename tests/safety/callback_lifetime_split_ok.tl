(defstruct S
  (n (Box i64))
  (x i64))

(defenum V
  (A S)
  (B i64 i64))

(defstruct HS
  (v V))

(import stdlib.string)

(defstruct Named
  (name (& program str))
  (other (& program str)))

(define greeting : Named
  (Named "hello" "world"))

(define (static-producer [_ : i64]) : (& program str)
  greeting.name)

(define (static-pair-producer [_ : i64]) : (Tuple
    (& program str)
    (& program str))
  (tuple greeting.name greeting.other))

(define (use-pair-producer
  [f : (-> i64 (Tuple (& h str) (& g str)))]
  [_h : (& h HS)]
  [_g : (& g HS)]) : i64
  (let
    [p (f 0)]
    (+
      (string.string-length (tuple-ref p 0))
      (string.string-length (tuple-ref p 1)))))

(defstruct CovPair
  (:lifetimes x y)
  (a (& x V))
  (b (& y V)))

(defstruct ContraCmp
  (:lifetimes x y)
  (f (-> (& x V) (& y V) i64)))

(define (read-v [v : (& a V)]) : i64
  (match v
    [(A s) (deref s.n)]
    [(B a b) (+ a b)]))

;; 1. Callback genuinely returning (& y V) (both declaration orders)
(define (keep-y [_x : (& x HS)] [_y : (& y HS)] [v : (& y V)]) : (& y V)
  v)

(define (use-keep-y
  [f : (-> (& x HS) (& y HS) (& y V) (& y V))]
  [x : (& x HS)]
  [y : (& y HS)]) : (& y V)
  (f x y (& y.v)))

;; 2. Read-only multi-param shortening: (-> (& a V) (& a V) i64) -> (-> (& h V) (& g V) i64)
(define (sum-same [a : (& a V)] [b : (& a V)]) : i64
  (+ (read-v a) (read-v b)))

(define (use-sum-distinct
  [f : (-> (& h V) (& g V) i64)]
  [h : (& h V)]
  [g : (& g V)]) : i64
  (f h g))

;; 3. Single-param consumer and producer shortening
(define (use-consumer [f : (-> (& h V) i64)] [h : (& h V)]) : i64
  (f h))

(define (use-producer [f : (-> i64 (& g str))] [_g : (& g HS)]) : i64
  (string.string-length (f 0)))

(define (shorten-producer [f : (-> i64 (& h str))] [_h : (& h HS)]) : i64
  (let
    [g (HS (V.A (S (box 1) 1)))]
    (use-producer f (& g))))

;; 4. Nested elided callbacks
(define (id-elided [v : (& V)]) : (& V)
  v)

(define (sum-with-elided [proj : (-> (& V) (& V))] [a : (& a V)] [b : (& a V)]) : i64
  (+ (read-v (proj a)) (read-v (proj b))))

(define (use-nested-elided
  [f : (-> (-> (& V) (& V)) (& h V) (& g V) i64)]
  [h : (& h V)]
  [g : (& g V)]) : i64
  (f id-elided h g))

;; 5. Valid (in y V) view callback
(define (keep-view-y [_x : (& x HS)] [_y : (& y HS)] [v : (in y V)]) : (in y V)
  v)

(define (use-view-y
  [f : (-> (& x HS) (& y HS) (in y V) (in y V))]
  [x : (& x HS)]
  [y : (& y HS)]) : (in y V)
  (f x y y.v))

(define (main) : i64
  (let
    [r1 : i64
      (let
        [h (HS (V.A (S (box 3) 1)))]
        [g (HS (V.A (S (box 4) 1)))]
        [v (use-keep-y keep-y (& h) (& g))]
        (read-v v))]
    [r2 : i64
      (let
        [g (HS (V.A (S (box 5) 1)))]
        [h (HS (V.A (S (box 6) 1)))]
        [v (use-keep-y keep-y (& h) (& g))]
        (read-v v))]
    [r3 : i64
      (let
        [h (HS (V.A (S (box 2) 1)))]
        [g (HS (V.A (S (box 7) 1)))]
        (use-sum-distinct sum-same (& h.v) (& g.v)))]
    [r4 : i64
      (let
        [h (HS (V.A (S (box 8) 1)))]
        [g (HS (V.A (S (box 1) 1)))]
        [c
          (use-consumer
            (lambda ([v : (& g V)]) : i64
              (read-v v))
            (& h.v))]
        [p (shorten-producer static-producer (& h))]
        (+ c p))]
    [r5 : i64
      (let
        [h (HS (V.A (S (box 1) 1)))]
        [g (HS (V.A (S (box 2) 1)))]
        (use-nested-elided sum-with-elided (& h.v) (& g.v)))]
    [r6 : i64
      (let
        [h (HS (V.A (S (box 2) 1)))]
        [g (HS (V.A (S (box 5) 1)))]
        [v (use-view-y keep-view-y (& h) (& g))]
        (match v
          [(A s) (deref s.n)]
          [_ 0]))]
    [r7 : i64
      (let
        [h (HS (V.A (S (box 2) 1)))]
        [g (HS (V.A (S (box 3) 1)))]
        [pp (use-pair-producer static-pair-producer (& h) (& g))]
        [cp1 : (CovPair h h) (CovPair (& h.v) (& h.v))]
        [cp2 : (CovPair h g) cp1]
        [cc1 : (ContraCmp g g) (ContraCmp sum-same)]
        [cc2 : (ContraCmp h g) cc1]
        (+ pp (read-v cp2.b) (cc2.f (& h.v) (& g.v))))]
    (+ r1 r2 r3 r4 r5 r6 r7)))