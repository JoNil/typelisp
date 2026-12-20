;; Seeded deterministic backend regression corpus (~56 eligible user functions).
;; Covers arithmetic/bitwise/divrem, loops, branches, dense+sparse switches,
;; 5 bounded-frame recursive functions, checked indexing, structs/calls,
;; a (:cold) helper for .text.cold coordination (#12292), and CLI modes:
;;   run               -> deterministic checksum stdout, exit 0
;;   trap-bounds       -> checked index trap, exit 134
;;   trap-div0         -> divide-by-zero trap, exit 135
;;   trap-div-overflow -> i64::MIN / -1 trap, exit 135
(import stdlib.io)
(import stdlib.string)

(defenum DenseOp
  (D0)
  (D1)
  (D2)
  (D3)
  (D4)
  (D5)
  (D6)
  (D7))

(defstruct Vec2
  (x i64)
  (y i64))

(defstruct State4
  (a i64)
  (b i64)
  (c i64)
  (d i64))

;; Helper to mix state cleanly without overflowing into unpredictable ranges.
(define (mix64 [h : i64] [v : i64]) : i64
  (let
    [x : i64 (bit-xor h (+ v 2654435761))]
    [y : i64 (bit-xor x (shr x 17))]
    [z : i64 (* (bit-and y 281474976710655) 1099511628211)]
    (bit-and (bit-xor z (shr z 23)) 4503599627370495)))

;; ---- 1. Arithmetic, bitwise, and divrem (8 fns) ----
(define (arith-mix-a [x : i64] [y : i64] [k : i64]) : i64
  (let
    [acc : i64 (+ (* x 7) y)]
    [i : i64 0]
    (while (< i k)
      (set! acc (bit-and (+ (* acc 5) (+ x (* i 13))) 4503599627370495))
      (set! acc (bit-xor acc (shr acc 11)))
      (+= i 1))
    acc))

(define (arith-mix-b [a : i64] [b : i64] [c : i64]) : i64
  (let
    [p : i64 (- (* a 11) (* b 3))]
    [q : i64 (+ (* b 7) (* c 5))]
    [r : i64 (bit-xor p q)]
    [s : i64 (+ (* (bit-and r 65535) 17) (- a c))]
    (if (< s 0)
      (- 0 s)
      (+ s (bit-and p 1023)))))

(define (arith-affine [x : i64] [y : i64] [z : i64]) : i64
  (let
    [t0 : i64 (+ (* x 3) (* y 5))]
    [t1 : i64 (- (* y 7) (* z 2))]
    [t2 : i64 (+ (* z 9) (* x 4))]
    [t3 : i64 (bit-and (+ t0 (* t1 3)) 268435455)]
    (bit-xor (+ t3 t2) (shl (bit-and t0 255) 4))))

(define (bit-rotate-fold [v : i64] [n : i64]) : i64
  (let
    [x : i64 (bit-and v 1099511627775)]
    [i : i64 0]
    (while (< i n)
      (let
        [lo : i64 (bit-and x 31)]
        [hi : i64 (shr x 5)]
        (set! x (bit-and (bit-or (shl lo 35) hi) 1099511627775))
        (set! x (bit-xor x (+ (* i 97) 19))))
      (+= i 1))
    x))

(define (bit-mask-scatter [a : i64] [b : i64] [c : i64]) : i64
  (let
    [m0 : i64 (bit-and a 4095)]
    [m1 : i64 (bit-and (shr b 3) 4095)]
    [m2 : i64 (bit-and (shr c 6) 4095)]
    [m3 : i64 (bit-or m0 (shl m1 12))]
    [m4 : i64 (bit-xor m3 (shl m2 24))]
    (+ m4 (bit-and (+ a (+ b c)) 2047))))

(define (divrem-euclid [x : i64] [y : i64] [steps : i64]) : i64
  (let
    [acc : i64 0]
    [cur : i64 (+ (bit-and x 65535) 100)]
    [d0 : i64 (+ (bit-and y 63) 3)]
    [i : i64 0]
    (while (< i steps)
      (let
        [d : i64 (+ d0 (% i 11))]
        [q : i64 (/ cur d)]
        [r : i64 (% cur d)]
        (set! acc (+ acc (+ (* q 7) (* r 13))))
        (set! cur (+ (* r 31) (+ q (+ i 17)))))
      (+= i 1))
    acc))

(define (divrem-signed-step [x : i64] [y : i64]) : i64
  (let
    [num : i64 (- (bit-and x 131071) 65536)]
    [den : i64
      (if (= (bit-and y 1) 0)
        (+ (bit-and y 31) 3)
        (- 0 (+ (bit-and y 31) 3)))]
    [q : i64 (/ num den)]
    [r : i64 (% num den)]
    (+ (* q 19) (* r 23))))

(define (divrem-chain [seed : i64] [n : i64]) : i64
  (let
    [v : i64 (+ (bit-and seed 32767) 500)]
    [acc : i64 0]
    [i : i64 1]
    (while (<= i n)
      (let
        [d : i64 (+ (* i 2) 1)]
        [q : i64 (/ v d)]
        [r : i64 (% v d)]
        (set! acc (bit-xor (+ acc q) (* r 5)))
        (set! v (+ (* (+ r 3) 41) (+ q 7))))
      (+= i 1))
    acc))

;; ---- 2. Loops (8 fns; hot loops kept spill-free for asm-shape) ----
(define (loop-hot-sum [n : i64] [seed : i64]) : i64
  (let
    [i : i64 0]
    [acc : i64 seed]
    (while (< i n)
      (set! acc (+ acc (+ (* i 3) 1)))
      (+= i 1))
    acc))

(define (loop-xor-shift [n : i64] [seed : i64]) : i64
  (let
    [i : i64 0]
    [x : i64 (bit-or seed 1)]
    (while (< i n)
      (set! x (bit-xor x (shl (bit-and x 262143) 7)))
      (set! x (bit-xor x (shr x 5)))
      (set! x (bit-and (+ x (+ i 17)) 4503599627370495))
      (+= i 1))
    x))

(define (loop-nested-grid [rows : i64] [cols : i64] [seed : i64]) : i64
  (let
    [r : i64 0]
    [sum : i64 seed]
    (while (< r rows)
      (let
        [c : i64 0]
        (while (< c cols)
          (set! sum (bit-and (+ sum (* (+ r 1) (+ c 2))) 4503599627370495))
          (+= c 1)))
      (+= r 1))
    sum))

(define (loop-countdown-step [n : i64] [seed : i64]) : i64
  (let
    [i : i64 n]
    [acc : i64 seed]
    (while (> i 0)
      (if (= (bit-and i 1) 0)
        (set! acc (+ acc (* i 5)))
        (set! acc (bit-xor acc (* i 7))))
      (-= i 1))
    acc))

(define (loop-collatz-bounded [start : i64] [limit : i64]) : i64
  (let
    [v : i64 (+ (bit-and start 4095) 5)]
    [steps : i64 0]
    [acc : i64 0]
    (while (and (< steps limit) (> v 1))
      (set! acc (+ acc (bit-and v 255)))
      (if (= (bit-and v 1) 0)
        (set! v (shr v 1))
        (set! v (+ (* v 3) 1)))
      (+= steps 1))
    (+ (* steps 131) acc)))

(define (loop-gcd-iter [a0 : i64] [b0 : i64]) : i64
  (let
    [a : i64 (+ (bit-and a0 65535) 17)]
    [b : i64 (+ (bit-and b0 65535) 29)]
    (while (!= b 0)
      (let
        [r : i64 (% a b)]
        (set! a b)
        (set! b r)))
    a))

(define (loop-strided-accum [n : i64] [stride : i64] [seed : i64]) : i64
  (let
    [s : i64
      (if (<= stride 0)
        1
        stride)]
    [i : i64 0]
    [acc : i64 seed]
    (while (< i n)
      (set! acc (+ (* acc 3) (+ i 11)))
      (set! acc (bit-and acc 4503599627370495))
      (+= i s))
    acc))

(define (loop-dual-accum [n : i64] [a0 : i64] [b0 : i64]) : i64
  (let
    [i : i64 0]
    [a : i64 a0]
    [b : i64 b0]
    (while (< i n)
      (let
        [na : i64 (bit-and (+ (* a 3) b) 4503599627370495)]
        [nb : i64 (bit-and (bit-xor (+ b i) (shr a 4)) 4503599627370495)]
        (set! a na)
        (set! b nb))
      (+= i 1))
    (bit-xor a (* b 3))))

;; ---- 3. Branches and control flow (8 fns) ----
(define (branch-clamp-tier [x : i64] [lo : i64] [hi : i64]) : i64
  (cond
    [(< x lo) (+ (* lo 3) 1)]
    [(> x hi) (+ (* hi 5) 2)]
    [(= x lo) (+ (* x 7) 3)]
    [(= x hi) (+ (* x 11) 4)]
    [else (+ (* x 13) (- hi lo))]))

(define (branch-diamond-a [x : i64] [y : i64] [z : i64]) : i64
  (let
    [u : i64
      (if (< x y)
        (+ (* x 5) y)
        (- (* y 7) x))]
    [v : i64
      (if (< y z)
        (+ (* z 3) u)
        (bit-xor u (+ z 19)))]
    (+ (* u 2) v)))

(define (branch-diamond-b [a : i64] [b : i64] [c : i64] [d : i64]) : i64
  (let
    [p : i64
      (if (= (bit-and a 1) 0)
        (if (< b c)
          (+ a (* b 3))
          (- c (* a 2)))
        (if (> c d)
          (+ b (* d 5))
          (bit-xor c d)))]
    [q : i64
      (if (< p 0)
        (+ (- 0 p) 17)
        (+ p 29))]
    (+ (* p 3) q)))

(define (branch-abs-diff [a : i64] [b : i64]) : i64
  (let
    [d : i64 (- a b)]
    (if (< d 0)
      (+ (- 0 d) (bit-and a 31))
      (+ d (bit-and b 31)))))

(define (branch-median3 [a : i64] [b : i64] [c : i64]) : i64
  (cond
    [(and (<= a b) (<= b c)) b]
    [(and (<= c b) (<= b a)) b]
    [(and (<= b a) (<= a c)) a]
    [(and (<= c a) (<= a b)) a]
    [else c]))

(define (branch-sign-select [x : i64] [y : i64]) : i64
  (let
    [sx : i64 (cond [(< x 0) -1] [(> x 0) 1] [else 0])]
    [sy : i64 (cond [(< y 0) -3] [(> y 0) 3] [else 0])]
    (+ (* sx 17) (+ (* sy 23) (bit-and (+ x y) 255)))))

(define (branch-short-circuit [a : i64] [b : i64] [c : i64]) : i64
  (let
    [acc : i64 0]
    (when (and (> a 0) (< b 1000) (!= c 7)) (+= acc (+ a b)))
    (when (or (= (bit-and a 3) 1) (= (bit-and b 3) 2)) (+= acc (* c 5)))
    (when (and (!= a b) (or (< b c) (> a c))) (+= acc (+ (* a 2) c)))
    acc))

(define (branch-parity-route [x : i64] [y : i64]) : i64
  (let
    [m : i64 (bit-and x 3)]
    (cond
      [(= m 0) (branch-diamond-a x y (+ x y))]
      [(= m 1) (branch-clamp-tier x 10 500)]
      [(= m 2) (branch-median3 x y (bit-xor x y))]
      [else (branch-abs-diff (* x 3) (* y 2))])))

;; ---- 4. Dense and sparse switches (6 fns) ----
(define (tag-from-i64 [k : i64]) : DenseOp
  (match (bit-and k 7)
    [0 (D0)]
    [1 (D1)]
    [2 (D2)]
    [3 (D3)]
    [4 (D4)]
    [5 (D5)]
    [6 (D6)]
    [_ (D7)]))

(define (switch-dense-8 [op : DenseOp] [x : i64] [y : i64]) : i64
  (match op
    [(D0) (+ (* x 3) y)]
    [(D1) (- (* x 5) y)]
    [(D2) (bit-xor (+ x 17) (* y 2))]
    [(D3) (+ (* y 7) (shr x 2))]
    [(D4) (+ (bit-and x 1023) (* y 11))]
    [(D5) (- (* (+ x y) 3) 13)]
    [(D6) (bit-xor (* x 9) (+ y 31))]
    [(D7) (+ (* x 2) (+ (* y 13) 5))]))

(define (switch-dense-loop [n : i64] [seed : i64]) : i64
  (let
    [i : i64 0]
    [acc : i64 seed]
    (while (< i n)
      (let
        [op : DenseOp (tag-from-i64 (+ i acc))]
        (set! acc (bit-and (switch-dense-8 op acc (+ i 3)) 4503599627370495)))
      (+= i 1))
    acc))

(define (switch-dense-nested [a : i64] [b : i64]) : i64
  (match (bit-and a 7)
    [0 (+ b 11)]
    [1
      (match (bit-and b 3)
        [0 (+ a 101)]
        [1 (+ a 202)]
        [2 (+ a 303)]
        [_ (+ a 404)])]
    [2 (* (+ a b) 3)]
    [3 (bit-xor a (* b 7))]
    [4 (- (* a 5) b)]
    [5 (+ (* b 9) 17)]
    [6 (+ (shr a 1) (shr b 1))]
    [_ (+ a (+ b 99))]))

(define (switch-sparse-codes [code : i64] [x : i64]) : i64
  (match code
    [7 (+ (* x 3) 101)]
    [42 (+ (* x 5) 202)]
    [137 (+ (* x 7) 303)]
    [512 (+ (* x 11) 404)]
    [1029 (+ (* x 13) 505)]
    [4093 (+ (* x 17) 606)]
    [16381 (+ (* x 19) 707)]
    [65521 (+ (* x 23) 808)]
    [_ (+ (bit-xor x code) 909)]))

(define (switch-sparse-weights [k : i64] [v : i64]) : i64
  (match k
    [10 (* v 2)]
    [100 (* v 3)]
    [1000 (* v 5)]
    [10000 (* v 7)]
    [100000 (* v 11)]
    [1000000 (* v 13)]
    [_ (+ v (+ k 37))]))

(define (switch-sparse-fold [seed : i64]) : i64
  (let
    [acc : i64 seed]
    (set! acc (mix64 acc (switch-sparse-codes 7 acc)))
    (set! acc (mix64 acc (switch-sparse-codes 42 acc)))
    (set! acc (mix64 acc (switch-sparse-codes 137 acc)))
    (set! acc (mix64 acc (switch-sparse-codes 512 acc)))
    (set! acc (mix64 acc (switch-sparse-codes 1029 acc)))
    (set! acc (mix64 acc (switch-sparse-codes 4093 acc)))
    (set! acc (mix64 acc (switch-sparse-codes 16381 acc)))
    (set! acc (mix64 acc (switch-sparse-codes 65521 acc)))
    (set! acc (mix64 acc (switch-sparse-codes (+ seed 19) acc)))
    (set! acc (mix64 acc (switch-sparse-weights 100 acc)))
    (set! acc (mix64 acc (switch-sparse-weights 10000 acc)))
    (set! acc (mix64 acc (switch-sparse-weights 999 acc)))
    acc))

;; ---- 5. Five recursive functions with bounded frames ----
(define (rec-fib-bounded [n : i64] [salt : i64]) : i64
  (if (<= n 1)
    (+ n (bit-and salt 7))
    (let
      [a : i64 (rec-fib-bounded (- n 1) (+ salt 1))]
      [b : i64 (rec-fib-bounded (- n 2) (+ salt 2))]
      (bit-and (+ a (+ b (bit-and salt 15))) 4503599627370495))))

(define (rec-ack-bounded [m : i64] [n : i64]) : i64
  (cond
    [(<= m 0) (+ n 1)]
    [(<= n 0) (rec-ack-bounded (- m 1) 1)]
    [else
      (let
        [inner : i64 (rec-ack-bounded m (- n 1))]
        (rec-ack-bounded (- m 1) inner))]))

(define (rec-tree-fold [depth : i64] [lo : i64] [hi : i64] [salt : i64]) : i64
  (if (or (<= depth 0) (>= lo hi))
    (+ (* lo 13) (+ hi salt))
    (let
      [mid : i64 (+ lo (shr (- hi lo) 1))]
      [left : i64 (rec-tree-fold (- depth 1) lo mid (+ salt 3))]
      [right : i64 (rec-tree-fold (- depth 1) (+ mid 1) hi (+ salt 7))]
      (bit-and (bit-xor (+ (* left 3) right) (+ mid salt)) 4503599627370495))))

(define (rec-mutual-even [n : i64] [acc : i64]) : i64
  (if (<= n 0)
    (+ acc 11)
    (let
      [next : i64 (bit-and (+ (* acc 3) n) 4503599627370495)]
      (+ (rec-mutual-odd (- n 1) next) (bit-and n 7)))))

(define (rec-mutual-odd [n : i64] [acc : i64]) : i64
  (if (<= n 0)
    (+ acc 29)
    (let
      [next : i64 (bit-and (bit-xor acc (* n 5)) 4503599627370495)]
      (+ (rec-mutual-even (- n 1) next) (bit-and n 15)))))

(define (rec-expr-eval [depth : i64] [x : i64] [mode : i64]) : i64
  (if (<= depth 0)
    (+ (* x 5) mode)
    (let
      [lhs : i64 (rec-expr-eval (- depth 1) (+ x 3) (bit-and (+ mode 1) 3))]
      [rhs : i64 (rec-expr-eval (- depth 1) (+ x 7) (bit-and (+ mode 2) 3))]
      (match (bit-and mode 3)
        [0 (bit-and (+ lhs rhs) 4503599627370495)]
        [1 (bit-and (- (* lhs 2) rhs) 4503599627370495)]
        [2 (bit-and (bit-xor lhs (+ rhs 19)) 4503599627370495)]
        [_ (bit-and (+ lhs (shr rhs 1)) 4503599627370495)]))))

;; ---- 6. Checked indexing (fixed & dynamic arrays, 7 fns) ----
(define (idx-fixed-sum [seed : i64]) : i64
  (let
    [buf : (Array i64 8) (array 0 0 0 0 0 0 0 0)]
    [i : i64 0]
    (while (< i 8)
      (set! (array-ref buf i) (+ (* (+ seed i) 7) (* i i)))
      (+= i 1))
    (let
      [sum : i64 0]
      [j : i64 0]
      (while (< j 8)
        (set! sum (+ sum (array-ref buf j)))
        (+= j 1))
      sum)))

(define (idx-fixed-reverse [seed : i64]) : i64
  (let
    [buf : (Array i64 8) (array 1 2 3 4 5 6 7 8)]
    [i : i64 0]
    (while (< i 8)
      (set! (array-ref buf i) (+ (array-ref buf i) (* seed (+ i 1))))
      (+= i 1))
    (let
      [k : i64 0]
      (while (< k 4)
        (let
          [opp : i64 (- 7 k)]
          [tmp : i64 (array-ref buf k)]
          (set! (array-ref buf k) (array-ref buf opp))
          (set! (array-ref buf opp) tmp))
        (+= k 1)))
    (let
      [dot : i64 0]
      [m : i64 0]
      (while (< m 8)
        (set! dot (+ dot (* (array-ref buf m) (+ m 3))))
        (+= m 1))
      dot)))

(define (idx-fixed-prefix [seed : i64]) : i64
  (let
    [buf : (Array i64 8) (array 0 0 0 0 0 0 0 0)]
    (set! (array-ref buf 0) (+ seed 5))
    (let
      [i : i64 1]
      (while (< i 8)
        (set! (array-ref buf i) (+ (array-ref buf (- i 1)) (* i 11)))
        (+= i 1)))
    (+ (array-ref buf 3) (array-ref buf 7))))

(define (idx-dyn-fill-sum [n : i64] [seed : i64]) : i64
  (let
    [arr : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [i : i64 0]
    (while (< i n)
      (set! (array-ref arr i) (bit-xor (+ seed (* i 13)) (* i 5)))
      (+= i 1))
    (let
      [acc : i64 0]
      [j : i64 0]
      (while (< j n)
        (set! acc (+ acc (array-ref arr j)))
        (+= j 1))
      acc)))

(define (idx-dyn-stencil [n : i64] [seed : i64]) : i64
  (let
    [src : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [dst : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [i : i64 0]
    (while (< i n)
      (set! (array-ref src i) (+ (* seed 3) (* i 17)))
      (+= i 1))
    (let
      [k : i64 1]
      (while (< k (- n 1))
        (set!
          (array-ref dst k)
          (+
            (array-ref src (- k 1))
            (+ (* (array-ref src k) 2) (array-ref src (+ k 1)))))
        (+= k 1)))
    (let
      [acc : i64 0]
      [j : i64 1]
      (while (< j (- n 1))
        (set! acc (+ acc (array-ref dst j)))
        (+= j 1))
      acc)))

(define (idx-dyn-lookup-chain [n : i64] [seed : i64]) : i64
  (let
    [tbl : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [i : i64 0]
    (while (< i n)
      (set! (array-ref tbl i) (% (+ (* i 7) (+ seed 3)) n))
      (+= i 1))
    (let
      [cur : i64 (% (bit-and seed 65535) n)]
      [acc : i64 0]
      [s : i64 0]
      (while (< s n)
        (set! cur (array-ref tbl cur))
        (set! acc (+ (* acc 3) (+ cur s)))
        (+= s 1))
      acc)))

(define (idx-dyn-bounds-guard [n : i64] [idx : i64] [seed : i64]) : i64
  (let
    [arr : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [i : i64 0]
    (while (< i n)
      (set! (array-ref arr i) (+ seed (* i 23)))
      (+= i 1))
    (array-ref arr idx)))

;; ---- 7. Structs and cross-function calls (8 fns) ----
(define (struct-vec2-dot [a : Vec2] [b : Vec2]) : i64
  (+ (* a.x b.x) (* a.y b.y)))

(define (struct-vec2-step [v : Vec2] [n : i64]) : Vec2
  (let
    [cx : i64 v.x]
    [cy : i64 v.y]
    [i : i64 0]
    (while (< i n)
      (let
        [nx : i64 (bit-and (+ (* cx 3) cy) 1048575)]
        [ny : i64 (bit-and (+ (* cy 5) (+ cx i)) 1048575)]
        (set! cx nx)
        (set! cy ny))
      (+= i 1))
    (Vec2 cx cy)))

(define (struct-state4-mix [st : State4] [k : i64]) : State4
  (let
    [a : i64 (bit-and (+ (* st.a 3) (+ st.b k)) 4503599627370495)]
    [b : i64 (bit-and (bit-xor st.b (+ st.c 17)) 4503599627370495)]
    [c : i64 (bit-and (+ (* st.c 5) st.d) 4503599627370495)]
    [d : i64 (bit-and (bit-xor st.d (+ a 31)) 4503599627370495)]
    (State4 a b c d)))

(define (struct-state4-fold [seed : i64] [rounds : i64]) : i64
  (let
    [st : State4 (State4 (+ seed 1) (+ seed 3) (+ seed 7) (+ seed 11))]
    [i : i64 0]
    (while (< i rounds)
      (set! st (struct-state4-mix st (+ i 1)))
      (+= i 1))
    (bit-xor (+ st.a st.b) (+ (* st.c 3) st.d))))

(define (call-chain-leaf [a : i64] [b : i64] [c : i64]) : i64
  (let
    [t : i64 (+ (* a 7) (* b 11))]
    (bit-xor (+ t (* c 13)) (shr t 5))))

(define (call-chain-mid [a : i64] [b : i64] [c : i64] [d : i64]) : i64
  (let
    [x : i64 (call-chain-leaf a b c)]
    [y : i64 (call-chain-leaf b c d)]
    (+ (bit-xor x y) (+ a d))))

(define (call-chain-top [a : i64] [b : i64] [c : i64] [d : i64] [e : i64]) : i64
  (let
    [m0 : i64 (call-chain-mid a b c d)]
    [m1 : i64 (call-chain-mid b c d e)]
    [m2 : i64 (call-chain-leaf m0 m1 e)]
    (+ (+ m0 m1) m2)))

(define (call-multi-arg
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [f : i64]
  [g : i64]
  [h : i64]) : i64
  (let
    [p0 : i64 (call-chain-top a b c d e)]
    [p1 : i64 (call-chain-top d e f g h)]
    [p2 : i64 (+ (* a 2) (+ (* b 3) (+ (* c 5) (* d 7))))]
    [p3 : i64 (+ (* e 11) (+ (* f 13) (+ (* g 17) (* h 19))))]
    (bit-xor (+ p0 p1) (+ p2 p3))))

;; ---- 8. Cold helper for .text.cold coordination (#12292) ----
(define (cold-diagnostic-checksum [seed : i64] [tag : i64])
  (:cold) : i64
  (let
    [acc : i64 (bit-xor (* seed 131) (+ tag 17))]
    [i : i64 0]
    (while (< i 6)
      (set! acc (bit-and (+ (* acc 7) (+ tag (* i 29))) 4503599627370495))
      (+= i 1))
    acc))

(define (warm-cold-dispatch [flag : i64] [seed : i64]) : i64
  (if (= flag 0)
    (cold-diagnostic-checksum seed 91)
    (+ (* seed 5) 13)))

;; ---- 9. Runtime-driven trap helpers ----
(define (trigger-bounds-trap [argc : i64]) : i64
  (idx-dyn-bounds-guard 8 (+ argc 6) 17))

(define (trigger-div0-trap [argc : i64]) : i64
  (let
    [num : i64 (+ (* argc 97) 13)]
    [den : i64 (- argc 2)]
    (/ num den)))

(define (trigger-div-overflow-trap [argc : i64]) : i64
  (let
    [min-val : i64 (shl 1 63)]
    [den : i64 (- 1 argc)]
    (/ min-val den)))

;; ---- 10. Multi-seed drivers and CLI entry ----
(define (run-seed-arith-loops [seed : i64]) : i64
  (let
    [h : i64 seed]
    (set! h (mix64 h (arith-mix-a seed (+ seed 19) 12)))
    (set! h (mix64 h (arith-mix-b seed (+ seed 7) (+ seed 41))))
    (set! h (mix64 h (arith-affine seed (+ seed 3) (+ seed 11))))
    (set! h (mix64 h (bit-rotate-fold (+ seed 99991) 9)))
    (set! h (mix64 h (bit-mask-scatter seed (* seed 3) (* seed 5))))
    (set! h (mix64 h (divrem-euclid seed (+ seed 13) 10)))
    (set! h (mix64 h (divrem-signed-step seed (+ seed 5))))
    (set! h (mix64 h (divrem-chain seed 12)))
    (set! h (mix64 h (loop-hot-sum 24 seed)))
    (set! h (mix64 h (loop-xor-shift 20 seed)))
    (set! h (mix64 h (loop-nested-grid 6 7 seed)))
    (set! h (mix64 h (loop-countdown-step 19 seed)))
    (set! h (mix64 h (loop-collatz-bounded seed 40)))
    (set! h (mix64 h (loop-gcd-iter (+ (* seed 13) 7) (+ (* seed 17) 3))))
    (set! h (mix64 h (loop-strided-accum 30 3 seed)))
    (set! h (mix64 h (loop-dual-accum 16 seed (+ seed 5))))
    h))

(define (run-seed-branch-switch [seed : i64]) : i64
  (let
    [h : i64 seed]
    (set! h (mix64 h (branch-clamp-tier seed 50 500)))
    (set! h (mix64 h (branch-diamond-a seed (+ seed 11) (- seed 7))))
    (set! h (mix64 h (branch-diamond-b seed (+ seed 1) (+ seed 2) (+ seed 3))))
    (set! h (mix64 h (branch-abs-diff (* seed 3) (+ seed 25))))
    (set! h (mix64 h (branch-median3 seed (+ seed 17) (- seed 13))))
    (set! h (mix64 h (branch-sign-select (- seed 200) (+ seed 5))))
    (set! h (mix64 h (branch-short-circuit seed (+ seed 40) (+ seed 7))))
    (set! h (mix64 h (branch-parity-route seed (+ seed 9))))
    (set! h (mix64 h (switch-dense-loop 18 seed)))
    (set! h (mix64 h (switch-dense-nested seed (+ seed 5))))
    (set! h (mix64 h (switch-sparse-fold seed)))
    h))

(define (run-seed-rec-idx-struct [seed : i64]) : i64
  (let
    [h : i64 seed]
    (set! h (mix64 h (rec-fib-bounded 9 seed)))
    (set! h (mix64 h (rec-ack-bounded 2 5)))
    (set! h (mix64 h (rec-tree-fold 4 0 31 seed)))
    (set! h (mix64 h (rec-mutual-even 12 seed)))
    (set! h (mix64 h (rec-expr-eval 4 seed (bit-and seed 3))))
    (set! h (mix64 h (idx-fixed-sum seed)))
    (set! h (mix64 h (idx-fixed-reverse seed)))
    (set! h (mix64 h (idx-fixed-prefix seed)))
    (set! h (mix64 h (idx-dyn-fill-sum 16 seed)))
    (set! h (mix64 h (idx-dyn-stencil 16 seed)))
    (set! h (mix64 h (idx-dyn-lookup-chain 13 seed)))
    (set! h (mix64 h (idx-dyn-bounds-guard 8 (bit-and seed 7) seed)))
    (let
      [v0 : Vec2 (struct-vec2-step (Vec2 (+ seed 1) (+ seed 2)) 8)]
      [v1 : Vec2 (struct-vec2-step (Vec2 (+ seed 5) (+ seed 9)) 6)]
      (set! h (mix64 h (struct-vec2-dot v0 v1))))
    (set! h (mix64 h (struct-state4-fold seed 10)))
    (set!
      h
      (mix64
        h
        (call-multi-arg
          seed
          (+ seed 1)
          (+ seed 2)
          (+ seed 3)
          (+ seed 4)
          (+ seed 5)
          (+ seed 6)
          (+ seed 7))))
    (set! h (mix64 h (warm-cold-dispatch 1 seed)))
    (set! h (mix64 h (warm-cold-dispatch 0 seed)))
    h))

(define (run-seed-arith-loops-b [seed : i64]) : i64
  (let
    [h : i64 (bit-xor seed 3735928559)]
    (set! h (mix64 h (arith-mix-a (+ seed 5) (+ seed 23) 10)))
    (set! h (mix64 h (arith-mix-b (+ seed 11) (+ seed 17) (+ seed 29))))
    (set! h (mix64 h (arith-affine (+ seed 7) (+ seed 13) (+ seed 31))))
    (set! h (mix64 h (bit-rotate-fold (+ seed 55553) 8)))
    (set! h (mix64 h (bit-mask-scatter (+ seed 3) (* seed 5) (* seed 7))))
    (set! h (mix64 h (divrem-euclid (+ seed 9) (+ seed 19) 9)))
    (set! h (mix64 h (divrem-signed-step (+ seed 13) (+ seed 21))))
    (set! h (mix64 h (divrem-chain (+ seed 17) 10)))
    (set! h (mix64 h (loop-hot-sum 20 (+ seed 3))))
    (set! h (mix64 h (loop-xor-shift 18 (+ seed 7))))
    (set! h (mix64 h (loop-nested-grid 5 6 (+ seed 11))))
    (set! h (mix64 h (loop-countdown-step 17 (+ seed 13))))
    (set! h (mix64 h (loop-collatz-bounded (+ seed 19) 35)))
    (set! h (mix64 h (loop-gcd-iter (+ (* seed 11) 5) (+ (* seed 19) 7))))
    (set! h (mix64 h (loop-strided-accum 27 4 (+ seed 23))))
    (set! h (mix64 h (loop-dual-accum 14 (+ seed 2) (+ seed 9))))
    h))

(define (run-seed-branch-switch-b [seed : i64]) : i64
  (let
    [h : i64 (bit-xor seed 16909060)]
    (set! h (mix64 h (branch-clamp-tier (+ seed 11) 40 480)))
    (set! h (mix64 h (branch-diamond-a (+ seed 7) (+ seed 19) (- seed 3))))
    (set!
      h
      (mix64 h (branch-diamond-b (+ seed 2) (+ seed 5) (+ seed 9) (+ seed 13))))
    (set! h (mix64 h (branch-abs-diff (* seed 5) (+ seed 31))))
    (set! h (mix64 h (branch-median3 (+ seed 3) (+ seed 29) (- seed 17))))
    (set! h (mix64 h (branch-sign-select (- seed 150) (- seed 300))))
    (set! h (mix64 h (branch-short-circuit (+ seed 9) (+ seed 60) (+ seed 11))))
    (set! h (mix64 h (branch-parity-route (+ seed 1) (+ seed 15))))
    (set! h (mix64 h (switch-dense-8 (tag-from-i64 seed) seed (+ seed 7))))
    (set! h (mix64 h (switch-dense-loop 15 (+ seed 5))))
    (set! h (mix64 h (switch-dense-nested (+ seed 3) (+ seed 11))))
    (set! h (mix64 h (switch-sparse-weights 1000 (+ seed 7))))
    (set! h (mix64 h (switch-sparse-fold (+ seed 13))))
    h))

(define (run-seed-rec-idx-struct-b [seed : i64]) : i64
  (let
    [h : i64 (bit-xor seed 878082192)]
    (set! h (mix64 h (idx-fixed-sum (+ seed 5))))
    (set! h (mix64 h (idx-fixed-reverse (+ seed 7))))
    (set! h (mix64 h (idx-fixed-prefix (+ seed 11))))
    (set! h (mix64 h (idx-dyn-fill-sum 14 (+ seed 3))))
    (set! h (mix64 h (idx-dyn-stencil 14 (+ seed 9))))
    (set! h (mix64 h (idx-dyn-lookup-chain 11 (+ seed 13))))
    (let
      [v0 : Vec2 (struct-vec2-step (Vec2 (+ seed 3) (+ seed 7)) 6)]
      [v1 : Vec2 (struct-vec2-step (Vec2 (+ seed 11) (+ seed 13)) 5)]
      (set! h (mix64 h (struct-vec2-dot v0 v1))))
    (set! h (mix64 h (struct-state4-fold (+ seed 5) 8)))
    (set! h (mix64 h (call-chain-mid seed (+ seed 2) (+ seed 4) (+ seed 6))))
    h))

(define (run-seed-third-pass [seed : i64]) : i64
  (let
    [n : i64 (+ (bit-and seed 15) 12)]
    [h : i64 (bit-xor seed 1311768467463790320)]
    (set! h (mix64 h (arith-mix-a seed (+ seed 3) n)))
    (set! h (mix64 h (bit-rotate-fold seed n)))
    (set! h (mix64 h (divrem-chain seed (+ (bit-and seed 7) 6))))
    (set! h (mix64 h (loop-hot-sum n seed)))
    (set! h (mix64 h (loop-xor-shift n (+ seed 1))))
    (set! h (mix64 h (loop-nested-grid 5 5 (+ seed 2))))
    (set! h (mix64 h (loop-strided-accum (+ n 8) 3 (+ seed 4))))
    (set! h (mix64 h (loop-dual-accum n (+ seed 1) (+ seed 5))))
    (set! h (mix64 h (branch-clamp-tier seed 25 400)))
    (set! h (mix64 h (branch-diamond-a seed (+ seed 5) (- seed 9))))
    (set! h (mix64 h (branch-diamond-b seed (+ seed 3) (+ seed 7) (+ seed 11))))
    (set! h (mix64 h (branch-abs-diff (* seed 2) (+ seed 19))))
    (set! h (mix64 h (branch-sign-select (- seed 100) (+ seed 9))))
    (set! h (mix64 h (switch-dense-loop n (+ seed 3))))
    (set! h (mix64 h (switch-sparse-weights 10000 (+ seed 1))))
    (set! h (mix64 h (idx-fixed-sum (+ seed 9))))
    (set! h (mix64 h (idx-fixed-reverse (+ seed 13))))
    (set! h (mix64 h (idx-fixed-prefix (+ seed 17))))
    (set! h (mix64 h (struct-state4-fold (+ seed 3) 6)))
    (set! h (mix64 h (call-chain-mid seed (+ seed 1) (+ seed 3) (+ seed 5))))
    h))

(define (run-corpus [base-seed : i64]) : i64
  (let
    [seeds : (Array i64 4) (array 101 1009 65521 262139)]
    [total : i64 base-seed]
    [i : i64 0]
    (while (< i 4)
      (let
        [s : i64 (+ (array-ref seeds i) base-seed)]
        [a0 : i64 (run-seed-arith-loops s)]
        [a1 : i64 (run-seed-arith-loops-b (bit-xor s a0))]
        [b0 : i64 (run-seed-branch-switch (bit-xor s a1))]
        [b1 : i64 (run-seed-branch-switch-b (bit-xor s b0))]
        [c0 : i64 (run-seed-rec-idx-struct (bit-xor s b1))]
        [c1 : i64 (run-seed-rec-idx-struct-b (bit-xor s c0))]
        [d0 : i64 (run-seed-third-pass (bit-xor s c1))]
        (set!
          total
          (mix64
            total
            (bit-xor
              (bit-xor (bit-xor a0 a1) d0)
              (bit-xor (bit-xor b0 b1) (bit-xor c0 c1))))))
      (+= i 1))
    total))

(define (main) : i64
  (let
    [argc : i64 (io.arg-count)]
    (if (< argc 2)
      (let
        [checksum : i64 (run-corpus 17)]
        (io.print-format "seeded_corpus={}\n" checksum)
        0)
      (let
        [mode : String (io.arg 1)]
        (cond
          [(string.eq (& mode) "run")
            (let
              [checksum : i64 (run-corpus 17)]
              (io.print-format "seeded_corpus={}\n" checksum)
              0)]
          [(string.eq (& mode) "trap-bounds")
            (let
              [v : i64 (trigger-bounds-trap argc)]
              (io.print-format "unreachable={}\n" v)
              0)]
          [(string.eq (& mode) "trap-div0")
            (let
              [v : i64 (trigger-div0-trap argc)]
              (io.print-format "unreachable={}\n" v)
              0)]
          [(string.eq (& mode) "trap-div-overflow")
            (let
              [v : i64 (trigger-div-overflow-trap argc)]
              (io.print-format "unreachable={}\n" v)
              0)]
          [else
            (io.eprint "seeded_corpus: unknown mode: {}\n" mode)
            2])))))