(import stdlib.iterator)

;; Every parameter reaches its home before a later one's entry copy overwrites
;; the register it arrived in. Each signature has a leaf (`near`), a function
;; whose words all live across a call (`far`) and one that passes them on in
;; another order and reads them again (`turn`), and a tail call that does so
;; while they still sit in their argument registers (`pass`). Exits 42.
(defstruct IntPair
  (a i64)
  (b i64))

(defstruct FloatPair
  (a f64)
  (b f64))

(defstruct MixedPair
  (a f64)
  (b i64))

(define seen : i64
  0)

(define (touch [x : i64])
  (:cold) : i64
  (set! seen (+ seen x))
  x)

;; `weigh` gives every word a weight of its own, `turned` calls its first
;; argument with parameters of one type trading places, `values` calls it with
;; made from its second.
(defmacro (define-entries
  [near : Expr]
  [far : Expr]
  [turn : Expr]
  [pass : Expr]
  [check : Expr]
  [weigh : Expr]
  [turned : Expr]
  [ta : type]
  [tb : type]
  [tc : type]
  [td : type]
  [te : type]
  [tf : type]
  [tg : type]
  [th : type]
  [ti : type]
  [tj : type]) : Decls
  `(begin
    (define (,near
      [pa : ,ta]
      [pb : ,tb]
      [pc : ,tc]
      [pd : ,td]
      [pe : ,te]
      [pf : ,tf]
      [pg : ,tg]
      [ph : ,th]
      [pi : ,ti]
      [pj : ,tj]) : i64
      (,weigh pa pb pc pd pe pf pg ph pi pj))
    (define (,far
      [pa : ,ta]
      [pb : ,tb]
      [pc : ,tc]
      [pd : ,td]
      [pe : ,te]
      [pf : ,tf]
      [pg : ,tg]
      [ph : ,th]
      [pi : ,ti]
      [pj : ,tj]) : i64
      (let
        [t : i64 (touch 5)]
        (+ t (,weigh pa pb pc pd pe pf pg ph pi pj))))
    (define (,turn
      [f : (-> ,ta ,tb ,tc ,td ,te ,tf ,tg ,th ,ti ,tj i64)]
      [pa : ,ta]
      [pb : ,tb]
      [pc : ,tc]
      [pd : ,td]
      [pe : ,te]
      [pf : ,tf]
      [pg : ,tg]
      [ph : ,th]
      [pi : ,ti]
      [pj : ,tj]) : i64
      (let
        [t : i64 (,turned f pa pb pc pd pe pf pg ph pi pj)]
        (- (* t 3) (,weigh pa pb pc pd pe pf pg ph pi pj))))
    (define (,pass
      [f : (-> ,ta ,tb ,tc ,td ,te ,tf ,tg ,th ,ti ,tj i64)]
      [pa : ,ta]
      [pb : ,tb]
      [pc : ,tc]
      [pd : ,td]
      [pe : ,te]
      [pf : ,tf]
      [pg : ,tg]
      [ph : ,th]
      [pi : ,ti]
      [pj : ,tj]) : i64
      (,turned f pa pb pc pd pe pf pg ph pi pj))
    (define (,check
      [near : (-> ,ta ,tb ,tc ,td ,te ,tf ,tg ,th ,ti ,tj i64)]
      [far : (-> ,ta ,tb ,tc ,td ,te ,tf ,tg ,th ,ti ,tj i64)]
      [turn
        : (->
          (-> ,ta ,tb ,tc ,td ,te ,tf ,tg ,th ,ti ,tj i64)
          ,ta
          ,tb
          ,tc
          ,td
          ,te
          ,tf
          ,tg
          ,th
          ,ti
          ,tj
          i64)]
      [pass
        : (->
          (-> ,ta ,tb ,tc ,td ,te ,tf ,tg ,th ,ti ,tj i64)
          ,ta
          ,tb
          ,tc
          ,td
          ,te
          ,tf
          ,tg
          ,th
          ,ti
          ,tj
          i64)]
      [pa : ,ta]
      [pb : ,tb]
      [pc : ,tc]
      [pd : ,td]
      [pe : ,te]
      [pf : ,tf]
      [pg : ,tg]
      [ph : ,th]
      [pi : ,ti]
      [pj : ,tj])
      (:cold) : bool
      (let
        [want : i64 (,weigh pa pb pc pd pe pf pg ph pi pj)]
        [turned : i64 (,turned ,weigh pa pb pc pd pe pf pg ph pi pj)]
        (and
          (= (near pa pb pc pd pe pf pg ph pi pj) want)
          (= (far pa pb pc pd pe pf pg ph pi pj) (+ want 5))
          (= (pass near pa pb pc pd pe pf pg ph pi pj) turned)
          (= (pass far pa pb pc pd pe pf pg ph pi pj) (+ turned 5))
          (= (turn near pa pb pc pd pe pf pg ph pi pj) (- (* turned 3) want))
          (=
            (turn far pa pb pc pd pe pf pg ph pi pj)
            (- (* (+ turned 5) 3) want)))))))

;; Ten floats: some arrive in registers, the rest on the stack.
(defmacro (weigh-floats
  [pa : Expr]
  [pb : Expr]
  [pc : Expr]
  [pd : Expr]
  [pe : Expr]
  [pf : Expr]
  [pg : Expr]
  [ph : Expr]
  [pi : Expr]
  [pj : Expr]) : i64
  `(+
    (* 1 (cast ,pa : i64))
    (* 3 (cast ,pb : i64))
    (* 7 (cast ,pc : i64))
    (* 15 (cast ,pd : i64))
    (* 31 (cast ,pe : i64))
    (* 61 (cast ,pf : i64))
    (* 127 (cast ,pg : i64))
    (* 251 (cast ,ph : i64))
    (* 509 (cast ,pi : i64))
    (* 1021 (cast ,pj : i64))))

(defmacro (turned-floats
  [f : Expr]
  [pa : Expr]
  [pb : Expr]
  [pc : Expr]
  [pd : Expr]
  [pe : Expr]
  [pf : Expr]
  [pg : Expr]
  [ph : Expr]
  [pi : Expr]
  [pj : Expr]) : i64
  `(,f ,pj ,pa ,pb ,pc ,pd ,pe ,pf ,pg ,ph ,pi))

(define-entries
  near-floats
  far-floats
  turn-floats
  pass-floats
  check-floats
  weigh-floats
  turned-floats
  f64
  f64
  f64
  f64
  f64
  f64
  f64
  f64
  f64
  f64)

(define (floats-ok? [s : i64])
  (:cold) : bool
  (check-floats
    near-floats
    far-floats
    turn-floats
    pass-floats
    (cast (+ s 1) : f64)
    (cast (+ s 4) : f64)
    (cast (+ s 7) : f64)
    (cast (+ s 10) : f64)
    (cast (+ s 13) : f64)
    (cast (+ s 16) : f64)
    (cast (+ s 19) : f64)
    (cast (+ s 22) : f64)
    (cast (+ s 25) : f64)
    (cast (+ s 28) : f64)))

;; The same with four-byte floats.
(defmacro (weigh-singles
  [pa : Expr]
  [pb : Expr]
  [pc : Expr]
  [pd : Expr]
  [pe : Expr]
  [pf : Expr]
  [pg : Expr]
  [ph : Expr]
  [pi : Expr]
  [pj : Expr]) : i64
  `(+
    (* 1 (cast ,pa : i64))
    (* 3 (cast ,pb : i64))
    (* 7 (cast ,pc : i64))
    (* 15 (cast ,pd : i64))
    (* 31 (cast ,pe : i64))
    (* 61 (cast ,pf : i64))
    (* 127 (cast ,pg : i64))
    (* 251 (cast ,ph : i64))
    (* 509 (cast ,pi : i64))
    (* 1021 (cast ,pj : i64))))

(defmacro (turned-singles
  [f : Expr]
  [pa : Expr]
  [pb : Expr]
  [pc : Expr]
  [pd : Expr]
  [pe : Expr]
  [pf : Expr]
  [pg : Expr]
  [ph : Expr]
  [pi : Expr]
  [pj : Expr]) : i64
  `(,f ,pj ,pa ,pb ,pc ,pd ,pe ,pf ,pg ,ph ,pi))

(define-entries
  near-singles
  far-singles
  turn-singles
  pass-singles
  check-singles
  weigh-singles
  turned-singles
  f32
  f32
  f32
  f32
  f32
  f32
  f32
  f32
  f32
  f32)

(define (singles-ok? [s : i64])
  (:cold) : bool
  (check-singles
    near-singles
    far-singles
    turn-singles
    pass-singles
    (cast (+ s 1) : f32)
    (cast (+ s 4) : f32)
    (cast (+ s 7) : f32)
    (cast (+ s 10) : f32)
    (cast (+ s 13) : f32)
    (cast (+ s 16) : f32)
    (cast (+ s 19) : f32)
    (cast (+ s 22) : f32)
    (cast (+ s 25) : f32)
    (cast (+ s 28) : f32)))

;; Ten integers.
(defmacro (weigh-ints
  [pa : Expr]
  [pb : Expr]
  [pc : Expr]
  [pd : Expr]
  [pe : Expr]
  [pf : Expr]
  [pg : Expr]
  [ph : Expr]
  [pi : Expr]
  [pj : Expr]) : i64
  `(+
    (* 1 ,pa)
    (* 3 ,pb)
    (* 7 ,pc)
    (* 15 ,pd)
    (* 31 ,pe)
    (* 61 ,pf)
    (* 127 ,pg)
    (* 251 ,ph)
    (* 509 ,pi)
    (* 1021 ,pj)))

(defmacro (turned-ints
  [f : Expr]
  [pa : Expr]
  [pb : Expr]
  [pc : Expr]
  [pd : Expr]
  [pe : Expr]
  [pf : Expr]
  [pg : Expr]
  [ph : Expr]
  [pi : Expr]
  [pj : Expr]) : i64
  `(,f ,pj ,pa ,pb ,pc ,pd ,pe ,pf ,pg ,ph ,pi))

(define-entries
  near-ints
  far-ints
  turn-ints
  pass-ints
  check-ints
  weigh-ints
  turned-ints
  i64
  i64
  i64
  i64
  i64
  i64
  i64
  i64
  i64
  i64)

(define (ints-ok? [s : i64])
  (:cold) : bool
  (check-ints
    near-ints
    far-ints
    turn-ints
    pass-ints
    (+ s 1)
    (+ s 4)
    (+ s 7)
    (+ s 10)
    (+ s 13)
    (+ s 16)
    (+ s 19)
    (+ s 22)
    (+ s 25)
    (+ s 28)))

;; A pair of floats that no longer fits the float registers whole.
(defmacro (weigh-float-pair
  [pa : Expr]
  [pb : Expr]
  [pc : Expr]
  [pd : Expr]
  [pe : Expr]
  [pf : Expr]
  [pg : Expr]
  [ph : Expr]
  [pi : Expr]
  [pj : Expr]) : i64
  `(let
    [qh ,ph]
    (+
      (* 1 (cast ,pa : i64))
      (* 3 (cast ,pb : i64))
      (* 7 (cast ,pc : i64))
      (* 15 (cast ,pd : i64))
      (* 31 (cast ,pe : i64))
      (* 61 (cast ,pf : i64))
      (* 127 (cast ,pg : i64))
      (* 251 (cast qh.a : i64))
      (* 509 (cast qh.b : i64))
      (* 1021 (cast ,pi : i64))
      (* 2039 (cast ,pj : i64)))))

(defmacro (turned-float-pair
  [f : Expr]
  [pa : Expr]
  [pb : Expr]
  [pc : Expr]
  [pd : Expr]
  [pe : Expr]
  [pf : Expr]
  [pg : Expr]
  [ph : Expr]
  [pi : Expr]
  [pj : Expr]) : i64
  `(,f ,pj ,pa ,pb ,pc ,pd ,pe ,pf ,ph ,pg ,pi))

(define-entries
  near-float-pair
  far-float-pair
  turn-float-pair
  pass-float-pair
  check-float-pair
  weigh-float-pair
  turned-float-pair
  f64
  f64
  f64
  f64
  f64
  f64
  f64
  FloatPair
  f64
  f64)

(define (float-pair-ok? [s : i64])
  (:cold) : bool
  (check-float-pair
    near-float-pair
    far-float-pair
    turn-float-pair
    pass-float-pair
    (cast (+ s 1) : f64)
    (cast (+ s 4) : f64)
    (cast (+ s 7) : f64)
    (cast (+ s 10) : f64)
    (cast (+ s 13) : f64)
    (cast (+ s 16) : f64)
    (cast (+ s 19) : f64)
    (FloatPair (cast (+ s 22) : f64) (cast (- 37 s) : f64))
    (cast (+ s 25) : f64)
    (cast (+ s 28) : f64)))

;; A pair of integers that no longer fits the integer registers whole.
(defmacro (weigh-int-pair
  [pa : Expr]
  [pb : Expr]
  [pc : Expr]
  [pd : Expr]
  [pe : Expr]
  [pf : Expr]
  [pg : Expr]
  [ph : Expr]
  [pi : Expr]
  [pj : Expr]) : i64
  `(let
    [qf ,pf]
    [qh ,ph]
    (+
      (* 1 ,pa)
      (* 3 ,pb)
      (* 7 ,pc)
      (* 15 ,pd)
      (* 31 ,pe)
      (* 61 qf.a)
      (* 127 qf.b)
      (* 251 ,pg)
      (* 509 qh.a)
      (* 1021 qh.b)
      (* 2039 ,pi)
      (* 4093 (cast ,pj : i64)))))

(defmacro (turned-int-pair
  [f : Expr]
  [pa : Expr]
  [pb : Expr]
  [pc : Expr]
  [pd : Expr]
  [pe : Expr]
  [pf : Expr]
  [pg : Expr]
  [ph : Expr]
  [pi : Expr]
  [pj : Expr]) : i64
  `(,f ,pi ,pa ,pb ,pc ,pd ,ph ,pe ,pf ,pg ,pj))

(define-entries
  near-int-pair
  far-int-pair
  turn-int-pair
  pass-int-pair
  check-int-pair
  weigh-int-pair
  turned-int-pair
  i64
  i64
  i64
  i64
  i64
  IntPair
  i64
  IntPair
  i64
  f64)

(define (int-pair-ok? [s : i64])
  (:cold) : bool
  (check-int-pair
    near-int-pair
    far-int-pair
    turn-int-pair
    pass-int-pair
    (+ s 1)
    (+ s 4)
    (+ s 7)
    (+ s 10)
    (+ s 13)
    (IntPair (+ s 16) (- 27 s))
    (+ s 19)
    (IntPair (+ s 22) (- 37 s))
    (+ s 25)
    (cast (+ s 28) : f64)))

;; Pairs of both register classes among scalars of both.
(defmacro (weigh-mixed-pairs
  [pa : Expr]
  [pb : Expr]
  [pc : Expr]
  [pd : Expr]
  [pe : Expr]
  [pf : Expr]
  [pg : Expr]
  [ph : Expr]
  [pi : Expr]
  [pj : Expr]) : i64
  `(let
    [qc ,pc]
    [qe ,pe]
    [qh ,ph]
    [qi ,pi]
    (+
      (* 1 ,pa)
      (* 3 (cast ,pb : i64))
      (* 7 (cast qc.a : i64))
      (* 15 qc.b)
      (* 31 (cast ,pd : i64))
      (* 61 qe.a)
      (* 127 qe.b)
      (* 251 (cast ,pf : i64))
      (* 509 ,pg)
      (* 1021 (cast qh.a : i64))
      (* 2039 qh.b)
      (* 4093 (cast qi.a : i64))
      (* 8191 (cast qi.b : i64))
      (* 16381 ,pj))))

(defmacro (turned-mixed-pairs
  [f : Expr]
  [pa : Expr]
  [pb : Expr]
  [pc : Expr]
  [pd : Expr]
  [pe : Expr]
  [pf : Expr]
  [pg : Expr]
  [ph : Expr]
  [pi : Expr]
  [pj : Expr]) : i64
  `(,f ,pj ,pf ,ph ,pd ,pe ,pb ,pa ,pc ,pi ,pg))

(define-entries
  near-mixed-pairs
  far-mixed-pairs
  turn-mixed-pairs
  pass-mixed-pairs
  check-mixed-pairs
  weigh-mixed-pairs
  turned-mixed-pairs
  i64
  f64
  MixedPair
  f32
  IntPair
  f64
  i64
  MixedPair
  FloatPair
  i64)

(define (mixed-pairs-ok? [s : i64])
  (:cold) : bool
  (check-mixed-pairs
    near-mixed-pairs
    far-mixed-pairs
    turn-mixed-pairs
    pass-mixed-pairs
    (+ s 1)
    (cast (+ s 4) : f64)
    (MixedPair (cast (+ s 7) : f64) (- 12 s))
    (cast (+ s 10) : f32)
    (IntPair (+ s 13) (- 22 s))
    (cast (+ s 16) : f64)
    (+ s 19)
    (MixedPair (cast (+ s 22) : f64) (- 37 s))
    (FloatPair (cast (+ s 25) : f64) (cast (- 42 s) : f64))
    (+ s 28)))

;; Narrow integers beside wide ones.
(defmacro (weigh-narrow
  [pa : Expr]
  [pb : Expr]
  [pc : Expr]
  [pd : Expr]
  [pe : Expr]
  [pf : Expr]
  [pg : Expr]
  [ph : Expr]
  [pi : Expr]
  [pj : Expr]) : i64
  `(+
    (* 1 (cast ,pa : i64))
    (* 3 ,pb)
    (* 7 (cast ,pc : i64))
    (* 15 (cast ,pd : i64))
    (* 31 (cast ,pe : i64))
    (* 61 ,pf)
    (* 127 (cast ,pg : i64))
    (* 251 (cast ,ph : i64))
    (* 509 (cast ,pi : i64))
    (* 1021 ,pj)))

(defmacro (turned-narrow
  [f : Expr]
  [pa : Expr]
  [pb : Expr]
  [pc : Expr]
  [pd : Expr]
  [pe : Expr]
  [pf : Expr]
  [pg : Expr]
  [ph : Expr]
  [pi : Expr]
  [pj : Expr]) : i64
  `(,f ,ph ,pj ,pi ,pa ,pg ,pb ,pe ,pd ,pc ,pf))

(define-entries
  near-narrow
  far-narrow
  turn-narrow
  pass-narrow
  check-narrow
  weigh-narrow
  turned-narrow
  i8
  i64
  f64
  i8
  u32
  i64
  u32
  i8
  f64
  i64)

(define (narrow-ok? [s : i64])
  (:cold) : bool
  (check-narrow
    near-narrow
    far-narrow
    turn-narrow
    pass-narrow
    (cast (- 2 s) : i8)
    (+ s 4)
    (cast (+ s 7) : f64)
    (cast (- 17 s) : i8)
    (cast (+ s 13) : u32)
    (+ s 16)
    (cast (+ s 19) : u32)
    (cast (- 37 s) : i8)
    (cast (+ s 25) : f64)
    (+ s 28)))

(define (main) : i64
  (for [s (iterator.range 0 9)]
    (cond
      [(not (floats-ok? (* s 7))) (return 1)]
      [(not (singles-ok? (* s 7))) (return 2)]
      [(not (ints-ok? (* s 7))) (return 3)]
      [(not (float-pair-ok? (* s 7))) (return 4)]
      [(not (int-pair-ok? (* s 7))) (return 5)]
      [(not (mixed-pairs-ok? (* s 7))) (return 6)]
      [(not (narrow-ok? (* s 7))) (return 7)]
      [else unit]))
  (if (= seen 945)
    42
    9))