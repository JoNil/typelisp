;; Values that no vector is involved in, each in every place it can go: `unit`
;; parameters, arguments, elements and captures, literal and function addresses
;; as operands, and a pointer offset wider than an instruction holds.
(import stdlib.string)

(defstruct Holder
  (a i64)
  (u unit)
  (b i64))

(define ticks : i64
  0)
(define mark : unit
  unit)
(define label : String
  (string.concat "global" "-name"))

(define (tick [n : i64])
  (:cold) : unit
  (+= ticks n))

;; Units among more words than there are argument registers.
(define (mix
  [a : i64]
  [_u : unit]
  [b : i64]
  [_v : unit]
  [c : i64]
  [d : i64]
  [e : i64]
  [_w : unit]
  [f : i64])
  (:cold) : i64
  (+ a (* b 10) (* c 100) (* d 1000) (* e 10000) (* f 100000)))

(define (pass [u : unit] [x : i64] [v : unit])
  (:cold) : i64
  (mix x u 2 v 3 4 5 u 6))

(define (same [u : unit])
  (:cold) : unit
  u)

(define (tail [u : unit] [n : i64])
  (:cold) : unit
  (if (= n 0)
    u
    (tail (same u) (- n 1))))

(define (apply [f : (-> unit i64 unit i64)] [n : i64])
  (:cold) : i64
  (f unit n unit))

(define (floats [_u : unit] [a : f64] [_v : unit] [b : f32] [_w : unit])
  (:cold) : f64
  (+ a (cast b : f64)))

(define (units-ok? [k : i64])
  (:cold) : bool
  (let
    [h : Holder (Holder 3 unit 4)]
    [arr : (Array unit 4) (make-array unit 4)]
    [add : (-> unit i64 unit i64)
      (lambda ([_u : unit] [n : i64] [_v : unit]) : i64
        (+ n k))]
    (set! (array-ref arr 2) (tick 1))
    (set! h.u (array-ref arr 3))
    (set! mark h.u)
    (tail h.u 5)
    (and
      (= (pass (tick 2) 1 h.u) 654321)
      (= (apply add 37) 42)
      (= (floats unit 1.5 (tick 4) 2.5 unit) 4.0)
      (= (+ h.a h.b) 7)
      (= ticks 7))))

(define (inc [x : i64])
  (:cold) : i64
  (+ x 1))

(define (dec [x : i64])
  (:cold) : i64
  (- x 1))

(define (choose [up? : bool])
  (:cold) : (-> i64 i64)
  (if up?
    inc
    dec))

(define (word [yes? : bool])
  (:cold) : String
  (if yes?
    "yes"
    "none"))

(define (addresses-ok?)
  (:cold) : bool
  (and
    (= ((choose true) 1) 2)
    (= ((choose false) 1) 0)
    (= (string.string-length (word true)) 3)
    (= (string.string-length (word false)) 4)
    (= (string.string-length (& label)) 11)))

;; The offset does not fit an instruction; the address it forms does exist.
(define (far [p : (Ptr i64)])
  (:cold) : i64
  (unsafe
    (ptr-read (ptr-offset p 536870912))))

(define (offset-ok?)
  (:cold) : bool
  (let
    [cells : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (set! (array-ref cells 1) 99)
    (unsafe
      (let
        [at : u64 (ptr->int (ptr-offset (__tl_array-data cells) 1))]
        (= (far (int->ptr (- at 4294967296) : (Ptr i64))) 99)))))

(define (main) : i64
  (cond
    [(not (units-ok? 5)) 1]
    [(not (addresses-ok?)) 2]
    [(not (offset-ok?)) 3]
    [else 42]))