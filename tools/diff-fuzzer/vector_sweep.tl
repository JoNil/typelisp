;; vector_sweep - the `vector` campaign of the differential fuzzer.
;;
;; One program per form family. An item is one vector form for one lane type: a
;; `foreach` kernel, the same body in a scalar loop, and a table of expected
;; results. The table comes from the model below, which follows SPEC 5.4, 5.5
;; and 5.15 and works on bit patterns, so neither another optimization level nor
;; another backend decides what is right.
;;
;; Every kernel runs at the lengths 0, 1, width-1, width, width+1 of all three
;; vector widths and at one longer length; a masked one with no, every and some
;; lanes selected. Elements outside the written range must keep their fill.
(import stdlib.random)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.text_buf)
(import stdlib.vector)
(import (vector.vector String) as svec)

(defstruct Program
  (label String)
  (source String)
  (expect String)
  ;; Rows `id lane-bytes op[:type],...`: the IR operations that prove the item
  ;; was vectorized. Mask operations have no lane type.
  (items String))

(define family-count : i64
  6)

(define (family-name [family : i64]) : String
  (cond
    [(= family 0) "memory"]
    [(= family 1) "arith"]
    [(= family 2) "bits"]
    [(= family 3) "compare"]
    [(= family 4) "select"]
    [else "mask"]))

;; ---- lane types -------------------------------------------------------------
;; 0..7 are i8 u8 i16 u16 i32 u32 i64 u64, then f32, f64 and bool.
(define type-f32 : i64
  8)
(define type-f64 : i64
  9)
(define type-bool : i64
  10)

(define (type-name [t : i64]) : String
  (cond
    [(= t 0) "i8"]
    [(= t 1) "u8"]
    [(= t 2) "i16"]
    [(= t 3) "u16"]
    [(= t 4) "i32"]
    [(= t 5) "u32"]
    [(= t 6) "i64"]
    [(= t 7) "u64"]
    [(= t type-f32) "f32"]
    [(= t type-f64) "f64"]
    [else "bool"]))

(define (float? [t : i64]) : bool
  (or (= t type-f32) (= t type-f64)))

(define (signed? [t : i64]) : bool
  (and (< t type-f32) (= (% t 2) 0)))

(define (type-bits [t : i64]) : i64
  (cond
    [(= t type-f32) 32]
    [(= t type-f64) 64]
    [(= t type-bool) 8]
    [else (shl 8 (/ t 2))]))

;; ---- values -----------------------------------------------------------------
;; A value is its bit pattern, zero-extended to 64 bits.
(define (low-bits [x : i64] [bits : i64]) : i64
  (if (= bits 64)
    x
    (bit-and x (- (shl 1 bits) 1))))

(define (sign-extend [x : i64] [bits : i64]) : i64
  (if (= bits 64)
    x
    (let
      [half : i64 (shl 1 (- bits 1))]
      (- (bit-xor x half) half))))

(define (min-bits [bits : i64]) : i64
  (shl 1 (- bits 1)))

;; A float under the model: NaN, an infinity, or `mag` 256ths.
(defenum Float
  (Nan)
  (Inf bool)
  (Fin bool i64))

;; The NaN that stands for "any NaN" in a result table.
(define (any-nan [t : i64]) : i64
  (if (= t type-f64)
    0x7ff8000000000000
    0x7fc00000))

(define (float-bits [t : i64] [v : Float]) : i64
  (let
    [frac : i64
      (if (= t type-f64)
        52
        23)]
    [bias : i64
      (if (= t type-f64)
        1023
        127)]
    [sign-bit : i64 (min-bits (type-bits t))]
    (match v
      [(Nan) (any-nan t)]
      [(Inf minus)
        (bit-or
          (if minus
            sign-bit
            0)
          (shl (+ (* bias 2) 1) frac))]
      [(Fin minus mag)
        (let
          [sign : i64
            (if minus
              sign-bit
              0)]
          [top : i64 0]
          (while (> (shr mag (+ top 1)) 0)
            (+= top 1))
          (if (= mag 0)
            sign
            (bit-or
              sign
              (+
                (shl (+ (- top 8) bias) frac)
                (- (shl mag (- frac top)) (shl 1 frac))))))])))

;; The float operands. Every finite one and every result of `+ - * / sqrt` over
;; them is exact in f32.
(define float-operands : i64
  11)

(define (float-operand [k : i64]) : Float
  (cond
    [(or (= k 0) (= k 1)) (Nan)]
    [(= k 2) (Inf false)]
    [(= k 3) (Inf true)]
    [(= k 4) (Fin false 0)]
    [(= k 5) (Fin true 0)]
    [(= k 6) (Fin false 256)]
    [(= k 7) (Fin true 512)]
    [(= k 8) (Fin false 64)]
    [(= k 9) (Fin false 1024)]
    [else (Fin false 2304)]))

;; Operand 1 is a negative NaN with a payload.
(define (float-operand-bits [t : i64] [k : i64]) : i64
  (if (= k 1)
    (+ (bit-or (any-nan t) (min-bits (type-bits t))) 0x123)
    (float-bits t (float-operand k))))

(define (float-neg [a : Float]) : Float
  (match a
    [(Nan) (Nan)]
    [(Inf minus) (Inf (not minus))]
    [(Fin minus mag) (Fin (not minus) mag)]))

;; IEEE-754 in round-to-nearest: an exact zero sum of opposite signs is +0.
(define (float-add [a : Float] [b : Float]) : Float
  (match a
    [(Nan) (Nan)]
    [(Inf x)
      (match b
        [(Nan) (Nan)]
        [(Inf y)
          (if (= x y)
            (Inf x)
            (Nan))]
        [(Fin _ _) (Inf x)])]
    [(Fin x m)
      (match b
        [(Nan) (Nan)]
        [(Inf y) (Inf y)]
        [(Fin y n)
          (let
            [sum : i64
              (+
                (if x
                  (neg m)
                  m)
                (if y
                  (neg n)
                  n))]
            (cond
              [(= sum 0) (Fin (and x y) 0)]
              [(< sum 0) (Fin true (neg sum))]
              [else (Fin false sum)]))])]))

(define (float-zero? [a : Float]) : bool
  (match a
    [(Fin _ m) (= m 0)]
    [_ false]))

(define (float-mul [a : Float] [b : Float]) : Float
  (match a
    [(Nan) (Nan)]
    [(Inf x)
      (match b
        [(Nan) (Nan)]
        [(Inf y) (Inf (!= x y))]
        [(Fin y n)
          (if (= n 0)
            (Nan)
            (Inf (!= x y)))])]
    [(Fin x m)
      (match b
        [(Nan) (Nan)]
        [(Inf y)
          (if (= m 0)
            (Nan)
            (Inf (!= x y)))]
        [(Fin y n) (Fin (!= x y) (/ (* m n) 256))])]))

(define (float-div [a : Float] [b : Float]) : Float
  (match b
    [(Nan) (Nan)]
    [(Inf y)
      (match a
        [(Fin x _) (Fin (!= x y) 0)]
        [_ (Nan)])]
    [(Fin y n)
      (match a
        [(Nan) (Nan)]
        [(Inf x) (Inf (!= x y))]
        [(Fin x m)
          (cond
            [(!= n 0) (Fin (!= x y) (/ (* m 256) n))]
            [(= m 0) (Nan)]
            [else (Inf (!= x y))])])]))

(define (float-sqrt [a : Float]) : Float
  (match a
    [(Nan) (Nan)]
    [(Inf minus)
      (if minus
        (Nan)
        (Inf false))]
    [(Fin minus mag)
      (cond
        [(= mag 0) (Fin minus 0)]
        [minus (Nan)]
        [else
          (let
            [root : i64 0]
            (while (< (* root root) (* mag 256))
              (+= root 1))
            (Fin false root))])]))

;; -1, 0 or 1 as `a` is below, equal to or above `b`, and 2 when unordered.
(define (float-order [a : Float] [b : Float]) : i64
  (let
    [x : i64 (float-rank a)]
    [y : i64 (float-rank b)]
    (cond
      [(or (= x rank-nan) (= y rank-nan)) 2]
      [(< x y) -1]
      [(> x y) 1]
      [else 0])))

(define rank-nan : i64
  1000001)

(define (float-rank [a : Float]) : i64
  (match a
    [(Nan) rank-nan]
    [(Inf minus)
      (if minus
        -1000000
        1000000)]
    [(Fin minus mag)
      (if minus
        (neg mag)
        mag)]))

;; ---- operands ---------------------------------------------------------------
;; Lane `j` of the arrays `a` and `b` holds pair `j` modulo the pair count. Both
;; operands change from lane to lane, and equal pairs fall on even and odd lanes:
;; a mix-up of neighbouring lanes gives a wrong result.
(define (operand-count [t : i64] [second : bool]) : i64
  (cond
    [(= t type-bool) 2]
    [(float? t)
      (if second
        9
        float-operands)]
    [(= (type-bits t) 64) 12]
    [else 11]))

(define (pair-count [t : i64]) : i64
  (* (operand-count t false) (operand-count t true)))

;; Integer operands: 0, 1, 2, -1, -2, the least signed value (the unsigned
;; sign-bit boundary), its neighbours and three plain patterns. Later variants
;; replace the plain ones. SSE2 compares and multiplies 64-bit lanes by halves:
;; two more operands differ from a small one only in bit 31, or also in bit 32.
(define (int-operand [bits : i64] [k : i64] [variant : i64]) : i64
  (low-bits
    (cond
      [(<= k 2) k]
      [(= k 3) -1]
      [(= k 4) -2]
      [(= k 5) (min-bits bits)]
      [(= k 6) (+ (min-bits bits) 1)]
      [(= k 7) (- (min-bits bits) 1)]
      [(and (= k 10) (= bits 64)) 0x80000001]
      [(= k 11) 0x180000001]
      [(> variant 0)
        (random.draw-value
          (random.next
            (random.draw-state
              (random.next (random.seed (+ (* variant 977) k))))))]
      [(= k 8) 0x5a3c96f01b2d784e]
      [(= k 9) -0x2152411021524111]
      [else 100])
    bits))

;; Shift counts, all in range: a bad count traps, which this family leaves out.
(define (shift-count [bits : i64] [k : i64]) : i64
  (cond
    [(<= k 3) k]
    [(= k 4) (- bits 1)]
    [(= k 5) (- bits 2)]
    [(= k 6) (/ bits 2)]
    [(= k 7) (- (/ bits 2) 1)]
    [(= k 8) (+ (/ bits 2) 1)]
    [(= k 9) 5]
    [else (- bits 3)]))

(define (operand [t : i64] [k : i64] [variant : i64] [counts : bool]) : i64
  (cond
    [(= t type-bool) k]
    [(float? t) (float-operand-bits t k)]
    [counts (shift-count (type-bits t) k)]
    [else (int-operand (type-bits t) k variant)]))

;; The operand index in array `a` or `b` at pair `j`.
(define (pair-operand [t : i64] [j : i64] [second : bool]) : i64
  (let
    [n : i64 (operand-count t true)]
    [p : i64 (% j (pair-count t))]
    (if second
      (% p n)
      (% (+ (/ p n) (* 3 (% p n))) (operand-count t false)))))

;; ---- items ------------------------------------------------------------------
(define op-copy : i64
  0)
(define op-splat : i64
  1)
(define op-load-off : i64
  2)
(define op-store-off : i64
  3)
(define op-add : i64
  10)
(define op-sub : i64
  11)
(define op-mul : i64
  12)
(define op-neg : i64
  13)
(define op-div : i64
  14)
(define op-sqrt : i64
  15)
(define op-add-uniform : i64
  16)

;; Float shapes that lose a NaN, an infinity or a zero's sign if folded:
;; x + 0, x * 0, x - x, (a + b) - b and a * b + a * 4.
(define op-add-zero : i64
  17)
(define op-mul-zero : i64
  18)
(define op-sub-self : i64
  19)
(define op-add-sub : i64
  20)
(define op-mul-sum : i64
  21)
(define op-and : i64
  22)
(define op-or : i64
  23)
(define op-xor : i64
  24)
(define op-shl : i64
  25)
(define op-shr : i64
  26)
(define op-shl-const : i64
  27)
(define op-shr-const : i64
  28)

;; Six comparisons each: = != < <= > >=, stored as bool or choosing a value.
(define op-compare : i64
  30)
(define op-select : i64
  40)
(define op-store-if : i64
  50)
(define op-store-else : i64
  51)
(define op-value-if : i64
  52)
(define op-nested-if : i64
  53)
(define op-if-and : i64
  54)
(define op-if-or : i64
  55)
(define op-if-not : i64
  56)

;; Reads at `i + 1` and writes at `i + 3`.
(define op-if-offset : i64
  57)
(define op-count : i64
  58)

(define (compare-spelling [c : i64]) : String
  (cond
    [(= c 0) "="]
    [(= c 1) "!="]
    [(= c 2) "<"]
    [(= c 3) "<="]
    [(= c 4) ">"]
    [else ">="]))

(define (compare-name [c : i64]) : String
  (cond
    [(= c 0) "eq"]
    [(= c 1) "ne"]
    [(= c 2) "lt"]
    [(= c 3) "le"]
    [(= c 4) "gt"]
    [else "ge"]))

(define (op-name [op : i64]) : String
  (cond
    [(= op op-copy) "copy"]
    [(= op op-splat) "splat"]
    [(= op op-load-off) "load_off"]
    [(= op op-store-off) "store_off"]
    [(= op op-add) "add"]
    [(= op op-sub) "sub"]
    [(= op op-mul) "mul"]
    [(= op op-neg) "neg"]
    [(= op op-div) "div"]
    [(= op op-sqrt) "sqrt"]
    [(= op op-add-uniform) "add_uniform"]
    [(= op op-add-zero) "add_zero"]
    [(= op op-mul-zero) "mul_zero"]
    [(= op op-sub-self) "sub_self"]
    [(= op op-add-sub) "add_sub"]
    [(= op op-mul-sum) "mul_sum"]
    [(= op op-and) "and"]
    [(= op op-or) "or"]
    [(= op op-xor) "xor"]
    [(= op op-shl) "shl"]
    [(= op op-shr) "shr"]
    [(= op op-shl-const) "shl_const"]
    [(= op op-shr-const) "shr_const"]
    [(= op op-store-if) "store_if"]
    [(= op op-store-else) "store_else"]
    [(= op op-value-if) "value_if"]
    [(= op op-nested-if) "nested_if"]
    [(= op op-if-and) "if_and"]
    [(= op op-if-or) "if_or"]
    [(= op op-if-not) "if_not"]
    [(= op op-if-offset) "if_offset"]
    [(>= op op-select)
      (str_cat.str-cat "select_" (compare-name (- op op-select)))]
    [else (str_cat.str-cat "compare_" (compare-name (- op op-compare)))]))

;; The IR operations that prove the item was vectorized; `$T` is the lane type.
;; Bool lanes are bytes, which always move under a mask.
(define (op-witness [op : i64] [t : i64]) : String
  (cond
    [(= t type-bool)
      (cond
        [(= op op-splat) "splat:i8,predicated_store:$T"]
        [(= op op-if-and) "mask_and,predicated_store:$T"]
        [(or (= op op-if-or) (= op op-value-if)) "mask_or,predicated_store:$T"]
        [(= op op-if-not) "mask_not,predicated_store:$T"]
        [else "predicated_load:$T,predicated_store:$T"])]
    [(= op op-splat) "splat:$T,vector_store:$T"]
    [(< op op-add) "vector_load:$T,vector_store:$T"]
    [(or (= op op-add) (= op op-add-uniform)) "vector_add:$T"]
    [(= op op-sub) "vector_sub:$T"]
    [(= op op-mul) "vector_mul:$T"]
    [(= op op-neg) "vector_neg:$T"]
    [(= op op-div) "vector_div:$T"]
    [(= op op-sqrt) "vector_sqrt:$T"]
    [(= op op-add-zero) "vector_add:$T"]
    [(= op op-mul-zero) "vector_mul:$T"]
    [(= op op-sub-self) "vector_sub:$T"]
    [(= op op-add-sub) "vector_add:$T,vector_sub:$T"]
    [(= op op-mul-sum) "vector_mul:$T,vector_add:$T"]
    [(= op op-and) "vector_bit_and:$T"]
    [(= op op-or) "vector_bit_or:$T"]
    [(= op op-xor) "vector_bit_xor:$T"]
    [(or (= op op-shl) (= op op-shl-const)) "vector_shl:$T"]
    [(or (= op op-shr) (= op op-shr-const)) "vector_shr:$T"]
    [(= op op-value-if) "select:$T"]
    [(= op op-if-or) "mask_or,predicated_store:$T"]
    [(= op op-if-not) "mask_not,predicated_store:$T"]
    [(or (= op op-nested-if) (= op op-if-and)) "mask_and,predicated_store:$T"]
    [(>= op op-store-if) "predicated_load:$T,predicated_store:$T"]
    [(>= op op-select)
      (str_cat.str-cat
        "vector_compare_"
        (compare-name (- op op-select))
        ":$T,select:$T")]
    [else
      (str_cat.str-cat "vector_compare_" (compare-name (- op op-compare)) ":$T")]))

(define (masked? [op : i64]) : bool
  (>= op op-store-if))

(define (result-type [op : i64] [t : i64]) : i64
  (if (and (>= op op-compare) (< op op-select))
    type-bool
    t))

(define (in-family? [family : i64] [op : i64] [t : i64]) : bool
  (cond
    [(= family 0) (<= op op-store-off)]
    [(= family 1)
      (and
        (>= op op-add)
        (< op op-and)
        (!= t type-bool)
        (or
          (float? t)
          (and (<= op op-add-uniform) (!= op op-div) (!= op op-sqrt))))]
    [(= family 2) (and (>= op op-and) (<= op op-shr-const) (< t type-f32))]
    [(= family 3)
      (and (>= op op-compare) (< op (+ op-compare 6)) (!= t type-bool))]
    [(= family 4)
      (and (>= op op-select) (< op (+ op-select 6)) (!= t type-bool))]
    [else (and (>= op op-store-if) (<= op op-if-offset))]))

;; ---- model ------------------------------------------------------------------
(define fill-byte : i64
  0x6d6d6d6d6d6d6d6d)

;; What an unwritten element holds. For bool, the value `splat` does not write.
(define (fill-bits [t : i64]) : i64
  (if (= t type-bool)
    0
    (low-bits fill-byte (type-bits t))))

(define (order [t : i64] [a : i64] [b : i64]) : i64
  (let
    [bits : i64 (type-bits t)]
    [x : i64 (sign-extend (order-key t a bits) bits)]
    [y : i64 (sign-extend (order-key t b bits) bits)]
    (cond [(< x y) -1] [(> x y) 1] [else 0])))

(define (order-key [t : i64] [x : i64] [bits : i64]) : i64
  (if (signed? t)
    x
    (bit-xor x (min-bits bits))))

(define (compare-holds? [c : i64] [ord : i64]) : bool
  (cond
    [(= ord 2) (= c 1)]
    [(= c 0) (= ord 0)]
    [(= c 1) (!= ord 0)]
    [(= c 2) (< ord 0)]
    [(= c 3) (<= ord 0)]
    [(= c 4) (> ord 0)]
    [else (>= ord 0)]))

;; A copied NaN stays a NaN; SPEC does not say which.
(define (copied [t : i64] [k : i64] [x : i64]) : i64
  (if (and (float? t) (<= k 1))
    (any-nan t)
    x))

;; The result of lane pair `j`; `picked` is the lane's selector.
(define (expected
  [op : i64]
  [t : i64]
  [j : i64]
  [picked : bool]
  [variant : i64]) : i64
  (let
    [counts : bool (or (= op op-shl) (= op op-shr))]
    [bits : i64 (type-bits t)]
    [ka : i64 (pair-operand t j false)]
    [kb : i64 (pair-operand t j true)]
    [a : i64 (operand t ka variant false)]
    [b : i64 (operand t kb variant counts)]
    [ca : i64 (copied t ka a)]
    [cb : i64 (copied t kb b)]
    [ord : i64
      (if (float? t)
        (float-order (float-operand ka) (float-operand kb))
        (order t a b))]
    [none : i64 (fill-bits t)]
    (cond
      [(or (= op op-copy) (= op op-store-off)) ca]
      [(= op op-splat)
        (copied t 5 (operand t (uniform-operand t) variant false))]
      [(or (= op op-load-off) (and picked (= op op-if-offset)))
        (let
          [k : i64 (pair-operand t (+ j 1) false)]
          (copied t k (operand t k variant false)))]
      [(= op op-neg)
        (if (float? t)
          (bit-xor a (min-bits bits))
          (low-bits (neg a) bits))]
      [(and (< op op-and) (float? t))
        (let
          [x : Float (float-operand ka)]
          [y : Float (float-operand kb)]
          (float-bits
            t
            (cond
              [(= op op-add) (float-add x y)]
              [(= op op-sub) (float-add x (float-neg y))]
              [(= op op-mul) (float-mul x y)]
              [(= op op-div) (float-div x y)]
              [(= op op-sqrt) (float-sqrt x)]
              [(= op op-add-zero) (float-add x (Fin false 0))]
              [(= op op-mul-zero) (float-mul x (Fin false 0))]
              [(= op op-sub-self) (float-add x (float-neg x))]
              [(= op op-add-sub) (float-add (float-add x y) (float-neg y))]
              [(= op op-mul-sum)
                (float-add (float-mul x y) (float-mul x (Fin false 1024)))]
              [else (float-add x (float-operand (uniform-operand t)))])))]
      [(= op op-add) (low-bits (+ a b) bits)]
      [(= op op-sub) (low-bits (- a b) bits)]
      [(= op op-mul) (low-bits (* a b) bits)]
      [(= op op-add-uniform)
        (low-bits (+ a (operand t (uniform-operand t) variant false)) bits)]
      [(= op op-and) (bit-and a b)]
      [(= op op-or) (bit-or a b)]
      [(= op op-xor) (bit-xor a b)]
      [(= op op-shl) (low-bits (shl a b) bits)]
      [(= op op-shl-const) (low-bits (shl a 3) bits)]
      [(= op op-shr) (shift-right t a b)]
      [(= op op-shr-const) (shift-right t a 3)]
      [(< op op-select)
        (if (compare-holds? (- op op-compare) ord)
          1
          0)]
      [(< op op-store-if)
        (if (compare-holds? (- op op-select) ord)
          ca
          cb)]
      [(= op op-if-offset) none]
      [(= op op-store-if)
        (if picked
          ca
          none)]
      [(or (= op op-store-else) (= op op-value-if))
        (if picked
          ca
          cb)]
      [(= op op-nested-if) (cond [(not picked) cb] [(= ord 0) ca] [else none])]
      [(= op op-if-and)
        (if (and picked (= ord 0))
          ca
          none)]
      [(= op op-if-or)
        (if (or picked (= ord 0))
          ca
          none)]
      [else
        (if picked
          none
          ca)])))

;; The operand every uniform is: the least integer, a negative zero, or true.
(define (uniform-operand [t : i64]) : i64
  (if (= t type-bool)
    1
    5))

(define (shift-right [t : i64] [a : i64] [count : i64]) : i64
  (let
    [bits : i64 (type-bits t)]
    (cond
      [(signed? t) (low-bits (shr (sign-extend a bits) count) bits)]
      [(= count 0) a]
      [else (bit-and (shr a count) (- (shl 1 (- 64 count)) 1))])))

;; ---- program text -----------------------------------------------------------
(define (hex-digit [v : i64]) : String
  (string.substring "0123456789abcdef" v 1))

(define (hex [value : i64] [digits : i64]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    [at : i64 (* 4 (- digits 1))]
    (while (>= at 0)
      (text_buf.append! out (hex-digit (bit-and (shr value at) 15)))
      (-= at 4))
    (text_buf.render out)))

(define (hex-digits [t : i64]) : i64
  (/ (type-bits t) 4))

(define (subst [text : String] [old : (& str)] [new : (& str)]) : String
  (let
    [out : String text]
    (while (string.contains (& out) old)
      (set! out (string.replace out (string.copy old) (string.copy new))))
    out))

;; `text` with the type `t` for each `name` and its other spellings, which start
;; with `prefix`, filled in.
(define (fill-type
  [text : String]
  [prefix : (& str)]
  [name : (& str)]
  [t : i64]) : String
  (let
    [out : String text]
    [k : i64 0]
    (while (< k 7)
      (let
        [key : String
          (cond
            [(= k 0) "FROM"]
            [(= k 1) "TO"]
            [(= k 2) "ONE"]
            [(= k 3) "NAN"]
            [(= k 4) "FILL"]
            [(= k 5) "DIGITS"]
            [else "LANE"])]
        [value : String
          (cond
            [(= k 0)
              (cond
                [(= t type-f32) "(math.f32-from-bits (cast v : u32))"]
                [(= t type-f64) "(math.f64-from-bits (cast v : u64))"]
                [(= t type-bool) "(!= v 0)"]
                [else (str_cat.str-cat "(cast v : " (type-name t) ")")])]
            [(= k 1)
              (cond
                [(= t type-f32) "(cast (math.f32-to-bits x) : i64)"]
                [(= t type-f64) "(cast (math.f64-to-bits x) : i64)"]
                [(= t type-bool) "(if x 1 0)"]
                [else
                  (str_cat.str-cat
                    "(cast (cast x : "
                    (type-name (bit-or t 1))
                    ") : i64)")])]
            [(= k 2)
              (cond
                [(= t type-f32) "0x3f800000"]
                [(= t type-f64) "0x3ff0000000000000"]
                [else "1"])]
            [(= k 3)
              (string.int->string
                (if (float? t)
                  (any-nan t)
                  0))]
            [(= k 4) (string.int->string (fill-bits t))]
            [(= k 5) (string.int->string (hex-digits t))]
            [else (string.int->string (/ (type-bits t) 8))])]
        (set!
          out
          (subst out (& (str_cat.str-cat (string.copy prefix) key)) (& value)))
        (+= k 1)))
    (subst out name (& (type-name t)))))

;; `text` for the lane type `t` and the result type `r`.
(define (for-types [text : String] [t : i64] [r : i64]) : String
  (fill-type (fill-type text "$R" "$R" r) "$" "$T" t))

;; Everything about the check that no lane type changes. Values are bit patterns.
(define prologue : String
  "(import stdlib.io)
(import stdlib.iterator)
(import stdlib.math)
(import stdlib.string)
;; Value `j` of `text`, which holds one number of `digits` hex digits per lane pair and repeats.
(define (word [text : (& str)] [digits : i64] [j : i64]) (:cold) : i64
  (let [at : i64 (* (% j (/ (string.string-length text) digits)) digits)] [v : i64 0]
    (for [k (iterator.range at (+ at digits))]
      (let [c : i64 (cast (string.string-ref text k) : i64)]
        (set! v (bit-or (shl v 4) (if (< c 97) (- c 48) (- c 87))))))
    v))
;; Whether mask pattern `p` selects lane `j`: none, all, or a mix.
(define (picks? [p : i64] [j : i64]) (:cold) : bool
  (cond [(= p 0) false] [(= p 1) true] [else (= (% (+ (* j 5) (/ j 3)) 2) 0)]))
;; Lengths around all three vector widths for `lane` bytes, then a long one.
(define (length-at [k : i64] [lane : i64]) (:cold) : i64
  (cond [(< k 2) k] [(= k 11) 150]
    [else (+ (/ (shl 16 (/ (- k 2) 3)) lane) (- (% (- k 2) 3) 1))]))
;; Whether `x` is some NaN of the type whose NaN is `nan`, 0 for a type without one.
(define (nan? [x : i64] [nan : i64]) (:cold) : bool
  (cond [(= nan 0) false]
    [(= nan 2143289344) (> (bit-and x 0x7fffffff) 0x7f800000)]
    [else (> (bit-and x 0x7fffffffffffffff) 0x7ff0000000000000)]))
;; Elements of `o` that differ from `w1` (selected lanes), `w0` (the others) or, outside the
;; range the kernel owns, from the fill.
(define (wrong [id : (& id str)] [side : i64] [n : i64] [first : i64] [p : i64] [fill : i64]
    [nan : i64] [o : (& (Slice i64))] [w0 : (& (Slice i64))] [w1 : (& (Slice i64))]) (:cold) : i64
  (let [bad : i64 0]
    (for [e (iterator.range 0 (array-length o))]
      (let [j : i64 (- e first)] [x : i64 (array-ref o e)]
        [w : i64 (cond [(or (< j 0) (>= j n)) fill] [(picks? p j) (array-ref w1 j)] [else (array-ref w0 j)])]
        (unless (or (= x w) (and (= w nan) (nan? x nan)))
          (when (= bad 0)
            (io.print-format \"wrong {} {} length={} mask={} lane={} got={} want={}\\n\"
              id (if (= side 0) \"foreach\" \"loop\") n p j x w))
          (+= bad 1))))
    bad))
(define (finish [id : (& id str)] [bad : i64]) (:cold) : unit
  (when (= bad 0) (io.print-format \"ok {}\\n\" id)))
")

;; One driver per lane type `$T` and result type `$R`. It only converts and
;; calls: each line here is compiled once per type.
(define driver-text : String
  "
(define (run_$T_$R! [id : (& id str)]
    [foreach-kernel : (-> (&mut (Slice $R)) (& (Slice $T)) (& (Slice $T)) (& (Slice $T)) i64 $T unit)]
    [loop-kernel : (-> (&mut (Slice $R)) (& (Slice $T)) (& (Slice $T)) (& (Slice $T)) i64 $T unit)]
    [text-b : (& str)] [text-w0 : (& str)] [text-w1 : (& str)] [p0 : i64] [first : i64]) (:cold) : unit
  (let [a (make-array $T 160)] [b (make-array $T 160)] [c (make-array $T 160)] [o (make-array $R 180)]
    [w0 (make-array i64 160)] [w1 (make-array i64 160)] [got (make-array i64 180)] [bad : i64 0]
    (for [j (iterator.range 0 160)]
      (let [v : i64 (word text_a_$T $DIGITS j)] (set! (array-ref a j) $FROM))
      (let [v : i64 (word text-b $DIGITS j)] (set! (array-ref b j) $FROM))
      (set! (array-ref w0 j) (word text-w0 $RDIGITS j))
      (set! (array-ref w1 j) (word text-w1 $RDIGITS j)))
    (for [p (iterator.range p0 3)]
      (for [j (iterator.range 0 160)]
        (let [v : i64 (if (picks? p j) $ONE 0)] (set! (array-ref c j) $FROM)))
      (for [run (iterator.range 0 24)]
        (let [side : i64 (% run 2)] [n : i64 (length-at (/ run 2) $LANE)]
          (let [v : i64 $RFILL] (for [j (iterator.range 0 180)] (set! (array-ref o j) $RFROM)))
          (if (= side 0)
            (foreach-kernel (slice-mut-view o 8 164) (& a) (& b) (& c) n (array-ref b 5))
            (loop-kernel (slice-mut-view o 8 164) (& a) (& b) (& c) n (array-ref b 5)))
          (for [j (iterator.range 0 180)]
            (let [x : $R (array-ref o j)] (set! (array-ref got j) $RTO)))
          (+= bad (wrong id side n first p $RFILL $RNAN (& got) (& w0) (& w1))))))
    (finish id bad)))
")

;; The kernel body over `i`, reading `a`, `b`, the selectors `s` and `u`.
(define (kernel-body [op : i64] [t : i64]) : String
  (let
    [picked : String
      (cond
        [(= t type-bool) "(array-ref s i)"]
        [(float? t) "(= (array-ref s i) 1.0)"]
        [else "(= (array-ref s i) 1)"])]
    [text : String
      (cond
        [(= op op-copy) "(set! $O $A)"]
        [(= op op-splat) "(set! $O u)"]
        [(= op op-load-off) "(set! $O (array-ref a (+ i 1)))"]
        [(= op op-store-off) "(set! (array-ref o (+ i 3)) $A)"]
        [(= op op-add) "(set! $O (+ $A $B))"]
        [(= op op-sub) "(set! $O (- $A $B))"]
        [(= op op-mul) "(set! $O (* $A $B))"]
        [(= op op-neg) "(set! $O (neg $A))"]
        [(= op op-div) "(set! $O (/ $A $B))"]
        [(= op op-sqrt) "(set! $O (math.sqrt $A))"]
        [(= op op-add-uniform) "(set! $O (+ $A u))"]
        [(= op op-add-zero) "(set! $O (+ $A 0.0))"]
        [(= op op-mul-zero) "(set! $O (* $A 0.0))"]
        [(= op op-sub-self) "(set! $O (- $A $A))"]
        [(= op op-add-sub) "(set! $O (- (+ $A $B) $B))"]
        [(= op op-mul-sum) "(set! $O (+ (* $A $B) (* $A 4.0)))"]
        [(= op op-and) "(set! $O (bit-and $A $B))"]
        [(= op op-or) "(set! $O (bit-or $A $B))"]
        [(= op op-xor) "(set! $O (bit-xor $A $B))"]
        [(= op op-shl) "(set! $O (shl $A $B))"]
        [(= op op-shr) "(set! $O (shr $A $B))"]
        [(= op op-shl-const) "(set! $O (shl $A 3))"]
        [(= op op-shr-const) "(set! $O (shr $A 3))"]
        [(< op op-select) "(set! $O ($C $A $B))"]
        [(< op op-store-if) "(set! $O (if ($C $A $B) $A $B))"]
        [(= op op-store-if) "(when $S (set! $O $A))"]
        [(= op op-store-else) "(if $S (set! $O $A) (set! $O $B))"]
        [(= op op-value-if) "(set! $O (if $S $A $B))"]
        [(= op op-nested-if)
          "(if $S (when (= $A $B) (set! $O $A)) (set! $O $B))"]
        [(= op op-if-and) "(when (and $S (= $A $B)) (set! $O $A))"]
        [(= op op-if-or) "(when (or $S (= $A $B)) (set! $O $A))"]
        [(= op op-if-not) "(when (not $S) (set! $O $A))"]
        [else "(when $S (set! (array-ref o (+ i 3)) (array-ref a (+ i 1))))"])]
    [compare : i64
      (cond
        [(and (>= op op-select) (< op op-store-if)) (- op op-select)]
        [(and (>= op op-compare) (< op op-select)) (- op op-compare)]
        [else 0])]
    (set! text (subst text "$S" (& picked)))
    (set! text (subst text "$C" (& (compare-spelling compare))))
    (set! text (subst text "$O" "(array-ref o i)"))
    (set! text (subst text "$A" "(array-ref a i)"))
    (subst text "$B" "(array-ref b i)")))

;; One item: the kernel `v_` and its scalar loop `s_`, and the call that checks
;; them.
(define item-text : String
  "
(define (v_$ID [o : (&mut (Slice $R))] [a : (& (Slice $T))] [b : (& (Slice $T))] [s : (& (Slice $T))] [n : i64] [u : $T]) (:cold) : unit
  (foreach ([i : i64 0 n]) $BODY))
(define (s_$ID [o : (&mut (Slice $R))] [a : (& (Slice $T))] [b : (& (Slice $T))] [s : (& (Slice $T))] [n : i64] [u : $T]) (:cold) : unit
  (let [i : i64 0] (while (< i n) $BODY (+= i 1))))
")
(define check-text : String
  "  (run_$T_$R! \"$ID\" v_$ID s_$ID $TEXTB \"$W0\" \"$W1\" $P0 $FIRST)
")

(define (operand-text [t : i64] [second : bool] [counts : bool] [variant : i64]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    [j : i64 0]
    (while (< j (pair-count t))
      (text_buf.append!
        out
        (hex
          (operand t (pair-operand t j second) variant counts)
          (hex-digits t)))
      (+= j 1))
    (text_buf.render out)))

(define (expected-text
  [op : i64]
  [t : i64]
  [picked : bool]
  [variant : i64]
  [wrong : bool]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    [r : i64 (result-type op t)]
    [j : i64 0]
    (while (< j (pair-count t))
      (let
        [value : i64 (expected op t j picked variant)]
        (text_buf.append!
          out
          (hex
            (if (and wrong (= j 7))
              (bit-xor value 1)
              value)
            (hex-digits r))))
      (+= j 1))
    (text_buf.render out)))

(define (item-id [op : i64] [t : i64]) : String
  (str_cat.str-cat (op-name op) "_" (type-name t)))

(define (item-source [op : i64] [t : i64]) : String
  (for-types
    (subst
      (subst (string.copy (& item-text)) "$BODY" (& (kernel-body op t)))
      "$ID"
      (& (item-id op t)))
    t
    (result-type op t)))

(define (item-check [op : i64] [t : i64] [variant : i64] [wrong : bool]) : String
  (let
    [counts : bool (or (= op op-shl) (= op op-shr))]
    [text : String (string.copy (& check-text))]
    (set! text (subst text "$W0" (& (expected-text op t false variant wrong))))
    (set! text (subst text "$W1" (& (expected-text op t true variant wrong))))
    (set!
      text
      (subst
        text
        "$TEXTB"
        (if counts
          "text_counts_$T"
          "text_b_$T")))
    (set!
      text
      (subst
        text
        "$P0"
        (if (masked? op)
          "0"
          "2")))
    (set!
      text
      (subst
        text
        "$FIRST"
        (if (or (= op op-store-off) (= op op-if-offset))
          "11"
          "8")))
    (set! text (subst text "$ID" (& (item-id op t))))
    (for-types text t (result-type op t))))

(define (chosen? [family : i64] [op : i64] [t : i64] [chosen : (& str)]) : bool
  (and
    (in-family? family op t)
    (or
      (= (string.string-length chosen) 0)
      (string.contains chosen (& (str_cat.str-cat " " (item-id op t) " "))))))

;; Whether a chosen item reads or writes lanes of type `t`.
(define (type-used? [family : i64] [t : i64] [chosen : (& str)]) : bool
  (let
    [op : i64 0]
    [used : bool false]
    (while (< op op-count)
      (when (chosen? family op t chosen) (set! used true))
      (+= op 1))
    used))

;; The ids of `chosen` that program `seed` has.
(define (chosen-ids [seed : i64] [chosen : (& str)]) : svec.Vec
  (let
    [ids : svec.Vec (svec.new)]
    [t : i64 0]
    (while (<= t type-bool)
      (let
        [op : i64 0]
        (while (< op op-count)
          (when
            (chosen? (% seed family-count) op t chosen)
            (svec.push-ref! (&mut ids) (item-id op t)))
          (+= op 1)))
      (+= t 1))
    ids))

;; Every program of the campaign: seed modulo the families, and a later variant
;; of the integer operands for each further round. `mutation` is the driver's
;; negative control: `wrong` breaks one expected value, `drop` one kernel.
;; Only items whose id is one of the words of `chosen` are generated, unless
;; `chosen` is empty.
(define (generate [seed : i64] [mutation : (& str)] [chosen : (& str)]) : Program
  (let
    [family : i64 (% seed family-count)]
    [variant : i64 (/ seed family-count)]
    [body : text_buf.TextBuf (text_buf.empty)]
    [calls : text_buf.TextBuf (text_buf.empty)]
    [items : text_buf.TextBuf (text_buf.empty)]
    [expect : text_buf.TextBuf (text_buf.empty)]
    [count : i64 0]
    [t : i64 0]
    (text_buf.append! body (string.copy (& prologue)))
    (while (<= t type-bool)
      (when
        (type-used? family t chosen)
        (text_buf.append!
          body
          (for-types
            (string.copy (& driver-text))
            t
            (if (= family 3)
              type-bool
              t)))
        (let
          [name : String (type-name t)]
          [k : i64 0]
          (while (< k 3)
            (text_buf.append!
              body
              (str_cat.str-cat
                "(define text_"
                (cond [(= k 0) "a_"] [(= k 1) "b_"] [else "counts_"])
                (string.copy (& name))
                " : String \""
                (operand-text t (> k 0) (= k 2) variant)
                "\")\n"))
            (+= k 1))))
      (+= t 1))
    (set! t 0)
    (while (<= t type-bool)
      (let
        [op : i64 0]
        (while (< op op-count)
          (when
            (chosen? family op t chosen)
            (let
              [id : String (item-id op t)]
              [first? : bool (= count 0)]
              (+= count 1)
              (text_buf.append!
                items
                (str_cat.str-cat
                  (string.copy (& id))
                  "\t"
                  (string.int->string (/ (type-bits t) 8))
                  "\t"
                  (subst (op-witness op t) "$T" (& (type-name t)))
                  "\n"))
              (text_buf.append!
                expect
                (str_cat.str-cat "ok " (string.copy (& id)) "\n"))
              (unless
                (and first? (string.eq mutation "drop"))
                (text_buf.append! body (item-source op t))
                (text_buf.append!
                  calls
                  (item-check
                    op
                    t
                    variant
                    (and first? (string.eq mutation "wrong")))))))
          (+= op 1)))
      (+= t 1))
    (let
      [total : String (string.int->string count)]
      (text_buf.append!
        body
        (str_cat.str-cat
          "(define (main) : i64\n"
          (text_buf.render calls)
          "  (io.print-format \"out="
          (string.copy (& total))
          "\\n\")\n  0)\n"))
      (text_buf.append! expect (str_cat.str-cat "out=" total "\n")))
    (Program
      (str_cat.str-cat "vector." (family-name family))
      (text_buf.render body)
      (text_buf.render expect)
      (text_buf.render items))))