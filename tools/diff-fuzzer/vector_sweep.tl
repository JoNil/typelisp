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
(import stdlib.io)
(import stdlib.iterator)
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
  13)

(define (family-name [family : i64]) : String
  (cond
    [(= family 0) "memory"]
    [(= family 1) "arith"]
    [(= family 2) "bits"]
    [(= family 3) "compare"]
    [(= family 4) "select"]
    [(= family 5) "mask"]
    [(= family 6) "call"]
    [(= family 7) "lane"]
    [(= family 8) "maskreduce"]
    [(= family 9) "fold"]
    [(= family 10) "gather"]
    [(= family 11) "shuffle"]
    [else "domain"]))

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
  (if (= t type-bool)
    160
    (* (operand-count t false) (operand-count t true))))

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

;; The operand index in array `a` or `b` at pair `j`. The bools follow no short
;; period: with one, exchanged halves of a vector would not show.
(define (pair-operand [t : i64] [j : i64] [second : bool]) : i64
  (let
    [n : i64 (operand-count t true)]
    [p : i64 (% j (pair-count t))]
    (cond
      [(and (= t type-bool) second) (% (/ (* p (+ p 3)) 7) 2)]
      [(= t type-bool) (% (/ (* p (+ (* 5 p) 1)) 11) 2)]
      [second (% p n)]
      [else (% (+ (/ p n) (* 3 (% p n))) (operand-count t false))])))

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

;; Calls of helpers too large to inline, through the private SPMD ABI.
;; Varying and uniform arguments, a call under a mask and in both arms:
(define op-call : i64
  60)
(define op-call-uniform : i64
  61)
(define op-call-if : i64
  62)
(define op-call-else : i64
  63)

;; A helper that compares, one that returns a mask, one that stores:
(define op-call-pick : i64
  64)
(define op-call-bool : i64
  65)
(define op-call-store : i64
  66)

;; Values and a mask live across the call, a call of a call's result, a call in
;; a helper's tail, and one with the helper's own values live across it:
(define op-call-live : i64
  67)
(define op-call-twice : i64
  68)
(define op-call-tail : i64
  69)
(define op-call-nested : i64
  70)

;; Arguments on the stack: ten uniform ones, eight varying ones (all AVX-512
;; passes) and nine, three masks and six (one too many for AVX-512).
(define op-call-uniforms : i64
  71)
(define op-call-varying8 : i64
  72)
(define op-call-varying9 : i64
  73)
(define op-call-masks3 : i64
  74)
(define op-call-masks6 : i64
  75)

;; A left operand live across the call:
(define op-call-across : i64
  76)
(define op-count : i64
  (+ op-form form-count))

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
    [(>= op op-form)
      (let
        [f : Form (form-of op)]
        (string.copy (& f.name)))]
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
    [(= op op-call) "call"]
    [(= op op-call-uniform) "call_uniform"]
    [(= op op-call-if) "call_if"]
    [(= op op-call-else) "call_else"]
    [(= op op-call-pick) "call_pick"]
    [(= op op-call-bool) "call_bool"]
    [(= op op-call-store) "call_store"]
    [(= op op-call-live) "call_live"]
    [(= op op-call-twice) "call_twice"]
    [(= op op-call-tail) "call_tail"]
    [(= op op-call-nested) "call_nested"]
    [(= op op-call-uniforms) "call_uniforms"]
    [(= op op-call-varying8) "call_varying8"]
    [(= op op-call-varying9) "call_varying9"]
    [(= op op-call-masks3) "call_masks3"]
    [(= op op-call-masks6) "call_masks6"]
    [(= op op-call-across) "call_across"]
    [(and (>= op op-select) (< op (+ op-select 6)))
      (str_cat.str-cat "select_" (compare-name (- op op-select)))]
    [(and (>= op op-compare) (< op (+ op-compare 6)))
      (str_cat.str-cat "compare_" (compare-name (- op op-compare)))]
    [else (io.panic "vector sweep: a family has an unused op number")]))

;; The IR operations that prove the item was vectorized; `$T` is the lane type.
;; Bool lanes are bytes, which always move under a mask.
(define (op-witness [op : i64] [t : i64]) : String
  (cond
    [(>= op op-form)
      (let
        [f : Form (form-of op)]
        [text : String
          (subst
            (string.copy (& f.witness))
            "$M"
            (& (type-name (* 2 (type-log (type-bits t))))))]
        ;; Bools are loaded and stored under a mask.
        (when
          (= t type-bool)
          (set! text (subst text "vector_load" "predicated_load"))
          (set! text (subst text "vector_store" "predicated_store")))
        text)]
    [(>= op op-call) "spmd_call"]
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
  (cond
    [(>= op op-form)
      (let
        [f : Form (form-of op)]
        (form-result (& f) t))]
    [(or (= op op-call-bool) (and (>= op op-compare) (< op op-select)))
      type-bool]
    [else t]))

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
    [(= family 5) (and (>= op op-store-if) (<= op op-if-offset))]
    ;; Signed and unsigned lanes cross a call alike.
    [(= family 6)
      (and (>= op op-call) (<= op op-call-across) (or (float? t) (signed? t)))]
    [(< op op-form) false]
    [else
      (let
        [f : Form (form-of op)]
        (and
          (= f.family family)
          (string.contains
            (& f.types)
            (& (str_cat.str-cat " " (type-name t) " ")))))]))

;; 0 to 3 for lanes of 8 to 64 bits.
(define (type-log [bits : i64]) : i64
  (cond [(= bits 8) 0] [(= bits 16) 1] [(= bits 32) 2] [else 3]))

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

;; Read a float back from its bits: exact, for every value the model makes.
(define (float-of [t : i64] [x : i64]) : Float
  (let
    [frac : i64
      (if (= t type-f64)
        52
        23)]
    [top : i64 (- (type-bits t) 1)]
    [minus : bool (= (bit-and (shr x top) 1) 1)]
    [mant : i64 (low-bits x frac)]
    [exp : i64 (low-bits (shr x frac) (- top frac))]
    [bias : i64 (- (shl 1 (- (- top frac) 1)) 1)]
    (cond
      [(and (= exp (+ (* 2 bias) 1)) (!= mant 0)) (Nan)]
      [(= exp (+ (* 2 bias) 1)) (Inf minus)]
      [(= exp 0) (Fin minus 0)]
      [else (Fin minus (shr (+ mant (shl 1 frac)) (- (- frac 8) (- exp bias))))])))

(define (add-bits [t : i64] [a : i64] [b : i64]) : i64
  (if (float? t)
    (float-bits t (float-add (float-of t a) (float-of t b)))
    (low-bits (+ a b) (type-bits t))))

(define (sub-bits [t : i64] [a : i64] [b : i64]) : i64
  (if (float? t)
    (float-bits t (float-add (float-of t a) (float-neg (float-of t b))))
    (low-bits (- a b) (type-bits t))))

(define (order-bits [t : i64] [a : i64] [b : i64]) : i64
  (if (float? t)
    (float-order (float-of t a) (float-of t b))
    (order t a b)))

(define (small-bits [t : i64] [n : i64]) : i64
  (if (float? t)
    (float-bits t (Fin false (* n 256)))
    n))

;; What the helper `h` of most call items returns.
(define (sum-bits [t : i64] [x : i64] [y : i64]) : i64
  (let
    [a : i64 (add-bits t (add-bits t x y) y)]
    (add-bits t (add-bits t (add-bits t (add-bits t a x) x) y) x)))

;; 3 * acc - x, or 2 * acc - x for floats, which stay exact: a chain of these
;; weighs every argument differently, so two swapped ones show. Powers of 2
;; would weigh the first arguments of a long chain 0 in a narrow integer.
(define (weigh [t : i64] [acc : i64] [x : i64]) : i64
  (let
    [twice : i64 (add-bits t acc acc)]
    (sub-bits
      t
      (if (float? t)
        twice
        (add-bits t twice acc))
      x)))

(define (expected-call
  [op : i64]
  [t : i64]
  [a : i64]
  [b : i64]
  [u : i64]
  [picked : bool]) : i64
  (let
    [ab : i64 (order-bits t a b)]
    [au : i64 (order-bits t a u)]
    [bu : i64 (order-bits t b u)]
    [none : i64 (fill-bits t)]
    (cond
      [(= op op-call) (sum-bits t a b)]
      [(= op op-call-uniform) (sum-bits t a u)]
      [(or (= op op-call-if) (= op op-call-store))
        (if picked
          (sum-bits t a b)
          none)]
      [(= op op-call-else)
        (if picked
          (sum-bits t a b)
          (sum-bits t b a))]
      [(= op op-call-pick)
        (cond
          [(and (= ab -1) (= au 0)) b]
          [(and (= ab -1) (= bu 0)) u]
          [(= ab -1) a]
          [(= bu 0) a]
          [(!= au 0) (add-bits t b b)]
          [else u])]
      [(= op op-call-bool)
        (if (cond [(= ab -1) (= au 0)] [(= bu 0) (!= au 0)] [else (!= ab 0)])
          1
          0)]
      [(= op op-call-live)
        (if (= ab 0)
          (add-bits t (sum-bits t a b) a)
          (sub-bits t (sum-bits t a b) b))]
      [(= op op-call-across) (sub-bits t (add-bits t a (sum-bits t a b)) b)]
      [(= op op-call-twice) (sum-bits t (sum-bits t a b) b)]
      [(or (= op op-call-tail) (= op op-call-nested))
        (let
          [z : i64
            (add-bits t (add-bits t (add-bits t (add-bits t a b) b) b) b)]
          (if (= op op-call-tail)
            (sum-bits t b z)
            (sub-bits t (sum-bits t a b) z)))]
      [(= op op-call-uniforms)
        (let
          [acc : i64 (weigh t a u)]
          [k : i64 1]
          (while (<= k 9)
            (set! acc (weigh t acc (small-bits t k)))
            (+= k 1))
          (weigh t acc b))]
      [(or (= op op-call-varying8) (= op op-call-varying9))
        (let
          [acc : i64 (weigh t a b)]
          (set! acc (weigh t acc (add-bits t a b)))
          (set! acc (weigh t acc (sub-bits t a b)))
          (set! acc (weigh t acc (add-bits t a u)))
          (set! acc (weigh t acc (sub-bits t b u)))
          (set! acc (weigh t acc (add-bits t b b)))
          (set! acc (weigh t acc (sub-bits t u a)))
          (if (= op op-call-varying9)
            (weigh t acc (sub-bits t b a))
            acc))]
      [else
        (let
          [acc : i64 (either picked a b)]
          (set! acc (weigh t acc (either (= ab 0) a b)))
          (set! acc (weigh t acc (either (= au 0) a b)))
          (when
            (= op op-call-masks6)
            (set! acc (weigh t acc (either (= bu 0) a b)))
            (set! acc (weigh t acc (either (= ab -1) a b)))
            (set! acc (weigh t acc (either (= au -1) a b))))
          acc)])))

(define (either [c : bool] [x : i64] [y : i64]) : i64
  (if c
    x
    y))

;; A NaN that only moved is any NaN.
(define (moved [t : i64] [r : i64] [x : i64]) : i64
  (let
    [inf : i64 (float-bits t (Inf false))]
    (if (and
      (float? r)
      (float? t)
      (> (bit-and x (- (min-bits (type-bits t)) 1)) inf))
      (any-nan t)
      x)))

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
      [(>= op op-call)
        (moved
          t
          (result-type op t)
          (expected-call
            op
            t
            a
            b
            (operand t (uniform-operand op t) variant false)
            picked))]
      [(or (= op op-copy) (= op op-store-off)) ca]
      [(= op op-splat) (operand t (uniform-operand op t) variant false)]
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
              [else (float-add x (float-operand (uniform-operand op t)))])))]
      [(= op op-add) (low-bits (+ a b) bits)]
      [(= op op-sub) (low-bits (- a b) bits)]
      [(= op op-mul) (low-bits (* a b) bits)]
      [(= op op-add-uniform)
        (low-bits (+ a (operand t (uniform-operand op t) variant false)) bits)]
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

;; The operand every uniform is, and its index in array `b`: the least integer
;; but one, a negative zero (1.0 in calls), or true. With the least integer or a
;; zero, `x + u` and `x - u` are the same.
(define (uniform-operand [op : i64] [t : i64]) : i64
  (if (= t type-bool)
    1
    (uniform-at (and (>= op op-call) (< op op-form)) t)))

(define (uniform-at [call : bool] [t : i64]) : i64
  (if (or (= t type-bool) (and (float? t) (not call)))
    5
    6))

(define (shift-right [t : i64] [a : i64] [count : i64]) : i64
  (let
    [bits : i64 (type-bits t)]
    (cond
      [(signed? t) (low-bits (shr (sign-extend a bits) count) bits)]
      [(= count 0) a]
      [else (bit-and (shr a count) (- (shl 1 (- 64 count)) 1))])))

;; ---- gang forms -------------------------------------------------------------
;; The forms whose result depends on more than one pair of operands: on the
;; index, the gang, the length or other elements. Ops from `op-form` on index
;; this table.
(define op-form : i64
  100)

(defstruct Form
  (family i64)
  (name String)
  ;; The lane types, and the IR operations as in `op-witness`.
  (types String)
  (witness String)
  ;; `each` is a `foreach`, `grid` a rank-2 one, `fold` an `spmd-reduce` from
  ;; `q` on, `fold0` one from 0 on, `scan` an `spmd-scan`; `bound` is a
  ;; `foreach` from `q` on, and `rows` a whole kernel that runs `q` rows.
  (kind String)
  ;; `sum`, `min`, `max`, `all` or `any`, for a fold or a scan.
  (operator String)
  ;; What array `a` holds: see `form-data`.
  (data i64)
  ;; Runs with no, all and some selectors `s` set.
  (masked bool)
  ;; The result at a position depends on the length too.
  (per-length bool)
  (body String)
  ;; The scalar loop's body, where the lane identity in `body` is not all that
  ;; differs.
  (twin String))

(define (types-int) : String
  " i8 u8 i16 u16 i32 u32 i64 u64 ")

(define (types-number) : String
  " i8 u8 i16 u16 i32 u32 i64 u64 f32 f64 ")

(define (types-all) : String
  " i8 u8 i16 u16 i32 u32 i64 u64 f32 f64 bool ")

;; One type for each lane width and register class.
(define (types-kind) : String
  " i8 i16 i32 i64 f32 f64 ")

(define (types-kind-bool) : String
  " i8 i16 i32 i64 f32 f64 bool ")

;; Lanes a shuffle and a gather take, lanes a sum takes and lanes min, max and
;; the scans take.
(define (types-wide) : String
  " i32 u32 i64 u64 f32 f64 ")

(define (types-sum) : String
  " i32 i64 f32 f64 ")

(define (types-order) : String
  " i32 i64 ")

(define data-operands : i64
  0)

;; Distinct finite numbers, those with both infinities, with a NaN, and only
;; negative zeros.
(define data-spread : i64
  1)
(define data-infinite : i64
  2)
(define data-nan : i64
  3)
(define data-negative-zero : i64
  4)

;; Numbers from 0 to 125, which a loop can count down.
(define data-steps : i64
  5)

;; For a prefix minimum or maximum: every ninth number, from element 3 on, is a
;; new one, up to the least or greatest integer, and the others never are. So
;; each lane of up to 16 once decides alone for the lanes after it.
(define data-falling : i64
  6)
(define data-rising : i64
  7)

;; Equal to array `b` in one element only, which `rare-equal` chooses.
(define data-unequal : i64
  8)

;; Bools that are all `true` but the one at `at`, or all `false` but that one.
(define (data-rare [at : i64] [value : bool]) : i64
  (+
    1000
    (* 2 at)
    (if value
      1
      0)))

;; The element every lane of a `fold` holds once, see `form-start`.
(define (rare-equal [t : i64]) : i64
  (if (long-fold? t)
    20
    67))

(define (each-form
  [family : i64]
  [name : String]
  [types : String]
  [witness : String]
  [masked : bool]
  [per-length : bool]
  [body : String]) : Form
  (Form
    family
    name
    types
    witness
    "each"
    ""
    data-operands
    masked
    per-length
    body
    ""))

(define (step-form [name : String] [types : String] [body : String]) : Form
  (Form
    8
    name
    types
    "mask_reduce_any,predicated_store:$T"
    "each"
    ""
    data-steps
    false
    false
    body
    ""))

(define (grid-form
  [name : String]
  [types : String]
  [witness : String]
  [masked : bool]
  [per-length : bool]
  [body : String]) : Form
  (Form 12 name types witness "grid" "" data-operands masked per-length body ""))

(define (rows-form
  [name : String]
  [witness : String]
  [per-length : bool]
  [body : String]
  [twin : String]) : Form
  (Form
    12
    name
    (types-kind)
    witness
    "rows"
    ""
    data-operands
    false
    per-length
    body
    twin))

(define (fold-form
  [family : i64]
  [name : String]
  [types : String]
  [witness : String]
  [operator : String]
  [data : i64]
  [masked : bool]
  [value : String]) : Form
  (Form family name types witness "fold" operator data masked true value ""))

(define (scan-form
  [family : i64]
  [name : String]
  [types : String]
  [witness : String]
  [operator : String]
  [data : i64]
  [masked : bool]
  [value : String]) : Form
  (Form family name types witness "scan" operator data masked false value ""))

(define form-count : i64
  82)

(define (form-at [index : i64]) : Form
  (match index
    ;; The index and the lane identity as values and in conditions.
    [0
      (each-form
        7
        "index"
        (types-number)
        "vector_store:$T"
        false
        false
        "(set! $O (cast i : $T))")]
    [1
      (each-form
        7
        "index_add"
        (types-number)
        "vector_add:$T"
        false
        false
        "(set! $O (+ $B (cast i : $T)))")]
    [2
      (each-form
        7
        "index_if"
        (types-all)
        "lane_id:i64,predicated_store:$T"
        false
        false
        "(when (< i 70) (set! $O $B))")]
    [3
      (each-form
        7
        "index_select"
        (types-kind-bool)
        "lane_id:i64,predicated_load:$T"
        false
        false
        "(set! $O (if (< i 70) $A $B))")]
    [4
      (each-form
        7
        "index_and"
        (types-kind-bool)
        "lane_id:i64,mask_and"
        true
        false
        "(when (and $S (> i 5)) (set! $O $B))")]
    [5
      (each-form
        7
        "index_mod"
        (types-kind-bool)
        "lane_id:i64,predicated_store:$T"
        false
        false
        "(when (= (% i 3) 1) (set! $O $B))")]
    [6
      (each-form
        7
        "lane"
        (types-number)
        "lane_id:i64,vector_store:$T"
        false
        false
        "(set! $O (cast (program-index) : $T))")]
    [7
      (each-form
        7
        "lane_if"
        (types-kind)
        "lane_id:i64,predicated_store:$T"
        false
        false
        "(when (= (program-index) 1) (set! $O $B))")]
    [8
      (each-form
        7
        "lane_select"
        (types-kind)
        "lane_id:i64,predicated_load:$T"
        false
        false
        "(set! $O (if (= (program-index) 1) $A $B))")]
    [9
      (each-form
        7
        "lane_count"
        (types-number)
        "splat:$T,vector_store:$T"
        false
        false
        "(set! $O (cast (program-count) : $T))")]
    [10
      (each-form
        7
        "lane_and_count"
        " i64 "
        "lane_id:i64,vector_add:$T"
        false
        false
        "(set! $O (+ (program-index) (* 100 (program-count))))")]
    ;; Enum lanes: the payload load numbers the lanes in the payload's width.
    [11
      (each-form
        7
        "match"
        (types-all)
        "lane_id:$M,mask_reduce_any"
        true
        false
        "(set! $O (match (array-ref e i) [N_$T u] [(P_$T x) x] [(Q_$T x y) y]))")]
    ;; Whether any lane is active: loops and shift count checks. A call with uniform
    ;; arguments.
    [12
      (each-form
        8
        "while_max"
        (types-number)
        "mask_reduce_any,predicated_store:$T"
        false
        false
        "(begin (set! $O $A) (while (< $O $B) (set! $O $B)))")]
    [13
      (step-form
        "while_step"
        (types-number)
        "(begin (set! $O $A) (while (and (> $O $2) (< $O $120)) (set! $O (- $O $7))))")]
    [14
      (each-form
        8
        "while_if"
        (types-kind)
        "mask_reduce_any,predicated_store:$T"
        true
        false
        "(when $S (set! $O $A) (while (< $O $B) (set! $O $B)))")]
    [15
      (step-form
        "while_nested"
        (types-kind)
        "(begin (set! $O $A) (while (and (> $O $2) (< $O $120)) (set! $O (- $O $7)) (while (= $O $2) (set! $O $1))))")]
    [16
      (each-form
        8
        "while_bool"
        " bool "
        "mask_reduce_any,predicated_store:$T"
        false
        false
        "(begin (set! $O $A) (while (and $O $B) (set! $O false)))")]
    [17
      (each-form
        8
        "shift_if"
        (types-int)
        "mask_reduce_any,vector_shl:$T"
        true
        false
        "(let [c : $T (if $S $B 127)] (when $S (set! $O (shl $A c))))")]
    [18
      (each-form
        8
        "uniform_call"
        (types-kind)
        "predicated_store:$T"
        false
        true
        "(when (h_$ID u v u) (set! $O $B))")]
    ;; Reductions.
    [19
      (fold-form
        9
        "reduce_sum"
        (types-sum)
        "vector_reduce_sum:$T"
        "sum"
        data-spread
        false
        "$A")]
    [20
      (fold-form
        9
        "reduce_sum_inf"
        " f32 f64 "
        "vector_reduce_sum:$T"
        "sum"
        data-infinite
        false
        "$A")]
    [21
      (fold-form
        9
        "reduce_sum_nan"
        " f32 f64 "
        "vector_reduce_sum:$T"
        "sum"
        data-nan
        false
        "$A")]
    [22
      (fold-form
        9
        "reduce_sum_zero"
        " f32 f64 "
        "vector_reduce_sum:$T"
        "sum"
        data-negative-zero
        false
        "$A")]
    [23
      (fold-form
        9
        "reduce_sum_mul"
        (types-sum)
        "vector_reduce_sum:$T,vector_mul:$T"
        "sum"
        data-spread
        false
        "(* $A $A)")]
    [24
      (fold-form
        9
        "reduce_lane"
        " i64 "
        "vector_reduce_sum:$T,lane_id:i64"
        "sum"
        data-operands
        false
        "(program-index)")]
    [25
      (fold-form
        9
        "reduce_min"
        (types-order)
        "vector_reduce_min:$T"
        "min"
        data-spread
        false
        "$A")]
    [26
      (fold-form
        9
        "reduce_max"
        (types-order)
        "vector_reduce_max:$T"
        "max"
        data-spread
        false
        "$A")]
    [27
      (fold-form
        9
        "reduce_all"
        " bool "
        "mask_reduce_all"
        "all"
        data-operands
        true
        "$S")]
    [28
      (fold-form
        9
        "reduce_any"
        " bool "
        "mask_reduce_any"
        "any"
        data-operands
        true
        "$S")]
    [29
      (fold-form
        9
        "reduce_all_rare"
        " bool "
        "mask_reduce_all"
        "all"
        (data-rare 63 false)
        false
        "$A")]
    [30
      (fold-form
        9
        "reduce_any_rare"
        " bool "
        "mask_reduce_any"
        "any"
        (data-rare 63 true)
        false
        "$A")]
    [31
      (fold-form
        9
        "reduce_all_ne"
        (types-kind)
        "mask_reduce_all"
        "all"
        data-unequal
        false
        "(!= $A $B)")]
    [32
      (fold-form
        9
        "reduce_any_eq"
        (types-kind)
        "mask_reduce_any"
        "any"
        data-unequal
        false
        "(= $A $B)")]
    ;; `(or $S $A)` and `(and $S $A)` as reduced values belong here once they
    ;; compile: E0214 today, #12812.
    ;; Prefixes.
    [33
      (scan-form
        9
        "scan_sum"
        (types-order)
        "vector_prefix_sum:$T"
        "sum"
        data-spread
        false
        "$A")]
    [34
      (scan-form
        9
        "scan_min"
        (types-order)
        "vector_prefix_min:$T"
        "min"
        data-falling
        false
        "$A")]
    [35
      (scan-form
        9
        "scan_max"
        (types-order)
        "vector_prefix_max:$T"
        "max"
        data-rising
        false
        "$A")]
    [36
      (scan-form
        9
        "scan_all"
        " bool "
        "vector_prefix_all:$T"
        "all"
        data-operands
        true
        "$S")]
    [37
      (scan-form
        9
        "scan_any"
        " bool "
        "vector_prefix_any:$T"
        "any"
        data-operands
        true
        "$S")]
    [38
      (scan-form
        9
        "scan_all_rare"
        " bool "
        "vector_prefix_all:$T"
        "all"
        (data-rare 63 false)
        false
        "$A")]
    [39
      (scan-form
        9
        "scan_any_rare"
        " bool "
        "vector_prefix_any:$T"
        "any"
        (data-rare 63 true)
        false
        "$A")]
    [40
      (scan-form
        9
        "scan_sum_mul"
        (types-order)
        "vector_prefix_sum:$T"
        "sum"
        data-spread
        false
        "(* $A $A)")]
    ;; Gathers through an index array and through offsets of the lanes.
    [41
      (each-form
        10
        "gather"
        (types-all)
        "gather_load:$T"
        false
        false
        "(set! $O (array-ref b (array-ref ix i)))")]
    [42
      (each-form
        10
        "gather_offset"
        (types-number)
        "gather_load:$T"
        false
        false
        "(set! $O (array-ref b (+ i (array-ref ix (program-index)))))")]
    [43
      (each-form
        10
        "gather_add"
        (types-wide)
        "gather_load:$T,vector_add:$T"
        false
        false
        "(set! $O (+ $A (array-ref b (+ (array-ref ix i) 1))))")]
    [44
      (fold-form
        10
        "gather_sum"
        (types-sum)
        "gather_load:$T,vector_reduce_sum:$T"
        "sum"
        data-spread
        false
        "(array-ref a (array-ref ix i))")]
    [45
      (fold-form
        10
        "gather_offset_sum"
        (types-sum)
        "gather_load:$T,vector_reduce_sum:$T"
        "sum"
        data-spread
        false
        "(array-ref a (+ i (array-ref ix (program-index))))")]
    [46
      (fold-form
        10
        "gather_min"
        (types-order)
        "gather_load:$T,vector_reduce_min:$T"
        "min"
        data-spread
        false
        "(array-ref a (array-ref ix i))")]
    [47
      (fold-form
        10
        "gather_max"
        (types-order)
        "gather_load:$T,vector_reduce_max:$T"
        "max"
        data-spread
        false
        "(array-ref a (array-ref ix i))")]
    [48
      (fold-form
        10
        "gather_all"
        " bool "
        "gather_load:$T,mask_reduce_all"
        "all"
        (data-rare (scattered 63) false)
        false
        "(array-ref a (array-ref ix i))")]
    [49
      (fold-form
        10
        "gather_any"
        " bool "
        "gather_load:$T,mask_reduce_any"
        "any"
        (data-rare (scattered 63) true)
        false
        "(array-ref a (array-ref ix i))")]
    ;; Shuffles and broadcasts.
    [50
      (cross-form
        "shuffle"
        (types-wide)
        "vector_shuffle:$T"
        "(set! $O (spmd-shuffle $B (array-ref ix i)))"
        "(set! $O (array-ref b (+ (- i (% i $W)) (array-ref ix i))))")]
    [51
      (cross-form
        "shuffle_add"
        (types-sum)
        "vector_shuffle:$T,vector_add:$T"
        "(set! $O (spmd-shuffle (+ $A $B) (array-ref ix i)))"
        "(let [f : i64 (+ (- i (% i $W)) (array-ref ix i))] (set! $O (+ (array-ref a f) (array-ref b f))))")]
    [52
      (cross-form
        "shuffle_self"
        (types-wide)
        "vector_load:$T,vector_store:$T"
        "(set! $O (spmd-shuffle $B (program-index)))"
        "(set! $O $B)")]
    [53
      (cross-form
        "shuffle_first"
        (types-wide)
        "splat:$T,vector_store:$T"
        "(set! $O (spmd-shuffle $B 0))"
        "(set! $O (array-ref b (- i (% i $W))))")]
    [54
      (cross-fold
        "shuffle_sum"
        "vector_shuffle:$T,vector_reduce_sum:$T"
        "(spmd-shuffle $A (array-ref ix i))"
        "(array-ref a (+ (- i (% i $W)) (array-ref ix i)))")]
    [55
      (cross-form
        "broadcast"
        (types-wide)
        "splat:$T,vector_store:$T"
        "(set! $O (spmd-broadcast $B 0))"
        "(set! $O (array-ref b (- i (% i $W))))")]
    [56
      (cross-form
        "broadcast_last"
        (types-sum)
        "splat:$T,vector_add:$T"
        "(set! $O (+ $A (spmd-broadcast $B q)))"
        "(set! $O (+ $A (array-ref b (+ (- i (% i $W)) q))))")]
    [57
      (cross-fold
        "broadcast_sum"
        "splat:$T,vector_reduce_sum:$T"
        "(spmd-broadcast $A q)"
        "(array-ref a (+ (- i (% i $W)) q))")]
    ;; Rank-2 domains.
    [58
      (grid-form
        "grid_copy"
        (types-all)
        "vector_load:$T,vector_store:$T"
        false
        false
        "(set! $O $B)")]
    [59
      (grid-form
        "grid_if"
        (types-kind-bool)
        "predicated_load:$T,predicated_store:$T,mask_and"
        true
        false
        "(when $S (set! $O $B))")]
    [60
      (grid-form
        "grid_add"
        (types-kind)
        "vector_add:$T"
        false
        false
        "(set! $O (+ $A $B))")]
    [61
      (grid-form
        "grid_index"
        (types-kind)
        "vector_store:$T"
        false
        true
        "(set! $O (cast (+ (* y 100) x) : $T))")]
    [62
      (grid-form
        "grid_index_if"
        (types-kind-bool)
        "lane_id:i64,predicated_store:$T"
        false
        true
        "(when (< x 5) (set! $O $B))")]
    [63
      (grid-form
        "grid_lane"
        " i64 "
        "lane_id:i64,vector_add:$T"
        false
        true
        "(set! $O (+ $B (program-index)))")]
    [64
      (grid-form
        "grid_lane_if"
        " i64 u64 f64 "
        "lane_id:i64,predicated_store:$T"
        false
        true
        "(when (= (program-index) 1) (set! $O $B))")]
    [65
      (grid-form
        "grid_gather"
        (types-wide)
        "gather_load:$T"
        false
        false
        "(set! $O (array-ref b (array-ref ix $@)))")]
    ;; A `foreach` in a loop: over a view of each row, at an offset and once more
    ;; over the same elements.
    [66
      (rows-form
        "loop_row"
        "vector_load:$T,vector_store:$T"
        false
        "(let [r : i64 0] (while (< r q) (let [f : i64 (* r n)] [d (slice-mut-view o f n)] [c (slice-view b f n)] (foreach ([i : i64 0 n]) (set! (array-ref d i) (array-ref c i)))) (+= r 1)))"
        "(let [r : i64 0] (while (< r q) (let [i : i64 0] (while (< i n) (set! (array-ref o (+ (* r n) i)) (array-ref b (+ (* r n) i))) (+= i 1))) (+= r 1)))")]
    [67
      (rows-form
        "loop_offset"
        "vector_load:$T,vector_store:$T"
        false
        "(let [r : i64 0] (while (< r q) (let [f : i64 (* r n)] (foreach ([i : i64 0 n]) (set! (array-ref o (+ f i)) (array-ref b (+ f i))))) (+= r 1)))"
        "(let [r : i64 0] (while (< r q) (let [i : i64 0] (while (< i n) (set! (array-ref o (+ (* r n) i)) (array-ref b (+ (* r n) i))) (+= i 1))) (+= r 1)))")]
    [68
      (rows-form
        "loop_add"
        "vector_load:$T,vector_add:$T"
        true
        "(begin (foreach ([i : i64 0 n]) (set! $O $A)) (let [r : i64 0] (while (< r q) (foreach ([i : i64 0 n]) (set! $O (+ $O $B))) (+= r 1))))"
        "(let [i : i64 0] (while (< i n) (set! $O $A) (let [r : i64 0] (while (< r q) (set! $O (+ $O $B)) (+= r 1))) (+= i 1)))")]
    ;; Bounds that are the bare names of globals (#12817).
    [69
      (Form
        12
        "bound_copy"
        (types-all)
        "vector_load:$T,vector_store:$T"
        "bound"
        ""
        data-operands
        false
        true
        "(set! $O $B)"
        "")]
    [70
      (Form
        12
        "bound_index"
        (types-kind)
        "vector_store:$T"
        "bound"
        ""
        data-operands
        false
        true
        "(set! $O (cast i : $T))"
        "")]
    [71
      (fold-form
        12
        "bound_sum"
        (types-sum)
        "vector_reduce_sum:$T"
        "sum"
        data-spread
        false
        "$A")]
    [72
      (scan-form
        12
        "bound_scan"
        (types-order)
        "vector_prefix_sum:$T"
        "sum"
        data-spread
        false
        "$A")]
    [73
      (grid-form
        "bound_grid"
        (types-kind)
        "vector_load:$T,vector_store:$T"
        false
        false
        "(set! $O $B)")]
    ;; A start that decides, and prefixes decided in the first lane of a gang or
    ;; half a gang and in the second lane of all.
    [74
      (fold-form
        9
        "reduce_all_decided"
        " bool "
        "mask_reduce_all"
        "all"
        data-operands
        true
        "$S")]
    [75
      (fold-form
        9
        "reduce_any_decided"
        " bool "
        "mask_reduce_any"
        "any"
        data-operands
        true
        "$S")]
    [76
      (scan-form
        9
        "scan_all_decided"
        " bool "
        "vector_prefix_all:$T"
        "all"
        data-operands
        true
        "$S")]
    [77
      (scan-form
        9
        "scan_any_decided"
        " bool "
        "vector_prefix_any:$T"
        "any"
        data-operands
        true
        "$S")]
    [78
      (scan-form
        9
        "scan_all_rare48"
        " bool "
        "vector_prefix_all:$T"
        "all"
        (data-rare 48 false)
        false
        "$A")]
    [79
      (scan-form
        9
        "scan_any_rare48"
        " bool "
        "vector_prefix_any:$T"
        "any"
        (data-rare 48 true)
        false
        "$A")]
    [80
      (scan-form
        9
        "scan_all_rare1"
        " bool "
        "vector_prefix_all:$T"
        "all"
        (data-rare 1 false)
        false
        "$A")]
    [81
      (scan-form
        9
        "scan_any_rare1"
        " bool "
        "vector_prefix_any:$T"
        "any"
        (data-rare 1 true)
        false
        "$A")]
    [_ (each-form -1 "" "" "" false false "")]))

(define (cross-form
  [name : String]
  [types : String]
  [witness : String]
  [body : String]
  [twin : String]) : Form
  (Form 11 name types witness "each" "" data-operands false true body twin))

(define (cross-fold
  [name : String]
  [witness : String]
  [value : String]
  [twin : String]) : Form
  (Form
    11
    name
    (types-sum)
    witness
    "fold0"
    "sum"
    data-spread
    false
    true
    value
    twin))

(define (form-of [op : i64]) : Form
  (form-at (- op op-form)))

(define (kind? [f : (& Form)] [kind : (& str)]) : bool
  (string.eq (& f.kind) kind))

(define (form-fold? [f : (& Form)]) : bool
  (or (kind? f "fold") (kind? f "fold0")))

(define (form-grid? [f : (& Form)]) : bool
  (or (kind? f "grid") (kind? f "rows")))

(define (form-result [f : (& Form)] [t : i64]) : i64
  (if (or (string.eq (& f.operator) "all") (string.eq (& f.operator) "any"))
    type-bool
    t))

;; ---- gang form model --------------------------------------------------------
;; The lengths, starts and rows of `form-length` and `form-second` in the
;; program.
(define (long-fold? [t : i64]) : bool
  (>= (type-bits t) 32))

(define (form-lengths [f : (& Form)] [t : i64]) : i64
  (cond [(not (form-fold? f)) 12] [(long-fold? t) 48] [else 80]))

(define (form-length [f : (& Form)] [t : i64] [k : i64]) : i64
  (cond
    [(and (form-fold? f) (long-fold? t))
      (if (= k 47)
        140
        k)]
    [(> k 11) 64]
    [(= k 11)
      (cond
        [(or (form-fold? f) (kind? f "bound")) 140]
        [(form-grid? f) 50]
        [else 150])]
    [(< k 2) k]
    [else
      (+ (/ (shl 16 (/ (- k 2) 3)) (/ (type-bits t) 8)) (- (% (- k 2) 3) 1))]))

;; Where a `fold` starts: gangs then begin at every distance from the one
;; element that decides `reduce_min`, `reduce_max` and the rare bools.
(define (form-start [t : i64] [k : i64]) : i64
  (cond [(long-fold? t) (% k 16)] [(< k 12) k] [else (- k 12)]))

(define (form-rows [k : i64]) : i64
  (cond [(= k 1) 0] [(or (< k 8) (= k 11)) 3] [else 2]))

;; How many elements a kernel writes.
(define (form-owned [f : (& Form)] [n : i64] [k : i64]) : i64
  (cond
    [(form-fold? f) 1]
    [(string.eq (& f.name) "loop_add") n]
    [(form-grid? f) (* n (form-rows k))]
    [else n]))

(define (picks? [p : i64] [j : i64]) : bool
  (cond [(= p 0) false] [(= p 1) true] [else (= (% (+ (* j 5) (/ j 3)) 2) 0)]))

;; Element `j` of the arrays `b` and `a`.
(define (element-b [t : i64] [j : i64] [variant : i64]) : i64
  (operand t (pair-operand t j true) variant false))

(define (element-a [data : i64] [t : i64] [j : i64] [variant : i64]) : i64
  (let
    [spread : i64 (- (% (* j 53) 151) 75)]
    (cond
      [(= data data-operands)
        (operand t (pair-operand t j false) variant false)]
      [(>= data 1000) (bool-bit (= (= j (/ (- data 1000) 2)) (= (% data 2) 1)))]
      [(= data data-steps) (small-bits t (% (+ (* j 37) 11) 126))]
      [(and (= data data-unequal) (= j (rare-equal t))) (element-b t j variant)]
      [(and (= data data-unequal) (float? t))
        (operand t (+ 9 (% (/ j 3) 2)) variant false)]
      [(= data data-unequal) (bit-xor (element-b t j variant) 1)]
      [(or (= data data-falling) (= data data-rising))
        (let
          [extreme : bool (= (% j 9) 3)]
          [least : i64 (min-bits (type-bits t))]
          [fall : i64
            (if extreme
              (- -1 (/ j 9))
              (+ 2 (% (* j 53) 17)))]
          (cond
            [(and extreme (= (/ j 9) 15))
              (if (= data data-falling)
                least
                (- least 1))]
            [else
              (low-bits
                (*
                  0x10305
                  (if (= data data-falling)
                    fall
                    (neg fall)))
                (type-bits t))]))]
      [(= data data-negative-zero) (float-bits t (Fin true 0))]
      [(and (= data data-infinite) (= j 9)) (float-bits t (Inf false))]
      [(and (= data data-infinite) (= j 30)) (float-bits t (Inf true))]
      [(and (= data data-nan) (= j 12)) (any-nan t)]
      [(float? t)
        (float-bits
          t
          (Fin
            (< spread 0)
            (*
              64
              (if (< spread 0)
                (neg spread)
                spread))))]
      [(> variant 0) (int-operand (type-bits t) 8 (+ (* variant 1000) j))]
      [(= j 31) (min-bits (type-bits t))]
      [(= j 15) (- (min-bits (type-bits t)) 1)]
      [else (low-bits (* spread 0x1020305) (type-bits t))])))

;; `index-at` in the program: a scattered index, a small offset for each lane,
;; and a selector among the active lanes of the gang.
(define (scattered [j : i64]) : i64
  (% (+ (* j 37) 11) 159))

(define (lane-offset [slot : i64]) : i64
  (% (+ (* slot 3) 1) 5))

(define (selector [slot : i64] [active : i64] [k : i64]) : i64
  (if (= (% k 2) 0)
    (- (- active 1) slot)
    (% (+ (* slot 5) 3) active)))

(define (least [a : i64] [b : i64]) : i64
  (if (< a b)
    a
    b))

(define (last-lane [n : i64] [lanes : i64]) : i64
  (if (= (% n lanes) 0)
    (- lanes 1)
    (- (% n lanes) 1)))

(define (mul-bits [t : i64] [a : i64] [b : i64]) : i64
  (if (float? t)
    (float-bits t (float-mul (float-of t a) (float-of t b)))
    (low-bits (* a b) (type-bits t))))

(define (bool-bit [x : bool]) : i64
  (if x
    1
    0))

;; What one step of a fold or a scan does. `order` is the lane type's.
(define (fold-step [operator : (& str)] [t : i64] [acc : i64] [x : i64]) : i64
  (cond
    [(string.eq operator "sum") (add-bits t acc x)]
    [(string.eq operator "min")
      (if (= (order t x acc) -1)
        x
        acc)]
    [(string.eq operator "max")
      (if (= (order t x acc) 1)
        x
        acc)]
    [(string.eq operator "all") (bit-and acc x)]
    [else (bit-or acc x)]))

(define (fold-seed [f : (& Form)] [t : i64] [variant : i64]) : i64
  (cond
    [(string.eq (& f.operator) "all") (bool-bit (not (decided? f)))]
    [(string.eq (& f.operator) "any") (bool-bit (decided? f))]
    [else (element-b t (seed-operand f) variant)]))

;; The operand a fold or scan starts from: for a sum one whose multiples differ,
;; so that a start value counted once per lane shows, or a negative zero. For a
;; minimum or maximum it is 1, with elements on either side: from the greatest
;; integer no element could change a maximum, nor a lost start a minimum.
(define (seed-operand [f : (& Form)]) : i64
  (cond
    [(= f.data data-negative-zero) 5]
    [(or (string.eq (& f.operator) "min") (string.eq (& f.operator) "max")) 1]
    [else 7]))

;; Whether an `all` starts from `false`, or an `any` from `true`. From the usual
;; start a lost one does not show.
(define (decided? [f : (& Form)]) : bool
  (string.contains (& f.name) "_decided"))

;; `begins` is where the first gang starts.
(define (form-value
  [f : (& Form)]
  [t : i64]
  [lanes : i64]
  [variant : i64]
  [p : i64]
  [i : i64]
  [begins : i64]
  [n : i64]
  [k : i64]) : i64
  (let
    [name (& f.name)]
    [slot : i64 (% (- i begins) lanes)]
    [gang : i64 (- i slot)]
    [x : i64 (element-a f.data t i variant)]
    (cond
      [(string.eq name "reduce_lane") slot]
      [(or (string.eq name "reduce_sum_mul") (string.eq name "scan_sum_mul"))
        (mul-bits t x x)]
      [(string.eq name "reduce_all_ne")
        (bool-bit (!= (order-bits t x (element-b t i variant)) 0))]
      [(string.eq name "reduce_any_eq")
        (bool-bit (= (order-bits t x (element-b t i variant)) 0))]
      [f.masked (bool-bit (picks? p i))]
      [(string.eq name "gather_offset_sum")
        (element-a f.data t (+ i (lane-offset slot)) variant)]
      [(= f.family 10) (element-a f.data t (scattered i) variant)]
      [(string.eq name "shuffle_sum")
        (element-a
          f.data
          t
          (+ gang (selector slot (least lanes (- n gang)) k))
          variant)]
      [(string.eq name "broadcast_sum")
        (element-a f.data t (+ gang (last-lane n lanes)) variant)]
      [else x])))

(define (form-fold
  [f : (& Form)]
  [t : i64]
  [lanes : i64]
  [variant : i64]
  [p : i64]
  [n : i64]
  [k : i64]) : i64
  (let
    [begins : i64
      (if (kind? f "fold")
        (form-start t k)
        0)]
    [acc : i64 (fold-seed f t variant)]
    [i : i64 begins]
    (while (< i (+ begins n))
      (set!
        acc
        (fold-step
          (& f.operator)
          t
          acc
          (form-value f t lanes variant p i begins n k)))
      (+= i 1))
    acc))

;; Steps of 7 down from between 2 and 120; `nested` turns a 2 into a 1.
(define (step-down [t : i64] [from : i64] [nested : bool]) : i64
  (let
    [x : i64 from]
    (while (and
      (= (order-bits t x (small-bits t 2)) 1)
      (= (order-bits t x (small-bits t 120)) -1))
      (set! x (sub-bits t x (small-bits t 7)))
      (when
        (and nested (= (order-bits t x (small-bits t 2)) 0))
        (set! x (small-bits t 1))))
    x))

;; Element `j` of what an `each`, `grid` or `rows` kernel writes.
(define (form-element
  [f : (& Form)]
  [t : i64]
  [lanes : i64]
  [variant : i64]
  [p : i64]
  [j : i64]
  [n : i64]
  [k : i64]) : i64
  (let
    [name (& f.name)]
    [none : i64 (fill-bits t)]
    [a : i64 (element-a f.data t j variant)]
    [b : i64 (element-b t j variant)]
    [picked : bool (picks? p j)]
    [slot : i64 (% j lanes)]
    [gang : i64 (- j slot)]
    [column : i64
      (if (and (form-grid? f) (> n 0))
        (% j n)
        0)]
    (cond
      [(string.eq name "index") (small-bits t (index-low t j))]
      [(string.eq name "index_add")
        (add-bits t b (small-bits t (index-low t j)))]
      [(string.eq name "index_if") (either (< j 70) b none)]
      [(string.eq name "index_select") (either (< j 70) a b)]
      [(string.eq name "index_and") (either (and picked (> j 5)) b none)]
      [(string.eq name "index_mod") (either (= (% j 3) 1) b none)]
      [(string.eq name "lane") (small-bits t slot)]
      [(string.eq name "lane_if") (either (= slot 1) b none)]
      [(string.eq name "lane_select") (either (= slot 1) a b)]
      [(string.eq name "lane_count") (small-bits t lanes)]
      [(string.eq name "lane_and_count") (+ slot (* 100 lanes))]
      [(string.eq name "match")
        (cond
          [picked a]
          [(= (order-bits t a b) 0) (element-b t (uniform-at false t) variant)]
          [else b])]
      [(or (string.eq name "while_max") (string.eq name "while_if"))
        (either
          (or picked (not f.masked))
          (either (= (order-bits t a b) -1) b a)
          none)]
      [(string.eq name "while_step") (step-down t a false)]
      [(string.eq name "while_nested") (step-down t a true)]
      [(string.eq name "while_bool") (bit-and a (- 1 b))]
      [(string.eq name "shift_if")
        (either
          picked
          (low-bits
            (shl a (operand t (pair-operand t j true) variant true))
            (type-bits t))
          none)]
      [(string.eq name "uniform_call")
        (either
          (!=
            (order-bits
              t
              (element-b t (uniform-at false t) variant)
              (element-b t (% n 9) variant))
            0)
          b
          none)]
      [(string.eq name "gather") (element-b t (scattered j) variant)]
      [(string.eq name "grid_gather") (element-b t (scattered j) variant)]
      [(string.eq name "gather_offset")
        (element-b t (+ j (lane-offset slot)) variant)]
      [(string.eq name "gather_add")
        (add-bits t a (element-b t (+ (scattered j) 1) variant))]
      [(or (string.eq name "shuffle") (string.eq name "shuffle_add"))
        (let
          [from : i64 (+ gang (selector slot (least lanes (- n gang)) k))]
          [y : i64 (element-b t from variant)]
          (if (string.eq name "shuffle")
            y
            (add-bits t (element-a f.data t from variant) y)))]
      [(or (string.eq name "shuffle_first") (string.eq name "broadcast"))
        (element-b t gang variant)]
      [(string.eq name "broadcast_last")
        (add-bits t a (element-b t (+ gang (last-lane n lanes)) variant))]
      [(string.eq name "grid_if") (either picked b none)]
      [(string.eq name "grid_add") (add-bits t a b)]
      [(string.eq name "grid_index")
        (small-bits t (index-low t (+ (* (+ (/ j n) 1) 100) (+ column 2))))]
      [(string.eq name "grid_index_if") (either (< column 3) b none)]
      [(string.eq name "grid_lane") (add-bits t b (% column lanes))]
      [(string.eq name "grid_lane_if") (either (= (% column lanes) 1) b none)]
      [(string.eq name "loop_add")
        (let
          [acc : i64 a]
          [r : i64 0]
          (while (< r (form-rows k))
            (set! acc (add-bits t acc b))
            (+= r 1))
          acc)]
      [(string.eq name "bound_copy")
        (element-b t (+ j (form-start t k)) variant)]
      [(string.eq name "bound_index")
        (small-bits t (index-low t (+ j (form-start t k))))]
      ;; `shuffle_self`, `grid_copy`, `bound_grid`, `loop_row` and `loop_offset`
      ;; copy.
      [else b])))

;; The index `j` as `small-bits` takes it.
(define (index-low [t : i64] [j : i64]) : i64
  (if (float? t)
    j
    (low-bits j (type-bits t))))

;; The results for mask pattern `p`: one after another for each length, or one
;; row for all lengths.
(define (form-table
  [f : (& Form)]
  [t : i64]
  [lanes : i64]
  [variant : i64]
  [p : i64]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    [r : i64 (form-result f t)]
    [k : i64
      (if f.per-length
        0
        (- (form-lengths f t) 1))]
    [acc : i64 (fold-seed f t variant)]
    (while (< k (form-lengths f t))
      (let
        [n : i64 (form-length f t k)]
        [j : i64 0]
        (while (< j (form-owned f n k))
          (let
            [value : i64
              (cond
                [(form-fold? f) (form-fold f t lanes variant p n k)]
                [(kind? f "scan")
                  (begin
                    (set!
                      acc
                      (fold-step
                        (& f.operator)
                        t
                        acc
                        (form-value f t lanes variant p j 0 n k)))
                    acc)]
                [else (form-element f t lanes variant p j n k)])]
            (text_buf.append! out (hex (moved t r value) (hex-digits r))))
          (+= j 1)))
      (+= k 1))
    (text_buf.render out)))

(define (form-data [f : (& Form)] [t : i64] [variant : i64]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    [j : i64 0]
    (while (< j 160)
      (text_buf.append! out (hex (element-a f.data t j variant) (hex-digits t)))
      (+= j 1))
    (text_buf.render out)))

;; ---- gang form text ---------------------------------------------------------
(define gang-helpers : String
  "(define low : i64 0)
(define high : i64 0)
;; Length `k` of a form of `shape`: 0 a `foreach`, 1 a grid, 2 rows over the same elements,
;; 3 a fold from its start on, 4 one from 0 on, 5 a `foreach` from its start on.
(define (form-length [shape : i64] [k : i64] [lane : i64]) (:cold) : i64
  (let [fold : bool (or (= shape 3) (= shape 4))]
    (cond [(and fold (>= lane 4)) (if (= k 47) 140 k)]
      [(> k 11) 64]
      [(= k 11) (cond [fold 140] [(= shape 5) 140] [(or (= shape 1) (= shape 2)) 50] [else 150])]
      [else (length-at k lane)])))
;; The kernel's `q`: a start, the rows, or the last lane of the last gang.
(define (form-second [shape : i64] [k : i64] [lane : i64] [n : i64] [lanes : i64]) (:cold) : i64
  (cond [(or (= shape 1) (= shape 2)) (cond [(= k 1) 0] [(or (< k 8) (= k 11)) 3] [else 2])]
    [(or (= shape 3) (= shape 5)) (if (>= lane 4) (% k 16) (if (< k 12) k (- k 12)))]
    [(= (% n lanes) 0) (- lanes 1)]
    [else (- (% n lanes) 1)]))
;; Scattered indexes, an offset for each lane, or selectors among the active
;; lanes of each gang.
(define (index-at [kind : i64] [j : i64] [n : i64] [k : i64] [lanes : i64]) (:cold) : i64
  (let [slot : i64 (% j lanes)] [left : i64 (- n (- j slot))] [active : i64 (if (< left lanes) left lanes)]
    (cond [(= kind 0) (% (+ (* j 37) 11) 159)]
      [(= kind 1) (% (+ (* j 3) 1) 5)]
      [(>= j n) -1]
      [(= (% k 2) 0) (- (- active 1) slot)]
      [else (% (+ (* slot 5) 3) active)])))
")

;; The driver of the gang forms. `$X` texts are for the enum lanes of `match`,
;; which only its family has.
(define form-driver-text : String
  "
$XTYPE
(define (forms_$T_$R! [id : (& id str)]
    [foreach-kernel : (-> (&mut (Slice $R)) (& (Slice $T)) (& (Slice $T)) (& (Slice $T)) (& (Slice i64))$XSLICE i64 i64 $T unit)]
    [loop-kernel : (-> (&mut (Slice $R)) (& (Slice $T)) (& (Slice $T)) (& (Slice $T)) (& (Slice i64))$XSLICE i64 i64 $T unit)]
    [text-a : (& str)] [text-b : (& str)] [text-0 : (& str)] [text-1 : (& str)] [text-2 : (& str)]
    [p0 : i64] [shape : i64] [count : i64] [kind : i64] [lanes : i64] [per-length : bool]) (:cold) : unit
  (let [a (make-array $T 160)] [b (make-array $T 160)] [c (make-array $T 160)] [ix (make-array i64 160)]$XARRAY
    [o (make-array $R 180)] [want (make-array i64 1000)] [got (make-array i64 180)] [bad : i64 0]
    (for [j (iterator.range 0 160)]
      (let [v : i64 (word text-a $DIGITS j)] (set! (array-ref a j) $FROM))
      (let [v : i64 (word text-b $DIGITS j)] (set! (array-ref b j) $FROM)))
    (for [p (iterator.range p0 3)]
      (for [j (iterator.range 0 160)]
        (let [v : i64 (if (picks? p j) $ONE 0)] (set! (array-ref c j) $FROM))$XFILL)
      (for [j (iterator.range 0 1000)]
        (set! (array-ref want j) (cond [(= p 0) (word text-0 $RDIGITS j)] [(= p 1) (word text-1 $RDIGITS j)] [else (word text-2 $RDIGITS j)])))
      (let [at : i64 0]
        (for [k (iterator.range 0 count)]
          (let [n : i64 (form-length shape k $LANE)] [q : i64 (form-second shape k $LANE n lanes)]
            [owned : i64 (cond [(or (= shape 3) (= shape 4)) 1] [(= shape 1) (* n q)] [else n])]
            (for [j (iterator.range 0 160)] (set! (array-ref ix j) (index-at kind j n k lanes)))
            (for [side (iterator.range 0 2)]
              (let [v : i64 $RFILL] (for [j (iterator.range 0 180)] (set! (array-ref o j) $RFROM)))
              (if (= side 0)
                (foreach-kernel (slice-mut-view o 8 164) (& a) (& b) (& c) (& ix)$XARG n q (array-ref b $U))
                (loop-kernel (slice-mut-view o 8 164) (& a) (& b) (& c) (& ix)$XARG n q (array-ref b $U)))
              (for [j (iterator.range 0 180)]
                (let [x : $R (array-ref o j)] (set! (array-ref got j) $RTO)))
              (let [w (slice-view want at (- 1000 at))]
                (+= bad (wrong id side n owned (if (= shape 5) (+ 8 q) 8) p $RFILL $RNAN (& got) w w))))
            (when per-length (+= at owned))))))
    (finish id bad)))
")
(define form-text : String
  "
$HELPERS
(define (v_$ID [o : (&mut (Slice $R))] [a : (& (Slice $T))] [b : (& (Slice $T))] [s : (& (Slice $T))] [ix : (& (Slice i64))]$XPARAM [n : i64] [q : i64] [u : $T]) (:cold) : unit
  $KERNEL)
(define (s_$ID [o : (&mut (Slice $R))] [a : (& (Slice $T))] [b : (& (Slice $T))] [s : (& (Slice $T))] [ix : (& (Slice i64))]$XPARAM [n : i64] [q : i64] [u : $T]) (:cold) : unit
  $LOOP)
")

;; `text` with the parts for enum lanes, or without them.
(define (fill-enum [text : String] [enum : bool]) : String
  (let
    [out : String text]
    (for [k (iterator.range 0 6)]
      (let
        [name : String
          (match k
            [0 "$XTYPE"]
            [1 "$XSLICE"]
            [2 "$XARRAY"]
            [3 "$XFILL"]
            [4 "$XARG"]
            [_ "$XPARAM"])]
        [value : String
          (match k
            [0
              "(defenum E_$T (N_$T) (P_$T $T) (Q_$T $T $T))
(define (e_$T [x : $T] [y : $T] [s : bool]) : E_$T (if s (P_$T x) (if (= x y) N_$T (Q_$T x y))))"]
            [1 " (& (Slice E_$T))"]
            [2 " [e (make-array E_$T 160)]"]
            [3
              "
        (set! (array-ref e j) (e_$T (array-ref a j) (array-ref b j) (picks? p j)))"]
            [4 " (& e)"]
            [_ " [e : (& (Slice E_$T))]"])]
        (set!
          out
          (subst
            out
            (& name)
            (&
              (if enum
                value
                ""))))))
    out))

;; `text` with the operands and numbers of lane type `t` filled in; `index` is
;; the element's index and `lanes` the gang width.
(define (fill-body [text : String] [t : i64] [index : (& str)] [lanes : i64]) : String
  (let
    [out : String text]
    (for [n (iterator.range 0 4)]
      (let
        [digits : String
          (match n
            [0 "120"]
            [1 "1"]
            [2 "2"]
            [_ "7"])]
        [name : String (str_cat.str-cat "$" (string.copy (& digits)))]
        [value : String
          (if (float? t)
            (str_cat.str-cat digits ".0")
            digits)]
        (set! out (subst out (& name) (& value)))))
    (set! out (subst out "$S" (& (picked-text t))))
    (set! out (subst out "$O" "(array-ref o $@)"))
    (set! out (subst out "$A" "(array-ref a $@)"))
    (set! out (subst out "$B" "(array-ref b $@)"))
    (set! out (subst out "$@" index))
    (subst out "$W" (& (string.int->string lanes)))))

(define grid-index : String
  "(+ (* (- y 1) (- x1 2)) (- x 2))")

;; The kernel (`scalar` false) or its scalar loop.
(define (form-kernel [f : (& Form)] [t : i64] [lanes : i64] [scalar : bool]) : String
  (let
    [width : String (string.int->string lanes)]
    [lane : String
      (str_cat.str-cat
        "(% "
        (cond
          [(kind? f "grid") "(- x 2)"]
          [(kind? f "fold") "(- i q)"]
          [else "i"])
        " "
        (string.copy (& width))
        ")")]
    [text : String
      (if (and scalar (> (string.string-length (& f.twin)) 0))
        (string.copy (& f.twin))
        (string.copy (& f.body)))]
    [seed : String
      (cond
        ;; A length is never negative; the compiler does not know.
        [(and (decided? f) (string.eq (& f.operator) "all")) "(< n 0)"]
        [(decided? f) "(>= n 0)"]
        [(string.eq (& f.operator) "all") "true"]
        [(string.eq (& f.operator) "any") "false"]
        [else
          (str_cat.str-cat
            "(array-ref b "
            (string.int->string (seed-operand f))
            ")")])]
    ;; A global's bare name as a bound.
    [global : bool (string.contains (& f.name) "bound_")]
    [range : String
      (cond [global "low high"] [(kind? f "fold") "q (+ q n)"] [else "0 n"])]
    [operator : String (string.copy (& f.operator))]
    (when
      scalar
      (set! text (subst text "(program-index)" (& lane)))
      (set! text (subst text "(program-count)" (& width))))
    (set!
      text
      (fill-body
        text
        t
        (&
          (if (kind? f "grid")
            (string.copy (& grid-index))
            "i"))
        lanes))
    (cond
      [(kind? f "rows") text]
      [(kind? f "bound")
        (if scalar
          (str_cat.str-cat
            "(let [i : i64 q] (while (< i (+ q n)) "
            text
            " (+= i 1)))")
          (str_cat.str-cat
            "(begin (set! low q) (set! high (+ q n)) (foreach ([i : i64 low high]) "
            text
            "))"))]
      [(kind? f "each")
        (if scalar
          (str_cat.str-cat
            "(let [i : i64 0] (while (< i n) "
            text
            " (+= i 1)))")
          (str_cat.str-cat "(foreach ([i : i64 0 n]) " text ")"))]
      [(kind? f "grid")
        (if scalar
          (str_cat.str-cat
            "(let [x1 : i64 (+ 2 n)] [y : i64 1] (while (< y (+ 1 q)) (let [x : i64 2] (while (< x x1) "
            text
            " (+= x 1))) (+= y 1)))")
          (str_cat.str-cat
            "(let [x1 : i64 (+ 2 n)] "
            (if global
              "(set! high (+ 1 q)) (foreach ([y : i64 1 high] [x : i64 2 x1]) "
              "(foreach ([y : i64 1 (+ 1 q)] [x : i64 2 x1]) ")
            text
            "))"))]
      [scalar
        (let
          [step : String
            (cond
              [(string.eq (& operator) "sum") "(+ z v)"]
              [(string.eq (& operator) "min") "(if (< v z) v z)"]
              [(string.eq (& operator) "max") "(if (> v z) v z)"]
              [(string.eq (& operator) "all") "(and z v)"]
              [else "(or z v)"])]
          [begins : String
            (if (kind? f "fold")
              "q"
              "0")]
          [ends : String
            (if (kind? f "fold")
              "(+ q n)"
              "n")]
          (str_cat.str-cat
            "(let [i : i64 "
            begins
            "] [z : $R "
            seed
            "] (while (< i "
            ends
            ") (let [v : $R "
            text
            "] (set! z "
            step
            "))"
            (if (kind? f "scan")
              " (set! (array-ref o i) z)"
              "")
            " (+= i 1))"
            (if (kind? f "scan")
              ""
              " (set! (array-ref o 0) z)")
            ")"))]
      [(kind? f "scan")
        (str_cat.str-cat
          (if global
            "(begin (set! low 0) (set! high n) (spmd-scan "
            "(begin (spmd-scan ")
          operator
          " ([i : i64 "
          range
          "] [z : $R "
          seed
          "]) "
          text
          " (set! (array-ref o i) z)))")]
      [else
        (str_cat.str-cat
          (if global
            "(begin (set! low q) (set! high (+ q n)) (set! (array-ref o 0) (spmd-reduce "
            "(begin (set! (array-ref o 0) (spmd-reduce ")
          operator
          " ([i : i64 "
          range
          "]) "
          seed
          " "
          text
          ")))")])))

(define (form-source [op : i64] [t : i64] [vector-bytes : i64]) : String
  (let
    [f : Form (form-of op)]
    [lanes : i64 (gang-lanes t vector-bytes)]
    [call : bool (string.eq (& f.name) "uniform_call")]
    [kernel : String (form-kernel (& f) t lanes false)]
    [loop : String (form-kernel (& f) t lanes true)]
    [text : String
      (subst
        (string.copy (& form-text))
        "$HELPERS"
        (&
          (if call
            (item-helpers op-call-bool t)
            "")))]
    ;; The uniform operand of the call is read before the loop.
    (when
      call
      (set!
        kernel
        (str_cat.str-cat "(let [v : $T (array-ref b (% n 9))] " kernel ")"))
      (set!
        loop
        (str_cat.str-cat "(let [v : $T (array-ref b (% n 9))] " loop ")")))
    (set! text (subst text "$KERNEL" (& kernel)))
    (set! text (subst text "$LOOP" (& loop)))
    (set! text (fill-enum text (= f.family 7)))
    (set! text (subst text "$ID" (& (item-id op t))))
    (for-types text t (form-result (& f) t))))

;; The call that checks a gang form.
(define (form-check [op : i64] [t : i64] [vector-bytes : i64] [variant : i64]) : String
  (let
    [f : Form (form-of op)]
    [lanes : i64 (gang-lanes t vector-bytes)]
    [name : String (type-name t)]
    [out : text_buf.TextBuf (text_buf.empty)]
    (text_buf.append!
      out
      (subst
        (for-types
          "  (forms_$T_$R! \"$ID\" v_$ID s_$ID "
          t
          (form-result (& f) t))
        "$ID"
        (& (item-id op t))))
    (text_buf.append!
      out
      (if (= f.data data-operands)
        (str_cat.str-cat "text_a_" (string.copy (& name)))
        (str_cat.str-cat "\"" (form-data (& f) t variant) "\"")))
    (text_buf.append!
      out
      (str_cat.str-cat
        (if (string.eq (& f.name) "shift_if")
          " text_counts_"
          " text_b_")
        name))
    (for [p (iterator.range 0 3)]
      (text_buf.append!
        out
        (str_cat.str-cat
          " \""
          (if (or f.masked (= p 2))
            (form-table (& f) t lanes variant p)
            "")
          "\"")))
    (for [k (iterator.range 0 5)]
      (text_buf.append!
        out
        (str_cat.str-cat
          " "
          (string.int->string
            (match k
              [0
                (if f.masked
                  0
                  2)]
              [1
                (cond
                  [(string.eq (& f.name) "loop_add") 2]
                  [(form-grid? (& f)) 1]
                  [(kind? (& f) "fold") 3]
                  [(kind? (& f) "fold0") 4]
                  [(kind? (& f) "bound") 5]
                  [else 0])]
              [2 (form-lengths (& f) t)]
              [3
                (cond
                  [(= f.family 11) 2]
                  [(string.contains (& f.name) "offset") 1]
                  [else 0])]
              [_ lanes])))))
    (text_buf.append!
      out
      (if f.per-length
        " true)\n"
        " false)\n"))
    (text_buf.render out)))

(define (gang-lanes [t : i64] [vector-bytes : i64]) : i64
  (if (= vector-bytes 0)
    1
    (/ vector-bytes (/ (type-bits t) 8))))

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
(define (wrong [id : (& id str)] [side : i64] [n : i64] [owned : i64] [first : i64] [p : i64] [fill : i64]
    [nan : i64] [o : (& (Slice i64))] [w0 : (& (Slice i64))] [w1 : (& (Slice i64))]) (:cold) : i64
  (let [bad : i64 0]
    (for [e (iterator.range 0 (array-length o))]
      (let [j : i64 (- e first)] [x : i64 (array-ref o e)]
        [w : i64 (cond [(or (< j 0) (>= j owned)) fill] [(picks? p j) (array-ref w1 j)] [else (array-ref w0 j)])]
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
            (foreach-kernel (slice-mut-view o 8 164) (& a) (& b) (& c) n (array-ref b $U))
            (loop-kernel (slice-mut-view o 8 164) (& a) (& b) (& c) n (array-ref b $U)))
          (for [j (iterator.range 0 180)]
            (let [x : $R (array-ref o j)] (set! (array-ref got j) $RTO)))
          (+= bad (wrong id side n n first p $RFILL $RNAN (& got) (& w0) (& w1))))))
    (finish id bad)))
")

;; Whether the selector of the element at index `$@` is set.
(define (picked-text [t : i64]) : String
  (cond
    [(= t type-bool) "(array-ref s $@)"]
    [(float? t) "(= (array-ref s $@) 1.0)"]
    [else "(= (array-ref s $@) 1)"]))

;; The kernel body over `i`, reading `a`, `b`, the selectors `s` and `u`.
(define (kernel-body [op : i64] [t : i64]) : String
  (let
    [picked : String (subst (picked-text t) "$@" "i")]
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
        [(= op op-if-offset)
          "(when $S (set! (array-ref o (+ i 3)) (array-ref a (+ i 1))))"]
        [(= op op-call-uniform) "(set! $O (h_$ID $A u))"]
        [(= op op-call-if) "(when $S (set! $O (h_$ID $A $B)))"]
        [(= op op-call-else)
          "(if $S (set! $O (h_$ID $A $B)) (set! $O (h_$ID $B $A)))"]
        [(or (= op op-call-pick) (= op op-call-bool))
          "(set! $O (h_$ID $A $B u))"]
        [(= op op-call-store) "(when $S (h_$ID o i $A $B))"]
        [(= op op-call-live)
          "(let [x : $T $A] [y : $T $B] [m : bool (= x y)] [r : $T (h_$ID x y)] (set! $O (if m (+ r x) (- r y))))"]
        [(= op op-call-across) "(set! $O (- (+ $A (h_$ID $A $B)) $B))"]
        [(= op op-call-twice) "(set! $O (h_$ID (h_$ID $A $B) $B))"]
        [(or (= op op-call-tail) (= op op-call-nested))
          "(set! $O (g_$ID $A $B))"]
        [(= op op-call-uniforms)
          "(set! $O (h_$ID $A u $1 $2 $3 $4 $5 $6 $7 $8 $9 $B))"]
        [(= op op-call-varying8)
          "(set! $O (h_$ID $A $B (+ $A $B) (- $A $B) (+ $A u) (- $B u) (+ $B $B) (- u $A)))"]
        [(= op op-call-varying9)
          "(set! $O (h_$ID $A $B (+ $A $B) (- $A $B) (+ $A u) (- $B u) (+ $B $B) (- u $A) (- $B $A)))"]
        [(= op op-call-masks3)
          "(let [x : $T $A] [y : $T $B] (set! $O (h_$ID x y $S (= x y) (= x u))))"]
        [(= op op-call-masks6)
          "(let [x : $T $A] [y : $T $B] (set! $O (h_$ID x y $S (= x y) (= x u) (= y u) (< x y) (< x u))))"]
        [else "(set! $O (h_$ID $A $B))"])]
    [compare : i64
      (cond
        [(and (>= op op-select) (< op op-store-if)) (- op op-select)]
        [(and (>= op op-compare) (< op op-select)) (- op op-compare)]
        [else 0])]
    (when
      (= op op-call-uniforms)
      (let
        [k : i64 1]
        (while (<= k 9)
          (let
            [digit : String (string.int->string k)]
            [name : String (str_cat.str-cat "$" (string.copy (& digit)))]
            [value : String
              (if (float? t)
                (str_cat.str-cat digit ".0")
                digit)]
            (set! text (subst text (& name) (& value))))
          (+= k 1))))
    (set! text (subst text "$S" (& picked)))
    (set! text (subst text "$C" (& (compare-spelling compare))))
    (set! text (subst text "$O" "(array-ref o i)"))
    (set! text (subst text "$A" "(array-ref a i)"))
    (subst text "$B" "(array-ref b i)")))

;; The helpers a call item needs. Lowering inlines up to 12 nodes, so each is
;; larger.
(define (item-helpers [op : i64] [t : i64]) : String
  (let
    [sum : String "(+ (+ (+ (+ (+ (+ x y) y) x) x) y) x)"]
    [head : String "(define (h_$ID [x : $T] [y : $T]) : $T "]
    (cond
      [(< op op-call) ""]
      [(= op op-call-pick)
        "(define (h_$ID [x : $T] [y : $T] [u : $T]) : $T (if (< x y) (if (= x u) y (if (= y u) u x)) (if (= y u) x (if (!= x u) (+ y y) u))))"]
      [(= op op-call-bool)
        "(define (h_$ID [x : $T] [y : $T] [u : $T]) : bool (if (< x y) (= x u) (if (= y u) (!= x u) (!= x y))))"]
      [(= op op-call-store)
        (str_cat.str-cat
          "(define (h_$ID [o : (&mut (Slice $T))] [i : i64] [x : $T] [y : $T]) : unit (set! (array-ref o i) "
          sum
          "))")]
      [(= op op-call-tail)
        (str_cat.str-cat
          head
          sum
          ")\n(define (g_$ID [x : $T] [y : $T]) : $T (let [z : $T (+ (+ (+ (+ x y) y) y) y)] (h_$ID y z)))")]
      [(= op op-call-nested)
        (str_cat.str-cat
          head
          sum
          ")\n(define (g_$ID [x : $T] [y : $T]) : $T (- (h_$ID x y) (+ (+ (+ (+ x y) y) y) y)))")]
      [(= op op-call-uniforms) (chain-helper t 12 "")]
      [(= op op-call-varying8) (chain-helper t 8 "")]
      [(= op op-call-varying9) (chain-helper t 9 "")]
      [(= op op-call-masks3) (chain-helper t 3 "bool")]
      [(= op op-call-masks6) (chain-helper t 6 "bool")]
      [else (str_cat.str-cat head sum ")")])))

;; A helper of `count` arguments `x0`.. that weighs them, or of `x`, `y` and
;; `count` masks `x0`.. that weighs what they pick.
(define (chain-helper [t : i64] [count : i64] [mask : (& str)]) : String
  (let
    [masks : bool (> (string.string-length mask) 0)]
    [params : text_buf.TextBuf (text_buf.empty)]
    [steps : text_buf.TextBuf (text_buf.empty)]
    [k : i64 0]
    (while (< k count)
      (let
        [name : String (str_cat.str-cat "x" (string.int->string k))]
        [value : String
          (if masks
            (str_cat.str-cat "(if " (string.copy (& name)) " x y)")
            (string.copy (& name)))]
        (text_buf.append!
          params
          (str_cat.str-cat
            " ["
            name
            (if masks
              " : bool]"
              " : $T]")))
        (text_buf.append!
          steps
          (str_cat.str-cat
            " [r"
            (string.int->string k)
            " : $T "
            (if (= k 0)
              value
              (let
                [last : String
                  (str_cat.str-cat "r" (string.int->string (- k 1)))]
                (str_cat.str-cat
                  (subst
                    (string.copy
                      (if (float? t)
                        "(- (+ $1 $1) "
                        "(- (+ (+ $1 $1) $1) "))
                    "$1"
                    (& last))
                  value
                  ")")))
            "]")))
      (+= k 1))
    (str_cat.str-cat
      "(define (h_$ID"
      (if masks
        " [x : $T] [y : $T]"
        "")
      (text_buf.render params)
      ") : $T (let"
      (text_buf.render steps)
      " r"
      (string.int->string (- count 1))
      "))")))

;; One item: its helpers, the kernel `v_`, its scalar loop `s_` and the test `t_`.
(define item-text : String
  "
$HELPERS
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
      (subst
        (subst (string.copy (& item-text)) "$HELPERS" (& (item-helpers op t)))
        "$BODY"
        (& (kernel-body op t)))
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

;; Whether a chosen item reads lanes of type `t` and writes lanes of type `r`.
(define (types-used? [family : i64] [t : i64] [r : i64] [chosen : (& str)]) : bool
  (let
    [op : i64 0]
    [used : bool false]
    (while (< op op-count)
      (when
        (and (chosen? family op t chosen) (= (result-type op t) r))
        (set! used true))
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

(define (driver-source [family : i64] [t : i64] [r : i64]) : String
  (for-types
    (subst
      (if (> family 6)
        (fill-enum (string.copy (& form-driver-text)) (= family 7))
        (string.copy (& driver-text)))
      "$U"
      (& (string.int->string (uniform-at (= family 6) t))))
    t
    r))

;; Every program of the campaign: seed modulo the families, and a later variant
;; of the integer operands for each further round. `mutation` is the driver's
;; negative control: `wrong` breaks one expected value, `drop` one kernel.
;; Only items whose id is one of the words of `chosen` are generated, unless
;; `chosen` is empty.
;; The results of gang forms are those for vectors of `vector-bytes` bytes, 0 in
;; scalar mode.
(define (generate
  [seed : i64]
  [mutation : (& str)]
  [vector-bytes : i64]
  [chosen : (& str)]) : Program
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
    (when (> family 6) (text_buf.append! body (string.copy (& gang-helpers))))
    (while (<= t type-bool)
      (let
        [same : bool (types-used? family t t chosen)]
        [bools : bool
          (and (!= t type-bool) (types-used? family t type-bool chosen))]
        (when same (text_buf.append! body (driver-source family t t)))
        (when bools (text_buf.append! body (driver-source family t type-bool)))
        (when
          (or same bools)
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
              (+= k 1)))))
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
                (text_buf.append!
                  body
                  (if (>= op op-form)
                    (form-source op t vector-bytes)
                    (item-source op t)))
                (text_buf.append!
                  calls
                  (if (>= op op-form)
                    (form-check op t vector-bytes variant)
                    (item-check
                      op
                      t
                      variant
                      (and first? (string.eq mutation "wrong"))))))))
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