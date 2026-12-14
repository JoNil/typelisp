;; A struct or enum that C defines is read in place, as a global of this program
;; is (#11766). The C side follows each symbol with nonzero bytes. `fill` stores
;; its place in the struct plus BASE in each field, and `holds` checks that. `main`
;; returns 42, or 10 times the number of the first wrong type plus its check.
(defstruct FloatInt
  (a f32)
  (b i32))

(defstruct OneFloat
  (a f32))

(defstruct ThreeBytes
  (a i8)
  (b i8)
  (c i8))

(defstruct OneWord
  (a i64))

(defstruct OneDouble
  (a f64))

(defstruct TwoWords
  (a i64)
  (b i64))

(defstruct TwoDoubles
  (a OneDouble)
  (b OneDouble))

(defstruct DoubleInt
  (a f64)
  (b i64))

(defstruct ThreeWords
  (a i64)
  (b f64)
  (c i16))

(defstruct Nested
  (flag bool)
  (pair FloatInt)
  (words TwoWords)
  (items (Array i32 3)))

(defenum Color
  (Red)
  (Green))

(defenum Shape
  (One i64)
  (Two f64 i32))

(extern (fill [base : i64]) : unit (:symbol "tl_structs_fill"))
(extern (holds [base : i64]) : i64 (:symbol "tl_structs_holds"))
(extern c-float-int (:symbol "tl_structs_float_int") : FloatInt)
(extern c-one-float (:symbol "tl_structs_one_float") : OneFloat)
(extern c-three-bytes (:symbol "tl_structs_three_bytes") : ThreeBytes)
(extern c-one-word (:symbol "tl_structs_one_word") : OneWord)
(extern c-one-double (:symbol "tl_structs_one_double") : OneDouble)
(extern c-two-words (:symbol "tl_structs_two_words") : TwoWords)
(extern c-two-doubles (:symbol "tl_structs_two_doubles") : TwoDoubles)
(extern c-double-int (:symbol "tl_structs_double_int") : DoubleInt)
(extern c-three-words (:symbol "tl_structs_three_words") : ThreeWords)
(extern c-nested (:symbol "tl_structs_nested") : Nested)
(extern c-color (:symbol "tl_structs_color") : Color)
(extern c-shape (:symbol "tl_structs_shape") : Shape)

(define (make-float-int [base : i64])
  (:cold) : FloatInt
  (FloatInt (cast (+ base 1) : f32) (cast (+ base 2) : i32)))

(define (ok-float-int? [x : (& FloatInt)] [base : i64])
  (:cold) : bool
  (and (= (cast x.a : i64) (+ base 1)) (= (cast x.b : i64) (+ base 2))))

(define (take-float-int [x : FloatInt] [base : i64])
  (:cold) : bool
  (ok-float-int? (& x) base))

(define (read-float-int)
  (:cold) : FloatInt
  c-float-int)

(define (write-float-int [x : (&mut FloatInt)] [value : FloatInt])
  (:cold) : unit
  (set! (deref x) value))

(define (check-float-int [base : i64])
  (:cold) : i64
  (fill base)
  (let
    [copy c-float-int]
    [returned (read-float-int)]
    [direct?
      (and
        (= (cast c-float-int.a : i64) (+ base 1))
        (= (cast c-float-int.b : i64) (+ base 2)))]
    [passed? (take-float-int c-float-int base)]
    [borrowed? (ok-float-int? (& c-float-int) base)]
    (fill 20)
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-float-int copy base)) 4]
      [(not (take-float-int returned base)) 5]
      [(not (take-float-int c-float-int 20)) 6]
      [else
        (set! c-float-int (make-float-int 50))
        (if (not (take-float-int c-float-int 50))
          7
          (begin
            (write-float-int (&mut c-float-int) copy)
            (if (take-float-int c-float-int base)
              0
              8)))])))

(define (make-one-float [base : i64])
  (:cold) : OneFloat
  (OneFloat (cast (+ base 1) : f32)))

(define (ok-one-float? [x : (& OneFloat)] [base : i64])
  (:cold) : bool
  (= (cast x.a : i64) (+ base 1)))

(define (take-one-float [x : OneFloat] [base : i64])
  (:cold) : bool
  (ok-one-float? (& x) base))

(define (read-one-float)
  (:cold) : OneFloat
  c-one-float)

(define (write-one-float [x : (&mut OneFloat)] [value : OneFloat])
  (:cold) : unit
  (set! (deref x) value))

(define (check-one-float [base : i64])
  (:cold) : i64
  (fill base)
  (let
    [copy c-one-float]
    [returned (read-one-float)]
    [direct? (= (cast c-one-float.a : i64) (+ base 1))]
    [passed? (take-one-float c-one-float base)]
    [borrowed? (ok-one-float? (& c-one-float) base)]
    (fill 20)
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-one-float copy base)) 4]
      [(not (take-one-float returned base)) 5]
      [(not (take-one-float c-one-float 20)) 6]
      [else
        (set! c-one-float (make-one-float 50))
        (if (not (take-one-float c-one-float 50))
          7
          (begin
            (write-one-float (&mut c-one-float) copy)
            (if (take-one-float c-one-float base)
              0
              8)))])))

(define (make-three-bytes [base : i64])
  (:cold) : ThreeBytes
  (ThreeBytes
    (cast (+ base 1) : i8)
    (cast (+ base 2) : i8)
    (cast (+ base 3) : i8)))

(define (ok-three-bytes? [x : (& ThreeBytes)] [base : i64])
  (:cold) : bool
  (and
    (= (cast x.a : i64) (+ base 1))
    (= (cast x.b : i64) (+ base 2))
    (= (cast x.c : i64) (+ base 3))))

(define (take-three-bytes [x : ThreeBytes] [base : i64])
  (:cold) : bool
  (ok-three-bytes? (& x) base))

(define (read-three-bytes)
  (:cold) : ThreeBytes
  c-three-bytes)

(define (write-three-bytes [x : (&mut ThreeBytes)] [value : ThreeBytes])
  (:cold) : unit
  (set! (deref x) value))

(define (check-three-bytes [base : i64])
  (:cold) : i64
  (fill base)
  (let
    [copy c-three-bytes]
    [returned (read-three-bytes)]
    [direct?
      (and
        (= (cast c-three-bytes.a : i64) (+ base 1))
        (= (cast c-three-bytes.b : i64) (+ base 2))
        (= (cast c-three-bytes.c : i64) (+ base 3)))]
    [passed? (take-three-bytes c-three-bytes base)]
    [borrowed? (ok-three-bytes? (& c-three-bytes) base)]
    (fill 20)
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-three-bytes copy base)) 4]
      [(not (take-three-bytes returned base)) 5]
      [(not (take-three-bytes c-three-bytes 20)) 6]
      [else
        (set! c-three-bytes (make-three-bytes 50))
        (if (not (take-three-bytes c-three-bytes 50))
          7
          (begin
            (write-three-bytes (&mut c-three-bytes) copy)
            (if (take-three-bytes c-three-bytes base)
              0
              8)))])))

(define (make-one-word [base : i64])
  (:cold) : OneWord
  (OneWord (+ base 1)))

(define (ok-one-word? [x : (& OneWord)] [base : i64])
  (:cold) : bool
  (= (cast x.a : i64) (+ base 1)))

(define (take-one-word [x : OneWord] [base : i64])
  (:cold) : bool
  (ok-one-word? (& x) base))

(define (read-one-word)
  (:cold) : OneWord
  c-one-word)

(define (write-one-word [x : (&mut OneWord)] [value : OneWord])
  (:cold) : unit
  (set! (deref x) value))

(define (check-one-word [base : i64])
  (:cold) : i64
  (fill base)
  (let
    [copy c-one-word]
    [returned (read-one-word)]
    [direct? (= (cast c-one-word.a : i64) (+ base 1))]
    [passed? (take-one-word c-one-word base)]
    [borrowed? (ok-one-word? (& c-one-word) base)]
    (fill 20)
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-one-word copy base)) 4]
      [(not (take-one-word returned base)) 5]
      [(not (take-one-word c-one-word 20)) 6]
      [else
        (set! c-one-word (make-one-word 50))
        (if (not (take-one-word c-one-word 50))
          7
          (begin
            (write-one-word (&mut c-one-word) copy)
            (if (take-one-word c-one-word base)
              0
              8)))])))

(define (make-one-double [base : i64])
  (:cold) : OneDouble
  (OneDouble (cast (+ base 1) : f64)))

(define (ok-one-double? [x : (& OneDouble)] [base : i64])
  (:cold) : bool
  (= (cast x.a : i64) (+ base 1)))

(define (take-one-double [x : OneDouble] [base : i64])
  (:cold) : bool
  (ok-one-double? (& x) base))

(define (read-one-double)
  (:cold) : OneDouble
  c-one-double)

(define (write-one-double [x : (&mut OneDouble)] [value : OneDouble])
  (:cold) : unit
  (set! (deref x) value))

(define (check-one-double [base : i64])
  (:cold) : i64
  (fill base)
  (let
    [copy c-one-double]
    [returned (read-one-double)]
    [direct? (= (cast c-one-double.a : i64) (+ base 1))]
    [passed? (take-one-double c-one-double base)]
    [borrowed? (ok-one-double? (& c-one-double) base)]
    (fill 20)
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-one-double copy base)) 4]
      [(not (take-one-double returned base)) 5]
      [(not (take-one-double c-one-double 20)) 6]
      [else
        (set! c-one-double (make-one-double 50))
        (if (not (take-one-double c-one-double 50))
          7
          (begin
            (write-one-double (&mut c-one-double) copy)
            (if (take-one-double c-one-double base)
              0
              8)))])))

(define (make-two-words [base : i64])
  (:cold) : TwoWords
  (TwoWords (+ base 1) (+ base 2)))

(define (ok-two-words? [x : (& TwoWords)] [base : i64])
  (:cold) : bool
  (and (= (cast x.a : i64) (+ base 1)) (= (cast x.b : i64) (+ base 2))))

(define (take-two-words [x : TwoWords] [base : i64])
  (:cold) : bool
  (ok-two-words? (& x) base))

(define (read-two-words)
  (:cold) : TwoWords
  c-two-words)

(define (write-two-words [x : (&mut TwoWords)] [value : TwoWords])
  (:cold) : unit
  (set! (deref x) value))

(define (check-two-words [base : i64])
  (:cold) : i64
  (fill base)
  (let
    [copy c-two-words]
    [returned (read-two-words)]
    [direct?
      (and
        (= (cast c-two-words.a : i64) (+ base 1))
        (= (cast c-two-words.b : i64) (+ base 2)))]
    [passed? (take-two-words c-two-words base)]
    [borrowed? (ok-two-words? (& c-two-words) base)]
    (fill 20)
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-two-words copy base)) 4]
      [(not (take-two-words returned base)) 5]
      [(not (take-two-words c-two-words 20)) 6]
      [else
        (set! c-two-words (make-two-words 50))
        (if (not (take-two-words c-two-words 50))
          7
          (begin
            (write-two-words (&mut c-two-words) copy)
            (if (take-two-words c-two-words base)
              0
              8)))])))

(define (make-two-doubles [base : i64])
  (:cold) : TwoDoubles
  (TwoDoubles
    (OneDouble (cast (+ base 1) : f64))
    (OneDouble (cast (+ base 2) : f64))))

(define (ok-two-doubles? [x : (& TwoDoubles)] [base : i64])
  (:cold) : bool
  (and (= (cast x.a.a : i64) (+ base 1)) (= (cast x.b.a : i64) (+ base 2))))

(define (take-two-doubles [x : TwoDoubles] [base : i64])
  (:cold) : bool
  (ok-two-doubles? (& x) base))

(define (read-two-doubles)
  (:cold) : TwoDoubles
  c-two-doubles)

(define (write-two-doubles [x : (&mut TwoDoubles)] [value : TwoDoubles])
  (:cold) : unit
  (set! (deref x) value))

(define (check-two-doubles [base : i64])
  (:cold) : i64
  (fill base)
  (let
    [copy c-two-doubles]
    [returned (read-two-doubles)]
    [direct?
      (and
        (= (cast c-two-doubles.a.a : i64) (+ base 1))
        (= (cast c-two-doubles.b.a : i64) (+ base 2)))]
    [passed? (take-two-doubles c-two-doubles base)]
    [borrowed? (ok-two-doubles? (& c-two-doubles) base)]
    (fill 20)
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-two-doubles copy base)) 4]
      [(not (take-two-doubles returned base)) 5]
      [(not (take-two-doubles c-two-doubles 20)) 6]
      [else
        (set! c-two-doubles (make-two-doubles 50))
        (if (not (take-two-doubles c-two-doubles 50))
          7
          (begin
            (write-two-doubles (&mut c-two-doubles) copy)
            (if (take-two-doubles c-two-doubles base)
              0
              8)))])))

(define (make-double-int [base : i64])
  (:cold) : DoubleInt
  (DoubleInt (cast (+ base 1) : f64) (+ base 2)))

(define (ok-double-int? [x : (& DoubleInt)] [base : i64])
  (:cold) : bool
  (and (= (cast x.a : i64) (+ base 1)) (= (cast x.b : i64) (+ base 2))))

(define (take-double-int [x : DoubleInt] [base : i64])
  (:cold) : bool
  (ok-double-int? (& x) base))

(define (read-double-int)
  (:cold) : DoubleInt
  c-double-int)

(define (write-double-int [x : (&mut DoubleInt)] [value : DoubleInt])
  (:cold) : unit
  (set! (deref x) value))

(define (check-double-int [base : i64])
  (:cold) : i64
  (fill base)
  (let
    [copy c-double-int]
    [returned (read-double-int)]
    [direct?
      (and
        (= (cast c-double-int.a : i64) (+ base 1))
        (= (cast c-double-int.b : i64) (+ base 2)))]
    [passed? (take-double-int c-double-int base)]
    [borrowed? (ok-double-int? (& c-double-int) base)]
    (fill 20)
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-double-int copy base)) 4]
      [(not (take-double-int returned base)) 5]
      [(not (take-double-int c-double-int 20)) 6]
      [else
        (set! c-double-int (make-double-int 50))
        (if (not (take-double-int c-double-int 50))
          7
          (begin
            (write-double-int (&mut c-double-int) copy)
            (if (take-double-int c-double-int base)
              0
              8)))])))

(define (make-three-words [base : i64])
  (:cold) : ThreeWords
  (ThreeWords (+ base 1) (cast (+ base 2) : f64) (cast (+ base 3) : i16)))

(define (ok-three-words? [x : (& ThreeWords)] [base : i64])
  (:cold) : bool
  (and
    (= (cast x.a : i64) (+ base 1))
    (= (cast x.b : i64) (+ base 2))
    (= (cast x.c : i64) (+ base 3))))

(define (take-three-words [x : ThreeWords] [base : i64])
  (:cold) : bool
  (ok-three-words? (& x) base))

(define (read-three-words)
  (:cold) : ThreeWords
  c-three-words)

(define (write-three-words [x : (&mut ThreeWords)] [value : ThreeWords])
  (:cold) : unit
  (set! (deref x) value))

(define (check-three-words [base : i64])
  (:cold) : i64
  (fill base)
  (let
    [copy c-three-words]
    [returned (read-three-words)]
    [direct?
      (and
        (= (cast c-three-words.a : i64) (+ base 1))
        (= (cast c-three-words.b : i64) (+ base 2))
        (= (cast c-three-words.c : i64) (+ base 3)))]
    [passed? (take-three-words c-three-words base)]
    [borrowed? (ok-three-words? (& c-three-words) base)]
    (fill 20)
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-three-words copy base)) 4]
      [(not (take-three-words returned base)) 5]
      [(not (take-three-words c-three-words 20)) 6]
      [else
        (set! c-three-words (make-three-words 50))
        (if (not (take-three-words c-three-words 50))
          7
          (begin
            (write-three-words (&mut c-three-words) copy)
            (if (take-three-words c-three-words base)
              0
              8)))])))

(define (make-nested [base : i64])
  (:cold) : Nested
  (Nested
    (= base 0)
    (FloatInt (cast (+ base 1) : f32) (cast (+ base 2) : i32))
    (TwoWords (+ base 3) (+ base 4))
    (array
      (cast (+ base 5) : i32)
      (cast (+ base 6) : i32)
      (cast (+ base 7) : i32))))

(define (ok-nested? [x : (& Nested)] [base : i64])
  (:cold) : bool
  (and
    (= x.flag (= base 0))
    (= (cast x.pair.a : i64) (+ base 1))
    (= (cast x.pair.b : i64) (+ base 2))
    (= (cast x.words.a : i64) (+ base 3))
    (= (cast x.words.b : i64) (+ base 4))
    (= (cast (array-ref x.items 0) : i64) (+ base 5))
    (= (cast (array-ref x.items 1) : i64) (+ base 6))
    (= (cast (array-ref x.items 2) : i64) (+ base 7))))

(define (take-nested [x : Nested] [base : i64])
  (:cold) : bool
  (ok-nested? (& x) base))

(define (read-nested)
  (:cold) : Nested
  c-nested)

(define (write-nested [x : (&mut Nested)] [value : Nested])
  (:cold) : unit
  (set! (deref x) value))

(define (check-nested [base : i64])
  (:cold) : i64
  (fill base)
  (let
    [copy c-nested]
    [returned (read-nested)]
    [direct?
      (and
        (= c-nested.flag (= base 0))
        (= (cast c-nested.pair.a : i64) (+ base 1))
        (= (cast c-nested.pair.b : i64) (+ base 2))
        (= (cast c-nested.words.a : i64) (+ base 3))
        (= (cast c-nested.words.b : i64) (+ base 4))
        (= (cast (array-ref c-nested.items 0) : i64) (+ base 5))
        (= (cast (array-ref c-nested.items 1) : i64) (+ base 6))
        (= (cast (array-ref c-nested.items 2) : i64) (+ base 7)))]
    [passed? (take-nested c-nested base)]
    [borrowed? (ok-nested? (& c-nested) base)]
    (fill 20)
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-nested copy base)) 4]
      [(not (take-nested returned base)) 5]
      [(not (take-nested c-nested 20)) 6]
      [else
        (set! c-nested (make-nested 50))
        (if (not (take-nested c-nested 50))
          7
          (begin
            (write-nested (&mut c-nested) copy)
            (if (take-nested c-nested base)
              0
              8)))])))

(define (make-color [base : i64])
  (:cold) : Color
  (if (= base 0)
    (Green)
    (Red)))

(define (ok-color? [x : (& Color)] [base : i64])
  (:cold) : bool
  (match (deref x)
    [(Red) (!= base 0)]
    [(Green) (= base 0)]))

(define (take-color [x : Color] [base : i64])
  (:cold) : bool
  (ok-color? (& x) base))

(define (read-color)
  (:cold) : Color
  c-color)

(define (write-color [x : (&mut Color)] [value : Color])
  (:cold) : unit
  (set! (deref x) value))

(define (check-color [base : i64])
  (:cold) : i64
  (fill base)
  (let
    [copy c-color]
    [returned (read-color)]
    [direct?
      (match c-color
        [(Red) (!= base 0)]
        [(Green) (= base 0)])]
    [passed? (take-color c-color base)]
    [borrowed? (ok-color? (& c-color) base)]
    (fill 20)
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-color copy base)) 4]
      [(not (take-color returned base)) 5]
      [(not (take-color c-color 20)) 6]
      [else
        (set! c-color (make-color 50))
        (if (not (take-color c-color 50))
          7
          (begin
            (write-color (&mut c-color) copy)
            (if (take-color c-color base)
              0
              8)))])))

(define (make-shape [base : i64])
  (:cold) : Shape
  (Two (cast (+ base 1) : f64) (cast (+ base 2) : i32)))

(define (ok-shape? [x : (& Shape)] [base : i64])
  (:cold) : bool
  (match (deref x)
    [(One _) false]
    [(Two a b)
      (and (= (cast a : i64) (+ base 1)) (= (cast b : i64) (+ base 2)))]))

(define (take-shape [x : Shape] [base : i64])
  (:cold) : bool
  (ok-shape? (& x) base))

(define (read-shape)
  (:cold) : Shape
  c-shape)

(define (write-shape [x : (&mut Shape)] [value : Shape])
  (:cold) : unit
  (set! (deref x) value))

(define (check-shape [base : i64])
  (:cold) : i64
  (fill base)
  (let
    [copy c-shape]
    [returned (read-shape)]
    [direct?
      (match c-shape
        [(One _) false]
        [(Two a b)
          (and (= (cast a : i64) (+ base 1)) (= (cast b : i64) (+ base 2)))])]
    [passed? (take-shape c-shape base)]
    [borrowed? (ok-shape? (& c-shape) base)]
    (fill 20)
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-shape copy base)) 4]
      [(not (take-shape returned base)) 5]
      [(not (take-shape c-shape 20)) 6]
      [else
        (set! c-shape (make-shape 50))
        (if (not (take-shape c-shape 50))
          7
          (begin
            (write-shape (&mut c-shape) copy)
            (if (take-shape c-shape base)
              0
              8)))])))

;; Writes of the whole value and of each field, checked by C.
(define (write-all [base : i64])
  (:cold) : unit
  (set! c-float-int (make-float-int base))
  (set! c-one-float (make-one-float base))
  (set! c-three-bytes (make-three-bytes base))
  (set! c-one-word (make-one-word base))
  (set! c-one-double (make-one-double base))
  (set! c-two-words (make-two-words base))
  (set! c-two-doubles (make-two-doubles base))
  (set! c-double-int (make-double-int base))
  (set! c-three-words (make-three-words base))
  (set! c-nested (make-nested base))
  (set! c-color (make-color base))
  (set! c-shape (make-shape base)))

(define (write-fields [base : i64])
  (:cold) : unit
  (set! c-float-int.a (cast (+ base 1) : f32))
  (set! c-float-int.b (cast (+ base 2) : i32))
  (set! c-one-float.a (cast (+ base 1) : f32))
  (set! c-three-bytes.a (cast (+ base 1) : i8))
  (set! c-three-bytes.b (cast (+ base 2) : i8))
  (set! c-three-bytes.c (cast (+ base 3) : i8))
  (set! c-one-word.a (+ base 1))
  (set! c-one-double.a (cast (+ base 1) : f64))
  (set! c-two-words.a (+ base 1))
  (set! c-two-words.b (+ base 2))
  (set! c-two-doubles.a.a (cast (+ base 1) : f64))
  (set! c-two-doubles.b.a (cast (+ base 2) : f64))
  (set! c-double-int.a (cast (+ base 1) : f64))
  (set! c-double-int.b (+ base 2))
  (set! c-three-words.a (+ base 1))
  (set! c-three-words.b (cast (+ base 2) : f64))
  (set! c-three-words.c (cast (+ base 3) : i16))
  (set! c-nested.flag (= base 0))
  (set! c-nested.pair.a (cast (+ base 1) : f32))
  (set! c-nested.pair.b (cast (+ base 2) : i32))
  (set! c-nested.words.a (+ base 3))
  (set! c-nested.words.b (+ base 4))
  (set! (array-ref c-nested.items 0) (cast (+ base 5) : i32))
  (set! (array-ref c-nested.items 1) (cast (+ base 6) : i32))
  (set! (array-ref c-nested.items 2) (cast (+ base 7) : i32))
  (set! c-color (make-color base))
  (set! c-shape (make-shape base)))

(define (first-error [codes : (Array i64 12)]) : i64
  (let
    [place : i64 0]
    (for [code codes]
      (+= place 1)
      (when (!= code 0) (return (+ (* 10 place) code))))
    0))

(define (main) : i64
  (let
    [error
      (first-error
        (array
          (check-float-int 0)
          (check-one-float 0)
          (check-three-bytes 0)
          (check-one-word 0)
          (check-one-double 0)
          (check-two-words 0)
          (check-two-doubles 0)
          (check-double-int 0)
          (check-three-words 0)
          (check-nested 0)
          (check-color 0)
          (check-shape 0)))]
    (cond
      [(!= error 0) error]
      [else
        (fill 0)
        (write-all 30)
        (if (!= (holds 30) 1)
          1
          (begin
            (write-fields 0)
            (if (= (holds 0) 1)
              42
              2)))])))