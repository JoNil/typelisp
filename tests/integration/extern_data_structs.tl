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

(unsafe
  (extern (fill [base : i64]) : unit (:symbol "tl_structs_fill")))

(unsafe
  (extern (holds [base : i64]) : i64 (:symbol "tl_structs_holds")))

(unsafe
  (extern c-float-int (:symbol "tl_structs_float_int") : FloatInt))

(unsafe
  (extern c-one-float (:symbol "tl_structs_one_float") : OneFloat))

(unsafe
  (extern c-three-bytes (:symbol "tl_structs_three_bytes") : ThreeBytes))

(unsafe
  (extern c-one-word (:symbol "tl_structs_one_word") : OneWord))

(unsafe
  (extern c-one-double (:symbol "tl_structs_one_double") : OneDouble))

(unsafe
  (extern c-two-words (:symbol "tl_structs_two_words") : TwoWords))

(unsafe
  (extern c-two-doubles (:symbol "tl_structs_two_doubles") : TwoDoubles))

(unsafe
  (extern c-double-int (:symbol "tl_structs_double_int") : DoubleInt))

(unsafe
  (extern c-three-words (:symbol "tl_structs_three_words") : ThreeWords))

(unsafe
  (extern c-nested (:symbol "tl_structs_nested") : Nested))

(unsafe
  (extern c-color (:symbol "tl_structs_color") : Color))

(unsafe
  (extern c-shape (:symbol "tl_structs_shape") : Shape))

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
  (unsafe
    c-float-int))

(define (write-float-int [x : (&mut FloatInt)] [value : FloatInt])
  (:cold) : unit
  (set! (deref x) value))

(define (check-float-int [base : i64])
  (:cold) : i64
  (unsafe
    (fill base))
  (let
    [copy
      (unsafe
        c-float-int)]
    [returned (read-float-int)]
    [direct?
      (and
        (=
          (cast
            (unsafe
              c-float-int.a)
            : i64)
          (+ base 1))
        (=
          (cast
            (unsafe
              c-float-int.b)
            : i64)
          (+ base 2)))]
    [passed?
      (take-float-int
        (unsafe
          c-float-int)
        base)]
    [borrowed?
      (ok-float-int?
        (unsafe
          (& c-float-int))
        base)]
    (unsafe
      (fill 20))
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-float-int copy base)) 4]
      [(not (take-float-int returned base)) 5]
      [(not
          (take-float-int
            (unsafe
              c-float-int)
            20))
        6]
      [else
        (let
          [value (make-float-int 50)]
          (unsafe
            (set! c-float-int value)))
        (if (not
          (take-float-int
            (unsafe
              c-float-int)
            50))
          7
          (begin
            (unsafe
              (write-float-int (&mut c-float-int) copy))
            (if (take-float-int
              (unsafe
                c-float-int)
              base)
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
  (unsafe
    c-one-float))

(define (write-one-float [x : (&mut OneFloat)] [value : OneFloat])
  (:cold) : unit
  (set! (deref x) value))

(define (check-one-float [base : i64])
  (:cold) : i64
  (unsafe
    (fill base))
  (let
    [copy
      (unsafe
        c-one-float)]
    [returned (read-one-float)]
    [direct?
      (=
        (cast
          (unsafe
            c-one-float.a)
          : i64)
        (+ base 1))]
    [passed?
      (take-one-float
        (unsafe
          c-one-float)
        base)]
    [borrowed?
      (ok-one-float?
        (unsafe
          (& c-one-float))
        base)]
    (unsafe
      (fill 20))
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-one-float copy base)) 4]
      [(not (take-one-float returned base)) 5]
      [(not
          (take-one-float
            (unsafe
              c-one-float)
            20))
        6]
      [else
        (let
          [value (make-one-float 50)]
          (unsafe
            (set! c-one-float value)))
        (if (not
          (take-one-float
            (unsafe
              c-one-float)
            50))
          7
          (begin
            (unsafe
              (write-one-float (&mut c-one-float) copy))
            (if (take-one-float
              (unsafe
                c-one-float)
              base)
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
  (unsafe
    c-three-bytes))

(define (write-three-bytes [x : (&mut ThreeBytes)] [value : ThreeBytes])
  (:cold) : unit
  (set! (deref x) value))

(define (check-three-bytes [base : i64])
  (:cold) : i64
  (unsafe
    (fill base))
  (let
    [copy
      (unsafe
        c-three-bytes)]
    [returned (read-three-bytes)]
    [direct?
      (and
        (=
          (cast
            (unsafe
              c-three-bytes.a)
            : i64)
          (+ base 1))
        (=
          (cast
            (unsafe
              c-three-bytes.b)
            : i64)
          (+ base 2))
        (=
          (cast
            (unsafe
              c-three-bytes.c)
            : i64)
          (+ base 3)))]
    [passed?
      (take-three-bytes
        (unsafe
          c-three-bytes)
        base)]
    [borrowed?
      (ok-three-bytes?
        (unsafe
          (& c-three-bytes))
        base)]
    (unsafe
      (fill 20))
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-three-bytes copy base)) 4]
      [(not (take-three-bytes returned base)) 5]
      [(not
          (take-three-bytes
            (unsafe
              c-three-bytes)
            20))
        6]
      [else
        (let
          [value (make-three-bytes 50)]
          (unsafe
            (set! c-three-bytes value)))
        (if (not
          (take-three-bytes
            (unsafe
              c-three-bytes)
            50))
          7
          (begin
            (unsafe
              (write-three-bytes (&mut c-three-bytes) copy))
            (if (take-three-bytes
              (unsafe
                c-three-bytes)
              base)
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
  (unsafe
    c-one-word))

(define (write-one-word [x : (&mut OneWord)] [value : OneWord])
  (:cold) : unit
  (set! (deref x) value))

(define (check-one-word [base : i64])
  (:cold) : i64
  (unsafe
    (fill base))
  (let
    [copy
      (unsafe
        c-one-word)]
    [returned (read-one-word)]
    [direct?
      (=
        (cast
          (unsafe
            c-one-word.a)
          : i64)
        (+ base 1))]
    [passed?
      (take-one-word
        (unsafe
          c-one-word)
        base)]
    [borrowed?
      (ok-one-word?
        (unsafe
          (& c-one-word))
        base)]
    (unsafe
      (fill 20))
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-one-word copy base)) 4]
      [(not (take-one-word returned base)) 5]
      [(not
          (take-one-word
            (unsafe
              c-one-word)
            20))
        6]
      [else
        (let
          [value (make-one-word 50)]
          (unsafe
            (set! c-one-word value)))
        (if (not
          (take-one-word
            (unsafe
              c-one-word)
            50))
          7
          (begin
            (unsafe
              (write-one-word (&mut c-one-word) copy))
            (if (take-one-word
              (unsafe
                c-one-word)
              base)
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
  (unsafe
    c-one-double))

(define (write-one-double [x : (&mut OneDouble)] [value : OneDouble])
  (:cold) : unit
  (set! (deref x) value))

(define (check-one-double [base : i64])
  (:cold) : i64
  (unsafe
    (fill base))
  (let
    [copy
      (unsafe
        c-one-double)]
    [returned (read-one-double)]
    [direct?
      (=
        (cast
          (unsafe
            c-one-double.a)
          : i64)
        (+ base 1))]
    [passed?
      (take-one-double
        (unsafe
          c-one-double)
        base)]
    [borrowed?
      (ok-one-double?
        (unsafe
          (& c-one-double))
        base)]
    (unsafe
      (fill 20))
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-one-double copy base)) 4]
      [(not (take-one-double returned base)) 5]
      [(not
          (take-one-double
            (unsafe
              c-one-double)
            20))
        6]
      [else
        (let
          [value (make-one-double 50)]
          (unsafe
            (set! c-one-double value)))
        (if (not
          (take-one-double
            (unsafe
              c-one-double)
            50))
          7
          (begin
            (unsafe
              (write-one-double (&mut c-one-double) copy))
            (if (take-one-double
              (unsafe
                c-one-double)
              base)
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
  (unsafe
    c-two-words))

(define (write-two-words [x : (&mut TwoWords)] [value : TwoWords])
  (:cold) : unit
  (set! (deref x) value))

(define (check-two-words [base : i64])
  (:cold) : i64
  (unsafe
    (fill base))
  (let
    [copy
      (unsafe
        c-two-words)]
    [returned (read-two-words)]
    [direct?
      (and
        (=
          (cast
            (unsafe
              c-two-words.a)
            : i64)
          (+ base 1))
        (=
          (cast
            (unsafe
              c-two-words.b)
            : i64)
          (+ base 2)))]
    [passed?
      (take-two-words
        (unsafe
          c-two-words)
        base)]
    [borrowed?
      (ok-two-words?
        (unsafe
          (& c-two-words))
        base)]
    (unsafe
      (fill 20))
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-two-words copy base)) 4]
      [(not (take-two-words returned base)) 5]
      [(not
          (take-two-words
            (unsafe
              c-two-words)
            20))
        6]
      [else
        (let
          [value (make-two-words 50)]
          (unsafe
            (set! c-two-words value)))
        (if (not
          (take-two-words
            (unsafe
              c-two-words)
            50))
          7
          (begin
            (unsafe
              (write-two-words (&mut c-two-words) copy))
            (if (take-two-words
              (unsafe
                c-two-words)
              base)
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
  (unsafe
    c-two-doubles))

(define (write-two-doubles [x : (&mut TwoDoubles)] [value : TwoDoubles])
  (:cold) : unit
  (set! (deref x) value))

(define (check-two-doubles [base : i64])
  (:cold) : i64
  (unsafe
    (fill base))
  (let
    [copy
      (unsafe
        c-two-doubles)]
    [returned (read-two-doubles)]
    [direct?
      (and
        (=
          (cast
            (unsafe
              c-two-doubles.a.a)
            : i64)
          (+ base 1))
        (=
          (cast
            (unsafe
              c-two-doubles.b.a)
            : i64)
          (+ base 2)))]
    [passed?
      (take-two-doubles
        (unsafe
          c-two-doubles)
        base)]
    [borrowed?
      (ok-two-doubles?
        (unsafe
          (& c-two-doubles))
        base)]
    (unsafe
      (fill 20))
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-two-doubles copy base)) 4]
      [(not (take-two-doubles returned base)) 5]
      [(not
          (take-two-doubles
            (unsafe
              c-two-doubles)
            20))
        6]
      [else
        (let
          [value (make-two-doubles 50)]
          (unsafe
            (set! c-two-doubles value)))
        (if (not
          (take-two-doubles
            (unsafe
              c-two-doubles)
            50))
          7
          (begin
            (unsafe
              (write-two-doubles (&mut c-two-doubles) copy))
            (if (take-two-doubles
              (unsafe
                c-two-doubles)
              base)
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
  (unsafe
    c-double-int))

(define (write-double-int [x : (&mut DoubleInt)] [value : DoubleInt])
  (:cold) : unit
  (set! (deref x) value))

(define (check-double-int [base : i64])
  (:cold) : i64
  (unsafe
    (fill base))
  (let
    [copy
      (unsafe
        c-double-int)]
    [returned (read-double-int)]
    [direct?
      (and
        (=
          (cast
            (unsafe
              c-double-int.a)
            : i64)
          (+ base 1))
        (=
          (cast
            (unsafe
              c-double-int.b)
            : i64)
          (+ base 2)))]
    [passed?
      (take-double-int
        (unsafe
          c-double-int)
        base)]
    [borrowed?
      (ok-double-int?
        (unsafe
          (& c-double-int))
        base)]
    (unsafe
      (fill 20))
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-double-int copy base)) 4]
      [(not (take-double-int returned base)) 5]
      [(not
          (take-double-int
            (unsafe
              c-double-int)
            20))
        6]
      [else
        (let
          [value (make-double-int 50)]
          (unsafe
            (set! c-double-int value)))
        (if (not
          (take-double-int
            (unsafe
              c-double-int)
            50))
          7
          (begin
            (unsafe
              (write-double-int (&mut c-double-int) copy))
            (if (take-double-int
              (unsafe
                c-double-int)
              base)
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
  (unsafe
    c-three-words))

(define (write-three-words [x : (&mut ThreeWords)] [value : ThreeWords])
  (:cold) : unit
  (set! (deref x) value))

(define (check-three-words [base : i64])
  (:cold) : i64
  (unsafe
    (fill base))
  (let
    [copy
      (unsafe
        c-three-words)]
    [returned (read-three-words)]
    [direct?
      (and
        (=
          (cast
            (unsafe
              c-three-words.a)
            : i64)
          (+ base 1))
        (=
          (cast
            (unsafe
              c-three-words.b)
            : i64)
          (+ base 2))
        (=
          (cast
            (unsafe
              c-three-words.c)
            : i64)
          (+ base 3)))]
    [passed?
      (take-three-words
        (unsafe
          c-three-words)
        base)]
    [borrowed?
      (ok-three-words?
        (unsafe
          (& c-three-words))
        base)]
    (unsafe
      (fill 20))
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-three-words copy base)) 4]
      [(not (take-three-words returned base)) 5]
      [(not
          (take-three-words
            (unsafe
              c-three-words)
            20))
        6]
      [else
        (let
          [value (make-three-words 50)]
          (unsafe
            (set! c-three-words value)))
        (if (not
          (take-three-words
            (unsafe
              c-three-words)
            50))
          7
          (begin
            (unsafe
              (write-three-words (&mut c-three-words) copy))
            (if (take-three-words
              (unsafe
                c-three-words)
              base)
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
  (unsafe
    c-nested))

(define (write-nested [x : (&mut Nested)] [value : Nested])
  (:cold) : unit
  (set! (deref x) value))

(define (check-nested [base : i64])
  (:cold) : i64
  (unsafe
    (fill base))
  (let
    [copy
      (unsafe
        c-nested)]
    [returned (read-nested)]
    [direct?
      (and
        (=
          (unsafe
            c-nested.flag)
          (= base 0))
        (=
          (cast
            (unsafe
              c-nested.pair.a)
            : i64)
          (+ base 1))
        (=
          (cast
            (unsafe
              c-nested.pair.b)
            : i64)
          (+ base 2))
        (=
          (cast
            (unsafe
              c-nested.words.a)
            : i64)
          (+ base 3))
        (=
          (cast
            (unsafe
              c-nested.words.b)
            : i64)
          (+ base 4))
        (=
          (cast
            (unsafe
              (array-ref c-nested.items 0))
            : i64)
          (+ base 5))
        (=
          (cast
            (unsafe
              (array-ref c-nested.items 1))
            : i64)
          (+ base 6))
        (=
          (cast
            (unsafe
              (array-ref c-nested.items 2))
            : i64)
          (+ base 7)))]
    [passed?
      (take-nested
        (unsafe
          c-nested)
        base)]
    [borrowed?
      (ok-nested?
        (unsafe
          (& c-nested))
        base)]
    (unsafe
      (fill 20))
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-nested copy base)) 4]
      [(not (take-nested returned base)) 5]
      [(not
          (take-nested
            (unsafe
              c-nested)
            20))
        6]
      [else
        (let
          [value (make-nested 50)]
          (unsafe
            (set! c-nested value)))
        (if (not
          (take-nested
            (unsafe
              c-nested)
            50))
          7
          (begin
            (unsafe
              (write-nested (&mut c-nested) copy))
            (if (take-nested
              (unsafe
                c-nested)
              base)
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
  (unsafe
    c-color))

(define (write-color [x : (&mut Color)] [value : Color])
  (:cold) : unit
  (set! (deref x) value))

(define (check-color [base : i64])
  (:cold) : i64
  (unsafe
    (fill base))
  (let
    [copy
      (unsafe
        c-color)]
    [returned (read-color)]
    [direct?
      (match (unsafe
        c-color)
        [(Red) (!= base 0)]
        [(Green) (= base 0)])]
    [passed?
      (take-color
        (unsafe
          c-color)
        base)]
    [borrowed?
      (ok-color?
        (unsafe
          (& c-color))
        base)]
    (unsafe
      (fill 20))
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-color copy base)) 4]
      [(not (take-color returned base)) 5]
      [(not
          (take-color
            (unsafe
              c-color)
            20))
        6]
      [else
        (let
          [value (make-color 50)]
          (unsafe
            (set! c-color value)))
        (if (not
          (take-color
            (unsafe
              c-color)
            50))
          7
          (begin
            (unsafe
              (write-color (&mut c-color) copy))
            (if (take-color
              (unsafe
                c-color)
              base)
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
  (unsafe
    c-shape))

(define (write-shape [x : (&mut Shape)] [value : Shape])
  (:cold) : unit
  (set! (deref x) value))

(define (check-shape [base : i64])
  (:cold) : i64
  (unsafe
    (fill base))
  (let
    [copy
      (unsafe
        c-shape)]
    [returned (read-shape)]
    [direct?
      (match (unsafe
        c-shape)
        [(One _) false]
        [(Two a b)
          (and (= (cast a : i64) (+ base 1)) (= (cast b : i64) (+ base 2)))])]
    [passed?
      (take-shape
        (unsafe
          c-shape)
        base)]
    [borrowed?
      (ok-shape?
        (unsafe
          (& c-shape))
        base)]
    (unsafe
      (fill 20))
    (cond
      [(not direct?) 1]
      [(not passed?) 2]
      [(not borrowed?) 3]
      [(not (take-shape copy base)) 4]
      [(not (take-shape returned base)) 5]
      [(not
          (take-shape
            (unsafe
              c-shape)
            20))
        6]
      [else
        (let
          [value (make-shape 50)]
          (unsafe
            (set! c-shape value)))
        (if (not
          (take-shape
            (unsafe
              c-shape)
            50))
          7
          (begin
            (unsafe
              (write-shape (&mut c-shape) copy))
            (if (take-shape
              (unsafe
                c-shape)
              base)
              0
              8)))])))

;; Writes of the whole value and of each field, checked by C.
(define (write-all [base : i64])
  (:cold) : unit
  (let
    [value (make-float-int base)]
    (unsafe
      (set! c-float-int value)))
  (let
    [value (make-one-float base)]
    (unsafe
      (set! c-one-float value)))
  (let
    [value (make-three-bytes base)]
    (unsafe
      (set! c-three-bytes value)))
  (let
    [value (make-one-word base)]
    (unsafe
      (set! c-one-word value)))
  (let
    [value (make-one-double base)]
    (unsafe
      (set! c-one-double value)))
  (let
    [value (make-two-words base)]
    (unsafe
      (set! c-two-words value)))
  (let
    [value (make-two-doubles base)]
    (unsafe
      (set! c-two-doubles value)))
  (let
    [value (make-double-int base)]
    (unsafe
      (set! c-double-int value)))
  (let
    [value (make-three-words base)]
    (unsafe
      (set! c-three-words value)))
  (let
    [value (make-nested base)]
    (unsafe
      (set! c-nested value)))
  (let
    [value (make-color base)]
    (unsafe
      (set! c-color value)))
  (let
    [value (make-shape base)]
    (unsafe
      (set! c-shape value))))

(define (write-fields [base : i64])
  (:cold) : unit
  (let
    [value (cast (+ base 1) : f32)]
    (unsafe
      (set! c-float-int.a value)))
  (let
    [value (cast (+ base 2) : i32)]
    (unsafe
      (set! c-float-int.b value)))
  (let
    [value (cast (+ base 1) : f32)]
    (unsafe
      (set! c-one-float.a value)))
  (let
    [value (cast (+ base 1) : i8)]
    (unsafe
      (set! c-three-bytes.a value)))
  (let
    [value (cast (+ base 2) : i8)]
    (unsafe
      (set! c-three-bytes.b value)))
  (let
    [value (cast (+ base 3) : i8)]
    (unsafe
      (set! c-three-bytes.c value)))
  (let
    [value (+ base 1)]
    (unsafe
      (set! c-one-word.a value)))
  (let
    [value (cast (+ base 1) : f64)]
    (unsafe
      (set! c-one-double.a value)))
  (let
    [value (+ base 1)]
    (unsafe
      (set! c-two-words.a value)))
  (let
    [value (+ base 2)]
    (unsafe
      (set! c-two-words.b value)))
  (let
    [value (cast (+ base 1) : f64)]
    (unsafe
      (set! c-two-doubles.a.a value)))
  (let
    [value (cast (+ base 2) : f64)]
    (unsafe
      (set! c-two-doubles.b.a value)))
  (let
    [value (cast (+ base 1) : f64)]
    (unsafe
      (set! c-double-int.a value)))
  (let
    [value (+ base 2)]
    (unsafe
      (set! c-double-int.b value)))
  (let
    [value (+ base 1)]
    (unsafe
      (set! c-three-words.a value)))
  (let
    [value (cast (+ base 2) : f64)]
    (unsafe
      (set! c-three-words.b value)))
  (let
    [value (cast (+ base 3) : i16)]
    (unsafe
      (set! c-three-words.c value)))
  (let
    [value (= base 0)]
    (unsafe
      (set! c-nested.flag value)))
  (let
    [value (cast (+ base 1) : f32)]
    (unsafe
      (set! c-nested.pair.a value)))
  (let
    [value (cast (+ base 2) : i32)]
    (unsafe
      (set! c-nested.pair.b value)))
  (let
    [value (+ base 3)]
    (unsafe
      (set! c-nested.words.a value)))
  (let
    [value (+ base 4)]
    (unsafe
      (set! c-nested.words.b value)))
  (let
    [value (cast (+ base 5) : i32)]
    (unsafe
      (set! (array-ref c-nested.items 0) value)))
  (let
    [value (cast (+ base 6) : i32)]
    (unsafe
      (set! (array-ref c-nested.items 1) value)))
  (let
    [value (cast (+ base 7) : i32)]
    (unsafe
      (set! (array-ref c-nested.items 2) value)))
  (let
    [value (make-color base)]
    (unsafe
      (set! c-color value)))
  (let
    [value (make-shape base)]
    (unsafe
      (set! c-shape value))))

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
        (unsafe
          (fill 0))
        (write-all 30)
        (if (!=
          (unsafe
            (holds 30))
          1)
          1
          (begin
            (write-fields 0)
            (if (=
              (unsafe
                (holds 0))
              1)
              42
              2)))])))