;; A String in a C extern signature is `struct { const char *ptr; int64_t len; }`
;; by value (SPEC 4.3). The callers are cold, so each function value is called
;; through its pointer. Exits 42, or the number of the first failed check.
(import stdlib.string)

(unsafe
  (extern (after0 [s : String] [y : i64] [z : f64]) : i64 (:symbol "tl_cabi_string_0")))

(unsafe
  (extern (after1 [a : i64] [s : String] [y : i64] [z : f64]) : i64 (:symbol "tl_cabi_string_1")))

(unsafe
  (extern (after2 [a : i64] [b : i64] [s : String] [y : i64] [z : f64]) : i64 (:symbol "tl_cabi_string_2")))

(unsafe
  (extern (after3
    [a : i64]
    [b : i64]
    [c : i64]
    [s : String]
    [y : i64]
    [z : f64]) : i64 (:symbol "tl_cabi_string_3")))

(unsafe
  (extern (after4
    [a : i64]
    [b : i64]
    [c : i64]
    [d : i64]
    [s : String]
    [y : i64]
    [z : f64]) : i64 (:symbol "tl_cabi_string_4")))

(unsafe
  (extern (after5
    [a : i64]
    [b : i64]
    [c : i64]
    [d : i64]
    [e : i64]
    [s : String]
    [y : i64]
    [z : f64]) : i64 (:symbol "tl_cabi_string_5")))

(unsafe
  (extern (after6
    [a : i64]
    [b : i64]
    [c : i64]
    [d : i64]
    [e : i64]
    [f : i64]
    [s : String]
    [y : i64]
    [z : f64]) : i64 (:symbol "tl_cabi_string_6")))

(unsafe
  (extern (floats
    [a : f64]
    [b : i64]
    [c : f64]
    [d : i64]
    [s : String]
    [e : i64]) : i64 (:symbol "tl_cabi_string_floats")))

(unsafe
  (extern (two
    [a : i64]
    [b : i64]
    [c : i64]
    [s : String]
    [t : String]
    [e : i64]) : i64 (:symbol "tl_cabi_string_two")))

(unsafe
  (extern (make [from : i64] [len : i64]) : String (:symbol "tl_cabi_string_make")))

(unsafe
  (extern (tail [s : String] [from : i64]) : String (:symbol "tl_cabi_string_tail")))

(define (value0 [f : (-> String i64 f64 i64)])
  (:cold) : i64
  (f "789" 8 9.0))

(define (value4 [f : (-> i64 i64 i64 i64 String i64 f64 i64)])
  (:cold) : i64
  (f 1 2 3 4 "789" 8 9.0))

(define (value5 [f : (-> i64 i64 i64 i64 i64 String i64 f64 i64)])
  (:cold) : i64
  (f 1 2 3 4 5 "789" 8 9.0))

(define (value6 [f : (-> i64 i64 i64 i64 i64 i64 String i64 f64 i64)])
  (:cold) : i64
  (f 1 2 3 4 5 6 "789" 8 9.0))

(define (value-two [f : (-> i64 i64 i64 String String i64 i64)])
  (:cold) : i64
  (f 1 2 3 "456" "789" 5))

(define (value-make [f : (-> i64 i64 String)])
  (:cold) : String
  (f 2 3))

(define (value-tail [f : (-> String i64 String)] [s : String])
  (:cold) : String
  (f s 2))

(define (main) : i64
  (cond
    [(!=
        (unsafe
          (after0 "789" 8 9.0))
        78989)
      1]
    [(!=
        (unsafe
          (after1 1 "789" 8 9.0))
        1078989)
      2]
    [(!=
        (unsafe
          (after2 1 2 "789" 8 9.0))
        12078989)
      3]
    [(!=
        (unsafe
          (after3 1 2 3 "789" 8 9.0))
        123078989)
      4]
    [(!=
        (unsafe
          (after4 1 2 3 4 "789" 8 9.0))
        1234078989)
      5]
    [(!=
        (unsafe
          (after5 1 2 3 4 5 "789" 8 9.0))
        12345078989)
      6]
    [(!=
        (unsafe
          (after6 1 2 3 4 5 6 "789" 8 9.0))
        123456078989)
      7]
    [(!=
        (unsafe
          (floats 1.5 2 2.5 4 "789" 6))
        32547896)
      8]
    [(!=
        (unsafe
          (two 1 2 3 "456" "789" 5))
        1234567895)
      9]
    ;; Bytes built at run time, not a literal.
    [(!=
        (let
          [s : String (string.int->string 789)]
          (unsafe
            (after5 1 2 3 4 5 s 8 9.0)))
        12345078989)
      10]
    [(!=
        (value0
          (unsafe
            after0))
        78989)
      11]
    [(!=
        (value4
          (unsafe
            after4))
        1234078989)
      12]
    [(!=
        (value5
          (unsafe
            after5))
        12345078989)
      13]
    [(!=
        (value6
          (unsafe
            after6))
        123456078989)
      14]
    [(!=
        (value-two
          (unsafe
            two))
        1234567895)
      15]
    [(not
        (string.eq
          (unsafe
            (make 2 3))
          "345"))
      16]
    [(not
        (string.eq
          (value-make
            (unsafe
              make))
          "345"))
      17]
    [(not
        (string.eq
          (unsafe
            (tail "56789" 2))
          "789"))
      18]
    [(not
        (string.eq
          (value-tail
            (unsafe
              tail)
            (string.int->string 56789))
          "789"))
      19]
    ;; A result goes straight back to C.
    [(!=
        (let
          [s : String
            (unsafe
              (tail "56789" 2))]
          (unsafe
            (after5 1 2 3 4 5 s 8 9.0)))
        12345078989)
      20]
    [else 42]))