;; A spliced operand reads back as the same value of the same type.
(import stdlib.string)
(import stdlib.comptime)

(defmacro (keep-i8 [name : Expr] [n : i8]) : Decls
  `(define (,name) : bool
    (let
      [x ,n]
      [same : i8 x]
      (= same (ann ,n : i8)))))

(defmacro (value-i8 [name : Expr] [n : i8]) : Decls
  `(define (,name) : i8
    ,n))

(keep-i8 keep-i8-min (ann -128 : i8))

(value-i8 i8-min (ann -128 : i8))

(value-i8 i8-min-literal -128)

(keep-i8 keep-i8-max (ann 127 : i8))

(value-i8 i8-max (ann 127 : i8))

(value-i8 i8-max-literal 127)

(defmacro (keep-u8 [name : Expr] [n : u8]) : Decls
  `(define (,name) : bool
    (let
      [x ,n]
      [same : u8 x]
      (= same (ann ,n : u8)))))

(defmacro (value-u8 [name : Expr] [n : u8]) : Decls
  `(define (,name) : u8
    ,n))

(keep-u8 keep-u8-min (ann 0 : u8))

(value-u8 u8-min (ann 0 : u8))

(value-u8 u8-min-literal 0)

(keep-u8 keep-u8-max (ann 255 : u8))

(value-u8 u8-max (ann 255 : u8))

(value-u8 u8-max-literal 255)

(defmacro (keep-i16 [name : Expr] [n : i16]) : Decls
  `(define (,name) : bool
    (let
      [x ,n]
      [same : i16 x]
      (= same (ann ,n : i16)))))

(defmacro (value-i16 [name : Expr] [n : i16]) : Decls
  `(define (,name) : i16
    ,n))

(keep-i16 keep-i16-min (ann -32768 : i16))

(value-i16 i16-min (ann -32768 : i16))

(value-i16 i16-min-literal -32768)

(keep-i16 keep-i16-max (ann 32767 : i16))

(value-i16 i16-max (ann 32767 : i16))

(value-i16 i16-max-literal 32767)

(defmacro (keep-u16 [name : Expr] [n : u16]) : Decls
  `(define (,name) : bool
    (let
      [x ,n]
      [same : u16 x]
      (= same (ann ,n : u16)))))

(defmacro (value-u16 [name : Expr] [n : u16]) : Decls
  `(define (,name) : u16
    ,n))

(keep-u16 keep-u16-min (ann 0 : u16))

(value-u16 u16-min (ann 0 : u16))

(value-u16 u16-min-literal 0)

(keep-u16 keep-u16-max (ann 65535 : u16))

(value-u16 u16-max (ann 65535 : u16))

(value-u16 u16-max-literal 65535)

(defmacro (keep-i32 [name : Expr] [n : i32]) : Decls
  `(define (,name) : bool
    (let
      [x ,n]
      [same : i32 x]
      (= same (ann ,n : i32)))))

(defmacro (value-i32 [name : Expr] [n : i32]) : Decls
  `(define (,name) : i32
    ,n))

(keep-i32 keep-i32-min (ann -2147483648 : i32))

(value-i32 i32-min (ann -2147483648 : i32))

(value-i32 i32-min-literal -2147483648)

(keep-i32 keep-i32-max (ann 2147483647 : i32))

(value-i32 i32-max (ann 2147483647 : i32))

(value-i32 i32-max-literal 2147483647)

(defmacro (keep-u32 [name : Expr] [n : u32]) : Decls
  `(define (,name) : bool
    (let
      [x ,n]
      [same : u32 x]
      (= same (ann ,n : u32)))))

(defmacro (value-u32 [name : Expr] [n : u32]) : Decls
  `(define (,name) : u32
    ,n))

(keep-u32 keep-u32-min (ann 0 : u32))

(value-u32 u32-min (ann 0 : u32))

(value-u32 u32-min-literal 0)

(keep-u32 keep-u32-max (ann 4294967295 : u32))

(value-u32 u32-max (ann 4294967295 : u32))

(value-u32 u32-max-literal 4294967295)

(defmacro (keep-i64 [name : Expr] [n : i64]) : Decls
  `(define (,name) : bool
    (let
      [x ,n]
      [same : i64 x]
      (= same (ann ,n : i64)))))

(defmacro (value-i64 [name : Expr] [n : i64]) : Decls
  `(define (,name) : i64
    ,n))

(keep-i64 keep-i64-min (ann -9223372036854775808 : i64))

(value-i64 i64-min (ann -9223372036854775808 : i64))

(value-i64 i64-min-literal -9223372036854775808)

(keep-i64 keep-i64-max (ann 9223372036854775807 : i64))

(value-i64 i64-max (ann 9223372036854775807 : i64))

(value-i64 i64-max-literal 9223372036854775807)

(defmacro (keep-u64 [name : Expr] [n : u64]) : Decls
  `(define (,name) : bool
    (let
      [x ,n]
      [same : u64 x]
      (= same (ann ,n : u64)))))

(defmacro (value-u64 [name : Expr] [n : u64]) : Decls
  `(define (,name) : u64
    ,n))

(keep-u64 keep-u64-min (ann 0 : u64))

(value-u64 u64-min (ann 0 : u64))

(value-u64 u64-min-literal 0)

(keep-u64 keep-u64-max (ann 18446744073709551615 : u64))

(value-u64 u64-max (ann 18446744073709551615 : u64))

(value-u64 u64-max-literal 18446744073709551615)

(value-u64 high (+ (ann 9223372036854775807 : u64) 1))

(defmacro (text [name : Expr] [s : String]) : Decls
  `(define (,name) : String
    ,s))

(text text-0 "")

(text joined-0 (comptime.string-append "" ""))

(text text-1 "q\"q")

(text joined-1 (comptime.string-append "q\"q" "q\"q"))

(text text-2 "back\\slash")

(text joined-2 (comptime.string-append "back\\slash" "back\\slash"))

(text text-3 "line\nfeed\ttab\rend")

(text
  joined-3
  (comptime.string-append "line\nfeed\ttab\rend" "line\nfeed\ttab\rend"))

(text text-4 "é漢😀")

(text joined-4 (comptime.string-append "é漢😀" "é漢😀"))

(text text-5 "`(,x) ; \0")

(text joined-5 (comptime.string-append "`(,x) ; \0" "`(,x) ; \0"))

(define (main) : i64
  (if (and
    (keep-i8-min)
    (= (i8-min) -128)
    (= (i8-min-literal) -128)
    (keep-i8-max)
    (= (i8-max) 127)
    (= (i8-max-literal) 127)
    (keep-u8-min)
    (= (u8-min) 0)
    (= (u8-min-literal) 0)
    (keep-u8-max)
    (= (u8-max) 255)
    (= (u8-max-literal) 255)
    (keep-i16-min)
    (= (i16-min) -32768)
    (= (i16-min-literal) -32768)
    (keep-i16-max)
    (= (i16-max) 32767)
    (= (i16-max-literal) 32767)
    (keep-u16-min)
    (= (u16-min) 0)
    (= (u16-min-literal) 0)
    (keep-u16-max)
    (= (u16-max) 65535)
    (= (u16-max-literal) 65535)
    (keep-i32-min)
    (= (i32-min) -2147483648)
    (= (i32-min-literal) -2147483648)
    (keep-i32-max)
    (= (i32-max) 2147483647)
    (= (i32-max-literal) 2147483647)
    (keep-u32-min)
    (= (u32-min) 0)
    (= (u32-min-literal) 0)
    (keep-u32-max)
    (= (u32-max) 4294967295)
    (= (u32-max-literal) 4294967295)
    (keep-i64-min)
    (= (i64-min) -9223372036854775808)
    (= (i64-min-literal) -9223372036854775808)
    (keep-i64-max)
    (= (i64-max) 9223372036854775807)
    (= (i64-max-literal) 9223372036854775807)
    (keep-u64-min)
    (= (u64-min) 0)
    (= (u64-min-literal) 0)
    (keep-u64-max)
    (= (u64-max) 18446744073709551615)
    (= (u64-max-literal) 18446744073709551615)
    (= (high) 9223372036854775808)
    (string.eq (text-0) "")
    (string.eq (joined-0) "")
    (string.eq (text-1) "q\"q")
    (string.eq (joined-1) "q\"qq\"q")
    (string.eq (text-2) "back\\slash")
    (string.eq (joined-2) "back\\slashback\\slash")
    (string.eq (text-3) "line\nfeed\ttab\rend")
    (string.eq (joined-3) "line\nfeed\ttab\rendline\nfeed\ttab\rend")
    (string.eq (text-4) "é漢😀")
    (string.eq (joined-4) "é漢😀é漢😀")
    (string.eq (text-5) "`(,x) ; \0")
    (string.eq (joined-5) "`(,x) ; \0`(,x) ; \0"))
    42
    13))