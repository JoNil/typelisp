;; Unsafe extern data and functions as values inside `unsafe` (SPEC 4.3.1).
(defmacro (declare-data [name : Expr] [symbol : Expr] [ty : Expr]) : Decls
  `(unsafe
    (extern ,name (:symbol ,symbol) : ,ty)))

(defmacro (declare-safe [name : Expr] [symbol : Expr]) : Decls
  `(unsafe
    (extern (,name [phase : i64]) : i64 (:symbol ,symbol) (:safe))))

(unsafe
  (extern foreign-word (:symbol "tl-data-word") : i64))

(unsafe
  (extern foreign-float (:symbol "tl_data_float") : f32))

(declare-data foreign-byte "tl_data_byte" u8)

(unsafe
  (extern plain : i64))

(unsafe
  (extern (raw-check [phase : i64]) : i64 (:symbol "tl_data_check")))

(unsafe
  (extern (check-data [phase : i64]) : i64 (:symbol "tl_data_check") (:safe)))

(declare-safe generated-check "tl_data_check")

(defstruct Hooks
  (check (-> i64 i64)))

;; `early` runs before `late` is declared: only a static initializer is set.
(define (call-late) : i64
  (late 1))

(define early : i64
  (call-late))
(define late : (-> i64 i64)
  (unsafe
    raw-check))
(define annotated : (-> i64 i64)
  (unsafe
    (ann raw-check : (-> i64 i64))))
(define safe-value : (-> i64 i64)
  check-data)

(define (apply-check [check : (-> i64 i64)] [phase : i64])
  (:cold) : i64
  (check phase))

(define (pick [raw : bool])
  (:cold) : (-> i64 i64)
  (if raw
    (unsafe
      raw-check)
    generated-check))

(define (store [value : i64])
  (:cold) : unit
  (unsafe
    (set! foreign-word value)
    (set! foreign-float 13.5)
    (set! foreign-byte (cast 254 : u8))
    (set! plain 17)
    (+= plain 2)))

(define (main) : i64
  (let
    [raw : (-> i64 i64)
      (unsafe
        raw-check)]
    [hooks : Hooks
      (unsafe
        (Hooks raw-check))]
    [sum : i64 0]
    (when
      (unsafe
        (or
          (!= foreign-word 7)
          (!= (cast foreign-byte : i64) 255)
          (!= plain 17)))
      (return 1))
    (when (!= early 0) (return 2))
    (store 40)
    (+= sum (apply-check raw 0))
    (+= sum (apply-check check-data 0))
    (+= sum (apply-check (pick true) 0))
    (+= sum (apply-check (pick false) 0))
    (+= sum (hooks.check 0))
    (+= sum (late 0))
    (+= sum (annotated 0))
    (+= sum (safe-value 0))
    (+= sum (generated-check 0))
    (+=
      sum
      (unsafe
        (raw-check 0)))
    (when (!= sum 10) (return 3))
    (unsafe
      (ptr-write! (ptr-addr-of foreign-word) 42)
      (ptr-write! (ptr-addr-of foreign-float) 15.25)
      (ptr-write! (ptr-addr-of foreign-byte) (cast 253 : u8))
      (ptr-write! (ptr-addr-of plain) 21))
    (if (= (check-data 1) 1)
      (unsafe
        foreign-word)
      4)))