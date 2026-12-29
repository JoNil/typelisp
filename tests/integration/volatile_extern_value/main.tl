;; The volatile pointer helpers used as function values: as an argument, a
;; global, a struct field, through a lambda and from another module (#11809).
(import dep as d)

(unsafe
  (extern (load64 [p : (MutPtr i64)]) : i64 (:symbol "tl_volatile_i64_load_ptr")))

(unsafe
  (extern (store64 [p : (MutPtr i64)] [value : i64]) : unit (:symbol "tl_volatile_i64_store_ptr")))

(unsafe
  (extern (load32 [p : (MutPtr i32)]) : i32 (:symbol "tl_volatile_i32_load_ptr")))

(unsafe
  (extern (store32 [p : (MutPtr i32)] [value : i32]) : unit (:symbol "tl_volatile_i32_store_ptr")))

(defstruct Ops
  (load (-> (MutPtr i64) i64))
  (store (-> (MutPtr i64) i64 unit)))

(define global-load : (-> (MutPtr i64) i64)
  (unsafe
    load64))

(define (read64 [f : (-> (MutPtr i64) i64)] [p : (MutPtr i64)])
  (:cold) : i64
  (f p))

(define (write64
  [f : (-> (MutPtr i64) i64 unit)]
  [p : (MutPtr i64)]
  [value : i64])
  (:cold) : unit
  (f p value))

(define (read32 [f : (-> (MutPtr i32) i32)] [p : (MutPtr i32)])
  (:cold) : i32
  (f p))

(define (write32
  [f : (-> (MutPtr i32) i32 unit)]
  [p : (MutPtr i32)]
  [value : i32])
  (:cold) : unit
  (f p value))

(define (through [ops : Ops] [p : (MutPtr i64)])
  (:cold) : i64
  (ops.store p (+ (ops.load p) 1))
  (ops.load p))

(define (nested)
  (:cold) : (-> (MutPtr i64) i64)
  (lambda ([p : (MutPtr i64)]) : i64
    (read64
      (unsafe
        load64)
      p)))

(define (main) : i64
  (let
    [wide : (Array i64 3) (array 1 2 3)]
    [narrow : (Array i32 3)
      (array (cast 1 : i32) (cast -7 : i32) (cast 3 : i32))]
    [w : (MutPtr i64)
      (unsafe
        (ptr-addr-of (array-ref wide 1)))]
    [n : (MutPtr i32)
      (unsafe
        (ptr-addr-of (array-ref narrow 1)))]
    [signed : i32
      (read32
        (unsafe
          load32)
        n)]
    (write64
      (unsafe
        store64)
      w
      9223372036854775000)
    (write32
      (unsafe
        store32)
      n
      (cast 5 : i32))
    (if (and
      (= signed (cast -7 : i32))
      (=
        (read64
          (unsafe
            load64)
          w)
        9223372036854775000)
      (= (global-load w) 9223372036854775000)
      (= ((nested) w) 9223372036854775000)
      (=
        (read64
          (unsafe
            d.peek)
          w)
        9223372036854775000)
      (=
        (read64
          (unsafe
            d.tl_volatile_i64_load_ptr)
          w)
        9223372036854775000)
      (=
        (through
          (Ops
            (unsafe
              load64)
            (unsafe
              store64))
          w)
        9223372036854775001)
      (=
        (read32
          (unsafe
            load32)
          n)
        (cast 5 : i32))
      (= (array-ref wide 0) 1)
      (= (array-ref wide 2) 3)
      (= (array-ref narrow 0) (cast 1 : i32))
      (= (array-ref narrow 2) (cast 3 : i32)))
      42
      1)))