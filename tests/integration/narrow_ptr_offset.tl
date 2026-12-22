;; #12587: `ptr-offset` scaled a computed i8, i16, i32, u8, u16 or u32 offset
;; from its raw register. Bits above a narrow value's own width are unspecified,
;; so a negative offset, or one whose wider computation left bits set, gave a
;; wild address. Every offset must first be extended by its own signedness.
;; Each failed check prints its name; the exit code is 42 when none fails.
(import stdlib.io)
(import stdlib.string)

(defstruct Cell
  (a i64)
  (b i64)
  (c i64))

(defstruct Offsets
  (i8s i8)
  (u8s u8)
  (i16s i16)
  (u16s u16)
  (i32s i32)
  (u32s u32))

;; Byte distance of `(ptr-offset p offset)` from `p`, by offset and element type.
(define (sub-offset
  [comptime T : type]
  [comptime E : type]
  [p : (MutPtr E)]
  [i : T]
  [j : T])
  (:cold) : i64
  (unsafe
    (- (cast (ptr->int (ptr-offset p (- i j))) : i64) (cast (ptr->int p) : i64))))

(define (sum-offset
  [comptime T : type]
  [comptime E : type]
  [p : (MutPtr E)]
  [i : T]
  [j : T])
  (:cold) : i64
  (unsafe
    (- (cast (ptr->int (ptr-offset p (+ i j))) : i64) (cast (ptr->int p) : i64))))

;; The cast leaves the upper bits of `k` in the register.
(define (cast-offset
  [comptime T : type]
  [comptime E : type]
  [p : (MutPtr E)]
  [k : i64])
  (:cold) : i64
  (unsafe
    (-
      (cast (ptr->int (ptr-offset p (cast k : T))) : i64)
      (cast (ptr->int p) : i64))))

(define (memory-offset
  [comptime T : type]
  [comptime E : type]
  [p : (MutPtr E)]
  [q : (MutPtr T)])
  (:cold) : i64
  (unsafe
    (-
      (cast (ptr->int (ptr-offset p (ptr-read q))) : i64)
      (cast (ptr->int p) : i64))))

(define (read-at [comptime T : type] [p : (MutPtr i64)] [i : T] [j : T])
  (:cold) : i64
  (unsafe
    (ptr-read (ptr-offset p (- i j)))))

(define (write-at
  [comptime T : type]
  [p : (MutPtr i64)]
  [i : T]
  [j : T]
  [value : i64])
  (:cold) : unit
  (unsafe
    (ptr-write! (ptr-offset p (- i j)) value)))

(define (read-cell-at [comptime T : type] [p : (MutPtr Cell)] [i : T] [j : T])
  (:cold) : i64
  (unsafe
    (ptr-read (ptr-offset p (- i j))).b))

(define (field-at [comptime T : type] [p : (MutPtr Cell)] [i : T] [j : T])
  (:cold) : i64
  (unsafe
    (deref (ptr-offset p (- i j))).c))

(define (set-field-at
  [comptime T : type]
  [p : (MutPtr Cell)]
  [i : T]
  [j : T]
  [value : i64])
  (:cold) : unit
  (unsafe
    (set! (deref (ptr-offset p (- i j))).c value)))

(define (wide-offset [p : (MutPtr Cell)] [i : i64] [j : i64])
  (:cold) : i64
  (unsafe
    (- (cast (ptr->int (ptr-offset p (- i j))) : i64) (cast (ptr->int p) : i64))))

;; Reads and writes through the offset pointer, at `at` elements from the middle.
(define (check-access
  [comptime T : type]
  [name : (& name str)]
  [xs : (MutPtr i64)]
  [cells : (MutPtr Cell)]
  [i : T]
  [j : T]
  [at : i64]) : i64
  (let
    [x : (MutPtr i64)
      (unsafe
        (ptr-offset xs at))]
    [cell : (MutPtr Cell)
      (unsafe
        (ptr-offset cells at))]
    [failed : i64 0]
    (unsafe
      (ptr-write! x 11)
      (ptr-write! cell (Cell 21 22 23)))
    (+= failed (check name "read" (read-at (type T) xs i j) 11))
    (+= failed (check name "read struct" (read-cell-at (type T) cells i j) 22))
    (+= failed (check name "read field" (field-at (type T) cells i j) 23))
    (write-at (type T) xs i j 31)
    (+=
      failed
      (check
        name
        "write"
        (unsafe
          (ptr-read x))
        31))
    (set-field-at (type T) cells i j 32)
    (+=
      failed
      (check
        name
        "write field"
        (unsafe
          (deref cell).c)
        32))
    failed))

(define (check
  [name : (& name str)]
  [what : (& what str)]
  [got : i64]
  [expected : i64]) : i64
  (if (= got expected)
    0
    (begin
      (io.println "{} {}: {} != {}" name what got expected)
      1)))

;; `(- low high)` and `(+ high high)` wrap at the width of `T`: `difference` and
;; `total` are their results. `value` is what `q` holds.
(define (check-type
  [comptime T : type]
  [name : (& name str)]
  [xs : (MutPtr i64)]
  [cells : (MutPtr Cell)]
  [q : (MutPtr T)]
  [low : T]
  [high : T]
  [difference : i64]
  [total : i64]
  [value : i64]
  [stale : i64]) : i64
  (+
    (check
      name
      "sub"
      (sub-offset (type T) (type i64) xs low high)
      (* 8 difference))
    (check
      name
      "sub struct"
      (sub-offset (type T) (type Cell) cells low high)
      (* 24 difference))
    (check name "sum" (sum-offset (type T) (type i64) xs high high) (* 8 total))
    (check
      name
      "sum struct"
      (sum-offset (type T) (type Cell) cells high high)
      (* 24 total))
    (check
      name
      "cast"
      (cast-offset (type T) (type i64) xs (+ stale value))
      (* 8 value))
    (check
      name
      "cast struct"
      (cast-offset (type T) (type Cell) cells (+ stale value))
      (* 24 value))
    (check name "load" (memory-offset (type T) (type i64) xs q) (* 8 value))
    (check
      name
      "load struct"
      (memory-offset (type T) (type Cell) cells q)
      (* 24 value))))

(define (field-offset [p : (MutPtr Cell)] [offsets : (& Offsets)] [which : i64])
  (:cold) : i64
  (unsafe
    (-
      (cast
        (ptr->int
          (cond
            [(= which 0) (ptr-offset p offsets.i8s)]
            [(= which 1) (ptr-offset p offsets.u8s)]
            [(= which 2) (ptr-offset p offsets.i16s)]
            [(= which 3) (ptr-offset p offsets.u16s)]
            [(= which 4) (ptr-offset p offsets.i32s)]
            [else (ptr-offset p offsets.u32s)]))
        : i64)
      (cast (ptr->int p) : i64))))

(define (main) : i64
  (let
    [xs : (Array i64 400) (make-array i64 400)]
    [cells : (Array Cell 400) (make-array Cell 400)]
    [x : (MutPtr i64)
      (unsafe
        (ptr-offset (ptr-cast (ptr-addr-of xs) : (MutPtr i64)) 200))]
    [cell : (MutPtr Cell)
      (unsafe
        (ptr-offset (ptr-cast (ptr-addr-of cells) : (MutPtr Cell)) 200))]
    [stale : i64 (shl (string.>int "3735928559") 32)]
    [offsets : Offsets (Offsets -5 200 -300 40000 -7 3000000000)]
    [failed : i64
      (+
        (check-type
          (type i8)
          "i8"
          x
          cell
          (unsafe
            (ptr-addr-of offsets.i8s))
          1
          100
          -99
          -56
          -5
          stale)
        (check-type
          (type u8)
          "u8"
          x
          cell
          (unsafe
            (ptr-addr-of offsets.u8s))
          1
          200
          57
          144
          200
          stale)
        (check-type
          (type i16)
          "i16"
          x
          cell
          (unsafe
            (ptr-addr-of offsets.i16s))
          1
          30000
          -29999
          -5536
          -300
          stale)
        (check-type
          (type u16)
          "u16"
          x
          cell
          (unsafe
            (ptr-addr-of offsets.u16s))
          1
          60000
          5537
          54464
          40000
          stale)
        (check-type
          (type i32)
          "i32"
          x
          cell
          (unsafe
            (ptr-addr-of offsets.i32s))
          1
          2000000000
          -1999999999
          -294967296
          -7
          stale)
        (check-type
          (type u32)
          "u32"
          x
          cell
          (unsafe
            (ptr-addr-of offsets.u32s))
          1
          4000000000
          294967297
          3705032704
          3000000000
          stale)
        (check "i8" "field" (field-offset cell (& offsets) 0) (* 24 -5))
        (check "u8" "field" (field-offset cell (& offsets) 1) (* 24 200))
        (check "i16" "field" (field-offset cell (& offsets) 2) (* 24 -300))
        (check "u16" "field" (field-offset cell (& offsets) 3) (* 24 40000))
        (check "i32" "field" (field-offset cell (& offsets) 4) (* 24 -7))
        (check
          "u32"
          "field"
          (field-offset cell (& offsets) 5)
          (* 24 3000000000))
        (check "i64" "sub struct" (wide-offset cell 1 200) (* 24 -199)))]
    ;; A wild access would crash before the checks above are reported.
    (when (> failed 0) (return 1))
    (if (=
      0
      (+
        (check-access (type i8) "i8" x cell 1 100 -99)
        (check-access (type u8) "u8" x cell 100 200 156)
        (check-access (type i16) "i16" x cell 1 200 -199)
        (check-access (type u16) "u16" x cell 100 65500 136)
        (check-access (type i32) "i32" x cell 1 200 -199)
        (check-access (type u32) "u32" x cell 10 4294967290 16)))
      42
      1)))