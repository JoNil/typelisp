;; C449: `match` on enum lanes, whose payloads are gathered by lane numbers of the
;; payload's width: each integer type, `f32` and `bool`. The kernels run at every
;; length up to 131, so the enums pass through full gangs and tails, and every
;; result is that of a scalar loop. Exits 42.
(define slots : i64
  131)

;; Values with every bit in use.
(define (mix [j : i64]) : i64
  (let
    [x : i64 (* (+ j 1) 0x1e3779b97f4a7c15)]
    (bit-xor x (shr x 29))))

(defmacro (enum-suite
  [name : Expr]
  [none : Expr]
  [one : Expr]
  [two : Expr]
  [kernel : Expr]
  [suite : Expr]
  [value : Expr]
  [ty : type]) : Decls
  `(begin
    ;; Also false for an element written past the range.
    (define (,suite) : bool
      (let
        [e : (Array ,name 131) (make-array ,name 131)]
        [out : (Array ,ty 131) (make-array ,ty 131)]
        [old : ,ty (,value 1000)]
        [u : ,ty (,value 2000)]
        [ok : bool true]
        [j : i64 0]
        [n : i64 0]
        (while (< j slots)
          (set!
            (array-ref e j)
            (cond
              [(= (% (mix j) 3) 0) ,none]
              [(= (% j 2) 0) (,one (,value j))]
              [else (,two (,value (+ j 500)) (,value j))]))
          (set! (array-ref out j) old)
          (set! j (+ j 1)))
        (while (<= n slots)
          (,kernel (&mut out) (& e) u n)
          (set! j 0)
          (while (< j slots)
            (when
              (!=
                (array-ref out j)
                (cond [(>= j n) old] [(= (% (mix j) 3) 0) u] [else (,value j)]))
              (set! ok false))
            (set! (array-ref out j) old)
            (set! j (+ j 1)))
          (set! n (+ n 1)))
        ok))))

(define (value-i8 [j : i64]) : i8
  (cast (mix j) : i8))

(defenum LaneI8
  (NoneI8)
  (OneI8 i8)
  (TwoI8 i8 i8))

(define (match-i8
  [out : (&mut (Slice i8))]
  [e : (& (Slice LaneI8))]
  [u : i8]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (match (array-ref e i)
        [NoneI8 u]
        [(OneI8 x) x]
        [(TwoI8 x y) y]))))

(enum-suite LaneI8 NoneI8 OneI8 TwoI8 match-i8 suite-i8 value-i8 i8)

(define (value-u8 [j : i64]) : u8
  (cast (mix j) : u8))

(defenum LaneU8
  (NoneU8)
  (OneU8 u8)
  (TwoU8 u8 u8))

(define (match-u8
  [out : (&mut (Slice u8))]
  [e : (& (Slice LaneU8))]
  [u : u8]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (match (array-ref e i)
        [NoneU8 u]
        [(OneU8 x) x]
        [(TwoU8 x y) y]))))

(enum-suite LaneU8 NoneU8 OneU8 TwoU8 match-u8 suite-u8 value-u8 u8)

(define (value-i16 [j : i64]) : i16
  (cast (mix j) : i16))

(defenum LaneI16
  (NoneI16)
  (OneI16 i16)
  (TwoI16 i16 i16))

(define (match-i16
  [out : (&mut (Slice i16))]
  [e : (& (Slice LaneI16))]
  [u : i16]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (match (array-ref e i)
        [NoneI16 u]
        [(OneI16 x) x]
        [(TwoI16 x y) y]))))

(enum-suite LaneI16 NoneI16 OneI16 TwoI16 match-i16 suite-i16 value-i16 i16)

(define (value-u16 [j : i64]) : u16
  (cast (mix j) : u16))

(defenum LaneU16
  (NoneU16)
  (OneU16 u16)
  (TwoU16 u16 u16))

(define (match-u16
  [out : (&mut (Slice u16))]
  [e : (& (Slice LaneU16))]
  [u : u16]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (match (array-ref e i)
        [NoneU16 u]
        [(OneU16 x) x]
        [(TwoU16 x y) y]))))

(enum-suite LaneU16 NoneU16 OneU16 TwoU16 match-u16 suite-u16 value-u16 u16)

(define (value-i32 [j : i64]) : i32
  (cast (mix j) : i32))

(defenum LaneI32
  (NoneI32)
  (OneI32 i32)
  (TwoI32 i32 i32))

(define (match-i32
  [out : (&mut (Slice i32))]
  [e : (& (Slice LaneI32))]
  [u : i32]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (match (array-ref e i)
        [NoneI32 u]
        [(OneI32 x) x]
        [(TwoI32 x y) y]))))

(enum-suite LaneI32 NoneI32 OneI32 TwoI32 match-i32 suite-i32 value-i32 i32)

(define (value-u32 [j : i64]) : u32
  (cast (mix j) : u32))

(defenum LaneU32
  (NoneU32)
  (OneU32 u32)
  (TwoU32 u32 u32))

(define (match-u32
  [out : (&mut (Slice u32))]
  [e : (& (Slice LaneU32))]
  [u : u32]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (match (array-ref e i)
        [NoneU32 u]
        [(OneU32 x) x]
        [(TwoU32 x y) y]))))

(enum-suite LaneU32 NoneU32 OneU32 TwoU32 match-u32 suite-u32 value-u32 u32)

(define (value-i64 [j : i64]) : i64
  (cast (mix j) : i64))

(defenum LaneI64
  (NoneI64)
  (OneI64 i64)
  (TwoI64 i64 i64))

(define (match-i64
  [out : (&mut (Slice i64))]
  [e : (& (Slice LaneI64))]
  [u : i64]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (match (array-ref e i)
        [NoneI64 u]
        [(OneI64 x) x]
        [(TwoI64 x y) y]))))

(enum-suite LaneI64 NoneI64 OneI64 TwoI64 match-i64 suite-i64 value-i64 i64)

(define (value-u64 [j : i64]) : u64
  (cast (mix j) : u64))

(defenum LaneU64
  (NoneU64)
  (OneU64 u64)
  (TwoU64 u64 u64))

(define (match-u64
  [out : (&mut (Slice u64))]
  [e : (& (Slice LaneU64))]
  [u : u64]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (match (array-ref e i)
        [NoneU64 u]
        [(OneU64 x) x]
        [(TwoU64 x y) y]))))

(enum-suite LaneU64 NoneU64 OneU64 TwoU64 match-u64 suite-u64 value-u64 u64)

(define (value-f32 [j : i64]) : f32
  (cast (- (% j 251) 90) : f32))

(defenum LaneF32
  (NoneF32)
  (OneF32 f32)
  (TwoF32 f32 f32))

(define (match-f32
  [out : (&mut (Slice f32))]
  [e : (& (Slice LaneF32))]
  [u : f32]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (match (array-ref e i)
        [NoneF32 u]
        [(OneF32 x) x]
        [(TwoF32 x y) y]))))

(enum-suite LaneF32 NoneF32 OneF32 TwoF32 match-f32 suite-f32 value-f32 f32)

(define (value-f64 [j : i64]) : f64
  (cast (- (% j 251) 90) : f64))

(defenum LaneF64
  (NoneF64)
  (OneF64 f64)
  (TwoF64 f64 f64))

(define (match-f64
  [out : (&mut (Slice f64))]
  [e : (& (Slice LaneF64))]
  [u : f64]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (match (array-ref e i)
        [NoneF64 u]
        [(OneF64 x) x]
        [(TwoF64 x y) y]))))

(enum-suite LaneF64 NoneF64 OneF64 TwoF64 match-f64 suite-f64 value-f64 f64)

(define (value-bool [j : i64]) : bool
  (!= (bit-and (mix j) 8) 0))

(defenum LaneBool
  (NoneBool)
  (OneBool bool)
  (TwoBool bool bool))

(define (match-bool
  [out : (&mut (Slice bool))]
  [e : (& (Slice LaneBool))]
  [u : bool]
  [n : i64])
  (:cold) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (match (array-ref e i)
        [NoneBool u]
        [(OneBool x) x]
        [(TwoBool x y) y]))))

(enum-suite
  LaneBool
  NoneBool
  OneBool
  TwoBool
  match-bool
  suite-bool
  value-bool
  bool)

;; The `i64` payload is bound but not read, and eight of them would not fit in a
;; vector with `i32` lanes.
(defenum LaneUnread
  (NoneUnread)
  (OneUnread i32)
  (TwoUnread i64 i32))

(define (match-unread
  [e : (& (Slice LaneUnread))]
  [out : (&mut (Slice i32))]
  [u : i32]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (match (array-ref e i)
        [NoneUnread u]
        [(OneUnread x) x]
        [(TwoUnread x y) y]))))

(define (suite-unread) : bool
  (let
    [e : (Array LaneUnread 131) (make-array LaneUnread 131)]
    [out : (Array i32 131) (make-array i32 131)]
    [j : i64 0]
    (while (< j slots)
      (set!
        (array-ref e j)
        (cond
          [(= (% j 3) 0) NoneUnread]
          [(= (% j 3) 1) (OneUnread (cast (* j 5) : i32))]
          [else (TwoUnread (mix j) (cast (- 0 j) : i32))]))
      (set! j (+ j 1)))
    (match-unread (& e) (&mut out) 7 slots)
    (set! j 0)
    (while (< j slots)
      (unless
        (=
          (cast (array-ref out j) : i64)
          (cond [(= (% j 3) 0) 7] [(= (% j 3) 1) (* j 5)] [else (- 0 j)]))
        (return false))
      (set! j (+ j 1)))
    true))

;; The other way around: the lanes of the unread `i32` payload do not fill a
;; vector with `i64` lanes.
(defenum LaneNarrow
  (NoneNarrow)
  (OneNarrow i32)
  (TwoNarrow i32 i64))

(define (match-narrow
  [e : (& (Slice LaneNarrow))]
  [out : (&mut (Slice i64))]
  [u : i64]
  [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref out i)
      (match (array-ref e i)
        [NoneNarrow u]
        [(OneNarrow x) 9]
        [(TwoNarrow x y) y]))))

(define (suite-narrow) : bool
  (let
    [e : (Array LaneNarrow 131) (make-array LaneNarrow 131)]
    [out : (Array i64 131) (make-array i64 131)]
    [j : i64 0]
    (while (< j slots)
      (set!
        (array-ref e j)
        (cond
          [(= (% j 3) 0) NoneNarrow]
          [(= (% j 3) 1) (OneNarrow (cast (* j 5) : i32))]
          [else (TwoNarrow (cast j : i32) (mix j))]))
      (set! j (+ j 1)))
    (match-narrow (& e) (&mut out) 7 slots)
    (set! j 0)
    (while (< j slots)
      (unless
        (=
          (array-ref out j)
          (cond [(= (% j 3) 0) 7] [(= (% j 3) 1) 9] [else (mix j)]))
        (return false))
      (set! j (+ j 1)))
    true))

(define (main) : i64
  (cond
    [(not (suite-i8)) 1]
    [(not (suite-u8)) 2]
    [(not (suite-i16)) 3]
    [(not (suite-u16)) 4]
    [(not (suite-i32)) 5]
    [(not (suite-u32)) 6]
    [(not (suite-i64)) 7]
    [(not (suite-u64)) 8]
    [(not (suite-f32)) 9]
    [(not (suite-f64)) 10]
    [(not (suite-bool)) 11]
    [(not (suite-unread)) 12]
    [(not (suite-narrow)) 13]
    [else 42]))