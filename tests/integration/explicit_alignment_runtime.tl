;; Runtime alignment guarantees for `(:align N)` up to 4096 on both ordinary
;; and `(:repr c)` structs across stack locals, globals (.data and .bss),
;; Box, fixed arrays, dynamic arrays (including push! growth), enums, tuples,
;; closures, by-value params/returns, and with-escape clone-out.
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.vector)

(defstruct Ordinary16
  (:align 16)
  (x i64))

(defstruct Ordinary32
  (:align 32)
  (tag u8)
  (val i64))

(defstruct Ordinary64
  (:align 64)
  (a i64)
  (b i64))

(defstruct Ordinary256
  (:align 256)
  (a i64)
  (b u8))

(defstruct Ordinary4096
  (:align 4096)
  (a i64)
  (b i64))

(defstruct FieldAligned64
  (head u8)
  (mid i64 (:align 64))
  (tail u8))

(defstruct ReprC64
  (:repr c)
  (:align 64)
  (tag u8)
  (data i64 (:align 32)))

(defstruct ReprC4096
  (:repr c)
  (:align 4096)
  (v i64))

(defstruct MustUseAligned32
  (:must-use)
  (:align 32)
  (code i64))

(defstruct BorrowedAligned32
  (:lifetimes a)
  (:align 32)
  (slot (& a i64)))

(define cleanup-count : i64
  0)

(define (record-cleanup [v : i64]) : unit
  (set! cleanup-count (+ cleanup-count v)))

(defstruct CleanupAligned64
  (:cleanup cleanup-aligned-64)
  (:align 64)
  (token i64 (:cleanup record-cleanup)))

(import (vector.vector CleanupAligned64) as cleanup_vec)

(defenum PayloadEnum
  (Empty)
  (Small i64)
  (Line Ordinary64)
  (Page Ordinary4096))

(defmacro (define-aligned-wrapper [name : Expr] [elem : type]) : Decls
  `(defstruct ,name
    (:align 64)
    (tag u8)
    (item ,elem)))

(define-aligned-wrapper WrappedI64 i64)

(define (aligned? [addr : u64] [n : i64]) : bool
  (= (% addr (cast n : u64)) (cast 0 : u64)))

(defmacro (ref-addr [r : Expr]) : Expr
  `(unsafe
    (ptr-read (ptr-cast (__tl_array-data (array ,r)) : (Ptr u64)))))

;; Globals: interleave odd-8-byte globals with initialized (.data) and
;; runtime-initialized (.bss) over-aligned globals.
(define pad-data-0 : i64
  11)
(define static-data-64 : (Array Ordinary64 2)
  (array (Ordinary64 111 222) (Ordinary64 333 444)))
(define pad-data-1 : i64
  22)
(define static-data-4096 : (Array Ordinary4096 1)
  (array (Ordinary4096 555 666)))
(define pad-data-2 : i64
  33)
(define pad-g0 : i64
  1)
(define init-g16 : Ordinary16
  (Ordinary16 116))
(define pad-g1 : i64
  2)
(define init-g64 : Ordinary64
  (Ordinary64 164 264))
(define pad-g2 : i64
  3)
(define init-g4096 : Ordinary4096
  (Ordinary4096 14096 24096))
(define pad-g3 : i64
  4)

(define (make-runtime-64 [a : i64] [b : i64]) : Ordinary64
  (Ordinary64 a b))

(define (make-runtime-256 [a : i64]) : Ordinary256
  (Ordinary256 a (cast 7 : u8)))

(define (make-runtime-4096 [a : i64] [b : i64]) : Ordinary4096
  (Ordinary4096 a b))

(define rt-g64 : Ordinary64
  (make-runtime-64 364 464))
(define pad-g4 : i64
  5)
(define rt-g256 : Ordinary256
  (make-runtime-256 256))
(define pad-g5 : i64
  6)
(define rt-g4096 : Ordinary4096
  (make-runtime-4096 34096 44096))
(define rt-genum : PayloadEnum
  (PayloadEnum.Line (Ordinary64 77 88)))
(define rt-garr : (Array Ordinary64 4)
  (make-array Ordinary64 4))

(define (check-globals) : i64
  (unless
    (and
      (= (+ pad-g0 pad-g1 pad-g2 pad-g3 pad-g4 pad-g5) 21)
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of init-g16)))
        16)
      (= init-g16.x 116)
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of init-g64)))
        64)
      (= (+ init-g64.a init-g64.b) 428)
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of init-g4096)))
        4096)
      (= (+ init-g4096.a init-g4096.b) 38192))
    (return 10))
  (unless
    (and
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of rt-g64)))
        64)
      (= (+ rt-g64.a rt-g64.b) 828)
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of rt-g256)))
        256)
      (= rt-g256.a 256)
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of rt-g4096)))
        4096)
      (= (+ rt-g4096.a rt-g4096.b) 78192)
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of rt-genum)))
        4096)
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of rt-garr)))
        64))
    (return 11))
  (unless
    (and
      (= (+ pad-data-0 pad-data-1 pad-data-2) 66)
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of (array-ref static-data-64 0))))
        64)
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of (array-ref static-data-64 1))))
        64)
      (= (+ (array-ref static-data-64 0).a (array-ref static-data-64 1).b) 555)
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of (array-ref static-data-4096 0))))
        4096)
      (=
        (+ (array-ref static-data-4096 0).a (array-ref static-data-4096 0).b)
        1221))
    (return 12))
  0)

;; Nested stack calls with odd-8-byte locals interleaved to skew %rsp/%rbp
;; offsets relative to 16/32/64/256/4096 boundaries.
(define (check-stack-depth [depth : i64]) : i64
  (let
    [odd0 : i64 (+ depth 1)]
    [s16 : Ordinary16 (Ordinary16 (+ depth 16))]
    [odd1 : i64 (+ depth 2)]
    [s32 : Ordinary32 (Ordinary32 (cast 3 : u8) (+ depth 32))]
    [odd2 : i64 (+ depth 3)]
    [s64 : Ordinary64 (Ordinary64 (+ depth 64) (+ depth 65))]
    [odd3 : i64 (+ depth 4)]
    [f64 : FieldAligned64
      (FieldAligned64 (cast 1 : u8) (+ depth 100) (cast 2 : u8))]
    [rc64 : ReprC64 (ReprC64 (cast 9 : u8) (+ depth 200))]
    [s256 : Ordinary256 (Ordinary256 (+ depth 256) (cast 5 : u8))]
    [s4096 : Ordinary4096 (Ordinary4096 (+ depth 4096) (+ depth 4097))]
    [rc4096 : ReprC4096 (ReprC4096 (+ depth 9000))]
    [mu32 : MustUseAligned32 (MustUseAligned32 (+ depth 7))]
    [br32 : (BorrowedAligned32 odd0) (BorrowedAligned32 (& odd0))]
    [wr64 : WrappedI64 (WrappedI64 (cast 4 : u8) (+ depth 88))]
    (unless
      (and
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of s16)))
          16)
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of s32)))
          32)
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of s64)))
          64)
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of f64)))
          64)
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of f64.mid)))
          64)
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of rc64)))
          64)
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of rc64.data)))
          32)
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of s256)))
          256)
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of s4096)))
          4096)
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of rc4096)))
          4096)
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of mu32)))
          32)
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of br32)))
          32)
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of wr64)))
          64))
      (return 20))
    (unless
      (and
        (= s16.x (+ depth 16))
        (= s32.val (+ depth 32))
        (= (+ s64.a s64.b) (+ (* depth 2) 129))
        (= f64.mid (+ depth 100))
        (= rc64.data (+ depth 200))
        (= s256.a (+ depth 256))
        (= (+ s4096.a s4096.b) (+ (* depth 2) 8193))
        (= rc4096.v (+ depth 9000))
        (= mu32.code (+ depth 7))
        (= (deref br32.slot) (+ depth 1))
        (= wr64.item (+ depth 88))
        (= (+ odd1 odd2 odd3) (+ (* depth 3) 9)))
      (return 21))
    (if (> depth 0)
      (check-stack-depth (- depth 1))
      0)))

(define (check-cleanup-aligned) : i64
  (set! cleanup-count 0)
  (let
    [c : CleanupAligned64 (CleanupAligned64 13)]
    [ok-addr : bool
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of c)))
        64)]
    [ok-val : bool (= c.token 13)]
    (cleanup-aligned-64 c)
    (unless ok-addr (return 25))
    (unless ok-val (return 26)))
  (unless (= cleanup-count 13) (return 27))
  ;; Cleanup-owning Vec backing alignment: skew arena cursor with a Box first
  ;; and push past initial capacity so both first allocation and geometric
  ;; growth exercise aligned backing buffers.
  (set! cleanup-count 0)
  (let
    [skew0 : (Box i64) (box 1)]
    [v : cleanup_vec.Vec (cleanup_vec.new)]
    [ok : bool true]
    [sum : i64 0]
    (for [i (iterator.range 0 6)]
      (let
        [skew : (Box i64) (box (+ i 10))]
        (cleanup_vec.push-ref! (&mut v) (CleanupAligned64 (+ i 1)))
        (unless (= (deref skew) (+ i 10)) (set! ok false)))
      (let
        [it : (cleanup_vec.Iter v) (cleanup_vec.iterator (& v))]
        [seen : i64 0]
        (while true
          (match (cleanup_vec.next (&mut it))
            ((cleanup_vec.IterNext.Done) (break))
            ((cleanup_vec.IterNext.Item elem-ref)
              (unless (aligned? (ref-addr elem-ref) 64) (set! ok false))
              (set! seen (+ seen 1)))))
        (unless (= seen (+ i 1)) (set! ok false))))
    (let
      [it : (cleanup_vec.Iter v) (cleanup_vec.iterator (& v))]
      (while true
        (match (cleanup_vec.next (&mut it))
          ((cleanup_vec.IterNext.Done) (break))
          ((cleanup_vec.IterNext.Item elem-ref)
            (unless (aligned? (ref-addr elem-ref) 64) (set! ok false))
            (set! sum (+ sum elem-ref.token))))))
    (cleanup_vec.cleanup-vec v)
    (unless (and (= (deref skew0) 1) ok (= sum 21)) (return 28)))
  (unless (= cleanup-count 21) (return 29))
  0)

(define (check-boxes) : i64
  (let
    [pad0 : (Box i64) (box 1)]
    [b16 : (Box Ordinary16) (box (Ordinary16 16))]
    [pad1 : (Box i64) (box 2)]
    [b32 : (Box Ordinary32) (box (Ordinary32 (cast 1 : u8) 32))]
    [pad2 : (Box i64) (box 3)]
    [b64 : (Box Ordinary64) (box (Ordinary64 64 65))]
    [pad3 : (Box i64) (box 4)]
    [b64-sret : (Box Ordinary64) (box (make-runtime-64 74 75))]
    [pad4 : (Box i64) (box 5)]
    [b256 : (Box Ordinary256) (box (make-runtime-256 256))]
    [pad5 : (Box i64) (box 6)]
    [b4096 : (Box Ordinary4096) (box (make-runtime-4096 4096 4097))]
    (unless
      (and
        (=
          (+
            (deref pad0)
            (deref pad1)
            (deref pad2)
            (deref pad3)
            (deref pad4)
            (deref pad5))
          21)
        (aligned? (ref-addr (& (deref b16))) 16)
        (aligned? (ref-addr (& (deref b32))) 32)
        (aligned? (ref-addr (& (deref b64))) 64)
        (aligned? (ref-addr (& (deref b64-sret))) 64)
        (aligned? (ref-addr (& (deref b256))) 256)
        (aligned? (ref-addr (& (deref b4096))) 4096)
        (= (deref b16).x 16)
        (= (deref b32).val 32)
        (= (+ (deref b64).a (deref b64).b) 129)
        (= (+ (deref b64-sret).a (deref b64-sret).b) 149)
        (= (deref b256).a 256)
        (= (+ (deref b4096).a (deref b4096).b) 8193))
      (return 30))
    0))

(define (check-fixed-arrays) : i64
  (let
    [pad : i64 9]
    [fa64 : (Array Ordinary64 4)
      (array
        (Ordinary64 1 10)
        (Ordinary64 2 20)
        (Ordinary64 3 30)
        (Ordinary64 4 40))]
    [fa256 : (Array Ordinary256 4) (make-array Ordinary256 4)]
    [fa4096 : (Array Ordinary4096 2) (make-array Ordinary4096 2)]
    (set! (array-ref fa256 2) (Ordinary256 222 (cast 2 : u8)))
    (set! (array-ref fa4096 1) (Ordinary4096 999 1000))
    (unless (= pad 9) (return 40))
    (for [i (iterator.range 0 4)]
      (unless
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of (array-ref fa64 i))))
          64)
        (return 41))
      (unless
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of (array-ref fa256 i))))
          256)
        (return 42)))
    (for [i (iterator.range 0 2)]
      (unless
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of (array-ref fa4096 i))))
          4096)
        (return 43)))
    (unless
      (and
        (= (array-ref fa64 3).b 40)
        (= (array-ref fa256 2).a 222)
        (= (array-ref fa4096 1).b 1000))
      (return 44))
    0))

(define (check-dynamic-arrays) : i64
  (let
    [skew0 : (Box i64) (box 1)]
    [arr64 : (__tl_dyn-array Ordinary64) (__tl_make-array Ordinary64 3)]
    [skew1 : (Box i64) (box 2)]
    [arr256 : (__tl_dyn-array Ordinary256) (__tl_make-array Ordinary256 0)]
    [skew2 : (Box i64) (box 3)]
    [arr4096 : (__tl_dyn-array Ordinary4096)
      (unsafe
        (__tl_make-array-uninit Ordinary4096 2))]
    (set! (array-ref arr64 0) (Ordinary64 10 11))
    (set! (array-ref arr64 1) (Ordinary64 20 21))
    (set! (array-ref arr64 2) (Ordinary64 30 31))
    ;; Interleave allocations between push! calls so tl_alloc_tail fails and
    ;; exercises the copy-and-reallocate path via tl_alloc_aligned.
    (for [i (iterator.range 0 6)]
      (let
        [blocker : (Box i64) (box i)]
        (__tl_array-push! arr64 (Ordinary64 (+ 100 i) (+ 200 i)))
        (__tl_array-push! arr256 (Ordinary256 (+ 300 i) (cast i : u8)))
        (unless (= (deref blocker) i) (return 50))))
    (set! (array-ref arr4096 0) (Ordinary4096 1 2))
    (set! (array-ref arr4096 1) (Ordinary4096 3 4))
    (let
      [blocker2 : (Box i64) (box 99)]
      (__tl_array-push! arr4096 (Ordinary4096 5 6))
      (unless (= (deref blocker2) 99) (return 51)))
    (unless (= (+ (deref skew0) (deref skew1) (deref skew2)) 6) (return 52))
    (for [i (iterator.range 0 (array-length arr64))]
      (unless
        (aligned?
          (unsafe
            (ptr->int (ptr-offset (__tl_array-data arr64) i)))
          64)
        (return 53)))
    (for [i (iterator.range 0 (array-length arr256))]
      (unless
        (aligned?
          (unsafe
            (ptr->int (ptr-offset (__tl_array-data arr256) i)))
          256)
        (return 54)))
    (for [i (iterator.range 0 (array-length arr4096))]
      (unless
        (aligned?
          (unsafe
            (ptr->int (ptr-offset (__tl_array-data arr4096) i)))
          4096)
        (return 55)))
    (unless
      (and
        (= (array-length arr64) 9)
        (= (array-ref arr64 8).a 105)
        (= (array-length arr256) 6)
        (= (array-ref arr256 5).a 305)
        (= (array-length arr4096) 3)
        (= (array-ref arr4096 2).b 6))
      (return 56))
    0))

(define (check-enum-match
  [e : (& e PayloadEnum)]
  [want-align : i64]
  [want-sum : i64]) : bool
  (match e
    [(PayloadEnum.Line payload)
      (and
        (aligned? (ref-addr (& payload)) want-align)
        (= (+ payload.a payload.b) want-sum))]
    [(PayloadEnum.Page payload)
      (and
        (aligned? (ref-addr (& payload)) want-align)
        (= (+ payload.a payload.b) want-sum))]
    [_ false]))

(define (make-enum-page [a : i64] [b : i64]) : PayloadEnum
  (PayloadEnum.Page (Ordinary4096 a b)))

(define (check-enums) : i64
  (let
    [pad : i64 7]
    [e1 : PayloadEnum (PayloadEnum.Line (Ordinary64 11 22))]
    [e2 : PayloadEnum (make-enum-page 33 44)]
    (unless (= pad 7) (return 60))
    (unless
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of e1)))
        4096)
      (return 61))
    (unless
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of e2)))
        4096)
      (return 62))
    (unless (check-enum-match (& e1) 64 33) (return 63))
    (unless (check-enum-match (& e2) 4096 77) (return 64))
    (unless (check-enum-match (& rt-genum) 64 165) (return 65))
    0))

(define (take-tuple-aligned [t : (Tuple u8 Ordinary64 u8)]) : i64
  (let
    [ok-t : bool
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of t)))
        64)]
    [ok-m : bool (aligned? (ref-addr (& (tuple-ref t 1))) 64)]
    (if (and ok-t ok-m)
      (+ (tuple-ref t 1).a (tuple-ref t 1).b)
      -1)))

(define (make-tuple-tail [a : i64] [b : i64]) : (Tuple Ordinary64 u8)
  (tuple (Ordinary64 a b) (cast 9 : u8)))

(define (take-fixed-array-aligned [arr : (Array Ordinary64 2)]) : i64
  (if (and
    (aligned?
      (unsafe
        (ptr->int (ptr-addr-of (array-ref arr 0))))
      64)
    (aligned?
      (unsafe
        (ptr->int (ptr-addr-of (array-ref arr 1))))
      64))
    (+ (array-ref arr 0).a (array-ref arr 1).b)
    -1))

(define (check-tuples-and-params) : i64
  (let
    [t1 : (Tuple u8 Ordinary64 u8)
      (tuple (cast 1 : u8) (Ordinary64 50 60) (cast 2 : u8))]
    [t2 : (Tuple Ordinary64 u8) (make-tuple-tail 70 80)]
    [a1 : (Array Ordinary64 2) (array (Ordinary64 10 20) (Ordinary64 30 40))]
    (unless
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of t1)))
        64)
      (return 70))
    (unless
      (aligned?
        (unsafe
          (ptr->int (ptr-addr-of t2)))
        64)
      (return 71))
    (unless (= (take-tuple-aligned t1) 110) (return 72))
    (unless (= (+ (tuple-ref t2 0).a (tuple-ref t2 0).b) 150) (return 73))
    (unless (= (take-fixed-array-aligned a1) 50) (return 74))
    0))

(define (check-closure-capture) : i64
  (let
    [captured : Ordinary64 (Ordinary64 12 34)]
    [skew : (Box i64) (box 1)]
    [f : (-> i64)
      (lambda () : i64
        (if (aligned?
          (unsafe
            (ptr->int (ptr-addr-of captured)))
          64)
          (+ captured.a captured.b)
          -1))]
    (unless (= (deref skew) 1) (return 78))
    (unless (= (f) 46) (return 79))
    0))

(define (check-with-escape) : i64
  (let
    [scratch : arena.Arena (arena.make)]
    [skew0 : (Box i64) (box 1)]
    [escaped-struct : Ordinary64 (with-escape scratch (Ordinary64 500 600))]
    [skew1 : (Box i64) (box 2)]
    [escaped-box : (Box Ordinary64)
      (with-escape scratch (box (Ordinary64 700 800)))]
    [skew2 : (Box i64) (box 3)]
    [escaped-arr : (__tl_dyn-array Ordinary64)
      (with-escape
        scratch
        (let
          [tmp : (__tl_dyn-array Ordinary64) (__tl_make-array Ordinary64 2)]
          (set! (array-ref tmp 0) (Ordinary64 1 2))
          (set! (array-ref tmp 1) (Ordinary64 3 4))
          tmp))]
    (unsafe
      (arena.destroy scratch))
    (unless (= (+ (deref skew0) (deref skew1) (deref skew2)) 6) (return 80))
    (unless
      (and
        (aligned?
          (unsafe
            (ptr->int (ptr-addr-of escaped-struct)))
          64)
        (= (+ escaped-struct.a escaped-struct.b) 1100))
      (return 81))
    (unless
      (and
        (aligned? (ref-addr (& (deref escaped-box))) 64)
        (= (+ (deref escaped-box).a (deref escaped-box).b) 1500))
      (return 82))
    (unless
      (and
        (= (array-length escaped-arr) 2)
        (aligned?
          (unsafe
            (ptr->int (ptr-offset (__tl_array-data escaped-arr) 0)))
          64)
        (aligned?
          (unsafe
            (ptr->int (ptr-offset (__tl_array-data escaped-arr) 1)))
          64)
        (= (array-ref escaped-arr 1).b 4))
      (return 83))
    0))

(define (check-comptime-queries) : i64
  (unless
    (and
      (= (comptime (size-of (type Ordinary16))) 16)
      (= (comptime (align-of (type Ordinary16))) 16)
      (= (comptime (size-of (type Ordinary32))) 32)
      (= (comptime (align-of (type Ordinary32))) 32)
      (= (comptime (size-of (type Ordinary64))) 64)
      (= (comptime (align-of (type Ordinary64))) 64)
      (= (comptime (size-of (type Ordinary256))) 256)
      (= (comptime (align-of (type Ordinary256))) 256)
      (= (comptime (size-of (type Ordinary4096))) 4096)
      (= (comptime (align-of (type Ordinary4096))) 4096)
      (= (comptime (align-of (type FieldAligned64))) 64)
      (= (comptime (offset-of (type FieldAligned64) mid)) 64)
      (= (comptime (size-of (type FieldAligned64))) 128)
      (= (comptime (align-of (type ReprC64))) 64)
      (= (comptime (offset-of (type ReprC64) data)) 32)
      (= (comptime (size-of (type ReprC64))) 64)
      (= (comptime (align-of (type PayloadEnum))) 4096)
      (= (comptime (size-of (type PayloadEnum))) 8192)
      (= (comptime (size-of (type (Tuple Ordinary64 u8)))) 128)
      (= (comptime (align-of (type (Tuple Ordinary64 u8)))) 64)
      (= (comptime (type-declared-align (type Ordinary16))) 16)
      (= (comptime (type-declared-align (type Ordinary4096))) 4096)
      (= (comptime (type-declared-align (type FieldAligned64))) 0)
      (= (comptime (struct-field-declared-align (type FieldAligned64) 0)) 0)
      (= (comptime (struct-field-declared-align (type FieldAligned64) 1)) 64)
      (= (comptime (type-declared-align (type ReprC64))) 64)
      (= (comptime (struct-field-declared-align (type ReprC64) 1)) 32)
      (= (comptime (type-declared-align (type WrappedI64))) 64))
    (return 90))
  0)

(define (main) : i64
  (let
    [r0 : i64 (check-comptime-queries)]
    (when (!= r0 0) (return r0)))
  (let
    [r1 : i64 (check-globals)]
    (when (!= r1 0) (return r1)))
  (let
    [r2 : i64 (check-stack-depth 3)]
    (when (!= r2 0) (return r2)))
  (let
    [r3 : i64 (check-cleanup-aligned)]
    (when (!= r3 0) (return r3)))
  (let
    [r4 : i64 (check-boxes)]
    (when (!= r4 0) (return r4)))
  (let
    [r5 : i64 (check-fixed-arrays)]
    (when (!= r5 0) (return r5)))
  (let
    [r6 : i64 (check-dynamic-arrays)]
    (when (!= r6 0) (return r6)))
  (let
    [r7 : i64 (check-enums)]
    (when (!= r7 0) (return r7)))
  (let
    [r8 : i64 (check-tuples-and-params)]
    (when (!= r8 0) (return r8)))
  (let
    [r9 : i64 (check-closure-capture)]
    (when (!= r9 0) (return r9)))
  (let
    [r10 : i64 (check-with-escape)]
    (when (!= r10 0) (return r10)))
  42)