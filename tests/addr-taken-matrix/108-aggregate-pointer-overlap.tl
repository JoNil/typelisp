;; Expected exit 42 at --opt-level 0, 1, 2 and s.
;; A raw aggregate read is a value, including when a following store overlaps
;; the source. Check every word against its original index, including guards.
(import stdlib.iterator)

(defstruct Triple
  (a i32)
  (b i32)
  (c i32))

(defstruct Record
  (head i32)
  (tail Triple))

(defstruct Big5
  (a i32)
  (b i32)
  (c i32)
  (d i32)
  (e i32))

(defstruct Pair5
  (first Big5)
  (second Big5))

(defstruct TagRef
  (:lifetimes a)
  (tag u64)
  (r (&mut a Big5)))

(defstruct TagPairRef
  (:lifetimes a)
  (tag u64)
  (r (&mut a Pair5)))

(defstruct FnWrap
  (f (-> i32))
  (pad i64))

(defstruct FnArrWrap
  (arr (Array (-> i32) 1))
  (pad i64))

(defstruct TagRefWrap
  (:lifetimes a)
  (tr (TagRef a))
  (pad i64))

(defstruct TagRefArrWrap
  (:lifetimes a)
  (arr (Array (TagRef a) 1))
  (pad i64))

(defenum FnChoice
  (Closure (-> i32))
  (Empty))

(define r3-scratch-buf : (Array u64 8)
  (array 0 0 0 0 0 0 0 0))

(define (r3-scratch-fn-ptr) : (MutPtr (-> i32))
  (unsafe
    (ptr-cast (ptr-addr-of r3-scratch-buf) : (MutPtr (-> i32)))))

(define (r3-scratch-fnwrap-ptr) : (MutPtr FnWrap)
  (unsafe
    (ptr-cast (ptr-addr-of r3-scratch-buf) : (MutPtr FnWrap))))

(define (r3-scratch-fnarr-ptr) : (MutPtr FnArrWrap)
  (unsafe
    (ptr-cast (ptr-addr-of r3-scratch-buf) : (MutPtr FnArrWrap))))

(define (r3-scratch-raw-ptr) : (Ptr u64)
  (unsafe
    (ptr-cast (ptr-addr-of r3-scratch-buf) : (Ptr u64))))

(define global-pair5 : Pair5
  (Pair5 (Big5 1 2 3 4 5) (Big5 6 7 8 9 10)))

(defmacro (copy-value [dst : Expr] [src : Expr] [item : Expr]) : Expr
  `(ptr-write!
    (ptr-cast ,dst : (MutPtr ,item))
    (ptr-read (ptr-cast ,src : (Ptr ,item)))))

(define (check [n : i64] [from : i64] [to : i64]) : bool
  (let
    [words : (Array i32 92) (make-array i32 92)]
    (for [i (iterator.range 0 (length words))]
      (set! (array-ref words i) (cast i : i32)))
    (unsafe
      (let
        [p (ptr-cast (ptr-addr-of words) : (MutPtr i32))]
        [src (ptr-offset p from)]
        [dst (ptr-offset p to)]
        (cond
          [(= n 2) (copy-value dst src (Array i32 2))]
          [(= n 3) (copy-value dst src Triple)]
          [(= n 4) (copy-value dst src (Array i32 4))]
          [(= n 5) (copy-value dst src (Array i32 5))]
          [(= n 6) (copy-value dst src (Array i32 6))]
          [(= n 16) (copy-value dst src (Array i32 16))]
          [(= n 44) (copy-value dst src (Array i32 44))]
          [(= n 45) (copy-value dst src (Array i32 45))]
          [else (return false)])))
    (for [i (iterator.range 0 (length words))]
      (let
        [expected
          (if (and (>= i to) (< i (+ to n)))
            (+ from (- i to))
            i)]
        (unless (= (cast (array-ref words i) : i64) expected) (return false))))
    true))

(define (wrapped [delay : bool]) : i64
  (let
    [words : (Array i32 5) (array 1 2 3 4 5)]
    (unsafe
      (let
        [p (ptr-cast (ptr-addr-of words) : (MutPtr i32))]
        [dst (ptr-cast (ptr-offset p 2) : (MutPtr Triple))]
        [src (ptr-cast (ptr-offset p 1) : (Ptr Triple))]
        (ptr-write!
          dst
          (if delay
            (let
              [saved (ptr-read src)]
              (ptr-write! (ptr-offset p 3) 99)
              saved)
            (ptr-read (ptr-cast p : (Ptr Record))).tail))
        (cast (ptr-read (ptr-offset p 4)) : i64)))))

(define (array-data-overlap) : bool
  (let
    [buf : (Array (Array i32 5) 2) (array (array 1 2 3 4 5) (array 6 7 8 9 10))]
    (unsafe
      (let
        [p (ptr-cast (__tl_array-data buf) : (MutPtr i32))]
        (ptr-write!
          (ptr-cast (ptr-offset p 1) : (MutPtr (Array i32 5)))
          (array-ref buf 0))))
    (let
      [first (array-ref buf 0)]
      [second (array-ref buf 1)]
      (and
        (= (array-ref first 0) 1)
        (= (array-ref first 1) 1)
        (= (array-ref first 2) 2)
        (= (array-ref first 3) 3)
        (= (array-ref first 4) 4)
        (= (array-ref second 0) 5)
        (= (array-ref second 1) 7)))))

(define (array-data-deref-overlap) : bool
  (let
    [buf : (Array (Array i32 5) 2) (array (array 1 2 3 4 5) (array 6 7 8 9 10))]
    [r (&mut buf)]
    (unsafe
      (let
        [p (ptr-cast (__tl_array-data (deref r)) : (MutPtr i32))]
        (ptr-write!
          (ptr-cast (ptr-offset p 1) : (MutPtr (Array i32 5)))
          (array-ref buf 0))))
    (let
      [first (array-ref buf 0)]
      [second (array-ref buf 1)]
      (and
        (= (array-ref first 0) 1)
        (= (array-ref first 1) 1)
        (= (array-ref first 2) 2)
        (= (array-ref first 3) 3)
        (= (array-ref first 4) 4)
        (= (array-ref second 0) 5)
        (= (array-ref second 1) 7)))))

(define (array-data-let-alias) : bool
  (let
    [words : (Array i32 5) (array 10 20 30 40 50)]
    [saved : (Array i32 5) words]
    (unsafe
      (ptr-write! (__tl_array-data words) (cast 99 : i32)))
    (and
      (= (array-ref saved 0) 10)
      (= (array-ref saved 4) 50)
      (= (array-ref words 0) 99))))

(define (take-array-first [a : (Array i32 5)] [b : i32]) : i64
  (+ (cast (array-ref a 0) : i64) (cast b : i64)))

(define (array-data-call-arg-snapshot) : bool
  (let
    [words : (Array i32 5) (array 10 20 30 40 50)]
    (=
      (take-array-first
        words
        (unsafe
          (let
            [p (__tl_array-data words)]
            (ptr-write! p (cast 99 : i32))
            (cast 5 : i32))))
      15)))

(define (clobber-ptr [p : (MutPtr i32)]) : unit
  (unsafe
    (ptr-write! p (cast 77 : i32))
    (ptr-write! (ptr-offset p 1) (cast 88 : i32))
    (ptr-write! (ptr-offset p 2) (cast 99 : i32))))

(define (with-cleanup-let) : bool
  (let
    [words : (Array i32 5) (array 1 2 3 4 5)]
    [p : (MutPtr i32)
      (unsafe
        (ptr-cast (ptr-addr-of words) : (MutPtr i32)))]
    [got : (Array i32 5)
      (with
        ([_guard p clobber-ptr])
        (unsafe
          (ptr-read (ptr-cast p : (Ptr (Array i32 5))))))]
    (and
      (= (array-ref got 0) 1)
      (= (array-ref got 1) 2)
      (= (array-ref got 2) 3)
      (= (array-ref got 3) 4)
      (= (array-ref got 4) 5)
      (= (array-ref words 0) 77))))

(define (with-cleanup-ptr-write) : bool
  (let
    [words : (Array i32 5) (array 1 2 3 4 5)]
    [out : (Array i32 5) (array 0 0 0 0 0)]
    (unsafe
      (let
        [src (ptr-cast (ptr-addr-of words) : (MutPtr i32))]
        [dst (ptr-cast (ptr-addr-of out) : (MutPtr (Array i32 5)))]
        (ptr-write!
          dst
          (with
            ([_guard src clobber-ptr])
            (ptr-read (ptr-cast src : (Ptr (Array i32 5))))))))
    (and
      (= (array-ref out 0) 1)
      (= (array-ref out 1) 2)
      (= (array-ref out 2) 3)
      (= (array-ref out 3) 4)
      (= (array-ref out 4) 5)
      (= (array-ref words 0) 77))))

(define (arena-clobber-region) : i64
  (with-arena
    r2
    (let
      [junk : (__tl_dyn-array i32) (__tl_make-array i32 32)]
      (for [i (iterator.range 0 32)]
        (set! (array-ref junk i) (cast 999 : i32)))
      (cast (array-ref junk 0) : i64))))

(define (with-arena-ptr-read) : bool
  (let
    [got : (Array i32 5)
      (with-arena
        r
        (let
          [buf : (__tl_dyn-array i32) (__tl_make-array i32 8)]
          (for [i (iterator.range 0 8)]
            (set! (array-ref buf i) (cast (+ i 11) : i32)))
          (unsafe
            (ptr-read (ptr-cast (__tl_array-data buf) : (Ptr (Array i32 5)))))))]
    [clobbered : i64 (arena-clobber-region)]
    (and
      (= clobbered 999)
      (= (array-ref got 0) 11)
      (= (array-ref got 1) 12)
      (= (array-ref got 2) 13)
      (= (array-ref got 3) 14)
      (= (array-ref got 4) 15))))

(define (with-cleanup-mixed-if [choose-read : bool]) : bool
  (let
    [words : (Array i32 5) (array 1 2 3 4 5)]
    [src : (MutPtr i32)
      (unsafe
        (ptr-cast (ptr-addr-of words) : (MutPtr i32)))]
    [got : (Array i32 5)
      (with
        ([_guard src clobber-ptr])
        (if choose-read
          (unsafe
            (ptr-read (ptr-cast src : (Ptr (Array i32 5)))))
          (array 10 20 30 40 50)))]
    (and
      (= (array-ref words 0) 77)
      (if choose-read
        (and
          (= (array-ref got 0) 1)
          (= (array-ref got 1) 2)
          (= (array-ref got 2) 3)
          (= (array-ref got 3) 4)
          (= (array-ref got 4) 5))
        (and
          (= (array-ref got 0) 10)
          (= (array-ref got 1) 20)
          (= (array-ref got 2) 30)
          (= (array-ref got 3) 40)
          (= (array-ref got 4) 50))))))

(define (with-arena-ptr-read-call) : bool
  (=
    (take-array-first
      (with-arena
        r
        (let
          [buf : (__tl_dyn-array i32) (__tl_make-array i32 8)]
          (for [i (iterator.range 0 8)]
            (set! (array-ref buf i) (cast (+ i 11) : i32)))
          (unsafe
            (ptr-read (ptr-cast (__tl_array-data buf) : (Ptr (Array i32 5)))))))
      (cast (arena-clobber-region) : i32))
    1010))

(define (clobber-and-read-big5 [p : (MutPtr Big5)] [v : Big5]) : i32
  (unsafe
    (ptr-write! p (Big5 99 98 97 96 95)))
  v.a)

;; Round-2 f1_mutref: pure `&mut` extraction through anonymous array literal.
(define (r2-f1-mutref) : bool
  (let
    [words : Big5 (Big5 10 20 30 40 50)]
    [p : (MutPtr Big5)
      (unsafe
        (ptr-read
          (ptr-cast
            (__tl_array-data (array (&mut words)))
            : (Ptr (MutPtr Big5)))))]
    (= (clobber-and-read-big5 p words) 10)))

;; Round-2 f1_array_ref: `(&mut buf)` + `int->ptr` extraction through anonymous array literal.
(define (r2-f1-array-ref) : bool
  (let
    [buf : (Array Big5 2) (array (Big5 1 2 3 4 5) (Big5 6 7 8 9 10))]
    [p : (MutPtr i32)
      (unsafe
        (int->ptr
          (ptr-read (ptr-cast (__tl_array-data (array (&mut buf))) : (Ptr u64)))
          : (MutPtr i32)))]
    [saved : Big5 (array-ref buf 0)]
    (unsafe
      (ptr-write! (ptr-cast (ptr-offset p 1) : (MutPtr Big5)) (array-ref buf 0)))
    (= (+ (* saved.e 10) (array-ref buf 1).a) 55)))

;; Round-2 f2_arrayset: upward-overlapping `ArraySet` from `ptr-read`.
(define (r2-f2-arrayset) : bool
  (let
    [buf : (Array Big5 2) (array (Big5 1 2 3 4 5) (Big5 6 7 8 9 10))]
    [raw : (MutPtr i32)
      (unsafe
        (ptr-cast (__tl_array-data buf) : (MutPtr i32)))]
    (set!
      (array-ref buf 1)
      (unsafe
        (ptr-read (ptr-cast (ptr-offset raw 1) : (Ptr Big5)))))
    (= (array-ref buf 1).e 6)))

;; Round-2 f2_structset: upward-overlapping `StructSet` from `ptr-read`.
(define (r2-f2-structset) : bool
  (let
    [pair : Pair5 (Pair5 (Big5 1 2 3 4 5) (Big5 6 7 8 9 10))]
    [raw : (MutPtr i32)
      (unsafe
        (ptr-cast (ptr-addr-of pair) : (MutPtr i32)))]
    (set!
      pair.second
      (unsafe
        (ptr-read (ptr-cast (ptr-offset raw 1) : (Ptr Big5)))))
    (= pair.second.e 6)))

;; Round-2 f2_global: upward-overlapping global `StructSet` from `ptr-read`.
(define (r2-f2-global) : bool
  (set! global-pair5 (Pair5 (Big5 1 2 3 4 5) (Big5 6 7 8 9 10)))
  (let
    [raw : (MutPtr i32)
      (unsafe
        (ptr-cast (ptr-addr-of global-pair5) : (MutPtr i32)))]
    (set!
      global-pair5.second
      (unsafe
        (ptr-read (ptr-cast (ptr-offset raw 1) : (Ptr Big5)))))
    (= global-pair5.second.e 6)))

;; Sibling: `BoxSet` on `(&mut field)` and `(Box Pair5)` with upward overlap.
(define (sibling-box-set-mutptr) : bool
  (let
    [pair : Pair5 (Pair5 (Big5 1 2 3 4 5) (Big5 6 7 8 9 10))]
    [raw : (MutPtr i32)
      (unsafe
        (ptr-cast (ptr-addr-of pair) : (MutPtr i32)))]
    [dst-ref (&mut pair.second)]
    (set!
      (deref dst-ref)
      (unsafe
        (ptr-read (ptr-cast (ptr-offset raw 1) : (Ptr Big5)))))
    (let
      [boxed : (Box Pair5) (box (Pair5 (Big5 1 2 3 4 5) (Big5 6 7 8 9 10)))]
      [braw : (MutPtr i32)
        (unsafe
          (ptr-read (ptr-cast (ptr-addr-of boxed) : (Ptr (MutPtr i32)))))]
      [bref (&mut (deref boxed).second)]
      (set!
        (deref bref)
        (unsafe
          (ptr-read (ptr-cast (ptr-offset braw 1) : (Ptr Big5)))))
      (and (= pair.second.e 6) (= (deref boxed).second.e 6)))))

;; Sibling: `StructSet` through raw pointer with upward overlap.
(define (sibling-struct-set-raw-ptr) : bool
  (let
    [pair : Pair5 (Pair5 (Big5 1 2 3 4 5) (Big5 6 7 8 9 10))]
    [raw : (MutPtr i32)
      (unsafe
        (ptr-cast (ptr-addr-of pair) : (MutPtr i32)))]
    [p : (MutPtr Pair5)
      (unsafe
        (ptr-addr-of pair))]
    (unsafe
      (set!
        (deref p).second
        (ptr-read (ptr-cast (ptr-offset raw 1) : (Ptr Big5)))))
    (= pair.second.e 6)))

;; Sibling: `Replace` on struct field and array element, plus `TupleSet`, with upward overlap.
(define (sibling-replace-overlap) : bool
  (let
    [pair : Pair5 (Pair5 (Big5 1 2 3 4 5) (Big5 6 7 8 9 10))]
    [raw : (MutPtr i32)
      (unsafe
        (ptr-cast (ptr-addr-of pair) : (MutPtr i32)))]
    [old1 : Big5
      (replace!
        pair.second
        (unsafe
          (ptr-read (ptr-cast (ptr-offset raw 1) : (Ptr Big5)))))]
    [buf : (Array Big5 2) (array (Big5 1 2 3 4 5) (Big5 6 7 8 9 10))]
    [raw2 : (MutPtr i32)
      (unsafe
        (ptr-cast (__tl_array-data buf) : (MutPtr i32)))]
    [old2 : Big5
      (replace!
        (array-ref buf 1)
        (unsafe
          (ptr-read (ptr-cast (ptr-offset raw2 1) : (Ptr Big5)))))]
    [tup : (Tuple Big5 Big5) (tuple (Big5 1 2 3 4 5) (Big5 6 7 8 9 10))]
    [raw3 : (MutPtr i32)
      (unsafe
        (ptr-cast (ptr-addr-of tup) : (MutPtr i32)))]
    (set!
      (tuple-ref tup 1)
      (unsafe
        (ptr-read (ptr-cast (ptr-offset raw3 1) : (Ptr Big5)))))
    (and
      (= old1.a 6)
      (= pair.second.e 6)
      (= old2.a 6)
      (= (array-ref buf 1).e 6)
      (= (tuple-ref tup 1).e 6))))

;; Sibling: `Phi` and projected `ptr-read` raw-view propagation across `StructSet`.
(define (sibling-phi-and-proj-raw-view [use-raw : bool]) : bool
  (let
    [pair : Pair5 (Pair5 (Big5 1 2 3 4 5) (Big5 6 7 8 9 10))]
    [raw : (MutPtr i32)
      (unsafe
        (ptr-cast (ptr-addr-of pair) : (MutPtr i32)))]
    [chosen : Big5
      (if use-raw
        (unsafe
          (ptr-read (ptr-cast (ptr-offset raw 1) : (Ptr Big5))))
        (Big5 11 12 13 14 15))]
    (set! pair.second chosen)
    (let
      [pair2 : Pair5 (Pair5 (Big5 1 2 3 4 5) (Big5 6 7 8 9 10))]
      [raw2 : (MutPtr i32)
        (unsafe
          (ptr-cast (ptr-addr-of pair2) : (MutPtr i32)))]
      [proj : Big5
        (unsafe
          (ptr-read (ptr-cast (ptr-offset raw2 1) : (Ptr Pair5)))).first]
      (set! pair2.second proj)
      (and
        (=
          pair.second.e
          (if use-raw
            6
            15))
        (= pair2.second.e 6)))))

;; Sibling: double-`ptr-read` ref-view idiom on `(& r)` and `(&mut r)` keeps value sound.
(define (sibling-double-ptr-read-ref-view) : bool
  (let
    [words : Big5 (Big5 10 20 30 40 50)]
    [r (& words)]
    [view : Big5
      (unsafe
        (ptr-read
          (ptr-read (ptr-cast (__tl_array-data (array r)) : (Ptr (Ptr Big5))))))]
    [sum1 : i32 (+ view.a view.e)]
    (set! words (Big5 1 2 3 4 5))
    (and (= sum1 60) (= view.a 10) (= words.a 1))))

;; Sibling: `ptr-cast (ptr-addr-of r)` ref-punning cannot stay `raw-address-free?`.
(define (sibling-ptr-cast-addr-of-ref) : bool
  (let
    [words : Big5 (Big5 10 20 30 40 50)]
    [r (&mut words)]
    [p : (MutPtr Big5)
      (unsafe
        (ptr-read (ptr-cast (ptr-addr-of r) : (Ptr (MutPtr Big5)))))]
    (= (clobber-and-read-big5 p words) 10)))

;; Finding 1: `DynArray` of a struct that holds `(&mut T)` cannot stay `raw-address-free?` across call-arg snapshot or overlapping `ptr-write!`.
(define (f1-dyn-array-ref) : bool
  (let
    [words : Big5 (Big5 10 20 30 40 50)]
    [p : (MutPtr Big5)
      (unsafe
        (int->ptr
          (ptr-read
            (ptr-offset
              (ptr-cast
                (__tl_array-data (__tl_make-array (TagRef 0 (&mut words))))
                : (Ptr u64))
              1))
          : (MutPtr Big5)))]
    (= (clobber-and-read-big5 p words) 10)))

(define (f1-dyn-array-ref-overlap) : bool
  (let
    [pair : Pair5 (Pair5 (Big5 1 2 3 4 5) (Big5 6 7 8 9 10))]
    [p : (MutPtr i32)
      (unsafe
        (int->ptr
          (ptr-read
            (ptr-offset
              (ptr-cast
                (__tl_array-data (__tl_make-array (TagPairRef 0 (&mut pair))))
                : (Ptr u64))
              1))
          : (MutPtr i32)))]
    (unsafe
      (ptr-write! (ptr-cast (ptr-offset p 1) : (MutPtr Big5)) pair.first))
    (and
      (= pair.first.a 1)
      (= pair.first.b 1)
      (= pair.first.c 2)
      (= pair.first.d 3)
      (= pair.first.e 4)
      (= pair.second.a 5)
      (= pair.second.b 7))))

;; Finding 2: `ptr-offset (ptr-addr-of tr.tag) 1` into a ref-holding root container cannot stay `raw-address-free?`.
(define (f2-tagref-ptr-offset) : bool
  (let
    [words : Big5 (Big5 10 20 30 40 50)]
    [tr : (TagRef words) (TagRef 0 (&mut words))]
    [p : (MutPtr Big5)
      (unsafe
        (int->ptr
          (ptr-read (ptr-offset (ptr-addr-of tr.tag) 1))
          : (MutPtr Big5)))]
    (= (clobber-and-read-big5 p words) 10)))

(define (f2-tagref-ptr-offset-overlap) : bool
  (let
    [pair : Pair5 (Pair5 (Big5 1 2 3 4 5) (Big5 6 7 8 9 10))]
    [tr : (TagPairRef pair) (TagPairRef 0 (&mut pair))]
    [p : (MutPtr i32)
      (unsafe
        (int->ptr (ptr-read (ptr-offset (ptr-addr-of tr.tag) 1)) : (MutPtr i32)))]
    (unsafe
      (ptr-write! (ptr-cast (ptr-offset p 1) : (MutPtr Big5)) pair.first))
    (and
      (= pair.first.a 1)
      (= pair.first.b 1)
      (= pair.first.c 2)
      (= pair.first.d 3)
      (= pair.first.e 4)
      (= pair.second.a 5)
      (= pair.second.b 7))))

;; Round-2 review finding 2: write-side `ptr-cast` / `int->ptr` to `(MutPtr (TagRef words))`
;; cannot keep `raw-address-free? = true`.
(define (r2-write-ptrcast-tagref) : bool
  (let
    [words : Big5 (Big5 10 20 30 40 50)]
    [buf : (__tl_dyn-array u64) (__tl_make-array u64 4)]
    (unsafe
      (ptr-write!
        (ptr-cast (__tl_array-data buf) : (MutPtr (TagRef words)))
        (TagRef 0 (&mut words))))
    (let
      [p : (MutPtr Big5)
        (unsafe
          (int->ptr (array-ref buf 1) : (MutPtr Big5)))]
      (= (clobber-and-read-big5 p words) 10))))

(define (r2-write-inttoptr-tagref) : bool
  (let
    [words : Big5 (Big5 10 20 30 40 50)]
    [buf : (__tl_dyn-array u64) (__tl_make-array u64 4)]
    [addr : u64
      (unsafe
        (ptr->int (__tl_array-data buf)))]
    (unsafe
      (ptr-write!
        (int->ptr addr : (MutPtr (TagRef words)))
        (TagRef 0 (&mut words))))
    (let
      [p : (MutPtr Big5)
        (unsafe
          (int->ptr (array-ref buf 1) : (MutPtr Big5)))]
      (= (clobber-and-read-big5 p words) 10))))

(define (r2-write-ptrcast-addr-of-tagref) : bool
  (let
    [words : Big5 (Big5 10 20 30 40 50)]
    [buf : (Array u64 2) (array 0 0)]
    (unsafe
      (ptr-write!
        (ptr-cast (ptr-addr-of buf) : (MutPtr (TagRef words)))
        (TagRef 0 (&mut words))))
    (let
      [p : (MutPtr Big5)
        (unsafe
          (int->ptr (array-ref buf 1) : (MutPtr Big5)))]
      (= (clobber-and-read-big5 p words) 10))))

(define (r2-write-ptrcast-tagpairref-overlap) : bool
  (let
    [pair : Pair5 (Pair5 (Big5 1 2 3 4 5) (Big5 6 7 8 9 10))]
    [buf : (__tl_dyn-array u64) (__tl_make-array u64 4)]
    (unsafe
      (ptr-write!
        (ptr-cast (__tl_array-data buf) : (MutPtr (TagPairRef pair)))
        (TagPairRef 0 (&mut pair))))
    (let
      [p : (MutPtr i32)
        (unsafe
          (int->ptr (array-ref buf 1) : (MutPtr i32)))]
      (unsafe
        (ptr-write! (ptr-cast (ptr-offset p 1) : (MutPtr Big5)) pair.first))
      (and
        (= pair.first.a 1)
        (= pair.first.b 1)
        (= pair.first.c 2)
        (= pair.first.d 3)
        (= pair.first.e 4)
        (= pair.second.a 5)
        (= pair.second.b 7)))))

;; Round-2 review finding 1: closures nested in `Tuple`, `(Array (Tuple ...))`,
;; `Struct`, and `Enum` must fail `lower-type-free?` recursively.
(define (r2-closure-nested-containers [f : (-> i32)]) : bool
  (let
    [words : Big5 (Big5 10 20 30 40 50)]
    [t (tuple f 0)]
    [w : FnWrap (FnWrap f 0)]
    [c : FnChoice (FnChoice.Closure f)]
    [p1 : (Ptr u8)
      (unsafe
        (ptr-read (ptr-offset (ptr-cast (ptr-addr-of t) : (Ptr (Ptr u8))) 1)))]
    [p2 : (Ptr u8)
      (unsafe
        (ptr-read
          (ptr-offset
            (ptr-cast (__tl_array-data (array (tuple f 0))) : (Ptr (Ptr u8)))
            1)))]
    [p3 : (Ptr u8)
      (unsafe
        (ptr-read (ptr-offset (ptr-cast (ptr-addr-of w) : (Ptr (Ptr u8))) 1)))]
    [p4 : (Ptr u8)
      (unsafe
        (ptr-read (ptr-offset (ptr-cast (ptr-addr-of c) : (Ptr (Ptr u8))) 1)))]
    (and
      (or (ptr-null? p1) (not (ptr-null? p1)))
      (or (ptr-null? p2) (not (ptr-null? p2)))
      (or (ptr-null? p3) (not (ptr-null? p3)))
      (or (ptr-null? p4) (not (ptr-null? p4)))
      (= (f) 7)
      (= words.a 10))))

;; Round-3 review findings 1 & 2: aliased `MutPtr`/`Ptr u64` scratch helpers
;; with `Var` closure `f` through `ptr-write!`, `(set! (deref dst).f f)`, and
;; `(set! (array-ref (deref dst).arr 0) f)`, plus raw-deref `TagRef` stores and
;; safe `(replace! (deref m).f f)`.
(define (r3-f1-var-ptr-write-fn [f : (-> i32)]) : bool
  (let
    [words : Big5 (Big5 10 20 30 40 50)]
    [dst : (MutPtr (-> i32)) (r3-scratch-fn-ptr)]
    [raw : (Ptr u64) (r3-scratch-raw-ptr)]
    (unsafe
      (ptr-write! dst f))
    (let
      [cptr : u64
        (unsafe
          (ptr-read raw))]
      (and (!= cptr (cast 0 : u64)) (= (f) 7) (= words.a 10)))))

(define (r3-f2-raw-struct-set-fn [f : (-> i32)]) : bool
  (let
    [words : Big5 (Big5 10 20 30 40 50)]
    [dst : (MutPtr FnWrap) (r3-scratch-fnwrap-ptr)]
    [raw : (Ptr u64) (r3-scratch-raw-ptr)]
    (unsafe
      (set! (deref dst).f f))
    (let
      [cptr : u64
        (unsafe
          (ptr-read raw))]
      (and (!= cptr (cast 0 : u64)) (= (f) 7) (= words.a 10)))))

(define (r3-f2-raw-array-set-fn [f : (-> i32)]) : bool
  (let
    [words : Big5 (Big5 10 20 30 40 50)]
    [dst : (MutPtr FnArrWrap) (r3-scratch-fnarr-ptr)]
    [raw : (Ptr u64) (r3-scratch-raw-ptr)]
    (unsafe
      (set! (array-ref (deref dst).arr 0) f))
    (let
      [cptr : u64
        (unsafe
          (ptr-read raw))]
      (and (!= cptr (cast 0 : u64)) (= (f) 7) (= words.a 10)))))

(define (r3-f2-raw-struct-set-tagref) : bool
  (let
    [words : Big5 (Big5 10 20 30 40 50)]
    [buf : (__tl_dyn-array u64) (__tl_make-array u64 4)]
    [tr : (TagRef words) (TagRef 0 (&mut words))]
    [dst : (MutPtr (TagRefWrap words))
      (unsafe
        (ptr-cast (__tl_array-data buf) : (MutPtr (TagRefWrap words))))]
    (unsafe
      (set! (deref dst).tr tr))
    (let
      [p : (MutPtr Big5)
        (unsafe
          (int->ptr (array-ref buf 1) : (MutPtr Big5)))]
      (= (clobber-and-read-big5 p words) 10))))

(define (r3-f2-raw-array-set-tagref) : bool
  (let
    [words : Big5 (Big5 10 20 30 40 50)]
    [buf : (__tl_dyn-array u64) (__tl_make-array u64 4)]
    [tr : (TagRef words) (TagRef 0 (&mut words))]
    [dst : (MutPtr (TagRefArrWrap words))
      (unsafe
        (ptr-cast (__tl_array-data buf) : (MutPtr (TagRefArrWrap words))))]
    (unsafe
      (set! (array-ref (deref dst).arr 0) tr))
    (let
      [p : (MutPtr Big5)
        (unsafe
          (int->ptr (array-ref buf 1) : (MutPtr Big5)))]
      (= (clobber-and-read-big5 p words) 10))))

(define (r3-f2-safe-replace-deref [f : (-> i32)]) : bool
  (let
    [w : FnWrap (FnWrap f 0)]
    [m (&mut w)]
    [old : (-> i32) (replace! (deref m).f f)]
    (and (= (old) 7) (= (w.f) 7))))

(define (main) : i64
  (let
    [sizes : (Array i64 8) (array 2 3 4 5 6 16 44 45)]
    (for [size (& sizes)]
      (let
        [n (deref size)]
        (unless
          (and (check n 1 2) (check n 2 1) (check n 1 1) (check n 1 (+ n 1)))
          (return n))))
    (unless (and (= (wrapped false) 4) (= (wrapped true) 4)) (return 1))
    (unless (array-data-overlap) (return 2))
    (unless (array-data-deref-overlap) (return 3))
    (unless (array-data-let-alias) (return 4))
    (unless (array-data-call-arg-snapshot) (return 5))
    (unless (with-cleanup-let) (return 6))
    (unless (with-cleanup-ptr-write) (return 7))
    (unless (with-arena-ptr-read) (return 8))
    (unless (with-arena-ptr-read-call) (return 9))
    (unless
      (and (with-cleanup-mixed-if true) (with-cleanup-mixed-if false))
      (return 10))
    (unless (r2-f1-mutref) (return 11))
    (unless (r2-f1-array-ref) (return 12))
    (unless (r2-f2-arrayset) (return 13))
    (unless (r2-f2-structset) (return 14))
    (unless (r2-f2-global) (return 15))
    (unless (sibling-box-set-mutptr) (return 16))
    (unless (sibling-struct-set-raw-ptr) (return 17))
    (unless (sibling-replace-overlap) (return 18))
    (unless
      (and
        (sibling-phi-and-proj-raw-view true)
        (sibling-phi-and-proj-raw-view false))
      (return 19))
    (unless (sibling-double-ptr-read-ref-view) (return 20))
    (unless (sibling-ptr-cast-addr-of-ref) (return 21))
    (unless (f1-dyn-array-ref) (return 22))
    (unless (f1-dyn-array-ref-overlap) (return 23))
    (unless (f2-tagref-ptr-offset) (return 24))
    (unless (f2-tagref-ptr-offset-overlap) (return 25))
    (unless (r2-write-ptrcast-tagref) (return 26))
    (unless (r2-write-inttoptr-tagref) (return 27))
    (unless (r2-write-ptrcast-addr-of-tagref) (return 28))
    (unless (r2-write-ptrcast-tagpairref-overlap) (return 29))
    (unless
      (r2-closure-nested-containers
        (lambda () : i32
          7))
      (return 30))
    (let
      [f : (-> i32)
        (lambda () : i32
          7)]
      (unless (r3-f1-var-ptr-write-fn f) (return 31))
      (unless (r3-f2-raw-struct-set-fn f) (return 32))
      (unless (r3-f2-raw-array-set-fn f) (return 33))
      (unless (r3-f2-raw-struct-set-tagref) (return 34))
      (unless (r3-f2-raw-array-set-tagref) (return 35))
      (unless (r3-f2-safe-replace-deref f) (return 36)))
    42))