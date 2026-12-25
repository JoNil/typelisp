;; Two objects that are alive together must not share a byte of the frame. Each
;; test hands start and size of every live object to `note!`, which compares it
;; with all noted before. Every object is written before and read after the last
;; `note!`, so all of them are alive in between.
(defstruct Pair
  (x i64)
  (y i64))

(defstruct Small
  (a u8)
  (b u16)
  (c u32))

(define starts : (Array u64 16)
  (make-array u64 16))
(define ends : (Array u64 16)
  (make-array u64 16))
(define used : i64
  0)
(define clashes : i64
  0)

;; Recursive, so it stays a call and nothing is known about the addresses.
(define (note! [start : u64] [size : u64] [k : i64]) : unit
  (if (>= k used)
    (begin
      (set! (array-ref starts used) start)
      (set! (array-ref ends used) (+ start size))
      (+= used 1))
    (begin
      (when
        (and
          (< start (array-ref ends k))
          (< (array-ref starts k) (+ start size)))
        (+= clashes 1))
      (note! start size (+ k 1)))))

(define (note-i64! [p : (MutPtr i64)] [words : u64]) : unit
  (note!
    (unsafe
      (ptr->int p))
    (* words 8)
    0))

(define (note-u8! [p : (MutPtr u8)] [bytes : u64]) : unit
  (note!
    (unsafe
      (ptr->int p))
    bytes
    0))

(define (straight [s : i64]) : i64
  (let
    [word : i64 s]
    [byte : u8 (cast s : u8)]
    [pair : Pair (Pair (+ s 1) (+ s 2))]
    [small : Small
      (Small (cast s : u8) (cast (+ s 3) : u16) (cast (+ s 4) : u32))]
    [five (make-array i64 5)]
    [one (make-array i64 1)]
    [bytes (make-array u8 13)]
    [flag : bool (= s 7)]
    (set! (array-ref five 4) (+ s 5))
    (set! (array-ref one 0) (+ s 6))
    (set! (array-ref bytes 12) (cast (+ s 7) : u8))
    (unsafe
      (note-i64! (ptr-addr-of word) (cast 1 : u64))
      (note-u8! (ptr-addr-of byte) (cast 1 : u64))
      (note-i64! (ptr-cast (ptr-addr-of pair) : (MutPtr i64)) (cast 2 : u64))
      (note-u8! (ptr-cast (ptr-addr-of small) : (MutPtr u8)) (cast 8 : u64))
      (note-i64! (ptr-cast (ptr-addr-of five) : (MutPtr i64)) (cast 5 : u64))
      (note-i64! (ptr-cast (ptr-addr-of one) : (MutPtr i64)) (cast 1 : u64))
      (note-u8! (ptr-cast (ptr-addr-of bytes) : (MutPtr u8)) (cast 13 : u64))
      (note-u8! (ptr-cast (ptr-addr-of flag) : (MutPtr u8)) (cast 1 : u64)))
    (+
      (+ (+ word (cast byte : i64)) (+ pair.x pair.y))
      (+
        (+ (cast small.a : i64) (+ (cast small.b : i64) (cast small.c : i64)))
        (+
          (+ (array-ref five 4) (array-ref one 0))
          (+
            (cast (array-ref bytes 12) : i64)
            (if flag
              1
              0)))))))

;; Objects of one arm beside the one that lives past the join.
(define (branches [s : i64]) : i64
  (let
    [outer (make-array i64 3)]
    [r : i64 0]
    (set! (array-ref outer 2) s)
    (unsafe
      (note-i64! (ptr-cast (ptr-addr-of outer) : (MutPtr i64)) (cast 3 : u64)))
    (if (= (bit-and s 1) 0)
      (let
        [a : Pair (Pair s 2)]
        [b (make-array i64 4)]
        (set! (array-ref b 3) s)
        (unsafe
          (note-i64! (ptr-cast (ptr-addr-of a) : (MutPtr i64)) (cast 2 : u64))
          (note-i64! (ptr-cast (ptr-addr-of b) : (MutPtr i64)) (cast 4 : u64)))
        (set! r (+ a.x (+ a.y (array-ref b 3)))))
      (let
        [c (make-array i64 6)]
        [d : i64 s]
        (set! (array-ref c 5) s)
        (unsafe
          (note-i64! (ptr-cast (ptr-addr-of c) : (MutPtr i64)) (cast 6 : u64))
          (note-i64! (ptr-addr-of d) (cast 1 : u64)))
        (set! r (+ d (array-ref c 5)))))
    (+ r (array-ref outer 2))))

;; `keep` and `carried` live round the loop, `step` only inside. One trip notes.
(define (loops [n : i64]) : i64
  (let
    [keep (make-array i64 3)]
    [carried : Pair (Pair 1 2)]
    [r : i64 0]
    [i : i64 0]
    (set! (array-ref keep 1) n)
    (unsafe
      (note-i64! (ptr-cast (ptr-addr-of keep) : (MutPtr i64)) (cast 3 : u64))
      (note-i64! (ptr-cast (ptr-addr-of carried) : (MutPtr i64)) (cast 2 : u64)))
    (while (< i n)
      (let
        [step (make-array i64 4)]
        [w : i64 i]
        (set! (array-ref step 3) i)
        (when
          (= i 2)
          (unsafe
            (note-i64!
              (ptr-cast (ptr-addr-of step) : (MutPtr i64))
              (cast 4 : u64))
            (note-i64! (ptr-addr-of w) (cast 1 : u64))))
        (+= r (+ w (+ (array-ref step 3) (array-ref keep 1))))
        (set! carried (Pair carried.y (+ carried.x i))))
      (+= i 1))
    (+ r (+ carried.x carried.y))))

;; The frames of three calls that are alive together, large objects included.
(define (nested [n : i64]) : i64
  (let
    [big (make-array i64 600)]
    [w : i64 n]
    (set! (array-ref big 599) n)
    (unsafe
      (note-i64! (ptr-cast (ptr-addr-of big) : (MutPtr i64)) (cast 600 : u64))
      (note-i64! (ptr-addr-of w) (cast 1 : u64)))
    (let
      [below : i64
        (if (<= n 0)
          0
          (nested (- n 1)))]
      (+ below (+ w (array-ref big 599))))))

(define (fresh?) : bool
  (let
    [ok : bool (= clashes 0)]
    (set! used 0)
    ok))

(define (main) : i64
  (unless (= (straight 7) 99) (return 1))
  (unless (= used 8) (return 2))
  (unless (fresh?) (return 3))
  (unless (= (branches 8) 26) (return 4))
  (unless (fresh?) (return 5))
  (unless (= (branches 9) 27) (return 6))
  (unless (fresh?) (return 7))
  (unless (= (loops 5) 58) (return 8))
  (unless (= used 4) (return 9))
  (unless (fresh?) (return 10))
  (unless (= (nested 2) 6) (return 11))
  (unless (= used 6) (return 12))
  (unless (fresh?) (return 13))
  42)