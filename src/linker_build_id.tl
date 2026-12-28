(import stdlib.byte_buf)
(import stdlib.byte_le as le)
(import stdlib.iterator)
(cfg test (import stdlib.test))

(define prime1 : u64
  (cast 0x9e3779b185ebca87 : u64))
(define prime2 : u64
  (cast 0xc2b2ae3d27d4eb4f : u64))
(define prime3 : u64
  (cast 0x165667b19e3779f9 : u64))
(define prime4 : u64
  (cast 0x85ebca77c2b2ae63 : u64))

(defstruct State
  (a u64)
  (b u64)
  (c u64)
  (d u64)
  (tail u64)
  (length i64))

(define (new) : State
  (State prime1 prime2 prime3 prime4 0 0))

(define (rotate [value : u64] [count : i64]) : u64
  (bit-or (shl value count) (shr value (- 64 count))))

(define (mix! [s : (&mut State)] [word : u64]) : unit
  (set! s.a (* (rotate (+ s.a (* word prime2)) 31) prime1))
  (set! s.b (* (rotate (+ s.b (* word prime3)) 27) prime2))
  (set! s.c (* (rotate (+ s.c (* word prime4)) 23) prime3))
  (set! s.d (* (rotate (+ s.d (* word prime1)) 11) prime4)))

(define (push! [s : (&mut State)] [byte : u8]) : unit
  (set!
    s.tail
    (bit-or s.tail (shl (cast byte : u64) (* 8 (bit-and s.length 7)))))
  (+= s.length 1)
  (when (= (bit-and s.length 7) 0) (mix! s s.tail) (set! s.tail 0)))

(define (update-le! [s : (&mut State)] [value : i64] [width : i64]) : unit
  (for [i (iterator.range 0 width)]
    (push! s (le.byte-le-byte value (* 8 i)))))

(define (update! [s : (&mut State)] [data : (& bytes)]) : unit
  (let
    [n (byte_buf.bytes-length data)]
    [i : i64 0]
    (while (and (< i n) (!= (bit-and s.length 7) 0))
      (push! s (byte_buf.bytes-ref data i))
      (+= i 1))
    (while (<= i (- n 8))
      (let
        [word : u64 0]
        (unsafe
          (ptr-write!
            (ptr-cast (ptr-addr-of word) : (MutPtr (Array u8 8)))
            (ptr-read
              (ptr-cast
                (ptr-offset (byte_buf.bytes-data data) i)
                : (Ptr (Array u8 8))))))
        (mix! s word))
      (+= i 8)
      (+= s.length 8))
    (while (< i n)
      (push! s (byte_buf.bytes-ref data i))
      (+= i 1))))

(define (avalanche [value : u64]) : u64
  (let
    [x (* (bit-xor value (shr value 33)) prime2)]
    [y (* (bit-xor x (shr x 29)) prime3)]
    (bit-xor y (shr y 32))))

(define (finish! [s : (&mut State)]) : (Array u8 32)
  (let
    [n (cast s.length : u64)]
    (when (!= (bit-and s.length 7) 0) (mix! s s.tail))
    (let
      [words (array s.a s.b s.c s.d)]
      [digest (make-array u8 32)]
      (for [i (iterator.range 0 4)]
        (let
          [word (cast (avalanche (bit-xor (array-ref words i) n)) : i64)]
          (for [j (iterator.range 0 8)]
            (set!
              (array-ref digest (+ (* i 8) j))
              (le.byte-le-byte word (* j 8))))))
      digest)))

(test
  build-id-stream-splits
  (let
    [data (byte_buf.str-as-bytes "1234567890abcdefghijklmnopqrstuvwxyz")]
    (for [size (iterator.range 0 (+ 1 (byte_buf.bytes-length data)))]
      (let
        [whole (new)]
        [_ (update! (&mut whole) (byte_buf.bytes-slice-view data 0 size))]
        [expected (finish! (&mut whole))]
        (for [split (iterator.range 0 (+ 1 size))]
          (let
            [parts (new)]
            (update! (&mut parts) (byte_buf.bytes-slice-view data 0 split))
            (update! (&mut parts) (byte_buf.bytes-slice-view data split 0))
            (update!
              (&mut parts)
              (byte_buf.bytes-slice-view data split (- size split)))
            (let
              [actual (finish! (&mut parts))]
              (for [i (iterator.range 0 32)]
                (test.assert-true
                  (= (array-ref actual i) (array-ref expected i))
                  "build ID split")))))))))