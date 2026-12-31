;; Regression tests for #13260: aligned and unaligned byte spans across
;; stdlib.string's equality, prefix, and copy paths.
(import stdlib.iterator)
(import stdlib.string)

(define sentinel : u8
  (cast 238 : u8))

(define (make-pattern-bytes [len : i64] [seed : i64]) : (__tl_dyn-array u8)
  (let
    [buf : (__tl_dyn-array u8) (__tl_make-array u8 len)]
    [i : i64 0]
    (while (< i len)
      (set! (array-ref buf i) (cast (+ 33 (% (+ (* i 17) seed) 90)) : u8))
      (set! i (+ i 1)))
    buf))

(define (make-shifted-string
  [prefix-pad : i64]
  [payload : (& payload (__tl_dyn-array u8))]
  [len : i64]
  [suffix-pad : i64]) : String
  (let
    [total : i64 (+ prefix-pad (+ len suffix-pad))]
    [buf : (__tl_dyn-array u8) (__tl_make-array u8 total)]
    [i : i64 0]
    (while (< i total)
      (set! (array-ref buf i) (cast 65 : u8))
      (set! i (+ i 1)))
    (set! i 0)
    (while (< i len)
      (set! (array-ref buf (+ prefix-pad i)) (array-ref payload i))
      (set! i (+ i 1)))
    (unsafe
      (string-from-bytes (ptr-cast (__tl_array-data buf) : (Ptr u8)) total))))

(define (check-repro-13260) : i64
  (let
    [bad : i64 0]
    [s-lit : String "aaaa"]
    [s-heap : String (string.copy (& s-lit))]
    [s-tail-diff : String (string.copy "aaab")]
    [s-head-diff : String (string.copy "baaa")]
    (unless
      (string.is-string-prefix-at
        (& s-lit)
        (string.substring-view (& s-lit) 0 3)
        1)
      (set! bad (+ bad 1)))
    (unless
      (string.is-string-prefix-at
        (& s-heap)
        (string.substring-view (& s-heap) 0 3)
        1)
      (set! bad (+ bad 1)))
    (unless
      (string.eq
        (string.substring-view (& s-heap) 0 3)
        (string.substring-view (& s-heap) 1 3))
      (set! bad (+ bad 1)))
    (when
      (string.is-string-prefix-at
        (& s-tail-diff)
        (string.substring-view (& s-tail-diff) 0 3)
        1)
      (set! bad (+ bad 1)))
    (when
      (string.is-string-prefix-at
        (& s-head-diff)
        (string.substring-view (& s-head-diff) 0 3)
        1)
      (set! bad (+ bad 1)))
    bad))

(define (check-eq-and-prefix-matrix) : i64
  (let
    [bad : i64 0]
    [same-buf : String "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"]
    [max-len : i64 36]
    [payload : (__tl_dyn-array u8) (make-pattern-bytes max-len 5)]
    [len : i64 0]
    (while (<= len max-len)
      (let
        [lo : i64 0]
        (while (< lo 8)
          (let
            [left-host : String (make-shifted-string lo (& payload) len 8)]
            [left-view : (& left-host str)
              (string.substring-view (& left-host) lo len)]
            [ro : i64 0]
            (while (< ro 8)
              (let
                [right-host : String (make-shifted-string ro (& payload) len 8)]
                [right-view : (& right-host str)
                  (string.substring-view (& right-host) ro len)]
                (unless (string.eq left-view right-view) (set! bad (+ bad 1)))
                (unless
                  (string.is-string-prefix-at (& right-host) left-view ro)
                  (set! bad (+ bad 1)))
                (unless
                  (string.is-string-prefix-at (& left-host) right-view lo)
                  (set! bad (+ bad 1)))
                (unless
                  (string.eq
                    (string.substring-view (& same-buf) lo len)
                    (string.substring-view (& same-buf) ro len))
                  (set! bad (+ bad 1)))
                (unless
                  (string.is-string-prefix-at
                    (& same-buf)
                    (string.substring-view (& same-buf) lo len)
                    ro)
                  (set! bad (+ bad 1)))
                (when
                  (> len 0)
                  (let
                    [shorter : (& left-host str)
                      (string.substring-view (& left-host) lo (- len 1))]
                    (when (string.eq left-view shorter) (set! bad (+ bad 1)))))
                (when
                  (> len 0)
                  (let
                    [step : i64
                      (if (<= len 17)
                        1
                        (shr len 1))]
                    [pos : i64 0]
                    (while (< pos len)
                      (let
                        [saved : u8 (array-ref payload pos)]
                        (set!
                          (array-ref payload pos)
                          (cast (bit-xor (cast saved : i64) 1) : u8))
                        (let
                          [diff-host : String
                            (make-shifted-string ro (& payload) len 8)]
                          [diff-view : (& diff-host str)
                            (string.substring-view (& diff-host) ro len)]
                          (when
                            (string.eq left-view diff-view)
                            (set! bad (+ bad 1)))
                          (when
                            (string.is-string-prefix-at
                              (& diff-host)
                              left-view
                              ro)
                            (set! bad (+ bad 1))))
                        (set! (array-ref payload pos) saved))
                      (set! pos (+ pos step)))
                    (let
                      [last : i64 (- len 1)]
                      [saved : u8 (array-ref payload last)]
                      (set!
                        (array-ref payload last)
                        (cast (bit-xor (cast saved : i64) 1) : u8))
                      (let
                        [diff-host : String
                          (make-shifted-string ro (& payload) len 8)]
                        [diff-view : (& diff-host str)
                          (string.substring-view (& diff-host) ro len)]
                        (when
                          (string.eq left-view diff-view)
                          (set! bad (+ bad 1)))
                        (when
                          (string.is-string-prefix-at
                            (& diff-host)
                            left-view
                            ro)
                          (set! bad (+ bad 1))))
                      (set! (array-ref payload last) saved)))))
              (set! ro (+ ro 1))))
          (set! lo (+ lo 1))))
      (set! len (+ len 1)))
    bad))

;; Whether `view` equals the first `len` bytes of "%xmm0 r12d", compared with a
;; literal so that `eq` is specialized for its length.
(define (eq-literal-prefix? [view : (& str)] [len : i64]) : bool
  (cond
    [(= len 0) (string.eq view "")]
    [(= len 1) (string.eq view "%")]
    [(= len 2) (string.eq view "%x")]
    [(= len 3) (string.eq view "%xm")]
    [(= len 4) (string.eq view "%xmm")]
    [(= len 5) (string.eq view "%xmm0")]
    [(= len 6) (string.eq view "%xmm0 ")]
    [(= len 7) (string.eq view "%xmm0 r")]
    [(= len 8) (string.eq view "%xmm0 r1")]
    [(= len 9) (string.eq view "%xmm0 r12")]
    [else (string.eq view "%xmm0 r12d")]))

;; Views at every offset against literals of length 0 to 10: equal bytes match
;; whatever surrounds the view, and a change of any single byte does not.
(define (check-literal-matrix) : i64
  (let
    [bad : i64 0]
    [text : String "%xmm0 r12d"]
    [buf : (__tl_dyn-array u8) (__tl_make-array u8 32)]
    (for [len (iterator.range 0 11)]
      (for [off (iterator.range 0 8)]
        (for [flip (iterator.range -1 len)]
          (for [i (iterator.range 0 32)]
            (set! (array-ref buf i) sentinel))
          (for [i (iterator.range 0 len)]
            (set!
              (array-ref buf (+ off i))
              (cast
                (bit-xor
                  (cast (string.char-at (& text) i) : i64)
                  (if (= i flip)
                    1
                    0))
                : u8)))
          (let
            [host : String
              (unsafe
                (string-from-bytes
                  (ptr-cast (__tl_array-data buf) : (Ptr u8))
                  32))]
            (unless
              (=
                (eq-literal-prefix?
                  (string.substring-view (& host) off len)
                  len)
                (< flip 0))
              (+= bad 1))))))
    bad))

(define (check-copy-matrix) : i64
  (let
    [bad : i64 0]
    [max-len : i64 36]
    [payload : (__tl_dyn-array u8) (make-pattern-bytes max-len 13)]
    [dst-size : i64 64]
    [dst-buf : (__tl_dyn-array u8) (__tl_make-array u8 dst-size)]
    [dst : (MutPtr u8)
      (unsafe
        (__tl_array-data dst-buf))]
    [len : i64 0]
    (while (<= len max-len)
      (let
        [so : i64 0]
        (while (< so 8)
          (let
            [src-host : String (make-shifted-string so (& payload) len 8)]
            [src-view : (& src-host str)
              (string.substring-view (& src-host) so len)]
            [do : i64 0]
            (while (< do 8)
              (let
                [i : i64 0]
                (while (< i dst-size)
                  (set! (array-ref dst-buf i) sentinel)
                  (set! i (+ i 1)))
                (unsafe
                  (string.str-copy-borrowed-bytes-into src-view dst do len))
                (set! i 0)
                (while (< i dst-size)
                  (let
                    [want : u8
                      (if (and (>= i do) (< i (+ do len)))
                        (array-ref payload (- i do))
                        sentinel)]
                    (unless (= (array-ref dst-buf i) want) (set! bad (+ bad 1))))
                  (set! i (+ i 1)))
                (set! i 0)
                (while (< i dst-size)
                  (set! (array-ref dst-buf i) sentinel)
                  (set! i (+ i 1)))
                (unsafe
                  (string.string-bytes-copy!
                    (ptr-offset dst do)
                    (ptr-offset (string-data (& src-host)) so)
                    len))
                (set! i 0)
                (while (< i dst-size)
                  (let
                    [want : u8
                      (if (and (>= i do) (< i (+ do len)))
                        (array-ref payload (- i do))
                        sentinel)]
                    (unless (= (array-ref dst-buf i) want) (set! bad (+ bad 1))))
                  (set! i (+ i 1))))
              (set! do (+ do 1))))
          (set! so (+ so 1))))
      (let
        [owned-src : String (make-shifted-string 0 (& payload) len 0)]
        [do : i64 0]
        (while (< do 8)
          (let
            [i : i64 0]
            (while (< i dst-size)
              (set! (array-ref dst-buf i) sentinel)
              (set! i (+ i 1)))
            (unsafe
              (string.str-copy-owned-bytes-into
                (string.copy (& owned-src))
                dst
                do
                len))
            (set! i 0)
            (while (< i dst-size)
              (let
                [want : u8
                  (if (and (>= i do) (< i (+ do len)))
                    (array-ref payload (- i do))
                    sentinel)]
                (unless (= (array-ref dst-buf i) want) (set! bad (+ bad 1))))
              (set! i (+ i 1))))
          (set! do (+ do 1))))
      (set! len (+ len 1)))
    ;; Unaligned views through concat3/4/5-borrowed, copy, append, and substring.
    (let
      [base : String "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJ"]
      [v1 : (& base str) (string.substring-view (& base) 1 3)]
      [v2 : (& base str) (string.substring-view (& base) 5 7)]
      [v3 : (& base str) (string.substring-view (& base) 13 9)]
      [v4 : (& base str) (string.substring-view (& base) 23 5)]
      [v5 : (& base str) (string.substring-view (& base) 29 11)]
      [c3 : String (string.concat3-borrowed v1 v2 v3)]
      [c4 : String (string.concat4-borrowed v1 v2 v3 v4)]
      [c5 : String (string.concat5-borrowed v1 v2 v3 v4 v5)]
      [cp : String (string.copy v3)]
      [ap : String (string.append v1 v2)]
      [sb : String (string.substring (& base) 13 9)]
      (unless (string.eq (& c3) "12356789abdefghijkl") (set! bad (+ bad 1)))
      (unless
        (string.eq (& c4) "12356789abdefghijklnopqr")
        (set! bad (+ bad 1)))
      (unless
        (string.eq (& c5) "12356789abdefghijklnopqrtuvwxyzABCD")
        (set! bad (+ bad 1)))
      (unless (string.eq (& cp) "defghijkl") (set! bad (+ bad 1)))
      (unless (string.eq (& ap) "12356789ab") (set! bad (+ bad 1)))
      (unless (string.eq (& sb) "defghijkl") (set! bad (+ bad 1))))
    bad))

(define (main) : i64
  (let
    [bad : i64
      (+
        (check-repro-13260)
        (+
          (check-eq-and-prefix-matrix)
          (+ (check-literal-matrix) (check-copy-matrix))))]
    (if (= bad 0)
      42
      1)))