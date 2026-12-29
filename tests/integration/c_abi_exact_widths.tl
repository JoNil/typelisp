;; #11830. The integer register may be wider than the object at a page end.
(defstruct T3
  (:repr c)
  (a u8)
  (b u8)
  (c u8))

(defstruct T5
  (:repr c)
  (a u8)
  (b u8)
  (c u8)
  (d u8)
  (e u8))

(defstruct T6
  (:repr c)
  (a u8)
  (b u8)
  (c u8)
  (d u8)
  (e u8)
  (f u8))

(defstruct T7
  (:repr c)
  (a u8)
  (b u8)
  (c u8)
  (d u8)
  (e u8)
  (f u8)
  (g u8))

(defstruct T11
  (:repr c)
  (x T5)
  (y T6))

(unsafe
  (extern (check-widths [x : T3] [y : T5] [z : T6] [w : T7]) : T3 (:symbol "tl_check_widths")))

(unsafe
  (extern (check-tail [v : T11]) : T11 (:symbol "tl_check_tail")))

(unsafe
  (extern check-tail-ptr (:symbol "tl_check_tail_ptr") : (CFunc
    non-null
    (-> T11 T11))))

(define (check
  [p : (MutPtr u8)]
  [q : (MutPtr u8)]
  [r : (MutPtr u8)]
  [s : (MutPtr u8)]) : i64
  (unsafe
    (let
      [p3 (ptr-cast (ptr-offset p 8) : (MutPtr T3))]
      [p5 (ptr-cast q : (MutPtr T5))]
      [p6 (ptr-cast r : (MutPtr T6))]
      [p7 (ptr-cast s : (MutPtr T7))]
      [p11 (ptr-cast p : (MutPtr T11))]
      (ptr-write! p3 (T3 1 2 203))
      (ptr-write! p5 (T5 4 5 6 7 208))
      (ptr-write! p6 (T6 9 10 11 12 13 214))
      (ptr-write! p7 (T7 15 16 17 18 19 220 221))
      ;; Pass raw reads directly, before field projections can scalarize them.
      (let
        [out
          (check-widths (ptr-read p3) (ptr-read p5) (ptr-read p6) (ptr-read p7))]
        [x (ptr-read p3)]
        [y (ptr-read p5)]
        [z (ptr-read p6)]
        [w (ptr-read p7)]
        (unless (and (= out.a 1) (= out.b 2) (= out.c 203)) (return 3))
        (unless (and (= x.a 1) (= x.b 2) (= x.c 203)) (return 4))
        (unless
          (and (= y.a 4) (= y.b 5) (= y.c 6) (= y.d 7) (= y.e 208))
          (return 5))
        (unless
          (and
            (= z.a 9)
            (= z.b 10)
            (= z.c 11)
            (= z.d 12)
            (= z.e 13)
            (= z.f 214))
          (return 6))
        (unless
          (and
            (= w.a 15)
            (= w.b 16)
            (= w.c 17)
            (= w.d 18)
            (= w.e 19)
            (= w.f 220)
            (= w.g 221))
          (return 7))
        ;; Reuse the first boundary for a partial second SysV eightbyte.
        (ptr-write! p11 (T11 y z))
        (let
          [tail (check-tail-ptr (check-tail (ptr-read p11)))]
          (if (and
            (= tail.x.a 4)
            (= tail.x.e 208)
            (= tail.y.a 9)
            (= tail.y.f 214))
            42
            11))))))

(define (main) : i64
  (unsafe
    (cfg
      linux
      (let
        [base (syscall 9 0 32768 3 0x22 -1 0)]
        (when (< base 0) (return 1))
        ;; Every other page is PROT_NONE.
        (unless
          (and
            (= (syscall 10 (+ base 4096) 4096 0) 0)
            (= (syscall 10 (+ base 12288) 4096 0) 0)
            (= (syscall 10 (+ base 20480) 4096 0) 0)
            (= (syscall 10 (+ base 28672) 4096 0) 0))
          (return 2))
        (let
          [p (int->ptr (cast base : u64) : (MutPtr u8))]
          (check
            (ptr-offset p (- 4096 11))
            (ptr-offset p (- 12288 5))
            (ptr-offset p (- 20480 6))
            (ptr-offset p (- 28672 7)))))
      (let
        [p (make-array u8 11)]
        [q (make-array u8 5)]
        [r (make-array u8 6)]
        [s (make-array u8 7)]
        (check
          (__tl_array-data p)
          (__tl_array-data q)
          (__tl_array-data r)
          (__tl_array-data s))))))