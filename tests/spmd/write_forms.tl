;; #12903: a helper that writes has an effect, whatever it writes and through whatever
;; name. Each form runs in a loop of its own, on the caller's storage or, with `own`, on
;; storage of the helper. Exits 42, or with the number of the first form whose effect
;; differs from the 16 of the scalar loop. The `copy-` forms set a local copy, so they
;; have none, but read what they copy.
(defstruct Pt
  (x i64)
  (y i64))

(defenum Opt
  (Em)
  (Fu (__tl_dyn-array i64)))

(defstruct N
  (a (__tl_dyn-array i64))
  (n i64)
  (b (Box i64))
  (f (Array i64 4))
  (p Pt)
  (e Opt)
  (t (Tuple i64 i64))
  (c bool)
  (h char)
  (d f64))

(define (new [z : i64]) : N
  (N
    (__tl_make-array i64 4)
    z
    (box 0)
    (make-array i64 4)
    (Pt 0 0)
    (Fu (__tl_make-array i64 4))
    (tuple 0 0)
    false
    'a'
    0.0))

(define (part [s : (&mut (Slice i64))])
  (:cold) : unit
  (set! (array-ref s 1) (+ (array-ref s 1) 1)))

(define (inc [q : (&mut i64)])
  (:cold) : unit
  (set! (deref q) (+ (deref q) 1)))

(define (size [z : (&mut N)])
  (:cold) : i64
  (+
    (- (array-length z.a) 4)
    (+
      (array-ref z.a 1)
      (+
        z.n
        (+
          (deref z.b)
          (+
            (array-ref z.f 1)
            (+
              z.p.x
              (+
                (match z.e
                  [(Em) 0]
                  [(Fu x) (+ (- (array-length x) 4) (array-ref x 1))])
                (+
                  (tuple-ref z.t 0)
                  (+
                    (if z.c
                      32
                      0)
                    (+
                      (if (= z.h 'b')
                        32
                        0)
                      (cast z.d : i64))))))))))))

;; The `while` keeps each call from being inlined.
(define (write-elem [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (set! (array-ref c.a 1) (+ (array-ref c.a 1) 1))))

(define (write-elem-let [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t c.a]
      (set! (array-ref t 1) (+ (array-ref t 1) 1)))))

(define (write-elem-match [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (match c.a
      [t (set! (array-ref t 1) (+ (array-ref t 1) 1))])))

(define (write-elem-enum [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (match c.e
      [(Em) unit]
      [(Fu t) (set! (array-ref t 1) (+ (array-ref t 1) 1))])))

(define (write-fixed [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (set! (array-ref c.f 1) (+ (array-ref c.f 1) 1))))

(define (write-fixed-let [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t c.f]
      (set! (array-ref t 1) (+ (array-ref t 1) 1)))))

(define (write-fixed-match [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (match c.f
      [t (set! (array-ref t 1) (+ (array-ref t 1) 1))])))

(define (write-fixed-ref [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t (&mut c.f)]
      (set! (array-ref t 1) (+ (array-ref t 1) 1)))))

(define (write-field [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (set! c.n (+ c.n 1))))

(define (write-field2 [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (set! c.p.x (+ c.p.x 1))))

(define (write-struct-let [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t c.p]
      (set! t.x (+ t.x 1)))))

(define (write-struct-match [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (match c.p
      [t (set! t.x (+ t.x 1))])))

(define (write-struct-pat [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (match c.p
      [(Pt x y) (set! x (+ x 1))])))

(define (write-struct-ref [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t (&mut c.p)]
      (set! t.x (+ t.x 1)))))

(define (write-struct-set [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (set! c.p (Pt (+ c.p.x 1) 0))))

(define (write-struct-refset [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t (&mut c.p)]
      (set! (deref t) (Pt (+ t.x 1) 0)))))

(define (write-box [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (set! (deref c.b) (+ (deref c.b) 1))))

(define (write-box-let [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t c.b]
      (set! (deref t) (+ (deref t) 1)))))

(define (write-box-ref [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t (&mut c.b)]
      (set! (deref (deref t)) (+ (deref (deref t)) 1)))))

(define (write-push [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (__tl_array-push! c.a 1)))

(define (write-push-let [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t c.a]
      (__tl_array-push! t 1))))

(define (write-push-match [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (match c.a
      [t (__tl_array-push! t 1)])))

(define (write-push-enum [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (match c.e
      [(Em) unit]
      [(Fu t) (__tl_array-push! t 1)])))

(define (write-push-ref [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t (&mut c.a)]
      (__tl_array-push! t 1))))

(define (write-replace [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (set! c.n (+ (replace! c.n 0) 1))))

(define (write-replace-array [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [old (replace! c.a (__tl_make-array i64 4))]
      (set! (array-ref c.a 1) (+ (array-ref old 1) 1)))))

(define (write-replace-let [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t (&mut c.a)]
      [old (replace! (deref t) (__tl_make-array i64 4))]
      (set! (array-ref t 1) (+ (array-ref old 1) 1)))))

(define (write-array-set [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (set! c.a (__tl_make-array i64 (+ 1 (array-length c.a))))))

(define (write-slice [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (part (slice-mut-view c.a 0 3))))

(define (write-ref-arg [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (inc (&mut c.n))))

(define (write-ref-let [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t (&mut c.n)]
      (set! (deref t) (+ (deref t) 1)))))

(define (write-tuple [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (set! c.t (tuple (+ (tuple-ref c.t 0) 1) 0))))

(define (write-for-ref [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (for [t (&mut c.a)]
      (set! (deref t) (+ (deref t) 1)))))

(define (write-while-elem [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [j 1]
      (while (< j 2)
        (set! (array-ref c.a j) (+ (array-ref c.a j) 1))
        (set! j (+ j 1))))))

(define (write-for-own [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (for [t (array (&mut c.n))]
      (set! (deref t) (+ (deref t) 1)))))

(define (write-for-own-shadow [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t (box 0)]
      (for [t (array (&mut c.n))]
        (set! (deref t) (+ (deref t) 1))))))

(define (write-lambda [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [f
        (lambda ([q : (&mut i64)])
          (set! (deref q) (+ (deref q) 1)))]
      (f (&mut c.n)))))

(define (write-call-shadow [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [part inc]
      (part (&mut c.n)))))

(define (write-copy-let [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t c.n]
      (set! t (+ t 1)))))

(define (write-copy-let-typed [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t : i64 c.n]
      (set! t (+ t 1)))))

(define (write-copy-match [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (match c.n
      [t (set! t (+ t 1))])))

(define (write-copy-bool [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t c.c]
      (set! t (not t)))))

(define (write-copy-char [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t c.h]
      (set!
        t
        (if (= t 'a')
          'b'
          'a')))))

(define (write-copy-float [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t c.d]
      (set! t (+ t 1.0)))))

(define (write-copy-elem [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t (array-ref c.a 1)]
      (set! t (+ t 1)))))

(define (write-copy-elem-match [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (match (array-ref c.a 1)
      [t (set! t (+ t 1))])))

(define (write-copy-box [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t (deref c.b)]
      (set! t (+ t 1)))))

(define (write-copy-box-match [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (match (deref c.b)
      [t (set! t (+ t 1))])))

(define (write-copy-tuple [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t (tuple-ref c.t 0)]
      (set! t (+ t 1)))))

(define (write-copy-tuple-pat [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (match c.t
      [(tuple t _) (set! t (+ t 1))])))

(define (write-copy-struct-pat [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (match c.p
      [(Pt t _) (set! t (+ t 1))])))

(define (write-copy-nested [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [t c.p.x]
      (set! t (+ t 1)))))

(define (write-copy-ref-param [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (let
      [q (&mut c.n)]
      [t (deref q)]
      (set! t (+ t 1)))))

(define (write-copy-bool-match [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (match c.c
      [t (set! t true)])))

(define (write-copy-float-match [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (match c.d
      [t (set! t (+ t 1.0))])))

(define (write-copy-char-match [_c : (&mut r N)] [k : i64])
  (:cold) : unit
  (let
    [c (cfg own (new 0) _c)]
    (while (< k 0)
      unit)
    (match c.h
      [t (set! t 'b')])))

(define (run-elem [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-elem z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-elem-let [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-elem-let z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-elem-match [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-elem-match z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-elem-enum [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-elem-enum z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-fixed [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-fixed z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-fixed-let [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-fixed-let z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-fixed-match [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-fixed-match z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-fixed-ref [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-fixed-ref z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-field [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-field z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-field2 [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-field2 z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-struct-let [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-struct-let z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-struct-match [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-struct-match z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-struct-pat [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-struct-pat z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-struct-ref [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-struct-ref z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-struct-set [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-struct-set z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-struct-refset [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-struct-refset z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-box [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-box z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-box-let [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-box-let z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-box-ref [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-box-ref z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-push [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-push z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-push-let [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-push-let z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-push-match [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-push-match z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-push-enum [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-push-enum z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-push-ref [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-push-ref z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-replace [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-replace z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-replace-array [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-replace-array z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-replace-let [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-replace-let z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-array-set [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-array-set z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-slice [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-slice z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-ref-arg [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-ref-arg z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-ref-let [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-ref-let z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-tuple [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-tuple z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-for-ref [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-for-ref z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-while-elem [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-while-elem z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-for-own [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-for-own z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-for-own-shadow [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-for-own-shadow z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-lambda [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-lambda z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-call-shadow [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-call-shadow z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-let [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-let z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-let-typed [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-let-typed z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-match [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-match z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-bool [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-bool z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-char [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-char z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-float [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-float z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-elem [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-elem z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-elem-match [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-elem-match z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-box [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-box z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-box-match [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-box-match z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-tuple [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-tuple z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-tuple-pat [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-tuple-pat z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-struct-pat [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-struct-pat z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-nested [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-nested z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-ref-param [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-ref-param z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-bool-match [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-bool-match z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-float-match [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-float-match z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (run-copy-char-match [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)])
  (:cold) : unit
  (foreach
    ([i : i64 0 16])
    (begin
      (write-copy-char-match z 1)
      (if (> i 0)
        (set! (array-ref o i) 7)
        (set! (array-ref o i) 1)))))

(define (ok? [o : (&mut (__tl_dyn-array i64))] [z : (&mut N)] [want : i64])
  (:cold) : bool
  (and (= (size z) want) (= (array-ref o 0) 1) (= (array-ref o 15) 7)))

(define (main) : i64
  (let
    [o : (__tl_dyn-array i64) (__tl_make-array i64 16)]
    (let
      [z : N (new 0)]
      (run-elem (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 1)))
    (let
      [z : N (new 0)]
      (run-elem-let (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 2)))
    (let
      [z : N (new 0)]
      (run-elem-match (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 3)))
    (let
      [z : N (new 0)]
      (run-elem-enum (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 4)))
    (let
      [z : N (new 0)]
      (run-fixed (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 5)))
    (let
      [z : N (new 0)]
      (run-fixed-let (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 6)))
    (let
      [z : N (new 0)]
      (run-fixed-match (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 7)))
    (let
      [z : N (new 0)]
      (run-fixed-ref (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 8)))
    (let
      [z : N (new 0)]
      (run-field (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 9)))
    (let
      [z : N (new 0)]
      (run-field2 (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 10)))
    (let
      [z : N (new 0)]
      (run-struct-let (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 11)))
    (let
      [z : N (new 0)]
      (run-struct-match (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 12)))
    (let
      [z : N (new 0)]
      (run-struct-pat (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 13)))
    (let
      [z : N (new 0)]
      (run-struct-ref (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 14)))
    (let
      [z : N (new 0)]
      (run-struct-set (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 15)))
    (let
      [z : N (new 0)]
      (run-struct-refset (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 16)))
    (let
      [z : N (new 0)]
      (run-box (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 17)))
    (let
      [z : N (new 0)]
      (run-box-let (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 18)))
    (let
      [z : N (new 0)]
      (run-box-ref (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 19)))
    (let
      [z : N (new 0)]
      (run-push (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 20)))
    (let
      [z : N (new 0)]
      (run-push-let (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 21)))
    (let
      [z : N (new 0)]
      (run-push-match (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 22)))
    (let
      [z : N (new 0)]
      (run-push-enum (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 23)))
    (let
      [z : N (new 0)]
      (run-push-ref (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 24)))
    (let
      [z : N (new 0)]
      (run-replace (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 25)))
    (let
      [z : N (new 0)]
      (run-replace-array (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 26)))
    (let
      [z : N (new 0)]
      (run-replace-let (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 27)))
    (let
      [z : N (new 0)]
      (run-array-set (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 28)))
    (let
      [z : N (new 0)]
      (run-slice (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 29)))
    (let
      [z : N (new 0)]
      (run-ref-arg (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 30)))
    (let
      [z : N (new 0)]
      (run-ref-let (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 31)))
    (let
      [z : N (new 0)]
      (run-tuple (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 32)))
    (let
      [z : N (new 0)]
      (run-for-ref (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 33)))
    (let
      [z : N (new 0)]
      (run-while-elem (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 34)))
    (let
      [z : N (new 0)]
      (run-for-own (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 35)))
    (let
      [z : N (new 0)]
      (run-for-own-shadow (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 36)))
    (let
      [z : N (new 0)]
      (run-lambda (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 37)))
    (let
      [z : N (new 0)]
      (run-call-shadow (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) (cfg own 0 16)) (return 38)))
    (let
      [z : N (new 0)]
      (run-copy-let (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 39)))
    (let
      [z : N (new 0)]
      (run-copy-let-typed (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 40)))
    (let
      [z : N (new 0)]
      (run-copy-match (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 41)))
    (let
      [z : N (new 0)]
      (run-copy-bool (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 141)))
    (let
      [z : N (new 0)]
      (run-copy-char (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 43)))
    (let
      [z : N (new 0)]
      (run-copy-float (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 44)))
    (let
      [z : N (new 0)]
      (run-copy-elem (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 45)))
    (let
      [z : N (new 0)]
      (run-copy-elem-match (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 46)))
    (let
      [z : N (new 0)]
      (run-copy-box (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 47)))
    (let
      [z : N (new 0)]
      (run-copy-box-match (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 48)))
    (let
      [z : N (new 0)]
      (run-copy-tuple (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 49)))
    (let
      [z : N (new 0)]
      (run-copy-tuple-pat (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 50)))
    (let
      [z : N (new 0)]
      (run-copy-struct-pat (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 51)))
    (let
      [z : N (new 0)]
      (run-copy-nested (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 52)))
    (let
      [z : N (new 0)]
      (run-copy-ref-param (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 53)))
    (let
      [z : N (new 0)]
      (run-copy-bool-match (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 54)))
    (let
      [z : N (new 0)]
      (run-copy-float-match (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 55)))
    (let
      [z : N (new 0)]
      (run-copy-char-match (&mut o) (&mut z))
      (unless (ok? (&mut o) (&mut z) 0) (return 56)))
    42))