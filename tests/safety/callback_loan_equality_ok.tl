(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (peek [_w : (& k Wrapped)] [item : (in k String)]) : i64
  (string.string-length (& item)))

(define (eat [_w : (& k Wrapped)] [item : String]) : i64
  (string.string-length (& item)))

(defenum SameChoice
  (:lifetimes r)
  (A (&mut r (-> (& k Wrapped) (in k String) i64)))
  (B (&mut r (-> (& k Wrapped) (in k String) i64))))

(defenum SrcMutRes
  (:lifetimes r)
  (Ok i64)
  (Err (&mut r (-> (& r Wrapped) (in r String) i64))))

(defenum DstMutRes
  (:lifetimes r)
  (Ok i64)
  (Err (&mut r (-> (& r Wrapped) (in r String) i64))))

(defenum SrcDirectRes
  (Ok i64)
  (Err (-> (& k Wrapped) (in k String) i64)))

(defenum DstDirectRes
  (Ok i64)
  (Err (-> (& k Wrapped) String i64)))

(define (match-same-or
  [m : (&mut r (-> (& k Wrapped) (in k String) i64))]
  [w : (& q Wrapped)]) : i64
  (match (SameChoice.B m)
    [(or (SameChoice.A x) (SameChoice.B x)) ((deref x) w w.text)]))

(define (try-mut-same [slot : (&mut r (-> (& r Wrapped) (in r String) i64))]) : (DstMutRes
    r)
  (let
    [_ (try (SrcMutRes.Err slot))]
    (DstMutRes.Ok 0)))

(define (call-try-mut-same
  [slot : (&mut r (-> (& r Wrapped) (in r String) i64))]
  [w : (& r Wrapped)]) : i64
  (match (try-mut-same slot)
    [(DstMutRes.Ok _) 0]
    [(DstMutRes.Err x) ((deref x) w w.text)]))

(define (try-direct-covariant
  [f : (-> (& k Wrapped) (in k String) i64)]
  [_w : (& k Wrapped)]) : DstDirectRes
  (let
    [_ (try (SrcDirectRes.Err f))]
    (DstDirectRes.Ok 0)))

(define (deref-mut-same
  [m : (&mut r (-> (& k Wrapped) (in k String) i64))]
  [w : (& q Wrapped)]) : i64
  (let
    [b (box m)]
    [arr : (Array (&mut r (-> (& k Wrapped) (in k String) i64)) 1)
      (array (deref b))]
    ((deref (array-ref arr 0)) w w.text)))

(define (deref-direct-covariant
  [b : (Box (-> (& k Wrapped) (in k String) i64))]
  [w : (& q Wrapped)]) : i64
  (let
    [arr : (Array (-> (& k Wrapped) String i64) 1) (array (deref b))]
    ((array-ref arr 0) w (string.copy "abc"))))

(define (clean-mut-peek [_m : (&mut r (-> (& k Wrapped) (in k String) i64))]) : unit
  unit)

(define (clean-eat [_f : (-> (& k Wrapped) String i64)]) : unit
  unit)

(defstruct GoodHolder
  (:lifetimes r)
  (:cleanup close-good-holder)
  (cb (&mut r (-> (& k Wrapped) (in k String) i64)) (:cleanup clean-mut-peek)))

(define (with-mut-same
  [m : (&mut r (-> (& k Wrapped) (in k String) i64))]
  [w : (& q Wrapped)]) : i64
  (with ([x m clean-mut-peek]) ((deref x) w w.text)))

(define (with-direct-covariant [w : (& q Wrapped)]) : i64
  (with ([f peek clean-eat]) (f w w.text)))

(define (holder-mut-same
  [m : (&mut r (-> (& k Wrapped) (in k String) i64))]
  [w : (& q Wrapped)]) : i64
  (with ([g (GoodHolder m) close-good-holder]) ((deref g.cb) w w.text)))

(define (peek-avx2 [_w : (& k Wrapped)] [item : (in k String)]) : i64
  (string.string-length (& item)))

(defdispatch dispatch-peek (scalar peek) (avx2 peek-avx2))

(define (call-dispatch [w : (& q Wrapped)]) : i64
  (dispatch-peek w w.text))

(define (main) : i64
  (let
    [w (Wrapped (string.copy "hello"))]
    [cb-peek : (-> (& k Wrapped) (in k String) i64) peek]
    [cb-try : (-> (& cb-try Wrapped) (in cb-try String) i64) peek]
    [cb-eat : (-> (& k Wrapped) String i64) eat]
    [v1 (match-same-or (&mut cb-peek) (& w))]
    [v2 (call-try-mut-same (&mut cb-try) (& w))]
    [v3
      (match (try-direct-covariant peek (& w))
        [(DstDirectRes.Ok _) 0]
        [(DstDirectRes.Err f) (f (& w) (string.copy "ab"))])]
    [v4 (deref-mut-same (&mut cb-peek) (& w))]
    [v5 (deref-direct-covariant (box peek) (& w))]
    [v6
      (begin
        (unsafe
          (ptr-write! (ptr-addr-of cb-peek) peek)
          (ptr-write! (ptr-addr-of cb-eat) peek))
        (cb-eat (& w) (string.copy "abcd")))]
    [v7 (with-mut-same (&mut cb-peek) (& w))]
    [v8 (with-direct-covariant (& w))]
    [v9 (holder-mut-same (&mut cb-peek) (& w))]
    [v10 (call-dispatch (& w))]
    [arr-join (array eat peek)]
    [v11 ((array-ref arr-join 1) (& w) (string.copy "abcdef"))]
    (+ (+ (+ (+ v1 v2) (+ v3 v4)) (+ (+ v5 v6) (+ v7 v8))) (+ (+ v9 v10) v11))))