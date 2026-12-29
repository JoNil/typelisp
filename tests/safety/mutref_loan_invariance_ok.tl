(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (peek [_w : (& k Wrapped)] [item : (in k String)]) : i64
  (string.string-length (& item)))

(define (eat [_w : (& k Wrapped)] [item : String]) : i64
  (string.string-length (& item)))

(define (get [w : (& k Wrapped)]) : (in k String)
  w.text)

(define (make [_w : (& k Wrapped)]) : String
  (string.copy "abcd"))

(define (take-eat-ref [m : (& r (Array (-> (& k Wrapped) String i64) 1))]) : i64
  (let
    [w (Wrapped (string.copy "aa"))]
    [f (array-ref (deref m) 0)]
    (f (& w) (string.copy "bb"))))

(define (take-eat-slice-ref [m : (& r (Slice (-> (& k Wrapped) String i64)))]) : i64
  (let
    [w (Wrapped (string.copy "aa"))]
    [f (array-ref m 0)]
    (f (& w) (string.copy "ccc"))))

(define (take-eat-array [a : (Array (-> (& k Wrapped) String i64) 1)]) : i64
  (let
    [w (Wrapped (string.copy "aa"))]
    [f (array-ref a 0)]
    (f (& w) (string.copy "dddd"))))

(define (take-eat-box [b : (Box (-> (& k Wrapped) String i64))]) : i64
  (let
    [w (Wrapped (string.copy "aa"))]
    [f (deref b)]
    (f (& w) (string.copy "eeeee"))))

(define (take-peek-mut-same
  [m : (&mut r (Array (-> (& k Wrapped) (in k String) i64) 1))]
  [w : (& q Wrapped)]) : i64
  (let
    [f (array-ref (deref m) 0)]
    (f w w.text)))

(define (take-peek-mut-shortened
  [_anchor : (& r i64)]
  [m : (&mut r (Array (-> (& k Wrapped) (in k String) i64) 1))]
  [w : (& q Wrapped)]) : i64
  (let
    [f (array-ref (deref m) 0)]
    (f w w.text)))

(define (forward-peek-mut-shortened
  [outer : (&mut a (Array (-> (& k Wrapped) (in k String) i64) 1))]
  [w : (& q Wrapped)]) : i64
  (let
    [anchor : i64 0]
    (take-peek-mut-shortened (& anchor) outer w)))

(define (take-eat-mut-same
  [m : (&mut r (Array (-> (& k Wrapped) String i64) 1))]) : i64
  (let
    [w (Wrapped (string.copy "aa"))]
    [f (array-ref (deref m) 0)]
    (f (& w) (string.copy "ffffff"))))

(define (take-get-mut-same
  [m : (&mut r (Array (-> (& k Wrapped) (in k String)) 1))]
  [w : (& q Wrapped)]) : i64
  (let
    [f (array-ref (deref m) 0)]
    (string.string-length (& (f w)))))

(define (take-peek-cb-mut-same
  [m : (&mut r (-> (& k Wrapped) (in k String) i64))]
  [w : (& q Wrapped)]) : i64
  ((deref m) w w.text))

(define (take-peek-slice-mut-same
  [m : (&mut r (Slice (-> (& k Wrapped) (in k String) i64)))]
  [w : (& q Wrapped)]) : i64
  (let
    [f (array-ref m 0)]
    (f w w.text)))

(define (get-first [a : (& k Wrapped)] [_b : (& m Wrapped)]) : (in k String)
  a.text)

(define (peek-first
  [_a : (& k Wrapped)]
  [_b : (& m Wrapped)]
  [item : (in k String)]) : i64
  (string.string-length (& item)))

(define (take-get-first-mut-same
  [arr : (&mut r (Array (-> (& k Wrapped) (& m Wrapped) (in k String)) 1))]
  [a : (& p Wrapped)]
  [b : (& q Wrapped)]) : i64
  (let
    [f (array-ref (deref arr) 0)]
    (string.string-length (& (f a b)))))

(define (take-peek-first-mut-same
  [arr : (&mut r (Array (-> (& k Wrapped) (& m Wrapped) (in k String) i64) 1))]
  [a : (& p Wrapped)]
  [b : (& q Wrapped)]) : i64
  (let
    [f (array-ref (deref arr) 0)]
    (f a b a.text)))

(define (take-get-first-alpha-direct
  [f : (-> (& a Wrapped) (& b Wrapped) (in a String))]
  [x : (& p Wrapped)]
  [y : (& q Wrapped)]) : i64
  (string.string-length (& (f x y))))

(define (take-get-first-alpha-ref
  [arr : (& r (Array (-> (& a Wrapped) (& b Wrapped) (in a String)) 1))]
  [x : (& p Wrapped)]
  [y : (& q Wrapped)]) : i64
  (let
    [f (array-ref (deref arr) 0)]
    (string.string-length (& (f x y)))))

(define (take-peek-first-alpha-direct
  [f : (-> (& a Wrapped) (& b Wrapped) (in a String) i64)]
  [x : (& p Wrapped)]
  [y : (& q Wrapped)]) : i64
  (f x y x.text))

(define (take-peek-first-alpha-ref
  [arr : (& r (Array (-> (& a Wrapped) (& b Wrapped) (in a String) i64) 1))]
  [x : (& p Wrapped)]
  [y : (& q Wrapped)]) : i64
  (let
    [f (array-ref (deref arr) 0)]
    (f x y x.text)))

(define (for-annotated-mut-same
  [arr : (&mut r (Array (-> (& k Wrapped) (in k String) i64) 1))]
  [w : (& q Wrapped)]) : i64
  (let
    [total : i64 0]
    (for [entry : (&mut r (-> (& k Wrapped) (in k String) i64)) arr]
      (+= total ((deref entry) w w.text)))
    total))

(define (for-annotated-ref-covariant
  [arr : (& a (Array (-> (& k Wrapped) (in k String) i64) 1))]) : i64
  (let
    [total : i64 0]
    (for [slot : (& a (-> (& k Wrapped) String i64)) arr]
      (let
        [w (Wrapped (string.copy "aa"))]
        (+= total ((deref slot) (& w) (string.copy "zz")))))
    total))

(define (main) : i64
  (let
    [w (Wrapped (string.copy "xxx"))]
    [w2 (Wrapped (string.copy "yyyy"))]
    [arr-peek : (Array (-> (& k Wrapped) (in k String) i64) 1) (array peek)]
    [arr-eat : (Array (-> (& k Wrapped) String i64) 1) (array eat)]
    [arr-get : (Array (-> (& k Wrapped) (in k String)) 1) (array get)]
    [arr-make : (Array (-> (& k Wrapped) String) 1) (array make)]
    [arr-get-first : (Array (-> (& k Wrapped) (& m Wrapped) (in k String)) 1)
      (array get-first)]
    [arr-peek-first : (Array
      (-> (& k Wrapped) (& m Wrapped) (in k String) i64)
      1)
      (array peek-first)]
    [cb-peek : (-> (& k Wrapped) (in k String) i64)
      (lambda ([_w : (& k Wrapped)] [item : (in k String)]) : i64
        (string.string-length (& item)))]
    [r-get : (& arr-make (Array (-> (& k Wrapped) (in k String)) 1))
      (& arr-make)]
    [v1 (take-eat-ref (& arr-peek))]
    [v2 (take-eat-slice-ref (& arr-peek))]
    [v3 (take-eat-array (array peek))]
    [v4 (take-eat-box (box peek))]
    [v5
      (let
        [f (array-ref (deref r-get) 0)]
        [s (f (& w))]
        (string.string-length (& s)))]
    [v6 (take-peek-mut-same (&mut arr-peek) (& w))]
    [v7 (forward-peek-mut-shortened (&mut arr-peek) (& w))]
    [v8 (take-eat-mut-same (&mut arr-eat))]
    [v9 (take-get-mut-same (&mut arr-get) (& w))]
    [v10 (take-peek-cb-mut-same (&mut cb-peek) (& w))]
    [v11 (take-peek-slice-mut-same (&mut arr-peek) (& w))]
    [v12 (take-get-first-mut-same (&mut arr-get-first) (& w) (& w2))]
    [v13 (take-peek-first-mut-same (&mut arr-peek-first) (& w) (& w2))]
    [v14 (take-get-first-alpha-direct get-first (& w) (& w2))]
    [v15 (take-get-first-alpha-ref (& arr-get-first) (& w) (& w2))]
    [v16 (take-peek-first-alpha-direct peek-first (& w) (& w2))]
    [v17 (take-peek-first-alpha-ref (& arr-peek-first) (& w) (& w2))]
    [v18 (for-annotated-mut-same (&mut arr-peek) (& w))]
    [v19 (for-annotated-ref-covariant (& arr-peek))]
    (+
      (+ (+ (+ (+ v1 v2) (+ v3 v4)) (+ (+ v5 v6) (+ v7 v8))) (+ (+ v9 v10) v11))
      (+ (+ (+ v12 v13) (+ v14 v15)) (+ (+ v16 v17) (+ v18 v19))))))