;; A by-value argument keeps its value from the call, also when the inlined
;; callee writes the caller's variable through a pointer (#11715). Every case
;; returns 100 times the variable after the call plus what the callee read.
(import stdlib.iterator)

(defstruct Pair
  (x i64)
  (y i64))

(defstruct Big
  (a i64)
  (b i64)
  (c i64)
  (d i64)
  (e i64))

(defstruct Holder
  (tag i64)
  (p (MutPtr i64)))

(define shared : (MutPtr i64)
  (ptr-null : (MutPtr i64)))
(define calls : i64
  0)

(define (write-cold [p : (MutPtr i64)])
  (:cold) : unit
  (+= calls 1)
  (unsafe
    (ptr-write! p 7)))

(define (pointer-first [p : (MutPtr i64)] [v : i64]) : i64
  (unsafe
    (ptr-write! p 7))
  v)

(define (pointer-last [v : i64] [p : (MutPtr i64)]) : i64
  (unsafe
    (ptr-write! p 7))
  v)

(define (through-struct [h : Holder] [v : i64]) : i64
  (unsafe
    (ptr-write! h.p 7))
  v)

(define (through-global [v : i64]) : i64
  (unsafe
    (ptr-write! shared 7))
  v)

(define (through-closure [f : (-> i64 i64)] [v : i64]) : i64
  (f 7)
  v)

(define (through-reference [v : i64] [p : (&mut i64)]) : i64
  (set! (deref p) 7)
  v)

(define (nested [p : (MutPtr i64)] [v : i64]) : i64
  (- (+ (pointer-first p 1) v) 1))

(define (out-of-line [p : (MutPtr i64)] [v : i64]) : i64
  (write-cold p)
  v)

(define (conditional [p : (MutPtr i64)] [v : i64] [c : i64]) : i64
  (if (> c 0)
    (unsafe
      (ptr-write! p 7))
    unit)
  (if (> c 5)
    0
    v))

(define (looping [p : (MutPtr i64)] [v : i64]) : i64
  (let
    [sum : i64 0]
    [i : i64 0]
    (while (< i 3)
      (+= sum v)
      (unsafe
        (ptr-write! p 7))
      (+= i 1))
    (- sum (* 2 v))))

(define (recursive [p : (MutPtr i64)] [v : i64] [n : i64]) : i64
  (if (= n 0)
    v
    (begin
      (unsafe
        (ptr-write! p 7))
      (recursive p v (- n 1)))))

(define (index-read [p : (MutPtr i64)] [v : i64] [items : (& (Array i64 8))]) : i64
  (unsafe
    (ptr-write! p 7))
  (array-ref (deref items) v))

(define (byte [p : (MutPtr u8)] [v : u8]) : i64
  (unsafe
    (ptr-write! p (cast 7 : u8)))
  (cast v : i64))

(define (float [p : (MutPtr f64)] [v : f64]) : i64
  (unsafe
    (ptr-write! p 7.0))
  (cast v : i64))

(define (pair [p : (MutPtr Pair)] [v : Pair]) : i64
  (unsafe
    (ptr-write! p (Pair 7 1)))
  (* v.x v.y))

(define (text [p : (MutPtr String)] [v : String]) : i64
  (unsafe
    (ptr-write! p "seven.."))
  (length v))

(define (big [p : (MutPtr Big)] [v : Big]) : i64
  (unsafe
    (set! (deref p).a 7))
  (* v.a v.b))

(define (local-first [a : i64]) : i64
  (let
    [v : i64 a]
    (+
      (pointer-first
        (unsafe
          (ptr-addr-of v))
        v)
      (* 100 v))))

(define (local-last [a : i64]) : i64
  (let
    [v : i64 a]
    (+
      (pointer-last
        v
        (unsafe
          (ptr-addr-of v)))
      (* 100 v))))

(define (parameter [v : i64]) : i64
  (+
    (pointer-first
      (unsafe
        (ptr-addr-of v))
      v)
    (* 100 v)))

(define (by-struct [a : i64]) : i64
  (let
    [v : i64 a]
    (+
      (through-struct
        (Holder
          1
          (unsafe
            (ptr-addr-of v)))
        v)
      (* 100 v))))

(define (by-global [a : i64]) : i64
  (let
    [v : i64 a]
    (set!
      shared
      (unsafe
        (ptr-addr-of v)))
    (+ (through-global v) (* 100 v))))

(define (by-closure [a : i64]) : i64
  (let
    [v : i64 a]
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of v))]
    (+
      700
      (through-closure
        (lambda ([x : i64]) : i64
          (unsafe
            (ptr-write! p x))
          x)
        v))))

(define (by-reference [a : i64]) : i64
  (let
    [v : i64 a]
    (+ (through-reference v (&mut v)) (* 100 v))))

(define (by-nested [a : i64]) : i64
  (let
    [v : i64 a]
    (+
      (nested
        (unsafe
          (ptr-addr-of v))
        v)
      (* 100 v))))

(define (by-cold-call [a : i64]) : i64
  (let
    [v : i64 a]
    (+
      (out-of-line
        (unsafe
          (ptr-addr-of v))
        v)
      (* 100 v))))

(define (by-branch [a : i64]) : i64
  (let
    [v : i64 a]
    (+
      (conditional
        (unsafe
          (ptr-addr-of v))
        v
        a)
      (* 100 v))))

(define (by-loop [a : i64]) : i64
  (let
    [v : i64 a]
    (+
      (looping
        (unsafe
          (ptr-addr-of v))
        v)
      (* 100 v))))

(define (by-recursion [a : i64]) : i64
  (let
    [v : i64 a]
    (+
      (recursive
        (unsafe
          (ptr-addr-of v))
        v
        2)
      (* 100 v))))

(define (by-index [a : i64]) : i64
  (let
    [v : i64 a]
    [items : (Array i64 8) (array 0 0 0 3 0 0 0 9)]
    (+
      (index-read
        (unsafe
          (ptr-addr-of v))
        v
        (& items))
      (* 100 v))))

(define (of-byte [a : i64]) : i64
  (let
    [v : u8 (cast a : u8)]
    (+
      (byte
        (unsafe
          (ptr-addr-of v))
        v)
      (* 100 (cast v : i64)))))

(define (of-float [a : i64]) : i64
  (let
    [v : f64 (cast a : f64)]
    (+
      (float
        (unsafe
          (ptr-addr-of v))
        v)
      (* 100 (cast v : i64)))))

(define (of-pair [v : Pair]) : i64
  (+
    (pair
      (unsafe
        (ptr-addr-of v))
      v)
    (* 100 v.x)))

(define (of-text [v : String]) : i64
  (+
    700
    (text
      (unsafe
        (ptr-addr-of v))
      v)))

(define (of-big [v : Big]) : i64
  (+
    (big
      (unsafe
        (ptr-addr-of v))
      v)
    (* 100 v.a)))

;; The second pass of each loop passes a variable whose address the first pass
;; took, so the argument names the variable's own storage.
(define (late-scalar [a : i64]) : i64
  (let
    [v : i64 a]
    [other : i64 0]
    [p : (MutPtr i64)
      (unsafe
        (ptr-addr-of other))]
    [sum : i64 0]
    [i : i64 0]
    (while (< i 2)
      (+= sum (pointer-first p v))
      (set!
        p
        (unsafe
          (ptr-addr-of v)))
      (+= i 1))
    (+ (- sum a) (* 100 v))))

(define (late-pair [a : i64]) : i64
  (let
    [v : Pair (Pair a 1)]
    [other : Pair (Pair 0 0)]
    [p : (MutPtr Pair)
      (unsafe
        (ptr-addr-of other))]
    [sum : i64 0]
    [i : i64 0]
    (while (< i 2)
      (+= sum (pair p v))
      (set!
        p
        (unsafe
          (ptr-addr-of v)))
      (+= i 1))
    (+ (- sum a) (* 100 v.x))))

(define (main) : i64
  (let
    [results : (Array i64 20)
      (array
        (local-first 3)
        (local-last 3)
        (parameter 3)
        (by-struct 3)
        (by-global 3)
        (by-closure 3)
        (by-reference 3)
        (by-nested 3)
        (by-cold-call 3)
        (by-branch 3)
        (by-loop 3)
        (by-recursion 3)
        (by-index 3)
        (of-byte 3)
        (of-float 3)
        (of-pair (Pair 3 1))
        (of-text "abc")
        (of-big (Big 3 1 0 0 0))
        (late-scalar 3)
        (late-pair 3))]
    (for [i (iterator.range 0 (array-length results))]
      (when (!= (array-ref results i) 703) (return (+ i 1))))
    42))