;; `(__tl_array-data g.inner.items)` reads the reference `g.inner` first.
(import parts)

(defstruct Inner
  (x i64)
  (items (__tl_dyn-array i64)))

(define base : Inner
  (Inner 2 (__tl_make-array i64 3)))

(defstruct State
  (a i64)
  (inner (& program Inner)))

(define g : State
  (State
    1
    (unsafe
      (let
        [p : (MutPtr Inner) (ptr-addr-of base)]
        (ptr-read (ptr-cast (ptr-addr-of p) : (Ptr (& program Inner))))))))

(define (use [r : (&mut State)]) : i64
  (let
    [n : i64 (callee)]
    (+ n r.a)))

(define (main) : i64
  (use (&mut g)))

(parts.far-apart)

(define (callee) : i64
  (unsafe
    (ptr-read (__tl_array-data g.inner.items))))