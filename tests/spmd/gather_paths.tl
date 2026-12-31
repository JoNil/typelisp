;; An array of indexes is read by one path and stored to by another in the same turn of
;; the loop. The gather uses the index from before the store, or reads it again.
(import stdlib.io)
(import stdlib.iterator)

(defstruct Inner
  (pad i64)
  (a (__tl_dyn-array i64)))

(defstruct Outer
  (pad i64)
  (y Inner))

(defstruct Inner32
  (pad i64)
  (a (__tl_dyn-array i32)))

(defstruct Outer32
  (pad i64)
  (y Inner32))

;; The index before the store.
(define (before
  [t : (&mut t Outer)]
  [table : (& table (Slice i64))]
  [o : (&mut o (Slice i64))])
  (:cold) : unit
  (foreach
    ([i : i64 0 41])
    (let
      [j : i64 (array-ref t.y.a i)]
      (begin
        (set! (array-ref (deref t).y.a i) (- 40 j))
        (set! (array-ref o i) (array-ref table j))))))

;; The index after the store, and before it for the sum.
(define (after
  [t : (&mut t Outer)]
  [table : (& table (Slice i64))]
  [o : (&mut o (Slice i64))])
  (:cold) : unit
  (foreach
    ([i : i64 0 41])
    (let
      [j : i64 (array-ref t.y.a i)]
      (begin
        (set! (array-ref (deref t).y.a i) (- 40 j))
        (set! (array-ref o i) (+ j (array-ref table (array-ref t.y.a i))))))))

(define (before32
  [t : (&mut t Outer32)]
  [table : (& table (Slice i64))]
  [o : (&mut o (Slice i64))])
  (:cold) : unit
  (foreach
    ([i : i64 0 41])
    (let
      [j : i32 (array-ref t.y.a i)]
      (begin
        (set! (array-ref (deref t).y.a i) (- (cast 40 : i32) j))
        (set! (array-ref o i) (array-ref table (cast j : i64)))))))

(define (after32
  [t : (&mut t Outer32)]
  [table : (& table (Slice i64))]
  [o : (&mut o (Slice i64))])
  (:cold) : unit
  (foreach
    ([i : i64 0 41])
    (let
      [j : i32 (array-ref t.y.a i)]
      (begin
        (set! (array-ref (deref t).y.a i) (- (cast 40 : i32) j))
        (set!
          (array-ref o i)
          (+ (cast j : i64) (array-ref table (cast (array-ref t.y.a i) : i64))))))))

(define (hash [a : (& a (Slice i64))]) : i64
  (let
    [h : i64 0]
    (for [i (iterator.range 0 (array-length a))]
      (set! h (bit-and (+ (* h 31) (array-ref a i)) 4294967295)))
    h))

(define (main) : i64
  (let
    [table : (Array i64 41) (make-array i64 41)]
    [o : (Array i64 41) (make-array i64 41)]
    [wide : (__tl_dyn-array i64) (__tl_make-array i64 41)]
    [narrow : (__tl_dyn-array i32) (__tl_make-array i32 41)]
    (for [i (iterator.range 0 41)]
      (set! (array-ref table i) (* i 100))
      (set! (array-ref wide i) (% (* i 7) 41))
      (set! (array-ref narrow i) (cast (% (* i 7) 41) : i32)))
    (let
      [t : Outer (Outer 0 (Inner 0 wide))]
      [t32 : Outer32 (Outer32 0 (Inner32 0 narrow))]
      (before (&mut t) (& table) (&mut o))
      (io.println "before {}" (hash (& o)))
      (after (&mut t) (& table) (&mut o))
      (io.println "after {}" (hash (& o)))
      (before32 (&mut t32) (& table) (&mut o))
      (io.println "before32 {}" (hash (& o)))
      (after32 (&mut t32) (& table) (&mut o))
      (io.println "after32 {}" (hash (& o))))
    0))