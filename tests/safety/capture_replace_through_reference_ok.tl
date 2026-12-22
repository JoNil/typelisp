;; #12542: `replace!` through a captured `&mut` writes the referent, not the
;; capture. A name that shadows a capture, and a global, are no capture either.
(defstruct Wide
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(define total : i64
  0)

(define (swap-whole [m : (&mut Wide)]) : i64
  (let
    [f
      (lambda () : i64
        (let
          [old (replace! (deref m) (Wide 6 6 6 6))]
          old.a))]
    (+ (f) (f))))

(define (swap-parts [m : (&mut Wide)] [xs : (&mut (Slice i64))]) : i64
  (let
    [f
      (lambda ([n : i64]) : i64
        (+ (replace! (deref m).b n) (replace! (array-ref xs 0) n)))]
    (+ (f 1) (f 2))))

(define (swap-owner [m : (&mut (__tl_dyn-array i64))]) : i64
  (let
    [f
      (lambda ([n : i64]) : i64
        (array-length (replace! (deref m) (__tl_make-array i64 n))))]
    (+ (f 3) (f 4))))

(define (swap-nested [m : (&mut i64)]) : i64
  ((lambda () : i64
      (let
        [f
          (lambda ([n : i64]) : i64
            (replace! (deref m) n))]
        (+ (f 5) (f 0))))))

(define (shadowed [s : i64]) : i64
  (let
    [f
      (lambda ([s : i64]) : i64
        (replace! s 2)
        (let
          [s : i64 s]
          (set! s (+ s 1))
          (set! total s)
          s))]
    (+ s (f 9))))

(define (main) : i64
  (let
    [w (Wide 1 1 1 1)]
    [xs : (Array i64 1) (array 1)]
    [items : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [n : i64 2]
    [whole : i64 (swap-whole (&mut w))]
    [parts : i64 (swap-parts (&mut w) (&mut xs))]
    [owner : i64 (swap-owner (&mut items))]
    [nested : i64 (swap-nested (&mut n))]
    [shadow : i64 (shadowed 1)]
    (if (and
      (= whole 7)
      (= parts 9)
      (= owner 4)
      (= nested 7)
      (= shadow 4)
      (= w.a 6)
      (= w.b 2)
      (= (array-ref xs 0) 2)
      (= (array-length items) 4)
      (= n 0)
      (= total 3))
      42
      1)))