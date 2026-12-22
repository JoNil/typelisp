;; A `set!` of a view is refused (tests/safety/view_assign_*_reject). What stays
;; assignable: values that live in an arena, however they were made, `(& T)`
;; variables, copies of Copy fields, and the storage behind a mutable view, by
;; field, element, `replace!` or a `(&mut ...)` lent to a call.
(import stdlib.arena)
(import stdlib.io)
(import stdlib.string)

(defstruct S
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(defstruct M
  (s S)
  (p (Box i64)))

(defstruct G
  (m M)
  (s S))

(defstruct Row
  (xs (Array i64 3))
  (m M))

(define failures : i64
  0)

(define (mk [n : i64]) : S
  (S n 2 3 4))

(define (mm [n : i64]) : M
  (M (mk n) (box n)))

(define (mg [n : i64]) : G
  (G (mm n) (mk n)))

(define (sum [m : (& M)]) : i64
  (+ (* 10 m.s.a) (deref m.p)))

(define (write-a [m : (&mut M)] [n : i64]) : unit
  (set! m.s.a n))

(define (check [name : String] [got : i64] [want : i64]) : unit
  (when
    (!= got want)
    (io.println "{}: got {}, want {}" name got want)
    (set! failures (+ failures 1))))

;; Values made in a scoped arena: a string, a struct, one chosen by a branch.
(define (scoped) : i64
  (let
    [total : i64 0]
    (with-arena
      scratch
      (let
        [text (string.int->string 1)]
        [m (mm 1)]
        [k
          (if (= total 0)
            (mm 2)
            (mm 3))]
        [i : i64 0]
        (while (< i 3)
          (set! text (string.append text "x"))
          (set! m (mm (+ m.s.a 1)))
          (set! k (mm (+ k.s.a 1)))
          (set! i (+ i 1)))
        (set!
          total
          (+
            (* 1000 (string.string-length (& text)))
            (+ (sum (& m)) (sum (& k)))))))
    total))

;; Values made in an arena the caller owns, and a parameter that lives there.
(define (in-owner [a : (& (arena.Arena x))]) : i64
  (let
    [m (in-arena a (mm 1))]
    [copy : (in x M) (in-arena a (mm 5))]
    (set! m (in-arena a (mm 3)))
    (when (= m.s.a 3) (set! copy (in-arena a (mm 4))))
    (+ (sum (& m)) (sum (& copy)))))

(define (param [a : (& (arena.Arena x))] [m : (in x M)]) : i64
  (let
    [first (sum (& m))]
    (set! m (in-arena a (mm 6)))
    (+ (* 100 first) (sum (& m)))))

(define (first-of [g : (& G)]) : i64
  g.s.a)

(define (repoint [a : (& t G)] [b : (& t G)]) : i64
  (let
    [p a]
    [first : i64 (first-of p)]
    (set! p b)
    (+ (* 10 first) (first-of p))))

(define (copy-field) : i64
  (let
    [g (mg 1)]
    [r (& g)]
    [s r.s]
    (set! s (mk 7))
    (+ (* 10 g.s.a) s.a)))

(define (through-view) : i64
  (let
    [row (Row (array 1 2 3) (mm 1))]
    [total : i64 0]
    (let
      [m (&mut row).m]
      (set! m.s.a 2)
      (set! (deref m.p) 5)
      (let
        [old (replace! m.s (mk 3))]
        (set! total old.a))
      (write-a (&mut m) (+ m.s.a 1)))
    (set! (array-ref (&mut row).xs 1) 8)
    (+ (* 1000 total) (+ (* 100 (array-ref row.xs 1)) (sum (& row.m))))))

(define (owner-place) : i64
  (let
    [g (mg 1)]
    (let
      [u (&mut g).m]
      (set! u.s.a 3))
    (set! g.m (mm (+ g.m.s.a 1)))
    (sum (& g.m))))

(define (main) : i64
  (let
    [a (arena.make)]
    [g (mg 1)]
    [h (mg 2)]
    (check "scoped" (scoped) 4099)
    (check "in owner" (in-owner (& a)) 77)
    (check "param" (param (& a) (in-arena a (mm 2))) 2266)
    (check "repoint" (repoint (& g) (& h)) 12)
    (check "copy field" (copy-field) 17)
    (check "through view" (through-view) 2845)
    (check "owner place" (owner-place) 44)
    (if (= failures 0)
      42
      1)))