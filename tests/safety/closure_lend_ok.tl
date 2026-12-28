;; A closure that lends out what a captured `&mut` refers to is called once
;; (#12952): each form of `closure_lend_*_reject` with a single call, calls on
;; separate paths, and closures that keep every borrow inside the call.
(import stdlib.arena)

(defstruct Z
  (:lifetimes p)
  (r (& p i64))
  (k i64))

(defstruct M
  (:lifetimes p)
  (r (&mut p i64))
  (k i64))

(defenum E
  (A)
  (B)
  (C))

(define (put [z : (&mut q (M p))] [v : (&mut p i64)]) : unit
  (set! z.r v))

(define (returned [h : (&mut p i64)]) : i64
  (let
    [w
      (lambda () : (&mut p i64)
        (&mut (deref h)))]
    [a (w)]
    (set! (deref a) (+ (deref a) 1))
    (deref a)))

(define (result-struct [h : (&mut p i64)]) : i64
  (let
    [w
      (lambda () : (Z p)
        (Z (& (deref h)) 1))]
    [a (w)]
    (deref a.r)))

(define (stored [h : (&mut p i64)] [z : (&mut q (Z p))]) : unit
  (let
    [w
      (lambda () : unit
        (set! z.r (& (deref h))))]
    (w)))

(define (helper [h : (&mut p i64)] [z : (&mut q (M p))]) : unit
  (let
    [w
      (lambda () : unit
        (put z (&mut (deref h))))]
    (w)))

(define (whole [h : (&mut p i64)] [z : (&mut q (Z p))]) : unit
  (let
    [t (box (tuple h 1))]
    [w
      (lambda () : unit
        (set! (deref z) (Z (& (deref (tuple-ref (deref t) 0))) 1)))]
    (w)))

(define (nested [h : (&mut p i64)] [z : (&mut q (Z p))]) : unit
  (let
    [w
      (lambda () : unit
        (let
          [g (&mut (deref h))]
          [y (&mut (deref z))]
          [i
            (lambda () : unit
              (set! y.r (& (deref g))))]
          (i)))]
    (w)))

(define (arms [h : (&mut p i64)] [z : (&mut q (Z p))] [e : E]) : unit
  (let
    [w
      (lambda () : unit
        (set! z.r (& (deref h))))]
    (match e
      [(A) (w)]
      [(B)
        (if (> 2 1)
          (w)
          (w))]
      [(C) unit])))

(define (early [h : (&mut p i64)] [z : (&mut q (Z p))] [k : i64]) : unit
  (let
    [w
      (lambda () : unit
        (set! z.r (& (deref h))))]
    (when (> k 0) (return (w)))
    (w)))

(define (handle [c : (in p (Box i64))] [_o : (& (arena.Arena p))]) : (in
    p
    (&mut p i64))
  (&mut (deref c)))

(define (view [c : (in p (Box i64))] [_o : (& (arena.Arena p))]) : (& p i64)
  (& (deref c)))

(define (cells
  [_o : (& (arena.Arena p))]
  [h : (in p (&mut p i64))]
  [z : (&mut q (Z p))]) : unit
  (let
    [w
      (lambda () : unit
        (set! z.r (& (deref h))))]
    (w)))

(define (use-handle [o : (& (arena.Arena p))]) : i64
  (let
    [c (in-arena o (box (cast 7 : i64)))]
    [d (in-arena o (box (cast 1 : i64)))]
    [z (Z (view d o) 1)]
    (cells o (handle c o) (&mut z))
    (deref z.r)))

;; Called again: only writes, a parameter's borrow stored, the reference passed.
(define (writes [h : (&mut p i64)]) : i64
  (let
    [w
      (lambda () : i64
        (let
          [q (& (deref h))]
          [n (deref q)]
          (set! (deref h) (+ n 1))
          (deref h)))]
    (+ (w) (w))))

(define (stores-parameter [a : (& p i64)] [b : (& p i64)] [z : (&mut q (Z p))]) : unit
  (let
    [w
      (lambda ([v : (& p i64)]) : unit
        (begin
          (set! z.r v)
          (+= z.k 1)))]
    (begin
      (w a)
      (w b))))

(define (passes [h : (&mut p i64)]) : i64
  (let
    [w
      (lambda ([g : (&mut e i64)]) : (&mut e i64)
        (&mut (deref g)))]
    (let
      [a (w (&mut (deref h)))]
      (set! (deref a) 3))
    (let
      [b (w (&mut (deref h)))]
      (set! (deref b) (+ (deref b) 4)))
    (deref h)))

(define (with-z [c : (&mut p i64)] [d : (& p i64)] [form : i64]) : i64
  (let
    [z (Z d 1)]
    (cond
      [(= form 0) (stored c (&mut z))]
      [(= form 1) (whole c (&mut z))]
      [(= form 2) (nested c (&mut z))]
      [(= form 3) (arms c (&mut z) E.B)]
      [(= form 4) (early c (&mut z) 0)]
      [else (stores-parameter d (& (deref c)) (&mut z))])
    (deref z.r)))

(define (with-m [c : (&mut p i64)] [d : (&mut p i64)]) : i64
  (let
    [z (M d 1)]
    (helper c (&mut z))
    (deref z.r)))

(define (main) : i64
  (let
    [ok : i64 0]
    [form : i64 0]
    [a (arena.make)]
    ;; The closure is created anew, and called once, in every round.
    (while (< form 6)
      (let
        [c : i64 7]
        [d : i64 1]
        (when (= (with-z (&mut c) (& d) form) 7) (+= ok 1))
        (+= form 1)))
    (let
      [c : i64 6]
      (when (and (= (returned (&mut c)) 7) (= (returned (&mut c)) 8)) (+= ok 1)))
    (let
      [c : i64 7]
      (when (= (result-struct (&mut c)) 7) (+= ok 1)))
    (let
      [c : i64 7]
      [d : i64 1]
      (when (= (with-m (&mut c) (&mut d)) 7) (+= ok 1)))
    (let
      [c : i64 1]
      (when (= (writes (&mut c)) 5) (+= ok 1)))
    (let
      [c : i64 1]
      (when (= (passes (&mut c)) 7) (+= ok 1)))
    (when (= (use-handle (& a)) 7) (+= ok 1))
    (if (= ok 12)
      42
      ok)))