;; #12717: a raw read copies the value at the read (SPEC 5.20), also a move-only
;; one, so its source keeps its storage: writes of the copy, of what took the
;; copy over, or of what took the source over stay apart.
(defstruct M
  (a i64)
  (b i64)
  (c i64)
  (p (Box i64)))

(defstruct W
  (m M)
  (z i64))

(define (new-w) : W
  (W (M 1 1 1 (box 1)) 0))

(define (drop [_u : M]) : unit
  unit)

(defmacro (raw [place : Expr]) : Expr
  `(unsafe
    (ptr-read (ptr-addr-of ,place))))

(define (write-parameter [u : M]) : i64
  (begin
    (set! u.a 2)
    u.a))

;; The call ends this activation, but the storage is the caller's.
(define (tail-call [p : (MutPtr M)]) : i64
  (write-parameter
    (unsafe
      (ptr-read p))))

(define (owned-by-with) : i64
  (let
    [w (new-w)]
    (with ([u (raw w.m) drop]) (set! u.a 2) (+ (* 10 u.a) w.m.a))))

(define (taken-over-by-let) : i64
  (let
    [w (new-w)]
    [z (raw w.m)]
    [u z]
    (set! u.a 2)
    (+ (* 10 u.a) w.m.a)))

(define (taken-over-by-with) : i64
  (let
    [w (new-w)]
    [z (raw w.m)]
    (with ([u z drop]) (set! u.a 2) (+ (* 10 u.a) w.m.a))))

(define (source-taken-over) : i64
  (let
    [w (new-w)]
    [z (raw w.m)]
    [u w]
    (set! u.m.a 2)
    (+ (* 10 u.m.a) z.a)))

(define (argument) : i64
  (let
    [w (new-w)]
    [r (write-parameter (raw w.m))]
    (+ (* 10 r) w.m.a)))

(define (nested-let) : i64
  (let
    [w (new-w)]
    [z
      (let
        [k (raw w.m)]
        k)]
    [u z]
    (set! u.a 2)
    (+ (* 10 u.a) w.m.a)))

(define (tail-argument) : i64
  (let
    [w (new-w)]
    [r
      (tail-call
        (unsafe
          (ptr-addr-of w.m)))]
    (+ (* 10 r) w.m.a)))

;; The part `u` of the copy `z` is a view by its type, but `z` holds it.
(define (part-through [_lifetime : (& r W)] [p : (MutPtr W)]) : i64
  (let
    [z
      (unsafe
        (ptr-read (ptr-cast p : (MutPtr (in r W)))))]
    [u z.m]
    (unsafe
      (set! (deref p).m.a 2))
    (+
      (*
        10
        (unsafe
          (deref p).m.a))
      u.a)))

(define (part-of-copy) : i64
  (let
    [w (new-w)]
    [other (new-w)]
    (part-through
      (& other)
      (unsafe
        (ptr-addr-of w)))))

(define (main) : i64
  (cond
    [(!= (owned-by-with) 21) 1]
    [(!= (taken-over-by-let) 21) 2]
    [(!= (taken-over-by-with) 21) 3]
    [(!= (source-taken-over) 21) 4]
    [(!= (argument) 21) 5]
    [(!= (nested-let) 21) 6]
    [(!= (tail-argument) 21) 7]
    [(!= (part-of-copy) 21) 8]
    [else 42]))