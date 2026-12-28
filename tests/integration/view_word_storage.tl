;; #12739: a name of a view of a `Box` or `String` is the viewed storage, not a
;; copy of the word in it: `replace!` or `&mut` of the name, or of another name
;; of the same view, changes the owner, and every name reads the new value.
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector i64) as iv)

(defenum E
  (Y (Box i64))
  (N))

(defstruct H
  (b (Box i64))
  (s String)
  (e E)
  (v iv.Vec)
  (n i64))

(define (new-h) : H
  (H (box 7) (string.append "a" "b") (E.Y (box 7)) (iv.new) 0))

(define (put [p : (&mut (Box i64))] [n : i64]) : unit
  (set! (deref p) (box n)))

(define (end [_n : i64]) : unit
  unit)

;; Both names read what either writes.
(define (second-name [h : (&mut q H)]) : i64
  (let
    [p h.b]
    [r p]
    [_o (replace! r (box 9))]
    (put (&mut p) (+ (deref p) 1))
    (+ (* 10 (deref r)) (deref p))))

(define (each-trip [h : (&mut q H)]) : i64
  (let
    [p h.b]
    [sum : i64 0]
    [i : i64 0]
    (while (< i 3)
      (let
        [old (replace! p (box (+ (deref p) 1)))]
        (set! sum (+ (* 10 sum) (deref old))))
      (set! i (+ i 1)))
    sum))

(define (in-with [h : (&mut q H)]) : unit
  (let
    [p (with ([_k 1 end]) h.b)]
    [_o (replace! p (box 9))]
    unit))

(define (binder [h : (&mut q H)]) : i64
  (match h.e
    [(Y p)
      (let
        [r p]
        [_o (replace! p (box 8))]
        (deref r))]
    [(N) 0]))

;; The address of the name is the owner's.
(define (address [h : (&mut q H)]) : unit
  (let
    [p h.b]
    (unsafe
      (ptr-write! (ptr-addr-of p) (box 9)))))

(define (text [h : (&mut q H)]) : i64
  (let
    [p h.s]
    [r p]
    [old (replace! r (string.append "abc" "de"))]
    (+ (* 10 (string.string-length (& old))) (string.string-length (& p)))))

(define (box-view [h : (& q H)]) : (in q (Box i64))
  h.b)

(define (text-view [h : (& q H)]) : (in q String)
  h.s)

;; A join of a view that comes in a register and one in storage.
(define (joined [h : (& q H)] [call? : bool]) : i64
  (let
    [p
      (if call?
        (box-view h)
        h.b)]
    [t
      (if call?
        (text-view h)
        h.s)]
    (+ (* 10 (deref p)) (string.string-length (& t)))))

(define (returned [h : (&mut q H)]) : (in q (Box i64))
  (let
    [p h.b]
    (put (&mut p) 9)
    p))

;; A reference to the name is a value, not one more view: a binder of it is not
;; read through twice.
(define (referenced [h : (&mut q H)]) : i64
  (let
    [p h.b]
    [t h.s]
    [r (& p)]
    (+
      (deref (deref r))
      (match (& p)
        [x
          (+
            (* 10 (deref (deref x)))
            (match (& t)
              [y (* 100 (string.string-length y))]))]))))

;; A copy of a struct held in two registers that its arm borrows has storage of
;; its own, and the name stands for the struct, not for that storage's address.
(defstruct Pair
  (a i64)
  (b i64))

(defenum Node
  (Leaf i64)
  (Two i64 Pair))

(define (total [p : (& Pair)]) : i64
  (+ p.a p.b))

(define (borrowed-copy [node : (& Node)]) : i64
  (match node
    [(Leaf n) n]
    [(Two _ p)
      (let
        [q p]
        (+ (* 100 (total (& p))) (+ (* 10 (total (& p))) (+ q.a q.b))))]))

;; A view of a struct held in a register writes its owner too.
(define (vec [h : (&mut q H)]) : unit
  (let
    [p h.v]
    [r p]
    (iv.push-ref! (&mut r) 5)
    (iv.push-ref! (&mut p) 6)))

(defstruct One
  (b (Box i64)))

(defstruct Ones
  (o One)
  (n i64))

(define (one-field [k : (&mut q Ones)]) : unit
  (let
    [o k.o]
    [_old (replace! o (One (box 8)))]
    [p o.b]
    [_older (replace! p (box (+ (deref p) 1)))]
    unit))

;; The structs of the TLS and SSH code that views name: a struct of words with an
;; owner in it, and one that is a single array.
(defstruct Epoch
  (key (Box i64))
  (iv (__tl_dyn-array i64))
  (sequence i64))

(defstruct Seal
  (key (__tl_dyn-array i64)))

(defstruct Session
  (write Epoch)
  (seal Seal)
  (n i64))

(define (new-session) : Session
  (Session
    (Epoch (box 1) (__tl_make-array i64 2) 0)
    (Seal (__tl_make-array i64 3))
    0))

(define (session-parts [s : (&mut q Session)]) : unit
  (let
    [w s.write]
    [k s.seal]
    (+= w.sequence 2)
    (set! (array-ref w.iv 1) 4)
    (put (&mut w.key) 5)
    (set! (array-ref k.key 2) 6)))

(define (session-whole [s : (&mut q Session)]) : unit
  (let
    [w s.write]
    [k s.seal]
    [_epoch (replace! w (Epoch (box 7) (__tl_make-array i64 4) 9))]
    [_seal (replace! k (Seal (__tl_make-array i64 5)))]
    unit))

;; Every box is dropped once: the old one by its new owner, the new one by the
;; struct it is in.
(define dropped : i64
  0)

(define (shut-b [b : (Box i64)]) : unit
  (set! dropped (+ (* 10 dropped) (deref b))))

(defstruct D
  (:cleanup shut-d)
  (b (Box i64) (:cleanup shut-b))
  (n i64))

(define (replaced-each-trip [d : (&mut q D)]) : unit
  (let
    [p d.b]
    [i : i64 2]
    (while (< i 4)
      (with ([_old (replace! p (box i)) shut-b]) unit)
      (set! i (+ i 1)))))

(define (drops) : i64
  (begin
    (with ([d (D (box 1) 0) shut-d]) (replaced-each-trip (&mut d)))
    dropped))

(define (main) : i64
  (let
    [h (new-h)]
    [k (Ones (One (box 1)) 0)]
    [s (new-session)]
    (cond
      [(!= (second-name (&mut h)) 110) 1]
      [(!= (deref h.b) 10) 2]
      [(!= (each-trip (&mut h)) 1122) 3]
      [(!= (deref h.b) 13) 4]
      [(!=
          (begin
            (in-with (&mut h))
            (deref h.b))
          9)
        5]
      [(!= (binder (&mut h)) 8) 6]
      [(!=
          (match (& h.e)
            [(Y p) (deref p)]
            [(N) 0])
          8)
        7]
      [(!=
          (begin
            (put (&mut h.b) 1)
            (address (&mut h))
            (deref h.b))
          9)
        8]
      [(!= (text (&mut h)) 25) 9]
      [(!= (string.string-length (& h.s)) 5) 10]
      [(!=
          (begin
            (put (&mut h.b) 1)
            (let
              [p (returned (&mut h))]
              (deref p)))
          9)
        11]
      [(!=
          (begin
            (vec (&mut h))
            (iv.len (& h.v)))
          2)
        12]
      [(!=
          (begin
            (one-field (&mut k))
            (deref k.o.b))
          9)
        13]
      [(!=
          (begin
            (session-parts (&mut s))
            (+
              (* 1000 (deref s.write.key))
              (+
                (* 100 (array-ref s.write.iv 1))
                (+ (* 10 (array-ref s.seal.key 2)) s.write.sequence))))
          5462)
        14]
      [(!= (drops) 123) 15]
      [(!= (referenced (&mut h)) 599) 16]
      [(!= (borrowed-copy (& (Node.Two 1 (Pair 3 2)))) 555) 17]
      [(!=
          (begin
            (session-whole (&mut s))
            (+
              (* 1000 (deref s.write.key))
              (+
                (* 100 (array-length s.write.iv))
                (+ (* 10 (array-length s.seal.key)) s.write.sequence))))
          7459)
        18]
      [(!= (joined (& h) true) 95) 19]
      [(!= (joined (& h) false) 95) 20]
      [else 42])))