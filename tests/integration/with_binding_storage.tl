;; #12541: a `with` binding owns its value as a `let` binding does. Writing the
;; name never changes the source, writing the source never changes the name, and
;; the cleanup sees the name's final value exactly once.
(import stdlib.io)

(defstruct S
  (a i64)
  (arr (Array i64 3))
  (z i64))

(defstruct H
  (n i64)
  (s S))

(defenum E
  (EA S)
  (EB))

(defenum Q
  (Ok i64)
  (Err i64))

(defstruct S1
  (a i64))

(defstruct S2
  (a i64)
  (b i64))

(defstruct S3
  (a i64)
  (b i64)
  (c i64))

;; Move-only.
(defstruct M
  (s S3)
  (b (Box i64)))

(defstruct MH
  (m M)
  (n i64))

(define cleaned : i64
  0)
(define runs : i64
  0)
(define failures : i64
  0)
(define one : i64
  1)
(define global-s : S
  (S 1 (array 2 3 4) 5))

(define (sum [s : (& S)]) : i64
  (+ s.a s.z (array-ref s.arr 0) (array-ref s.arr 1) (array-ref s.arr 2)))

;; Records the owner, then writes its own parameter: no caller may see that.
(define (note [value : i64]) : unit
  (set! cleaned (+ (* cleaned 100) value))
  (set! runs (+ runs 1)))

(define (drop-s [s : S]) : unit
  (note (sum (& s)))
  (set! s.a 900)
  (set! (array-ref s.arr 2) s.a))

(define (drop-h [h : H]) : unit
  (drop-s h.s))

(define (drop-1 [s : S1]) : unit
  (note s.a)
  (set! s.a 9))

(define (drop-2 [s : S2]) : unit
  (note s.a)
  (set! s.a 9))

(define (drop-3 [s : S3]) : unit
  (note s.a)
  (set! s.a 9))

(define (drop-a1 [s : (Array i64 1)]) : unit
  (note (array-ref s (- one 1)))
  (set! (array-ref s (- one 1)) 9))

(define (drop-a2 [s : (Array i64 2)]) : unit
  (note (array-ref s 0))
  (set! (array-ref s 0) 9))

(define (drop-a3 [s : (Array i64 3)]) : unit
  (note (array-ref s 0))
  (set! (array-ref s 0) 9))

(define (drop-t2 [s : (Tuple i64 i64)]) : unit
  (note (tuple-ref s 0)))

(define (drop-m [m : M]) : unit
  (note (+ m.s.a (deref m.b))))

(define (make-s [a : i64]) : S
  (S a (array 2 3 4) 5))

(define (make-m [a : i64]) : M
  (M (S3 a 0 0) (box a)))

(define (write-both [s : (&mut S)]) : unit
  (set! s.a 11)
  (set! (array-ref s.arr 1) 13))

(define (fail-if [n : i64]) : Q
  (if (= n 0)
    (Q.Ok n)
    (Q.Err n)))

(define (code [q : Q]) : i64
  (match q
    [(Ok v) v]
    [(Err e) (+ 1000 e)]))

(defmacro (through-binding [value : Expr]) : Expr
  `(let
    [bound ,value]
    bound))

;; The result and the cleanup log since the last check.
(define (check
  ;; Read by the format template. lint-allow: unused-variable
  [name : String]
  [got : i64]
  [want : i64]
  [want-log : i64]
  [want-runs : i64]) : unit
  (let
    [log : i64 cleaned]
    [count : i64 runs]
    (unless
      (and (= got want) (= log want-log) (= count want-runs))
      (io.println "{name}: {got} log {log} runs {count}")
      (set! failures (+ failures 1)))
    (set! cleaned 0)
    (set! runs 0)))

;; --- sources: each writes the name and returns name * 100 + source ---
(define (from-param [s : S]) : i64
  (+ (* 100 (with ([o s drop-s]) (set! o.a 11) (sum (& o)))) (sum (& s))))

(define (from-reference [s : (&mut S)]) : i64
  (+
    (*
      100
      (with ([o (deref s) drop-s]) (set! (array-ref o.arr one) 13) (sum (& o))))
    (sum (& (deref s)))))

(define (from-field) : i64
  (let
    [h (H 9 (make-s 1))]
    [r : i64 (with ([o h.s drop-s]) (write-both (&mut o)) (sum (& o)))]
    (+ (* 100 r) (sum (& h.s)))))

(define (from-element) : i64
  (let
    [v : (Array S 2) (array (make-s 1) (make-s 1))]
    [r : i64
      (with
        ([o (array-ref v one) drop-s])
        (let
          [m (&mut o)]
          (replace! m.arr (array 7 7 7)))
        (sum (& o)))]
    (+ (* 100 r) (sum (& (array-ref v 1))))))

(define (from-global) : i64
  (let
    [r : i64 (with ([o global-s drop-s]) (set! o (make-s 11)) (sum (& o)))]
    (+ (* 100 r) (sum (& global-s)))))

(define (from-box) : i64
  (let
    [b (box (make-s 1))]
    [r : i64 (with ([o (deref b) drop-s]) (set! o.a 11) (sum (& o)))]
    (+ (* 100 r) (sum (& (deref b))))))

(define (from-literal) : i64
  (with ([o (S 1 (array 2 3 4) 5) drop-s]) (set! o.a 11) (sum (& o))))

(define (from-if) : i64
  (let
    [s (make-s 1)]
    [r : i64
      (with
        ([o
            (if (= one 1)
              s
              (make-s 3))
            drop-s])
        (set! o.a 11)
        (sum (& o)))]
    (+ (* 100 r) (sum (& s)))))

(define (from-begin) : i64
  (let
    [s (make-s 1)]
    [r : i64
      (with
        ([o
            (begin
              (set! one 1)
              s)
            drop-s])
        (set! o.a 11)
        (sum (& o)))]
    (+ (* 100 r) (sum (& s)))))

(define (from-match) : i64
  (let
    [e (E.EA (make-s 1))]
    [r : i64
      (with
        ([o
            (match e
              [(EA s) s]
              [(EB) (make-s 3)])
            drop-s])
        (set! o.a 11)
        (sum (& o)))]
    (+
      (* 100 r)
      (match e
        [(EA s) (sum (& s))]
        [(EB) 0]))))

(define (from-borrow) : i64
  (let
    [s (make-s 1)]
    [r : i64 (with ([o (deref (& s)) drop-s]) (set! o.a 11) (sum (& o)))]
    (+ (* 100 r) (sum (& s)))))

(define (from-macro) : i64
  (let
    [s (make-s 1)]
    [r : i64 (with ([o (through-binding s) drop-s]) (set! o.a 11) (sum (& o)))]
    (+ (* 100 r) (sum (& s)))))

;; A capture is a source too, and each call starts from it again.
(define (from-capture) : i64
  (let
    [s (make-s 1)]
    [f
      (lambda () : i64
        (with
          ([o s drop-s])
          (set! o.a (+ o.a 10))
          (+ (* 100 (sum (& o))) (sum (& s)))))]
    [g f]
    (- (+ (f) (g) (f)) (* 2 (f)))))

;; --- the source is written while the name is read ---
(define (source-written) : i64
  (let
    [h (H 9 (make-s 1))]
    [r : i64 (with ([o h.s drop-s]) (set! h.s.a 11) (sum (& o)))]
    (+ (* 100 r) (sum (& h.s)))))

;; --- exits ---
(define (early-return [s : (&mut S)] [n : i64]) : i64
  (with
    ([o (deref s) drop-s])
    (set! o.a 11)
    (when (= n 1) (return (+ (* 100 (sum (& o))) s.a)))
    (set! o.a 21)
    (+ (* 100 (sum (& o))) s.a)))

(define (propagates [s : (&mut S)] [n : i64]) : Q
  (with
    ([o (deref s) drop-s])
    (set! o.a 11)
    (let
      [v (try (fail-if n))]
      (set! o.a (+ v 21))
      (Q.Ok (+ (* 100 (sum (& o))) s.a)))))

(define (loop-exits [s : (&mut S)]) : i64
  (let
    [i : i64 0]
    (while (< i 5)
      (with
        ([o (deref s) drop-s])
        (set! o.a (+ o.a i))
        (when (= i 1) (break))
        (set! i (+ i 1))
        (continue)))
    (+ (* 100 i) s.a)))

;; --- several bindings, each reading an earlier one ---
(define (chained [s : (&mut S)]) : i64
  (with
    ([a (H 0 (deref s)) drop-h] [b a.s drop-s])
    (set! a.s.a 11)
    (set! b.a 21)
    (+ (* 10000 s.a) (* 100 a.s.a) b.a)))

(define (later-fails [s : (&mut S)] [n : i64]) : Q
  (with
    ([a (deref s) drop-s] [b (S3 (try (fail-if n)) a.a 0) drop-3])
    (set! a.a 11)
    (Q.Ok (+ (* 100 a.a) b.b))))

(define (nested [s : (&mut S)]) : i64
  (with
    ([o (H 0 (deref s)) drop-h])
    (set! o.s.a 11)
    (let
      [r : i64
        (with
          ([i o.s drop-s])
          (set! i.a 21)
          (set! o.s.a 31)
          (+ (* 100 i.a) o.s.a))]
      (+ (* 10000 s.a) r))))

;; --- move-only owners: the binding takes the value over ---
(define (moved) : i64
  (let
    [m (make-m 1)]
    (with ([o m drop-m]) (set! o.s.a 5) o.s.a)))

;; The moved-from place gets a new value, which the live owner never sees.
(define (moved-field-refilled) : i64
  (let
    [w (MH (make-m 1) 9)]
    [r : i64
      (with ([o w.m drop-m]) (set! w.m (make-m 7)) (+ (* 10 o.s.a) (deref o.b)))]
    (+ (* 100 r) w.m.s.a (deref w.m.b))))

(define (moved-field-refilled-inside) : i64
  (let
    [w (MH (make-m 1) 9)]
    [r : i64
      (with
        ([o w.m drop-m])
        (with ([_inner (S1 3) drop-1]) (set! w.m (make-m 7)))
        (+ (* 10 o.s.a) (deref o.b)))]
    (+ (* 100 r) w.m.s.a (deref w.m.b))))

(define (moved-in-loop) : i64
  (let
    [m (make-m 1)]
    [n : i64 0]
    [seen : i64 0]
    (while (< n 2)
      (with
        ([o m drop-m])
        (set! m (make-m (+ n 4)))
        (set! seen (+ (* seen 10) o.s.a)))
      (set! n (+ n 1)))
    (+ (* 100 seen) m.s.a)))

;; --- sizes ---
(define (sizes) : i64
  (let
    [s1 (S1 1)]
    [s2 (S2 1 2)]
    [s3 (S3 1 2 3)]
    [a1 : (Array i64 1) (array 1)]
    [a2 : (Array i64 2) (array 1 2)]
    [a3 : (Array i64 3) (array 1 2 3)]
    [t2 : (Tuple i64 i64) (tuple 1 2)]
    (with ([o s1 drop-1]) (set! o.a 5))
    (with ([o s2 drop-2]) (set! o.a 5))
    (with ([o s3 drop-3]) (set! o.a 5))
    (with ([o a1 drop-a1]) (set! (array-ref o 0) 5))
    (with ([o a2 drop-a2]) (set! (array-ref o 0) 5))
    (with ([o a3 drop-a3]) (set! (array-ref o 0) 5))
    (with ([o t2 drop-t2]) (set! o (tuple 5 6)))
    (+
      s1.a
      s2.a
      s3.a
      (array-ref a1 0)
      (array-ref a2 0)
      (array-ref a3 0)
      (tuple-ref t2 0))))

(define (main) : i64
  (let
    [s (make-s 1)]
    (check "parameter" (from-param s) 2515 25 1)
    (check "reference" (from-reference (&mut s)) 2515 25 1)
    (check "field" (from-field) 3515 35 1)
    (check "element" (from-element) 2715 27 1)
    (check "global" (from-global) 2515 25 1)
    (check "box" (from-box) 2515 25 1)
    (check "literal" (from-literal) 25 25 1)
    (check "if" (from-if) 2515 25 1)
    (check "begin" (from-begin) 2515 25 1)
    (check "match" (from-match) 2515 25 1)
    (check "borrow" (from-borrow) 2515 25 1)
    (check "macro" (from-macro) 2515 25 1)
    (check "capture" (from-capture) 2515 25252525 4)
    (check "source written" (source-written) 1525 15 1)
    (check "return" (early-return (&mut s) 1) 2501 25 1)
    (check "fall through" (early-return (&mut s) 0) 3501 35 1)
    (check "try fails" (code (propagates (&mut s) 3)) 1003 25 1)
    (check "try passes" (code (propagates (&mut s) 0)) 3501 35 1)
    (check "break" (loop-exits (&mut s)) 101 1516 2)
    (check "chained" (chained (&mut s)) 11121 3525 2)
    (check "later fails" (code (later-fails (&mut s) 3)) 1003 15 1)
    (check "later passes" (code (later-fails (&mut s) 0)) 1101 25 2)
    (check "nested" (nested (&mut s)) 12131 3545 2)
    (check "moved" (moved) 5 6 1)
    (check "field refilled" (moved-field-refilled) 1114 2 1)
    (check "refilled inside" (moved-field-refilled-inside) 1114 302 2)
    (check "loop refilled" (moved-in-loop) 1405 208 2)
    (check "sizes" (sizes) 7 5050505050505 7)
    (check "source" (sum (& s)) 15 0 0)
    (if (= failures 0)
      42
      1)))