;; #12541: a binding whose initializer itself assigns the variable it then reads
;; still owns its value. The assignment gives the variable a new home; neither
;; `let`, `with` nor another assignment may take that home over, also when the
;; assignment is on a path not taken.
(import stdlib.io)
(import stdlib.iterator)

(defstruct S
  (a i64)
  (b i64)
  (c i64)
  (d i64))

(defstruct H
  (n i64)
  (s S)
  (z i64))

;; Move-only.
(defstruct M
  (a i64)
  (b i64)
  (c i64)
  (p (Box i64)))

(defstruct A
  (xs (Array S 2))
  (n i64))

(defstruct G
  (m M)
  (s S))

(define cleaned : i64
  0)
(define failures : i64
  0)

(define (make [n : i64]) : S
  (S n 2 3 4))

(define (make-h [n : i64]) : H
  (H 1 (make n) 2))

(define (make-m [n : i64]) : M
  (M n 2 3 (box n)))

(define (make-a [n : i64]) : A
  (A (array (make n) (make 6)) 0))

(define (make-g [n : i64]) : G
  (G (make-m n) (make n)))

(define (note [value : i64]) : unit
  (set! cleaned (+ (* cleaned 10) value)))

(define (drop-s [s : S]) : unit
  (note s.a))

(define (drop-m [m : M]) : unit
  (note (deref m.p)))

(define (drop-g [g : G]) : unit
  (note g.s.a))

(define (check
  ;; Read by the format template. lint-allow: unused-variable
  [name : String]
  [got : i64]
  [want : i64]
  [want-log : i64]) : unit
  (let
    [log cleaned]
    (when
      (or (!= got want) (!= log want-log))
      (io.println "{name}: {got} log {log}")
      (set! failures (+ failures 1)))
    (set! cleaned 0)))

;; --- let: each returns binding * 10 + source ---
(define (let-begin) : i64
  (let
    [s (make 1)]
    [o
      (begin
        (set! s (make 5))
        s)]
    (set! o.a 9)
    (+ (* 10 o.a) s.a)))

(define (let-parameter [s : S]) : i64
  (let
    [o
      (begin
        (set! s (make 5))
        s)]
    (set! s.a 9)
    (+ (* 10 o.a) s.a)))

(define (let-if [c : bool]) : i64
  (let
    [s (make 1)]
    [o
      (if c
        (begin
          (set! s (make 5))
          s)
        (make 8))]
    (set! o.a 9)
    (+ (* 10 o.a) s.a)))

;; The assignment is in one arm, the read after both.
(define (let-when [c : bool]) : i64
  (let
    [s (make 1)]
    [o
      (begin
        (when c (set! s (make 5)))
        s)]
    (set! o.a 9)
    (+ (* 10 o.a) s.a)))

(define (let-match [k : i64]) : i64
  (let
    [s (make 1)]
    [o
      (begin
        (match k
          [1 (set! s (make 5))]
          [_ unit])
        s)]
    (set! o.a 9)
    (+ (* 10 o.a) s.a)))

(define (let-block) : i64
  (let
    [s (make 1)]
    [o
      (let
        [k : i64 3]
        (set! s (make (+ k 2)))
        s)]
    (set! o.a 9)
    (+ (* 10 o.a) s.a)))

;; Read through an inner name.
(define (let-inner-name) : i64
  (let
    [h (make-h 1)]
    [o
      (let
        [t
          (begin
            (set! h (make-h 5))
            h)]
        t.s)]
    (set! o.a 9)
    (+ (* 10 o.a) h.s.a)))

(define (let-replace) : i64
  (let
    [s (make 1)]
    [o
      (begin
        (replace! s (make 5))
        s)]
    (set! o.a 9)
    (+ (* 10 o.a) s.a)))

(define (let-loop) : i64
  (let
    [s (make 1)]
    [i : i64 0]
    [o
      (begin
        (while (< i 3)
          (set! i (+ i 1))
          (set! s (make (+ i 2))))
        s)]
    (set! o.a 9)
    (+ (* 10 o.a) s.a)))

(define (let-field) : i64
  (let
    [h (make-h 1)]
    [o
      (begin
        (set! h.s (make 5))
        h.s)]
    (set! o.a 9)
    (+ (* 10 o.a) h.s.a)))

(define (let-field-of-reassigned) : i64
  (let
    [h (make-h 1)]
    [o
      (begin
        (set! h (make-h 5))
        h.s)]
    (set! o.a 9)
    (+ (* 10 o.a) h.s.a)))

(define (let-array) : i64
  (let
    [s : (Array i64 5) (array 1 2 3 4 5)]
    [first : i64 (array-ref s 0)]
    [o
      (begin
        (set! s (array 5 4 3 2 1))
        s)]
    (set! (array-ref o 0) (+ first 8))
    (+ (* 10 (array-ref o 0)) (array-ref s 0))))

(define (let-moved) : i64
  (let
    [m (make-m 1)]
    [w (make-m 7)]
    [o
      (begin
        (set! m (make-m 5))
        m)]
    (set! m w)
    (+ (* 10 (deref o.p)) (deref m.p))))

;; The source keeps its home after the binding's scope, too.
(define (let-ended) : i64
  (let
    [s (make 1)]
    [seen : i64 0]
    (let
      [o
        (begin
          (set! s (make 5))
          s)]
      (set! seen o.a))
    (let
      [p s]
      (set! s.a 9)
      (let
        [r (& p)]
        (+ (* 10 r.a) seen)))))

;; --- assignment ---
(define (assigned) : i64
  (let
    [s (make 1)]
    [o (make 2)]
    (set!
      o
      (begin
        (set! s (make 5))
        s))
    (set! o.a 9)
    (+ (* 10 o.a) s.a)))

(define (assigned-moved) : i64
  (let
    [m (make-m 1)]
    [o (make-m 2)]
    [w (make-m 7)]
    (set!
      o
      (begin
        (set! m (make-m 5))
        m))
    (set! m w)
    (+ (* 10 (deref o.p)) (deref m.p))))

;; --- with: the cleanup logs the binding ---
(define (with-begin) : i64
  (let
    [s (make 1)]
    (with
      ([o
          (begin
            (set! s (make 5))
            s)
          drop-s])
      (let
        [r (& s)]
        (set! o.a 9)
        r.a))))

(define (with-if [c : bool]) : i64
  (let
    [s (make 1)]
    (with
      ([o
          (if c
            (begin
              (set! s (make 5))
              s)
            (make 8))
          drop-s])
      (set! o.a 9)
      s.a)))

(define (with-when [c : bool]) : i64
  (let
    [s (make 1)]
    (with
      ([o
          (begin
            (when c (set! s (make 5)))
            s)
          drop-s])
      (set! o.a 9)
      s.a)))

(define (with-match [k : i64]) : i64
  (let
    [s (make 1)]
    (with
      ([o
          (match k
            [1
              (begin
                (set! s (make 5))
                s)]
            [_ (make 8)])
          drop-s])
      (set! o.a 9)
      s.a)))

(define (with-inner-name) : i64
  (let
    [h (make-h 1)]
    (with
      ([o
          (let
            [t
              (begin
                (set! h (make-h 5))
                h)]
            t.s)
          drop-s])
      (set! o.a 9)
      h.s.a)))

(define (with-with) : i64
  (let
    [s (make 1)]
    (with
      ([o (with ([_k (make 3) drop-s]) (set! s (make 5)) s) drop-s])
      (set! o.a 9)
      s.a)))

(define (with-replace) : i64
  (let
    [s (make 1)]
    (with
      ([o
          (begin
            (replace! s (make 5))
            s)
          drop-s])
      (set! o.a 9)
      s.a)))

(define (with-field) : i64
  (let
    [h (make-h 1)]
    (with
      ([o
          (begin
            (set! h.s (make 5))
            h.s)
          drop-s])
      (set! o.a 9)
      h.s.a)))

(define (with-loop) : i64
  (let
    [s (make 1)]
    [i : i64 0]
    [seen : i64 0]
    (while (< i 3)
      (set! i (+ i 1))
      (with
        ([o
            (begin
              (set! s (make (+ i 2)))
              s)
            drop-s])
        (set! o.a (+ i 6))
        (set! seen (+ (* 10 seen) s.a))))
    seen))

;; The cleanup must get the owner the initializer moved, not its successor.
(define (with-moved) : i64
  (let
    [m (make-m 1)]
    [w (make-m 7)]
    (with
      ([o
          (begin
            (set! m (make-m 5))
            m)
          drop-m])
      (set! m w))
    (deref m.p)))

(define (with-moved-if [c : bool]) : i64
  (let
    [m (make-m 1)]
    [w (make-m 7)]
    (with
      ([o
          (if c
            (begin
              (set! m (make-m 5))
              m)
            (make-m 8))
          drop-m])
      (set! m w))
    (deref m.p)))

;; The element's address is taken before its index runs, and the index assigns
;; the array's variable on a path not taken: it still lives in the old home.
(define (untaken-if [c : bool]) : i64
  (let
    [h (make-a 1)]
    [o
      (begin
        (set! h (make-a 5))
        (array-ref
          h.xs
          (if c
            (begin
              (set! h (make-a 7))
              1)
            0)))]
    (set! o.a 9)
    (+ (* 10 o.a) (array-ref h.xs 0).a)))

(define (untaken-match [k : i64]) : i64
  (let
    [h (make-a 1)]
    [o
      (begin
        (set! h (make-a 5))
        (array-ref
          h.xs
          (match k
            [1
              (begin
                (set! h (make-a 7))
                1)]
            [_ 0])))]
    (set! o.a 9)
    (+ (* 10 o.a) (array-ref h.xs 0).a)))

(define (untaken-and [c : bool]) : i64
  (let
    [h (make-a 1)]
    [o
      (begin
        (set! h (make-a 5))
        (array-ref
          h.xs
          (if (and
            c
            (begin
              (set! h (make-a 7))
              true))
            1
            0)))]
    (set! o.a 9)
    (+ (* 10 o.a) (array-ref h.xs 0).a)))

(define (untaken-or [c : bool]) : i64
  (let
    [h (make-a 1)]
    [o
      (begin
        (set! h (make-a 5))
        (array-ref
          h.xs
          (if (or
            c
            (begin
              (set! h (make-a 7))
              true))
            0
            1)))]
    (set! o.a 9)
    (+ (* 10 o.a) (array-ref h.xs 0).a)))

(define (untaken-loop [c : bool]) : i64
  (let
    [h (make-a 1)]
    [o
      (begin
        (set! h (make-a 5))
        (array-ref
          h.xs
          (begin
            (while c
              (set! h (make-a 7))
              (set! c false))
            0)))]
    (set! o.a 9)
    (+ (* 10 o.a) (array-ref h.xs 0).a)))

(define (untaken-return [c : bool]) : i64
  (let
    [h (make-a 1)]
    [o
      (begin
        (set! h (make-a 5))
        (array-ref
          h.xs
          (begin
            (when c (set! h (make-a 7)) (return 3))
            0)))]
    (set! o.a 9)
    (+ (* 10 o.a) (array-ref h.xs 0).a)))

(define (untaken-inner-let [c : bool]) : i64
  (let
    [h (make-a 1)]
    [o
      (begin
        (set! h (make-a 5))
        (array-ref
          h.xs
          (let
            [at
              (if c
                (begin
                  (set! h (make-a 7))
                  1)
                0)]
            at)))]
    (set! o.a 9)
    (+ (* 10 o.a) (array-ref h.xs 0).a)))

(define (untaken-source [c : bool]) : i64
  (let
    [h (make-a 1)]
    [o
      (begin
        (set! h (make-a 5))
        (array-ref
          h.xs
          (if c
            (begin
              (set! h (make-a 7))
              1)
            0)))]
    (set! (array-ref h.xs 0).a 9)
    (+ (* 10 o.a) (array-ref h.xs 0).a)))

(define (make-rows [n : i64]) : (Array (Array S 2) 2)
  (array (array (make n) (make 6)) (array (make n) (make 6))))

(define (untaken-row [c : bool]) : i64
  (let
    [h (make-rows 1)]
    [o
      (begin
        (set! h (make-rows 5))
        (array-ref
          (array-ref h 0)
          (if c
            (begin
              (set! h (make-rows 7))
              1)
            0)))]
    (set! o.a 9)
    (+ (* 10 o.a) (array-ref (array-ref h 0) 0).a)))

(define (untaken-assigned [c : bool]) : i64
  (let
    [h (make-a 1)]
    [o (make 1)]
    (set!
      o
      (begin
        (set! h (make-a 5))
        (array-ref
          h.xs
          (if c
            (begin
              (set! h (make-a 7))
              1)
            0))))
    (set! o.a 9)
    (+ (* 10 o.a) (array-ref h.xs 0).a)))

(define (untaken-with [c : bool]) : i64
  (let
    [h (make-a 1)]
    (with
      ([o
          (begin
            (set! h (make-a 5))
            (array-ref
              h.xs
              (if c
                (begin
                  (set! h (make-a 7))
                  1)
                0)))
          drop-s])
      (set! o.a 9)
      (+ (* 10 o.a) (array-ref h.xs 0).a))))

(define (untaken-cleanup [c : bool]) : i64
  (let
    [h (make-a 1)]
    (with
      ([o
          (begin
            (set! h (make-a 5))
            (array-ref
              h.xs
              (if c
                (begin
                  (set! h (make-a 7))
                  1)
                0)))
          drop-s])
      (set! (array-ref h.xs 0).a 9))
    (array-ref h.xs 0).a))

;; A view of a variable's part, bound again or assigned, is not the variable's
;; storage to take: the variable still owns it after the view ends.
(define (view-bound) : i64
  (let
    [g (make-g 1)]
    (let
      [u (& g).m]
      [t u]
      t.a)
    (let
      [o g.s]
      (set! g.s.a 9)
      (+ (* 10 o.a) g.s.a))))

(define (view-bound-reassigned [c : bool]) : i64
  (let
    [g (make-g 1)]
    [o
      (begin
        (set! g (make-g 5))
        (let
          [u (& g).m]
          [t u]
          (if c
            t.a
            0))
        g.s)]
    (set! o.a 9)
    (+ (* 10 o.a) g.s.a)))

(define (view-assigned [c : bool]) : i64
  (let
    [g (make-g 1)]
    [o
      (begin
        (set! g (make-g 5))
        (let
          [u (& g).m]
          (set!
            u
            (if c
              (make-m 3)
              (make-m 4)))
          u.a)
        g.s)]
    (set! o.a 9)
    (+ (* 10 o.a) g.s.a)))

;; The owner moved in the first round is cleaned up, not the one that refills it.
(define (view-bound-moved) : i64
  (let
    [g (make-g 1)]
    [seen : i64 0]
    (for [i (iterator.range 0 2)]
      (set! g (make-g (+ i 1)))
      (let
        [u (& g).m]
        [t u]
        (+= seen t.a))
      (when (= i 0) (with ([o g.m drop-m]) (set! g (make-g 8)))))
    (+ (* 10 seen) g.m.a)))

;; Set on a path not taken, the binding still holds the moved value's storage,
;; which its owner gets back after the `with`.
(define (with-moved-untaken [c : bool]) : i64
  (let
    [g (make-g 5)]
    [o (with ([x g drop-g]) (when c (set! x (make-g 3))) x.s)]
    (for [i (iterator.range 0 1)]
      (set! g (make-g 9)))
    o.a))

(define (main) : i64
  (begin
    (check "let begin" (let-begin) 95 0)
    (check "let parameter" (let-parameter (make 1)) 59 0)
    (check "let if" (let-if true) 95 0)
    (check "let if else" (let-if false) 91 0)
    (check "let when" (let-when true) 95 0)
    (check "let when not" (let-when false) 91 0)
    (check "let match" (let-match 1) 95 0)
    (check "let match other" (let-match 2) 91 0)
    (check "let block" (let-block) 95 0)
    (check "let inner name" (let-inner-name) 95 0)
    (check "let replace" (let-replace) 95 0)
    (check "let loop" (let-loop) 95 0)
    (check "let field" (let-field) 95 0)
    (check "let field of reassigned" (let-field-of-reassigned) 95 0)
    (check "let array" (let-array) 95 0)
    (check "let moved" (let-moved) 57 0)
    (check "let ended" (let-ended) 55 0)
    (check "assigned" (assigned) 95 0)
    (check "assigned moved" (assigned-moved) 57 0)
    (check "with begin" (with-begin) 5 9)
    (check "with if" (with-if true) 5 9)
    (check "with if else" (with-if false) 1 9)
    (check "with when" (with-when true) 5 9)
    (check "with when not" (with-when false) 1 9)
    (check "with match" (with-match 1) 5 9)
    (check "with match other" (with-match 2) 1 9)
    (check "with inner name" (with-inner-name) 5 9)
    (check "with with" (with-with) 5 39)
    (check "with replace" (with-replace) 5 9)
    (check "with field" (with-field) 5 9)
    (check "with loop" (with-loop) 345 789)
    (check "with moved" (with-moved) 7 5)
    (check "with moved if" (with-moved-if true) 7 5)
    (check "with moved if else" (with-moved-if false) 7 8)
    (check "untaken if" (untaken-if false) 95 0)
    (check "untaken match" (untaken-match 2) 95 0)
    (check "untaken and" (untaken-and false) 95 0)
    (check "untaken or" (untaken-or true) 95 0)
    (check "untaken loop" (untaken-loop false) 95 0)
    (check "untaken return" (untaken-return false) 95 0)
    (check "untaken inner-let" (untaken-inner-let false) 95 0)
    (check "untaken source" (untaken-source false) 59 0)
    (check "untaken row" (untaken-row false) 95 0)
    (check "untaken assigned" (untaken-assigned false) 95 0)
    (check "untaken with" (untaken-with false) 95 9)
    (check "untaken cleanup" (untaken-cleanup false) 9 5)
    (check "taken if" (untaken-if true) 97 0)
    (check "taken with" (untaken-with true) 97 9)
    (check "view bound" (view-bound) 19 0)
    (check "view bound reassigned" (view-bound-reassigned true) 95 0)
    (check "view assigned" (view-assigned true) 95 0)
    (check "view bound moved" (view-bound-moved) 32 1)
    (check "with moved untaken" (with-moved-untaken false) 5 5)
    (check "with moved taken" (with-moved-untaken true) 3 3)
    (if (= failures 0)
      42
      1)))