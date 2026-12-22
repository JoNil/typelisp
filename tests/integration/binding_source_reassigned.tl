;; #12541: a binding whose initializer itself assigns the variable it then reads
;; still owns its value. The assignment gives the variable a new home; neither
;; `let`, `with` nor another assignment may take that home over.
(import stdlib.io)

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

(define (note [value : i64]) : unit
  (set! cleaned (+ (* cleaned 10) value)))

(define (drop-s [s : S]) : unit
  (note s.a))

(define (drop-m [m : M]) : unit
  (note (deref m.p)))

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
    (if (= failures 0)
      42
      1)))