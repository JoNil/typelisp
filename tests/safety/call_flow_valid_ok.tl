;; Call flow accepts what outlives nothing: each function is one case.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(defstruct HS
  (s String)
  (n i64))

(define total : i64
  0)
(define kept : HS
  (HS "" 0))

(define (hold [a : arena.Arena]) : Holder
  (Holder a 1))

(define (size [s : (& str)]) : i64
  (string.string-length (string.append s "x")))

(define (take [h : (&mut HS)]) : String
  (replace! h.s ""))

(define (text [h : (& Holder)]) : String
  (in-arena h.a (string.append "ab" "cd")))

(define (fill [h : (& Holder)] [d : (&mut HS)]) : unit
  (set! d.s (text h)))

;; #11558: only a number leaves with the handle; another handle is stored.
(define (count-in [h : (& Holder)]) : unit
  (set! total (+ total h.n)))

(define (renew [from : (& Holder)] [to : (&mut Holder)]) : unit
  (set! to.a (arena.make))
  (set! to.n from.n))

(define (handle-unkept) : i64
  (let
    [o (arena.make)]
    [h (hold o)]
    [k (Holder (arena.current) 1)]
    (count-in (& h))
    (renew (& h) (&mut k))
    (arena.destroy-safe! o)
    (size (& (in-arena k.a (string.append "ab" "cd"))))))

;; #11558: one of two handles is picked.
(define (pick [x : (& r Holder)] [y : (& r Holder)]) : (& r Holder)
  x)

(define (handle-picked) : i64
  (let
    [o (arena.make)]
    [h (hold o)]
    [k (hold o)]
    (size (& (text (pick (& h) (& k)))))))

;; #11653: used before the end, copied out, or taken from another arena.
(define (take-copied) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (HS (string.append "ab" "cd") 1))]
    [own (HS (string.append "ab" "cd") 1)]
    [n (size (& (take (&mut h))))]
    [copy (string.copy (& h.s))]
    [mine (take (&mut own))]
    (arena.destroy-safe! o)
    (+ n (size (& copy)) (size (& mine)))))

;; #11653: a store into a global that keeps nothing of the arena.
(define (note [h : (& HS)]) : unit
  (set! kept.s (string.int->string h.n)))

(define (take-noted) : i64
  (let
    [o (arena.make)]
    [h (in-arena o (HS (string.append "ab" "cd") 7))]
    (note (& h))
    (arena.destroy-safe! o)
    (size (& kept.s))))

;; #11668: filled and read while the arena lives, in the same arena.
(define (lent-inside) : i64
  (let
    [o (arena.make)]
    [h (hold o)]
    [d (HS "" 0)]
    (fill (& h) (&mut d))
    (let
      [n (size (& d.s))]
      (arena.destroy-safe! o)
      n)))

;; #11690: a closure that keeps nothing is called again after the end.
(define (closure-unkept) : i64
  (let
    [o (arena.make)]
    [h (hold o)]
    [other (hold (arena.current))]
    [f
      (lambda ([x : (& Holder)]) : i64
        (size (& (text x))))]
    [n (f (& h))]
    (arena.destroy-safe! o)
    (+ n (f (& other)))))

;; #11693: an element is changed twice, then a number leaves.
(define (bump [h : (&mut HS)]) : unit
  (set! h.n (+ h.n 1)))

(define (element-bumped) : i64
  (let
    [o (arena.make)]
    [x (array (in-arena o (HS (string.append "ab" "cd") 1)))]
    [m (&mut (array-ref x 0))]
    (bump m)
    (bump m)
    (let
      [n m.n]
      (arena.destroy-safe! o)
      n)))

;; #11751: the argument comes back and is used in time.
(define (same [s : String]) : String
  s)

(define (through-inside) : i64
  (let
    [o (arena.make)]
    [h (hold o)]
    [n (size (& (same (text (& h)))))]
    (arena.destroy-safe! o)
    n))

;; Phases: what was allocated before one, or after its rewind, lives on.
(define (phase-around) : i64
  (let
    [o (arena.make)]
    [h (hold o)]
    [before (text (& h))]
    [p (arena.phase o)]
    [n (size (& (text (& h))))]
    (arena.rewind-safe! p)
    (let
      [after (text (& h))]
      (+ n (size (& before)) (size (& after))))))

;; `with`: the cleanup only counts.
(define (close [h : HS]) : unit
  (set! total (+ total h.n)))

(define (with-counted) : i64
  (let
    [o (arena.make)]
    (with
      ([h (in-arena o (HS (string.append "ab" "cd") 1)) close])
      (size (& h.s)))
    (arena.destroy-safe! o)
    5))

;; An `:invalidate` parameter lent to callees that keep nothing.
(define (finish [o : (arena.Arena r) (:invalidate r)]) : i64
  (let
    [h (hold o)]
    [n (size (& (text (& h))))]
    (arena.destroy-safe! o)
    n))

;; A declared cleanup that keeps a number only.
(define (count-text [s : String]) : unit
  (set! total (+ total (size (& s)))))

(defstruct Tracked
  (:cleanup drop-tracked)
  (s String (:cleanup count-text))
  (n i64))

(define (look [t : (& Tracked)]) : i64
  t.n)

(define (hook-counted) : i64
  (let
    [o (arena.make)]
    [n (look (& (in-arena o (Tracked (string.append "ab" "cd") 6))))]
    (arena.destroy-safe! o)
    n))

;; A callee that allocates in an arena of its own choice, not the selected one.
(define pool : arena.Arena
  (arena.make))

(define (pool-arena) : arena.Arena
  pool)

(define (grow) : unit
  (set! kept.s (in-arena (pool-arena) (string.append "ab" "cd"))))

(define (pool-grown) : i64
  (let
    [o (arena.make)]
    (in-arena o (grow))
    (arena.destroy-safe! o)
    (size (& kept.s))))

;; A callee that stores a literal, given no content, in a global.
(define (label [c : i64]) : String
  (if (= c 1)
    "one"
    "other"))

(define (fail! [c : i64]) : i64
  (set! kept.s (label c))
  c)

(define (literal-kept) : i64
  (let
    [o (arena.make)]
    [c (in-arena o (fail! 2))]
    (arena.destroy-safe! o)
    (+ c (size (& kept.s)))))

(define (main) : i64
  (+
    (handle-unkept)
    (handle-picked)
    (take-copied)
    (take-noted)
    (lent-inside)
    (closure-unkept)
    (element-bumped)
    (through-inside)
    (phase-around)
    (with-counted)
    (finish (arena.make))
    (hook-counted)
    (pool-grown)
    (literal-kept)))