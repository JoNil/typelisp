;; What a callee allocates through a lent handle may be used, dropped, returned
;; within the owner's life and kept in the same arena; stores it does not reach,
;; and handles whose owner is unknown, are unaffected (#11668).
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(defstruct Slot
  (s String))

(define kept : Slot
  (Slot ""))

(define (wrap [a : arena.Arena]) : Holder
  (Holder a 1))

(defstruct Bag
  (a arena.Arena)
  (text String))

(define count : i64
  0)
(define shared : arena.Arena
  (arena.current))

(define (text [h : (& Holder)]) : String
  (in-arena h.a (string.append "ab" "cd")))

(define (stash [h : (& Holder)]) : unit
  (set! kept.s (text h)))

;; Only a scalar leaves the arena.
(define (measure [h : (& Holder)] [out : (&mut Holder)]) : i64
  (let
    [t (text h)]
    [n (string.string-length (& t))]
    (set! count n)
    (set! out.n n)
    n))

;; No allocation goes through the handle.
(define (label [h : (& Holder)]) : String
  (string.int->string h.n))

(define (note [h : (& Holder)]) : unit
  (set! kept.s (string.int->string h.n)))

(define (note-shared [h : (& Holder)]) : unit
  (in-arena shared (set! kept.s (string.int->string h.n))))

;; The holder's own storage ends with the arena; `f` keeps nothing.
(define (fill [bag : (&mut Bag)] [f : (-> i64 String)]) : unit
  (in-arena bag.a (set! bag.text (f 3))))

(define (copy-text [h : (& Holder)] [bag : (&mut Bag)]) : unit
  (set! bag.text (text h)))

(define (branded [owner : (& (arena.Arena r))]) : i64
  (note-shared (& (Holder shared 8)))
  (in-arena owner (string.string-length (string.append "ab" "cd"))))

(define (owned-label) : String
  (let
    [o (arena.make)]
    [h (wrap o)]
    (label (& h))))

(define (main) : i64
  (let
    [o (arena.make)]
    [h (wrap o)]
    [tally (Holder shared 0)]
    [bag (Bag h.a "")]
    [n (measure (& h) (&mut tally))]
    [inner
      (let
        [t (text (& h))]
        (string.string-length (& t)))]
    [plain (Holder shared 5)]
    [owned (owned-label)]
    (note (& h))
    (note-shared (& h))
    (fill (&mut bag) string.int->string)
    (copy-text (& h) (&mut bag))
    (let
      [bagged (string.string-length (& bag.text))]
      [scoped
        (with-arena
          phase
          (let
            [local (Holder (arena.current) 1)]
            [t (text (& local))]
            (string.string-length (& t))))]
      [brand
        (let
          [b (arena.make)]
          (branded (& b)))]
      (arena.destroy-safe! o)
      (stash (& plain))
      (+
        (+ (+ n tally.n) (+ count inner))
        (+ (+ bagged scoped) (+ brand 9))
        (+ (string.string-length (& kept.s)) (string.string-length (& owned)))))))