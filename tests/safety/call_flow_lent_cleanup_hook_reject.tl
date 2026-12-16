;; #11668: a generated cleanup function allocates through a handle field.
(import stdlib.arena)
(import stdlib.string)

(defstruct Holder
  (a arena.Arena)
  (n i64))

(defstruct HS
  (s String)
  (n i64))

(defstruct G
  (s String))

(define gg : G
  (G ""))
(define ga : arena.Arena
  (arena.current))

(define (mk [a : arena.Arena]) : Holder
  (Holder a 1))

(define (keep [h : (& Holder)]) : unit
  (set! gg.s (in-arena h.a (string.append "ab" "cd"))))

(define (get [h : (& Holder)]) : String
  (in-arena h.a (string.append "ab" "cd")))

(define (put [h : (& Holder)] [d : (&mut HS)]) : unit
  (set! d.s (in-arena h.a (string.append "ab" "cd"))))

(define (use [s : (& str)]) : i64
  (string.string-length (string.append s "x")))

(defstruct C
  (:cleanup dropc)
  (h Holder (:cleanup fin)))

(define (fin [h : Holder]) : unit
  (set! gg.s (in-arena h.a (string.append "ab" "cd"))))

(define (mkc [a : arena.Arena]) : C
  (C (Holder a 1)))

(define (peek [c : (& C)]) : i64
  c.h.n)

(define (main) : i64
  (let
    [o (arena.make)]
    (with ([c (mkc o) dropc]) unit)
    (arena.destroy-safe! o)
    (use (& gg.s))))