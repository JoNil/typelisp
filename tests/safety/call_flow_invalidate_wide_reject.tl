;; #11653: an `:invalidate` owner past 64 parameters exempts nothing: its
;; parameter bit would stand for the first one, which the call keeps.
(import stdlib.arena)
(import stdlib.string)

(defstruct H
  (a arena.Arena)
  (n i64))

(define kept : String
  "")

(define (hold [a : arena.Arena]) : H
  (H a 1))

(define (make-held [h : (& H)]) : String
  (in-arena h.a (string.append "ab" "cd")))

(define (make [a : arena.Arena]) : String
  (make-held (& (hold a))))

(define (end
  [s : String]
  [x1 : i64]
  [x2 : i64]
  [x3 : i64]
  [x4 : i64]
  [x5 : i64]
  [x6 : i64]
  [x7 : i64]
  [x8 : i64]
  [x9 : i64]
  [x10 : i64]
  [x11 : i64]
  [x12 : i64]
  [x13 : i64]
  [x14 : i64]
  [x15 : i64]
  [x16 : i64]
  [x17 : i64]
  [x18 : i64]
  [x19 : i64]
  [x20 : i64]
  [x21 : i64]
  [x22 : i64]
  [x23 : i64]
  [x24 : i64]
  [x25 : i64]
  [x26 : i64]
  [x27 : i64]
  [x28 : i64]
  [x29 : i64]
  [x30 : i64]
  [x31 : i64]
  [x32 : i64]
  [x33 : i64]
  [x34 : i64]
  [x35 : i64]
  [x36 : i64]
  [x37 : i64]
  [x38 : i64]
  [x39 : i64]
  [x40 : i64]
  [x41 : i64]
  [x42 : i64]
  [x43 : i64]
  [x44 : i64]
  [x45 : i64]
  [x46 : i64]
  [x47 : i64]
  [x48 : i64]
  [x49 : i64]
  [x50 : i64]
  [x51 : i64]
  [x52 : i64]
  [x53 : i64]
  [x54 : i64]
  [x55 : i64]
  [x56 : i64]
  [x57 : i64]
  [x58 : i64]
  [x59 : i64]
  [x60 : i64]
  [x61 : i64]
  [x62 : i64]
  [x63 : i64]
  [gone : (arena.Arena q) (:invalidate q)]) : unit
  (begin
    (set! kept s)
    (arena.destroy-safe! gone)))

(define (main) : i64
  (let
    [o (arena.make)]
    (end
      (make o)
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      0
      (arena.make))
    (arena.destroy-safe! o)
    (string.string-length kept)))