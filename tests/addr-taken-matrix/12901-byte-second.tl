;; Expected exit 42 at --opt-level 0, 1, 2 and s.
;;
;; A global is written through a raw pointer to a field beside an array: one function hands it to another.
;; The exit is 128 plus 1, 2 or 4 for a wrong value after the call, in the call, or in
;; a loop. (#12901)
(import stdlib.io)

(defstruct Rec
  (head i64)
  (field u8)
  (items (__tl_dyn-array i64)))

(define (start)
  (:cold) : Rec
  (Rec 1 (cast 3 : u8) (__tl_make-array i64 4)))

(define g : Rec
  (start))

(define (put-last [p : (MutPtr u8)])
  (:cold) : unit
  (unsafe
    (ptr-write! p (cast 9 : u8))))

(define (peek-last [p : (MutPtr u8)])
  (:cold) : i64
  (cast
    (unsafe
      (ptr-read p))
    : i64))

(define (put [p : (MutPtr u8)] [k : i64])
  (:cold) : unit
  (if (> k 9)
    unit
    (put-last p)))

(define (peek [p : (MutPtr u8)] [k : i64])
  (:cold) : i64
  (if (> k 9)
    0
    (peek-last p)))

(define (after-call [n : i64] [i0 : i64])
  (:cold) : i64
  (let
    [x (* (cast g.field : i64) n)]
    (put
      (unsafe
        (ptr-addr-of g.field))
      i0)
    (+ (* x 1000) (* (cast g.field : i64) n))))

;; The store in front of the call is one the call reads.
(define (in-call [i0 : i64])
  (:cold) : i64
  (let
    [z : i64 0]
    (set! g.field (cast 3 : u8))
    (set!
      z
      (peek
        (unsafe
          (ptr-addr-of g.field))
        i0))
    (set! g.field (cast 9 : u8))
    z))

(define (in-loop [n : i64] [i0 : i64])
  (:cold) : i64
  (let
    [i : i64 0]
    [s : i64 0]
    (while (< i n)
      (set! s (+ (* s 3) (cast g.field : i64)))
      (when
        (= i 2)
        (put
          (unsafe
            (ptr-addr-of g.field))
          i0))
      (+= i 1))
    s))

(define (wrong [bit : i64] [got : i64] [right : i64])
  (:cold) : i64
  (begin
    (set! g (start))
    (if (= got right)
      0
      bit)))

(define (main) : i64
  (let
    [n (+ (io.arg-count) 6)]
    [bad : i64 0]
    (set! bad (wrong 1 (after-call n 1) 21063))
    (set! bad (+ bad (wrong 2 (in-call 1) 3)))
    (set! bad (+ bad (wrong 4 (in-loop n 1) 3519)))
    (if (= bad 0)
      42
      (+ 128 bad))))