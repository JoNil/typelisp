;; Expected exit 42 at --opt-level 0, 1, 2 and s.
;;
;; A fixed array with a literal initializer, read through a raw pointer to it. Nothing
;; ever names the array as a cell to store into, yet its words change. Each function
;; reads a word, lets one kind of store change it, and reads it again; the exit is 128
;; plus a bit for each kind that is wrong. (C442 PR 5)
(import stdlib.io)

(define ks : (Array i64 4)
  (array 1 2 3 4))
(define small : (Array i32 4)
  (array 1 2 3 4))
(define pair : (Tuple i64 i64 i64)
  (tuple 1 2 3))

(define (word [at : i64]) : i64
  (unsafe
    (ptr-read (ptr-offset (ptr-cast (ptr-addr-of ks) : (Ptr i64)) at))))

(define (head) : i64
  (unsafe
    (ptr-read (ptr-cast (ptr-addr-of ks) : (Ptr i64)))))

(define (head-u32) : i64
  (cast
    (unsafe
      (ptr-read (ptr-cast (ptr-addr-of ks) : (Ptr u32))))
    : i64))

(define (small-head) : i64
  (unsafe
    (ptr-read (ptr-cast (ptr-addr-of small) : (Ptr i64)))))

(define (pair-head) : i64
  (unsafe
    (ptr-read (ptr-cast (ptr-addr-of pair) : (Ptr i64)))))

(define (reset)
  (:cold) : unit
  (begin
    (set! ks (array 1 2 3 4))
    (set! small (array 1 2 3 4))))

(define (named [v : i64])
  (:cold) : unit
  (set! (array-ref ks 0) v))

(define (lent [o : (&mut (Array i64 4))] [v : i64])
  (:cold) : unit
  (set! (array-ref o 0) v))

(define (raw [p : (MutPtr i64)] [v : i64])
  (:cold) : unit
  (unsafe
    (ptr-write! p v)))

(define (whole [v : i64])
  (:cold) : unit
  (set! ks (array v 6 7 8)))

(define (by-element [n : i64])
  (:cold) : i64
  (let
    [x (* (head) n)]
    (set! (array-ref ks 0) 50)
    (+ (* x 1000) (* (head) n))))

(define (by-variable [n : i64] [at : i64])
  (:cold) : i64
  (let
    [x (* (head) n)]
    (set! (array-ref ks at) 50)
    (+ (* x 1000) (* (head) n))))

(define (by-callee [n : i64])
  (:cold) : i64
  (let
    [x (* (head) n)]
    (named 50)
    (+ (* x 1000) (* (head) n))))

(define (by-borrow [n : i64])
  (:cold) : i64
  (let
    [x (* (head) n)]
    (lent (&mut ks) 50)
    (+ (* x 1000) (* (head) n))))

(define (by-raw [n : i64])
  (:cold) : i64
  (let
    [x (* (head) n)]
    (raw
      (unsafe
        (ptr-cast (ptr-addr-of ks) : (MutPtr i64)))
      50)
    (+ (* x 1000) (* (head) n))))

(define (by-whole [n : i64])
  (:cold) : i64
  (let
    [x (* (head) n)]
    (whole 50)
    (+ (* x 1000) (* (head) n))))

(define (narrow [n : i64])
  (:cold) : i64
  (let
    [x (* (head-u32) n)]
    (set! (array-ref ks 0) 50)
    (+ (* x 1000) (* (head-u32) n))))

(define (later-word [n : i64])
  (:cold) : i64
  (let
    [x (* (word 2) n)]
    (set! (array-ref ks 2) 50)
    (+ (* x 1000) (* (word 2) n))))

(define (wide [n : i64])
  (:cold) : i64
  (let
    [x (* (small-head) n)]
    (set! (array-ref small 1) 0)
    (+ (* x 1000) (* (small-head) n))))

(define (tuple-word [n : i64])
  (:cold) : i64
  (let
    [x (* (pair-head) n)]
    (unsafe
      (ptr-write! (ptr-cast (ptr-addr-of pair) : (MutPtr i64)) 50))
    (+ (* x 1000) (* (pair-head) n))))

(define (in-loop [n : i64])
  (:cold) : i64
  (let
    [i : i64 0]
    [s : i64 0]
    (while (< i n)
      (set! s (+ (* s 3) (* (head) 7)))
      (set! (array-ref ks 0) i)
      (+= i 1))
    s))

(define (in-loop-callee [n : i64])
  (:cold) : i64
  (let
    [i : i64 0]
    [s : i64 0]
    (while (< i n)
      (set! s (+ (* s 3) (* (head) 7)))
      (named i)
      (+= i 1))
    s))

(define (wrong [bit : i64] [got : i64] [right : i64])
  (:cold) : i64
  (begin
    (reset)
    (if (= got right)
      0
      (shl 1 bit))))

(define (main) : i64
  (let
    [n (+ (io.arg-count) 6)]
    [stores
      (bit-or
        (bit-or
          (bit-or
            (wrong 0 (by-element n) 7350)
            (wrong 1 (by-variable n (- n 7)) 7350))
          (bit-or (wrong 2 (by-callee n) 7350) (wrong 3 (by-borrow n) 7350)))
        (bit-or
          (bit-or (wrong 4 (by-raw n) 7350) (wrong 5 (by-whole n) 7350))
          (wrong 6 (narrow n) 7350)))]
    [places
      (bit-or
        (bit-or
          (wrong 0 (later-word n) 21350)
          (wrong 1 (wide n) 60129542151007))
        (bit-or
          (wrong 2 (tuple-word n) 7350)
          (bit-or (wrong 3 (in-loop n) 6356) (wrong 4 (in-loop-callee n) 6356))))]
    (cond
      [(!= stores 0) (+ 128 stores)]
      [(!= places 0) (+ 64 places)]
      [else 42])))