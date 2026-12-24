;; Expected exit 42 at --opt-level 0, 1, 2 and s.
;;
;; A global is written through a raw pointer to a field of type (__tl_dyn-array i64): a thread that is joined writes.
;; The exit is 128 plus 1, 2 or 4 for a wrong value after the call, in the call, or in
;; a loop. (#12901)
(import stdlib.io)
(import stdlib.thread)

(define (fill [v : i64])
  (:cold) : (__tl_dyn-array i64)
  (let
    [a (__tl_make-array i64 8)]
    [i : i64 0]
    (while (< i 8)
      (set! (array-ref a i) v)
      (+= i 1))
    a))

(defstruct Rec
  (head i64)
  (field (__tl_dyn-array i64)))

(define g : Rec
  (Rec 1 (fill 3)))

(define (put [a : i64]) : i64
  (begin
    (unsafe
      (ptr-write!
        (int->ptr (cast a : u64) : (MutPtr (__tl_dyn-array i64)))
        (fill 9)))
    0))

(define (peek [a : i64]) : i64
  (array-ref
    (unsafe
      (ptr-read (int->ptr (cast a : u64) : (MutPtr (__tl_dyn-array i64)))))
    1))

(define (go [f : (-> i64 i64)] [a : i64])
  (:cold) : i64
  (match (unsafe
    (thread.spawn f a))
    [(ThreadSpawnErr _) -1]
    [(ThreadSpawnOk h)
      (match (unsafe
        (thread.join h))
        [(ThreadJoinErr _) -2]
        [(ThreadJoinOk v) v])]))

(define (after-call [n : i64])
  (:cold) : i64
  (let
    [x (* (array-ref g.field 1) n)]
    (let
      [_
        (go
          put
          (cast
            (unsafe
              (ptr->int
                (unsafe
                  (ptr-addr-of g.field))))
            : i64))]
      unit)
    (+ (* x 1000) (* (array-ref g.field 1) n))))

;; The store in front of the call is one the call reads.
(define (in-call)
  (:cold) : i64
  (let
    [z : i64 0]
    (set! g.field (fill 3))
    (set!
      z
      (go
        peek
        (cast
          (unsafe
            (ptr->int
              (unsafe
                (ptr-addr-of g.field))))
          : i64)))
    (set! g.field (fill 9))
    z))

(define (in-loop [n : i64])
  (:cold) : i64
  (let
    [i : i64 0]
    [s : i64 0]
    (while (< i n)
      (set! s (+ (* s 3) (array-ref g.field 1)))
      (when
        (= i 2)
        (let
          [_
            (go
              put
              (cast
                (unsafe
                  (ptr->int
                    (unsafe
                      (ptr-addr-of g.field))))
                : i64))]
          unit))
      (+= i 1))
    s))

(define (wrong [bit : i64] [got : i64] [right : i64])
  (:cold) : i64
  (begin
    (set! g (Rec 1 (fill 3)))
    (if (= got right)
      0
      bit)))

(define (main) : i64
  (let
    [n (+ (io.arg-count) 6)]
    [bad : i64 0]
    (set! bad (wrong 1 (after-call n) 21063))
    (set! bad (+ bad (wrong 2 (in-call) 3)))
    (set! bad (+ bad (wrong 4 (in-loop n) 3519)))
    (if (= bad 0)
      42
      (+ 128 bad))))