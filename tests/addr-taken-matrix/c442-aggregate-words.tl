;; Expected exit 42 at --opt-level 0, 1, 2 and s.
;;
;; The first word of an array with a literal initializer, read twice around a store of
;; that element. (C442 PR 5)
(import stdlib.io)

(define ks : (Array i64 2)
  (array 1 2))

(define (head) : i64
  (unsafe
    (ptr-read (ptr-cast (ptr-addr-of ks) : (Ptr i64)))))

(define (main) : i64
  (let
    [n (+ (io.arg-count) 6)]
    [x (* (head) n)]
    (set! (array-ref ks 0) 50)
    (if (and (= x 7) (= (* (head) n) 350))
      42
      1)))