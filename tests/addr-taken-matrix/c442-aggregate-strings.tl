;; Expected exit 42 at --opt-level 0, 1, 2 and s.
;;
;; Arrays of strings, words and floats with a literal initializer, changed in a loop or
;; between two reads, and read through a raw pointer. The exit is the first wrong one.
;; (C442 PR 5)
(import stdlib.io)

(define ss : (Array String 2)
  (array "left" "right"))
(define ks : (Array i64 2)
  (array 1 2))
(define kf : (Array f64 2)
  (array 1.5 2.5))

(define (words [n : i64])
  (:cold) : i64
  (let
    [i : i64 0]
    [s : i64 0]
    (while (< i n)
      (set!
        s
        (+
          (* s 5)
          (*
            7
            (unsafe
              (ptr-read (ptr-cast (ptr-addr-of ks) : (Ptr i64)))))))
      (set! (array-ref ks 0) (+ i 2))
      (+= i 1))
    s))

(define (lengths [n : i64])
  (:cold) : i64
  (let
    [i : i64 0]
    [s : i64 0]
    (while (< i n)
      (set!
        s
        (+
          (* s 5)
          (unsafe
            (ptr-read (ptr-offset (ptr-cast (ptr-addr-of ss) : (Ptr i64)) 1)))))
      (set!
        (array-ref ss 0)
        (if (= (bit-and i 1) 0)
          "x"
          "longer"))
      (+= i 1))
    s))

(define (floats [n : i64])
  (:cold) : i64
  (let
    [i : i64 0]
    [s : f64 0.0]
    (while (< i n)
      (set!
        s
        (+
          (* s 5.0)
          (*
            7.0
            (unsafe
              (ptr-read (ptr-cast (ptr-addr-of kf) : (Ptr f64)))))))
      (set! (array-ref kf 0) (cast (+ i 2) : f64))
      (+= i 1))
    (cast s : i64)))

;; Another string has its bytes elsewhere.
(define (same-data? [n : i64])
  (:cold) : bool
  (let
    [x
      (+
        (unsafe
          (ptr-read (ptr-cast (ptr-addr-of ss) : (Ptr i64))))
        n)]
    (set! (array-ref ss 0) "other")
    (=
      x
      (+
        (unsafe
          (ptr-read (ptr-cast (ptr-addr-of ss) : (Ptr i64))))
        n))))

(define (main) : i64
  (let
    [n (+ (io.arg-count) 3)]
    (cond
      [(!= (words n) 1358) 1]
      [(!= (lengths n) 556) 2]
      [(!= (floats n) 1795) 3]
      [(same-data? n) 4]
      [else 42])))