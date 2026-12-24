;; Expected exit 42 at --opt-level 0, 1, 2 and s.
;;
;; What a pass may conclude from `load &@g`: that a literal cell is its literal, that
;; a cell no store makes negative bounds an unsigned compare, and that one value of
;; the cell serves a loop. Each function has a neighbour where that is wrong.
(import stdlib.comptime)
(import stdlib.io)

(defmacro (rd [g : comptime.Expr]) : i64
  `(unsafe
    (ptr-read (ptr-addr-of ,g))))

(define limit : i64
  4)
(define signed : i64
  4)
(define copied : i64
  4)
(define fixed : i64
  300)
(define moving : i64
  1)
(define seen : i64
  0)
(define table : (__tl_dyn-array i64)
  (__tl_make-array i64 8))

;; Recursive, so the calls stay.
(define (set-limits [v : i64] [k : i64]) : unit
  (if (> k 0)
    (set-limits v (- k 1))
    (begin
      (set! limit (bit-and v 7))
      (set! signed v)
      (set! copied (rd signed)))))

(define (in-limit [i : i64]) : i64
  (if (and (>= i 0) (< i (rd limit)))
    1
    0))

;; `signed` can be negative: as an unsigned bound it would admit every index.
(define (in-signed [i : i64]) : i64
  (if (and (>= i 0) (< i (rd signed)))
    1
    0))

(define (in-copied [i : i64]) : i64
  (if (and (>= i 0) (< i (rd copied)))
    1
    0))

;; Only the low byte of the literal is read.
(define (low-byte) : i64
  (+
    (rd fixed)
    (cast
      (unsafe
        (ptr-read (ptr-cast (ptr-addr-of fixed) : (Ptr u8))))
      : i64)))

;; The second read follows a store, and the loop's reads follow both.
(define (after-store [n : i64]) : i64
  (let
    [first : i64 (rd moving)]
    [i : i64 0]
    [s : i64 0]
    (set! moving (+ n 6))
    (while (< i n)
      (set! s (+ s (* (rd moving) (rd moving))))
      (+= i 1))
    (+ (* 1000 first) s)))

;; The guard reads the cell on every trip and the body writes it.
(define (guard-moves [n : i64]) : i64
  (let
    [i : i64 0]
    (set! seen n)
    (while (< i (rd seen))
      (when (= i 2) (set! seen 5))
      (+= i 1))
    i))

(define (add-limit [n : i64]) : i64
  (let
    [i : i64 0]
    [s : i64 0]
    (while (< i n)
      (when
        (< i (rd limit))
        (set! (array-ref table i) (+ (array-ref table i) (rd limit))))
      (+= s (array-ref table i))
      (+= i 1))
    s))

(define (main) : i64
  (let
    [n : i64 (io.arg-count)]
    [before : i64
      (+
        (+ (in-limit (+ n 2)) (in-limit (- n 2)))
        (+ (in-signed (+ n 2)) (in-copied (+ n 2))))]
    [added : i64 (add-limit (+ n 7))]
    (set-limits (- n 9) 2)
    (if (and
      (= before 3)
      (= added 16)
      (= (in-limit (- n 1)) 0)
      (= (in-signed n) 0)
      (= (in-copied n) 0)
      (= (low-byte) 344)
      (= (after-store (+ n 1)) 1128)
      (= (guard-moves (+ n 8)) 5))
      42
      1)))