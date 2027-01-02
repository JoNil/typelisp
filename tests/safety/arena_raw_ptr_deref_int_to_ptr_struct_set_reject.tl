;; #13361: writing an arena-allocated String through `(deref (int->ptr ...))`
;; struct-field assignment inside a callback must be rejected with E0205.
(import stdlib.string)

(defstruct Cell
  (text String))

(define cells : (Array Cell 2)
  (array (Cell "x") (Cell "x")))
(define tab : u64
  (unsafe
    (ptr->int (ptr-cast (__tl_array-data cells) : (Ptr u8)))))

(define (run [f : (-> i64 i64)]) : i64
  (with-arena z (f 1)))

(define (save [n : i64]) : i64
  (unsafe
    (set!
      (deref (int->ptr tab : (MutPtr Cell))).text
      (string.append "aaaaaaaa" "bbbbbbbb")))
  n)

(define (main) : i64
  (run save)
  (with-arena
    y
    (let
      [_t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? (array-ref cells 0).text "aaaaaaaabbbbbbbb")
        42
        7))))