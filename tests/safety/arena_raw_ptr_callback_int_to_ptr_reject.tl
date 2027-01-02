;; #13361: a callback writing an arena-allocated String through an opaque
;; `int->ptr` raw pointer inside `with-arena` must be rejected with E0205.
(import stdlib.string)

(define cells : (Array String 2)
  (array "x" "x"))
(define tab : u64
  (unsafe
    (ptr->int (ptr-cast (__tl_array-data cells) : (Ptr u8)))))

(define (run [f : (-> i64 i64)]) : i64
  (with-arena z (f 1)))

(define (save [n : i64]) : i64
  (unsafe
    (ptr-write!
      (int->ptr tab : (MutPtr String))
      (string.append "aaaaaaaa" "bbbbbbbb")))
  n)

(define (main) : i64
  (run save)
  (with-arena
    y
    (let
      [_t (string.append "XXXXXXXX" "YYYYYYYY")]
      (if (string.string=? (array-ref cells 0) "aaaaaaaabbbbbbbb")
        42
        7))))