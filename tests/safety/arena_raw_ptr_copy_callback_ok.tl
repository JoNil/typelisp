;; Copy/scalar neighbor for #13361: a callback storing an i64 through an
;; `int->ptr` raw pointer inside `with-arena` stores no arena allocation.
(import stdlib.string)

(define cells : (Array i64 2)
  (array 0 0))
(define tab : u64
  (unsafe
    (ptr->int (ptr-cast (__tl_array-data cells) : (Ptr u8)))))

(define (run [f : (-> i64 i64)]) : i64
  (with-arena z (f 42)))

(define (save [n : i64]) : i64
  (let
    [tmp : String (string.append "temp-" "value")]
    (unsafe
      (ptr-write! (int->ptr tab : (MutPtr i64)) n))
    (string.string-length (& tmp))))

(define (main) : i64
  (run save)
  (array-ref cells 0))