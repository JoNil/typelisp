;; #12540: as 12540-frame-data-word, but the loop puts a one-element array in the
;; place of the first one. The check of the second trip has to see its length.
;; Expected exit 134, an index out of bounds, at --opt-level 0, 1, 2 and s.
(defstruct V
  (n i64)
  (d (__tl_dyn-array i64))
  (e (__tl_dyn-array i64)))

(define (keep [p : (MutPtr (MutPtr i64))])
  (:cold) : i64
  (unsafe
    (ptr-read (ptr-offset (ptr-read p) 1))))

(define (f [k : i64]) : i64
  (let
    [v : V (V 0 (__tl_make-array i64 8) (__tl_make-array i64 1))]
    [pd : (MutPtr (__tl_dyn-array i64))
      (unsafe
        (ptr-addr-of v.d))]
    [pe : (MutPtr (__tl_dyn-array i64))
      (unsafe
        (ptr-addr-of v.e))]
    [i : i64 0]
    [s : i64 0]
    [r (&mut v.d)]
    [p
      (unsafe
        (ptr-cast (ptr-addr-of r) : (MutPtr (MutPtr i64))))]
    [z (keep p)]
    [r2 r]
    (while (< i k)
      (set! s (+ s (+ 1 (array-ref r2 i))))
      (unsafe
        (ptr-write! pd (ptr-read pe)))
      (set! i (+ i 1)))
    (+ s (- z 8))))

(define (main) : i64
  (f 4))