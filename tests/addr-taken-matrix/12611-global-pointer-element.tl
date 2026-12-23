;; #12611: `gp` points at an element of the array `a`. Load CSE read `gp` as the
;; name of an object of its own, so the store in `a` left the word it had read
;; through `gp`.
;; Expected exit 39 at --opt-level 0, 1, 2 and s (opt2 and s exited 33).
(define gp : (MutPtr i64)
  (unsafe
    (int->ptr (cast 0 : u64) : (MutPtr i64))))

(define (setup [a : (& (__tl_dyn-array i64))])
  (:cold) : unit
  (set!
    gp
    (unsafe
      (ptr-cast (__tl_array-data (deref a)) : (MutPtr i64)))))

(define (f [a : (&mut (__tl_dyn-array i64))]) : i64
  (let
    [x : i64
      (unsafe
        (ptr-read (ptr-offset gp 1)))]
    (set! (array-ref a 1) 9)
    (+
      (* 10 x)
      (unsafe
        (ptr-read (ptr-offset gp 1))))))

(define (main) : i64
  (let
    [a : (__tl_dyn-array i64) (__tl_make-array i64 6)]
    (set! (array-ref a 1) 3)
    (setup (& a))
    (f (&mut a))))