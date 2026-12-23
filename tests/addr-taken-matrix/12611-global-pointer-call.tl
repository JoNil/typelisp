;; #12611: like 12611-global-pointer-element, but a call stores the element.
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

(define (put [a : (&mut (__tl_dyn-array i64))] [k : i64])
  (:cold) : unit
  (set! (array-ref a 1) k))

(define (f [a : (&mut (__tl_dyn-array i64))]) : i64
  (let
    [x : i64
      (unsafe
        (ptr-read (ptr-offset gp 1)))]
    (put a 9)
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