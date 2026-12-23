;; #12540: the global `gp` holds a raw pointer to the local `v`. LICM took the
;; word behind it for storage of the global, which no store in a local changes.
;; Expected exit 59 at --opt-level 0, 1, 2 and s (opt2 exited 80).
(defstruct V
  (n i64)
  (m i64)
  (d (__tl_dyn-array i64))
  (e (__tl_dyn-array i64)))

(define gp : (MutPtr i64)
  (unsafe
    (int->ptr (cast 0 : u64) : (MutPtr i64))))

(define (f [k : i64]) : i64
  (let
    [v : V (V 1 2 (__tl_make-array i64 4) (__tl_make-array i64 6))]
    [i : i64 0]
    [s : i64 0]
    (set!
      gp
      (unsafe
        (ptr-addr-of v.n)))
    (while (< i k)
      (set!
        s
        (+
          (* s 3)
          (unsafe
            (ptr-read (ptr-offset gp 1)))))
      (set! v.m i)
      (set! i (+ i 1)))
    (+ s (- v.n v.n))))

(define (main) : i64
  (f 4))