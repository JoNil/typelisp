;; #12540: as 12540-licm-length, but the store through `p` replaces the data
;; pointer of `v.d`, so the array has other elements on every second trip.
;; Expected exit 110 at --opt-level 0, 1, 2 and s.
(defstruct V
  (d (__tl_dyn-array i64))
  (e (__tl_dyn-array i64)))

(define (f [v : (&mut V)]) : i64
  (let
    [r (&mut v.d)]
    [q (&mut v.e)]
    [i : i64 0]
    [s : i64 0]
    [p
      (unsafe
        (ptr-cast (ptr-addr-of r) : (Ptr (MutPtr (MutPtr i64)))))]
    [pq
      (unsafe
        (ptr-cast (ptr-addr-of q) : (Ptr (MutPtr (MutPtr i64)))))]
    [d
      (unsafe
        (ptr-read (ptr-read p)))]
    [e
      (unsafe
        (ptr-read (ptr-read pq)))]
    (while (< i 4)
      (unsafe
        (ptr-write!
          (ptr-read p)
          (if (= (% i 2) 0)
            e
            d)))
      (set! s (+ s (array-ref v.d 0)))
      (set! i (+ i 1)))
    s))

(define (main) : i64
  (let
    [v : V (V (__tl_make-array i64 4) (__tl_make-array i64 4))]
    (set! (array-ref v.d 0) 5)
    (set! (array-ref v.e 0) 50)
    (f (&mut v))))