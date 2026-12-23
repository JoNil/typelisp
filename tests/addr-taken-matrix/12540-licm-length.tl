;; #12540: `p` is the address of `r`, which points at the header of `v.d`. LICM
;; took the pointer read back through `p` for the array's element buffer, so it
;; moved the length load out of the loop past the store that changes it.
;; Expected exit 6 at --opt-level 0, 1, 2 and s (opt2 and opts exited 36).
(defstruct V
  (n i64)
  (d (__tl_dyn-array i64)))

(define (f [v : (&mut V)]) : i64
  (let
    [r (&mut v.d)]
    [i : i64 0]
    [s : i64 0]
    [p
      (unsafe
        (ptr-cast (ptr-addr-of r) : (Ptr (MutPtr i64))))]
    (while (< i 4)
      (unsafe
        (ptr-write! (ptr-offset (ptr-read p) 1) i))
      (set! s (+ s (array-length v.d)))
      (set! i (+ i 1)))
    s))

(define (main) : i64
  (let
    [v : V (V 0 (__tl_make-array i64 9))]
    (f (&mut v))))