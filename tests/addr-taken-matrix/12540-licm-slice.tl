;; #12540: as 12540-licm-length, for the length word of a slice in a local
;; struct. LICM gives a slice field no header kind, so this one never failed.
;; Expected exit 6 at --opt-level 0, 1, 2 and s.
(defstruct S
  (:lifetimes a)
  (n i64)
  (xs (& a (Slice i64))))

(define (f [xs : (& (Slice i64))]) : i64
  (let
    [v (S 0 xs)]
    [r : (MutPtr i64)
      (unsafe
        (ptr-cast (ptr-addr-of v.xs) : (MutPtr i64)))]
    [p : (MutPtr (MutPtr i64))
      (unsafe
        (ptr-addr-of r))]
    [i : i64 0]
    [s : i64 0]
    (while (< i 4)
      (unsafe
        (ptr-write! (ptr-offset (ptr-read p) 1) i))
      (set! s (+ s (array-length v.xs)))
      (set! i (+ i 1)))
    (+ s v.n)))

(define (main) : i64
  (let
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 9)]
    (f (slice-view (& xs) 0 9))))