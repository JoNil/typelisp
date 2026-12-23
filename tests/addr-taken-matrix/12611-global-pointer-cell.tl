;; #12611: `gp` points at the global `gi`. Load CSE kept the word read through
;; `gp` over a store in `gi`.
;; Expected exit 79 at --opt-level 0, 1, 2 and s (opt2 and s exited 77).
(define gp : (MutPtr i64)
  (unsafe
    (int->ptr (cast 0 : u64) : (MutPtr i64))))
(define gi : i64
  7)

(define (setup)
  (:cold) : unit
  (set!
    gp
    (unsafe
      (ptr-addr-of gi))))

(define (f [k : i64]) : i64
  (let
    [x : i64
      (unsafe
        (ptr-read (ptr-offset gp 0)))]
    (set! gi k)
    (+
      (* 10 x)
      (unsafe
        (ptr-read (ptr-offset gp 0))))))

(define (main) : i64
  (begin
    (setup)
    (f 9)))