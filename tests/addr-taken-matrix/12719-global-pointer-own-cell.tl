;; A store changes the global pointer `gp` itself, through a pointer to a
;; one-field struct laid over its cell. Load CSE kept the word behind `gp`.
;; Expected exit 35 at --opt-level 0, 1, 2 and s (opt2 and s exited 33).
(defstruct W
  (p (MutPtr i32)))

(define gp : (MutPtr i32)
  (ptr-null : (MutPtr i32)))
(define ga : i32
  3)
(define gb : i32
  5)

(define (f [r : (MutPtr W)] [q : (MutPtr i32)])
  (:cold) : i64
  (let
    [x : i32
      (unsafe
        (ptr-read (ptr-offset gp 0)))]
    (unsafe
      (set! (deref r).p q))
    (+
      (* 10 (cast x : i64))
      (cast
        (unsafe
          (ptr-read (ptr-offset gp 0)))
        : i64))))

(define (main) : i64
  (unsafe
    (begin
      (set! gp (ptr-addr-of ga))
      (f (ptr-cast (ptr-addr-of gp) : (MutPtr W)) (ptr-addr-of gb)))))