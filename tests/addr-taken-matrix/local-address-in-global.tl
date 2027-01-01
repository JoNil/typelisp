;; A global keeps the address of a local, and only a pointer loaded from that
;; global reads the local later. The local's stack slot must stay its own: a tail
;; call must not reuse the frame, and no other local may share the slot.
;; Expected exit 118 at --opt-level 0, 1, 2 and s.
(defstruct Pair
  (a i64)
  (b i64))

(defstruct Holder
  (n i64)
  (p (MutPtr Pair)))

(define holder : Holder
  (Holder 0 (ptr-null : (MutPtr Pair))))

(define (read-in-own-frame [p : (MutPtr Pair)] [n : i64]) : i64
  (if (> n 1000)
    (read-in-own-frame p (- n 1))
    (let
      [pad : (Array i64 8) (array n n n n n n n n)]
      (+
        (* (array-ref pad (bit-and n 7)) 0)
        (unsafe
          (deref p).b)))))

(define (tail-call [n : i64])
  (:cold) : i64
  (let
    [x : Pair (Pair 3 n)]
    (set!
      holder.p
      (unsafe
        (ptr-addr-of x)))
    (set! x.b 11)
    (read-in-own-frame holder.p n)))

(define (shared-slot [n : i64])
  (:cold) : i64
  (let
    [x : Pair (Pair 3 n)]
    (set!
      holder.p
      (unsafe
        (ptr-addr-of x)))
    (set! x.b 12)
    (let
      [z : (Array i64 6) (array n n n n n n)]
      (set! (array-ref z (bit-and n 3)) 90)
      (let
        [t : i64 (+ (array-ref z 0) (array-ref z (bit-and n 3)))]
        (+
          t
          (unsafe
            (deref holder.p).b))))))

(define (main) : i64
  (+ (tail-call 5) (shared-slot 5)))