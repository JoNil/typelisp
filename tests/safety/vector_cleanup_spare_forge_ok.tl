;; A cleanup-owning Vec keeps its unused words in the opaque `spare` array
;; (#11384, #12562). Whatever a raw write leaves there, a push gives no byte two
;; owners: arrays are moved, swapped, shortened and overwritten through `Raw`.
;; Each token has its own id, so shared bytes show up as a wrong id, and a lost
;; or repeated cleanup as a count other than one.
(import stdlib.vector)

(define seen : (Array i64 512)
  (make-array i64 512))
(define next-id : i64
  0)

(define (note! [id : i32]) : unit
  (set! (array-ref seen (cast id : i64)) (+ (array-ref seen (cast id : i64)) 1)))

;; Half a word, so the last word of an odd run is only partly used.
(defstruct Token
  (:cleanup drop-token)
  (id i32 (:cleanup note!)))

(import (vector.vector Token) as tokens)

;; The layout of `tokens.Vec`.
(defstruct Raw
  (slots (__tl_dyn-array Token))
  (live (__tl_dyn-array bool))
  (len i64)
  (capacity i64)
  (spare (__tl_dyn-array u64)))

(unsafe
  (define (raw [v : (&mut tokens.Vec)]) : (MutPtr Raw)
    (unsafe
      (ptr-read (ptr-cast (ptr-addr-of v) : (Ptr (MutPtr Raw)))))))

;; Replaces the spare words of `v`, returning the old ones.
(define (swap-spare! [v : (&mut tokens.Vec)] [words : (__tl_dyn-array u64)]) : (__tl_dyn-array
    u64)
  (unsafe
    (let
      [p : (MutPtr Raw) (raw v)]
      [old : (__tl_dyn-array u64) (deref p).spare]
      (set! (deref p).spare words)
      old)))

(define (set-live! [v : (&mut tokens.Vec)] [live : (__tl_dyn-array bool)]) : unit
  (unsafe
    (set! (deref (raw v)).live live)))

(define (fresh) : Token
  (let
    [id : i64 next-id]
    (set! next-id (+ id 1))
    (Token (cast id : i32))))

(define (fill! [v : (&mut tokens.Vec)] [n : i64]) : unit
  (let
    [i : i64 0]
    (while (< i n)
      (tokens.push-ref! v (fresh))
      (set! i (+ i 1)))))

;; Do the slots from `at` hold the ids from `first` on?
(define (holds? [v : (& tokens.Vec)] [at : i64] [first : i64] [n : i64]) : bool
  (let
    [i : i64 0]
    [ok : bool (>= (array-length (tokens.slots v)) (+ at n))]
    (while (and ok (< i n))
      (unless
        (= (cast (array-ref (tokens.slots v) (+ at i)).id : i64) (+ first i))
        (set! ok false))
      (set! i (+ i 1)))
    ok))

;; Was every token made since the last call cleaned up exactly once?
(define (settled?) : bool
  (let
    [i : i64 0]
    [ok : bool true]
    (while (< i 512)
      (unless
        (=
          (array-ref seen i)
          (if (< i next-id)
            1
            0))
        (set! ok false))
      (set! (array-ref seen i) 0)
      (set! i (+ i 1)))
    (set! next-id 0)
    ok))

(define (scribble! [words : (&mut (__tl_dyn-array u64))]) : unit
  (let
    [i : i64 0]
    (while (< i (array-length words))
      (set! (array-ref words i) (cast -1 : u64))
      (set! i (+ i 1)))))

;; Move the elements and their liveness from `from` into the empty `to`. The
;; `spare` that follows them stays behind in `from`.
(define (move-elements! [to : (&mut tokens.Vec)] [from : (&mut tokens.Vec)]) : unit
  (let
    [target : (MutPtr Raw)
      (unsafe
        (raw to))]
    [source : (MutPtr Raw)
      (unsafe
        (raw from))]
    (unsafe
      (set! (deref target).slots (deref source).slots)
      (set! (deref target).live (deref source).live)
      (set! (deref source).slots (__tl_make-array))
      (set! (deref source).live (__tl_make-array bool 0)))
    (set! to.len from.len)
    (set! from.len 0)))

;; The holder of a taken `spare` overwrites it; the vector no longer uses it.
(define (steal-spare-ok? [n : i64]) : bool
  (let
    [v : tokens.Vec (tokens.new)]
    (fill! (&mut v) n)
    (let
      [mine : (__tl_dyn-array u64)
        (swap-spare! (&mut v) (__tl_make-array u64 0))]
      (fill! (&mut v) 1)
      (scribble! (&mut mine))
      (fill! (&mut v) 20)
      (scribble! (&mut mine)))
    (let
      [ok : bool (holds? (& v) 0 0 (+ n 21))]
      (tokens.cleanup-vec v)
      (and ok (settled?)))))

;; `slots` moves to another vector while its `spare` stays: both vectors and
;; the moved array itself then grow.
(define (move-slots-ok? [n : i64]) : bool
  (let
    [a : tokens.Vec (tokens.new)]
    [b : tokens.Vec (tokens.new)]
    (fill! (&mut a) n)
    (move-elements! (&mut b) (&mut a))
    ;; Grow the taken array on its own, as raw storage.
    (unsafe
      (let
        [all : Raw (ptr-read (raw (&mut b)))]
        (__tl_array-push! all.slots (fresh))
        (ptr-write! (raw (&mut b)) all))
      (tokens.push-live! (&mut b) n)
      (let
        [spare : (__tl_dyn-array u64) (deref (raw (&mut a))).spare]
        (scribble! (&mut spare))))
    (fill! (&mut a) 5)
    (fill! (&mut b) 5)
    (fill! (&mut a) 30)
    (fill! (&mut b) 30)
    (let
      [ok : bool
        (and
          (holds? (& b) 0 0 (+ n 1))
          (holds? (& a) 0 (+ n 1) 5)
          (holds? (& b) (+ n 1) (+ n 6) 5)
          (holds? (& a) 5 (+ n 11) 30)
          (holds? (& b) (+ n 6) (+ n 41) 30))]
      (tokens.cleanup-vec a)
      (tokens.cleanup-vec b)
      (and ok (settled?)))))

;; `spare` catches up with the elements it follows, or is swapped away.
(define (move-spare-ok? [n : i64]) : bool
  (let
    [a : tokens.Vec (tokens.new)]
    [b : tokens.Vec (tokens.new)]
    (fill! (&mut a) n)
    (move-elements! (&mut b) (&mut a))
    (swap-spare! (&mut b) (swap-spare! (&mut a) (__tl_make-array u64 0)))
    (fill! (&mut b) 6)
    (fill! (&mut a) 6)
    (let
      [own (swap-spare! (&mut a) (__tl_make-array u64 9))]
      [other (swap-spare! (&mut b) own)]
      [_nine (swap-spare! (&mut a) other)]
      unit)
    (fill! (&mut a) 25)
    (fill! (&mut b) 25)
    (let
      [ok : bool
        (and
          (holds? (& b) 0 0 (+ n 6))
          (holds? (& a) 0 (+ n 6) 6)
          (holds? (& a) 6 (+ n 12) 25)
          (holds? (& b) (+ n 6) (+ n 37) 25))]
      (tokens.cleanup-vec a)
      (tokens.cleanup-vec b)
      (and ok (settled?)))))

;; Foreign spares, short and long liveness maps, and forged numbers between
;; pushes. A replaced map forgets its tokens, so only the ids are checked.
(define (forged-between-pushes-ok?) : bool
  (let
    [v : tokens.Vec (tokens.new)]
    [i : i64 0]
    (while (< i 60)
      (fill! (&mut v) 1)
      (when
        (= (% i 7) 3)
        (let
          [_old (swap-spare! (&mut v) (__tl_make-array u64 64))]
          unit))
      (when (= (% i 5) 2) (set-live! (&mut v) (__tl_make-array bool (% i 11))))
      (when (= (% i 13) 4) (set-live! (&mut v) (__tl_make-array bool 200)))
      (set! v.capacity (- 0 i))
      (set! i (+ i 1)))
    (let
      [ok : bool (holds? (& v) 0 0 60)]
      [i : i64 0]
      (tokens.cleanup-vec v)
      (while (< i 512)
        (when (> (array-ref seen i) 1) (set! ok false))
        (set! (array-ref seen i) 0)
        (set! i (+ i 1)))
      (set! next-id 0)
      ok)))

(define (main) : i64
  (let
    [n : i64 1]
    [failed : i64 0]
    ;; Every fill level of a block, and so every alignment of `spare`.
    (while (and (= failed 0) (< n 40))
      (cond
        [(not (steal-spare-ok? n)) (set! failed 1)]
        [(not (move-slots-ok? n)) (set! failed 2)]
        [(not (move-spare-ok? n)) (set! failed 3)]
        [else unit])
      (set! n (+ n 1)))
    (cond
      [(!= failed 0) failed]
      [(not (forged-between-pushes-ok?)) 4]
      [else 42])))