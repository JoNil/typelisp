;; An imported name is an atomic operation or runtime helper only when its
;; declaration is. Returns 42, or the number of the first wrong call.
(import stdlib.atomic)
(import ubuf.*)
(import real)
(import mystdlib.runtime)

(define (main) : i64
  (let
    [items (atomic.i64-buffer 8)]
    [out : (Array i64 8) (make-array i64 8)]
    [word : i64 42]
    [p : (MutPtr i64)
      (unsafe
        (ptr-cast (ptr-addr-of word) : (MutPtr i64)))]
    (real.fill (& items) 8)
    (cond
      [(!=
          (unsafe
            (atomic-i64-load (& items) 1))
          701)
        1]
      [(!= (atomic.atomic-i64-load (& items) 1) 10) 2]
      [(!= (real.sum (& items) (&mut out) 8) 280) 3]
      [(!= (atomic-i32-load 30 9) 39) 4]
      [(!= (runtime.atomic-i64-load-ptr p) 47) 5]
      [else 42])))