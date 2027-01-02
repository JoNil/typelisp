;; #13361: a lambda capturing a local `(MutPtr String)` pointing outside
;; `with-arena` must be rejected with E0205 when passed to a scoped runner.
(import stdlib.string)

(defstruct Cell
  (text String))

(define (run [f : (-> i64 i64)]) : i64
  (with-arena z (f 1)))

(define (main) : i64
  (let
    [c (Cell "k")]
    [p : (MutPtr String)
      (unsafe
        (ptr-addr-of c.text))]
    (run
      (lambda ([n : i64]) : i64
        (unsafe
          (ptr-write! p (string.append "aaaaaaaa" "bbbbbbbb")))
        n))
    (with-arena
      y
      (let
        [_t (string.append "XXXXXXXX" "YYYYYYYY")]
        (if (string.string=? c.text "aaaaaaaabbbbbbbb")
          42
          7)))))