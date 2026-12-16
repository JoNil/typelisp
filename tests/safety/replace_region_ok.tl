;; #11916: what replace! takes out of a field that no arena scope allocated may
;; leave the scope.
(import stdlib.arena)
(import stdlib.string)

(defstruct W
  (v String)
  (n i64))

(define g : String
  "")
(define gw : W
  (W "ef" 2))

(define (take [w : (&mut W)]) : String
  (with-arena
    z
    (begin
      (set! g (replace! w.v "taken"))
      (string.string-length g)))
  (replace! w.v "again"))

(define (main) : i64
  (let
    [t (W (string.append "ab" "cd") 1)]
    (with-arena
      z
      (begin
        (set! g (replace! t.v "lit"))
        unit))
    (with-arena
      z
      (let
        [u (W (string.append "ij" "kl") 3)]
        [old (replace! u.v "lit")]
        (set! t.n (string.string-length old))))
    (let
      [k (W (string.append "mn" "op") 4)]
      [r (take (&mut k))]
      [s (take (&mut gw))]
      (-
        (+
          (string.string-length g)
          (+ t.n (+ (string.string-length r) (string.string-length s))))
        16))))