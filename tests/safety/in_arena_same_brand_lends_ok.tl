;; An (in k String) parameter tied to a reference lifetime accepts a
;; view. An arena owner parameter with brand k would require ownership.
(import stdlib.arena)
(import stdlib.string)

(defstruct Wrapped
  (text String))

(define (get [input : (& k Wrapped)]) : (in k String)
  input.text)

(define (length-of [_input : (& k Wrapped)] [value : (in k String)]) : i64
  (string.string-length (& value)))

(define (caller [scratch : (& s (arena.Arena owner))] [w : (& owner Wrapped)]) : i64
  (in-arena
    scratch
    (let
      [t w.text]
      (+ (length-of w (get w)) (length-of w t)))))

(define (main) : i64
  (let
    [a (arena.make)]
    (in-arena
      a
      (let
        [w (Wrapped (string.copy "x"))]
        (+ 40 (caller (& a) (& w)))))))