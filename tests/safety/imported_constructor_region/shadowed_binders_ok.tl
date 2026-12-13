;; #11675: every kind of binding hides the import alias, and only in its scope.
(import stdlib.arena)
(import stdlib.string)
(import holders as h)
(import holders)

(defstruct Calls
  (Named (-> String i64 i64))
  (n i64))

(define (size [text : String] [n : i64]) : i64
  (+ n (string.string-length text)))

(define holders : Calls
  (Calls size 1))

(define (by-let [a : arena.Arena]) : i64
  (let
    [text (in-arena a (string.append "x" "y"))]
    [h (Calls size 1)]
    (h.Named text 4)))

(define (by-match [a : arena.Arena]) : i64
  (let
    [text (in-arena a (string.append "x" "y"))]
    (match (Calls size 1)
      [h (h.Named text 4)])))

(define (by-module-value [a : arena.Arena]) : i64
  (let
    [text (in-arena a (string.append "x" "y"))]
    (holders.Named text 4)))

(define (after-scope [a : arena.Arena]) : i64
  (in-arena
    a
    (let
      [n
        (let
          [h (Calls size 1)]
          (h.Named "xy" 4))]
      [made (h.Named (string.append "x" "y") n)]
      (+ made.n (string.string-length made.text)))))

(define (main) : i64
  (let
    [a : arena.Arena (arena.make)]
    [n : i64
      (+ (+ (by-let a) (by-match a)) (+ (by-module-value a) (after-scope a)))]
    (arena.destroy-safe! a)
    n))