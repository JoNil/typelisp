;; #11675: a local binding hides the import alias, and only in its scope. A
;; module value of that name gives only the fields the module has no item for.
(import stdlib.arena)
(import stdlib.string)
(import holders as h)
(import holders)

(defstruct Calls
  (Named (-> String i64 i64))
  (own (-> String i64 i64)))

(define (size [text : String] [n : i64]) : i64
  (+ n (string.string-length text)))

(define holders : Calls
  (Calls size size))

(define (by-let [a : arena.Arena]) : i64
  (let
    [text (in-arena a (string.append "x" "y"))]
    [h (Calls size size)]
    (h.Named text 4)))

(define (by-match [a : arena.Arena]) : i64
  (let
    [text (in-arena a (string.append "x" "y"))]
    (match (Calls size size)
      [h (h.Named text 4)])))

;; `own` is the field, 4 and the length 2. `Named` is the module's constructor:
;; as the field it would be a number, and has no `n`.
(define (by-module-value [a : arena.Arena]) : i64
  (let
    [text (in-arena a (string.append "x" "y"))]
    [made (holders.Named (string.append "x" "y") 7)]
    (+ made.n (holders.own text 4))))

(define (after-scope [a : arena.Arena]) : i64
  (in-arena
    a
    (let
      [n
        (let
          [h (Calls size size)]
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