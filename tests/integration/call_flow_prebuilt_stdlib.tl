;; #11653: an arena ends after calls of stdlib functions, which have no body to
;; scan when the stdlib is prebuilt: their interface rows say what they keep.
(import stdlib.arena)
(import stdlib.format as format)
(import stdlib.hashmap)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)
(import (hashmap.hashmap i64 i64) as counts)

(defstruct Holder
  (a arena.Arena)
  (words strings.Vec))

(define (add! [h : (&mut Holder)] [n : i64]) : unit
  (in-arena h.a (strings.push-ref! (&mut h.words) (string.int->string n))))

;; A stdlib function calls the writer it is given in a struct: which functions
;; that can be, only this program knows. This one keeps nothing.
(define written : i64
  0)

(define (count-text [_c : i64] [text : String]) : i64
  (set! written (+ written (string.string-length text)))
  0)

(define (write-through [o : arena.Arena]) : unit
  (let
    [f (in-arena o (format.formatter-writer 0 count-text))]
    (in-arena
      o
      (format.formatter-write-string! (&mut f) (string.append "ab" "cd")))))

(define (main) : i64
  (let
    [o (arena.make)]
    [same? (arena.eq? o o)]
    [h (Holder (arena.current) (strings.new))]
    [map (in-arena o (counts.with-capacity 4))]
    [text (in-arena o (string.append "ab" "cd"))]
    [copy (string.copy (& text))]
    [n (string.string-length (& text))]
    (counts.insert-ref! (&mut map) 1 30)
    (write-through o)
    (add! (&mut h) 7)
    (let
      [found (counts.get-value-or (& map) 1 0)]
      (arena.destroy-safe! o)
      (if (and same? (string.eq (& copy) "abcd"))
        (+ found n (* 4 (strings.len (& h.words))) written)
        1))))