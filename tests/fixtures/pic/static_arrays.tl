;; Global arrays whose data holds several pointers each. verify-pic-relocations.sh
;; compiles this with --pic, applies the fixup table and calls pic_run, which
;; returns 42, or the number of the first check that read a wrong value.
(import stdlib.string)

(defstruct Entry
  (name String)
  (code i64))

(defstruct Tagged
  (tag u8)
  (name String)
  (count i32)
  (note String))

(define pair : (Array String 2)
  (array "left" "right"))
(define repeated : (Array String 4)
  (array "same" "other" "same" "left"))
(define with-empty : (Array String 3)
  (array "first" "" "last"))
(define entries : (Array Entry 3)
  (array (Entry "one" 11) (Entry "two" 22) (Entry "three" 33)))
(define tagged : (Array Tagged 2)
  (array (Tagged 7 "alpha" 100 "beta") (Tagged 9 "gamma" 200 "alpha")))
(define nested : (Array (Array String 2) 2)
  (array (array "n00" "n01") (array "n10" "n11")))
(define greeting : String
  "hello")

(define (double [n : i64])
  (:cold) : i64
  (* n 2))

(define callback : (-> i64 i64)
  double)

(define (text? [items : (& (Slice String))] [i : i64] [want : (& str)])
  (:cold) : bool
  (string.eq (& (array-ref items i)) want))

(define (entry? [i : i64] [name : (& str)] [code : i64])
  (:cold) : bool
  (and
    (string.eq (& (array-ref entries i).name) name)
    (= (array-ref entries i).code code)))

(define (tagged? [i : i64] [name : (& str)] [note : (& str)] [sum : i64])
  (:cold) : bool
  (and
    (string.eq (& (array-ref tagged i).name) name)
    (string.eq (& (array-ref tagged i).note) note)
    (=
      (+
        (cast (array-ref tagged i).tag : i64)
        (cast (array-ref tagged i).count : i64))
      sum)))

(define (nested? [i : i64] [j : i64] [want : (& str)])
  (:cold) : bool
  (string.eq (& (array-ref (array-ref nested i) j)) want))

(define (run)
  (:export-symbol "pic_run") : i64
  (cond
    [(not (and (text? (& pair) 0 "left") (text? (& pair) 1 "right"))) 1]
    [(not
        (and
          (text? (& repeated) 0 "same")
          (text? (& repeated) 1 "other")
          (text? (& repeated) 2 "same")
          (text? (& repeated) 3 "left")))
      2]
    [(not
        (and
          (text? (& with-empty) 0 "first")
          (text? (& with-empty) 1 "")
          (text? (& with-empty) 2 "last")))
      3]
    [(not (and (entry? 0 "one" 11) (entry? 1 "two" 22) (entry? 2 "three" 33)))
      4]
    [(not (and (tagged? 0 "alpha" "beta" 107) (tagged? 1 "gamma" "alpha" 209)))
      5]
    [(not
        (and
          (nested? 0 0 "n00")
          (nested? 0 1 "n01")
          (nested? 1 0 "n10")
          (nested? 1 1 "n11")))
      6]
    [(not (string.eq (& greeting) "hello")) 7]
    [(!= (callback 4) 8) 8]
    [else 42]))