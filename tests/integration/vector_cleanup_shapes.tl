;; #11384: growing a cleanup-owning Vec moves elements of every size whole,
;; and cleans each up exactly once. The sizes cover a word that is only part
;; used (1, 3, 12), whole words (8, 24), a large element and an empty one.
(import stdlib.vector)

(define cleaned : i64
  0)
(define checksum : i64
  0)

(define (note! [value : i64]) : unit
  (set! cleaned (+ cleaned 1))
  (set! checksum (+ checksum value)))

(define (note-byte! [value : u8]) : unit
  (note! (cast value : i64)))

(define (note-word! [value : i32]) : unit
  (note! (cast value : i64)))

(define (note-unit! [_value : unit]) : unit
  (note! 1))

(defstruct Size0
  (:cleanup drop0)
  (mark unit (:cleanup note-unit!)))

(defstruct Size1
  (:cleanup drop1)
  (value u8 (:cleanup note-byte!)))

(defstruct Size3
  (:cleanup drop3)
  (value u8 (:cleanup note-byte!))
  (b u8)
  (c u8))

(defstruct Size8
  (:cleanup drop8)
  (value i64 (:cleanup note!)))

(defstruct Size12
  (:cleanup drop12)
  (value i32 (:cleanup note-word!))
  (b i32)
  (c i32))

(defstruct Size24
  (:cleanup drop24)
  (value i64 (:cleanup note!))
  (b (Box i64))
  (c u8))

(defstruct Size72
  (:cleanup drop72)
  (value i64 (:cleanup note!))
  (rest (Array i64 8)))

(import (vector.vector Size0) as v0)
(import (vector.vector Size1) as v1)
(import (vector.vector Size3) as v3)
(import (vector.vector Size8) as v8)
(import (vector.vector Size12) as v12)
(import (vector.vector Size24) as v24)
(import (vector.vector Size72) as v72)

(define (byte [i : i64]) : u8
  (cast (bit-and i 127) : u8))

(define (word [i : i64]) : i32
  (cast i : i32))

(define count : i64
  200)

;; `cleaned` and `checksum` must have grown by exactly one Vec's contents.
(define (drained? [want : i64]) : bool
  (let
    [ok : bool (and (= cleaned count) (= checksum want))]
    (set! cleaned 0)
    (set! checksum 0)
    ok))

(define (byte-sum) : i64
  (let
    [sum : i64 0]
    [i : i64 0]
    (while (< i count)
      (set! sum (+ sum (bit-and i 127)))
      (set! i (+ i 1)))
    sum))

(define (size0-ok?) : bool
  (let
    [v : v0.Vec (v0.new)]
    [i : i64 0]
    (while (< i count)
      (v0.push! v (Size0 unit))
      (set! i (+ i 1)))
    (let
      [held : bool (= (array-length (v0.slots (& v))) count)]
      (v0.cleanup-vec v)
      (and held (drained? count)))))

(define (size1-ok?) : bool
  (let
    [v : v1.Vec (v1.new)]
    [i : i64 0]
    [same : bool true]
    (while (< i count)
      (v1.push! v (Size1 (byte i)))
      (set! i (+ i 1)))
    (set! i 0)
    (while (< i count)
      (unless
        (= (array-ref (v1.slots (& v)) i).value (byte i))
        (set! same false))
      (set! i (+ i 1)))
    (v1.cleanup-vec v)
    (and same (drained? (byte-sum)))))

(define (size3-ok?) : bool
  (let
    [v : v3.Vec (v3.new)]
    [i : i64 0]
    [same : bool true]
    (while (< i count)
      (v3.push! v (Size3 (byte i) (byte (+ i 1)) (byte (+ i 2))))
      (set! i (+ i 1)))
    (set! i 0)
    (while (< i count)
      (unless
        (and
          (= (array-ref (v3.slots (& v)) i).value (byte i))
          (= (array-ref (v3.slots (& v)) i).b (byte (+ i 1)))
          (= (array-ref (v3.slots (& v)) i).c (byte (+ i 2))))
        (set! same false))
      (set! i (+ i 1)))
    (v3.cleanup-vec v)
    (and same (drained? (byte-sum)))))

(define (size8-ok?) : bool
  (let
    [v : v8.Vec (v8.new)]
    [i : i64 0]
    (while (< i count)
      (v8.push! v (Size8 i))
      (set! i (+ i 1)))
    (v8.cleanup-vec v)
    (drained? 19900)))

(define (size12-ok?) : bool
  (let
    [v : v12.Vec (v12.new)]
    [i : i64 0]
    [same : bool true]
    (while (< i count)
      (v12.push! v (Size12 (word i) (word (* i 3)) (word (- 0 i))))
      (set! i (+ i 1)))
    (set! i 0)
    (while (< i count)
      (unless
        (and
          (= (array-ref (v12.slots (& v)) i).value (word i))
          (= (array-ref (v12.slots (& v)) i).b (word (* i 3)))
          (= (array-ref (v12.slots (& v)) i).c (word (- 0 i))))
        (set! same false))
      (set! i (+ i 1)))
    (v12.cleanup-vec v)
    (and same (drained? 19900))))

(define (size24-ok?) : bool
  (let
    [v : v24.Vec (v24.new)]
    [i : i64 0]
    [same : bool true]
    (while (< i count)
      (v24.push! v (Size24 i (box (* i 7)) (byte i)))
      (set! i (+ i 1)))
    (set! i 0)
    (while (< i count)
      (unless
        (and
          (= (deref (array-ref (v24.slots (& v)) i).b) (* i 7))
          (= (array-ref (v24.slots (& v)) i).c (byte i)))
        (set! same false))
      (set! i (+ i 1)))
    (v24.cleanup-vec v)
    (and same (drained? 19900))))

(define (size72-ok?) : bool
  (let
    [v : v72.Vec (v72.new)]
    [i : i64 0]
    [same : bool true]
    (while (< i count)
      (v72.push! v (Size72 i (array i 1 2 3 4 5 6 (* i 9))))
      (set! i (+ i 1)))
    (set! i 0)
    (while (< i count)
      (unless
        (and
          (= (array-ref (array-ref (v72.slots (& v)) i).rest 0) i)
          (= (array-ref (array-ref (v72.slots (& v)) i).rest 7) (* i 9)))
        (set! same false))
      (set! i (+ i 1)))
    (v72.cleanup-vec v)
    (and same (drained? 19900))))

(define (main) : i64
  (cond
    [(not (= (comptime (size-of (type Size0))) 0)) 1]
    [(not (= (comptime (size-of (type Size3))) 3)) 2]
    [(not (= (comptime (size-of (type Size12))) 12)) 3]
    [(not (size0-ok?)) 10]
    [(not (size1-ok?)) 11]
    [(not (size3-ok?)) 13]
    [(not (size8-ok?)) 18]
    [(not (size12-ok?)) 22]
    [(not (size24-ok?)) 34]
    [(not (size72-ok?)) 82]
    [else 42]))