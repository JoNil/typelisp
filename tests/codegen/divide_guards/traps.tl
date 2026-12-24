;; The divides of `divides.tl` that trap. The arguments are the form, the
;; dividend, the divisor and the trip that divides first: the trips before it,
;; and its own, print their number.
(import divides as d)
(import stdlib.io)
(import stdlib.string)

(define (main) : i64
  (let
    [form : String (io.arg 1)]
    [x : i64 (string.>int (io.arg 2))]
    [y : i64 (string.>int (io.arg 3))]
    [at : i64 (string.>int (io.arg 4))]
    [sum : i64
      (cond
        [(string.eq form "i8") (d.i8-from (cast x : i8) (cast y : i8) at 4)]
        [(string.eq form "i16") (d.i16-from (cast x : i16) (cast y : i16) at 4)]
        [(string.eq form "i32") (d.i32-from (cast x : i32) (cast y : i32) at 4)]
        [(string.eq form "i64") (d.i64-from x y at 4)]
        [(string.eq form "u8") (d.u8-from (cast x : u8) (cast y : u8) at 4)]
        [(string.eq form "u16") (d.u16-from (cast x : u16) (cast y : u16) at 4)]
        [(string.eq form "u32") (d.u32-from (cast x : u32) (cast y : u32) at 4)]
        [(string.eq form "u64") (d.u64-from (cast x : u64) (cast y : u64) at 4)]
        [(string.eq form "256:u8") (d.u8-by-256 (cast x : u8) (= y 1) 4)]
        [(string.eq form "255:i8") (d.i8-by-255 (cast x : i8) (= y 1) 4)]
        [(string.eq form "65535:i16")
          (d.i16-rest-by-65535 (cast x : i16) (= y 1) 4)]
        [else
          ;; Rows that leave the source: a stride the rectangle guard refuses.
          (let
            [src : (Array i64 64) (make-array i64 64)]
            [out : (Array i64 64) (make-array i64 64)]
            (d.add-rows (&mut out) (& src) x y at)
            (array-ref out 0))])]
    (io.println " {}" sum)
    0))