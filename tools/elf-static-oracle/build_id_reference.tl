(import stdlib.byte_buf)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)

(define (print-lane
  [data : (& byte_buf.ByteBuf)]
  [prime : u64]
  [factor : u64]
  [rotation : i64]) : unit
  (let
    [h prime]
    [at : i64 0]
    (while (< at data.len)
      (let
        [word : u64 0]
        (for [j (iterator.range 0 8)]
          (when
            (< (+ at j) data.len)
            (+= word (shl (cast (byte_buf.ref data (+ at j)) : u64) (* 8 j)))))
        (+= h (* word factor))
        (set! h (* prime (bit-or (shr h (- 64 rotation)) (shl h rotation)))))
      (+= at 8))
    (set! h (bit-xor h (cast data.len : u64)))
    (set! h (* (bit-xor h (shr h 33)) (cast -4417276706812531889 : u64)))
    (set! h (* (bit-xor h (shr h 29)) (cast 1609587929392839161 : u64)))
    (set! h (bit-xor h (shr h 32)))
    (for [i (iterator.range 0 8)]
      (io.print "{:02x}" (cast (bit-and h 255) : i64))
      (set! h (shr h 8)))))

(define (main) : unit
  (let
    [data (io.read-file (string.copy (io.arg 1)))]
    [a (cast -7046029288634856825 : u64)]
    [b (cast -4417276706812531889 : u64)]
    [c (cast 1609587929392839161 : u64)]
    [d (cast -8796714831421723037 : u64)]
    (print-lane (& data) a b 31)
    (print-lane (& data) b c 27)
    (print-lane (& data) c d 23)
    (print-lane (& data) d a 11)
    (io.print "\n")))