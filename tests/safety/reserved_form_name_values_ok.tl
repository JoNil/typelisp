;; Plain values and fields may take a built-in form's name, `init` is an
;; ordinary call, and modules export a qualified `set!`.
(import stdlib.byte_buf)

(define return : i64
  40)

(defstruct Ops
  (neg (-> i64 i64)))

(define (init [value : i64]) : i64
  (+ value 1))

(define (pick [neg : bool] [box : i64]) : i64
  (if neg
    (- 0 box)
    box))

(define (main) : i64
  (let
    [begin : i64 1]
    [ops : Ops (Ops init)]
    [buf : byte_buf.ByteBuf
      (byte_buf.set!
        (byte_buf.push (byte_buf.with-capacity 1) (cast 0 : u8))
        0
        (cast 50 : u8))]
    (match begin
      [type
        (+
          (+ return (pick false (ops.neg 7)))
          (+ (cast (byte_buf.get buf 0 (cast 0 : u8)) : i64) type))])))