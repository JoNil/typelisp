(import stdlib.vector)
(import stdlib.byte_buf)
(import stdlib.io)
(import stdlib.string)

(define (record-cleanup [_value : i64]) : unit
  unit)

(defstruct Token
  (:cleanup cleanup-token)
  (value i64 (:cleanup record-cleanup)))

(import (vector.vector Token) as tokens)

(define (main) : i64
  (let
    [kind : String
      (byte_buf.to-string (io.stdin-read-buffer (io.stdin-read-line)))]
    (with
      ([v (tokens.new) tokens.cleanup-vec])
      (tokens.push-ref! (&mut v) (Token 1))
      (cond
        [(string.eq (& kind) "negative") (set! v.len -1)]
        [(string.eq (& kind) "maximum") (set! v.len 9223372036854775807)]
        [(string.eq (& kind) "slots")
          (set! v.len 2)
          (unsafe
            (ptr-write! (ptr-offset (ptr-addr-of v.len) -1) 2))]
        ;; The bitmap is sealed (#12562), so only a raw write can give it a
        ;; false length, which is the word before `len`.
        [(string.eq (& kind) "live")
          (unsafe
            (ptr-write! (ptr-offset (ptr-addr-of v.len) -1) 0))]
        [else unit])
      (tokens.set-ref! (&mut v) 0 (Token 42))
      42)))