;; The Linux adapter obtains its syscall buffer through this unsafe function,
;; which is no function value even inside `unsafe`.
(import stdlib.byte_buf)

(define (main) : i64
  (let
    [_data : (-> (&mut source bytes) (MutPtr u8))
      (unsafe
        byte_buf.bytes-mut-data)]
    0))