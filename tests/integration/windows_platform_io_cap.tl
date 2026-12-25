(import stdlib.io)
(import stdlib.test)

(define (check-cap [count : i64] [expected : i32] [label : String]) : unit
  (test.assert-i32-eq (io.windows-io-chunk-count count) expected label))

(define (simulate-transfer
  [total : i64]
  [max-device-chunk : i64]
  [expected-chunks : i64]
  [label : String]) : unit
  (let
    [offset : i64 0]
    [chunks : i64 0]
    (while (< offset total)
      (let
        [req : i64 (cast (io.windows-io-chunk-count (- total offset)) : i64)]
        [got : i64
          (if (< req max-device-chunk)
            req
            max-device-chunk)]
        (test.assert-true (> req 0) "chunk request must be positive")
        (test.assert-true
          (<= req 1073741824)
          "chunk request must not exceed 1 GiB")
        (test.assert-true (> got 0) "chunk transfer must make progress")
        (set! offset (+ offset got))
        (set! chunks (+ chunks 1))))
    (test.assert-i64-eq offset total label)
    (test.assert-i64-eq chunks expected-chunks "chunk count")))

(define (main) : i64
  (let
    [i64-max : i64 9223372036854775807]
    [i64-min : i64 (- (- 0 i64-max) 1)]
    (check-cap 0 (cast 0 : i32) "cap 0")
    (check-cap 1 (cast 1 : i32) "cap 1")
    (check-cap 1073741824 (cast 1073741824 : i32) "cap 1 GiB")
    (check-cap 1073741825 (cast 1073741824 : i32) "cap 1 GiB + 1")
    (check-cap 2147483647 (cast 1073741824 : i32) "cap i32 max")
    (check-cap 2147483648 (cast 1073741824 : i32) "cap 2 GiB")
    (check-cap 4294967296 (cast 1073741824 : i32) "cap 4 GiB")
    (check-cap 4294967297 (cast 1073741824 : i32) "cap 4 GiB + 1")
    (check-cap i64-max (cast 1073741824 : i32) "cap i64 max")
    (check-cap -1 (cast 0 : i32) "cap -1")
    (check-cap -1073741824 (cast 0 : i32) "cap -1 GiB")
    (check-cap -2147483648 (cast 0 : i32) "cap -2 GiB")
    (check-cap -4294967296 (cast 0 : i32) "cap -4 GiB")
    (check-cap i64-min (cast 0 : i32) "cap i64 min")
    ;; Multi-GiB loops must advance through positive capped chunks to exact total.
    (simulate-transfer 1073741825 1073741824 2 "loop 1 GiB + 1")
    (simulate-transfer 2147483648 1073741824 2 "loop 2 GiB")
    (simulate-transfer 4294967296 1073741824 4 "loop 4 GiB")
    (simulate-transfer 4294967297 1073741824 5 "loop 4 GiB + 1")
    (simulate-transfer 4294967296 536870912 8 "loop 4 GiB short chunks")
    (simulate-transfer 4294967297 1000000000 5 "loop 4 GiB + 1 partial chunks")
    ;; Negative counts fail with EINVAL (22) without calling ReadFile/WriteFile.
    (let
      [buf : (__tl_dyn-array u8) (__tl_make-array u8 1)]
      [rfd : i64
        (cfg
          windows
          -1
          (let
            [devnull : String "/dev/null"]
            [path-bytes : (__tl_dyn-array u8) (io.c-string (& devnull))]
            (unsafe
              (io.platform-open
                (io.array-const-ptr path-bytes)
                (io.open-read-flags)
                0))))]
      [wfd : i64
        (cfg
          windows
          -1
          (let
            [devnull : String "/dev/null"]
            [path-bytes : (__tl_dyn-array u8) (io.c-string (& devnull))]
            (unsafe
              (io.platform-open
                (io.array-const-ptr path-bytes)
                (io.open-write-truncate-flags)
                0))))]
      (io.set-error-code 0)
      (test.assert-i64-eq
        (unsafe
          (io.platform-read rfd (io.array-ptr buf) -1))
        -1
        "platform-read rejects -1")
      (test.assert-true
        (cfg
          windows
          (= (io.last-error-code) 22)
          (or (= (io.last-error-code) 22) (= (io.last-error-code) 14)))
        "platform-read -1 sets EINVAL on Windows (EINVAL/EFAULT on Linux)")
      (io.set-error-code 0)
      (test.assert-i64-eq
        (unsafe
          (io.platform-read rfd (io.array-ptr buf) -4294967296))
        -1
        "platform-read rejects -4 GiB")
      (test.assert-true
        (cfg
          windows
          (= (io.last-error-code) 22)
          (or (= (io.last-error-code) 22) (= (io.last-error-code) 14)))
        "platform-read -4 GiB sets EINVAL on Windows (EINVAL/EFAULT on Linux)")
      (io.set-error-code 0)
      (test.assert-i64-eq
        (unsafe
          (io.platform-write wfd (io.array-const-ptr buf) -1))
        -1
        "platform-write rejects -1")
      (test.assert-true
        (cfg
          windows
          (= (io.last-error-code) 22)
          (or (= (io.last-error-code) 22) (= (io.last-error-code) 14)))
        "platform-write -1 sets EINVAL on Windows (EINVAL/EFAULT on Linux)")
      (io.set-error-code 0)
      (test.assert-i64-eq
        (unsafe
          (io.platform-write wfd (io.array-const-ptr buf) -4294967296))
        -1
        "platform-write rejects -4 GiB")
      (test.assert-true
        (cfg
          windows
          (= (io.last-error-code) 22)
          (or (= (io.last-error-code) 22) (= (io.last-error-code) 14)))
        "platform-write -4 GiB sets EINVAL on Windows (EINVAL/EFAULT on Linux)")
      (cfg
        windows
        unit
        (begin
          (unsafe
            (io.platform-close rfd))
          (unsafe
            (io.platform-close wfd))))))
  42)