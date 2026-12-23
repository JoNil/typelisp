;# Signals without SA_RESTART do not end a `BufReader`.
;#
;# A 5 ms timer interrupts a process that waits on a pipe until its forked peer
;# writes. A raw read must fail with EINTR first, which proves the signals
;# arrive; the buffered read after it must return the line. Returns 42.
(import stdlib.byte_buf)
(import stdlib.format)
(import stdlib.io)
(import stdlib.io.buffered)
(import stdlib.string)

;: Address of a private word buffer as a syscall argument.
(unsafe
  (define (words-arg [words : (& (__tl_dyn-array i64))]) : i64
    (unsafe
      (io.linux-ptr-arg (ptr-cast (__tl_array-data (deref words)) : (Ptr u8))))))

;: End the process with `code` unless `passed?`.
(define (expect [passed? : bool] [code : i64]) : unit
  (unless passed? (io.platform-exit code)))

;: Interrupt this process every `micros` microseconds; 0 stops the timer.
(define (set-timer [micros : i64]) : unit
  (let
    [timer : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    (set! (array-ref timer 1) micros)
    (set! (array-ref timer 3) micros)
    (unsafe
      (expect (= (syscall 38 0 (words-arg (& timer)) 0) 0) 2))))

;: Handle SIGALRM without SA_RESTART. The kernel needs a handler and a restorer
;: address: `ret`, then `mov eax, 15; syscall` (rt_sigreturn).
(define (install-handler) : unit
  (let
    [action : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    (unsafe
      (let
        [page : i64 (syscall 9 0 4096 3 34 -1 0)]
        (expect (> page 0) 3)
        ;; c3 | b8 0f 00 00 00 | 0f 05, little-endian.
        (ptr-write!
          (int->ptr (cast page : u64) : (MutPtr i64))
          364510094841329859)
        (expect (= (syscall 10 page 4096 5) 0) 4)
        (set! (array-ref action 0) page)
        ;; SA_RESTORER alone.
        (set! (array-ref action 1) 67108864)
        (set! (array-ref action 2) (+ page 1))
        (expect (= (syscall 13 14 (words-arg (& action)) 0 8) 0) 5)))))

;: Sleep `ms` milliseconds, below 1000.
(define (sleep-ms [ms : i64]) : unit
  (let
    [time : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (set! (array-ref time 1) (* ms 1000000))
    (unsafe
      (expect (= (syscall 35 (words-arg (& time)) 0) 0) 6))))

;: One raw read on `fd`; true when a signal interrupted it.
(define (raw-interrupted? [fd : i64]) : bool
  (let
    [bytes : (__tl_dyn-array u8) (__tl_make-array u8 64)]
    (unsafe
      (and
        (< (io.platform-read fd (__tl_array-data bytes) 64) 0)
        (= (io.last-error-code) 4)))))

(define (interrupted-read [read-end : i64]) : unit
  (match (io.file-open
    (format.format "/proc/self/fd/{}" read-end)
    (io.OpenRead))
    [(ErrIoFile _) (io.panic "buffered_io_eintr: open failed\n")]
    [(OkIoFile file)
      (let
        [in (buffered.file-reader file 64)]
        (match (buffered.read-line (&mut in))
          [(OkIoRead got)
            (expect (string.eq (byte_buf.to-string got.bytes) "late line") 11)]
          [(ErrIoRead error)
            (io.eprintln "{}" (io.error-message error))
            (io.platform-exit 12)])
        (buffered.cleanup-buf-reader in))]))

(define (interrupted-run) : i64
  (let
    [ends : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    [status : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (unsafe
      (expect (= (syscall 293 (words-arg (& ends)) 0) 0) 15)
      (let
        [read-end : i64 (% (array-ref ends 0) 4294967296)]
        [write-end : i64 (/ (array-ref ends 0) 4294967296)]
        ;; This process holds the empty pipe's only write end, so nothing but a
        ;; signal can end the raw read.
        [_armed : unit
          (begin
            (install-handler)
            (set-timer 5000)
            (expect (raw-interrupted? read-end) 10))]
        ;; The peer inherits the handler but no timer, so its sleep is whole.
        [peer : i64 (syscall 57)]
        (expect (>= peer 0) 16)
        (when
          (= peer 0)
          (sleep-ms 900)
          (expect (= (io.write-string-fd-status write-end "late line\n") 0) 8)
          (io.platform-exit 0))
        ;; Only the peer can write now, so its death ends the input.
        (expect (= (syscall 3 write-end) 0) 9)
        (interrupted-read read-end)
        (set-timer 0)
        (expect (= (syscall 61 peer (words-arg (& status)) 0 0) peer) 17)
        (expect (= (array-ref status 0) 0) 18)))
    42))

;: Windows has no signals to test; only the Linux row runs.
(define (main) : i64
  (cfg windows 42 (interrupted-run)))