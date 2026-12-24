;# Signals without SA_RESTART do not end a `BufReader`, a `BufWriter` or a print.
;#
;# A 5 ms timer interrupts a process that waits on an empty pipe until its forked
;# peer writes, or on a full one until the peer drains it. A raw call must fail
;# with EINTR first, which proves the signals arrive; the stdlib call after it
;# must finish the transfer. Returns 42.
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

;: One raw read or write on `fd`; true when a signal interrupted it.
(define (raw-interrupted? [fd : i64] [reading? : bool]) : bool
  (let
    [bytes : (__tl_dyn-array u8) (__tl_make-array u8 4096)]
    (unsafe
      (and
        (<
          (if reading?
            (io.platform-read fd (__tl_array-data bytes) 4096)
            (io.platform-write
              fd
              (ptr-cast (__tl_array-data bytes) : (Ptr u8))
              4096))
          0)
        (= (io.last-error-code) 4)))))

;: Make a pipe and return its descriptors, the write end in the high half.
(define (make-pipe) : i64
  (let
    [ends : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (unsafe
      (expect (= (syscall 293 (words-arg (& ends)) 0) 0) 15))
    (array-ref ends 0)))

;: Start a peer. It inherits the handler but no timer, so its sleeps are whole.
(define (fork-peer) : i64
  (let
    [peer : i64
      (unsafe
        (syscall 57))]
    (expect (>= peer 0) 16)
    peer))

(define (close-fd [fd : i64]) : unit
  (unsafe
    (expect (= (syscall 3 fd) 0) 9)))

;: Stop the timer and check that the peer succeeded.
(define (finish-peer [peer : i64]) : unit
  (let
    [status : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (set-timer 0)
    (unsafe
      (expect (= (syscall 61 peer (words-arg (& status)) 0 0) peer) 17))
    (expect (= (array-ref status 0) 0) 18)))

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

(define (read-run) : unit
  (let
    [ends : i64 (make-pipe)]
    [read-end : i64 (% ends 4294967296)]
    [write-end : i64 (/ ends 4294967296)]
    ;; This process holds the empty pipe's only write end, so nothing but a
    ;; signal can end the raw read.
    [_armed : unit
      (begin
        (set-timer 5000)
        (expect (raw-interrupted? read-end true) 10))]
    [peer : i64 (fork-peer)]
    (when
      (= peer 0)
      (sleep-ms 900)
      (unsafe
        (expect (= (io.write-string-fd-status write-end "late line\n") 0) 8))
      (io.platform-exit 0))
    ;; Only the peer can write now, so its death ends the input.
    (close-fd write-end)
    (interrupted-read read-end)
    (finish-peer peer)
    (close-fd read-end)))

;: Drain `read-end` to its end. The bytes other than the zeros that filled the
;: pipe must be `text`, once.
(define (drain [read-end : i64] [text : String]) : unit
  (let
    [bytes : (__tl_dyn-array u8) (__tl_make-array u8 4096)]
    [seen : i64 0]
    [got : i64 1]
    (while (> got 0)
      (unsafe
        (set! got (io.platform-read read-end (__tl_array-data bytes) 4096)))
      (let
        [i : i64 0]
        (while (< i got)
          (let
            [byte : i64 (cast (array-ref bytes i) : i64)]
            (when
              (!= byte 0)
              (expect (< seen (string.string-length (& text))) 19)
              (expect (= byte (cast (string.string-ref text seen) : i64)) 20)
              (set! seen (+ seen 1))))
          (set! i (+ i 1)))))
    (expect (= got 0) 21)
    (expect (= seen (string.string-length (& text))) 22)))

(define (buffered-write [write-end : i64]) : unit
  (match (io.file-open
    (format.format "/proc/self/fd/{}" write-end)
    (io.OpenWriteAppend))
    [(ErrIoFile _) (io.panic "buffered_io_eintr: open failed\n")]
    [(OkIoFile file)
      (let
        [out (buffered.file-writer file 4)]
        [text : String "0123456789"]
        (match (buffered.write (&mut out) (byte_buf.str-as-bytes (& text)))
          [(OkIoUnit) unit]
          [(ErrIoUnit _) (io.platform-exit 13)])
        (match (buffered.finish out)
          [(OkIoUnit) unit]
          [(ErrIoUnit _) (io.platform-exit 14)]))]))

;: Write to a full pipe through a `BufWriter`, or through `io.println` with the
;: pipe as stdout.
(define (write-run [printing? : bool]) : unit
  (let
    [ends : i64 (make-pipe)]
    [read-end : i64 (% ends 4294967296)]
    [write-end : i64 (/ ends 4294967296)]
    [full? : bool false]
    (set-timer 5000)
    ;; This process holds the pipe's only read end and does not read, so nothing
    ;; but a signal can end the raw write once the pipe is full.
    (while (not full?)
      (set! full? (raw-interrupted? write-end false)))
    (let
      [peer : i64 (fork-peer)]
      (when
        (= peer 0)
        (close-fd write-end)
        (sleep-ms 900)
        (drain
          read-end
          (if printing?
            "item 1 of 2\n"
            "0123456789"))
        (io.platform-exit 0))
      ;; Only the peer can read now, so its death ends the write.
      (close-fd read-end)
      (if printing?
        (begin
          (unsafe
            (expect (= (syscall 33 write-end 1) 1) 23))
          (io.println "item {} of {}" 1 2)
          (close-fd 1))
        (buffered-write write-end))
      (close-fd write-end)
      (finish-peer peer))))

(define (interrupted-run) : i64
  (install-handler)
  (read-run)
  (write-run false)
  (write-run true)
  42)

;: Windows has no signals to test; only the Linux row runs.
(define (main) : i64
  (cfg windows 42 (interrupted-run)))