;# Exit when a standard-stream write fails. argv: <macro> <form> <mode>.
;# macro is print, println, eprint or eprintln; form is literal or format.
;# mode closed closes the stream's descriptor or handle. Mode epipe points it
;# at a pipe whose read end is closed, with SIGPIPE ignored on Linux (#11214).
;# Each run writes a known prefix, breaks the stream and calls the macro again,
;# which must terminate before anything else is written.
;#
;# macro buffered runs `BufWriter` instead: form cleanup, finish or stderr
;# breaks the stream under unwritten bytes, and form seen gets the error from a
;# write before cleanup. Forms order, exit and limit break no stream; limit
;# makes Linux accept only part of a write.
(import stdlib.byte_buf)
(import stdlib.format)
(import stdlib.io)
(import stdlib.io.buffered)
(import stdlib.string)

(cfg
  windows
  (unsafe
    (extern (fixture-win-get-std-handle [id : i32]) : i64 (:symbol "GetStdHandle"))))

;; SetStdHandle is outside the internal PE linker's import set, so it is
;; resolved at run time from kernel32.
(cfg
  windows
  (unsafe
    (extern (fixture-win-load-library [name : (Ptr u8)]) : i64 (:symbol "LoadLibraryA"))))

(cfg
  windows
  (unsafe
    (extern (fixture-win-get-proc-address [module : i64] [name : (Ptr u8)]) : (CFunc
      unsafe-nullable
      (-> i32 i64 i32)) (:symbol "GetProcAddress"))))

(cfg
  windows
  (unsafe
    (extern (fixture-win-close-handle [handle : i64]) : i32 (:symbol "CloseHandle"))))

(cfg
  windows
  (unsafe
    (extern (fixture-win-create-pipe
      [read-end : (MutPtr i64)]
      [write-end : (MutPtr i64)]
      [security : i64]
      [size : i32]) : i32 (:symbol "CreatePipe"))))

;: Call kernel32 SetStdHandle through its run-time entry; returns its BOOL.
(cfg
  windows
  (define (fixture-win-set-std-handle [id : i32] [handle : i64]) : i32
    (let
      [module-name : (__tl_dyn-array u8) (io.c-string "kernel32.dll")]
      [entry-name : (__tl_dyn-array u8) (io.c-string "SetStdHandle")]
      [module : i64
        (let
          [name : (Ptr u8) (io.array-const-ptr module-name)]
          (unsafe
            (fixture-win-load-library name)))]
      (when (= module 0) (io.panic "io_std_write_fail: LoadLibraryA failed\n"))
      (let
        [entry : (CFunc unsafe-nullable (-> i32 i64 i32))
          (unsafe
            (fixture-win-get-proc-address
              module
              (io.array-const-ptr entry-name)))]
        (when
          (ptr-null? entry)
          (io.panic "io_std_write_fail: SetStdHandle unavailable\n"))
        (let
          [set-std-handle : (CFunc unsafe-non-null (-> i32 i64 i32))
            (c-fn-check entry)]
          (unsafe
            (set-std-handle id handle)))))))

;: Map argv macro names to 0 print, 1 println, 2 eprint, 3 eprintln.
(define (macro-id [name : (& name str)]) : i64
  (cond
    [(string.eq name "print") 0]
    [(string.eq name "println") 1]
    [(string.eq name "eprint") 2]
    [(string.eq name "eprintln") 3]
    [else (io.panic "io_std_write_fail: unknown macro\n")]))

;: Write the prefix that must reach the stream before it breaks.
(define (emit-prefix [macro : i64]) : unit
  (cond
    [(= macro 0)
      (io.print "a")
      (io.print "b={}" 2)]
    [(= macro 1)
      (io.println "a")
      (io.println "b={}" 2)]
    [(= macro 2)
      (io.eprint "a")
      (io.eprint "b={}" 2)]
    [else
      (io.eprintln "a")
      (io.eprintln "b={}" 2)]))

;: Call the macro once more after the stream broke.
(define (emit-lost [macro : i64] [format? : bool]) : unit
  (if format?
    (cond
      [(= macro 0) (io.print "lost={}" 3)]
      [(= macro 1) (io.println "lost={}" 3)]
      [(= macro 2) (io.eprint "lost={}" 3)]
      [else (io.eprintln "lost={}" 3)])
    (cond
      [(= macro 0) (io.print "lost")]
      [(= macro 1) (io.println "lost")]
      [(= macro 2) (io.eprint "lost")]
      [else (io.eprintln "lost")])))

;: Set the Linux SIGPIPE action to SIG_IGN and unblock it.
(define (linux-ignore-sigpipe) : unit
  (let
    [action : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    [mask : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (set! (array-ref action 0) 1)
    (set! (array-ref mask 0) 4096)
    (unsafe
      (let
        [action-arg : i64
          (io.linux-ptr-arg (ptr-cast (__tl_array-data action) : (Ptr u8)))]
        [mask-arg : i64
          (io.linux-ptr-arg (ptr-cast (__tl_array-data mask) : (Ptr u8)))]
        (when
          (or
            (!= (syscall 13 13 action-arg 0 8) 0)
            (!= (syscall 14 1 mask-arg 0 8) 0))
          (io.panic "io_std_write_fail: rt_sigaction failed\n"))))))

;: Replace Linux descriptor `fd` with the write end of a reader-less pipe.
(define (linux-break-with-pipe [fd : i64]) : unit
  (let
    [ends : (__tl_dyn-array i32) (__tl_make-array i32 2)]
    (unsafe
      (let
        [ends-arg : i64
          (io.linux-ptr-arg (ptr-cast (__tl_array-data ends) : (Ptr u8)))]
        (when
          (!= (syscall 293 ends-arg 524288) 0)
          (io.panic "io_std_write_fail: pipe2 failed\n"))
        (let
          [read-end : i64 (cast (array-ref ends 0) : i64)]
          [write-end : i64 (cast (array-ref ends 1) : i64)]
          (when
            (or
              (!= (syscall 3 read-end) 0)
              (!= (syscall 33 write-end fd) fd)
              (!= (syscall 3 write-end) 0))
            (io.panic "io_std_write_fail: pipe setup failed\n")))))))

;: Break descriptor `fd` (1 or 2) according to `mode`.
(define (break-stream [fd : i64] [mode : (& mode str)]) : unit
  (cfg
    windows
    (let
      [id : i32
        (if (= fd 1)
          (cast -11 : i32)
          (cast -12 : i32))]
      (if (string.eq mode "closed")
        (when
          (=
            (let
              [handle : i64
                (unsafe
                  (fixture-win-get-std-handle id))]
              (unsafe
                (fixture-win-close-handle handle)))
            (cast 0 : i32))
          (io.panic "io_std_write_fail: CloseHandle failed\n"))
        (let
          [ends : (__tl_dyn-array i64) (__tl_make-array i64 2)]
          (when
            (or
              (=
                (unsafe
                  (fixture-win-create-pipe
                    (ptr-cast (__tl_array-data ends) : (MutPtr i64))
                    (ptr-cast
                      (ptr-offset (__tl_array-data ends) 1)
                      : (MutPtr i64))
                    0
                    (cast 0 : i32)))
                (cast 0 : i32))
              (=
                (let
                  [handle : i64 (array-ref ends 0)]
                  (unsafe
                    (fixture-win-close-handle handle)))
                (cast 0 : i32))
              (=
                (fixture-win-set-std-handle id (array-ref ends 1))
                (cast 0 : i32)))
            (io.panic "io_std_write_fail: pipe setup failed\n")))))
    (cond
      [(string.eq mode "closed")
        (when
          (!=
            (unsafe
              (syscall 3 fd))
            0)
          (io.panic "io_std_write_fail: close failed\n"))]
      [else
        (linux-ignore-sigpipe)
        (linux-break-with-pipe fd)])))

;: Message of a writer result, or "" for success.
(define (write-message [result : io.ResultIoUnit]) : String
  (match result
    [(OkIoUnit) ""]
    [(ErrIoUnit error) (io.error-message error)]))

(define (buffer-text! [out : (&mut out buffered.BufWriter)] [text : (& str)]) : String
  (write-message (buffered.write out (byte_buf.str-as-bytes text))))

;: Report a received error the way a program would: one line and status 1.
(define (reported [message : (& str)]) : i64
  (when (string.eq message "") (io.panic "io_std_write_fail: no error\n"))
  (io.eprintln "reported")
  1)

;: Limit files this process writes to `bytes` and ignore SIGXFSZ.
(define (linux-limit-files [bytes : i64]) : unit
  (let
    [action : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    [limit : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (set! (array-ref action 0) 1)
    (set! (array-ref limit 0) bytes)
    (set! (array-ref limit 1) bytes)
    (unsafe
      (when
        (or
          (!=
            (syscall
              13
              25
              (io.linux-ptr-arg (ptr-cast (__tl_array-data action) : (Ptr u8)))
              0
              8)
            0)
          (!=
            (syscall
              160
              1
              (io.linux-ptr-arg (ptr-cast (__tl_array-data limit) : (Ptr u8))))
            0))
        (io.panic "io_std_write_fail: setrlimit failed\n")))))

;: The host accepts 10 of 16 bytes, then fails the retry for the rest.
(define (buffered-limit) : i64
  (let
    [path : String "target/io-std-write-fail-limit.tmp"]
    (linux-limit-files 10)
    (match (io.file-open path (io.OpenWriteTruncate))
      [(ErrIoFile _) (io.panic "io_std_write_fail: open failed\n")]
      [(OkIoFile file)
        (let
          [out (buffered.file-writer file 64)]
          [_held : String (buffer-text! (&mut out) "0123456789abcdef")]
          [message : String (write-message (buffered.finish out))]
          [kept : String (byte_buf.to-string (io.read-file path))]
          (unless
            (string.eq (& kept) "0123456789")
            (io.panic "io_std_write_fail: partial write lost\n"))
          (reported (& message)))])))

(define (buffered-case [form : (& form str)] [mode : (& mode str)]) : i64
  (when
    (string.eq form "limit")
    (return
      (cfg
        windows
        (io.panic "io_std_write_fail: limit is Linux only\n")
        (buffered-limit))))
  (let
    [stderr? : bool (string.eq form "stderr")]
    [out
      (if stderr?
        (buffered.stderr-writer 4)
        (buffered.stdout-writer 4))]
    [_held : String (buffer-text! (&mut out) "ab")]
    (when
      (string.eq form "order")
      (io.println "direct")
      (let
        [_line (format.writeln! out "")]
        [_flushed : String (write-message (buffered.flush (&mut out)))]
        (io.println "later")
        (buffered.cleanup-buf-writer out)
        (return 0)))
    (let
      [_flushed : String (write-message (buffered.flush (&mut out)))]
      [_lost : String (buffer-text! (&mut out) "cd")]
      (cond [(string.eq form "exit") (io.platform-exit 3)] [else unit])
      (break-stream
        (if stderr?
          2
          1)
        mode)
      (cond
        [(string.eq form "finish")
          (let
            [message : String (write-message (buffered.finish out))]
            (reported (& message)))]
        [(string.eq form "seen")
          (let
            [first : String (buffer-text! (&mut out) "ef")]
            [again : String (buffer-text! (&mut out) "g")]
            (unless
              (string.eq (& first) (& again))
              (io.panic "io_std_write_fail: error changed\n"))
            (match (format.write! out "h")
              [(FormatOk) (io.panic "io_std_write_fail: format succeeded\n")]
              [(FormatErr _) unit])
            (buffered.cleanup-buf-writer out)
            (reported (& first)))]
        [else
          (buffered.cleanup-buf-writer out)
          0]))))

(define (main) : i64
  (let
    [macro-name : String (io.arg 1)]
    [form : String (io.arg 2)]
    [mode : String (io.arg 3)]
    [_buffered : unit
      (when
        (string.eq (& macro-name) "buffered")
        (return (buffered-case (& form) (& mode))))]
    [macro : i64 (macro-id (& macro-name))]
    [fd : i64
      (if (< macro 2)
        1
        2)]
    (emit-prefix macro)
    ;; The other stream stays writable: one line before, none after.
    (if (= fd 1)
      (io.eprintln "witness")
      (io.println "witness"))
    (break-stream fd (& mode))
    (emit-lost macro (string.eq (& form) "format"))
    (if (= fd 1)
      (io.eprintln "unreachable")
      (io.println "unreachable"))
    1))