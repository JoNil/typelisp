;# Explicit buffered I/O over the standard output streams and file handles.
;#
;# `BufWriter` collects writes to stdout, stderr or a write-mode file and hands
;# them to the host one full buffer at a time. `BufReader` reads a file or
;# standard input by lines or byte counts, one host read per buffer. Every
;# `stdin-reader` shares `stdlib.io`'s single locked 64 KiB stdin buffer with
;# `io.stdin-read-line`, `io.stdin-read-bytes` and `io.stdin-at-eof?`, so two
;# readers alive at once or mixed with `io.stdin-*` never lose buffered bytes;
;# each call runs atomically under the stdin lock, dropping a reader leaves
;# unread bytes intact and stdin open, and permanent EOF is shared. `finish` a
;# writer to see its last error; otherwise pass either to its cleanup function.
;#
;# ```typelisp
;# ;; doctest-stdout: literal:item 0 of 2\nitem 1 of 2\n
;# (import stdlib.format)
;# (import stdlib.io)
;# (import stdlib.io.buffered)
;#
;# (define (main) : i64
;#   (let
;#     [out (buffered.stdout-writer buffered.default-capacity)]
;#     [i : i64 0]
;#     (while (< i 2)
;#       (with-arena line
;#         (let
;#           [_line (format.writeln! out "item {} of {}" i 2)]
;#           (set! i (+ i 1)))))
;#     (match (buffered.finish out)
;#       [(OkIoUnit) 0]
;#       [(ErrIoUnit _) 1])))
;# ```
;#
;# The buffer never grows. Rendering an operand such as an integer allocates a
;# few bytes in the active arena, as `io.println` does, so a long loop should
;# format each line inside its own `with-arena`. A writer created outside that
;# arena stays valid in it.
;#
;# Only a full buffer, `flush`, `finish` and cleanup write to the host. A plain
;# process exit, a panic or an abort drops what a `BufWriter` still holds.
;# `io.println` does not flush it either: `flush` first to keep the order.
(import stdlib.arena)
(import stdlib.byte_buf)
(import stdlib.format_writer_core)
(import stdlib.io)
(import stdlib.io_core)
(import stdlib.str_cat)
(import stdlib.string)

;: Buffer size in bytes for ordinary use.
(define default-capacity : i64
  8192)

;: One buffer and the stream behind it, stored in the arena it owns. Live bytes
;: are `start..end`; a writer keeps `start` at 0.
(defstruct Buffer
  (:opaque)
  (home i64)
  (data (MutPtr u8))
  (capacity i64)
  (start i64)
  (end i64)
  ;; First host error, or 0. The call that hit it returned it.
  (status i64)
  ;; Standard stream descriptor, used when `file-token` is 0.
  (fd i64)
  (file-token i64)
  ;; Formatter registry token that may still name this buffer, or 0.
  (format-token i64))

;: Allocate a buffer in a fresh arena, so no caller arena can reclaim it. A
;: capacity below 1 selects the default, and one above 1 GiB is cut to that.
(unsafe
  (define (buffer-new [fd : i64] [file-token : i64] [capacity : i64]) : (MutPtr
      Buffer)
    (unsafe
      (let
        [size : i64
          (cond
            [(and (= fd 0) (= file-token 0)) 0]
            [(< capacity 1) default-capacity]
            [(> capacity 1073741824) 1073741824]
            [else capacity])]
        [home : i64 (arena.tl_arena_make_small)]
        [previous : i64 (arena.tl_arena_current)]
        ;; lint-allow: raw-arena-op -- the fresh arena is private to this buffer.
        [_entered : unit (arena.tl_arena_set home)]
        [bytes : (__tl_dyn-array u8) (__tl_make-array u8 size)]
        [cell : (__tl_dyn-array Buffer) (__tl_make-array Buffer 1)]
        ;; lint-allow: raw-arena-op -- restores the arena that was active above.
        [_left : unit (arena.tl_arena_set previous)]
        (set!
          (array-ref cell 0)
          (Buffer home (__tl_array-data bytes) size 0 0 0 fd file-token 0))
        (__tl_array-data cell)))))

;: Take the open file out of a consumed handle.
(define (take-file [handle : io.FileHandle]) : i64
  (let
    [token : i64 handle.token]
    (set! handle.token 0)
    (io.cleanup-file-handle handle)
    token))

;: Withdraw the formatter token before other code changes the buffer. At most
;: one token names a buffer, so a callback a hook retained can neither run
;: beside another write nor reach a released buffer.
(unsafe
  (define (revoke-format-token! [buffer : (MutPtr Buffer)]) : unit
    (unsafe
      (when
        (!= (deref buffer).format-token 0)
        (format_writer_core.format-writer-unregister
          (deref buffer).format-token)
        (set! (deref buffer).format-token 0)))))

;: Close the file, free the buffer and return the host close status.
(unsafe
  (define (buffer-release! [buffer : (MutPtr Buffer)]) : i64
    (unsafe
      (let
        [status : i64
          (if (= (deref buffer).file-token 0)
            0
            (io.file-close-status (deref buffer).file-token))]
        ;; lint-allow: raw-arena-op -- the consumed owner held the only pointer.
        (arena.tl_arena_destroy (deref buffer).home)
        status))))

;: Refill the buffer from its file, or write its bytes out, while the file's
;: table slot is pinned. Records a failure in `status` and leaves no live bytes
;: except those a read delivered.
(unsafe
  (define (host-io! [buffer : (MutPtr Buffer)] [reading? : bool]) : unit
    (unsafe
      (let
        [token : i64 (deref buffer).file-token]
        [slot : i64 (io_core.io-file-token-slot token)]
        [pinned? : bool (io_core.io-file-acquire! token)]
        [fd : i64
          (cond
            [(= token 0) (deref buffer).fd]
            ;; Mode 0 is `OpenRead`.
            [(and
                pinned?
                (=
                  reading?
                  (=
                    (io_core.io-file-i64-ref (io_core.io-file-modes-ptr) slot)
                    0)))
              (io_core.io-file-i64-ref (io_core.io-file-fds-ptr) slot)]
            [else -1])]
        [count : i64 0]
        ;; Read again while a signal interrupts the call before any byte arrives.
        (while (and
          reading?
          (>= fd 0)
          (begin
            (set!
              count
              (io.platform-read fd (deref buffer).data (deref buffer).capacity))
            (< count 0))
          (cfg windows false (= (io.last-error-code) io.io-status-interrupted)))
          unit)
        (set!
          (deref buffer).status
          (cond
            [(< fd 0) io.io-status-unsupported]
            [(< count 0) (io.last-error-code)]
            [reading? 0]
            [else
              (io.write-all-fd-status
                fd
                (ptr-cast (deref buffer).data : (Ptr u8))
                (deref buffer).end)]))
        (when pinned? (io_core.io-file-set-state! slot io_core.io-file-open))
        (set! (deref buffer).start 0)
        (when (< count 0) (set! count 0))
        (set! (deref buffer).end count)))))

;: Write out the buffered bytes and return the writer's first error, or 0.
(unsafe
  (define (drain! [buffer : (MutPtr Buffer)]) : i64
    (unsafe
      (when
        (and (= (deref buffer).status 0) (> (deref buffer).end 0))
        (host-io! buffer false))
      (deref buffer).status)))

;: Append `count` bytes, writing out each buffer that fills.
(unsafe
  (define (push! [buffer : (MutPtr Buffer)] [src : (Ptr u8)] [count : i64]) : i64
    (unsafe
      (let
        [offset : i64 0]
        (while (and (< offset count) (= (deref buffer).status 0))
          (let
            [end : i64 (deref buffer).end]
            [room : i64 (- (deref buffer).capacity end)]
            [left : i64 (- count offset)]
            [size : i64
              (if (< left room)
                left
                room)]
            (string.str-copy-bytes-into
              (ptr-offset src offset)
              (deref buffer).data
              end
              size)
            (set! (deref buffer).end (+ end size))
            (set! offset (+ offset size))
            (when (= size room) (host-io! buffer false))))
        (deref buffer).status))))

;: Map a writer status to the public result.
(define (write-result [status : i64]) : io.ResultIoUnit
  (cond
    [(= status 0) (io.OkIoUnit)]
    [(= status io.io-status-unsupported)
      (io.ErrIoUnit (io.IoUnsupported (io.file-write-unsupported-message)))]
    [else (io.ErrIoUnit (io.error-from-label "buffered write" status))]))

;: Scope-end cleanup of a writer. An error some call already returned is not
;: reported again. One found here was seen by nobody, so it ends the process.
(unsafe
  (define (writer-cleanup [buffer : (MutPtr Buffer)]) : unit
    (unsafe
      (when
        (not (ptr-null? buffer))
        (revoke-format-token! buffer)
        (let
          [seen? : bool (!= (deref buffer).status 0)]
          [written : i64 (drain! buffer)]
          [closed : i64 (buffer-release! buffer)]
          [status : i64
            (if (= written 0)
              closed
              written)]
          (when
            (and (not seen?) (!= status 0))
            (match (write-result status)
              [(ErrIoUnit error)
                (let
                  [text : String
                    (str_cat.str-cat
                      (io.error-message error)
                      ": output lost in BufWriter cleanup\n")]
                  (io.print-error (& text)))]
              [(OkIoUnit) unit])
            (io.platform-exit 134)))))))

;: Scope-end cleanup of a reader: close the file and free the buffer.
(unsafe
  (define (reader-cleanup [buffer : (MutPtr Buffer)]) : unit
    (unsafe
      (let
        [_status : i64 (buffer-release! buffer)]
        unit))))

;: Move-only buffered writer to stdout, stderr or a file it owns.
;:
;: Its cleanup writes out the buffer and closes the file. When that fails and
;: no earlier call returned an error, it prints the error to stderr and exits
;: with status 134, like a failed `io.println`. After an error that a write,
;: `flush` or `format.write!` returned, it only closes and frees.
(defstruct BufWriter
  (:cleanup cleanup-buf-writer)
  (buffer (MutPtr Buffer) (:opaque) (:cleanup writer-cleanup)))

;: Move-only buffered reader over a file it owns or the shared stdin buffer.
;:
;: Multiple `stdin-reader`s, sequential readers, and `io.stdin-read-line` /
;: `io.stdin-read-bytes` / `io.stdin-at-eof?` share `stdlib.io`'s locked 64 KiB
;: stdin buffer: calls divide input at call boundaries with no silent loss,
;: dropping a `stdin-reader` leaves unread bytes intact and stdin open, and
;: permanent EOF is shared.
(defstruct BufReader
  (:cleanup cleanup-buf-reader)
  (buffer (MutPtr Buffer) (:opaque) (:cleanup reader-cleanup)))

;: Buffer writes to stdout. A capacity below 1 selects `default-capacity`.
(define (stdout-writer [capacity : i64]) : BufWriter
  (unsafe
    (BufWriter (buffer-new 1 0 capacity))))

;: Buffer writes to stderr, as `stdout-writer` does.
(define (stderr-writer [capacity : i64]) : BufWriter
  (unsafe
    (BufWriter (buffer-new 2 0 capacity))))

;: Buffer writes to a write-mode file, which the writer now owns and closes.
(define (file-writer [handle : io.FileHandle] [capacity : i64]) : BufWriter
  (unsafe
    (BufWriter (buffer-new 0 (take-file handle) capacity))))

;: Buffer reads from a read-mode file, which the reader now owns and closes.
(define (file-reader [handle : io.FileHandle] [capacity : i64]) : BufReader
  (unsafe
    (BufReader (buffer-new 0 (take-file handle) capacity))))

;: Return a buffered reader over `stdlib.io`'s shared locked 64 KiB stdin
;: buffer. Allocates no private byte buffer. Multiple `stdin-reader`s or calls
;: mixed with `io.stdin-read-line`, `io.stdin-read-bytes` and `io.stdin-at-eof?`
;: run atomically under the stdin lock and never lose buffered bytes; dropping
;: this reader leaves unread bytes intact and stdin open, and EOF is shared.
(define (stdin-reader) : BufReader
  (unsafe
    (BufReader (buffer-new 0 0 0))))

;: Append `contents`. After a host error nothing more is written, and this,
;: `flush`, `finish` and any `format.write!` with a byte to write return it.
(define (write [writer : (&mut BufWriter)] [contents : (& bytes)]) : io.ResultIoUnit
  (unsafe
    (revoke-format-token! writer.buffer)
    (write-result
      (push!
        writer.buffer
        (byte_buf.bytes-data contents)
        (byte_buf.bytes-length contents)))))

;: Hand the buffered bytes to the host. This is not the disk sync that
;: `io.file-flush` performs.
(define (flush [writer : (&mut BufWriter)]) : io.ResultIoUnit
  (unsafe
    (revoke-format-token! writer.buffer)
    (write-result (drain! writer.buffer))))

;: Consume the writer: write out the buffer, close an owned file and return
;: the first error of any call. Stdout and stderr stay open.
(define (finish [writer : BufWriter]) : io.ResultIoUnit
  (unsafe
    (let
      [buffer : (MutPtr Buffer) writer.buffer]
      (set! writer.buffer (int->ptr (cast 0 : u64) : (MutPtr Buffer)))
      (cleanup-buf-writer writer)
      (revoke-format-token! buffer)
      (let
        [written : i64 (drain! buffer)]
        [closed : i64 (buffer-release! buffer)]
        (write-result
          (if (= written 0)
            closed
            written))))))

;: Register a borrowed writer for one `format.write!` call. An operand or hook
;: that writes to, finishes or cleans up the same writer ends the registration;
;: the outer call then returns a `FormatErr` if it had a piece left to write.
(unsafe
  ;; lint-allow: function-name-case -- exact nominal suffix is the writer key.
  (define (format-writer-register-BufWriter [writer : (& BufWriter)]) : i64
    (unsafe
      (revoke-format-token! writer.buffer)
      (let
        [token : i64
          (format_writer_core.format-writer-register
            (cast (ptr->int (ptr-cast writer.buffer : (Ptr u8))) : i64)
            (format_writer_core.format-writer-key BufWriter))]
        (set! (deref writer.buffer).format-token token)
        token))))

;: Bounded Formatter destination adapter over a leased, registered writer.
;; lint-allow: function-name-case -- exact nominal suffix is the writer key.
(define (format-write-raw-BufWriter [context : i64] [data : String]) : i64
  (let
    [key : String (format_writer_core.format-writer-key BufWriter)]
    (unsafe
      (let
        [address : i64
          (format_writer_core.format-writer-acquire-address context (& key))]
        (if (= address 0)
          format_writer_core.invalid-context-status
          (let
            [status : i64
              (push!
                (int->ptr (cast address : u64) : (MutPtr Buffer))
                (string-data (& data))
                (string-length (& data)))]
            (format_writer_core.format-writer-release context)
            status))))))

;: Read up to `limit` bytes, or up to and past the next LF when `line?`.
(define (read-until [reader : (&mut BufReader)] [limit : i64] [line? : bool]) : io.ResultIoRead
  (when
    (unsafe
      (= (deref reader.buffer).file-token 0))
    (when
      (<= limit 0)
      (return (io.OkIoRead (io.FileRead (byte_buf.new) false))))
    (unsafe
      (let
        [buf : (MutPtr Buffer) reader.buffer]
        [err : i64 (deref buf).status]
        (when
          (= err 0)
          (let
            [got : io.StdinRead
              (io.stdin-read-until-status limit line? (ptr-addr-of err))]
            [eof : bool (and got.eof (= got.bytes.len 0))]
            (set! (deref buf).status err)
            (when (= err 0) (return (io.OkIoRead (io.FileRead got.bytes eof))))))
        (return (io.ErrIoRead (io.error-from-label "buffered read" err))))))
  (let
    [buffer : (MutPtr Buffer) reader.buffer]
    [out : byte_buf.ByteBuf (byte_buf.new)]
    (while (< out.len limit)
      (unsafe
        (let
          [_refilled : unit
            (when
              (and
                (= (deref buffer).status 0)
                (= (deref buffer).start (deref buffer).end))
              (host-io! buffer true))]
          [ready : i64 (- (deref buffer).end (deref buffer).start)]
          [want : i64 (- limit out.len)]
          [size : i64
            (if (< ready want)
              ready
              want)]
          (when
            (!= (deref buffer).status 0)
            (return
              (io.ErrIoRead
                (if (= (deref buffer).status io.io-status-unsupported)
                  (io.IoUnsupported (io.file-read-unsupported-message))
                  (io.error-from-label "buffered read" (deref buffer).status)))))
          (when
            (= ready 0)
            (let
              [eof : bool (= out.len 0)]
              (return (io.OkIoRead (io.FileRead out eof)))))
          (let
            [src : (Ptr u8)
              (ptr-cast
                (ptr-offset (deref buffer).data (deref buffer).start)
                : (Ptr u8))]
            [newline : i64
              (if line?
                (string.string-runtime-index-of-byte src size (cast 10 : u8))
                -1)]
            [count : i64
              (if (< newline 0)
                size
                newline)]
            (set! out (byte_buf.reserve out count))
            (string.str-copy-bytes-into
              src
              (__tl_array-data out.slots)
              out.len
              count)
            (set! out.len (+ out.len count))
            (set! (deref buffer).start (+ (deref buffer).start count))
            (when
              (>= newline 0)
              (set! (deref buffer).start (+ (deref buffer).start 1))
              (return (io.OkIoRead (io.FileRead out false))))))))
    (io.OkIoRead (io.FileRead out false))))

;: Read the next line, without its LF, into the active arena.
;:
;: `eof` is true only when no line was left, so a loop stops on it before using
;: the bytes. An unterminated last line comes back with `eof` false, and a
;: final LF does not start another line. This differs from `io.stdin-read-line`,
;: whose `eof` is already true together with an unterminated last line. A line
;: may be longer than the buffer. After a read error every later `read-line`,
;: and `read-bytes` with a positive count, returns that error. On `stdin-reader`,
;: two readers or mixed `io.stdin-*` calls share the locked buffer with no lost
;: bytes, each call runs atomically, and permanent EOF matches `io.stdin-at-eof?`.
(define (read-line [reader : (&mut BufReader)]) : io.ResultIoRead
  (read-until reader 9223372036854775807 true))

;: Read `count` bytes, or what is left before the end of input, into the
;: active arena. `eof` is true only when `count` is positive and nothing was
;: left. A negative count is an `IoInvalidPath` error.
(define (read-bytes [reader : (&mut BufReader)] [count : i64]) : io.ResultIoRead
  (if (< count 0)
    (io.ErrIoRead (io.IoInvalidPath "read-bytes count must be non-negative"))
    (read-until reader count false)))