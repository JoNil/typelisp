;; Lines that two threads print to one pipe never mix, even when a line is
;; longer than the pipe holds and the kernel splits its write. The main thread
;; replaces this process's stdout with a pipe and drains it meanwhile. After that
;; nobody reads the pipe, and a print that blocks on it must not hold up stderr.
(import stdlib.format)
(import stdlib.io)
(import stdlib.string)
(import stdlib.thread)
(import stdlib.time)
(import (thread.handle i64) as thread_i64)

(define line-length : i64
  100000)
(define line-count : i64
  60)

(defstruct Fill
  (digit i64))

;: Stream a long line in pieces, so it also covers the collecting path.
(define (format-write [fill : (& Fill)] [formatter : (&mut format.Formatter)]) : unit
  (let
    [i : i64 0]
    (while (< i (/ line-length 10))
      (format.formatter-write-string!
        formatter
        (string.int->string (* fill.digit 1111111111)))
      (set! i (+ i 1)))))

(cfg
  windows
  (unsafe
    (extern (create-pipe
      [reader : (MutPtr i64)]
      [writer : (MutPtr i64)]
      [security : i64]
      [size : u32]) : i32 (:symbol "CreatePipe"))))

(cfg
  windows
  (unsafe
    (extern (win-load-library [name : (Ptr u8)]) : i64 (:symbol "LoadLibraryA"))))

(cfg
  windows
  (unsafe
    (extern (win-get-proc-address [module : i64] [name : (Ptr u8)]) : (CFunc
      unsafe-nullable
      (-> i32 i64 i32)) (:symbol "GetProcAddress"))))

;: SetStdHandle is outside the internal PE linker's import set, so resolve it
;: from kernel32 at run time.
(cfg
  windows
  (define (set-std-handle [which : u32] [handle : i64]) : i32
    (let
      [module-name : (__tl_dyn-array u8) (io.c-string "kernel32.dll")]
      [entry-name : (__tl_dyn-array u8) (io.c-string "SetStdHandle")]
      [module : i64
        (let
          [name : (Ptr u8) (io.array-const-ptr module-name)]
          (unsafe
            (win-load-library name)))]
      (when
        (= module 0)
        (io.panic "format_stdio_threads: LoadLibraryA failed\n"))
      (let
        [entry : (CFunc unsafe-nullable (-> i32 i64 i32))
          (unsafe
            (win-get-proc-address module (io.array-const-ptr entry-name)))]
        (when
          (ptr-null? entry)
          (io.panic "format_stdio_threads: SetStdHandle unavailable\n"))
        (let
          [set-std-handle : (CFunc unsafe-non-null (-> i32 i64 i32))
            (c-fn-check entry)]
          (unsafe
            (set-std-handle (cast which : i32) handle)))))))

(cfg
  windows
  (unsafe
    (extern (read-handle
      [handle : i64]
      [data : i64]
      [size : u32]
      [count : (MutPtr u32)]
      [overlapped : i64]) : i32 (:symbol "ReadFile"))))

;: Replace stdout with a new pipe. Return its read end, or -1.
(define (pipe-stdout) : i64
  (cfg
    windows
    (let
      [ends : (__tl_dyn-array i64) (__tl_make-array i64 2)]
      (unsafe
        (if (=
          (create-pipe
            (__tl_array-data ends)
            (ptr-offset (__tl_array-data ends) 1)
            0
            (cast 0 : u32))
          (cast 0 : i32))
          -1
          (if (=
            (set-std-handle (cast 4294967285 : u32) (array-ref ends 1))
            (cast 0 : i32))
            -1
            (array-ref ends 0)))))
    (let
      [ends : (__tl_dyn-array i32) (__tl_make-array i32 2)]
      (unsafe
        (if (!=
          (syscall 293 (cast (ptr->int (__tl_array-data ends)) : i64) 0)
          0)
          -1
          (if (!= (syscall 33 (cast (array-ref ends 1) : i64) 1) 1)
            -1
            (cast (array-ref ends 0) : i64)))))))

;: Read what the pipe holds, up to the length of `data`.
(define (pipe-read [reader : i64] [data : (& (__tl_dyn-array u8))]) : i64
  (cfg
    windows
    (let
      [count : (__tl_dyn-array u32) (__tl_make-array u32 1)]
      (unsafe
        (if (=
          (read-handle
            reader
            (thread.array-u8-addr data)
            (cast (array-length data) : u32)
            (__tl_array-data count)
            0)
          (cast 0 : i32))
          -1
          (cast (array-ref count 0) : i64))))
    (unsafe
      (syscall 0 reader (thread.array-u8-addr data) (array-length data)))))

;: Print rendered, short and streamed lines made of one digit.
(define (print-lines [digit : i64]) : i64
  (let
    [long : String (format.format "{}" (Fill digit))]
    [i : i64 0]
    (while (< i line-count)
      (io.println "{}" long)
      (io.println "{}{}" digit digit)
      (io.println "{}" (Fill digit))
      (set! i (+ i 1)))
    0))

(define (joined? [spawned : thread_i64.SpawnResult]) : bool
  (match spawned
    [(thread_i64.I64SpawnErr _) false]
    [(thread_i64.I64SpawnOk worker)
      (match (thread_i64.join worker)
        [(thread_i64.I64JoinOk status) (= status 0)]
        [(thread_i64.I64JoinErr _) false])]))

;: Read `total` bytes and check that every line repeats one digit and has one of
;: the two printed lengths.
(define (whole-lines? [reader : i64] [total : i64]) : bool
  (let
    [data : (__tl_dyn-array u8) (__tl_make-array u8 32768)]
    [whole? : bool true]
    [seen : i64 0]
    [digit : i64 0]
    [length : i64 0]
    ;; Drain everything even after a mixed line, so that the threads finish.
    (while (< seen total)
      (let
        [count : i64 (pipe-read reader (& data))]
        [i : i64 0]
        (when (<= count 0) (return false))
        (while (< i count)
          (let
            [byte : i64 (cast (array-ref data i) : i64)]
            (if (= byte 10)
              (begin
                (when
                  (and (!= length line-length) (!= length 2))
                  (set! whole? false))
                (set! length 0))
              (begin
                (when (= length 0) (set! digit byte))
                (when (!= byte digit) (set! whole? false))
                (set! length (+ length 1))))
            (set! i (+ i 1))))
        (set! seen (+ seen count))))
    (and whole? (= length 0) (= seen total))))

;: True if stderr takes a line while a print waits for room in the unread pipe.
;: The blocked thread ends with the process. A lost second only hides a failure.
(define (stderr-free?) : bool
  (match (thread_i64.spawn
    (lambda () : i64
      (print-lines 3)))
    [(thread_i64.I64SpawnErr _) false]
    [(thread_i64.I64SpawnOk _blocked)
      (match (time.sleep-ms 1000)
        [_ unit])
      (match (thread_i64.spawn
        (lambda () : i64
          (begin
            (io.eprintln "{} is free" "stderr")
            0)))
        [(thread_i64.I64SpawnErr _) false]
        [(thread_i64.I64SpawnOk writer)
          (match (thread_i64.wait-for (& writer) 20000)
            [(thread.ThreadWaitReady) true]
            [_ false])])]))

(define (main) : i64
  (let
    [reader : i64 (pipe-stdout)]
    (when (< reader 0) (return 1))
    (let
      [first
        (thread_i64.spawn
          (lambda () : i64
            (print-lines 1)))]
      [second
        (thread_i64.spawn
          (lambda () : i64
            (print-lines 2)))]
      [whole? : bool
        (whole-lines? reader (* (* 2 line-count) (+ (* 2 line-length) 5)))]
      (if (and (joined? first) (joined? second))
        (if (and whole? (stderr-free?))
          42
          2)
        3))))