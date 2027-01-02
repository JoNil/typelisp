;; Windows descriptor/handle-bound executable spawn (#11167): copies this test
;; binary to a temp path, resolves its final long path, seals it, verifies
;; `sealed-image-identity`, attempts overwrite/delete/rename before and during
;; spawn, checks plain/contained/bounded `start-image` runs the original bytes
;; (or returns typed `ProcessImageChanged`), and verifies handle cleanup via
;; `GetProcessHandleCount`.
(cfg windows (import stdlib.byte_buf))
(cfg windows (import stdlib.env))
(cfg windows (import stdlib.fs))
(cfg windows (import stdlib.io))
(cfg windows (import stdlib.process))
(cfg windows (import stdlib.string))
(cfg windows (import stdlib.test))

(cfg
  windows
  (unsafe
    (extern (current-process) : i64 (:symbol "GetCurrentProcess"))))

(cfg
  windows
  (unsafe
    (extern (get-handle-count [process : i64] [count : (MutPtr i32)]) : i32 (:symbol "GetProcessHandleCount"))))

(cfg
  windows
  (unsafe
    (extern (get-module-file-name-w
      [module : i64]
      [buffer : (MutPtr u16)]
      [capacity : u32]) : u32 (:symbol "GetModuleFileNameW"))))

(cfg
  windows
  (unsafe
    (extern (get-final-path-name-w
      [handle : i64]
      [buffer : (MutPtr u16)]
      [capacity : u32]
      [flags : u32]) : u32 (:symbol "GetFinalPathNameByHandleW"))))

(cfg
  windows
  (unsafe
    (extern (get-file-id-info
      [file : i64]
      [class : i32]
      [buffer : (MutPtr u64)]
      [bytes : u32]) : i32 (:symbol "GetFileInformationByHandleEx"))))

(cfg
  windows
  (unsafe
    (extern (get-file-size-ex [file : i64] [size : (MutPtr i64)]) : i32 (:symbol "GetFileSizeEx"))))

(cfg
  windows
  (unsafe
    (extern (delete-file-a [path : (Ptr u8)]) : i32 (:symbol "DeleteFileA"))))

(cfg
  windows
  (unsafe
    (extern (move-file-ex-a [source : (Ptr u8)] [dest : (Ptr u8)] [flags : u32]) : i32 (:symbol "MoveFileExA"))))

(cfg
  windows
  (unsafe
    (extern (close-handle [handle : i64]) : i32 (:symbol "CloseHandle"))))

(cfg
  windows
  (define child-mode-var : String
    "TYPELISP_DESCRIPTOR_SPAWN_CHILD"))

(cfg
  windows
  (unsafe
    (define (handle-count) : i64
      (let
        [count : i32 0]
        (test.assert-true
          (!=
            (unsafe
              (get-handle-count (current-process) (ptr-addr-of count)))
            0)
          "GetProcessHandleCount")
        (cast count : i64)))))

(cfg
  windows
  (define (utf16-ascii-range
    [units : (& (__tl_dyn-array u16))]
    [start : i64]
    [end : i64]) : String
    (let
      [buf : byte_buf.ByteBuf (byte_buf.with-capacity (- end start))]
      [i : i64 start]
      (while (< i end)
        (let
          [code-unit : i64 (cast (array-ref units i) : i64)]
          (test.assert-true (< code-unit 128) "ascii test path")
          (set! buf (byte_buf.push buf (cast code-unit : u8)))
          (set! i (+ i 1))))
      (byte_buf.to-string buf))))

(cfg
  windows
  (unsafe
    (define (self-exe-path) : String
      (let
        [units : (__tl_dyn-array u16) (__tl_make-array u16 32768)]
        [count : i64
          (cast
            (cast
              (unsafe
                (get-module-file-name-w
                  0
                  (__tl_array-data units)
                  (cast 32768 : u32)))
              : u32)
            : i64)]
        (test.assert-true (and (> count 0) (< count 32768)) "module path")
        (utf16-ascii-range (& units) 0 count)))))

(cfg
  windows
  (unsafe
    (define (final-path-of [path : (& str)]) : String
      (let
        [cpath : (__tl_dyn-array u8) (io.c-string path)]
        [handle : i64
          (unsafe
            (io.windows-create-file
              (io.array-const-ptr cpath)
              0x80
              7
              0
              3
              0x80
              0))]
        (test.assert-true (!= handle -1) "open for final path")
        (let
          [units : (__tl_dyn-array u16) (__tl_make-array u16 32768)]
          [count : i64
            (cast
              (cast
                (unsafe
                  (get-final-path-name-w
                    handle
                    (__tl_array-data units)
                    (cast 32768 : u32)
                    (cast 0 : u32)))
                : u32)
              : i64)]
          [_closed : i32
            (unsafe
              (close-handle handle))]
          (test.assert-true (and (> count 4) (< count 32768)) "final path")
          (let
            [start : i64
              (if (and
                (= (cast (array-ref units 0) : i64) 92)
                (= (cast (array-ref units 1) : i64) 92)
                (= (cast (array-ref units 2) : i64) 63)
                (= (cast (array-ref units 3) : i64) 92))
                4
                0)]
            (utf16-ascii-range (& units) start count)))))))

(cfg
  windows
  (unsafe
    (define (verify-identity
      [image : (& process.ProcessSealedImage)]
      [path : (& str)]) : unit
      (let
        [actual : process.ProcessImageIdentity
          (process.sealed-image-identity image)]
        [cpath : (__tl_dyn-array u8) (io.c-string path)]
        [handle : i64
          (unsafe
            (io.windows-create-file
              (io.array-const-ptr cpath)
              0x80
              7
              0
              3
              0x80
              0))]
        (test.assert-true (!= handle -1) "open for identity check")
        (let
          [info : (Array u64 3) (make-array u64 3)]
          [size : i64 -1]
          [id-ok : bool
            (!=
              (unsafe
                (get-file-id-info
                  handle
                  (cast 18 : i32)
                  (ptr-addr-of (array-ref info 0))
                  (cast 24 : u32)))
              0)]
          [size-ok : bool
            (!=
              (unsafe
                (get-file-size-ex handle (ptr-addr-of size)))
              0)]
          [_closed : i32
            (unsafe
              (close-handle handle))]
          (test.assert-true id-ok "GetFileInformationByHandleEx(FileIdInfo)")
          (test.assert-true size-ok "GetFileSizeEx")
          (test.assert-true
            (= actual.device (array-ref info 0))
            "volume serial")
          (test.assert-true
            (= actual.file-low (array-ref info 1))
            "file id low")
          (test.assert-true
            (= actual.file-high (array-ref info 2))
            "file id high")
          (test.assert-i64-eq actual.size size "file size"))))))

(cfg
  windows
  (define (capture-limits) : process.ProcessCaptureLimits
    (match (process.capture-limits 65536 65536 (process.FailAndTerminate))
      [(OkProcessCaptureLimits limits) limits]
      [(ErrProcessCaptureLimits _) (io.panic "capture limits")])))

(cfg
  windows
  (define (child-command [exe : (& str)]) : process.ProcessCommand
    (process.command-with-env
      (process.command (string.copy exe) (process.args-empty))
      (string.copy (& child-mode-var))
      "1")))

(cfg
  windows
  (unsafe
    (define (try-tamper [path : (& str)] [moved : (& str)]) : bool
      (let
        [cpath : (__tl_dyn-array u8) (io.c-string path)]
        [cmoved : (__tl_dyn-array u8) (io.c-string moved)]
        [write-handle : i64
          (unsafe
            (io.windows-create-file
              (io.array-const-ptr cpath)
              0x40000000
              7
              0
              3
              0x80
              0))]
        [mutated : bool false]
        (when
          (!= write-handle -1)
          (set! mutated true)
          (let
            [_closed : i32
              (unsafe
                (close-handle write-handle))]
            unit))
        (when
          (!=
            (unsafe
              (delete-file-a (io.array-const-ptr cpath)))
            0)
          (set! mutated true))
        (when
          (!=
            (unsafe
              (move-file-ex-a
                (io.array-const-ptr cpath)
                (io.array-const-ptr cmoved)
                (cast 1 : u32)))
            0)
          (set! mutated true))
        mutated))))

(cfg
  windows
  (define (check-start-mode
    [image : (& process.ProcessSealedImage)]
    [exe : (& str)]
    [moved : (& str)]
    [mode : (& process.ProcessImageStartMode)]
    [label : (& str)]) : unit
    (let
      [tampered : bool
        (unsafe
          (try-tamper exe moved))]
      (match (process.start-image (child-command exe) image mode)
        [(ErrProcessChild error)
          (test.assert-true
            (and tampered (process.error-image-changed? error))
            (string.copy label))]
        [(OkProcessChild started)
          (with
            ([child started process.cleanup-process-child])
            (let
              [still-tampered : bool
                (unsafe
                  (try-tamper exe moved))]
              (test.assert-false
                (or tampered still-tampered)
                "sharing blocks tamper")
              (match mode
                [(ProcessImageBounded _)
                  (match (process.wait-for-capture (&mut child) 10000)
                    [(ProcessCaptureReady output)
                      (test.assert-i64-eq output.status 0 (string.copy label))
                      (test.assert-string-eq
                        (& (byte_buf.to-string output.stdout.bytes))
                        "original-child\n"
                        (string.copy label))]
                    [(ProcessCaptureOutputLimit _)
                      (io.panic "unexpected limit")]
                    [(ProcessCaptureTimeout live)
                      (with
                        ([_late live process.cleanup-process-child])
                        (io.panic "child timeout"))]
                    [(ProcessCaptureWaitErr _) (io.panic "bounded wait failed")])]
                [_
                  (match (process.wait-for (&mut child) 10000)
                    [(ProcessWaitReady output)
                      (test.assert-i64-eq output.status 0 (string.copy label))
                      (test.assert-string-eq
                        (& output.stdout)
                        "original-child\n"
                        (string.copy label))]
                    [(ProcessWaitTimeout live)
                      (with
                        ([_late live process.cleanup-process-child])
                        (io.panic "child timeout"))]
                    [(ProcessWaitErr _) (io.panic "wait failed")])])))]))))

(cfg
  windows
  (define (run-checks [dir : (& str)] [check-handles? : bool]) : unit
    (let
      [raw-copy : String (fs.path-join dir "tool.exe")]
      [moved : String (fs.path-join dir "tool-moved.exe")]
      [self-bytes : byte_buf.ByteBuf
        (io.read-file
          (unsafe
            (self-exe-path)))]
      (io.write-file (& raw-copy) (byte_buf.as-bytes (& self-bytes)))
      (let
        [canonical : String
          (unsafe
            (final-path-of (& raw-copy)))]
        [baseline : i64
          (unsafe
            (handle-count))]
        [plain : process.ProcessImageStartMode (process.ProcessImagePlain)]
        [contained : process.ProcessImageStartMode
          (process.ProcessImageContained)]
        [bounded : process.ProcessImageStartMode
          (process.ProcessImageBounded (capture-limits))]
        (match (process.seal-image (& canonical) 268435456)
          [(ErrProcessSealedImage _) (io.panic "seal windows exe copy")]
          [(OkProcessSealedImage image)
            (unsafe
              (verify-identity (& image) (& canonical)))
            (test.assert-true
              (process.sealed-image-names-path? (& image))
              "sealed image names canonical path")
            (test.assert-false
              (unsafe
                (try-tamper (& canonical) (& moved)))
              "FILE_SHARE_READ blocks overwrite/delete/rename before spawn")
            ;; Wrong executable path must be rejected without leaking handles.
            (match (process.start-image
              (child-command (& moved))
              (& image)
              (& plain))
              [(ErrProcessChild error)
                (test.assert-true
                  (process.error-invalid-command? error)
                  "mismatched path rejected")]
              [(OkProcessChild child)
                (process.cleanup-process-child child)
                (io.panic "mismatched path should fail")])
            (check-start-mode
              (& image)
              (& canonical)
              (& moved)
              (& plain)
              "plain")
            (check-start-mode
              (& image)
              (& canonical)
              (& moved)
              (& contained)
              "contained")
            (check-start-mode
              (& image)
              (& canonical)
              (& moved)
              (& bounded)
              "bounded")
            (process.cleanup-process-sealed-image image)])
        (when
          check-handles?
          (test.assert-i64-eq
            (unsafe
              (handle-count))
            baseline
            "no handle leak"))
        (test.assert-true
          (process.error-image-changed?
            (process.error-from-runtime-kind 4 "changed"))
          "ProcessImageChanged runtime mapping")
        (fs.remove-file-status (& canonical))
        unit))))

(cfg
  windows
  (define (windows-main) : i64
    (if (env.var-exists? (& child-mode-var))
      (begin
        (io.stdout-write (byte_buf.str-as-bytes "original-child\n"))
        0)
      (let
        [dir : String
          (match (fs.try-create-temp-dir "process-descriptor-spawn")
            [(OkIoString path) path]
            [(ErrIoString _) (io.panic "temp dir")])]
        ;; Warm up lazy Win32 launch/process handles before measuring handle counts.
        (run-checks (& dir) false)
        (let
          [baseline : i64
            (unsafe
              (handle-count))]
          (run-checks (& dir) true)
          (test.assert-i64-eq
            (unsafe
              (handle-count))
            baseline
            "repeated run handle leak"))
        (fs.remove-dir-status (& dir))
        42))))

(define (main) : i64
  (cfg windows (windows-main) 42))