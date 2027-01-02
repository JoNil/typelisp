;; Windows descriptor/handle-bound executable spawn (#11167, #11499):
;; copies this test binary into a nested temp path (`grandparent\parent\tool.exe`),
;; seals it, verifies `sealed-image-identity`, and proves prevention (refusal)
;; against:
;; (1) ancestor directory rename/removal (parent and grandparent),
;; (2) ancestor `FSCTL_SET_REPARSE_POINT` retargeting and sealing through an
;;     existing NTFS directory junction (fail-closed),
;; (3) `CreateHardLinkW` peer creation before and after seal + overwrite,
;;     `DeleteFileW`, `MoveFileExW` (including `MOVEFILE_REPLACE_EXISTING`),
;;     `FileRenameInfoEx(POSIX|REPLACE_IF_EXISTS)`, and
;;     `FileDispositionInfoEx(POSIX)` on the pinned path, while plain,
;;     contained, and bounded `start-image` execute the original bytes,
;; (4) handle cleanup via `GetProcessHandleCount`.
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
    (extern (create-file-w
      [name : (Ptr u16)]
      [access : u32]
      [share : u32]
      [security : i64]
      [disposition : u32]
      [flags : u32]
      [template : i64]) : i64 (:symbol "CreateFileW"))))

(cfg
  windows
  (unsafe
    (extern (delete-file-w [path : (Ptr u16)]) : i32 (:symbol "DeleteFileW"))))

(cfg
  windows
  (unsafe
    (extern (move-file-ex-w
      [source : (Ptr u16)]
      [dest : (Ptr u16)]
      [flags : u32]) : i32 (:symbol "MoveFileExW"))))

(cfg
  windows
  (unsafe
    (extern (create-directory-w [path : (Ptr u16)] [security : i64]) : i32 (:symbol "CreateDirectoryW"))))

(cfg
  windows
  (unsafe
    (extern (remove-directory-w [path : (Ptr u16)]) : i32 (:symbol "RemoveDirectoryW"))))

(cfg
  windows
  (unsafe
    (extern (device-io-control
      [device : i64]
      [code : u32]
      [in-buf : (Ptr u8)]
      [in-size : u32]
      [out-buf : i64]
      [out-size : u32]
      [returned : (MutPtr u32)]
      [overlapped : i64]) : i32 (:symbol "DeviceIoControl"))))

(cfg
  windows
  (unsafe
    (extern (set-file-info-by-handle
      [file : i64]
      [class : i32]
      [info : (Ptr u8)]
      [size : u32]) : i32 (:symbol "SetFileInformationByHandle"))))

(cfg
  windows
  (unsafe
    (extern (get-module-handle-w [name : (Ptr u16)]) : i64 (:symbol "GetModuleHandleW"))))

(cfg
  windows
  (unsafe
    (extern (lookup-create-hard-link-w [module : i64] [name : (Ptr u8)]) : (CFunc
      unsafe-nullable
      (-> (Ptr u16) (Ptr u16) i64 i32)) (:symbol "GetProcAddress"))))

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
  (define (ascii-to-wide [text : (& str)]) : (__tl_dyn-array u16)
    (let
      [n : i64 (string.string-length text)]
      [units : (__tl_dyn-array u16) (__tl_make-array u16 (+ n 1))]
      [i : i64 0]
      (while (< i n)
        (let
          [b : i64 (cast (string.string-ref text i) : i64)]
          (test.assert-true (< b 128) "ascii wide path")
          (set! (array-ref units i) (cast b : u16))
          (set! i (+ i 1))))
      (set! (array-ref units n) (cast 0 : u16))
      units)))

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
  (define (write-u16-le!
    [buf : (&mut (__tl_dyn-array u8))]
    [offset : i64]
    [value : i64]) : unit
    (set! (array-ref buf offset) (cast (bit-and value 255) : u8))
    (set! (array-ref buf (+ offset 1)) (cast (bit-and (shr value 8) 255) : u8))))

(cfg
  windows
  (define (write-u32-le!
    [buf : (&mut (__tl_dyn-array u8))]
    [offset : i64]
    [value : i64]) : unit
    (write-u16-le! buf offset (bit-and value 65535))
    (write-u16-le! buf (+ offset 2) (bit-and (shr value 16) 65535))))

(cfg
  windows
  (define (write-wide-bytes!
    [buf : (&mut (__tl_dyn-array u8))]
    [offset : i64]
    [text : (& str)]) : i64
    (let
      [n : i64 (string.string-length text)]
      [i : i64 0]
      (while (< i n)
        (write-u16-le!
          buf
          (+ offset (* i 2))
          (cast (string.string-ref text i) : i64))
        (set! i (+ i 1)))
      (+ offset (* n 2)))))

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
        [wpath : (__tl_dyn-array u16) (ascii-to-wide path)]
        [handle : i64
          (unsafe
            (create-file-w
              (ptr-cast (__tl_array-data wpath) : (Ptr u16))
              (cast 0x80 : u32)
              (cast 7 : u32)
              0
              (cast 3 : u32)
              (cast 0x02000000 : u32)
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
        [wpath : (__tl_dyn-array u16) (ascii-to-wide path)]
        [handle : i64
          (unsafe
            (create-file-w
              (ptr-cast (__tl_array-data wpath) : (Ptr u16))
              (cast 0x80 : u32)
              (cast 7 : u32)
              0
              (cast 3 : u32)
              (cast 0x80 : u32)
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
    (define (try-create-hard-link
      [link-path : (& str)]
      [existing-path : (& str)]) : bool
      (unsafe
        (let
          [k32 : (__tl_dyn-array u16) (ascii-to-wide "kernel32.dll")]
          [module : i64
            (get-module-handle-w (ptr-cast (__tl_array-data k32) : (Ptr u16)))]
          (test.assert-true (!= module 0) "GetModuleHandleW(kernel32.dll)")
          (let
            [sym : (__tl_dyn-array u8) (io.c-string "CreateHardLinkW")]
            [entry : (CFunc unsafe-nullable (-> (Ptr u16) (Ptr u16) i64 i32))
              (lookup-create-hard-link-w module (io.array-const-ptr sym))]
            (test.assert-false (ptr-null? entry) "CreateHardLinkW resolved")
            (let
              [fn : (CFunc unsafe-non-null (-> (Ptr u16) (Ptr u16) i64 i32))
                (c-fn-check entry)]
              [wlink : (__tl_dyn-array u16) (ascii-to-wide link-path)]
              [wexisting : (__tl_dyn-array u16) (ascii-to-wide existing-path)]
              (!=
                (fn
                  (ptr-cast (__tl_array-data wlink) : (Ptr u16))
                  (ptr-cast (__tl_array-data wexisting) : (Ptr u16))
                  0)
                0))))))))

(cfg
  windows
  (unsafe
    (define (try-set-junction [dir-path : (& str)] [target-path : (& str)]) : bool
      (unsafe
        (let
          [wdir : (__tl_dyn-array u16) (ascii-to-wide dir-path)]
          [h : i64
            (create-file-w
              (ptr-cast (__tl_array-data wdir) : (Ptr u16))
              (cast 0x40000000 : u32)
              (cast 7 : u32)
              0
              (cast 3 : u32)
              (cast 0x02200000 : u32)
              0)]
          (if (= h -1)
            false
            (let
              [print-bytes : i64 (* (string.string-length target-path) 2)]
              [subst-bytes : i64 (+ 8 print-bytes)]
              [data-len : i64 (+ 8 subst-bytes 2 print-bytes 2)]
              [total : i64 (+ 8 data-len)]
              [buf : (__tl_dyn-array u8) (__tl_make-array u8 total)]
              [returned : u32 (cast 0 : u32)]
              ;; IO_REPARSE_TAG_MOUNT_POINT = 0xA0000003
              (write-u32-le! (&mut buf) 0 0xA0000003)
              (write-u16-le! (&mut buf) 4 data-len)
              (write-u16-le! (&mut buf) 6 0)
              (write-u16-le! (&mut buf) 8 0)
              (write-u16-le! (&mut buf) 10 subst-bytes)
              (write-u16-le! (&mut buf) 12 (+ subst-bytes 2))
              (write-u16-le! (&mut buf) 14 print-bytes)
              (let
                [off : i64 (write-wide-bytes! (&mut buf) 16 "\\??\\")]
                [off2 : i64 (write-wide-bytes! (&mut buf) off target-path)]
                (write-u16-le! (&mut buf) off2 0)
                (let
                  [off3 : i64
                    (write-wide-bytes! (&mut buf) (+ off2 2) target-path)]
                  (write-u16-le! (&mut buf) off3 0)))
              (let
                ;; FSCTL_SET_REPARSE_POINT = 0x000900A4
                [ok : bool
                  (!=
                    (device-io-control
                      h
                      (cast 0x000900A4 : u32)
                      (io.array-const-ptr buf)
                      (cast total : u32)
                      0
                      (cast 0 : u32)
                      (ptr-addr-of returned)
                      0)
                    0)]
                [_closed : i32 (close-handle h)]
                ok))))))))

(cfg
  windows
  (unsafe
    (define (try-posix-delete [target-path : (& str)]) : bool
      (unsafe
        (let
          [wtarget : (__tl_dyn-array u16) (ascii-to-wide target-path)]
          [h : i64
            (create-file-w
              (ptr-cast (__tl_array-data wtarget) : (Ptr u16))
              (cast 0x00110000 : u32)
              (cast 7 : u32)
              0
              (cast 3 : u32)
              (cast 0x00200000 : u32)
              0)]
          (if (= h -1)
            false
            (let
              [info : (__tl_dyn-array u8) (__tl_make-array u8 4)]
              ;; FILE_DISPOSITION_FLAG_DELETE (1) | FILE_DISPOSITION_FLAG_POSIX_SEMANTICS (2)
              (write-u32-le! (&mut info) 0 3)
              (let
                [ok : bool
                  (!=
                    (set-file-info-by-handle
                      h
                      (cast 21 : i32)
                      (io.array-const-ptr info)
                      (cast 4 : u32))
                    0)]
                [_closed : i32 (close-handle h)]
                ok))))))))

(cfg
  windows
  (unsafe
    (define (try-posix-rename-over [src-path : (& str)] [dst-path : (& str)]) : bool
      (unsafe
        (let
          [wsrc : (__tl_dyn-array u16) (ascii-to-wide src-path)]
          [h : i64
            (create-file-w
              (ptr-cast (__tl_array-data wsrc) : (Ptr u16))
              (cast 0x00110000 : u32)
              (cast 7 : u32)
              0
              (cast 3 : u32)
              (cast 0x00200000 : u32)
              0)]
          (test.assert-true (!= h -1) "open rename source with DELETE")
          (let
            [dst-bytes : i64 (* (string.string-length dst-path) 2)]
            [total : i64 (+ 20 dst-bytes 2)]
            [info : (__tl_dyn-array u8) (__tl_make-array u8 total)]
            ;; FILE_RENAME_FLAG_REPLACE_IF_EXISTS (1) | FILE_RENAME_FLAG_POSIX_SEMANTICS (2)
            (write-u32-le! (&mut info) 0 3)
            (write-u32-le! (&mut info) 16 dst-bytes)
            (let
              [end : i64 (write-wide-bytes! (&mut info) 20 dst-path)]
              (write-u16-le! (&mut info) end 0))
            (let
              [ok : bool
                (!=
                  (set-file-info-by-handle
                    h
                    (cast 22 : i32)
                    (io.array-const-ptr info)
                    (cast total : u32))
                  0)]
              [_closed : i32 (close-handle h)]
              ok)))))))

(cfg
  windows
  (unsafe
    (define (try-write-open [path : (& str)]) : bool
      (unsafe
        (let
          [wpath : (__tl_dyn-array u16) (ascii-to-wide path)]
          [h : i64
            (create-file-w
              (ptr-cast (__tl_array-data wpath) : (Ptr u16))
              (cast 0x40000000 : u32)
              (cast 7 : u32)
              0
              (cast 3 : u32)
              (cast 0x80 : u32)
              0)]
          (if (= h -1)
            false
            (begin
              (let
                [_closed : i32 (close-handle h)]
                unit)
              true)))))))

(cfg
  windows
  (unsafe
    (define (try-tamper [path : (& str)] [moved : (& str)] [evil : (& str)]) : bool
      (unsafe
        (let
          [wpath : (__tl_dyn-array u16) (ascii-to-wide path)]
          [wmoved : (__tl_dyn-array u16) (ascii-to-wide moved)]
          [wevil : (__tl_dyn-array u16) (ascii-to-wide evil)]
          (or
            (try-write-open path)
            (!=
              (delete-file-w (ptr-cast (__tl_array-data wpath) : (Ptr u16)))
              0)
            (!=
              (move-file-ex-w
                (ptr-cast (__tl_array-data wpath) : (Ptr u16))
                (ptr-cast (__tl_array-data wmoved) : (Ptr u16))
                (cast 1 : u32))
              0)
            (!=
              (move-file-ex-w
                (ptr-cast (__tl_array-data wevil) : (Ptr u16))
                (ptr-cast (__tl_array-data wpath) : (Ptr u16))
                (cast 1 : u32))
              0)
            (try-posix-delete path)
            (try-posix-rename-over evil path)))))))

(cfg
  windows
  (define (check-start-mode
    [image : (& process.ProcessSealedImage)]
    [exe : (& str)]
    [moved : (& str)]
    [evil : (& str)]
    [mode : (& process.ProcessImageStartMode)]
    [label : (& str)]) : unit
    (test.assert-false
      (unsafe
        (try-tamper exe moved evil))
      "tamper refused before spawn")
    (match (process.start-image (child-command exe) image mode)
      [(ErrProcessChild _) (io.panic "sealed start-image should succeed")]
      [(OkProcessChild started)
        (with
          ([child started process.cleanup-process-child])
          (test.assert-false
            (unsafe
              (try-tamper exe moved evil))
            "tamper refused during spawn")
          (match mode
            [(ProcessImageBounded _)
              (match (process.wait-for-capture (&mut child) 10000)
                [(ProcessCaptureReady output)
                  (test.assert-i64-eq output.status 0 (string.copy label))
                  (test.assert-string-eq
                    (& (byte_buf.to-string output.stdout.bytes))
                    "original-child\n"
                    (string.copy label))]
                [(ProcessCaptureOutputLimit _) (io.panic "unexpected limit")]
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
                [(ProcessWaitErr _) (io.panic "wait failed")])]))])))

(cfg
  windows
  (unsafe
    (define (check-posix-controls [dir : (& str)]) : unit
      (unsafe
        ;; Positive controls on unsealed files prove our FileRenameInfoEx(POSIX)
        ;; and FileDispositionInfoEx(POSIX) payloads succeed when unlocked.
        (let
          [a : String (fs.path-join dir "posix-a.tmp")]
          [b : String (fs.path-join dir "posix-b.tmp")]
          (io.write-file (& a) (byte_buf.str-as-bytes "a"))
          (io.write-file (& b) (byte_buf.str-as-bytes "b"))
          (test.assert-true
            (try-posix-rename-over (& a) (& b))
            "positive control: FileRenameInfoEx(POSIX) works on unsealed file")
          (test.assert-true
            (try-posix-delete (& b))
            "positive control: FileDispositionInfoEx(POSIX) works on unsealed file"))))))

(cfg
  windows
  (unsafe
    (define (check-pre-existing-hardlink
      [dir : (& str)]
      [parent : (& str)]
      [evil : (& str)]
      [self-bytes : (& byte_buf.ByteBuf)]) : unit
      (unsafe
        (let
          [pre-tool : String (fs.path-join parent "pre-tool.exe")]
          [pre-moved : String (fs.path-join parent "pre-moved.exe")]
          [pre-alias : String (fs.path-join dir "pre-alias.exe")]
          [plain : process.ProcessImageStartMode (process.ProcessImagePlain)]
          (io.write-file (& pre-tool) (byte_buf.as-bytes self-bytes))
          (let
            [pre-canon : String (final-path-of (& pre-tool))]
            (test.assert-true
              (try-create-hard-link (& pre-alias) (& pre-canon))
              "CreateHardLinkW before seal")
            (match (process.seal-image (& pre-canon) 268435456)
              [(ErrProcessSealedImage failure)
                ;; If GetFinalPathNameByHandleW reports the sibling link name,
                ;; sealing must fail closed as ProcessImageUnsupported.
                (match failure
                  [(ProcessImageUnsupported _) unit]
                  [_ (io.panic "unexpected pre-hardlink seal error")])]
              [(OkProcessSealedImage image)
                (test.assert-false
                  (try-write-open (& pre-alias))
                  "pre-seal hardlink peer cannot overwrite pinned file")
                (check-start-mode
                  (& image)
                  (& pre-canon)
                  (& pre-moved)
                  evil
                  (& plain)
                  "pre-hardlink plain")
                (process.cleanup-process-sealed-image image)])
            (fs.remove-file-status (& pre-alias))
            (fs.remove-file-status (& pre-canon))
            unit))))))

(cfg
  windows
  (define (run-checks [dir : (& str)] [check-handles? : bool]) : unit
    (let
      [canon-dir : String
        (unsafe
          (final-path-of dir))]
      [grandparent : String (fs.path-join (& canon-dir) "grandparent")]
      [grandparent-moved : String
        (fs.path-join (& canon-dir) "grandparent-moved")]
      [parent : String (fs.path-join (& grandparent) "parent")]
      [parent-moved : String (fs.path-join (& grandparent) "parent-moved")]
      [evil-dir : String (fs.path-join (& canon-dir) "evil-dir")]
      [junc-dir : String (fs.path-join (& canon-dir) "junc-dir")]
      [raw-copy : String (fs.path-join (& parent) "tool.exe")]
      [moved : String (fs.path-join (& parent) "tool-moved.exe")]
      [evil : String (fs.path-join (& canon-dir) "evil.exe")]
      [alias-after : String (fs.path-join (& canon-dir) "alias-after.exe")]
      [self-bytes : byte_buf.ByteBuf
        (io.read-file
          (unsafe
            (self-exe-path)))]
      (fs.mkdir-status (& grandparent))
      (fs.mkdir-status (& parent))
      (fs.mkdir-status (& evil-dir))
      (fs.mkdir-status (& junc-dir))
      (io.write-file (& raw-copy) (byte_buf.as-bytes (& self-bytes)))
      (io.write-file (& evil) (byte_buf.str-as-bytes "MZ-evil-placeholder"))
      (unsafe
        (check-posix-controls (& canon-dir)))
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
        ;; Hostile Case 2b: Create a real NTFS junction and verify sealing
        ;; through it fails closed (`ProcessImageUnsupported`), proving our
        ;; `FSCTL_SET_REPARSE_POINT` payload is valid.
        (test.assert-true
          (unsafe
            (try-set-junction (& junc-dir) (& grandparent)))
          "positive control: create NTFS junction on empty dir")
        (let
          [via-junc : String
            (fs.path-join (& (fs.path-join (& junc-dir) "parent")) "tool.exe")]
          (match (process.seal-image (& via-junc) 268435456)
            [(ErrProcessSealedImage failure)
              (match failure
                [(ProcessImageUnsupported _) unit]
                [_ (io.panic "junction path must fail as unsupported")])]
            [(OkProcessSealedImage leaked)
              (process.cleanup-process-sealed-image leaked)
              (io.panic "sealing through NTFS junction must fail closed")]))
        (let
          [wjunc : (__tl_dyn-array u16) (ascii-to-wide (& junc-dir))]
          (test.assert-true
            (!=
              (unsafe
                (remove-directory-w
                  (ptr-cast (__tl_array-data wjunc) : (Ptr u16))))
              0)
            "remove test junction"))
        (match (process.seal-image (& canonical) 268435456)
          [(ErrProcessSealedImage _) (io.panic "seal windows exe copy")]
          [(OkProcessSealedImage image)
            (unsafe
              (verify-identity (& image) (& canonical)))
            (test.assert-true
              (process.sealed-image-names-path? (& image))
              "sealed image names canonical path")
            ;; Hostile Case 1: Ancestor directory rename/removal MUST fail on
            ;; both immediate parent and grandparent directories.
            (let
              [wparent : (__tl_dyn-array u16) (ascii-to-wide (& parent))]
              [wparent-moved : (__tl_dyn-array u16)
                (ascii-to-wide (& parent-moved))]
              [wgp : (__tl_dyn-array u16) (ascii-to-wide (& grandparent))]
              [wgp-moved : (__tl_dyn-array u16)
                (ascii-to-wide (& grandparent-moved))]
              (test.assert-true
                (=
                  (unsafe
                    (move-file-ex-w
                      (ptr-cast (__tl_array-data wparent) : (Ptr u16))
                      (ptr-cast (__tl_array-data wparent-moved) : (Ptr u16))
                      (cast 0 : u32)))
                  0)
                "locked parent ancestor rename refused")
              (test.assert-true
                (=
                  (unsafe
                    (move-file-ex-w
                      (ptr-cast (__tl_array-data wgp) : (Ptr u16))
                      (ptr-cast (__tl_array-data wgp-moved) : (Ptr u16))
                      (cast 0 : u32)))
                  0)
                "locked grandparent ancestor rename refused")
              (test.assert-true
                (=
                  (unsafe
                    (remove-directory-w
                      (ptr-cast (__tl_array-data wparent) : (Ptr u16))))
                  0)
                "locked parent removal refused"))
            ;; Hostile Case 2a: FSCTL_SET_REPARSE_POINT on locked non-empty
            ;; ancestors MUST fail.
            (test.assert-false
              (unsafe
                (try-set-junction (& parent) (& evil-dir)))
              "FSCTL_SET_REPARSE_POINT on locked parent refused")
            (test.assert-false
              (unsafe
                (try-set-junction (& grandparent) (& evil-dir)))
              "FSCTL_SET_REPARSE_POINT on locked grandparent refused")
            ;; Hostile Case 3a: CreateHardLinkW after seal + overwrite via peer
            ;; + delete/move/replace/POSIX rename/POSIX delete on pinned path.
            (let
              [linked : bool
                (unsafe
                  (try-create-hard-link (& alias-after) (& canonical)))]
              (when
                linked
                (test.assert-false
                  (unsafe
                    (try-write-open (& alias-after)))
                  "post-seal hardlink peer cannot overwrite pinned file")))
            (test.assert-false
              (unsafe
                (try-tamper (& canonical) (& moved) (& evil)))
              "pinned leaf blocks overwrite/delete/rename/POSIX-replace")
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
              (& evil)
              (& plain)
              "plain")
            (check-start-mode
              (& image)
              (& canonical)
              (& moved)
              (& evil)
              (& contained)
              "contained")
            (check-start-mode
              (& image)
              (& canonical)
              (& moved)
              (& evil)
              (& bounded)
              "bounded")
            (process.cleanup-process-sealed-image image)])
        ;; Hostile Case 3b: Pre-existing hardlink before seal.
        (unsafe
          (check-pre-existing-hardlink
            (& canon-dir)
            (& parent)
            (& evil)
            (& self-bytes)))
        ;; Hostile Case 4: Zero handle leaks across leaf + all locked ancestors.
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
        (fs.remove-file-status (& alias-after))
        (fs.remove-file-status (& evil))
        (fs.remove-file-status (& canonical))
        (fs.remove-dir-status (& evil-dir))
        (fs.remove-dir-status (& parent))
        (fs.remove-dir-status (& grandparent))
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