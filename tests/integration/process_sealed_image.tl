;; Sealed launch images on Linux: the child runs the sealed bytes across
;; plain, contained, and bounded `start-image` modes with the caller's logical
;; `argv[0]`; `sealed-image-identity` matches the opened file; rewriting,
;; replacing, or unlinking the original after sealing changes nothing; scripts
;; and non-executables are refused; and every image descriptor is released.
;; refs #7509 #11167
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.process)
(import stdlib.string)
(import stdlib.str_cat)
(import stdlib.test)

(define (fd-count) : i64
  (string.string-length (& (fs.read-dir "/proc/self/fd"))))

(define (capture-limits) : process.ProcessCaptureLimits
  (match (process.capture-limits 65536 65536 (process.FailAndTerminate))
    [(OkProcessCaptureLimits limits) limits]
    [(ErrProcessCaptureLimits _) (io.panic "capture limits")]))

;: Run `command` from `image` with `mode` and return its stdout, or a failure
;: marker.
(define (run-image-mode
  [image : (& process.ProcessSealedImage)]
  [command : process.ProcessCommand]
  [mode : (& process.ProcessImageStartMode)]) : String
  (match (process.start-image command image mode)
    [(ErrProcessChild error)
      (if (process.error-image-changed? error)
        "<image-changed>"
        "<spawn-failed>")]
    [(OkProcessChild started)
      (with
        ([child started process.cleanup-process-child])
        (match mode
          [(ProcessImageBounded _)
            (match (process.wait-for-capture (&mut child) 10000)
              [(ProcessCaptureReady output)
                (if (= output.status 0)
                  (byte_buf.to-string output.stdout.bytes)
                  "<nonzero-status>")]
              [(ProcessCaptureOutputLimit _) "<output-limit>"]
              [(ProcessCaptureTimeout live)
                (with ([_late live process.cleanup-process-child]) "<timeout>")]
              [(ProcessCaptureWaitErr _) "<wait-failed>"])]
          [_
            (match (process.wait-for (&mut child) 10000)
              [(ProcessWaitReady output)
                (if (= output.status 0)
                  output.stdout
                  "<nonzero-status>")]
              [(ProcessWaitTimeout live)
                (with ([_late live process.cleanup-process-child]) "<timeout>")]
              [(ProcessWaitErr _) "<wait-failed>"])]))]))

(define (run-image
  [image : (& process.ProcessSealedImage)]
  [command : process.ProcessCommand]) : String
  (let
    [mode : process.ProcessImageStartMode
      (process.ProcessImageBounded (capture-limits))]
    (run-image-mode image command (& mode))))

(define (seal-or-panic [path : (& str)] [label : (& str)]) : process.ProcessSealedImage
  (match (process.seal-image path 268435456)
    [(OkProcessSealedImage image) image]
    [(ErrProcessSealedImage _) (io.panic label)]))

(define (failure-kind [path : (& str)] [max-bytes : i64]) : String
  (match (process.seal-image path max-bytes)
    [(OkProcessSealedImage image)
      (process.cleanup-process-sealed-image image)
      "ok"]
    [(ErrProcessSealedImage failure)
      (match failure
        [(ProcessImageUnsupported _) "unsupported"]
        [(ProcessImageTooLarge) "too-large"]
        [(ProcessImageShortCopy) "short-copy"]
        [(ProcessImageSealFailed _) "seal-failed"]
        [(ProcessImageScript) "script"]
        [(ProcessImageIo _) "io"])]))

(define (chmod [mode : (& str)] [path : (& str)]) : unit
  (match (process.output
    (process.command
      "/bin/chmod"
      (process.args-append
        (process.args-single (string.copy mode))
        (process.args-single (string.copy path)))))
    [(OkProcessOutput output) (test.assert-true (= output.status 0) "chmod")]
    [(ErrProcessOutput _) (io.panic "chmod")]))

;: A one-byte NUL string.
(define (nul) : String
  (byte_buf.to-string (byte_buf.push (byte_buf.new) (cast 0 : u8))))

;: Verify `sealed-image-identity` matches the file's device, inode and size.
(define (check-identity
  [image : (& process.ProcessSealedImage)]
  [path : (& str)]) : unit
  (let
    [id : process.ProcessImageIdentity (process.sealed-image-identity image)]
    (match (fs.file-identity path)
      [(ErrFsFileIdentity _) (io.panic "file identity")]
      [(OkFsFileIdentity expected)
        (test.assert-true (= id.device expected.device) "identity device")
        (test.assert-true (= id.file-low expected.file) "identity inode")
        (test.assert-true (= id.file-high (cast 0 : u64)) "identity high word")])
    (match (fs.try-file-metadata path)
      [(ErrFsMetadata _) (io.panic "file metadata")]
      [(OkFsMetadata metadata)
        (test.assert-i64-eq id.size (fs.metadata-size metadata) "identity size")])))

;: The child sees the logical `argv[0]`, not the descriptor, across all three
;: start modes.
(define (check-argv0) : unit
  (let
    [image : process.ProcessSealedImage
      (seal-or-panic "/usr/bin/cat" "seal cat")]
    [expected : String
      (str_cat.str-cat "/opt/selected/bin/cat" (nul) "/proc/self/cmdline" (nul))]
    [plain : process.ProcessImageStartMode (process.ProcessImagePlain)]
    [contained : process.ProcessImageStartMode (process.ProcessImageContained)]
    (check-identity (& image) "/usr/bin/cat")
    (test.assert-string-eq
      (&
        (run-image-mode
          (& image)
          (process.command
            "/opt/selected/bin/cat"
            (process.args-single "/proc/self/cmdline"))
          (& plain)))
      (& expected)
      "plain logical argv[0]")
    (test.assert-string-eq
      (&
        (run-image-mode
          (& image)
          (process.command
            "/opt/selected/bin/cat"
            (process.args-single "/proc/self/cmdline"))
          (& contained)))
      (& expected)
      "contained logical argv[0]")
    (test.assert-string-eq
      (&
        (run-image
          (& image)
          (process.command
            "/opt/selected/bin/cat"
            (process.args-single "/proc/self/cmdline"))))
      (& expected)
      "bounded logical argv[0]")
    (process.cleanup-process-sealed-image image)))

;: Rewriting, replacing (rename-over), or unlinking the original after
;: sealing does not reach the image in plain, contained, or bounded starts,
;: and reading the image back yields exactly the sealed bytes.
(define (check-mutation-and-unlink [dir : (& str)]) : unit
  (let
    [path : String (fs.path-join dir "tool")]
    [replacement-path : String (fs.path-join dir "tool-replacement")]
    [original : byte_buf.ByteBuf (io.read-file "/usr/bin/echo")]
    [replacement : byte_buf.ByteBuf (io.read-file "/usr/bin/true")]
    [plain : process.ProcessImageStartMode (process.ProcessImagePlain)]
    [contained : process.ProcessImageStartMode (process.ProcessImageContained)]
    (io.write-file (& path) (byte_buf.as-bytes (& original)))
    (chmod "755" (& path))
    (let
      [image : process.ProcessSealedImage (seal-or-panic (& path) "seal copy")]
      (check-identity (& image) (& path))
      ;; In-place overwrite.
      (io.write-file (& path) (byte_buf.as-bytes (& replacement)))
      (test.assert-string-eq
        (&
          (run-image-mode
            (& image)
            (process.command
              (string.copy (& path))
              (process.args-single "sealed-overwrite"))
            (& plain)))
        "sealed-overwrite\n"
        "plain runs sealed bytes after overwrite")
      (test.assert-string-eq
        (&
          (run-image-mode
            (& image)
            (process.command
              (string.copy (& path))
              (process.args-single "sealed-overwrite"))
            (& contained)))
        "sealed-overwrite\n"
        "contained runs sealed bytes after overwrite")
      (test.assert-string-eq
        (&
          (run-image
            (& image)
            (process.command
              (string.copy (& path))
              (process.args-single "sealed-overwrite"))))
        "sealed-overwrite\n"
        "bounded runs sealed bytes after overwrite")
      ;; Rename-over replacement.
      (io.write-file (& replacement-path) (byte_buf.as-bytes (& replacement)))
      (chmod "755" (& replacement-path))
      (match (fs.try-rename (& replacement-path) (& path))
        [(OkIoUnit) unit]
        [(ErrIoUnit _) (io.panic "rename replacement")])
      (test.assert-true
        (process.sealed-image-names-path? (& image))
        "linux sealed memfd ignores path replacement")
      (test.assert-string-eq
        (&
          (run-image-mode
            (& image)
            (process.command
              (string.copy (& path))
              (process.args-single "sealed-replaced"))
            (& plain)))
        "sealed-replaced\n"
        "plain runs sealed bytes after rename replacement")
      (test.assert-string-eq
        (&
          (run-image-mode
            (& image)
            (process.command
              (string.copy (& path))
              (process.args-single "sealed-replaced"))
            (& contained)))
        "sealed-replaced\n"
        "contained runs sealed bytes after rename replacement")
      (test.assert-string-eq
        (&
          (run-image
            (& image)
            (process.command
              (string.copy (& path))
              (process.args-single "sealed-replaced"))))
        "sealed-replaced\n"
        "bounded runs sealed bytes after rename replacement")
      ;; Unlink completely.
      (fs.remove-file-status (& path))
      (test.assert-string-eq
        (&
          (run-image-mode
            (& image)
            (process.command
              (string.copy (& path))
              (process.args-single "sealed-unlinked"))
            (& plain)))
        "sealed-unlinked\n"
        "plain runs sealed bytes after unlink")
      (test.assert-string-eq
        (&
          (run-image-mode
            (& image)
            (process.command
              (string.copy (& path))
              (process.args-single "sealed-unlinked"))
            (& contained)))
        "sealed-unlinked\n"
        "contained runs sealed bytes after unlink")
      (test.assert-string-eq
        (&
          (run-image
            (& image)
            (process.command
              (string.copy (& path))
              (process.args-single "sealed-unlinked"))))
        "sealed-unlinked\n"
        "bounded runs sealed bytes after unlink")
      (match (process.sealed-image-read
        (& image)
        0
        (+ (byte_buf.len (& original)) 1))
        [(ProcessImageReadOk bytes)
          (test.assert-true
            (string.eq
              (& (byte_buf.to-string bytes))
              (& (byte_buf.to-string original)))
            "readback is the sealed bytes")]
        [(ProcessImageReadErr _) (io.panic "image readback")])
      (process.cleanup-process-sealed-image image))
    unit))

(define (check-refusals [dir : (& str)]) : unit
  (let
    [script : String (fs.path-join dir "tool.sh")]
    [plain : String (fs.path-join dir "plain")]
    (io.write-file (& script) (byte_buf.str-as-bytes "#!/bin/sh\nexit 0\n"))
    (chmod "755" (& script))
    (test.assert-string-eq
      (& (failure-kind (& script) 268435456))
      "script"
      "scripts are refused")
    (let
      [true-image : byte_buf.ByteBuf (io.read-file "/usr/bin/true")]
      (io.write-file (& plain) (byte_buf.as-bytes (& true-image))))
    (chmod "644" (& plain))
    (test.assert-string-eq
      (& (failure-kind (& plain) 268435456))
      "unsupported"
      "non-executable files are refused")
    (fs.remove-file-status (& script))
    (fs.remove-file-status (& plain))
    unit)
  ;; A FIFO with no writer would block a plain read-only open; the
  ;; nonblocking open returns at once and fstat refuses it.
  (let
    [fifo : String (fs.path-join dir "fifo")]
    (match (process.output
      (process.command
        "/bin/mkfifo"
        (process.args-append
          (process.args-single "-m755")
          (process.args-single (string.copy (& fifo))))))
      [(OkProcessOutput output) (test.assert-true (= output.status 0) "mkfifo")]
      [(ErrProcessOutput _) (io.panic "mkfifo")])
    (test.assert-string-eq
      (& (failure-kind (& fifo) 268435456))
      "unsupported"
      "a FIFO is refused without blocking")
    (fs.remove-file-status (& fifo))
    unit)
  (test.assert-string-eq
    (& (failure-kind dir 268435456))
    "unsupported"
    "a directory is refused")
  (test.assert-string-eq
    (& (failure-kind "/usr/bin/true" 16))
    "too-large"
    "the image byte limit is enforced")
  (test.assert-string-eq
    (& (failure-kind (& (fs.path-join dir "missing")) 268435456))
    "io"
    "a missing file is an I/O failure"))

(define (main) : i64
  (let
    [dir : String
      (match (fs.try-create-temp-dir "process-sealed-image")
        [(OkIoString path) path]
        [(ErrIoString _) (io.panic "temp dir")])]
    ;; Load the launch path once so lazily opened runtime descriptors exist
    ;; before the baseline.
    (check-argv0)
    (let
      [baseline : i64 (fd-count)]
      (check-argv0)
      (check-mutation-and-unlink (& dir))
      (check-refusals (& dir))
      (test.assert-i64-eq
        (fd-count)
        baseline
        "every image descriptor is released"))
    (fs.remove-dir-status (& dir))
    42))