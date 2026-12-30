;; Comprehensive tests for reusable operation-owned consumer snapshots (#7664):
;; - Direct zero-copy VerifiedSupportGeneration resolution & reads (#7616 handoff)
;; - Single-executable run snapshots + real child execution (Linux & Windows)
;; - Multi-archive ordered link snapshots across multiple resolved generations
;; - Admission rejections: duplicate roles/names, Windows case-insensitive
;;   collisions, unsafe names/tool text, unsupported modes, closed/reused owners,
;;   unadmitted bindings
;; - Exclusive scratch directory retries, same-PID collisions, exhaustion, cancel
;; - Streaming short reads, early EOF, extra bytes, zero progress, overflow,
;;   source identity substitution, digest mismatch, read/write/mode/flush/close
;;   and independent verify failures
;; - Scoped child process outcomes (start fail, nonzero exit, wait fail, cancel,
;;   cleanup fail, primary+secondary preservation, never starts on partial)
;; - Outside-sentinel preservation on scratch dir replacement & drop cleanup
;; - Concurrency: equal/different readers, simultaneous snapshots, replaced
;;   conventional views, generation record supersession
;; - Constant O(1) buffer memory & alloc measurement across 4 KiB..16 MiB.
(import build_artifact_transaction as txn)
(import build_consumer_snapshot as snap)
(import stdlib.byte_buf)
(import stdlib.env)
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.process)
(import stdlib.profile)
(import stdlib.string)
(cfg windows (import stdlib.str_cat_runtime as cat))
(import stdlib.test)
(import stdlib.thread)
(import stdlib.time)

;; ============================================================================
;; Test Helpers (Zero raw syscalls / crypto_random in any (-> bool) callback!)
;; ============================================================================
(define (make-test-root [prefix : (& str)]) : String
  (match (fs.try-create-temp-dir prefix)
    [(OkIoString path) path]
    [(ErrIoString why) (io.panic (io.error-message why))]))

(define (join-path [dir : (& str)] [name : (& str)]) : String
  (fs.path-join dir name))

(define (make-dir-checked [path : (& str)]) : unit
  (test.assert-i64-eq (fs.mkdir-status path) 0 "mkdir test subdir"))

(define (write-raw-file [path : (& str)] [content : (& str)]) : unit
  (match (io.try-write-file path (byte_buf.str-as-bytes content))
    [(OkIoUnit) unit]
    [(ErrIoUnit why) (io.panic (io.error-message why))]))

(define (read-raw-string [path : (& str)]) : String
  (match (io.try-read-file path)
    [(OkIoBytes data) (byte_buf.to-string data)]
    [(ErrIoBytes why) (io.panic (io.error-message why))]))

(define (entry-exists? [path : (& str)]) : bool
  (match (fs.try-file-kind-no-follow path)
    [(ErrFsFileKind (IoNotFound _)) false]
    [_ true]))

(define (dir-entry-count [dir : (& str)]) : i64
  (with
    ([root (rooted.inspect-root dir) rooted.drop-directory])
    (let
      [list (rooted.list-directory (& root) 1048576 4096 rooted.continue-read)]
      [_ (rooted.close-directory! (&mut root))]
      (if (rooted.ok? list.status.operation)
        list.count
        -1))))

(define (cleanup-test-tree [path : (& str)]) : unit
  (when
    (= (fs.file-kind-status-no-follow path) fs.fs-file-kind-directory-code)
    (with
      ([root (rooted.inspect-root path) rooted.drop-directory])
      (let
        [list
          (rooted.list-directory (& root) 1048576 4096 rooted.continue-read)]
        [_ (rooted.close-directory! (&mut root))]
        (when
          (rooted.ok? list.status.operation)
          (let
            [entries (fs.read-dir-split list.names (cast 0 : char))]
            [n (fs.string-vector-len (& entries))]
            (for [i (iterator.range 0 n)]
              (let
                [name (fs.string-vector-get (& entries) i "")]
                (cleanup-test-tree (& (join-path path (& name))))))))))
    (let
      [_ (fs.try-remove-dir-if-exists path)]
      unit))
  (let
    [_ (fs.try-remove-file-if-exists path)]
    unit))

(define (make-pattern-bytes [length : i64] [seed : i64]) : byte_buf.ByteBuf
  (let
    [arr : (__tl_dyn-array u8) (__tl_make-array u8 length)]
    (for [i (iterator.range 0 length)]
      (set! (array-ref arr i) (cast (% (+ (* i 37) seed) 251) : u8)))
    (byte_buf.from-array arr)))

(define (one-spec [role : (& str)] [name : (& str)] [mode : rooted.FileMode]) : txn.ComponentSpec
  (txn.ComponentSpec
    (string.copy role)
    (string.copy name)
    mode
    (txn.FileData)
    0))

(define (make-single-plan
  [role : (& str)]
  [name : (& str)]
  [mode : rooted.FileMode]) : txn.ComponentPlan
  (let
    [specs : (__tl_dyn-array txn.ComponentSpec)
      (__tl_make-array txn.ComponentSpec 1)]
    (set! (array-ref specs 0) (one-spec role name mode))
    (match (txn.make-plan (& specs))
      [(PlanOk plan) plan]
      [(PlanErr _ _) (io.panic "expected valid single plan")])))

(define (publish-one-component-dir!
  [out-dir : (& str)]
  [dir-name : (& str)]
  [role : (& str)]
  [file-name : (& str)]
  [mode : rooted.FileMode]
  [data : (& bytes)]) : (__tl_dyn-array txn.RecordSupportRef)
  (let
    [cfg (txn.default-stage-config)]
    [plan (make-single-plan role file-name mode)]
    (match (txn.begin-stage out-dir (& cfg) (& plan) rooted.never-cancelled)
      [(BeginStageErr _) (io.panic "begin-stage failed")]
      [(BeginStageOk begun)
        (match (txn.begin-populating begun rooted.never-cancelled)
          [(PopulatingErr _) (io.panic "begin-populating failed")]
          [(PopulatingOk pop0)
            (let
              [pop : txn.PopulatingStage pop0]
              (unless
                (txn.report-ok?
                  (&
                    (txn.open-component-writer!
                      (&mut pop)
                      role
                      rooted.never-cancelled)))
                (io.panic "begin-component-write failed"))
              (let
                [total : i64 (byte_buf.bytes-length data)]
                [off : i64 0]
                (while (< off total)
                  (let
                    [rem : i64 (- total off)]
                    [chunk : i64
                      (if (> rem 65536)
                        65536
                        rem)]
                    [view (byte_buf.bytes-slice-view data off chunk)]
                    (unless
                      (txn.report-ok?
                        (&
                          (txn.write-component-chunk!
                            (&mut pop)
                            view
                            rooted.never-cancelled)))
                      (io.panic "write-component-chunk failed"))
                    (+= off chunk))))
              (unless
                (txn.report-ok?
                  (&
                    (txn.finish-component-write!
                      (&mut pop)
                      rooted.never-cancelled)))
                (io.panic "finish-component-write failed"))
              (match (txn.seal-stage pop rooted.never-cancelled)
                [(SealStageErr _) (io.panic "seal-stage failed")]
                [(SealStageOk sealed)
                  (match (txn.verify-stage
                    sealed
                    txn.accept-all-verifier
                    rooted.never-cancelled)
                    [(VerifyStageErr _) (io.panic "verify-stage failed")]
                    [(VerifyStageOk verified)
                      (let
                        [sreq
                          (txn.default-support-dir-request
                            dir-name
                            (txn.FileData))]
                        (match (txn.publish-support!
                          verified
                          (& sreq)
                          txn.accept-all-verifier
                          txn.accept-all-cross-verifier
                          rooted.never-cancelled)
                          [(PublishSupportErr _)
                            (io.panic "publish-support failed")]
                          [(PublishSupportOk pub)
                            (let
                              [refs (txn.build-record-support-refs (& pub))]
                              [_ (txn.abort-published-support! pub)]
                              refs)]))])]))])])))

(define (publish-two-components-files!
  [out-dir : (& str)]
  [role-a : (& str)]
  [name-a : (& str)]
  [data-a : (& bytes)]
  [role-b : (& str)]
  [name-b : (& str)]
  [data-b : (& bytes)]) : (__tl_dyn-array txn.RecordSupportRef)
  (let
    [cfg (txn.default-stage-config)]
    [specs : (__tl_dyn-array txn.ComponentSpec)
      (__tl_make-array txn.ComponentSpec 2)]
    (set! (array-ref specs 0) (one-spec role-a name-a rooted.RegularFile))
    (set! (array-ref specs 1) (one-spec role-b name-b rooted.PrivateFile))
    (match (txn.make-plan (& specs))
      [(PlanErr _ _) (io.panic "make-plan two failed")]
      [(PlanOk plan)
        (match (txn.begin-stage out-dir (& cfg) (& plan) rooted.never-cancelled)
          [(BeginStageErr _) (io.panic "begin two failed")]
          [(BeginStageOk begun)
            (match (txn.begin-populating begun rooted.never-cancelled)
              [(PopulatingErr _) (io.panic "pop two failed")]
              [(PopulatingOk pop0)
                (let
                  [pop : txn.PopulatingStage pop0]
                  (unless
                    (txn.report-ok?
                      (&
                        (txn.open-component-writer!
                          (&mut pop)
                          role-a
                          rooted.never-cancelled)))
                    (io.panic "begin a"))
                  (unless
                    (txn.report-ok?
                      (&
                        (txn.write-component-chunk!
                          (&mut pop)
                          data-a
                          rooted.never-cancelled)))
                    (io.panic "write a"))
                  (unless
                    (txn.report-ok?
                      (&
                        (txn.finish-component-write!
                          (&mut pop)
                          rooted.never-cancelled)))
                    (io.panic "finish a"))
                  (unless
                    (txn.report-ok?
                      (&
                        (txn.open-component-writer!
                          (&mut pop)
                          role-b
                          rooted.never-cancelled)))
                    (io.panic "begin b"))
                  (unless
                    (txn.report-ok?
                      (&
                        (txn.write-component-chunk!
                          (&mut pop)
                          data-b
                          rooted.never-cancelled)))
                    (io.panic "write b"))
                  (unless
                    (txn.report-ok?
                      (&
                        (txn.finish-component-write!
                          (&mut pop)
                          rooted.never-cancelled)))
                    (io.panic "finish b"))
                  (match (txn.seal-stage pop rooted.never-cancelled)
                    [(SealStageErr _) (io.panic "seal two")]
                    [(SealStageOk sealed)
                      (match (txn.verify-stage
                        sealed
                        txn.accept-all-verifier
                        rooted.never-cancelled)
                        [(VerifyStageErr _) (io.panic "verify two")]
                        [(VerifyStageOk verified)
                          (let
                            [targets : (__tl_dyn-array txn.SupportFileTarget)
                              (__tl_make-array txn.SupportFileTarget 2)]
                            (set!
                              (array-ref targets 0)
                              (txn.SupportFileTarget
                                (string.copy role-a)
                                (string.copy name-a)))
                            (set!
                              (array-ref targets 1)
                              (txn.SupportFileTarget
                                (string.copy role-b)
                                (string.copy name-b)))
                            (let
                              [sreq
                                (txn.default-support-files-request
                                  targets
                                  (txn.FileData))]
                              (match (txn.publish-support!
                                verified
                                (& sreq)
                                txn.accept-all-verifier
                                txn.accept-all-cross-verifier
                                rooted.never-cancelled)
                                [(PublishSupportErr _) (io.panic "pub two")]
                                [(PublishSupportOk pub)
                                  (let
                                    [refs
                                      (txn.build-record-support-refs (& pub))]
                                    [_ (txn.abort-published-support! pub)]
                                    refs)])))])]))])])])))

(define (resolve-refs-checked
  [out-dir : (& str)]
  [refs : (& (__tl_dyn-array txn.RecordSupportRef))]) : txn.VerifiedSupportGeneration
  (with
    ([parent
        (rooted.open-root out-dir rooted.never-cancelled)
        rooted.drop-directory])
    (test.assert-true
      (rooted.ok? (rooted.directory-status (& parent)).operation)
      "open out-dir root")
    (match (txn.resolve-record-support-refs!
      (& parent)
      refs
      0
      txn.accept-all-verifier
      txn.accept-all-cross-verifier
      rooted.never-cancelled)
      [(ResolveSupportErr _) (io.panic "resolve-record-support-refs failed")]
      [(ResolveSupportOk gen)
        (let
          [_ (rooted.close-directory! (&mut parent))]
          gen)])))

(define (windows-cmd-path) : String
  (match (env.get "ComSpec")
    [(EnvSomeString path)
      (if (> (string.string-length (& path)) 0)
        path
        (string.copy "C:\\Windows\\System32\\cmd.exe"))]
    [(EnvNoString) (string.copy "C:\\Windows\\System32\\cmd.exe")]))

(cfg
  windows
  (define (windows-backslashes [path : (& str)]) : String
    (let
      [n : i64 (string.string-length path)]
      [out : byte_buf.ByteBuf (byte_buf.with-capacity n)]
      (for [i (iterator.range 0 n)]
        (let
          [ch : char (string.char-at path i)]
          (set!
            out
            (byte_buf.push
              out
              (cast
                (if (= ch '/')
                  '\\'
                  ch)
                : u8)))))
      (byte_buf.to-string out))))

(define (make-test-executable-bytes [_body-linux : (& str)]) : byte_buf.ByteBuf
  (cfg
    windows
    (let
      [cmd : String (windows-cmd-path)]
      (match (io.try-read-file (& cmd))
        [(OkIoBytes data) data]
        [(ErrIoBytes why) (io.panic (io.error-message why))]))
    (byte_buf.from-string (string.copy _body-linux))))

(define (test-exec-dest-name [base : (& str)]) : String
  (cfg windows (cat.str-cat (string.copy base) ".exe") (string.copy base)))

(define (make-concat-command [paths : (& (__tl_dyn-array String))]) : process.ProcessCommand
  (let
    [n : i64 (array-length (deref paths))]
    (cfg
      windows
      (let
        [cmd : process.ProcessCommand
          (process.command-with-arg
            (process.command (windows-cmd-path) (process.args-empty))
            "/C")]
        [script : String ""]
        (for [i (iterator.range 0 n)]
          (let
            [part : String
              (cat.str-cat
                "type "
                (windows-backslashes (& (array-ref (deref paths) i))))]
            (set!
              script
              (if (= i 0)
                part
                (cat.str-cat script "&& " part)))))
        (process.command-with-arg cmd script))
      (let
        [cmd : process.ProcessCommand
          (process.command-with-arg
            (process.command-with-arg
              (process.command-with-arg
                (process.command (string.copy "/bin/sh") (process.args-empty))
                "-c")
              "cat \"$@\"")
            "--")]
        (for [i (iterator.range 0 n)]
          (set!
            cmd
            (process.command-with-arg
              cmd
              (string.copy (& (array-ref (deref paths) i))))))
        cmd))))

;; Cancel counters (pure arithmetic globals — zero syscalls/crypto_random!)
(define test-cancel-countdown : i64
  0)
(define test-cancel-polls : i64
  0)

(define (cancel-always) : bool
  true)

(define (cancel-after-countdown) : bool
  (if (<= test-cancel-countdown 0)
    true
    (begin
      (-= test-cancel-countdown 1)
      false)))

(define (cancel-count-and-continue) : bool
  (+= test-cancel-polls 1)
  false)

(define (cancel-count-after-countdown) : bool
  (+= test-cancel-polls 1)
  (if (<= test-cancel-countdown 0)
    true
    (begin
      (-= test-cancel-countdown 1)
      false)))

(define test-stream-remaining : i64
  0)
(define test-stream-seed : i64
  0)

(define (stream-pattern-source [buf : (&mut bytes)] [cap : i64]) : txn.StreamReadStep
  (when (<= test-stream-remaining 0) (return (txn.StreamEof)))
  (let
    [take : i64
      (if (< test-stream-remaining cap)
        test-stream-remaining
        cap)]
    [fill : u8 (cast (% (+ test-stream-seed 29) 251) : u8)]
    (for [i (iterator.range 0 take)]
      (byte_buf.bytes-set! buf i fill))
    (-= test-stream-remaining take)
    (+= test-stream-seed 1)
    (txn.StreamBytes take)))

;; ============================================================================
;; 1. Direct Zero-Copy VerifiedSupportGeneration Resolution & Reads
;; ============================================================================
(test
  direct-zero-copy-generation-read-dir-and-files
  (let
    [root (make-test-root "typelisp-snap-direct")]
    [out-dir (join-path (& root) "out")]
    (make-dir-checked (& out-dir))
    (let
      [payload-dir (byte_buf.from-string "direct-dir-zero-copy-bytes")]
      [refs-dir
        (publish-one-component-dir!
          (& out-dir)
          "gen-direct-1"
          "archive"
          "libdirect.a"
          rooted.RegularFile
          (byte_buf.as-bytes (& payload-dir)))]
      [refs-files
        (publish-two-components-files!
          (& out-dir)
          "alpha"
          "alpha.a"
          (byte_buf.str-as-bytes "ALPHA-BYTES")
          "beta"
          "beta.meta"
          (byte_buf.str-as-bytes "BETA-BYTES"))]
      (with
        ([gen-dir
            (resolve-refs-checked (& out-dir) (& refs-dir))
            txn.drop-verified-generation])
        (test.assert-true
          (txn.generation-is-directory? (& gen-dir))
          "dir mode preserved")
        (test.assert-i64-eq
          (txn.generation-component-count (& gen-dir))
          1
          "1 component in dir generation")
        (test.assert-true
          (string.eq
            (txn.generation-support-dir-name (& gen-dir))
            "gen-direct-1")
          "support dir name matches")
        ;; Direct zero-copy read through retained rooted.Reader!
        (let
          [buf (byte_buf.from-array (__tl_make-array u8 64))]
          (match (txn.generation-read-into!
            (&mut gen-dir)
            0
            (byte_buf.as-mut-bytes (&mut buf))
            64
            rooted.continue-read)
            [(Ok n)
              (test.assert-i64-eq n 26 "read exact 26 bytes directly")
              (test.assert-true
                (string.eq
                  (&
                    (byte_buf.to-string
                      (byte_buf.from-bytes
                        (byte_buf.bytes-slice-view
                          (byte_buf.as-bytes (& buf))
                          0
                          n))))
                  "direct-dir-zero-copy-bytes")
                "direct zero-copy bytes match")]
            [(Err _) (test.assert-true false "direct read failed")])
          (test.assert-true
            (rooted.ok?
              (txn.generation-rewind-reader!
                (&mut gen-dir)
                0
                rooted.continue-read))
            "direct rewind succeeds"))
        (test.assert-true
          (rooted.ok? (txn.close-verified-generation-in-place! (&mut gen-dir)))
          "close in place ok")
        (test.assert-true (txn.generation-closed? (& gen-dir)) "marked closed")
        (test.assert-i64-eq
          (txn.generation-find-role (& gen-dir) "archive")
          -1
          "closed find-role returns -1")
        (let
          [buf (byte_buf.from-array (__tl_make-array u8 8))]
          (test.assert-true
            (match (txn.generation-read-into!
              (&mut gen-dir)
              0
              (byte_buf.as-mut-bytes (&mut buf))
              8
              rooted.continue-read)
              [(Err (Closed)) true]
              [_ false])
            "closed generation read returns Closed")))
      (with
        ([gen-files
            (resolve-refs-checked (& out-dir) (& refs-files))
            txn.drop-verified-generation])
        (test.assert-true
          (not (txn.generation-is-directory? (& gen-files)))
          "files mode preserved")
        (test.assert-i64-eq
          (txn.generation-component-count (& gen-files))
          2
          "2 components in files generation")
        (test.assert-true
          (rooted.ok?
            (txn.close-verified-generation-in-place! (&mut gen-files)))
          "files generation closes cleanly")))
    (cleanup-test-tree (& root))))

;; ============================================================================
;; 2. Single-Executable Run Snapshot + Real Child Process Execution
;; ============================================================================
(test
  single-executable-run-snapshot-executes-and-cleans
  (let
    [root (make-test-root "typelisp-snap-run")]
    [out-dir (join-path (& root) "out")]
    [scratch-root (join-path (& root) "scratch")]
    (make-dir-checked (& out-dir))
    (make-dir-checked (& scratch-root))
    (let
      [exe-bytes
        (make-test-executable-bytes
          "#!/bin/sh\necho \"snap-exec:$1\"\nexit 0\n")]
      [exe-name (test-exec-dest-name "app-runner")]
      [refs
        (publish-one-component-dir!
          (& out-dir)
          "gen-run-1"
          "executable"
          (& exe-name)
          rooted.ExecutableFile
          (byte_buf.as-bytes (& exe-bytes)))]
      [cfg (snap.default-snapshot-config)]
      (with
        ([gen
            (resolve-refs-checked (& out-dir) (& refs))
            txn.drop-verified-generation])
        (match (snap.materialize-run-snapshot!
          (& scratch-root)
          (& cfg)
          (&mut gen)
          "main-exe"
          "executable"
          (& exe-name)
          rooted.never-cancelled)
          [(SnapshotErr _) (test.assert-true false "materialize-run failed")]
          [(SnapshotOkResult snapshot)
            (let
              [scratch-dir-path : String
                (string.copy (snap.snapshot-scratch-dir-path (& snapshot)))]
              [exe-path : String
                (string.copy
                  (snap.snapshot-path-for-role (& snapshot) "main-exe"))]
              (test.assert-i64-eq
                (snap.snapshot-entry-count (& snapshot))
                1
                "run snapshot has exactly 1 entry")
              (test.assert-true
                (entry-exists? (& exe-path))
                "materialized executable exists while snapshot live")
              ;; On Linux, confirm exact 0755 executable mode on scratch file.
              (cfg
                (not windows)
                (with
                  ([sdir
                      (rooted.inspect-root (& scratch-dir-path))
                      rooted.drop-directory])
                  (with
                    ([r
                        (rooted.open-reader
                          (& sdir)
                          (& exe-name)
                          rooted.continue-read)
                        rooted.drop-reader])
                    (let
                      [rs (rooted.reader-snapshot (& r) rooted.continue-read)]
                      (test.assert-true
                        rs.executable
                        "scratch exe is executable")
                      (test.assert-i64-eq
                        rs.permissions
                        493
                        "scratch exe mode is 0755")
                      (let
                        [_rc (rooted.close-reader! (&mut r))]
                        [_dc (rooted.close-directory! (&mut sdir))]
                        unit))))
                unit)
              ;; Execute the materialized binary directly through `run-executable-snapshot!`.
              (let
                [argv : process.ProcessStringList
                  (cfg
                    windows
                    (process.args-cons
                      "/c"
                      (process.args-single "echo snap-exec:arg42"))
                    (process.args-single "arg42"))]
                [rep : snap.SnapshotProcessReport
                  (snap.run-executable-snapshot!
                    snapshot
                    argv
                    (process.ProcessNoString)
                    (process.env-empty)
                    rooted.never-cancelled)]
                (test.assert-true
                  (snap.process-report-fully-clean? (& rep))
                  "run-executable-snapshot succeeded and cleaned")
                (test.assert-true
                  (string.contains (& rep.stdout) "snap-exec:arg42")
                  "stdout came from materialized executable")
                (test.assert-true
                  (not (entry-exists? (& scratch-dir-path)))
                  "scratch directory removed after run")
                (test.assert-i64-eq
                  (dir-entry-count (& scratch-root))
                  0
                  "scratch root completely empty")))])))
    (cleanup-test-tree (& root))))

;; ============================================================================
;; 3. Multi-Archive Ordered Link Snapshot Across Multiple Resolved Generations
;; ============================================================================
(test
  multi-generation-ordered-link-snapshot-preserves-order
  (let
    [root (make-test-root "typelisp-snap-link")]
    [out-dir (join-path (& root) "out")]
    [scratch-root (join-path (& root) "scratch")]
    (make-dir-checked (& out-dir))
    (make-dir-checked (& scratch-root))
    (let
      [refs-z
        (publish-one-component-dir!
          (& out-dir)
          "gen-libz"
          "archive"
          "libz.a"
          rooted.RegularFile
          (byte_buf.str-as-bytes "[LIB-Z]"))]
      [refs-a
        (publish-one-component-dir!
          (& out-dir)
          "gen-liba"
          "archive"
          "liba.a"
          rooted.RegularFile
          (byte_buf.str-as-bytes "[LIB-A]"))]
      [refs-m
        (publish-one-component-dir!
          (& out-dir)
          "gen-libm"
          "archive"
          "libm.a"
          rooted.PrivateFile
          (byte_buf.str-as-bytes "[LIB-M]"))]
      [cfg (snap.default-snapshot-config)]
      (with
        ([gen-z
            (resolve-refs-checked (& out-dir) (& refs-z))
            txn.drop-verified-generation]
          [gen-a
            (resolve-refs-checked (& out-dir) (& refs-a))
            txn.drop-verified-generation]
          [gen-m
            (resolve-refs-checked (& out-dir) (& refs-m))
            txn.drop-verified-generation])
        (match (snap.begin-snapshot-session
          (& scratch-root)
          (& cfg)
          rooted.never-cancelled)
          [(SnapshotSessionErr _) (test.assert-true false "begin session")]
          [(SnapshotSessionOk sess0)
            (let
              [sess : snap.SnapshotSession sess0]
              [r0
                (snap.SnapshotComponentRequest
                  "dep-z"
                  "archive"
                  "01-libz.a"
                  (snap.ReadOnlyInput))]
              [r1
                (snap.SnapshotComponentRequest
                  "dep-a"
                  "archive"
                  "02-liba.a"
                  (snap.ReadOnlyInput))]
              [r2
                (snap.SnapshotComponentRequest
                  "dep-m"
                  "archive"
                  "03-libm.a"
                  (snap.ReadOnlyInput))]
              (test.assert-true
                (snap.report-ok?
                  (&
                    (snap.add-generation-component!
                      (&mut sess)
                      (&mut gen-z)
                      (& r0)
                      rooted.never-cancelled)))
                "add dep-z")
              (test.assert-true
                (snap.report-ok?
                  (&
                    (snap.add-generation-component!
                      (&mut sess)
                      (&mut gen-a)
                      (& r1)
                      rooted.never-cancelled)))
                "add dep-a")
              (test.assert-true
                (snap.report-ok?
                  (&
                    (snap.add-generation-component!
                      (&mut sess)
                      (&mut gen-m)
                      (& r2)
                      rooted.never-cancelled)))
                "add dep-m")
              (match (snap.finalize-snapshot! sess rooted.never-cancelled)
                [(SnapshotErr _) (test.assert-true false "finalize link snap")]
                [(SnapshotOkResult snapshot)
                  (let
                    [_sdir-path : String
                      (string.copy
                        (snap.snapshot-scratch-dir-path (& snapshot)))]
                    (test.assert-i64-eq
                      (snap.snapshot-entry-count (& snapshot))
                      3
                      "3 ordered link entries")
                    ;; Exact non-alphabetical logical link order preserved!
                    (test.assert-true
                      (string.eq
                        (snap.snapshot-logical-role-at (& snapshot) 0)
                        "dep-z")
                      "order 0 = dep-z")
                    (test.assert-true
                      (string.eq
                        (snap.snapshot-logical-role-at (& snapshot) 1)
                        "dep-a")
                      "order 1 = dep-a")
                    (test.assert-true
                      (string.eq
                        (snap.snapshot-logical-role-at (& snapshot) 2)
                        "dep-m")
                      "order 2 = dep-m")
                    ;; On Linux, verify ReadOnlyInput is non-executable 0600.
                    (cfg
                      (not windows)
                      (with
                        ([sdir
                            (rooted.inspect-root (& _sdir-path))
                            rooted.drop-directory])
                        (with
                          ([r
                              (rooted.open-reader
                                (& sdir)
                                "01-libz.a"
                                rooted.continue-read)
                              rooted.drop-reader])
                          (let
                            [rs
                              (rooted.reader-snapshot
                                (& r)
                                rooted.continue-read)]
                            (test.assert-true
                              (not rs.executable)
                              "ReadOnlyInput is not executable")
                            (test.assert-i64-eq
                              rs.permissions
                              384
                              "ReadOnlyInput mode is 0600")
                            (let
                              [_rc (rooted.close-reader! (&mut r))]
                              [_dc (rooted.close-directory! (&mut sdir))]
                              unit))))
                      unit)
                    ;; Run external consumer reading all 3 paths in exact logical order.
                    (let
                      [rep : snap.SnapshotProcessReport
                        (snap.run-with-snapshot!
                          snapshot
                          (lambda ([s : (& snap.ConsumerSnapshot)]) : process.ProcessCommand
                            (let
                              [paths (snap.snapshot-ordered-paths s)]
                              (make-concat-command (& paths))))
                          rooted.never-cancelled)]
                      (test.assert-true
                        (snap.process-report-fully-clean? (& rep))
                        "ordered link consumer succeeded and cleaned")
                      (test.assert-true
                        (string.eq (& rep.stdout) "[LIB-Z][LIB-A][LIB-M]")
                        "external tool saw exact ordered bytes")
                      (test.assert-i64-eq
                        (dir-entry-count (& scratch-root))
                        0
                        "scratch dir cleaned after link")))]))])))
    (cleanup-test-tree (& root))))

;; ============================================================================
;; 4. Admission & Validation Rejections (Collisions, Unsafe Names, Modes, Closed)
;; ============================================================================
(test
  admission-rejects-collisions-unsafe-names-modes-and-closed-owners
  (let
    [root (make-test-root "typelisp-snap-reject")]
    [out-dir (join-path (& root) "out")]
    [scratch-root (join-path (& root) "scratch")]
    (make-dir-checked (& out-dir))
    (make-dir-checked (& scratch-root))
    (let
      [refs-lib
        (publish-one-component-dir!
          (& out-dir)
          "gen-lib"
          "archive"
          "libfoo.a"
          rooted.RegularFile
          (byte_buf.str-as-bytes "ARCHIVE-BYTES"))]
      [refs-exe
        (publish-one-component-dir!
          (& out-dir)
          "gen-exe"
          "binary"
          "tool"
          rooted.ExecutableFile
          (byte_buf.str-as-bytes "#!/bin/sh\nexit 0\n"))]
      [cfg (snap.default-snapshot-config)]
      ;; Invalid scratch parent & config rejected before touching fs.
      (test.assert-true
        (match (snap.begin-snapshot-session "" (& cfg) rooted.never-cancelled)
          [(SnapshotSessionErr rep)
            (match rep.primary
              [(InvalidScratchParent) true]
              [_ false])]
          [(SnapshotSessionOk s)
            (let
              [_ (snap.abort-snapshot-session! s)]
              false)])
        "empty scratch parent rejected")
      (let
        [bad-cfg
          (snap.SnapshotConfig
            "-badflag"
            16
            0
            false
            (snap.RandomScratchNames)
            (snap.SnapshotFaultNone))]
        (test.assert-true
          (match (snap.begin-snapshot-session
            (& scratch-root)
            (& bad-cfg)
            rooted.never-cancelled)
            [(SnapshotSessionErr rep)
              (match rep.primary
                [(InvalidSnapshotConfig) true]
                [_ false])]
            [(SnapshotSessionOk s)
              (let
                [_ (snap.abort-snapshot-session! s)]
                false)])
          "flag-like scratch prefix rejected"))
      (with
        ([gen-lib
            (resolve-refs-checked (& out-dir) (& refs-lib))
            txn.drop-verified-generation]
          [gen-exe
            (resolve-refs-checked (& out-dir) (& refs-exe))
            txn.drop-verified-generation])
        ;; Empty finalize rejected cleanly.
        (match (snap.begin-snapshot-session
          (& scratch-root)
          (& cfg)
          rooted.never-cancelled)
          [(SnapshotSessionErr _) (test.assert-true false "begin empty")]
          [(SnapshotSessionOk sess)
            (test.assert-true
              (match (snap.finalize-snapshot! sess rooted.never-cancelled)
                [(SnapshotErr rep)
                  (and
                    (match rep.primary
                      [(EmptySnapshot) true]
                      [_ false])
                    (snap.cleanup-ok? (& rep.cleanup)))]
                [(SnapshotOkResult s)
                  (let
                    [_ (snap.close-snapshot! s)]
                    false)])
              "empty session finalize rejected with clean cleanup")])
        ;; Duplicate logical role rejected.
        (let
          [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
            (__tl_make-array snap.SnapshotComponentRequest 2)]
          (set!
            (array-ref reqs 0)
            (snap.SnapshotComponentRequest
              "dup"
              "archive"
              "a.a"
              (snap.ReadOnlyInput)))
          (set!
            (array-ref reqs 1)
            (snap.SnapshotComponentRequest
              "dup"
              "archive"
              "b.a"
              (snap.ReadOnlyInput)))
          (test.assert-true
            (match (snap.materialize-from-generation!
              (& scratch-root)
              (& cfg)
              (&mut gen-lib)
              (& reqs)
              rooted.never-cancelled)
              [(SnapshotErr rep)
                (and
                  (match rep.primary
                    [(DuplicateLogicalRole) true]
                    [_ false])
                  (snap.cleanup-ok? (& rep.cleanup)))]
              [(SnapshotOkResult s)
                (let
                  [_ (snap.close-snapshot! s)]
                  false)])
            "duplicate logical role rejected"))
        ;; Exact duplicate dest name rejected.
        (let
          [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
            (__tl_make-array snap.SnapshotComponentRequest 2)]
          (set!
            (array-ref reqs 0)
            (snap.SnapshotComponentRequest
              "r1"
              "archive"
              "same.a"
              (snap.ReadOnlyInput)))
          (set!
            (array-ref reqs 1)
            (snap.SnapshotComponentRequest
              "r2"
              "archive"
              "same.a"
              (snap.ReadOnlyInput)))
          (test.assert-true
            (match (snap.materialize-from-generation!
              (& scratch-root)
              (& cfg)
              (&mut gen-lib)
              (& reqs)
              rooted.never-cancelled)
              [(SnapshotErr rep)
                (match rep.primary
                  [(DuplicateDestName) true]
                  [_ false])]
              [(SnapshotOkResult s)
                (let
                  [_ (snap.close-snapshot! s)]
                  false)])
            "exact duplicate dest name rejected"))
        ;; Windows case-insensitive collision rejected on EVERY OS!
        (let
          [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
            (__tl_make-array snap.SnapshotComponentRequest 2)]
          (set!
            (array-ref reqs 0)
            (snap.SnapshotComponentRequest
              "r1"
              "archive"
              "LibFoo.a"
              (snap.ReadOnlyInput)))
          (set!
            (array-ref reqs 1)
            (snap.SnapshotComponentRequest
              "r2"
              "archive"
              "libfoo.a"
              (snap.ReadOnlyInput)))
          (test.assert-true
            (match (snap.materialize-from-generation!
              (& scratch-root)
              (& cfg)
              (&mut gen-lib)
              (& reqs)
              rooted.never-cancelled)
              [(SnapshotErr rep)
                (and
                  (match rep.primary
                    [(CaseInsensitiveDestCollision) true]
                    [_ false])
                  (snap.cleanup-ok? (& rep.cleanup)))]
              [(SnapshotOkResult s)
                (let
                  [_ (snap.close-snapshot! s)]
                  false)])
            "Windows case-insensitive dest collision rejected"))
        ;; Unsafe dest names: absolute paths, traversal, reserved Windows device
        ;; names, option flags, arbitrary tool text, trailing dot/space.
        (let
          [bad-names : (__tl_dyn-array String) (__tl_make-array String 12)]
          (set! (array-ref bad-names 0) "")
          (set! (array-ref bad-names 1) "..")
          (set! (array-ref bad-names 2) "/etc/passwd")
          (set! (array-ref bad-names 3) "C:\\Windows\\a.a")
          (set! (array-ref bad-names 4) "sub/lib.a")
          (set! (array-ref bad-names 5) "-Wl,--rpath=.")
          (set! (array-ref bad-names 6) "lib.a;rm")
          (set! (array-ref bad-names 7) "lib with space.a")
          (set! (array-ref bad-names 8) "CON.a")
          (set! (array-ref bad-names 9) "nul")
          (set! (array-ref bad-names 10) "com1.lib")
          (set! (array-ref bad-names 11) "trailing.")
          (for [i (iterator.range 0 12)]
            (let
              [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
                (__tl_make-array snap.SnapshotComponentRequest 1)]
              (set!
                (array-ref reqs 0)
                (snap.SnapshotComponentRequest
                  "ok-role"
                  "archive"
                  (string.copy (& (array-ref bad-names i)))
                  (snap.ReadOnlyInput)))
              (test.assert-true
                (match (snap.materialize-from-generation!
                  (& scratch-root)
                  (& cfg)
                  (&mut gen-lib)
                  (& reqs)
                  rooted.never-cancelled)
                  [(SnapshotErr rep)
                    (match rep.primary
                      [(InvalidDestName) true]
                      [_ false])]
                  [(SnapshotOkResult s)
                    (let
                      [_ (snap.close-snapshot! s)]
                      false)])
                "unsafe dest name rejected"))))
        ;; Unsafe logical role (absolute path / tool text) rejected.
        (let
          [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
            (__tl_make-array snap.SnapshotComponentRequest 1)]
          (set!
            (array-ref reqs 0)
            (snap.SnapshotComponentRequest
              "-lfoo;bad"
              "archive"
              "ok.a"
              (snap.ReadOnlyInput)))
          (test.assert-true
            (match (snap.materialize-from-generation!
              (& scratch-root)
              (& cfg)
              (&mut gen-lib)
              (& reqs)
              rooted.never-cancelled)
              [(SnapshotErr rep)
                (match rep.primary
                  [(InvalidLogicalRole) true]
                  [_ false])]
              [(SnapshotOkResult s)
                (let
                  [_ (snap.close-snapshot! s)]
                  false)])
            "unsafe logical role rejected"))
        ;; Unsupported modes: ExecutableCandidate on RegularFile AND ReadOnlyInput on ExecutableFile.
        (test.assert-true
          (match (snap.materialize-run-snapshot!
            (& scratch-root)
            (& cfg)
            (&mut gen-lib)
            "run"
            "archive"
            "fake-exe"
            rooted.never-cancelled)
            [(SnapshotErr rep)
              (match rep.primary
                [(UnsupportedMode) true]
                [_ false])]
            [(SnapshotOkResult s)
              (let
                [_ (snap.close-snapshot! s)]
                false)])
          "ExecutableCandidate on RegularFile rejected")
        (let
          [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
            (__tl_make-array snap.SnapshotComponentRequest 1)]
          (set!
            (array-ref reqs 0)
            (snap.SnapshotComponentRequest
              "as-input"
              "binary"
              "bin.a"
              (snap.ReadOnlyInput)))
          (test.assert-true
            (match (snap.materialize-from-generation!
              (& scratch-root)
              (& cfg)
              (&mut gen-exe)
              (& reqs)
              rooted.never-cancelled)
              [(SnapshotErr rep)
                (match rep.primary
                  [(UnsupportedMode) true]
                  [_ false])]
              [(SnapshotOkResult s)
                (let
                  [_ (snap.close-snapshot! s)]
                  false)])
            "ReadOnlyInput on ExecutableFile rejected"))
        ;; Unadmitted component role rejected.
        (let
          [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
            (__tl_make-array snap.SnapshotComponentRequest 1)]
          (set!
            (array-ref reqs 0)
            (snap.SnapshotComponentRequest
              "missing"
              "does-not-exist"
              "x.a"
              (snap.ReadOnlyInput)))
          (test.assert-true
            (match (snap.materialize-from-generation!
              (& scratch-root)
              (& cfg)
              (&mut gen-lib)
              (& reqs)
              rooted.never-cancelled)
              [(SnapshotErr rep)
                (match rep.primary
                  [(UnadmittedComponent) true]
                  [_ false])]
              [(SnapshotOkResult s)
                (let
                  [_ (snap.close-snapshot! s)]
                  false)])
            "unadmitted source role rejected"))
        ;; Closed source generation owner rejected.
        (test.assert-true
          (rooted.ok? (txn.close-verified-generation-in-place! (&mut gen-lib)))
          "close gen-lib")
        (let
          [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
            (__tl_make-array snap.SnapshotComponentRequest 1)]
          (set!
            (array-ref reqs 0)
            (snap.SnapshotComponentRequest
              "r"
              "archive"
              "x.a"
              (snap.ReadOnlyInput)))
          (test.assert-true
            (match (snap.materialize-from-generation!
              (& scratch-root)
              (& cfg)
              (&mut gen-lib)
              (& reqs)
              rooted.never-cancelled)
              [(SnapshotErr rep)
                (match rep.primary
                  [(SourceOwnerClosed) true]
                  [_ false])]
              [(SnapshotOkResult s)
                (let
                  [_ (snap.close-snapshot! s)]
                  false)])
            "closed source owner rejected"))
        ;; Closed ConsumerSnapshot owner & double-close idempotency.
        (match (snap.materialize-run-snapshot!
          (& scratch-root)
          (& cfg)
          (&mut gen-exe)
          "run"
          "binary"
          "tool"
          rooted.never-cancelled)
          [(SnapshotErr _)
            (test.assert-true false "materialize for close test")]
          [(SnapshotOkResult snapshot0)
            (let
              [snapshot : snap.ConsumerSnapshot snapshot0]
              [c1 : snap.SnapshotCleanupReport
                (snap.close-snapshot-in-place! (&mut snapshot))]
              (test.assert-true c1.attempted "first close ran")
              (test.assert-true (snap.cleanup-ok? (& c1)) "first close ok")
              (test.assert-true (snap.snapshot-closed? (& snapshot)) "closed")
              (test.assert-i64-eq
                (snap.snapshot-entry-count (& snapshot))
                0
                "closed count 0")
              (test.assert-true
                (string.eq (snap.snapshot-path-at (& snapshot) 0) "")
                "closed path-at empty")
              (test.assert-true
                (string.eq (snap.snapshot-path-for-role (& snapshot) "run") "")
                "closed path-for-role empty")
              (let
                [exec-rep : snap.SnapshotProcessReport
                  (snap.exec-with-live-snapshot
                    (& snapshot)
                    (lambda ([_s : (& snap.ConsumerSnapshot)]) : process.ProcessCommand
                      (process.command
                        (string.copy "nope")
                        (process.args-empty)))
                    rooted.never-cancelled)]
                (test.assert-true
                  (match exec-rep.status
                    [(ProcessSnapshotClosed) true]
                    [_ false])
                  "closed snapshot refuses process start")
                (test.assert-true (not exec-rep.started) "never started"))
              (let
                [c2 : snap.SnapshotCleanupReport
                  (snap.close-snapshot! snapshot)]
                (test.assert-true
                  (not c2.attempted)
                  "second close is idempotent no-op")))])))
    (test.assert-i64-eq
      (dir-entry-count (& scratch-root))
      0
      "no leaked scratch dirs after rejections")
    (cleanup-test-tree (& root))))

;; ============================================================================
;; 5. Exclusive Scratch Directory Retries, Collisions, Exhaustion & Cancel
;; ============================================================================
(test
  exclusive-scratch-retries-collisions-and-cancel
  (let
    [root (make-test-root "typelisp-snap-retry")]
    [out-dir (join-path (& root) "out")]
    [scratch-root (join-path (& root) "scratch")]
    (make-dir-checked (& out-dir))
    (make-dir-checked (& scratch-root))
    ;; Pre-create colliding directories with outside sentinel files.
    (let
      [c0 (join-path (& scratch-root) "same-pid-0")]
      [c1 (join-path (& scratch-root) "same-pid-1")]
      [sent0 (join-path (& c0) "sentinel.txt")]
      [sent1 (join-path (& c1) "sentinel.txt")]
      (make-dir-checked (& c0))
      (make-dir-checked (& c1))
      (write-raw-file (& sent0) "SENTINEL-0")
      (write-raw-file (& sent1) "SENTINEL-1")
      (let
        [refs
          (publish-one-component-dir!
            (& out-dir)
            "gen-r"
            "archive"
            "lib.a"
            rooted.RegularFile
            (byte_buf.str-as-bytes "RETRY-OK"))]
        [names : (__tl_dyn-array String) (__tl_make-array String 3)]
        (set! (array-ref names 0) "same-pid-0")
        (set! (array-ref names 1) "same-pid-1")
        (set! (array-ref names 2) "same-pid-2")
        (let
          [cfg
            (snap.SnapshotConfig
              "same-pid"
              4
              0
              false
              (snap.ScriptedScratchNames names)
              (snap.SnapshotFaultNone))]
          [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
            (__tl_make-array snap.SnapshotComponentRequest 1)]
          (set!
            (array-ref reqs 0)
            (snap.SnapshotComponentRequest
              "r"
              "archive"
              "lib.a"
              (snap.ReadOnlyInput)))
          (with
            ([gen
                (resolve-refs-checked (& out-dir) (& refs))
                txn.drop-verified-generation])
            ;; Retries skip same-pid-0 & same-pid-1 and exclusively create same-pid-2!
            (match (snap.materialize-from-generation!
              (& scratch-root)
              (& cfg)
              (&mut gen)
              (& reqs)
              rooted.never-cancelled)
              [(SnapshotErr _) (test.assert-true false "retry should succeed")]
              [(SnapshotOkResult snapshot)
                (test.assert-true
                  (string.contains
                    (snap.snapshot-scratch-dir-path (& snapshot))
                    "same-pid-2")
                  "selected third exclusive candidate")
                (let
                  [clean (snap.close-snapshot! snapshot)]
                  (test.assert-true (snap.cleanup-ok? (& clean)) "cleanup ok"))])
            ;; Colliding sentinel directories are completely untouched!
            (test.assert-true
              (string.eq (& (read-raw-string (& sent0))) "SENTINEL-0")
              "sentinel 0 untouched")
            (test.assert-true
              (string.eq (& (read-raw-string (& sent1))) "SENTINEL-1")
              "sentinel 1 untouched")
            ;; Exhaustion when all candidates collide.
            (let
              [ex-names : (__tl_dyn-array String) (__tl_make-array String 2)]
              (set! (array-ref ex-names 0) "same-pid-0")
              (set! (array-ref ex-names 1) "same-pid-1")
              (let
                [ex-cfg
                  (snap.SnapshotConfig
                    "same-pid"
                    2
                    0
                    false
                    (snap.ScriptedScratchNames ex-names)
                    (snap.SnapshotFaultNone))]
                (test.assert-true
                  (match (snap.begin-snapshot-session
                    (& scratch-root)
                    (& ex-cfg)
                    rooted.never-cancelled)
                    [(SnapshotSessionErr rep)
                      (match rep.primary
                        [(ScratchNameCollisionExhausted) true]
                        [_ false])]
                    [(SnapshotSessionOk s)
                      (let
                        [_ (snap.abort-snapshot-session! s)]
                        false)])
                  "collision exhaustion reported")))
            ;; Entropy failure.
            (let
              [ent-cfg
                (snap.SnapshotConfig
                  ".tl-snap"
                  4
                  0
                  false
                  (snap.RandomScratchNames)
                  (snap.SnapshotFaultEntropy))]
              (test.assert-true
                (match (snap.begin-snapshot-session
                  (& scratch-root)
                  (& ent-cfg)
                  rooted.never-cancelled)
                  [(SnapshotSessionErr rep)
                    (match rep.primary
                      [(ScratchEntropyFailure) true]
                      [_ false])]
                  [(SnapshotSessionOk s)
                    (let
                      [_ (snap.abort-snapshot-session! s)]
                      false)])
                "entropy failure reported"))
            ;; Cancel at every poll boundary (pre-open, inside open-root,
            ;; pre-create, and post-create): owned dir must never leak!
            (let
              [saw-cancelled : bool false]
              (for [k (iterator.range 0 6)]
                (let
                  [pc-names : (__tl_dyn-array String)
                    (__tl_make-array String 1)]
                  (set! (array-ref pc-names 0) "post-cancel-dir")
                  (let
                    [pc-cfg
                      (snap.SnapshotConfig
                        "pc"
                        2
                        0
                        false
                        (snap.ScriptedScratchNames pc-names)
                        (snap.SnapshotFaultNone))]
                    (set! test-cancel-countdown k)
                    (match (snap.begin-snapshot-session
                      (& scratch-root)
                      (& pc-cfg)
                      cancel-after-countdown)
                      [(SnapshotSessionErr rep)
                        (set! saw-cancelled true)
                        (test.assert-true
                          (and
                            (match rep.primary
                              [(Cancelled) true]
                              [_ false])
                            (snap.cleanup-ok? (& rep.cleanup)))
                          "cancel boundary cleans up owned dir")]
                      [(SnapshotSessionOk s)
                        (let
                          [c (snap.abort-snapshot-session! s)]
                          (test.assert-true
                            (snap.cleanup-ok? (& c))
                            "abort after countdown ok"))])
                    (test.assert-true
                      (not
                        (entry-exists?
                          (& (join-path (& scratch-root) "post-cancel-dir"))))
                      "no orphan dir left after cancel boundary"))))
              (test.assert-true saw-cancelled "exercised cancel boundaries"))))))
    (cleanup-test-tree (& root))))

;; ============================================================================
;; 6. Streaming Short Reads, All Fault/Verification Errors & No Partial Start
;; ============================================================================
(define (expect-materialize-failure
  [scratch-root : (& str)]
  [gen : (&mut txn.VerifiedSupportGeneration)]
  [fault : snap.SnapshotFault]
  [flush-files : bool]
  [max-bytes : i64]
  [cancel : (-> bool)]) : snap.SnapshotReport
  (let
    [cfg
      (snap.SnapshotConfig
        ".tl-snap"
        8
        max-bytes
        flush-files
        (snap.RandomScratchNames)
        fault)]
    [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
      (__tl_make-array snap.SnapshotComponentRequest 1)]
    (set!
      (array-ref reqs 0)
      (snap.SnapshotComponentRequest
        "blob"
        "blob"
        "blob.a"
        (snap.ReadOnlyInput)))
    (match (snap.materialize-from-generation!
      scratch-root
      (& cfg)
      gen
      (& reqs)
      cancel)
      [(SnapshotErr rep) rep]
      [(SnapshotOkResult s)
        (let
          [_ (snap.close-snapshot! s)]
          (io.panic "expected materialize failure"))])))

(test
  streaming-short-reads-and-every-distinct-fault-boundary
  (let
    [root (make-test-root "typelisp-snap-faults")]
    [out-dir (join-path (& root) "out")]
    [scratch-root (join-path (& root) "scratch")]
    (make-dir-checked (& out-dir))
    (make-dir-checked (& scratch-root))
    (let
      [data (make-pattern-bytes 150000 11)]
      [refs
        (publish-one-component-dir!
          (& out-dir)
          "gen-faults"
          "blob"
          "blob.a"
          rooted.RegularFile
          (byte_buf.as-bytes (& data)))]
      (with
        ([gen
            (resolve-refs-checked (& out-dir) (& refs))
            txn.drop-verified-generation])
        ;; Positive short reads (13 bytes per read across 150 KiB!) succeed!
        (let
          [short-cfg
            (snap.SnapshotConfig
              ".tl-snap"
              8
              0
              true
              (snap.RandomScratchNames)
              (snap.SnapshotFaultShortRead))]
          [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
            (__tl_make-array snap.SnapshotComponentRequest 1)]
          (set!
            (array-ref reqs 0)
            (snap.SnapshotComponentRequest
              "blob"
              "blob"
              "short.a"
              (snap.ReadOnlyInput)))
          (match (snap.materialize-from-generation!
            (& scratch-root)
            (& short-cfg)
            (&mut gen)
            (& reqs)
            rooted.never-cancelled)
            [(SnapshotErr _)
              (test.assert-true false "short reads must succeed")]
            [(SnapshotOkResult s)
              (let
                [p (snap.snapshot-path-at (& s) 0)]
                (match (io.try-read-file p)
                  [(OkIoBytes got)
                    (test.assert-i64-eq
                      (byte_buf.len (& got))
                      150000
                      "short-read copy exact length")]
                  [(ErrIoBytes _) (test.assert-true false "read short copy")])
                (test.assert-true
                  (snap.cleanup-ok? (& (snap.close-snapshot! s)))
                  "short-read cleanup ok"))]))
        ;; Every distinct streaming, seal, identity, and verify failure.
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultEarlyEof)
            false
            0
            rooted.never-cancelled).primary
            [(EarlyEof) true]
            [_ false])
          "EarlyEof distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultExtraBytes)
            false
            0
            rooted.never-cancelled).primary
            [(ExtraBytes) true]
            [_ false])
          "ExtraBytes distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultZeroProgress)
            false
            0
            rooted.never-cancelled).primary
            [(ZeroProgress) true]
            [_ false])
          "ZeroProgress distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultNone)
            false
            1024
            rooted.never-cancelled).primary
            [(SizeOverflow) true]
            [_ false])
          "SizeOverflow via max-component-bytes distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultOverflow)
            false
            0
            rooted.never-cancelled).primary
            [(SizeOverflow) true]
            [_ false])
          "SizeOverflow mid-stream distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultSourceIdentityBefore)
            false
            0
            rooted.never-cancelled).primary
            [(SourceIdentityChanged) true]
            [_ false])
          "SourceIdentityChanged before stream distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultSourceIdentityAfter)
            false
            0
            rooted.never-cancelled).primary
            [(SourceIdentityChanged) true]
            [_ false])
          "SourceIdentityChanged after stream distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultRewindFailure)
            false
            0
            rooted.never-cancelled).primary
            [(SourceRewindFailure _) true]
            [_ false])
          "SourceRewindFailure distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultReadFailure)
            false
            0
            rooted.never-cancelled).primary
            [(ReadFailure _) true]
            [_ false])
          "ReadFailure distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultWriteFailure)
            false
            0
            rooted.never-cancelled).primary
            [(WriteFailure _) true]
            [_ false])
          "WriteFailure distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultModeFailure)
            false
            0
            rooted.never-cancelled).primary
            [(ModeFailure _) true]
            [_ false])
          "ModeFailure distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultFlushFailure)
            true
            0
            rooted.never-cancelled).primary
            [(FlushFailure _) true]
            [_ false])
          "FlushFailure distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultCloseFailure)
            false
            0
            rooted.never-cancelled).primary
            [(CloseFailure _) true]
            [_ false])
          "CloseFailure distinct")
        (let
          [fc : snap.SnapshotReport
            (expect-materialize-failure
              (& scratch-root)
              (&mut gen)
              (snap.SnapshotFaultFlushAndCloseFailure)
              true
              0
              rooted.never-cancelled)]
          (test.assert-true
            (match fc.primary
              [(FlushFailure _) true]
              [_ false])
            "FlushAndClose preserves FlushFailure primary")
          (test.assert-true
            (match fc.close
              [(CloseFailure) true]
              [_ false])
            "FlushAndClose preserves independent CloseFailure"))
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultDigestMismatch)
            false
            0
            rooted.never-cancelled).primary
            [(DigestMismatch) true]
            [_ false])
          "DigestMismatch distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultVerifyReopenFailure)
            false
            0
            rooted.never-cancelled).primary
            [(VerifyReopenFailure _) true]
            [_ false])
          "VerifyReopenFailure distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultVerifyReadFailure)
            false
            0
            rooted.never-cancelled).primary
            [(VerifyReadFailure _) true]
            [_ false])
          "VerifyReadFailure distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultVerifyDigestMismatch)
            false
            0
            rooted.never-cancelled).primary
            [(VerifyDigestMismatch) true]
            [_ false])
          "VerifyDigestMismatch distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultVerifyModeMismatch)
            false
            0
            rooted.never-cancelled).primary
            [(VerifyModeMismatch) true]
            [_ false])
          "VerifyModeMismatch distinct")
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultVerifyCloseFailure)
            false
            0
            rooted.never-cancelled).primary
            [(VerifyCloseFailure _) true]
            [_ false])
          "VerifyCloseFailure distinct")
        ;; Mid-stream cancellation cleans up partial scratch file & dir.
        (set! test-cancel-countdown 10)
        (test.assert-true
          (match (expect-materialize-failure
            (& scratch-root)
            (&mut gen)
            (snap.SnapshotFaultNone)
            false
            0
            cancel-after-countdown).primary
            [(Cancelled) true]
            [_ false])
          "mid-stream Cancelled distinct")
        ;; `materialize-and-run!` NEVER invokes `build-command` or starts a child
        ;; on a partial snapshot failure!
        (let
          [cfg
            (snap.SnapshotConfig
              ".tl-snap"
              8
              0
              false
              (snap.RandomScratchNames)
              (snap.SnapshotFaultDigestMismatch))]
          [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
            (__tl_make-array snap.SnapshotComponentRequest 1)]
          (set!
            (array-ref reqs 0)
            (snap.SnapshotComponentRequest
              "blob"
              "blob"
              "partial.a"
              (snap.ReadOnlyInput)))
          (test.assert-true
            (match (snap.materialize-and-run!
              (& scratch-root)
              (& cfg)
              (&mut gen)
              (& reqs)
              (lambda ([_s : (& snap.ConsumerSnapshot)]) : process.ProcessCommand
                (io.panic "must never build command on partial snapshot"))
              rooted.never-cancelled)
              [(MaterializeFailed rep)
                (and
                  (match rep.primary
                    [(DigestMismatch) true]
                    [_ false])
                  (snap.cleanup-ok? (& rep.cleanup)))]
              [(MaterializedAndRan _) false])
            "materialize-and-run never starts child on partial snapshot"))))
    (test.assert-i64-eq
      (dir-entry-count (& scratch-root))
      0
      "zero scratch leaks after all faults")
    (cleanup-test-tree (& root))))

;; ============================================================================
;; 7. Scoped Child Outcomes (Start/Nonzero/Wait/Cancel + Cleanup Failure + Drop)
;; ============================================================================
(test
  scoped-child-outcomes-preserve-primary-and-secondary
  (let
    [root (make-test-root "typelisp-snap-proc")]
    [out-dir (join-path (& root) "out")]
    [scratch-root (join-path (& root) "scratch")]
    (make-dir-checked (& out-dir))
    (make-dir-checked (& scratch-root))
    (let
      [ok-exe (make-test-executable-bytes "#!/bin/sh\necho ok-child\nexit 0\n")]
      [nz-exe
        (make-test-executable-bytes "#!/bin/sh\necho boom 1>&2\nexit 17\n")]
      [slow-exe (make-test-executable-bytes "#!/bin/sh\nsleep 20\nexit 0\n")]
      [ok-name (test-exec-dest-name "ok-bin")]
      [nz-name (test-exec-dest-name "nz-bin")]
      [slow-name (test-exec-dest-name "slow-bin")]
      [refs-ok
        (publish-one-component-dir!
          (& out-dir)
          "gen-ok"
          "exe"
          (& ok-name)
          rooted.ExecutableFile
          (byte_buf.as-bytes (& ok-exe)))]
      [refs-nz
        (publish-one-component-dir!
          (& out-dir)
          "gen-nz"
          "exe"
          (& nz-name)
          rooted.ExecutableFile
          (byte_buf.as-bytes (& nz-exe)))]
      [refs-slow
        (publish-one-component-dir!
          (& out-dir)
          "gen-slow"
          "exe"
          (& slow-name)
          rooted.ExecutableFile
          (byte_buf.as-bytes (& slow-exe)))]
      (with
        ([gen-ok
            (resolve-refs-checked (& out-dir) (& refs-ok))
            txn.drop-verified-generation]
          [gen-nz
            (resolve-refs-checked (& out-dir) (& refs-nz))
            txn.drop-verified-generation]
          [gen-slow
            (resolve-refs-checked (& out-dir) (& refs-slow))
            txn.drop-verified-generation])
        ;; (a) Real child start failure (nonexistent executable path).
        (let
          [cfg (snap.default-snapshot-config)]
          (match (snap.materialize-run-snapshot!
            (& scratch-root)
            (& cfg)
            (&mut gen-ok)
            "exe"
            "exe"
            (& ok-name)
            rooted.never-cancelled)
            [(SnapshotErr _) (test.assert-true false "mat start-fail")]
            [(SnapshotOkResult s)
              (let
                [rep
                  (snap.run-with-snapshot!
                    s
                    (lambda ([st : (& snap.ConsumerSnapshot)]) : process.ProcessCommand
                      (process.command
                        (join-path
                          (snap.snapshot-scratch-dir-path st)
                          "definitely-missing-executable")
                        (process.args-empty)))
                    rooted.never-cancelled)]
                (test.assert-true
                  (match rep.status
                    [(ProcessStartFailed) true]
                    [_ false])
                  "start failure classified")
                (test.assert-true (not rep.started) "started=false")
                (test.assert-true rep.has-process-error "error preserved")
                (test.assert-true
                  (snap.cleanup-ok? (& rep.cleanup))
                  "cleanup clean after start failure"))]))
        ;; (b) Real nonzero exit + post-use cleanup failure preserves BOTH!
        (let
          [cfg
            (snap.SnapshotConfig
              ".tl-snap"
              8
              0
              false
              (snap.RandomScratchNames)
              (snap.SnapshotFaultCleanupRmdirFailure))]
          (match (snap.materialize-run-snapshot!
            (& scratch-root)
            (& cfg)
            (&mut gen-nz)
            "exe"
            "exe"
            (& nz-name)
            rooted.never-cancelled)
            [(SnapshotErr _) (test.assert-true false "mat nz")]
            [(SnapshotOkResult s)
              (let
                [argv
                  (cfg
                    windows
                    (process.args-cons
                      "/C"
                      (process.args-single "1>&2 echo boom&& exit /b 17"))
                    (process.args-empty))]
                [rep
                  (snap.run-executable-snapshot!
                    s
                    argv
                    (process.ProcessNoString)
                    (process.env-empty)
                    rooted.never-cancelled)]
                (test.assert-true
                  (match rep.status
                    [(ProcessNonZeroExit code) (= code 17)]
                    [_ false])
                  "nonzero exit 17 preserved as primary")
                (test.assert-true rep.started "started=true")
                (test.assert-true
                  (string.contains (& rep.stderr) "boom")
                  "stderr preserved")
                (test.assert-true
                  (not (snap.cleanup-ok? (& rep.cleanup)))
                  "secondary cleanup failure preserved alongside nonzero exit"))]))
        ;; (c) Success + cleanup unlink failure preserves BOTH!
        (let
          [cfg
            (snap.SnapshotConfig
              ".tl-snap"
              8
              0
              false
              (snap.RandomScratchNames)
              (snap.SnapshotFaultCleanupUnlinkFailure))]
          (match (snap.materialize-run-snapshot!
            (& scratch-root)
            (& cfg)
            (&mut gen-ok)
            "exe"
            "exe"
            (& ok-name)
            rooted.never-cancelled)
            [(SnapshotErr _) (test.assert-true false "mat ok-clean-fail")]
            [(SnapshotOkResult s)
              (let
                [argv
                  (cfg
                    windows
                    (process.args-cons
                      "/c"
                      (process.args-single "echo ok-child"))
                    (process.args-empty))]
                [rep
                  (snap.run-executable-snapshot!
                    s
                    argv
                    (process.ProcessNoString)
                    (process.env-empty)
                    rooted.never-cancelled)]
                (test.assert-true
                  (match rep.status
                    [(ProcessSucceeded) true]
                    [_ false])
                  "primary ProcessSucceeded preserved")
                (test.assert-true
                  (not (snap.cleanup-ok? (& rep.cleanup)))
                  "secondary unlink failure preserved")
                (test.assert-true
                  (not (snap.process-report-fully-clean? (& rep)))
                  "not fully clean when cleanup failed"))]))
        ;; (d) Wait failure + cleanup preserved.
        (let
          [cfg
            (snap.SnapshotConfig
              ".tl-snap"
              8
              0
              false
              (snap.RandomScratchNames)
              (snap.SnapshotFaultProcessWaitFailure))]
          (match (snap.materialize-run-snapshot!
            (& scratch-root)
            (& cfg)
            (&mut gen-ok)
            "exe"
            "exe"
            (& ok-name)
            rooted.never-cancelled)
            [(SnapshotErr _) (test.assert-true false "mat wait-fail")]
            [(SnapshotOkResult s)
              (let
                [argv
                  (cfg
                    windows
                    (process.args-cons
                      "/c"
                      (process.args-single "echo ok-child"))
                    (process.args-empty))]
                [rep
                  (snap.run-executable-snapshot!
                    s
                    argv
                    (process.ProcessNoString)
                    (process.env-empty)
                    rooted.never-cancelled)]
                (test.assert-true
                  (match rep.status
                    [(ProcessWaitFailed) true]
                    [_ false])
                  "wait failure classified")
                (test.assert-true rep.started "started=true")
                (test.assert-true
                  (snap.cleanup-ok? (& rep.cleanup))
                  "cleanup clean after wait failure"))]))
        ;; (e) Cancel before start AND cancel during wait (reaps slow child before cleanup!).
        (let
          [cfg (snap.default-snapshot-config)]
          (match (snap.materialize-run-snapshot!
            (& scratch-root)
            (& cfg)
            (&mut gen-ok)
            "exe"
            "exe"
            (& ok-name)
            rooted.never-cancelled)
            [(SnapshotErr _) (test.assert-true false "mat cancel-pre")]
            [(SnapshotOkResult s)
              (let
                [rep
                  (snap.run-with-snapshot!
                    s
                    (lambda ([_st : (& snap.ConsumerSnapshot)]) : process.ProcessCommand
                      (io.panic
                        "must not build command when cancelled before start"))
                    cancel-always)]
                (test.assert-true
                  (match rep.status
                    [(ProcessCancelled) true]
                    [_ false])
                  "pre-start cancel classified")
                (test.assert-true (not rep.started) "not started on pre-cancel")
                (test.assert-true
                  (snap.cleanup-ok? (& rep.cleanup))
                  "cleanup ok on pre-cancel"))])
          (match (snap.materialize-run-snapshot!
            (& scratch-root)
            (& cfg)
            (&mut gen-slow)
            "exe"
            "exe"
            (& slow-name)
            rooted.never-cancelled)
            [(SnapshotErr _) (test.assert-true false "mat cancel-wait")]
            [(SnapshotOkResult s)
              ;; 2 pre-start checks + 1 initial check = 3 false, then cancel on wait poll!
              (set! test-cancel-countdown 3)
              (let
                [argv
                  (cfg
                    windows
                    (process.args-cons
                      "/C"
                      (process.args-single
                        "for /L %i in (1,1,99999999) do @rem"))
                    (process.args-empty))]
                [rep
                  (snap.run-executable-snapshot!
                    s
                    argv
                    (process.ProcessNoString)
                    (process.env-empty)
                    cancel-after-countdown)]
                (test.assert-true
                  (match rep.status
                    [(ProcessCancelled) true]
                    [_ false])
                  "mid-wait cancel classified")
                (test.assert-true
                  rep.started
                  "slow child started before cancel")
                (test.assert-true
                  (snap.cleanup-ok? (& rep.cleanup))
                  "cleanup clean after terminating slow child"))]))
        ;; (f) Auto-cleanup on lexical drop (without calling close-snapshot!).
        (let
          [cfg (snap.default-snapshot-config)]
          [captured-dir : String ""]
          (match (snap.materialize-run-snapshot!
            (& scratch-root)
            (& cfg)
            (&mut gen-ok)
            "exe"
            "exe"
            (& ok-name)
            rooted.never-cancelled)
            [(SnapshotErr _) (test.assert-true false "mat drop")]
            [(SnapshotOkResult s)
              (with
                ([owned s snap.drop-consumer-snapshot])
                (set!
                  captured-dir
                  (string.copy (snap.snapshot-scratch-dir-path (& owned))))
                (test.assert-true
                  (entry-exists? (& captured-dir))
                  "scratch dir live before drop"))])
          (test.assert-true
            (not (entry-exists? (& captured-dir)))
            "scratch dir auto-removed on drop"))))
    (test.assert-i64-eq
      (dir-entry-count (& scratch-root))
      0
      "scratch root empty after all process tests")
    (cleanup-test-tree (& root))))

;; ============================================================================
;; 8. Outside-Sentinel Preservation When Scratch Name Is Replaced
;; ============================================================================
(test
  cleanup-follows-retained-owner-and-preserves-replaced-sentinel
  (let
    [root (make-test-root "typelisp-snap-sentinel")]
    [out-dir (join-path (& root) "out")]
    [scratch-root (join-path (& root) "scratch")]
    (make-dir-checked (& out-dir))
    (make-dir-checked (& scratch-root))
    (let
      [refs
        (publish-one-component-dir!
          (& out-dir)
          "gen-sent"
          "archive"
          "lib.a"
          rooted.RegularFile
          (byte_buf.str-as-bytes "OWNED-BYTES"))]
      [cfg (snap.default-snapshot-config)]
      [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
        (__tl_make-array snap.SnapshotComponentRequest 1)]
      (set!
        (array-ref reqs 0)
        (snap.SnapshotComponentRequest
          "lib"
          "archive"
          "lib.a"
          (snap.ReadOnlyInput)))
      (with
        ([gen
            (resolve-refs-checked (& out-dir) (& refs))
            txn.drop-verified-generation])
        (match (snap.materialize-from-generation!
          (& scratch-root)
          (& cfg)
          (&mut gen)
          (& reqs)
          rooted.never-cancelled)
          [(SnapshotErr _) (test.assert-true false "mat sentinel")]
          [(SnapshotOkResult snapshot)
            (let
              [orig-dir
                (string.copy (snap.snapshot-scratch-dir-path (& snapshot)))]
              [_moved-dir (join-path (& root) "moved-away-scratch")]
              [_sentinel-file (join-path (& orig-dir) "outside-sentinel.txt")]
              ;; On Linux, rename our scratch dir away and put an outside
              ;; sentinel directory at the exact old name!
              ;; (On Windows, our open scratch dir handle blocks renaming the
              ;; live dir itself, which equally prevents name substitution.)
              (cfg
                (not windows)
                (begin
                  (test.assert-i64-eq
                    (fs.rename-status (& orig-dir) (& _moved-dir))
                    0
                    "rename scratch away")
                  (make-dir-checked (& orig-dir))
                  (write-raw-file (& _sentinel-file) "DO-NOT-DELETE")
                  (let
                    [clean : snap.SnapshotCleanupReport
                      (snap.close-snapshot! snapshot)]
                    (test.assert-true
                      (match clean.dir-identity
                        [(UnsafeResolution) true]
                        [_ false])
                      "directory-at detects replacement")
                    (test.assert-true
                      (not (snap.cleanup-ok? (& clean)))
                      "cleanup reports identity mismatch")
                    (test.assert-true
                      (string.eq
                        (& (read-raw-string (& _sentinel-file)))
                        "DO-NOT-DELETE")
                      "outside sentinel preserved untouched")
                    (test.assert-true
                      (not
                        (entry-exists? (& (join-path (& _moved-dir) "lib.a"))))
                      "our own file unlinked through retained owner handle")))
                (let
                  [clean : snap.SnapshotCleanupReport
                    (snap.close-snapshot! snapshot)]
                  (test.assert-true
                    (snap.cleanup-ok? (& clean))
                    "windows clean"))))])))
    (cleanup-test-tree (& root))))

;; ============================================================================
;; 9. Concurrency: Simultaneous Snapshots, Equal/Different Readers,
;;    Replaced Conventional Views, and Generation Record Supersession
;; ============================================================================
(define conc-out-dir : String
  "")
(define conc-scratch-root : String
  "")
(define conc-g1-refs : (__tl_dyn-array txn.RecordSupportRef)
  (__tl_make-array txn.RecordSupportRef 0))
(define conc-g2-refs : (__tl_dyn-array txn.RecordSupportRef)
  (__tl_make-array txn.RecordSupportRef 0))

(define (conc-worker [worker-id : i64]) : i64
  (let
    [use-g1 : bool (= (% worker-id 2) 0)]
    [want : String
      (if use-g1
        "GEN-ONE-PAYLOAD"
        "GEN-TWO-PAYLOAD")]
    [cfg (snap.default-snapshot-config)]
    [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
      (__tl_make-array snap.SnapshotComponentRequest 1)]
    (set!
      (array-ref reqs 0)
      (snap.SnapshotComponentRequest
        "lib"
        "archive"
        "dep.a"
        (snap.ReadOnlyInput)))
    (for [_round (iterator.range 0 3)]
      (with
        ([gen
            (if use-g1
              (resolve-refs-checked (& conc-out-dir) (& conc-g1-refs))
              (resolve-refs-checked (& conc-out-dir) (& conc-g2-refs)))
            txn.drop-verified-generation])
        (match (snap.materialize-from-generation!
          (& conc-scratch-root)
          (& cfg)
          (&mut gen)
          (& reqs)
          rooted.never-cancelled)
          [(SnapshotErr _) (return -1)]
          [(SnapshotOkResult snapshot)
            (let
              [rep
                (snap.run-with-snapshot!
                  snapshot
                  (lambda ([s : (& snap.ConsumerSnapshot)]) : process.ProcessCommand
                    (let
                      [paths (snap.snapshot-ordered-paths s)]
                      (make-concat-command (& paths))))
                  rooted.never-cancelled)]
              (unless
                (and
                  (snap.process-report-fully-clean? (& rep))
                  (string.eq (& rep.stdout) (& want)))
                (return -2)))])))
    1))

(test
  concurrent-readers-simultaneous-snapshots-supersession-and-view-replace
  (let
    [root (make-test-root "typelisp-snap-conc")]
    [out-dir (join-path (& root) "out")]
    [scratch-root (join-path (& root) "scratch")]
    [conv-view (join-path (& out-dir) "conventional-lib.a")]
    [record-path (join-path (& out-dir) "HEAD.rec")]
    (make-dir-checked (& out-dir))
    (make-dir-checked (& scratch-root))
    ;; Publish G1 and conventional view + commit record pointing to G1.
    (let
      [refs1
        (publish-one-component-dir!
          (& out-dir)
          "gen-v1"
          "archive"
          "dep.a"
          rooted.RegularFile
          (byte_buf.str-as-bytes "GEN-ONE-PAYLOAD"))]
      [refs2
        (publish-one-component-dir!
          (& out-dir)
          "gen-v2"
          "archive"
          "dep.a"
          rooted.RegularFile
          (byte_buf.str-as-bytes "GEN-TWO-PAYLOAD"))]
      (write-raw-file (& conv-view) "GEN-ONE-PAYLOAD")
      (write-raw-file (& record-path) "gen-v1")
      ;; Resolve G1 BEFORE supersession & conventional view replacement!
      (with
        ([held-g1
            (resolve-refs-checked (& out-dir) (& refs1))
            txn.drop-verified-generation]
          [held-g2
            (resolve-refs-checked (& out-dir) (& refs2))
            txn.drop-verified-generation])
        ;; Supersede record and overwrite/rename conventional view!
        (write-raw-file (& record-path) "gen-v2")
        (write-raw-file (& conv-view) "CORRUPTED-CONVENTIONAL-VIEW")
        (let
          [_ (fs.try-remove-file-if-exists (& conv-view))]
          unit)
        ;; Two simultaneous live snapshots from G1 and G2 in the same scratch root!
        (let
          [cfg (snap.default-snapshot-config)]
          [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
            (__tl_make-array snap.SnapshotComponentRequest 1)]
          (set!
            (array-ref reqs 0)
            (snap.SnapshotComponentRequest
              "lib"
              "archive"
              "dep.a"
              (snap.ReadOnlyInput)))
          (match (snap.materialize-from-generation!
            (& scratch-root)
            (& cfg)
            (&mut held-g1)
            (& reqs)
            rooted.never-cancelled)
            [(SnapshotErr _) (test.assert-true false "sim g1")]
            [(SnapshotOkResult s1)
              (match (snap.materialize-from-generation!
                (& scratch-root)
                (& cfg)
                (&mut held-g2)
                (& reqs)
                rooted.never-cancelled)
                [(SnapshotErr _)
                  (let
                    [_ (snap.close-snapshot! s1)]
                    (test.assert-true false "sim g2"))]
                [(SnapshotOkResult s2)
                  (test.assert-true
                    (not
                      (string.eq
                        (snap.snapshot-scratch-dir-path (& s1))
                        (snap.snapshot-scratch-dir-path (& s2))))
                    "simultaneous snapshots have distinct scratch dirs")
                  ;; G1 child STILL sees exact G1 bytes despite record supersession
                  ;; and deleted/corrupted conventional view!
                  (let
                    [r1
                      (snap.run-with-snapshot!
                        s1
                        (lambda ([s : (& snap.ConsumerSnapshot)]) : process.ProcessCommand
                          (let
                            [paths (snap.snapshot-ordered-paths s)]
                            (make-concat-command (& paths))))
                        rooted.never-cancelled)]
                    [r2
                      (snap.run-with-snapshot!
                        s2
                        (lambda ([s : (& snap.ConsumerSnapshot)]) : process.ProcessCommand
                          (let
                            [paths (snap.snapshot-ordered-paths s)]
                            (make-concat-command (& paths))))
                        rooted.never-cancelled)]
                    (test.assert-true
                      (snap.process-report-fully-clean? (& r1))
                      "G1 child clean")
                    (test.assert-true
                      (string.eq (& r1.stdout) "GEN-ONE-PAYLOAD")
                      "G1 child saw exact G1 bytes")
                    (test.assert-true
                      (snap.process-report-fully-clean? (& r2))
                      "G2 child clean")
                    (test.assert-true
                      (string.eq (& r2.stdout) "GEN-TWO-PAYLOAD")
                      "G2 child saw exact G2 bytes"))])])))
      ;; Spawn 4 concurrent threads reading equal & different generations and
      ;; launching real child processes simultaneously!
      (set! conc-out-dir (string.copy (& out-dir)))
      (set! conc-scratch-root (string.copy (& scratch-root)))
      (set! conc-g1-refs refs1)
      (set! conc-g2-refs refs2)
      (match (unsafe
        (thread.spawn conc-worker 0))
        [(ThreadSpawnErr _) (test.assert-true false "spawn t0")]
        [(ThreadSpawnOk t0)
          (match (unsafe
            (thread.spawn conc-worker 1))
            [(ThreadSpawnErr _)
              (let
                [_
                  (unsafe
                    (thread.join t0))]
                (test.assert-true false "spawn t1"))]
            [(ThreadSpawnOk t1)
              (match (unsafe
                (thread.spawn conc-worker 2))
                [(ThreadSpawnErr _)
                  (let
                    [_
                      (unsafe
                        (thread.join t0))]
                    [_
                      (unsafe
                        (thread.join t1))]
                    (test.assert-true false "spawn t2"))]
                [(ThreadSpawnOk t2)
                  (match (unsafe
                    (thread.spawn conc-worker 3))
                    [(ThreadSpawnErr _)
                      (let
                        [_
                          (unsafe
                            (thread.join t0))]
                        [_
                          (unsafe
                            (thread.join t1))]
                        [_
                          (unsafe
                            (thread.join t2))]
                        (test.assert-true false "spawn t3"))]
                    [(ThreadSpawnOk t3)
                      (let
                        [rc0
                          (match (unsafe
                            (thread.join t0))
                            [(ThreadJoinOk code) code]
                            [(ThreadJoinErr _) -99])]
                        [rc1
                          (match (unsafe
                            (thread.join t1))
                            [(ThreadJoinOk code) code]
                            [(ThreadJoinErr _) -99])]
                        [rc2
                          (match (unsafe
                            (thread.join t2))
                            [(ThreadJoinOk code) code]
                            [(ThreadJoinErr _) -99])]
                        [rc3
                          (match (unsafe
                            (thread.join t3))
                            [(ThreadJoinOk code) code]
                            [(ThreadJoinErr _) -99])]
                        (test.assert-i64-eq rc0 1 "thread 0 (G1) ok")
                        (test.assert-i64-eq rc1 1 "thread 1 (G2) ok")
                        (test.assert-i64-eq rc2 1 "thread 2 (G1) ok")
                        (test.assert-i64-eq rc3 1 "thread 3 (G2) ok"))])])])]))
    (test.assert-i64-eq
      (dir-entry-count (& scratch-root))
      0
      "scratch root completely clean after concurrent snapshots")
    (cleanup-test-tree (& root))))

;; ============================================================================
;; 10. Streaming Memory, Allocations, Peak & Time Across 4 KiB..16 MiB
;; ============================================================================
(define (publish-streamed-generation!
  [out-dir : (& str)]
  [dir-name : (& str)]
  [artifact-bytes : i64]) : (__tl_dyn-array txn.RecordSupportRef)
  (let
    [cfg (txn.default-stage-config)]
    [plan (make-single-plan "archive" "big.a" rooted.RegularFile)]
    (match (txn.begin-stage out-dir (& cfg) (& plan) rooted.never-cancelled)
      [(BeginStageErr _) (io.panic "stream begin")]
      [(BeginStageOk begun)
        (match (txn.begin-populating begun rooted.never-cancelled)
          [(PopulatingErr _) (io.panic "stream pop")]
          [(PopulatingOk pop0)
            (let
              [pop : txn.PopulatingStage pop0]
              (set! test-stream-remaining artifact-bytes)
              (set! test-stream-seed 3)
              (unless
                (txn.report-ok?
                  (&
                    (txn.import-component-from-stream!
                      (&mut pop)
                      "archive"
                      artifact-bytes
                      stream-pattern-source
                      rooted.never-cancelled)))
                (io.panic "stream import"))
              (match (txn.seal-stage pop rooted.never-cancelled)
                [(SealStageErr _) (io.panic "stream seal")]
                [(SealStageOk sealed)
                  (match (txn.verify-stage
                    sealed
                    txn.accept-all-verifier
                    rooted.never-cancelled)
                    [(VerifyStageErr _) (io.panic "stream verify")]
                    [(VerifyStageOk verified)
                      (let
                        [sreq
                          (txn.default-support-dir-request
                            dir-name
                            (txn.FileData))]
                        (match (txn.publish-support!
                          verified
                          (& sreq)
                          txn.accept-all-verifier
                          txn.accept-all-cross-verifier
                          rooted.never-cancelled)
                          [(PublishSupportErr _) (io.panic "stream pub")]
                          [(PublishSupportOk pub)
                            (let
                              [refs (txn.build-record-support-refs (& pub))]
                              [_ (txn.abort-published-support! pub)]
                              refs)]))])]))])])))

(define (measure-snapshot-streaming
  [out-dir : (& str)]
  [scratch-root : (& str)]
  [dir-name : (& str)]
  [artifact-bytes : i64]) : (Tuple i64 i64 i64)
  (let
    [refs (publish-streamed-generation! out-dir dir-name artifact-bytes)]
    [cfg (snap.default-snapshot-config)]
    [reqs : (__tl_dyn-array snap.SnapshotComponentRequest)
      (__tl_make-array snap.SnapshotComponentRequest 1)]
    (set!
      (array-ref reqs 0)
      (snap.SnapshotComponentRequest
        "dep"
        "archive"
        "big.a"
        (snap.ReadOnlyInput)))
    (with
      ([gen
          (resolve-refs-checked out-dir (& refs))
          txn.drop-verified-generation])
      (profile.alloc-reset-peak)
      (let
        [alloc-before : i64 (profile.alloc-total)]
        [live-before : i64 (profile.alloc-live)]
        [t0 : i64
          (match (time.monotonic-ms)
            [(OkTimeMs ms) ms]
            [(ErrTimeMs _) 0])]
        (match (snap.materialize-from-generation!
          scratch-root
          (& cfg)
          (&mut gen)
          (& reqs)
          rooted.never-cancelled)
          [(SnapshotErr _) (io.panic "measure materialize failed")]
          [(SnapshotOkResult snapshot)
            (let
              [clean (snap.close-snapshot! snapshot)]
              (unless
                (snap.cleanup-ok? (& clean))
                (io.panic "measure cleanup failed")))])
        (let
          [t1 : i64
            (match (time.monotonic-ms)
              [(OkTimeMs ms) ms]
              [(ErrTimeMs _) 0])]
          [alloc-delta : i64 (- (profile.alloc-total) alloc-before)]
          [peak-delta : i64 (- (profile.alloc-peak) live-before)]
          [elapsed-ms : i64
            (if (>= t1 t0)
              (- t1 t0)
              0)]
          (tuple alloc-delta peak-delta elapsed-ms))))))

(test
  constant-streaming-memory-4kib-to-16mib
  (let
    [root (make-test-root "typelisp-snap-mem")]
    [out-dir (join-path (& root) "out")]
    [scratch-root (join-path (& root) "scratch")]
    (make-dir-checked (& out-dir))
    (make-dir-checked (& scratch-root))
    (let
      [m4k
        (measure-snapshot-streaming (& out-dir) (& scratch-root) "g-4k" 4096)]
      [m1m
        (measure-snapshot-streaming (& out-dir) (& scratch-root) "g-1m" 1048576)]
      [m16m
        (measure-snapshot-streaming
          (& out-dir)
          (& scratch-root)
          "g-16m"
          16777216)]
      [alloc-4k : i64 (tuple-ref m4k 0)]
      [peak-4k : i64 (tuple-ref m4k 1)]
      [ms-4k : i64 (tuple-ref m4k 2)]
      [alloc-1m : i64 (tuple-ref m1m 0)]
      [peak-1m : i64 (tuple-ref m1m 1)]
      [ms-1m : i64 (tuple-ref m1m 2)]
      [alloc-16m : i64 (tuple-ref m16m 0)]
      [peak-16m : i64 (tuple-ref m16m 1)]
      [ms-16m : i64 (tuple-ref m16m 2)]
      (test.assert-true
        (and (>= ms-4k 0) (>= ms-1m 0) (>= ms-16m 0))
        "monotonic timings nonnegative")
      ;; Peak live memory and total allocations must stay bounded by the single
      ;; 64 KiB streaming buffer + O(component count), never scaling with 16 MiB.
      (test.assert-true
        (and (< peak-4k 1048576) (< peak-1m 1048576) (< peak-16m 1048576))
        "peak memory stays strictly under 1 MiB across 4 KiB..16 MiB")
      (test.assert-true
        (and (< alloc-4k 2097152) (< alloc-1m 2097152) (< alloc-16m 2097152))
        "total allocations stay constant (< 2 MiB) across 4 KiB..16 MiB")
      (test.assert-true
        (<= (- alloc-16m alloc-4k) 524288)
        "16 MiB alloc delta vs 4 KiB is bounded (< 512 KiB)"))
    (test.assert-i64-eq
      (dir-entry-count (& scratch-root))
      0
      "scratch root empty after streaming benchmark")
    (cleanup-test-tree (& root))))

;; ============================================================================
;; 11. Iterative Multi-Poll Child Await: O(1) Stack, Bounded Heap & Cancel
;; ============================================================================
(test
  iterative-await-multi-poll-bounded-memory-and-cancel
  (let
    [root (make-test-root "typelisp-snap-poll")]
    [out-dir (join-path (& root) "out")]
    [scratch-root (join-path (& root) "scratch")]
    (make-dir-checked (& out-dir))
    (make-dir-checked (& scratch-root))
    (let
      [wait-exe
        (make-test-executable-bytes
          "#!/bin/sh\nsleep 0.35\necho multi-poll-ok\nexit 0\n")]
      [slow-exe (make-test-executable-bytes "#!/bin/sh\nsleep 20\nexit 0\n")]
      [wait-name (test-exec-dest-name "wait-bin")]
      [slow-name (test-exec-dest-name "slow-poll-bin")]
      [refs-wait
        (publish-one-component-dir!
          (& out-dir)
          "gen-wait"
          "exe"
          (& wait-name)
          rooted.ExecutableFile
          (byte_buf.as-bytes (& wait-exe)))]
      [refs-slow
        (publish-one-component-dir!
          (& out-dir)
          "gen-slow-poll"
          "exe"
          (& slow-name)
          rooted.ExecutableFile
          (byte_buf.as-bytes (& slow-exe)))]
      [cfg (snap.default-snapshot-config)]
      (with
        ([gen-wait
            (resolve-refs-checked (& out-dir) (& refs-wait))
            txn.drop-verified-generation]
          [gen-slow
            (resolve-refs-checked (& out-dir) (& refs-slow))
            txn.drop-verified-generation])
        ;; (a) Natural completion across ~25-40 WaitTimedOut poll slices:
        ;; verifies bounded live/peak heap and constant-stack iteration.
        (match (snap.materialize-run-snapshot!
          (& scratch-root)
          (& cfg)
          (&mut gen-wait)
          "exe"
          "exe"
          (& wait-name)
          rooted.never-cancelled)
          [(SnapshotErr _) (test.assert-true false "mat multi-poll wait")]
          [(SnapshotOkResult s)
            (set! test-cancel-polls 0)
            (profile.alloc-reset-peak)
            (let
              [alloc-before : i64 (profile.alloc-total)]
              [live-before : i64 (profile.alloc-live)]
              [argv
                (cfg
                  windows
                  (process.args-cons
                    "/C"
                    (process.args-single
                      "ping -n 2 127.0.0.1 >nul& echo multi-poll-ok"))
                  (process.args-empty))]
              [rep
                (snap.run-executable-snapshot!
                  s
                  argv
                  (process.ProcessNoString)
                  (process.env-empty)
                  cancel-count-and-continue)]
              [alloc-delta : i64 (- (profile.alloc-total) alloc-before)]
              [peak-delta : i64 (- (profile.alloc-peak) live-before)]
              (test.assert-true
                (match rep.status
                  [(ProcessSucceeded) true]
                  [_ false])
                "multi-poll child succeeded")
              (test.assert-true rep.started "multi-poll child started")
              (test.assert-true
                (snap.process-report-fully-clean? (& rep))
                "multi-poll child and snapshot cleanup fully clean")
              (test.assert-true
                (string.contains (& rep.stdout) "multi-poll-ok")
                "multi-poll stdout preserved")
              (test.assert-true
                (>= test-cancel-polls 10)
                "exercised many 10 ms WaitTimedOut poll iterations")
              (test.assert-true
                (< peak-delta 1048576)
                "peak live heap stays bounded (< 1 MiB) across multi-poll wait")
              (test.assert-true
                (< alloc-delta 2097152)
                "total allocs stay bounded (< 2 MiB) across multi-poll wait"))])
        ;; (b) Cancellation after 20 WaitTimedOut poll slices:
        ;; verifies cancel is polled once per iteration (2 pre-start + 21 loop
        ;; checks = 23 total calls) and reaps child + cleans scratch cleanly.
        (match (snap.materialize-run-snapshot!
          (& scratch-root)
          (& cfg)
          (&mut gen-slow)
          "exe"
          "exe"
          (& slow-name)
          rooted.never-cancelled)
          [(SnapshotErr _) (test.assert-true false "mat multi-poll cancel")]
          [(SnapshotOkResult s)
            (set! test-cancel-polls 0)
            (set! test-cancel-countdown 22)
            (profile.alloc-reset-peak)
            (let
              [alloc-before : i64 (profile.alloc-total)]
              [live-before : i64 (profile.alloc-live)]
              [t0 : i64
                (match (time.monotonic-ms)
                  [(OkTimeMs ms) ms]
                  [(ErrTimeMs _) 0])]
              [argv
                (cfg
                  windows
                  (process.args-cons
                    "/C"
                    (process.args-single "for /L %i in (1,1,99999999) do @rem"))
                  (process.args-empty))]
              [rep
                (snap.run-executable-snapshot!
                  s
                  argv
                  (process.ProcessNoString)
                  (process.env-empty)
                  cancel-count-after-countdown)]
              [t1 : i64
                (match (time.monotonic-ms)
                  [(OkTimeMs ms) ms]
                  [(ErrTimeMs _) 0])]
              [elapsed-ms : i64
                (if (>= t1 t0)
                  (- t1 t0)
                  0)]
              [alloc-delta : i64 (- (profile.alloc-total) alloc-before)]
              [peak-delta : i64 (- (profile.alloc-peak) live-before)]
              (test.assert-true
                (match rep.status
                  [(ProcessCancelled) true]
                  [_ false])
                "multi-poll cancel classified")
              (test.assert-true rep.started "multi-poll cancel child started")
              (test.assert-true
                (snap.cleanup-ok? (& rep.cleanup))
                "cleanup clean after multi-poll cancel")
              (test.assert-i64-eq
                test-cancel-polls
                23
                "exact poll count: 2 pre-start + 21 loop iterations")
              (test.assert-true
                (>= elapsed-ms 100)
                "actually waited across 20 poll slices before cancel")
              (test.assert-true
                (< peak-delta 1048576)
                "peak live heap bounded (< 1 MiB) during multi-poll cancel")
              (test.assert-true
                (< alloc-delta 2097152)
                "total allocs bounded (< 2 MiB) during multi-poll cancel"))])))
    (test.assert-i64-eq
      (dir-entry-count (& scratch-root))
      0
      "scratch root empty after multi-poll tests")
    (cleanup-test-tree (& root))))

(test
  single-executable-run-snapshot-inherit-executes-and-cleans
  (let
    [root (make-test-root "typelisp-snap-inherit")]
    [out-dir (join-path (& root) "out")]
    [scratch-root (join-path (& root) "scratch")]
    (make-dir-checked (& out-dir))
    (make-dir-checked (& scratch-root))
    (let
      [exe-bytes (make-test-executable-bytes "#!/bin/sh\nexit $1\n")]
      [exe-name (test-exec-dest-name "inherit-runner")]
      [refs
        (publish-one-component-dir!
          (& out-dir)
          "gen-inherit-1"
          "executable"
          (& exe-name)
          rooted.ExecutableFile
          (byte_buf.as-bytes (& exe-bytes)))]
      [cfg (snap.default-snapshot-config)]
      (with
        ([gen
            (resolve-refs-checked (& out-dir) (& refs))
            txn.drop-verified-generation])
        (match (snap.materialize-run-snapshot!
          (& scratch-root)
          (& cfg)
          (&mut gen)
          "main-exe"
          "executable"
          (& exe-name)
          rooted.never-cancelled)
          [(SnapshotErr _) (test.assert-true false "mat inherit ok")]
          [(SnapshotOkResult snapshot)
            (let
              [argv : process.ProcessStringList
                (cfg
                  windows
                  (process.args-cons "/c" (process.args-single "exit /b 0"))
                  (process.args-single "0"))]
              [rep : snap.SnapshotProcessReport
                (snap.run-executable-snapshot-inherit!
                  snapshot
                  argv
                  (process.ProcessNoString)
                  (process.env-empty)
                  false
                  true)]
              (test.assert-true
                (snap.process-report-fully-clean? (& rep))
                "inherit run succeeded and cleaned"))])
        (match (snap.materialize-run-snapshot!
          (& scratch-root)
          (& cfg)
          (&mut gen)
          "main-exe"
          "executable"
          (& exe-name)
          rooted.never-cancelled)
          [(SnapshotErr _) (test.assert-true false "mat inherit nonzero")]
          [(SnapshotOkResult snapshot)
            (let
              [argv : process.ProcessStringList
                (cfg
                  windows
                  (process.args-cons "/c" (process.args-single "exit /b 29"))
                  (process.args-single "29"))]
              [rep : snap.SnapshotProcessReport
                (snap.run-executable-snapshot-inherit!
                  snapshot
                  argv
                  (process.ProcessNoString)
                  (process.env-empty)
                  true
                  true)]
              (test.assert-true
                (match rep.status
                  [(ProcessNonZeroExit code) (= code 29)]
                  [_ false])
                "inherit run preserves non-zero exit code")
              (test.assert-true
                (snap.cleanup-ok? (& rep.cleanup))
                "inherit run cleans scratch on non-zero exit"))])
        (let
          [fault-cfg
            (snap.SnapshotConfig
              (string.copy ".tl-snap")
              16
              snap.snapshot-default-max-component-bytes
              false
              (snap.RandomScratchNames)
              (snap.SnapshotFaultProcessStartFailure))]
          (match (snap.materialize-run-snapshot!
            (& scratch-root)
            (& fault-cfg)
            (&mut gen)
            "main-exe"
            "executable"
            (& exe-name)
            rooted.never-cancelled)
            [(SnapshotErr _) (test.assert-true false "mat inherit fault")]
            [(SnapshotOkResult snapshot)
              (let
                [rep : snap.SnapshotProcessReport
                  (snap.run-executable-snapshot-inherit!
                    snapshot
                    (process.args-empty)
                    (process.ProcessNoString)
                    (process.env-empty)
                    false
                    true)]
                (test.assert-true
                  (match rep.status
                    [(ProcessStartFailed) true]
                    [_ false])
                  "inherit run reports start failure")
                (test.assert-true
                  rep.has-process-error
                  "inherit start failure preserves error")
                (test.assert-true
                  (snap.cleanup-ok? (& rep.cleanup))
                  "inherit start failure cleans scratch"))]))))
    (test.assert-i64-eq
      (dir-entry-count (& scratch-root))
      0
      "scratch root empty after inherit tests")
    (cleanup-test-tree (& root))))