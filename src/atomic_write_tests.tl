;; atomic_write_tests.tl - Inline unit tests for crash-safe atomic file
;; replacement on Linux and Windows.
(import atomic_write as aw)
(cfg (not windows) (import host_fs_link))
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.iterator)
(cfg windows (import stdlib.process))
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector aw.Candidate core) as cand_vec)

(define (assert! [cond : bool] [msg : (& str)]) : unit
  (unless cond (io.panic (string.copy msg))))

(define (quiet-report [_err : bool] [_line : String]) : unit
  unit)

(define (child [dir : (& str)] [name : (& str)]) : String
  (aw.join-dir dir name))

(define (write-text! [path : (& str)] [text : (& str)]) : unit
  (match (io.try-write-file path (byte_buf.str-as-bytes text))
    [(OkIoUnit) unit]
    [(ErrIoUnit _)
      (io.panic (str_cat.str-cat "atomic_write_tests: write failed: " path))]))

(define (read-text [path : (& str)]) : String
  (match (io.try-read-file path)
    [(OkIoBytes buf) (byte_buf.to-string buf)]
    [(ErrIoBytes _) "<missing>"]))

(define (make-temp-root [prefix : (& str)]) : String
  (match (fs.try-create-temp-dir-in (& (fs.current-dir)) prefix)
    [(OkIoString path) path]
    [(ErrIoString _) (io.panic "atomic_write_tests: temp dir failed")]))

(define (dir-clean? [dir : (& str)]) : bool
  (let
    [listing : String (fs.read-dir (string.copy dir))]
    (and
      (not (string.contains (& listing) ".tlrw"))
      (not (string.contains (& listing) ".typelisp-tmp-")))))

;; Remove a fixture tree without spawning external processes.
(define (remove-tree! [dir : (& str)]) : unit
  (let
    [listing : String (fs.read-dir (string.copy dir))]
    [start : i64 0]
    [len : i64 (string.string-length (& listing))]
    (while (< start len)
      (let
        [end : i64 (string.index-of-byte (& listing) start (cast '\n' : u8))]
        [stop : i64
          (if (< end 0)
            len
            end)]
        [name : String
          (string.copy (string.substring-view (& listing) start (- stop start)))]
        (when
          (> (string.string-length (& name)) 0)
          (let
            [entry : String (child dir (& name))]
            (match (fs.try-file-kind-no-follow (& entry))
              [(OkFsFileKind kind)
                (if (fs.file-kind-directory? kind)
                  (remove-tree! (& entry))
                  (match (fs.try-remove-file-if-exists (& entry))
                    [(OkIoUnit) unit]
                    [(ErrIoUnit _) unit]))]
              [(ErrFsFileKind _)
                (match (fs.try-remove-file-if-exists (& entry))
                  [(OkIoUnit) unit]
                  [(ErrIoUnit _) unit])])))
        (set! start (+ stop 1)))))
  (match (fs.try-remove-dir-if-exists dir)
    [(OkIoUnit) unit]
    [(ErrIoUnit _) unit]))

(define (one-candidate
  [path : (& str)]
  [original : (& str)]
  [updated : (& str)]) : cand_vec.Vec
  (let
    [v : cand_vec.Vec (cand_vec.new)]
    (cand_vec.push-ref!
      (&mut v)
      (aw.Candidate
        (string.copy path)
        (string.copy original)
        (string.copy updated)))
    v))

(define (step-eq? [a : aw.FaultStep] [b : aw.FaultStep]) : bool
  (= (step-code a) (step-code b)))

(define (step-code [s : aw.FaultStep]) : i64
  (match s
    [(BeforeCreateTemp) 1]
    [(AfterCreateTemp) 2]
    [(MidWrite) 3]
    [(AfterWrite) 4]
    [(AfterSync) 5]
    [(BeforeRename) 6]
    [(AfterRename) 7]))

(define (fault-at [target : aw.FaultStep]) : (-> aw.FaultStep i64 aw.Fault)
  (lambda ([step : aw.FaultStep] [index : i64]) : aw.Fault
    (if (and (= index 0) (step-eq? step target))
      (Fail "no space left on device")
      Continue)))

(cfg
  (not windows)
  (define (make-symlink! [target : (& str)] [link-path : (& str)]) : unit
    (let
      [ctarget : (__tl_dyn-array u8) (io.c-string target)]
      [clink : (__tl_dyn-array u8) (io.c-string link-path)]
      [raw : i64
        (unsafe
          (syscall
            88
            (io.linux-ptr-arg (ptr-cast (__tl_array-data ctarget) : (Ptr u8)))
            (io.linux-ptr-arg (ptr-cast (__tl_array-data clink) : (Ptr u8)))))]
      (assert! (= raw 0) "symlink syscall failed"))))

(cfg
  (not windows)
  (define (make-hardlink! [existing : (& str)] [peer : (& str)]) : unit
    (let
      [cold : (__tl_dyn-array u8) (io.c-string existing)]
      [cnew : (__tl_dyn-array u8) (io.c-string peer)]
      [raw : i64
        (unsafe
          (syscall
            86
            (io.linux-ptr-arg (ptr-cast (__tl_array-data cold) : (Ptr u8)))
            (io.linux-ptr-arg (ptr-cast (__tl_array-data cnew) : (Ptr u8)))))]
      (assert! (= raw 0) "link syscall failed"))))

(cfg
  (not windows)
  (define (chmod! [path : (& str)] [mode : i64]) : unit
    (let
      [cpath : (__tl_dyn-array u8) (io.c-string path)]
      [raw : i64
        (unsafe
          (syscall
            90
            (io.linux-ptr-arg (ptr-cast (__tl_array-data cpath) : (Ptr u8)))
            mode))]
      (assert! (= raw 0) "chmod syscall failed"))))

(cfg
  (not windows)
  (define (file-mode [path : (& str)]) : i64
    (let
      [cpath : (__tl_dyn-array u8) (io.c-string path)]
      [statbuf : (__tl_dyn-array u8) (__tl_make-array u8 160)]
      [raw : i64
        (unsafe
          (syscall
            262
            -100
            (io.linux-ptr-arg (ptr-cast (__tl_array-data cpath) : (Ptr u8)))
            (io.linux-ptr-arg (ptr-cast (__tl_array-data statbuf) : (Ptr u8)))
            256))]
      (assert! (= raw 0) "newfstatat failed")
      (bit-and
        (bit-or
          (cast (array-ref statbuf 24) : i64)
          (bit-or
            (shl (cast (array-ref statbuf 25) : i64) 8)
            (bit-or
              (shl (cast (array-ref statbuf 26) : i64) 16)
              (shl (cast (array-ref statbuf 27) : i64) 24))))
        511))))

(cfg
  windows
  (define (win-mklink [flag : (& str)] [link-path : (& str)] [target : (& str)]) : bool
    (let
      [lwin : String (string.replace (string.copy link-path) "/" "\\")]
      [twin : String (string.replace (string.copy target) "/" "\\")]
      [tail : process.ProcessStringList
        (process.args-cons lwin (process.args-cons twin (process.args-empty)))]
      [mk-args : process.ProcessStringList
        (if (= (string.string-length flag) 0)
          tail
          (process.args-cons (string.copy flag) tail))]
      (process.result-success?
        (process.output
          (process.command
            "C:\\Windows\\System32\\cmd.exe"
            (process.args-cons
              "/D"
              (process.args-cons "/C" (process.args-cons "mklink" mk-args)))))))))

(test
  atomic-write-path-helpers
  (assert!
    (string.eq
      (& (aw.normalize-windows-final-path "\\\\?\\C:\\work\\a.tl"))
      "C:\\work\\a.tl")
    "strip drive prefix")
  (assert!
    (string.eq
      (& (aw.normalize-windows-final-path "\\\\?\\UNC\\srv\\share\\a.tl"))
      "\\\\srv\\share\\a.tl")
    "normalize UNC prefix")
  (assert!
    (string.eq
      (& (aw.normalize-windows-final-path "\\\\?\\Volume{abc}\\a.tl"))
      "\\\\?\\Volume{abc}\\a.tl")
    "keep volume GUID prefix")
  (assert!
    (string.eq (& (aw.normalize-windows-final-path "plain/a.tl")) "plain/a.tl")
    "leave ordinary path untouched")
  (assert!
    (string.eq (& (aw.path-parent-dir "a/b/c.tl")) "a/b")
    "parent dir of nested path")
  (assert!
    (string.eq (& (aw.path-parent-dir "solo.tl")) "")
    "parent dir of bare filename")
  (assert!
    (string.eq (& (aw.path-parent-dir "/root.tl")) "/")
    "parent dir of root file"))

(test
  atomic-write-empty-batch
  (let
    [empty : cand_vec.Vec (cand_vec.new)]
    (assert!
      (match (aw.publish "test" (& empty) aw.no-faults quiet-report)
        [(Unchanged) true]
        [_ false])
      "empty batch returns Unchanged")))

(test
  atomic-write-fault-every-step
  (let
    [root : String (make-temp-root "aw-faults")]
    [target : String (child (& root) "target.tl")]
    [old-bytes : String "(define a : i64 1)\n(define b : i64 2)\n"]
    [new-bytes : String "(define a : i64\n  1)\n(define b : i64\n  2)\n"]
    ;; Every pre-rename fault leaves exact old bytes and cleans up temp sibling.
    (for [step
      (array
        aw.BeforeCreateTemp
        aw.AfterCreateTemp
        aw.MidWrite
        aw.AfterWrite
        aw.AfterSync
        aw.BeforeRename)]
      (write-text! (& target) (& old-bytes))
      (let
        [cands : cand_vec.Vec
          (one-candidate (& target) (& old-bytes) (& new-bytes))]
        [out : aw.Outcome
          (aw.publish "test" (& cands) (fault-at step) quiet-report)]
        (assert!
          (match out
            [(Failed _) true]
            [_ false])
          "pre-rename fault must fail")
        (assert!
          (string.eq (& (read-text (& target))) (& old-bytes))
          "pre-rename fault must leave exact old bytes")
        (assert!
          (dir-clean? (& root))
          "pre-rename fault must unlink temp file and create no .tlrw")))
    ;; AfterRename fault leaves exact new bytes and no temp file.
    (write-text! (& target) (& old-bytes))
    (let
      [cands : cand_vec.Vec
        (one-candidate (& target) (& old-bytes) (& new-bytes))]
      [out : aw.Outcome
        (aw.publish "test" (& cands) (fault-at aw.AfterRename) quiet-report)]
      (assert!
        (match out
          [(Failed _) true]
          [_ false])
        "after-rename fault reports Failed")
      (assert!
        (string.eq (& (read-text (& target))) (& new-bytes))
        "after-rename fault leaves exact new bytes")
      (assert! (dir-clean? (& root)) "after-rename leaves no temp or .tlrw"))
    ;; Clean publish replaces with new bytes, including empty-file replacement.
    (let
      [cands : cand_vec.Vec (one-candidate (& target) (& new-bytes) "")]
      (assert!
        (match (aw.publish "test" (& cands) aw.no-faults quiet-report)
          [(Committed) true]
          [_ false])
        "empty replacement commits")
      (assert! (string.eq (& (read-text (& target))) "") "empty file content")
      (assert! (dir-clean? (& root)) "clean dir after empty replacement"))
    (remove-tree! (& root))))

(test
  atomic-write-stale-concurrent-edit-rejected
  (let
    [root : String (make-temp-root "aw-stale")]
    [a : String (child (& root) "a.tl")]
    [b : String (child (& root) "b.tl")]
    (write-text! (& a) "a-old\n")
    (write-text! (& b) "b-concurrent-edit\n")
    (let
      [cands : cand_vec.Vec (cand_vec.new)]
      (cand_vec.push-ref!
        (&mut cands)
        (aw.Candidate (string.copy (& a)) "a-old\n" "a-new\n"))
      (cand_vec.push-ref!
        (&mut cands)
        (aw.Candidate (string.copy (& b)) "b-old\n" "b-new\n"))
      (assert!
        (match (aw.preflight "test" (& cands) quiet-report)
          [(Stale _) true]
          [_ false])
        "preflight rejects stale file")
      (assert!
        (match (aw.publish "test" (& cands) aw.no-faults quiet-report)
          [(Stale _) true]
          [_ false])
        "publish rejects stale file")
      (assert!
        (string.eq (& (read-text (& a))) "a-old\n")
        "stale batch leaves earlier file untouched")
      (assert!
        (string.eq (& (read-text (& b))) "b-concurrent-edit\n")
        "stale file keeps concurrent edit")
      (assert! (dir-clean? (& root)) "stale rejection leaves dir clean"))
    (remove-tree! (& root))))

(test
  atomic-write-hard-link
  (let
    [root : String (make-temp-root "aw-hardlink")]
    [target : String (child (& root) "target.tl")]
    [peer : String (child (& root) "peer.tl")]
    (write-text! (& target) "hard-old\n")
    (cfg
      (not windows)
      (make-hardlink! (& target) (& peer))
      (assert! (win-mklink "/H" (& peer) (& target)) "mklink /H failed"))
    (let
      [cands : cand_vec.Vec
        (one-candidate (& target) "hard-old\n" "hard-new\n")]
      (assert!
        (match (aw.publish "test" (& cands) aw.no-faults quiet-report)
          [(Committed) true]
          [_ false])
        "hard-linked file commits cleanly")
      (assert!
        (string.eq (& (read-text (& target))) "hard-new\n")
        "updated path has new content")
      (assert!
        (string.eq (& (read-text (& peer))) "hard-old\n")
        "peer hard link retains exact old content")
      (assert! (dir-clean? (& root)) "hard-link publish leaves dir clean"))
    (remove-tree! (& root))))

(test
  atomic-write-symlinks
  (let
    [root : String (make-temp-root "aw-symlink")]
    [sub : String (child (& root) "sub")]
    (match (fs.try-mkdir-if-missing (& sub))
      [(OkIoUnit) unit]
      [(ErrIoUnit _) (io.panic "mkdir sub failed")])
    (let
      [real : String (child (& sub) "real.tl")]
      [link1 : String (child (& root) "link1.tl")]
      (write-text! (& real) "sym-old\n")
      (cfg
        (not windows)
        (let
          [link2 : String (child (& root) "link2.tl")]
          (make-symlink! "sub/real.tl" (& link1))
          (make-symlink! "link1.tl" (& link2))
          ;; Multi-hop symlink updates target and both symlinks stay symlinks.
          (let
            [cands : cand_vec.Vec
              (one-candidate (& link2) "sym-old\n" "sym-new\n")]
            (assert!
              (match (aw.publish "test" (& cands) aw.no-faults quiet-report)
                [(Committed) true]
                [_ false])
              "symlink chain commits")
            (assert!
              (string.eq (& (host_fs_link.read-link (& link2))) "link1.tl")
              "outer symlink stays a symlink")
            (assert!
              (string.eq (& (host_fs_link.read-link (& link1))) "sub/real.tl")
              "inner symlink stays a symlink")
            (assert!
              (string.eq (& (read-text (& real))) "sym-new\n")
              "symlink target receives new bytes")
            (assert!
              (and (dir-clean? (& root)) (dir-clean? (& sub)))
              "symlink dirs stay clean"))
          ;; Duplicate alias (real + symlink in one batch) succeeds cleanly.
          (let
            [both : cand_vec.Vec (cand_vec.new)]
            (cand_vec.push-ref!
              (&mut both)
              (aw.Candidate (string.copy (& real)) "sym-new\n" "sym-v3\n"))
            (cand_vec.push-ref!
              (&mut both)
              (aw.Candidate (string.copy (& link1)) "sym-new\n" "sym-v3\n"))
            (assert!
              (match (aw.publish "test" (& both) aw.no-faults quiet-report)
                [(Committed) true]
                [_ false])
              "duplicate symlink alias commits")
            (assert!
              (string.eq (& (read-text (& real))) "sym-v3\n")
              "alias target updated"))
          ;; Symlink loop is rejected cleanly.
          (let
            [loop-a : String (child (& root) "loop_a.tl")]
            [loop-b : String (child (& root) "loop_b.tl")]
            (make-symlink! "loop_b.tl" (& loop-a))
            (make-symlink! "loop_a.tl" (& loop-b))
            (let
              [cands : cand_vec.Vec (one-candidate (& loop-a) "" "x")]
              (assert!
                (match (aw.publish "test" (& cands) aw.no-faults quiet-report)
                  [(Failed msg)
                    (string.contains (& msg) "too many symbolic links")]
                  [_ false])
                "symlink loop rejected")))
          ;; Dangling symlink is rejected cleanly.
          (let
            [dangling : String (child (& root) "dangling.tl")]
            [missing : String (child (& root) "absent.tl")]
            (make-symlink! "absent.tl" (& dangling))
            (let
              [cands : cand_vec.Vec (one-candidate (& dangling) "" "x")]
              (assert!
                (match (aw.publish "test" (& cands) aw.no-faults quiet-report)
                  [(Failed _) true]
                  [_ false])
                "dangling symlink rejected")
              (assert!
                (string.eq (& (read-text (& missing))) "<missing>")
                "dangling target not created"))))
        ;; Windows: test symlink when host permits mklink; always test missing.
        (begin
          (when
            (win-mklink "" (& link1) (& real))
            (let
              [cands : cand_vec.Vec
                (one-candidate (& link1) "sym-old\n" "sym-new\n")]
              (assert!
                (match (aw.publish "test" (& cands) aw.no-faults quiet-report)
                  [(Committed) true]
                  [_ false])
                "windows symlink commits")
              (assert!
                (match (fs.try-file-kind-no-follow (& link1))
                  [(OkFsFileKind kind) (fs.file-kind-other? kind)]
                  [(ErrFsFileKind _) false])
                "windows symlink stays a symlink")
              (assert!
                (string.eq (& (read-text (& real))) "sym-new\n")
                "windows symlink target updated")
              (assert!
                (and (dir-clean? (& root)) (dir-clean? (& sub)))
                "windows symlink dirs clean")))
          (let
            [missing : String (child (& root) "absent.tl")]
            [cands : cand_vec.Vec (one-candidate (& missing) "" "x")]
            (assert!
              (match (aw.publish "test" (& cands) aw.no-faults quiet-report)
                [(Failed _) true]
                [_ false])
              "missing file rejected")))))
    (remove-tree! (& root))))

(test
  atomic-write-unix-mode-preserved
  (cfg
    (not windows)
    (let
      [root : String (make-temp-root "aw-mode")]
      [target : String (child (& root) "exec.tl")]
      (write-text! (& target) "m-old\n")
      (chmod! (& target) 488)
      (let
        [cands : cand_vec.Vec (one-candidate (& target) "m-old\n" "m-new\n")]
        (assert!
          (match (aw.publish "test" (& cands) aw.no-faults quiet-report)
            [(Committed) true]
            [_ false])
          "mode-preserved publish commits")
        (assert! (= (file-mode (& target)) 488) "mode 0750 preserved"))
      (remove-tree! (& root)))
    unit))

(test
  atomic-write-over-1024-files
  (let
    [root : String (make-temp-root "aw-many")]
    [count : i64 1100]
    [cands : cand_vec.Vec (cand_vec.new)]
    (for [i (iterator.range 0 count)]
      (let
        [p : String
          (child
            (& root)
            (& (str_cat.str-cat "f" (string.int->string i) ".tl")))]
        (write-text! (& p) "old\n")
        (cand_vec.push-ref! (&mut cands) (aw.Candidate p "old\n" "new\n"))))
    (assert!
      (match (aw.publish "test" (& cands) aw.no-faults quiet-report)
        [(Committed) true]
        [_ false])
      "1100-file batch commits cleanly")
    (for [i (iterator.range 0 count)]
      (let
        [p : String
          (child
            (& root)
            (& (str_cat.str-cat "f" (string.int->string i) ".tl")))]
        (assert!
          (string.eq (& (read-text (& p))) "new\n")
          "every file in 1100-file batch updated")))
    (assert!
      (dir-clean? (& root))
      "1100-file batch leaves zero temp/.tlrw files")
    (remove-tree! (& root))))