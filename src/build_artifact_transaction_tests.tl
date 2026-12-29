;; Comprehensive tests for verified artifact transaction staging (#7614):
;; pure plan/validation/canonicalization/result/reuse checks, native streaming
;; & 64 KiB scratch import, same-name sibling writers, ancestor/stage-name
;; substitution, mid-import scratch mutation, short/zero-progress I/O,
;; cancellation, mode/flush/close/reopen/rewind/hash/verifier/cleanup fault
;; boundaries, and outside sentinel preservation.
(import build_artifact_transaction as txn)
(import stdlib.byte_buf)
(import stdlib.crypto_sha256 as sha)
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.profile)
(import stdlib.string)
(import stdlib.str_cat_runtime as cat)
(import stdlib.test)
(import stdlib.thread)
(import stdlib.time)

(define (make-test-root [prefix : (& str)]) : String
  (match (fs.try-create-temp-dir prefix)
    [(OkIoString path) path]
    [(ErrIoString why) (io.panic (io.error-message why))]))

(define (join-path [dir : (& str)] [name : (& str)]) : String
  (fs.path-join dir name))

(define (write-raw-file [path : (& str)] [content : (& str)]) : unit
  (match (io.try-write-file path (byte_buf.str-as-bytes content))
    [(OkIoUnit) unit]
    [(ErrIoUnit why) (io.panic (io.error-message why))]))

(define (write-raw-bytes [path : (& str)] [data : (& bytes)]) : unit
  (match (io.try-write-file path data)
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

(define (make-dir-checked [path : (& str)]) : unit
  (test.assert-i64-eq (fs.mkdir-status path) 0 "mkdir test subdir"))

(define (one-spec
  [role : (& str)]
  [name : (& str)]
  [mode : rooted.FileMode]
  [durability : txn.Durability]
  [ctx : i64]) : txn.ComponentSpec
  (txn.ComponentSpec (string.copy role) (string.copy name) mode durability ctx))

(define (make-single-plan
  [role : (& str)]
  [name : (& str)]
  [mode : rooted.FileMode]
  [durability : txn.Durability]
  [ctx : i64]) : txn.ComponentPlan
  (let
    [specs : (__tl_dyn-array txn.ComponentSpec)
      (__tl_make-array txn.ComponentSpec 1)]
    (set! (array-ref specs 0) (one-spec role name mode durability ctx))
    (match (txn.make-plan (& specs))
      [(PlanOk plan) plan]
      [(PlanErr _ _) (io.panic "expected valid single-component plan")])))

(define (make-pattern-bytes [length : i64] [seed : i64]) : byte_buf.ByteBuf
  (let
    [arr : (__tl_dyn-array u8) (__tl_make-array u8 length)]
    (for [i (iterator.range 0 length)]
      (set! (array-ref arr i) (cast (% (+ (* i 31) seed) 251) : u8)))
    (byte_buf.from-array arr)))

(define (cancel-always) : bool
  true)

(define (structural-magic-verifier
  [input : (& txn.VerifierInput)]
  [reader : (&mut rooted.Reader)]) : txn.VerifierDecision
  (let
    [buf : byte_buf.ByteBuf (byte_buf.from-array (__tl_make-array u8 4))]
    (match (rooted.read-into!
      reader
      (byte_buf.as-mut-bytes (&mut buf))
      4
      rooted.continue-read)
      [(Ok n)
        (cond
          [(and (string.eq (& input.role) "exec") (= n 4) (= input.context 101))
            (if (and
              (= (byte_buf.ref buf 0) (cast 69 : u8))
              (= (byte_buf.ref buf 1) (cast 76 : u8))
              (= (byte_buf.ref buf 2) (cast 70 : u8))
              (= (byte_buf.ref buf 3) (cast 33 : u8)))
              (txn.VerifierAccept 1101)
              (txn.VerifierReject 11))]
          [(and (string.eq (& input.role) "meta") (= n 4) (= input.context 202))
            (if (= (byte_buf.ref buf 0) (cast 77 : u8))
              (txn.VerifierAccept 1202)
              (txn.VerifierReject 12))]
          [(and (string.eq (& input.role) "blob") (= n 4) (= input.context 303))
            (txn.VerifierAccept 1303)]
          [else (txn.VerifierReject 99)])]
      [(Err _) (txn.VerifierReject 98)])))

(define (reject-verifier
  [_input : (& txn.VerifierInput)]
  [_reader : (&mut rooted.Reader)]) : txn.VerifierDecision
  (txn.VerifierReject 404))

(cfg
  (not windows)
  (define (linux-chmod-status [path : (& str)] [mode : i64]) : i64
    (let
      [cpath (io.c-string path)]
      (unsafe
        (syscall
          90
          (cast (ptr->int (ptr-cast (__tl_array-data cpath) : (Ptr u8))) : i64)
          mode)))))

(cfg
  (not windows)
  (define (linux-link-status [old-path : (& str)] [new-path : (& str)]) : i64
    (let
      [old-c (io.c-string old-path)]
      [new-c (io.c-string new-path)]
      (unsafe
        (syscall
          86
          (cast (ptr->int (ptr-cast (__tl_array-data old-c) : (Ptr u8))) : i64)
          (cast (ptr->int (ptr-cast (__tl_array-data new-c) : (Ptr u8))) : i64))))))

(cfg
  (not windows)
  (define (linux-symlink-status [target : (& str)] [link-path : (& str)]) : i64
    (let
      [target-c (io.c-string target)]
      [link-c (io.c-string link-path)]
      (unsafe
        (syscall
          88
          (cast
            (ptr->int (ptr-cast (__tl_array-data target-c) : (Ptr u8)))
            : i64)
          (cast (ptr->int (ptr-cast (__tl_array-data link-c) : (Ptr u8))) : i64))))))

;; 1. Pure plan validation, canonical ordering, collision, and config checks.
(test
  plan-validation-and-canonical-order
  (let
    [empty : (__tl_dyn-array txn.ComponentSpec)
      (__tl_make-array txn.ComponentSpec 0)]
    (test.assert-true
      (match (txn.make-plan (& empty))
        [(PlanErr (EmptyPlan) -1) true]
        [_ false])
      "empty plan rejected"))
  (let
    [too-many : (__tl_dyn-array txn.ComponentSpec)
      (__tl_make-array txn.ComponentSpec 257)]
    (for [i (iterator.range 0 257)]
      (let
        [r (cat.str-cat "r" (string.int->string i))]
        [n (cat.str-cat "f" (string.int->string i))]
        (set!
          (array-ref too-many i)
          (one-spec (& r) (& n) rooted.RegularFile (txn.Visible) i))))
    (test.assert-true
      (match (txn.make-plan (& too-many))
        [(PlanErr (TooManyComponents) -1) true]
        [_ false])
      "oversized plan rejected"))
  ;; Invalid role forms (including absolute/scratch paths, spaces, control chars).
  (let
    [bad-roles : (Array String 8)
      (array
        ""
        "."
        ".."
        "abs/path"
        "win\\path"
        "C:drive"
        "has space"
        "line\nbreak")]
    (for [bad (& bad-roles)]
      (let
        [specs : (__tl_dyn-array txn.ComponentSpec)
          (__tl_make-array txn.ComponentSpec 1)]
        (set!
          (array-ref specs 0)
          (one-spec bad "ok.bin" rooted.RegularFile (txn.Visible) 0))
        (test.assert-true
          (match (txn.make-plan (& specs))
            [(PlanErr (InvalidRole) 0) true]
            [_ false])
          "invalid role rejected"))))
  ;; Invalid component names (empty, dot, dotdot, separators, colon, absolute/scratch, NUL).
  (let
    [bad-names : (Array String 8)
      (array
        ""
        "."
        ".."
        "/abs/path"
        "scratch/nested"
        "win\\nested"
        "C:file"
        "sub/entry")]
    (for [bad (& bad-names)]
      (let
        [specs : (__tl_dyn-array txn.ComponentSpec)
          (__tl_make-array txn.ComponentSpec 1)]
        (set!
          (array-ref specs 0)
          (one-spec "bin" bad rooted.RegularFile (txn.Visible) 0))
        (test.assert-true
          (match (txn.make-plan (& specs))
            [(PlanErr (InvalidComponentName) 0) true]
            [_ false])
          "invalid component name rejected"))))
  ;; Embedded NUL and invalid UTF-8 and >255 byte name.
  (let
    [nul-buf
      (byte_buf.push
        (byte_buf.push (byte_buf.new) (cast 97 : u8))
        (cast 0 : u8))]
    [nul-name : String (byte_buf.to-string nul-buf)]
    [utf8-buf
      (byte_buf.push
        (byte_buf.push (byte_buf.new) (cast 65 : u8))
        (cast 255 : u8))]
    [utf8-name : String (byte_buf.to-string utf8-buf)]
    [long-buf (byte_buf.with-capacity 256)]
    (for [_i (iterator.range 0 256)]
      (set! long-buf (byte_buf.push long-buf (cast 97 : u8))))
    (let
      [long-name : String (byte_buf.to-string long-buf)]
      [specs : (__tl_dyn-array txn.ComponentSpec)
        (__tl_make-array txn.ComponentSpec 1)]
      (set!
        (array-ref specs 0)
        (one-spec "bin" (& nul-name) rooted.RegularFile (txn.Visible) 0))
      (test.assert-true
        (match (txn.make-plan (& specs))
          [(PlanErr (InvalidComponentName) 0) true]
          [_ false])
        "NUL name rejected")
      (set!
        (array-ref specs 0)
        (one-spec "bin" (& utf8-name) rooted.RegularFile (txn.Visible) 0))
      (test.assert-true
        (match (txn.make-plan (& specs))
          [(PlanErr (InvalidComponentUtf8 1) 0) true]
          [_ false])
        "invalid UTF-8 offset reported")
      (set!
        (array-ref specs 0)
        (one-spec "bin" (& long-name) rooted.RegularFile (txn.Visible) 0))
      (test.assert-true
        (match (txn.make-plan (& specs))
          [(PlanErr (ComponentNameTooLong) 0) true]
          [_ false])
        ">255 name rejected")))
  ;; Duplicate role, duplicate name, case-insensitive collision.
  (let
    [dup-role : (__tl_dyn-array txn.ComponentSpec)
      (__tl_make-array txn.ComponentSpec 2)]
    (set!
      (array-ref dup-role 0)
      (one-spec "bin" "a.bin" rooted.RegularFile (txn.Visible) 0))
    (set!
      (array-ref dup-role 1)
      (one-spec "bin" "b.bin" rooted.RegularFile (txn.Visible) 0))
    (test.assert-true
      (match (txn.make-plan (& dup-role))
        [(PlanErr (DuplicateRole) 1) true]
        [_ false])
      "duplicate role rejected"))
  (let
    [dup-name : (__tl_dyn-array txn.ComponentSpec)
      (__tl_make-array txn.ComponentSpec 2)]
    (set!
      (array-ref dup-name 0)
      (one-spec "a" "same.bin" rooted.RegularFile (txn.Visible) 0))
    (set!
      (array-ref dup-name 1)
      (one-spec "b" "same.bin" rooted.RegularFile (txn.Visible) 0))
    (test.assert-true
      (match (txn.make-plan (& dup-name))
        [(PlanErr (DuplicateComponentName) 1) true]
        [_ false])
      "duplicate component name rejected"))
  (let
    [ci-name : (__tl_dyn-array txn.ComponentSpec)
      (__tl_make-array txn.ComponentSpec 2)]
    (set!
      (array-ref ci-name 0)
      (one-spec "a" "App.Bin" rooted.RegularFile (txn.Visible) 0))
    (set!
      (array-ref ci-name 1)
      (one-spec "b" "app.bin" rooted.RegularFile (txn.Visible) 0))
    (test.assert-true
      (match (txn.make-plan (& ci-name))
        [(PlanErr (CaseInsensitiveNameCollision) 1) true]
        [_ false])
      "case-insensitive collision rejected"))
  ;; Canonical ordering is independent of input order.
  (let
    [order-a : (__tl_dyn-array txn.ComponentSpec)
      (__tl_make-array txn.ComponentSpec 3)]
    [order-b : (__tl_dyn-array txn.ComponentSpec)
      (__tl_make-array txn.ComponentSpec 3)]
    (set!
      (array-ref order-a 0)
      (one-spec "meta" "m.txt" rooted.PrivateFile (txn.Visible) 2))
    (set!
      (array-ref order-a 1)
      (one-spec "blob" "b.obj" rooted.RegularFile (txn.FileData) 1))
    (set!
      (array-ref order-a 2)
      (one-spec "exec" "e.bin" rooted.ExecutableFile (txn.FileData) 3))
    (set!
      (array-ref order-b 0)
      (one-spec "exec" "e.bin" rooted.ExecutableFile (txn.FileData) 3))
    (set!
      (array-ref order-b 1)
      (one-spec "meta" "m.txt" rooted.PrivateFile (txn.Visible) 2))
    (set!
      (array-ref order-b 2)
      (one-spec "blob" "b.obj" rooted.RegularFile (txn.FileData) 1))
    (match (txn.make-plan (& order-a))
      [(PlanErr _ _) (test.assert-true false "plan A valid")]
      [(PlanOk pa)
        (match (txn.make-plan (& order-b))
          [(PlanErr _ _) (test.assert-true false "plan B valid")]
          [(PlanOk pb)
            (test.assert-i64-eq (txn.plan-component-count (& pa)) 3 "count 3")
            (for [i (iterator.range 0 3)]
              (let
                [ca (txn.plan-component-at (& pa) i)]
                [cb (txn.plan-component-at (& pb) i)]
                (test.assert-true
                  (string.eq (& ca.role) (& cb.role))
                  "canonical role order matches")))
            (let
              [c0 (txn.plan-component-at (& pa) 0)]
              [c1 (txn.plan-component-at (& pa) 1)]
              [c2 (txn.plan-component-at (& pa) 2)]
              (test.assert-true
                (string.eq (& c0.role) "blob")
                "first role is blob")
              (test.assert-true
                (string.eq (& c1.role) "exec")
                "second role is exec")
              (test.assert-true
                (string.eq (& c2.role) "meta")
                "third role is meta"))])]))
  ;; Invalid parent path & config rejected before mutation.
  (let
    [plan (make-single-plan "bin" "a.bin" rooted.RegularFile (txn.Visible) 0)]
    [cfg (txn.default-stage-config)]
    (with
      ([res
          (txn.begin-stage "" (& cfg) (& plan) rooted.never-cancelled)
          txn.drop-begin-stage-result])
      (test.assert-true
        (match res
          [(BeginStageErr rep)
            (and
              (not rep.cleanup.attempted)
              (match rep.primary
                [(InvalidParentPath) true]
                [_ false]))]
          [_ false])
        "empty parent rejected before mutation"))
    (let
      [bad-cfg
        (txn.StageConfig
          "bad/prefix"
          16
          0
          (txn.RandomStageNames)
          (txn.FaultNone))]
      (with
        ([res
            (txn.begin-stage "." (& bad-cfg) (& plan) rooted.never-cancelled)
            txn.drop-begin-stage-result])
        (test.assert-true
          (match res
            [(BeginStageErr rep)
              (and
                (not rep.cleanup.attempted)
                (match rep.primary
                  [(InvalidStageConfig) true]
                  [_ false]))]
            [_ false])
          "invalid stage prefix rejected before mutation")))))

;; Helper: run full 3-component streaming + scratch-import pipeline into `out-dir`
;; and return the VerifiedStage.
(define (run-three-component-pipeline
  [out-dir : (& str)]
  [scratch-dir : (& str)]
  [plan : (& txn.ComponentPlan)]) : txn.VerifyStageResult
  (let
    [cfg (txn.default-stage-config)]
    (match (txn.begin-stage out-dir (& cfg) plan rooted.never-cancelled)
      [(BeginStageErr rep) (txn.VerifyStageErr rep)]
      [(BeginStageOk begun)
        (match (txn.begin-populating begun rooted.never-cancelled)
          [(PopulatingErr rep) (txn.VerifyStageErr rep)]
          [(PopulatingOk pop0)
            (let
              [pop : txn.PopulatingStage pop0]
              [exec-a : String "ELF!part1-"]
              [exec-b : String "part2-"]
              [exec-c : String "tail"]
              [meta-body : String "META-v1"]
              (let
                [r1
                  (txn.open-component-writer!
                    (&mut pop)
                    "exec"
                    rooted.never-cancelled)]
                (unless
                  (txn.report-ok? (& r1))
                  (let
                    [_ (txn.abort-populating! pop)]
                    (return (txn.VerifyStageErr r1)))))
              (let
                [r2
                  (txn.write-component-chunk!
                    (&mut pop)
                    (byte_buf.str-as-bytes (& exec-a))
                    rooted.never-cancelled)]
                [r3
                  (txn.write-component-chunk!
                    (&mut pop)
                    (byte_buf.str-as-bytes (& exec-b))
                    rooted.never-cancelled)]
                [r4
                  (txn.write-component-chunk!
                    (&mut pop)
                    (byte_buf.str-as-bytes (& exec-c))
                    rooted.never-cancelled)]
                [r5
                  (txn.finish-component-write!
                    (&mut pop)
                    rooted.never-cancelled)]
                (unless
                  (and
                    (txn.report-ok? (& r2))
                    (txn.report-ok? (& r3))
                    (txn.report-ok? (& r4))
                    (txn.report-ok? (& r5)))
                  (let
                    [_ (txn.abort-populating! pop)]
                    (return (txn.VerifyStageErr r5)))))
              ;; Stream 150 KiB (>2x 64 KiB buffer) from private scratch directory.
              (with
                ([sdir
                    (rooted.open-root scratch-dir rooted.never-cancelled)
                    rooted.drop-directory])
                (let
                  [ri
                    (txn.import-component-from-scratch!
                      (&mut pop)
                      "blob"
                      (& sdir)
                      "imported.bin"
                      rooted.never-cancelled)]
                  [_ (rooted.close-directory! (&mut sdir))]
                  (unless
                    (txn.report-ok? (& ri))
                    (let
                      [_ (txn.abort-populating! pop)]
                      (return (txn.VerifyStageErr ri))))))
              ;; Leave final component open and let `seal-stage` seal it.
              (let
                [ro
                  (txn.open-component-writer!
                    (&mut pop)
                    "meta"
                    rooted.never-cancelled)]
                [rw
                  (txn.write-component-chunk!
                    (&mut pop)
                    (byte_buf.str-as-bytes (& meta-body))
                    rooted.never-cancelled)]
                (unless
                  (and (txn.report-ok? (& ro)) (txn.report-ok? (& rw)))
                  (let
                    [_ (txn.abort-populating! pop)]
                    (return (txn.VerifyStageErr rw)))))
              (match (txn.seal-stage pop rooted.never-cancelled)
                [(SealStageErr rep) (txn.VerifyStageErr rep)]
                [(SealStageOk sealed)
                  (txn.verify-stage
                    sealed
                    structural-magic-verifier
                    rooted.never-cancelled)]))])])))

;; 2. Full happy path: streaming writes + 64 KiB scratch import + independent
;;    verification + rewound retained readers + canonical path-free bindings.
(test
  happy-path-streaming-scratch-verify-and-canonical-bindings
  (let
    [root (make-test-root "typelisp-txn-happy")]
    [out-a (join-path (& root) "out-a")]
    [out-b (join-path (& root) "out-b")]
    [scratch (join-path (& root) "scratch")]
    [sentinel (join-path (& root) "outside-sentinel.txt")]
    (make-dir-checked (& out-a))
    (make-dir-checked (& out-b))
    (make-dir-checked (& scratch))
    (write-raw-file (& sentinel) "untouched-sentinel")
    (let
      [blob-data (make-pattern-bytes 150000 17)]
      (write-raw-bytes
        (& (join-path (& scratch) "imported.bin"))
        (byte_buf.as-bytes (& blob-data))))
    (let
      [specs : (__tl_dyn-array txn.ComponentSpec)
        (__tl_make-array txn.ComponentSpec 3)]
      (set!
        (array-ref specs 0)
        (one-spec "exec" "tool.exe" rooted.ExecutableFile (txn.FileData) 101))
      (set!
        (array-ref specs 1)
        (one-spec "meta" "tool.meta" rooted.PrivateFile (txn.Visible) 202))
      (set!
        (array-ref specs 2)
        (one-spec "blob" "imported.obj" rooted.RegularFile (txn.FileData) 303))
      (match (txn.make-plan (& specs))
        [(PlanErr _ _) (test.assert-true false "plan valid")]
        [(PlanOk plan)
          (match (run-three-component-pipeline (& out-a) (& scratch) (& plan))
            [(VerifyStageErr _)
              (test.assert-true false "pipeline A should succeed")]
            [(VerifyStageOk va0)
              (let
                [va : txn.VerifiedStage va0]
                (test.assert-i64-eq
                  (txn.verified-component-count (& va))
                  3
                  "3 verified components")
                ;; Check canonical order: blob, exec, meta.
                (let
                  [b0 (txn.verified-binding-at (& va) 0)]
                  [b1 (txn.verified-binding-at (& va) 1)]
                  [b2 (txn.verified-binding-at (& va) 2)]
                  [s0 (txn.verified-snapshot-at (& va) 0)]
                  [s1 (txn.verified-snapshot-at (& va) 1)]
                  [s2 (txn.verified-snapshot-at (& va) 2)]
                  (test.assert-true (string.eq (& b0.role) "blob") "b0 role")
                  (test.assert-true
                    (string.eq (& b0.name) "imported.obj")
                    "b0 name")
                  (test.assert-i64-eq b0.length 150000 "b0 length")
                  (test.assert-i64-eq b0.verifier-tag 1303 "b0 verifier tag")
                  (test.assert-true (string.eq (& b1.role) "exec") "b1 role")
                  (test.assert-i64-eq b1.length 20 "b1 length")
                  (test.assert-i64-eq b1.verifier-tag 1101 "b1 verifier tag")
                  (test.assert-true (string.eq (& b2.role) "meta") "b2 role")
                  (test.assert-i64-eq b2.length 7 "b2 length")
                  (test.assert-i64-eq b2.verifier-tag 1202 "b2 verifier tag")
                  ;; Snapshots carry distinct physical file identities.
                  (test.assert-true
                    (match s0.result
                      [(Ok) true]
                      [_ false])
                    "s0 ok")
                  (test.assert-true
                    (match s1.result
                      [(Ok) true]
                      [_ false])
                    "s1 ok")
                  (test.assert-true
                    (match s2.result
                      [(Ok) true]
                      [_ false])
                    "s2 ok")
                  (test.assert-true
                    (not (rooted.same-file-identity? s0 s1))
                    "s0 != s1")
                  (test.assert-true
                    (not (rooted.same-file-identity? s1 s2))
                    "s1 != s2")
                  (cfg
                    (not windows)
                    (begin
                      (test.assert-i64-eq s0.permissions 420 "blob mode 0644")
                      (test.assert-i64-eq s1.permissions 493 "exec mode 0755")
                      (test.assert-i64-eq s2.permissions 384 "meta mode 0600"))
                    unit))
                ;; Retained verified reader starts rewound at 0 and can be rewound again.
                (let
                  [rd-buf (byte_buf.from-array (__tl_make-array u8 32))]
                  (test.assert-true
                    (match (txn.verified-read-into!
                      (&mut va)
                      1
                      (byte_buf.as-mut-bytes (&mut rd-buf))
                      32
                      rooted.continue-read)
                      [(Ok 20)
                        (string.eq
                          (&
                            (byte_buf.bytes-to-string
                              (byte_buf.bytes-slice-view
                                (byte_buf.as-bytes (& rd-buf))
                                0
                                20)))
                          "ELF!part1-part2-tail")]
                      [_ false])
                    "verified reader 1 starts rewound at 0")
                  (test.assert-true
                    (rooted.ok?
                      (txn.verified-rewind-reader!
                        (&mut va)
                        1
                        rooted.continue-read))
                    "verified reader rewinds cleanly"))
                (let
                  [id-st (txn.verified-stage-identity (& va))]
                  (test.assert-true
                    (and (rooted.ok? id-st.operation) (rooted.ok? id-st.close))
                    "stage identity intact"))
                ;; Run identical pipeline in a second directory and prove canonical
                ;; bindings & canonical digest are identical while file identities differ.
                (match (run-three-component-pipeline
                  (& out-b)
                  (& scratch)
                  (& plan))
                  [(VerifyStageErr _)
                    (let
                      [_ (txn.abort-verified! va)]
                      (test.assert-true false "pipeline B should succeed"))]
                  [(VerifyStageOk vb)
                    (for [i (iterator.range 0 3)]
                      (test.assert-true
                        (txn.binding-eq?
                          (txn.verified-binding-at (& va) i)
                          (txn.verified-binding-at (& vb) i))
                        "canonical bindings identical across output dirs")
                      (test.assert-true
                        (not
                          (rooted.same-file-identity?
                            (txn.verified-snapshot-at (& va) i)
                            (txn.verified-snapshot-at (& vb) i)))
                        "physical identities remain distinct"))
                    (match (txn.canonical-bindings-digest (& va))
                      [(Sha256FinalizeOk da)
                        (match (txn.canonical-bindings-digest (& vb))
                          [(Sha256FinalizeOk db)
                            (test.assert-true
                              (sha.digest-eq? (& da) (& db))
                              "canonical binding digest path-independent")]
                          [_ (test.assert-true false "digest B ok")])]
                      [_ (test.assert-true false "digest A ok")])
                    (let
                      [clean-a (txn.abort-verified! va)]
                      [clean-b (txn.abort-verified! vb)]
                      (test.assert-true (txn.cleanup-ok? (& clean-a)) "clean A")
                      (test.assert-true (txn.cleanup-ok? (& clean-b)) "clean B"))]))])]))
    (test.assert-i64-eq (dir-entry-count (& out-a)) 0 "out-a clean after abort")
    (test.assert-i64-eq (dir-entry-count (& out-b)) 0 "out-b clean after abort")
    (test.assert-true
      (string.eq (& (read-raw-string (& sentinel))) "untouched-sentinel")
      "outside sentinel preserved")
    (cleanup-test-tree (& root))))

;; 3. Runtime closed/failed guards, undeclared roles, missing components,
;;    duplicate population, and lexical drop cleanup across all 4 phases.
(test
  runtime-guards-undeclared-missing-and-lexical-drop
  (let
    [root (make-test-root "typelisp-txn-guards")]
    [out (join-path (& root) "out")]
    [sentinel (join-path (& root) "sentinel.txt")]
    (make-dir-checked (& out))
    (write-raw-file (& sentinel) "keep-me")
    (let
      [specs : (__tl_dyn-array txn.ComponentSpec)
        (__tl_make-array txn.ComponentSpec 2)]
      (set!
        (array-ref specs 0)
        (one-spec "a" "a.bin" rooted.RegularFile (txn.Visible) 0))
      (set!
        (array-ref specs 1)
        (one-spec "b" "b.bin" rooted.RegularFile (txn.Visible) 0))
      (match (txn.make-plan (& specs))
        [(PlanErr _ _) (test.assert-true false "plan valid")]
        [(PlanOk plan)
          (let
            [cfg (txn.default-stage-config)]
            ;; Undeclared role, active-writer guards, duplicate population, missing component.
            (match (txn.begin-stage
              (& out)
              (& cfg)
              (& plan)
              rooted.never-cancelled)
              [(BeginStageErr _) (test.assert-true false "begin ok")]
              [(BeginStageOk begun)
                (match (txn.begin-populating begun rooted.never-cancelled)
                  [(PopulatingErr _) (test.assert-true false "populate ok")]
                  [(PopulatingOk pop0)
                    (let
                      [pop : txn.PopulatingStage pop0]
                      [chunk : String "hello"]
                      (test.assert-true
                        (match (txn.open-component-writer!
                          (&mut pop)
                          "undeclared"
                          rooted.never-cancelled).primary
                          [(UndeclaredRole) true]
                          [_ false])
                        "undeclared role rejected before mutation")
                      (test.assert-true
                        (match (txn.write-component-chunk!
                          (&mut pop)
                          (byte_buf.str-as-bytes (& chunk))
                          rooted.never-cancelled).primary
                          [(NoActiveWriter) true]
                          [_ false])
                        "chunk without active writer rejected")
                      (test.assert-true
                        (match (txn.finish-component-write!
                          (&mut pop)
                          rooted.never-cancelled).primary
                          [(NoActiveWriter) true]
                          [_ false])
                        "finish without active writer rejected")
                      (test.assert-true
                        (txn.report-ok?
                          (&
                            (txn.open-component-writer!
                              (&mut pop)
                              "a"
                              rooted.never-cancelled)))
                        "open a ok")
                      (test.assert-true
                        (match (txn.open-component-writer!
                          (&mut pop)
                          "b"
                          rooted.never-cancelled).primary
                          [(ActiveWriterOpen) true]
                          [_ false])
                        "opening b while a is active rejected")
                      (test.assert-true
                        (txn.report-ok?
                          (&
                            (txn.write-component-chunk!
                              (&mut pop)
                              (byte_buf.str-as-bytes (& chunk))
                              rooted.never-cancelled)))
                        "write a ok")
                      (test.assert-true
                        (txn.report-ok?
                          (&
                            (txn.finish-component-write!
                              (&mut pop)
                              rooted.never-cancelled)))
                        "finish a ok")
                      (test.assert-true
                        (match (txn.open-component-writer!
                          (&mut pop)
                          "a"
                          rooted.never-cancelled).primary
                          [(ComponentAlreadyPopulated) true]
                          [_ false])
                        "re-opening sealed component rejected")
                      ;; Missing component b caught by seal-stage + exact cleanup.
                      (match (txn.seal-stage pop rooted.never-cancelled)
                        [(SealStageOk s)
                          (let
                            [_ (txn.abort-sealed! s)]
                            (test.assert-true false "missing b must fail"))]
                        [(SealStageErr rep)
                          (test.assert-true
                            (match rep.primary
                              [(MissingComponent) true]
                              [_ false])
                            "MissingComponent reported")
                          (test.assert-i64-eq rep.component-index 1 "index 1")
                          (test.assert-true
                            (txn.cleanup-ok? (& rep.cleanup))
                            "missing-component cleanup succeeded")]))])])
            (test.assert-i64-eq
              (dir-entry-count (& out))
              0
              "out empty after missing-component cleanup")
            ;; Sticky failure guard on SizeOverflow prevents reuse.
            (let
              [tiny-cfg
                (txn.StageConfig
                  ".tl-tiny"
                  4
                  4
                  (txn.RandomStageNames)
                  (txn.FaultNone))]
              [single
                (make-single-plan
                  "a"
                  "a.bin"
                  rooted.RegularFile
                  (txn.Visible)
                  0)]
              (match (txn.begin-stage
                (& out)
                (& tiny-cfg)
                (& single)
                rooted.never-cancelled)
                [(BeginStageErr _) (test.assert-true false "begin tiny ok")]
                [(BeginStageOk begun)
                  (match (txn.begin-populating begun rooted.never-cancelled)
                    [(PopulatingErr _) (test.assert-true false "pop tiny ok")]
                    [(PopulatingOk pop0)
                      (let
                        [pop : txn.PopulatingStage pop0]
                        [big : String "12345"]
                        [small : String "ok"]
                        (test.assert-true
                          (txn.report-ok?
                            (&
                              (txn.open-component-writer!
                                (&mut pop)
                                "a"
                                rooted.never-cancelled)))
                          "open tiny ok")
                        (test.assert-true
                          (match (txn.write-component-chunk!
                            (&mut pop)
                            (byte_buf.str-as-bytes (& big))
                            rooted.never-cancelled).primary
                            [(SizeOverflow) true]
                            [_ false])
                          "size overflow detected")
                        ;; Reuse after sticky failure must be rejected as StageFailed.
                        (test.assert-true
                          (match (txn.write-component-chunk!
                            (&mut pop)
                            (byte_buf.str-as-bytes (& small))
                            rooted.never-cancelled).primary
                            [(StageFailed) true]
                            [_ false])
                          "sticky failure rejects subsequent chunk")
                        (match (txn.seal-stage pop rooted.never-cancelled)
                          [(SealStageOk s)
                            (let
                              [_ (txn.abort-sealed! s)]
                              (test.assert-true
                                false
                                "failed stage cannot seal"))]
                          [(SealStageErr rep)
                            (test.assert-true
                              (match rep.primary
                                [(StageFailed) true]
                                [_ false])
                              "seal rejects failed stage")
                            (test.assert-true
                              (txn.cleanup-ok? (& rep.cleanup))
                              "failed stage cleaned up cleanly")]))])]))
            ;; Lexical drop cleanup at BegunStage, PopulatingStage (with open writer),
            ;; SealedStage, and VerifiedStage leaves zero leftover entries.
            (let
              [single
                (make-single-plan
                  "a"
                  "a.bin"
                  rooted.RegularFile
                  (txn.Visible)
                  0)]
              (with
                ([r
                    (txn.begin-stage
                      (& out)
                      (& cfg)
                      (& single)
                      rooted.never-cancelled)
                    txn.drop-begin-stage-result])
                (test.assert-true
                  (match r
                    [(BeginStageOk _) true]
                    [_ false])
                  "begun lexical drop"))
              (test.assert-i64-eq
                (dir-entry-count (& out))
                0
                "begun drop cleaned")
              (match (txn.begin-stage
                (& out)
                (& cfg)
                (& single)
                rooted.never-cancelled)
                [(BeginStageErr _) (test.assert-true false "begin drop2 ok")]
                [(BeginStageOk begun)
                  (match (txn.begin-populating begun rooted.never-cancelled)
                    [(PopulatingErr _) (test.assert-true false "pop drop2 ok")]
                    [(PopulatingOk pop0)
                      (with
                        ([pop pop0 txn.drop-populating-stage])
                        (let
                          [data : String "partial"]
                          (test.assert-true
                            (txn.report-ok?
                              (&
                                (txn.open-component-writer!
                                  (&mut pop)
                                  "a"
                                  rooted.never-cancelled)))
                            "open before drop")
                          (test.assert-true
                            (txn.report-ok?
                              (&
                                (txn.write-component-chunk!
                                  (&mut pop)
                                  (byte_buf.str-as-bytes (& data))
                                  rooted.never-cancelled)))
                            "write before drop")))])])
              (test.assert-i64-eq
                (dir-entry-count (& out))
                0
                "populating lexical drop with open writer cleaned")
              (match (txn.begin-stage
                (& out)
                (& cfg)
                (& single)
                rooted.never-cancelled)
                [(BeginStageErr _) (test.assert-true false "begin drop3 ok")]
                [(BeginStageOk begun)
                  (match (txn.begin-populating begun rooted.never-cancelled)
                    [(PopulatingErr _) (test.assert-true false "pop drop3 ok")]
                    [(PopulatingOk pop0)
                      (let
                        [pop : txn.PopulatingStage pop0]
                        [data : String "sealed-drop"]
                        (test.assert-true
                          (txn.report-ok?
                            (&
                              (txn.open-component-writer!
                                (&mut pop)
                                "a"
                                rooted.never-cancelled)))
                          "open drop3")
                        (test.assert-true
                          (txn.report-ok?
                            (&
                              (txn.write-component-chunk!
                                (&mut pop)
                                (byte_buf.str-as-bytes (& data))
                                rooted.never-cancelled)))
                          "write drop3")
                        (with
                          ([sr
                              (txn.seal-stage pop rooted.never-cancelled)
                              txn.drop-seal-stage-result])
                          (test.assert-true
                            (match sr
                              [(SealStageOk _) true]
                              [_ false])
                            "sealed lexical drop")))])])
              (test.assert-i64-eq
                (dir-entry-count (& out))
                0
                "sealed lexical drop cleaned")))]))
    (test.assert-true
      (string.eq (& (read-raw-string (& sentinel))) "keep-me")
      "sentinel preserved")
    (cleanup-test-tree (& root))))

;; 4. Stage collisions, exhaustion vs IO/entropy failure, and same-name sibling writers.
(test
  stage-collisions-exhaustion-and-sibling-writers
  (let
    [root (make-test-root "typelisp-txn-collide")]
    [out (join-path (& root) "out")]
    [col0 (join-path (& out) "collide-0")]
    [col1 (join-path (& out) "collide-1")]
    [col0-sentinel (join-path (& col0) "preexisting.txt")]
    [plan (make-single-plan "app" "app.bin" rooted.RegularFile (txn.Visible) 0)]
    (make-dir-checked (& out))
    (make-dir-checked (& col0))
    (write-raw-file (& col0-sentinel) "preexisting")
    ;; Collide once, succeed on retry 2.
    (let
      [names : (__tl_dyn-array String) (__tl_make-array String 2)]
      (set! (array-ref names 0) "collide-0")
      (set! (array-ref names 1) "collide-1")
      (let
        [cfg
          (txn.StageConfig
            ".tl-stage"
            2
            0
            (txn.ScriptedStageNames names)
            (txn.FaultNone))]
        (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
          [(BeginStageErr _) (test.assert-true false "retry 2 should succeed")]
          [(BeginStageOk begun)
            (test.assert-true
              (string.eq (txn.begun-stage-name (& begun)) "collide-1")
              "acquired collide-1 after collide-0 collision")
            (let
              [clean (txn.abort-begun! begun)]
              (test.assert-true (txn.cleanup-ok? (& clean)) "cleaned collide-1"))])))
    (test.assert-true
      (entry-exists? (& col0-sentinel))
      "preexisting collide-0 untouched")
    (test.assert-true (not (entry-exists? (& col1))) "collide-1 removed")
    ;; Exhaust all retries -> StageNameCollisionExhausted.
    (make-dir-checked (& col1))
    (let
      [names : (__tl_dyn-array String) (__tl_make-array String 2)]
      (set! (array-ref names 0) "collide-0")
      (set! (array-ref names 1) "collide-1")
      (let
        [cfg
          (txn.StageConfig
            ".tl-stage"
            2
            0
            (txn.ScriptedStageNames names)
            (txn.FaultNone))]
        (with
          ([res
              (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
              txn.drop-begin-stage-result])
          (test.assert-true
            (match res
              [(BeginStageErr rep)
                (and
                  (txn.cleanup-ok? (& rep.cleanup))
                  (match rep.primary
                    [(StageNameCollisionExhausted) true]
                    [_ false]))]
              [_ false])
            "exhausted retries distinguished as StageNameCollisionExhausted"))))
    ;; Distinguish from missing parent (NotFound) and entropy failure.
    (let
      [cfg (txn.default-stage-config)]
      [missing (join-path (& root) "does-not-exist")]
      (with
        ([res
            (txn.begin-stage
              (& missing)
              (& cfg)
              (& plan)
              rooted.never-cancelled)
            txn.drop-begin-stage-result])
        (test.assert-true
          (match res
            [(BeginStageErr rep)
              (match rep.primary
                [(RootedError (NotFound)) true]
                [_ false])]
            [_ false])
          "missing parent distinguished as RootedError NotFound")))
    (let
      [ent-cfg
        (txn.StageConfig
          ".tl-stage"
          4
          0
          (txn.RandomStageNames)
          (txn.FaultStageEntropy))]
      (with
        ([res
            (txn.begin-stage
              (& out)
              (& ent-cfg)
              (& plan)
              rooted.never-cancelled)
            txn.drop-begin-stage-result])
        (test.assert-true
          (match res
            [(BeginStageErr rep)
              (and
                (txn.cleanup-ok? (& rep.cleanup))
                (match rep.primary
                  [(StageEntropyFailure) true]
                  [_ false]))]
            [_ false])
          "entropy failure distinguished")))
    ;; Two concurrent sibling writers targeting the same logical name.
    (let
      [cfg (txn.default-stage-config)]
      (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "writer 1 begin ok")]
        [(BeginStageOk b1)
          (match (txn.begin-stage
            (& out)
            (& cfg)
            (& plan)
            rooted.never-cancelled)
            [(BeginStageErr _)
              (let
                [_ (txn.abort-begun! b1)]
                (test.assert-true false "writer 2 begin ok"))]
            [(BeginStageOk b2)
              (test.assert-true
                (not
                  (string.eq
                    (txn.begun-stage-name (& b1))
                    (txn.begun-stage-name (& b2))))
                "sibling writers get distinct stage names")
              (match (txn.begin-populating b1 rooted.never-cancelled)
                [(PopulatingErr _)
                  (let
                    [_ (txn.abort-begun! b2)]
                    (test.assert-true false "pop1 ok"))]
                [(PopulatingOk p1a)
                  (match (txn.begin-populating b2 rooted.never-cancelled)
                    [(PopulatingErr _)
                      (let
                        [_ (txn.abort-populating! p1a)]
                        (test.assert-true false "pop2 ok"))]
                    [(PopulatingOk p2a)
                      (let
                        [p1 : txn.PopulatingStage p1a]
                        [p2 : txn.PopulatingStage p2a]
                        [d1 : String "writer-one-payload"]
                        [d2 : String "writer-two-different-payload"]
                        (test.assert-true
                          (txn.report-ok?
                            (&
                              (txn.open-component-writer!
                                (&mut p1)
                                "app"
                                rooted.never-cancelled)))
                          "w1 open")
                        (test.assert-true
                          (txn.report-ok?
                            (&
                              (txn.open-component-writer!
                                (&mut p2)
                                "app"
                                rooted.never-cancelled)))
                          "w2 open")
                        (test.assert-true
                          (txn.report-ok?
                            (&
                              (txn.write-component-chunk!
                                (&mut p1)
                                (byte_buf.str-as-bytes (& d1))
                                rooted.never-cancelled)))
                          "w1 write")
                        (test.assert-true
                          (txn.report-ok?
                            (&
                              (txn.write-component-chunk!
                                (&mut p2)
                                (byte_buf.str-as-bytes (& d2))
                                rooted.never-cancelled)))
                          "w2 write")
                        (match (txn.seal-stage p1 rooted.never-cancelled)
                          [(SealStageErr _)
                            (let
                              [_ (txn.abort-populating! p2)]
                              (test.assert-true false "seal1 ok"))]
                          [(SealStageOk s1)
                            (match (txn.seal-stage p2 rooted.never-cancelled)
                              [(SealStageErr _)
                                (let
                                  [_ (txn.abort-sealed! s1)]
                                  (test.assert-true false "seal2 ok"))]
                              [(SealStageOk s2)
                                (match (txn.verify-stage
                                  s1
                                  txn.accept-all-verifier
                                  rooted.never-cancelled)
                                  [(VerifyStageErr _)
                                    (let
                                      [_ (txn.abort-sealed! s2)]
                                      (test.assert-true false "verify1 ok"))]
                                  [(VerifyStageOk v1)
                                    (match (txn.verify-stage
                                      s2
                                      txn.accept-all-verifier
                                      rooted.never-cancelled)
                                      [(VerifyStageErr _)
                                        (let
                                          [_ (txn.abort-verified! v1)]
                                          (test.assert-true false "verify2 ok"))]
                                      [(VerifyStageOk v2)
                                        (test.assert-i64-eq
                                          (txn.verified-binding-at (& v1) 0).length
                                          18
                                          "v1 length")
                                        (test.assert-i64-eq
                                          (txn.verified-binding-at (& v2) 0).length
                                          28
                                          "v2 length")
                                        (test.assert-true
                                          (txn.cleanup-ok?
                                            (& (txn.abort-verified! v1)))
                                          "clean v1")
                                        (test.assert-true
                                          (txn.cleanup-ok?
                                            (& (txn.abort-verified! v2)))
                                          "clean v2")])])])]))])])])]))
    (cleanup-test-tree (& root))))

;; 5. Ancestor/parent rename AND stage-name substitution at every boundary.
(test
  ancestor-rename-and-stage-substitution
  (let
    [root (make-test-root "typelisp-txn-subst")]
    [plan (make-single-plan "app" "app.bin" rooted.RegularFile (txn.Visible) 0)]
    [cfg (txn.default-stage-config)]
    ;; Part A: parent directory renamed after begin-stage; decoy created at old path.
    ;; On Windows, NTFS refuses renaming a parent directory while a live child stage
    ;; handle is open (ERROR_ACCESS_DENIED / EACCES), so verify that rename is
    ;; refused while active and succeeds once abort-verified! closes all handles.
    (let
      [parent-orig (join-path (& root) "parent-orig")]
      [parent-moved (join-path (& root) "parent-moved")]
      [decoy-sentinel (join-path (& parent-orig) "decoy.txt")]
      (make-dir-checked (& parent-orig))
      (match (txn.begin-stage
        (& parent-orig)
        (& cfg)
        (& plan)
        rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "ancestor begin ok")]
        [(BeginStageOk begun)
          (cfg
            (not windows)
            (begin
              (test.assert-i64-eq
                (fs.rename-status (& parent-orig) (& parent-moved))
                0
                "rename parent")
              (make-dir-checked (& parent-orig))
              (write-raw-file (& decoy-sentinel) "decoy-untouched"))
            (begin
              (test.assert-true
                (!= (fs.rename-status (& parent-orig) (& parent-moved)) 0)
                "windows blocks renaming parent with live stage")
              (test.assert-true
                (not (entry-exists? (& parent-moved)))
                "windows parent not moved while stage live")
              (write-raw-file (& decoy-sentinel) "decoy-untouched")))
          (match (txn.begin-populating begun rooted.never-cancelled)
            [(PopulatingErr _) (test.assert-true false "ancestor pop ok")]
            [(PopulatingOk pop0)
              (let
                [pop : txn.PopulatingStage pop0]
                [payload : String "survived-parent-rename"]
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.open-component-writer!
                        (&mut pop)
                        "app"
                        rooted.never-cancelled)))
                  "ancestor open")
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.write-component-chunk!
                        (&mut pop)
                        (byte_buf.str-as-bytes (& payload))
                        rooted.never-cancelled)))
                  "ancestor write")
                (match (txn.seal-stage pop rooted.never-cancelled)
                  [(SealStageErr _) (test.assert-true false "ancestor seal ok")]
                  [(SealStageOk sealed)
                    (match (txn.verify-stage
                      sealed
                      txn.accept-all-verifier
                      rooted.never-cancelled)
                      [(VerifyStageErr _)
                        (test.assert-true false "ancestor verify ok")]
                      [(VerifyStageOk verified)
                        (test.assert-i64-eq
                          (txn.verified-binding-at (& verified) 0).length
                          22
                          "ancestor length")
                        (test.assert-true
                          (txn.cleanup-ok? (& (txn.abort-verified! verified)))
                          "ancestor cleanup ok")])]))])
          (cfg
            (not windows)
            (begin
              (test.assert-i64-eq
                (dir-entry-count (& parent-moved))
                0
                "moved parent empty after cleanup")
              (test.assert-true
                (string.eq
                  (& (read-raw-string (& decoy-sentinel)))
                  "decoy-untouched")
                "decoy at old parent path untouched"))
            (begin
              (test.assert-i64-eq
                (dir-entry-count (& parent-orig))
                1
                "windows parent holds only decoy after cleanup")
              (test.assert-true
                (string.eq
                  (& (read-raw-string (& decoy-sentinel)))
                  "decoy-untouched")
                "windows decoy untouched")
              (test.assert-i64-eq
                (fs.rename-status (& parent-orig) (& parent-moved))
                0
                "windows parent rename succeeds after cleanup")))]))
    ;; Part B: stage-name substituted with foreign directory before seal-stage
    ;; AND before abort-verified! -> foreign directory + sentinel preserved!
    (let
      [out (join-path (& root) "subst-out")]
      (make-dir-checked (& out))
      (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "subst begin ok")]
        [(BeginStageOk begun)
          (match (txn.begin-populating begun rooted.never-cancelled)
            [(PopulatingErr _) (test.assert-true false "subst pop ok")]
            [(PopulatingOk pop0)
              (let
                [pop : txn.PopulatingStage pop0]
                [sname : String
                  (string.copy (txn.populating-stage-name (& pop)))]
                [stage-path (join-path (& out) (& sname))]
                [relocated (join-path (& root) "relocated-stage-1")]
                [foreign-sentinel (join-path (& stage-path) "foreign.txt")]
                [payload : String "private-bytes"]
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.open-component-writer!
                        (&mut pop)
                        "app"
                        rooted.never-cancelled)))
                  "subst open")
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.write-component-chunk!
                        (&mut pop)
                        (byte_buf.str-as-bytes (& payload))
                        rooted.never-cancelled)))
                  "subst write")
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.finish-component-write!
                        (&mut pop)
                        rooted.never-cancelled)))
                  "subst finish")
                ;; Swap the stage directory out and place a foreign directory at its name.
                (test.assert-i64-eq
                  (fs.rename-status (& stage-path) (& relocated))
                  0
                  "move stage aside")
                (make-dir-checked (& stage-path))
                (write-raw-file (& foreign-sentinel) "foreign-do-not-delete")
                (match (txn.seal-stage pop rooted.never-cancelled)
                  [(SealStageOk s)
                    (let
                      [_ (txn.abort-sealed! s)]
                      (test.assert-true
                        false
                        "substituted stage must fail seal"))]
                  [(SealStageErr rep)
                    (test.assert-true
                      (match rep.primary
                        [(RootedError (UnsafeResolution)) true]
                        [_ false])
                      "seal detects UnsafeResolution")
                    (test.assert-true
                      (match rep.cleanup.stage-identity
                        [(UnsafeResolution) true]
                        [_ false])
                      "cleanup records UnsafeResolution")
                    (test.assert-true
                      (match rep.cleanup.remove-stage
                        [(Closed) true]
                        [_ false])
                      "cleanup skipped rmdir on foreign stage")
                    (test.assert-true
                      (not (txn.cleanup-ok? (& rep.cleanup)))
                      "cleanup failure not hidden")])
                ;; Foreign directory & sentinel must survive; our private file inside
                ;; relocated stage was unlinked via our retained handle.
                (test.assert-true
                  (string.eq
                    (& (read-raw-string (& foreign-sentinel)))
                    "foreign-do-not-delete")
                  "foreign sentinel preserved")
                (test.assert-true
                  (not (entry-exists? (& (join-path (& relocated) "app.bin"))))
                  "our private file unlinked inside relocated handle"))])])
      ;; Part C: stage-name substitution before abort-verified!.
      (let
        [out2 (join-path (& root) "subst-out-2")]
        (make-dir-checked (& out2))
        (match (txn.begin-stage
          (& out2)
          (& cfg)
          (& plan)
          rooted.never-cancelled)
          [(BeginStageErr _) (test.assert-true false "subst2 begin ok")]
          [(BeginStageOk begun)
            (match (txn.begin-populating begun rooted.never-cancelled)
              [(PopulatingErr _) (test.assert-true false "subst2 pop ok")]
              [(PopulatingOk pop0)
                (let
                  [pop : txn.PopulatingStage pop0]
                  [payload : String "verified-bytes"]
                  (test.assert-true
                    (txn.report-ok?
                      (&
                        (txn.open-component-writer!
                          (&mut pop)
                          "app"
                          rooted.never-cancelled)))
                    "subst2 open")
                  (test.assert-true
                    (txn.report-ok?
                      (&
                        (txn.write-component-chunk!
                          (&mut pop)
                          (byte_buf.str-as-bytes (& payload))
                          rooted.never-cancelled)))
                    "subst2 write")
                  (match (txn.seal-stage pop rooted.never-cancelled)
                    [(SealStageErr _) (test.assert-true false "subst2 seal ok")]
                    [(SealStageOk sealed)
                      (match (txn.verify-stage
                        sealed
                        txn.accept-all-verifier
                        rooted.never-cancelled)
                        [(VerifyStageErr _)
                          (test.assert-true false "subst2 verify ok")]
                        [(VerifyStageOk verified)
                          ;; On Windows a live reader holds the file inside stage open,
                          ;; which blocks renaming stage on Windows; rename test runs
                          ;; cleanly on Linux, while on Windows we verify clean abort.
                          (cfg
                            (not windows)
                            (let
                              [sname : String
                                (string.copy
                                  (txn.verified-stage-name (& verified)))]
                              [stage-path (join-path (& out2) (& sname))]
                              [relocated
                                (join-path (& root) "relocated-stage-2")]
                              [foreign-sentinel
                                (join-path (& stage-path) "foreign2.txt")]
                              (test.assert-i64-eq
                                (fs.rename-status (& stage-path) (& relocated))
                                0
                                "move verified stage aside")
                              (make-dir-checked (& stage-path))
                              (write-raw-file
                                (& foreign-sentinel)
                                "foreign2-keep")
                              (let
                                [clean (txn.abort-verified! verified)]
                                (test.assert-true
                                  (match clean.stage-identity
                                    [(UnsafeResolution) true]
                                    [_ false])
                                  "abort-verified detects UnsafeResolution")
                                (test.assert-true
                                  (string.eq
                                    (& (read-raw-string (& foreign-sentinel)))
                                    "foreign2-keep")
                                  "foreign2 preserved")
                                (test.assert-true
                                  (not
                                    (entry-exists?
                                      (& (join-path (& relocated) "app.bin"))))
                                  "own file unlinked")))
                            (test.assert-true
                              (txn.cleanup-ok?
                                (& (txn.abort-verified! verified)))
                              "windows verified abort clean"))])]))])])))
    (cleanup-test-tree (& root))))

(define test-poll-count : i64
  0)
(define test-trigger-poll : i64
  0)
(define test-mutate-path : String
  "")
(define test-mutate-size : i64
  0)
(define test-mutate-seed : i64
  0)
(define test-short-sent : bool
  false)
(define test-mutate-replace : bool
  false)
(define test-mutate-backup : String
  "")

(define (mutating-scratch-cancel) : bool
  (+= test-poll-count 1)
  (when
    (= test-poll-count test-trigger-poll)
    (let
      [replacement (make-pattern-bytes test-mutate-size test-mutate-seed)]
      (when
        test-mutate-replace
        (let
          [_ (fs.rename-status (& test-mutate-path) (& test-mutate-backup))]
          unit))
      (write-raw-bytes (& test-mutate-path) (byte_buf.as-bytes (& replacement)))))
  false)

(define (cancel-on-nth-poll) : bool
  (+= test-poll-count 1)
  (and (> test-trigger-poll 0) (>= test-poll-count test-trigger-poll)))

(define (short-stream-reader [buf : (&mut bytes)] [_cap : i64]) : txn.StreamReadStep
  (if test-short-sent
    (txn.StreamEof)
    (begin
      (set! test-short-sent true)
      (byte_buf.bytes-set! buf 0 (cast 65 : u8))
      (byte_buf.bytes-set! buf 1 (cast 66 : u8))
      (txn.StreamBytes 2))))

(define (import-mutating-scratch!
  [pop : (&mut txn.PopulatingStage)]
  [sdir : (& rooted.Directory)]
  [scratch-name : (& str)]
  [target-path : (& str)]
  [new-size : i64]
  [seed : i64]
  [trigger-poll : i64]) : txn.StageReport
  (set! test-poll-count 0)
  (set! test-trigger-poll trigger-poll)
  (set! test-mutate-path (string.copy target-path))
  (set! test-mutate-size new-size)
  (set! test-mutate-seed seed)
  (set! test-mutate-replace false)
  (set! test-mutate-backup "")
  (txn.import-component-from-scratch!
    pop
    "blob"
    sdir
    scratch-name
    mutating-scratch-cancel))

(define (import-short-stream! [pop : (&mut txn.PopulatingStage)]) : txn.StageReport
  (set! test-short-sent false)
  (txn.import-component-from-stream!
    pop
    "blob"
    10
    short-stream-reader
    rooted.never-cancelled))

;; 6. Scratch mutation during import + short/zero-progress/overflow stream I/O.
(test
  scratch-mutation-and-stream-boundary-failures
  (let
    [root (make-test-root "typelisp-txn-scratch")]
    [out (join-path (& root) "out")]
    [scratch (join-path (& root) "scratch")]
    [plan (make-single-plan "blob" "b.bin" rooted.RegularFile (txn.Visible) 0)]
    [cfg (txn.default-stage-config)]
    (make-dir-checked (& out))
    (make-dir-checked (& scratch))
    ;; Part A: scratch file truncated mid-import (131072 -> 65536 bytes).
    (let
      [trunc-path (join-path (& scratch) "trunc.bin")]
      [full (make-pattern-bytes 131072 5)]
      (write-raw-bytes (& trunc-path) (byte_buf.as-bytes (& full)))
      (with
        ([sdir
            (rooted.open-root (& scratch) rooted.never-cancelled)
            rooted.drop-directory])
        (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
          [(BeginStageErr _) (test.assert-true false "trunc begin ok")]
          [(BeginStageOk begun)
            (match (txn.begin-populating begun rooted.never-cancelled)
              [(PopulatingErr _) (test.assert-true false "trunc pop ok")]
              [(PopulatingOk pop0)
                (let
                  [pop : txn.PopulatingStage pop0]
                  [rep
                    (import-mutating-scratch!
                      (&mut pop)
                      (& sdir)
                      "trunc.bin"
                      (& trunc-path)
                      65536
                      5
                      7)]
                  (test.assert-true
                    (>= test-poll-count 7)
                    "truncation callback fired mid-import")
                  (test.assert-true
                    (match rep.primary
                      [(or (ShortInput) (InputChanged)) true]
                      [_ false])
                    "mid-import truncation detected")
                  (test.assert-true
                    (txn.cleanup-ok? (& (txn.abort-populating! pop)))
                    "trunc cleanup ok"))])])
        (let
          [_ (rooted.close-directory! (&mut sdir))]
          unit)))
    ;; Part B: scratch file extended mid-import (131072 -> 140000 bytes).
    (let
      [grow-path (join-path (& scratch) "grow.bin")]
      [initial (make-pattern-bytes 131072 9)]
      (write-raw-bytes (& grow-path) (byte_buf.as-bytes (& initial)))
      (with
        ([sdir
            (rooted.open-root (& scratch) rooted.never-cancelled)
            rooted.drop-directory])
        (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
          [(BeginStageErr _) (test.assert-true false "grow begin ok")]
          [(BeginStageOk begun)
            (match (txn.begin-populating begun rooted.never-cancelled)
              [(PopulatingErr _) (test.assert-true false "grow pop ok")]
              [(PopulatingOk pop0)
                (let
                  [pop : txn.PopulatingStage pop0]
                  [rep
                    (import-mutating-scratch!
                      (&mut pop)
                      (& sdir)
                      "grow.bin"
                      (& grow-path)
                      140000
                      9
                      7)]
                  (test.assert-true
                    (>= test-poll-count 7)
                    "growth callback fired mid-import")
                  (test.assert-true
                    (match rep.primary
                      [(InputChanged) true]
                      [_ false])
                    "mid-import growth detected as InputChanged")
                  (test.assert-true
                    (txn.cleanup-ok? (& (txn.abort-populating! pop)))
                    "grow cleanup ok"))])])
        (let
          [_ (rooted.close-directory! (&mut sdir))]
          unit)))
    ;; Part C: invalid scratch component name rejected before mutation.
    (with
      ([sdir
          (rooted.open-root (& scratch) rooted.never-cancelled)
          rooted.drop-directory])
      (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "badscratch begin ok")]
        [(BeginStageOk begun)
          (match (txn.begin-populating begun rooted.never-cancelled)
            [(PopulatingErr _) (test.assert-true false "badscratch pop ok")]
            [(PopulatingOk pop0)
              (let
                [pop : txn.PopulatingStage pop0]
                [rep
                  (txn.import-component-from-scratch!
                    (&mut pop)
                    "blob"
                    (& sdir)
                    "../escape"
                    rooted.never-cancelled)]
                (test.assert-true
                  (match rep.primary
                    [(InvalidScratchName) true]
                    [_ false])
                  "invalid scratch name rejected")
                (test.assert-true
                  (txn.cleanup-ok? (& (txn.abort-populating! pop)))
                  "badscratch cleanup ok"))])])
      (let
        [_ (rooted.close-directory! (&mut sdir))]
        unit))
    ;; Part D: bounded stream callback detects ZeroProgress, ShortInput, InputChanged, Cancelled.
    (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
      [(BeginStageErr _) (test.assert-true false "zp begin ok")]
      [(BeginStageOk begun)
        (match (txn.begin-populating begun rooted.never-cancelled)
          [(PopulatingErr _) (test.assert-true false "zp pop ok")]
          [(PopulatingOk pop0)
            (let
              [pop : txn.PopulatingStage pop0]
              [rep
                (txn.import-component-from-stream!
                  (&mut pop)
                  "blob"
                  16
                  (lambda ([_buf : (&mut bytes)] [_cap : i64]) : txn.StreamReadStep
                    (txn.StreamZeroProgress))
                  rooted.never-cancelled)]
              (test.assert-true
                (match rep.primary
                  [(ZeroProgress) true]
                  [_ false])
                "zero progress detected")
              (test.assert-true
                (txn.cleanup-ok? (& (txn.abort-populating! pop)))
                "zp cleanup ok"))])])
    (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
      [(BeginStageErr _) (test.assert-true false "short begin ok")]
      [(BeginStageOk begun)
        (match (txn.begin-populating begun rooted.never-cancelled)
          [(PopulatingErr _) (test.assert-true false "short pop ok")]
          [(PopulatingOk pop0)
            (let
              [pop : txn.PopulatingStage pop0]
              [rep (import-short-stream! (&mut pop))]
              (test.assert-true
                (match rep.primary
                  [(ShortInput) true]
                  [_ false])
                "short stream detected")
              (test.assert-true
                (txn.cleanup-ok? (& (txn.abort-populating! pop)))
                "short cleanup ok"))])])
    (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
      [(BeginStageErr _) (test.assert-true false "overrun begin ok")]
      [(BeginStageOk begun)
        (match (txn.begin-populating begun rooted.never-cancelled)
          [(PopulatingErr _) (test.assert-true false "overrun pop ok")]
          [(PopulatingOk pop0)
            (let
              [pop : txn.PopulatingStage pop0]
              [rep
                (txn.import-component-from-stream!
                  (&mut pop)
                  "blob"
                  4
                  (lambda ([buf : (&mut bytes)] [_cap : i64]) : txn.StreamReadStep
                    (for [i (iterator.range 0 6)]
                      (byte_buf.bytes-set! buf i (cast 65 : u8)))
                    (txn.StreamBytes 6))
                  rooted.never-cancelled)]
              (test.assert-true
                (match rep.primary
                  [(InputChanged) true]
                  [_ false])
                "overrun stream detected as InputChanged")
              (test.assert-true
                (txn.cleanup-ok? (& (txn.abort-populating! pop)))
                "overrun cleanup ok"))])])
    (test.assert-i64-eq (dir-entry-count (& out)) 0 "out clean")
    (cleanup-test-tree (& root))))

;; 7. Verification tampering (hash, length, mode, links, symlink, verifier reject),
;;    fault-injection boundaries (mode/flush/close/flush+close/reopen/rewind/cleanup),
;;    and cancellation at every phase.
(test
  verification-tampering-fault-boundaries-and-cancellation
  (let
    [root (make-test-root "typelisp-txn-faults")]
    [out (join-path (& root) "out")]
    [plan
      (make-single-plan "app" "app.bin" rooted.RegularFile (txn.FileData) 0)]
    [cfg (txn.default-stage-config)]
    (make-dir-checked (& out))
    ;; Tamper 1: flip 1 byte (same size) -> DigestMismatch.
    (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
      [(BeginStageErr _) (test.assert-true false "tamper1 begin")]
      [(BeginStageOk begun)
        (match (txn.begin-populating begun rooted.never-cancelled)
          [(PopulatingErr _) (test.assert-true false "tamper1 pop")]
          [(PopulatingOk pop0)
            (let
              [pop : txn.PopulatingStage pop0]
              [data : String "abcdef"]
              (test.assert-true
                (txn.report-ok?
                  (&
                    (txn.open-component-writer!
                      (&mut pop)
                      "app"
                      rooted.never-cancelled)))
                "t1 open")
              (test.assert-true
                (txn.report-ok?
                  (&
                    (txn.write-component-chunk!
                      (&mut pop)
                      (byte_buf.str-as-bytes (& data))
                      rooted.never-cancelled)))
                "t1 write")
              (match (txn.seal-stage pop rooted.never-cancelled)
                [(SealStageErr _) (test.assert-true false "t1 seal")]
                [(SealStageOk sealed)
                  (let
                    [fpath
                      (join-path
                        (&
                          (join-path (& out) (txn.sealed-stage-name (& sealed))))
                        "app.bin")]
                    (write-raw-file (& fpath) "abcdeX"))
                  (match (txn.verify-stage
                    sealed
                    txn.accept-all-verifier
                    rooted.never-cancelled)
                    [(VerifyStageOk v)
                      (let
                        [_ (txn.abort-verified! v)]
                        (test.assert-true false "flipped byte must fail"))]
                    [(VerifyStageErr rep)
                      (test.assert-true
                        (match rep.verification
                          [(DigestMismatch) true]
                          [_ false])
                        "DigestMismatch detected")
                      (test.assert-true
                        (txn.cleanup-ok? (& rep.cleanup))
                        "t1 cleanup ok")])]))])])
    ;; Tamper 2: length changed -> LengthMismatch.
    (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
      [(BeginStageErr _) (test.assert-true false "tamper2 begin")]
      [(BeginStageOk begun)
        (match (txn.begin-populating begun rooted.never-cancelled)
          [(PopulatingErr _) (test.assert-true false "tamper2 pop")]
          [(PopulatingOk pop0)
            (let
              [pop : txn.PopulatingStage pop0]
              [data : String "abcdef"]
              (test.assert-true
                (txn.report-ok?
                  (&
                    (txn.open-component-writer!
                      (&mut pop)
                      "app"
                      rooted.never-cancelled)))
                "t2 open")
              (test.assert-true
                (txn.report-ok?
                  (&
                    (txn.write-component-chunk!
                      (&mut pop)
                      (byte_buf.str-as-bytes (& data))
                      rooted.never-cancelled)))
                "t2 write")
              (match (txn.seal-stage pop rooted.never-cancelled)
                [(SealStageErr _) (test.assert-true false "t2 seal")]
                [(SealStageOk sealed)
                  (let
                    [fpath
                      (join-path
                        (&
                          (join-path (& out) (txn.sealed-stage-name (& sealed))))
                        "app.bin")]
                    (write-raw-file (& fpath) "abc"))
                  (match (txn.verify-stage
                    sealed
                    txn.accept-all-verifier
                    rooted.never-cancelled)
                    [(VerifyStageOk v)
                      (let
                        [_ (txn.abort-verified! v)]
                        (test.assert-true false "truncated file must fail"))]
                    [(VerifyStageErr rep)
                      (test.assert-true
                        (match rep.verification
                          [(LengthMismatch) true]
                          [_ false])
                        "LengthMismatch detected")
                      (test.assert-true
                        (txn.cleanup-ok? (& rep.cleanup))
                        "t2 cleanup ok")])]))])])
    ;; Tamper 3 (Linux): mode changed (0644 -> 0755) -> ModeMismatch;
    ;; hardlink (links=2) -> LinkCountMismatch; symlink -> UnsafeResolution.
    (cfg
      (not windows)
      (begin
        (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
          [(BeginStageErr _) (test.assert-true false "t3 begin")]
          [(BeginStageOk begun)
            (match (txn.begin-populating begun rooted.never-cancelled)
              [(PopulatingErr _) (test.assert-true false "t3 pop")]
              [(PopulatingOk pop0)
                (let
                  [pop : txn.PopulatingStage pop0]
                  [data : String "mode-check"]
                  (test.assert-true
                    (txn.report-ok?
                      (&
                        (txn.open-component-writer!
                          (&mut pop)
                          "app"
                          rooted.never-cancelled)))
                    "t3 open")
                  (test.assert-true
                    (txn.report-ok?
                      (&
                        (txn.write-component-chunk!
                          (&mut pop)
                          (byte_buf.str-as-bytes (& data))
                          rooted.never-cancelled)))
                    "t3 write")
                  (match (txn.seal-stage pop rooted.never-cancelled)
                    [(SealStageErr _) (test.assert-true false "t3 seal")]
                    [(SealStageOk sealed)
                      (let
                        [fpath
                          (join-path
                            (&
                              (join-path
                                (& out)
                                (txn.sealed-stage-name (& sealed))))
                            "app.bin")]
                        (test.assert-i64-eq
                          (linux-chmod-status (& fpath) 493)
                          0
                          "chmod 0755"))
                      (match (txn.verify-stage
                        sealed
                        txn.accept-all-verifier
                        rooted.never-cancelled)
                        [(VerifyStageOk v)
                          (let
                            [_ (txn.abort-verified! v)]
                            (test.assert-true false "wrong mode must fail"))]
                        [(VerifyStageErr rep)
                          (test.assert-true
                            (match rep.verification
                              [(ModeMismatch) true]
                              [_ false])
                            "ModeMismatch detected")
                          (test.assert-true
                            (txn.cleanup-ok? (& rep.cleanup))
                            "t3 cleanup ok")])]))])])
        ;; Hardlink tampering (links == 2) -> LinkCountMismatch.
        (let
          [alias-path (join-path (& root) "hardlink-alias.bin")]
          (match (txn.begin-stage
            (& out)
            (& cfg)
            (& plan)
            rooted.never-cancelled)
            [(BeginStageErr _) (test.assert-true false "t4 begin")]
            [(BeginStageOk begun)
              (match (txn.begin-populating begun rooted.never-cancelled)
                [(PopulatingErr _) (test.assert-true false "t4 pop")]
                [(PopulatingOk pop0)
                  (let
                    [pop : txn.PopulatingStage pop0]
                    [data : String "link-check"]
                    (test.assert-true
                      (txn.report-ok?
                        (&
                          (txn.open-component-writer!
                            (&mut pop)
                            "app"
                            rooted.never-cancelled)))
                      "t4 open")
                    (test.assert-true
                      (txn.report-ok?
                        (&
                          (txn.write-component-chunk!
                            (&mut pop)
                            (byte_buf.str-as-bytes (& data))
                            rooted.never-cancelled)))
                      "t4 write")
                    (match (txn.seal-stage pop rooted.never-cancelled)
                      [(SealStageErr _) (test.assert-true false "t4 seal")]
                      [(SealStageOk sealed)
                        (let
                          [fpath
                            (join-path
                              (&
                                (join-path
                                  (& out)
                                  (txn.sealed-stage-name (& sealed))))
                              "app.bin")]
                          (test.assert-i64-eq
                            (linux-link-status (& fpath) (& alias-path))
                            0
                            "create hardlink"))
                        (match (txn.verify-stage
                          sealed
                          txn.accept-all-verifier
                          rooted.never-cancelled)
                          [(VerifyStageOk v)
                            (let
                              [_ (txn.abort-verified! v)]
                              (test.assert-true false "hardlink must fail"))]
                          [(VerifyStageErr rep)
                            (test.assert-true
                              (match rep.verification
                                [(LinkCountMismatch) true]
                                [_ false])
                              "LinkCountMismatch detected")
                            (test.assert-true
                              (txn.cleanup-ok? (& rep.cleanup))
                              "t4 cleanup ok")])]))])]))
        ;; Symlink replacement -> UnsafeResolution.
        (let
          [target-path (join-path (& root) "outside-target.bin")]
          (write-raw-file (& target-path) "sym-check")
          (match (txn.begin-stage
            (& out)
            (& cfg)
            (& plan)
            rooted.never-cancelled)
            [(BeginStageErr _) (test.assert-true false "t5 begin")]
            [(BeginStageOk begun)
              (match (txn.begin-populating begun rooted.never-cancelled)
                [(PopulatingErr _) (test.assert-true false "t5 pop")]
                [(PopulatingOk pop0)
                  (let
                    [pop : txn.PopulatingStage pop0]
                    [data : String "sym-check"]
                    (test.assert-true
                      (txn.report-ok?
                        (&
                          (txn.open-component-writer!
                            (&mut pop)
                            "app"
                            rooted.never-cancelled)))
                      "t5 open")
                    (test.assert-true
                      (txn.report-ok?
                        (&
                          (txn.write-component-chunk!
                            (&mut pop)
                            (byte_buf.str-as-bytes (& data))
                            rooted.never-cancelled)))
                      "t5 write")
                    (match (txn.seal-stage pop rooted.never-cancelled)
                      [(SealStageErr _) (test.assert-true false "t5 seal")]
                      [(SealStageOk sealed)
                        (let
                          [fpath
                            (join-path
                              (&
                                (join-path
                                  (& out)
                                  (txn.sealed-stage-name (& sealed))))
                              "app.bin")]
                          (let
                            [_ (fs.try-remove-file-if-exists (& fpath))]
                            unit)
                          (test.assert-i64-eq
                            (linux-symlink-status (& target-path) (& fpath))
                            0
                            "replace with symlink"))
                        (match (txn.verify-stage
                          sealed
                          txn.accept-all-verifier
                          rooted.never-cancelled)
                          [(VerifyStageOk v)
                            (let
                              [_ (txn.abort-verified! v)]
                              (test.assert-true false "symlink must fail"))]
                          [(VerifyStageErr rep)
                            (test.assert-true
                              (match rep.verification
                                [(RootedError (UnsafeResolution)) true]
                                [_ false])
                              "symlink rejected as UnsafeResolution")
                            (test.assert-true
                              (txn.cleanup-ok? (& rep.cleanup))
                              "t5 cleanup removes symlink itself")])]))])])
          (test.assert-true
            (string.eq (& (read-raw-string (& target-path))) "sym-check")
            "outside symlink target preserved")))
      unit)
    ;; Caller structural verifier rejection -> VerifierRejected 404.
    (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
      [(BeginStageErr _) (test.assert-true false "vrej begin")]
      [(BeginStageOk begun)
        (match (txn.begin-populating begun rooted.never-cancelled)
          [(PopulatingErr _) (test.assert-true false "vrej pop")]
          [(PopulatingOk pop0)
            (let
              [pop : txn.PopulatingStage pop0]
              [data : String "bad-format"]
              (test.assert-true
                (txn.report-ok?
                  (&
                    (txn.open-component-writer!
                      (&mut pop)
                      "app"
                      rooted.never-cancelled)))
                "vrej open")
              (test.assert-true
                (txn.report-ok?
                  (&
                    (txn.write-component-chunk!
                      (&mut pop)
                      (byte_buf.str-as-bytes (& data))
                      rooted.never-cancelled)))
                "vrej write")
              (match (txn.seal-stage pop rooted.never-cancelled)
                [(SealStageErr _) (test.assert-true false "vrej seal")]
                [(SealStageOk sealed)
                  (match (txn.verify-stage
                    sealed
                    reject-verifier
                    rooted.never-cancelled)
                    [(VerifyStageOk v)
                      (let
                        [_ (txn.abort-verified! v)]
                        (test.assert-true false "verifier reject must fail"))]
                    [(VerifyStageErr rep)
                      (test.assert-true
                        (match rep.verification
                          [(VerifierRejected 404) true]
                          [_ false])
                        "VerifierRejected 404 recorded")
                      (test.assert-i64-eq rep.verifier-code 404 "code 404")
                      (test.assert-true
                        (txn.cleanup-ok? (& rep.cleanup))
                        "vrej cleanup ok")])]))])])
    ;; Fault boundaries: WriteFailure, ModeFailure, FlushFailure, CloseFailure,
    ;; FlushAndCloseFailure, ReopenFailure, RewindFailure, CleanupUnlinkFailure,
    ;; CleanupRmdirFailure, CleanupCloseFailure.
    (let
      [wf-cfg
        (txn.StageConfig
          ".tl-wf"
          4
          0
          (txn.RandomStageNames)
          (txn.FaultWriteFailure))]
      (match (txn.begin-stage
        (& out)
        (& wf-cfg)
        (& plan)
        rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "wf begin")]
        [(BeginStageOk begun)
          (match (txn.begin-populating begun rooted.never-cancelled)
            [(PopulatingErr _) (test.assert-true false "wf pop")]
            [(PopulatingOk pop0)
              (let
                [pop : txn.PopulatingStage pop0]
                [data : String "write-fail"]
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.open-component-writer!
                        (&mut pop)
                        "app"
                        rooted.never-cancelled)))
                  "wf open")
                (let
                  [wrep
                    (txn.write-component-chunk!
                      (&mut pop)
                      (byte_buf.str-as-bytes (& data))
                      rooted.never-cancelled)]
                  (test.assert-true
                    (match wrep.primary
                      [(RootedError (WriteFailure)) true]
                      [_ false])
                    "WriteFailure preserved"))
                (test.assert-true
                  (txn.cleanup-ok? (& (txn.abort-populating! pop)))
                  "wf cleanup ok"))])]))
    (let
      [fl-cfg
        (txn.StageConfig
          ".tl-fl"
          4
          0
          (txn.RandomStageNames)
          (txn.FaultFlushFailure))]
      (match (txn.begin-stage
        (& out)
        (& fl-cfg)
        (& plan)
        rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "fl begin")]
        [(BeginStageOk begun)
          (match (txn.begin-populating begun rooted.never-cancelled)
            [(PopulatingErr _) (test.assert-true false "fl pop")]
            [(PopulatingOk pop0)
              (let
                [pop : txn.PopulatingStage pop0]
                [data : String "flush-only"]
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.open-component-writer!
                        (&mut pop)
                        "app"
                        rooted.never-cancelled)))
                  "fl open")
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.write-component-chunk!
                        (&mut pop)
                        (byte_buf.str-as-bytes (& data))
                        rooted.never-cancelled)))
                  "fl write")
                (match (txn.seal-stage pop rooted.never-cancelled)
                  [(SealStageOk s)
                    (let
                      [_ (txn.abort-sealed! s)]
                      (test.assert-true false "flush fault must fail"))]
                  [(SealStageErr rep)
                    (test.assert-true
                      (match rep.primary
                        [(RootedError (FlushFailure)) true]
                        [_ false])
                      "primary FlushFailure preserved")
                    (test.assert-true
                      (match rep.flush
                        [(FlushFailure) true]
                        [_ false])
                      "flush slot FlushFailure preserved")
                    (test.assert-true
                      (rooted.ok? rep.close)
                      "flush fault close ok")
                    (test.assert-true
                      (txn.cleanup-ok? (& rep.cleanup))
                      "fl cleanup ok")]))])]))
    (let
      [clonly-cfg
        (txn.StageConfig
          ".tl-clonly"
          4
          0
          (txn.RandomStageNames)
          (txn.FaultCloseFailure))]
      (match (txn.begin-stage
        (& out)
        (& clonly-cfg)
        (& plan)
        rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "clonly begin")]
        [(BeginStageOk begun)
          (match (txn.begin-populating begun rooted.never-cancelled)
            [(PopulatingErr _) (test.assert-true false "clonly pop")]
            [(PopulatingOk pop0)
              (let
                [pop : txn.PopulatingStage pop0]
                [data : String "close-only"]
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.open-component-writer!
                        (&mut pop)
                        "app"
                        rooted.never-cancelled)))
                  "clonly open")
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.write-component-chunk!
                        (&mut pop)
                        (byte_buf.str-as-bytes (& data))
                        rooted.never-cancelled)))
                  "clonly write")
                (match (txn.seal-stage pop rooted.never-cancelled)
                  [(SealStageOk s)
                    (let
                      [_ (txn.abort-sealed! s)]
                      (test.assert-true false "close fault must fail"))]
                  [(SealStageErr rep)
                    (test.assert-true
                      (match rep.primary
                        [(RootedError (CloseFailure)) true]
                        [_ false])
                      "primary CloseFailure preserved")
                    (test.assert-true
                      (rooted.ok? rep.flush)
                      "close fault flush ok")
                    (test.assert-true
                      (match rep.close
                        [(CloseFailure) true]
                        [_ false])
                      "close slot CloseFailure preserved")
                    (test.assert-true
                      (txn.cleanup-ok? (& rep.cleanup))
                      "clonly cleanup ok")]))])]))
    (let
      [fc-cfg
        (txn.StageConfig
          ".tl-fc"
          4
          0
          (txn.RandomStageNames)
          (txn.FaultFlushAndCloseFailure))]
      (match (txn.begin-stage
        (& out)
        (& fc-cfg)
        (& plan)
        rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "fc begin")]
        [(BeginStageOk begun)
          (match (txn.begin-populating begun rooted.never-cancelled)
            [(PopulatingErr _) (test.assert-true false "fc pop")]
            [(PopulatingOk pop0)
              (let
                [pop : txn.PopulatingStage pop0]
                [data : String "flush-and-close"]
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.open-component-writer!
                        (&mut pop)
                        "app"
                        rooted.never-cancelled)))
                  "fc open")
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.write-component-chunk!
                        (&mut pop)
                        (byte_buf.str-as-bytes (& data))
                        rooted.never-cancelled)))
                  "fc write")
                (match (txn.seal-stage pop rooted.never-cancelled)
                  [(SealStageOk s)
                    (let
                      [_ (txn.abort-sealed! s)]
                      (test.assert-true false "flush+close fault must fail"))]
                  [(SealStageErr rep)
                    (test.assert-true
                      (match rep.primary
                        [(RootedError (FlushFailure)) true]
                        [_ false])
                      "primary FlushFailure preserved")
                    (test.assert-true
                      (match rep.flush
                        [(FlushFailure) true]
                        [_ false])
                      "flush slot FlushFailure preserved")
                    (test.assert-true
                      (match rep.close
                        [(CloseFailure) true]
                        [_ false])
                      "close slot CloseFailure preserved independently")
                    (test.assert-true
                      (txn.cleanup-ok? (& rep.cleanup))
                      "cleanup ran cleanly")]))])]))
    (let
      [mode-cfg
        (txn.StageConfig
          ".tl-mode"
          4
          0
          (txn.RandomStageNames)
          (txn.FaultModeFailure))]
      (match (txn.begin-stage
        (& out)
        (& mode-cfg)
        (& plan)
        rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "mode begin")]
        [(BeginStageOk begun)
          (match (txn.begin-populating begun rooted.never-cancelled)
            [(PopulatingErr _) (test.assert-true false "mode pop")]
            [(PopulatingOk pop0)
              (let
                [pop : txn.PopulatingStage pop0]
                [data : String "mode"]
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.open-component-writer!
                        (&mut pop)
                        "app"
                        rooted.never-cancelled)))
                  "mode open")
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.write-component-chunk!
                        (&mut pop)
                        (byte_buf.str-as-bytes (& data))
                        rooted.never-cancelled)))
                  "mode write")
                (match (txn.seal-stage pop rooted.never-cancelled)
                  [(SealStageOk s)
                    (let
                      [_ (txn.abort-sealed! s)]
                      (test.assert-true false "mode fault must fail"))]
                  [(SealStageErr rep)
                    (test.assert-true
                      (match rep.primary
                        [(RootedError (ModeFailure)) true]
                        [_ false])
                      "ModeFailure preserved")
                    (test.assert-true
                      (match rep.flush
                        [(Closed) true]
                        [_ false])
                      "flush skipped after mode failure")
                    (test.assert-true (rooted.ok? rep.close) "close ok")]))])]))
    ;; Reopen and Rewind faults during verify-stage.
    (let
      [reopen-cfg
        (txn.StageConfig
          ".tl-reopen"
          4
          0
          (txn.RandomStageNames)
          (txn.FaultReopenFailure))]
      [rewind-cfg
        (txn.StageConfig
          ".tl-rewind"
          4
          0
          (txn.RandomStageNames)
          (txn.FaultRewindFailure))]
      (match (txn.begin-stage
        (& out)
        (& reopen-cfg)
        (& plan)
        rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "reopen begin")]
        [(BeginStageOk begun)
          (match (txn.begin-populating begun rooted.never-cancelled)
            [(PopulatingErr _) (test.assert-true false "reopen pop")]
            [(PopulatingOk pop0)
              (let
                [pop : txn.PopulatingStage pop0]
                [data : String "reopen"]
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.open-component-writer!
                        (&mut pop)
                        "app"
                        rooted.never-cancelled)))
                  "reopen open")
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.write-component-chunk!
                        (&mut pop)
                        (byte_buf.str-as-bytes (& data))
                        rooted.never-cancelled)))
                  "reopen write")
                (match (txn.seal-stage pop rooted.never-cancelled)
                  [(SealStageErr _) (test.assert-true false "reopen seal")]
                  [(SealStageOk sealed)
                    (match (txn.verify-stage
                      sealed
                      txn.accept-all-verifier
                      rooted.never-cancelled)
                      [(VerifyStageOk v)
                        (let
                          [_ (txn.abort-verified! v)]
                          (test.assert-true false "reopen fault must fail"))]
                      [(VerifyStageErr rep)
                        (test.assert-true
                          (match rep.verification
                            [(RootedError (IoFailure)) true]
                            [_ false])
                          "reopen fault preserved")
                        (test.assert-true
                          (txn.cleanup-ok? (& rep.cleanup))
                          "reopen cleanup ok")])]))])])
      (match (txn.begin-stage
        (& out)
        (& rewind-cfg)
        (& plan)
        rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "rewind begin")]
        [(BeginStageOk begun)
          (match (txn.begin-populating begun rooted.never-cancelled)
            [(PopulatingErr _) (test.assert-true false "rewind pop")]
            [(PopulatingOk pop0)
              (let
                [pop : txn.PopulatingStage pop0]
                [data : String "rewind"]
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.open-component-writer!
                        (&mut pop)
                        "app"
                        rooted.never-cancelled)))
                  "rewind open")
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.write-component-chunk!
                        (&mut pop)
                        (byte_buf.str-as-bytes (& data))
                        rooted.never-cancelled)))
                  "rewind write")
                (match (txn.seal-stage pop rooted.never-cancelled)
                  [(SealStageErr _) (test.assert-true false "rewind seal")]
                  [(SealStageOk sealed)
                    (match (txn.verify-stage
                      sealed
                      txn.accept-all-verifier
                      rooted.never-cancelled)
                      [(VerifyStageOk v)
                        (let
                          [_ (txn.abort-verified! v)]
                          (test.assert-true false "rewind fault must fail"))]
                      [(VerifyStageErr rep)
                        (test.assert-true
                          (match rep.verification
                            [(RootedError (IoFailure)) true]
                            [_ false])
                          "rewind fault preserved")
                        (test.assert-true
                          (txn.cleanup-ok? (& rep.cleanup))
                          "rewind cleanup ok")])]))])]))
    ;; Cleanup failure is NEVER hidden behind a primary verifier failure,
    ;; and injected unlink/rmdir cleanup faults still clean up the empty stage dir.
    (let
      [ul-cfg
        (txn.StageConfig
          ".tl-ulfail"
          4
          0
          (txn.RandomStageNames)
          (txn.FaultCleanupUnlinkFailure))]
      [rd-cfg
        (txn.StageConfig
          ".tl-rdfail"
          4
          0
          (txn.RandomStageNames)
          (txn.FaultCleanupRmdirFailure))]
      [cl-cfg
        (txn.StageConfig
          ".tl-clfail"
          4
          0
          (txn.RandomStageNames)
          (txn.FaultCleanupCloseFailure))]
      (match (txn.begin-stage
        (& out)
        (& ul-cfg)
        (& plan)
        rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "ulfail begin")]
        [(BeginStageOk begun)
          (match (txn.begin-populating begun rooted.never-cancelled)
            [(PopulatingErr _) (test.assert-true false "ulfail pop")]
            [(PopulatingOk pop0)
              (let
                [pop : txn.PopulatingStage pop0]
                [data : String "cleanup-unlink-fail"]
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.open-component-writer!
                        (&mut pop)
                        "app"
                        rooted.never-cancelled)))
                  "ulfail open")
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.write-component-chunk!
                        (&mut pop)
                        (byte_buf.str-as-bytes (& data))
                        rooted.never-cancelled)))
                  "ulfail write")
                (match (txn.seal-stage pop rooted.never-cancelled)
                  [(SealStageErr _) (test.assert-true false "ulfail seal")]
                  [(SealStageOk sealed)
                    (match (txn.verify-stage
                      sealed
                      reject-verifier
                      rooted.never-cancelled)
                      [(VerifyStageOk v)
                        (let
                          [_ (txn.abort-verified! v)]
                          (test.assert-true false "ulfail must fail"))]
                      [(VerifyStageErr rep)
                        (test.assert-true
                          (match rep.primary
                            [(VerifierRejected 404) true]
                            [_ false])
                          "ulfail primary verifier rejection preserved")
                        (test.assert-true
                          (match rep.cleanup.unlink-components
                            [(IoFailure) true]
                            [_ false])
                          "cleanup unlink failure preserved independently")
                        (test.assert-true
                          (rooted.ok? rep.cleanup.remove-stage)
                          "ulfail stage dir removed cleanly")
                        (test.assert-true
                          (not (txn.cleanup-ok? (& rep.cleanup)))
                          "ulfail cleanup_ok is false")])]))])])
      (test.assert-i64-eq
        (dir-entry-count (& out))
        0
        "ulfail leaves no empty stage dir")
      (match (txn.begin-stage
        (& out)
        (& rd-cfg)
        (& plan)
        rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "rdfail begin")]
        [(BeginStageOk begun)
          (match (txn.begin-populating begun rooted.never-cancelled)
            [(PopulatingErr _) (test.assert-true false "rdfail pop")]
            [(PopulatingOk pop0)
              (let
                [pop : txn.PopulatingStage pop0]
                [data : String "cleanup-rmdir-fail"]
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.open-component-writer!
                        (&mut pop)
                        "app"
                        rooted.never-cancelled)))
                  "rdfail open")
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.write-component-chunk!
                        (&mut pop)
                        (byte_buf.str-as-bytes (& data))
                        rooted.never-cancelled)))
                  "rdfail write")
                (match (txn.seal-stage pop rooted.never-cancelled)
                  [(SealStageErr _) (test.assert-true false "rdfail seal")]
                  [(SealStageOk sealed)
                    (match (txn.verify-stage
                      sealed
                      reject-verifier
                      rooted.never-cancelled)
                      [(VerifyStageOk v)
                        (let
                          [_ (txn.abort-verified! v)]
                          (test.assert-true false "rdfail must fail"))]
                      [(VerifyStageErr rep)
                        (test.assert-true
                          (match rep.primary
                            [(VerifierRejected 404) true]
                            [_ false])
                          "rdfail primary verifier rejection preserved")
                        (test.assert-true
                          (rooted.ok? rep.cleanup.unlink-components)
                          "rdfail component unlink ok")
                        (test.assert-true
                          (match rep.cleanup.remove-stage
                            [(IoFailure) true]
                            [_ false])
                          "cleanup rmdir failure preserved independently")
                        (test.assert-true
                          (not (txn.cleanup-ok? (& rep.cleanup)))
                          "rdfail cleanup_ok is false")])]))])])
      (test.assert-i64-eq
        (dir-entry-count (& out))
        0
        "rdfail leaves no empty stage dir")
      (match (txn.begin-stage
        (& out)
        (& cl-cfg)
        (& plan)
        rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "clfail begin")]
        [(BeginStageOk begun)
          (match (txn.begin-populating begun rooted.never-cancelled)
            [(PopulatingErr _) (test.assert-true false "clfail pop")]
            [(PopulatingOk pop0)
              (let
                [pop : txn.PopulatingStage pop0]
                [data : String "cleanup-fail"]
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.open-component-writer!
                        (&mut pop)
                        "app"
                        rooted.never-cancelled)))
                  "clfail open")
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.write-component-chunk!
                        (&mut pop)
                        (byte_buf.str-as-bytes (& data))
                        rooted.never-cancelled)))
                  "clfail write")
                (match (txn.seal-stage pop rooted.never-cancelled)
                  [(SealStageErr _) (test.assert-true false "clfail seal")]
                  [(SealStageOk sealed)
                    (match (txn.verify-stage
                      sealed
                      reject-verifier
                      rooted.never-cancelled)
                      [(VerifyStageOk v)
                        (let
                          [_ (txn.abort-verified! v)]
                          (test.assert-true false "clfail must fail"))]
                      [(VerifyStageErr rep)
                        (test.assert-true
                          (match rep.primary
                            [(VerifierRejected 404) true]
                            [_ false])
                          "primary verifier rejection preserved")
                        (test.assert-true
                          (match rep.cleanup.stage-close
                            [(CloseFailure) true]
                            [_ false])
                          "cleanup close failure preserved independently")
                        (test.assert-true
                          (not (txn.cleanup-ok? (& rep.cleanup)))
                          "cleanup_ok is false")])]))])]))
    ;; Cancellation at begin-stage, begin-populating, and verify-stage.
    (with
      ([res
          (txn.begin-stage (& out) (& cfg) (& plan) cancel-always)
          txn.drop-begin-stage-result])
      (test.assert-true
        (match res
          [(BeginStageErr rep)
            (match rep.primary
              [(Cancelled) true]
              [_ false])]
          [_ false])
        "begin-stage cancellation"))
    (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
      [(BeginStageErr _) (test.assert-true false "c2 begin")]
      [(BeginStageOk begun)
        (with
          ([res
              (txn.begin-populating begun cancel-always)
              txn.drop-populating-result])
          (test.assert-true
            (match res
              [(PopulatingErr rep)
                (and
                  (txn.cleanup-ok? (& rep.cleanup))
                  (match rep.primary
                    [(Cancelled) true]
                    [_ false]))]
              [_ false])
            "begin-populating cancellation cleans up"))])
    (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
      [(BeginStageErr _) (test.assert-true false "c3 begin")]
      [(BeginStageOk begun)
        (match (txn.begin-populating begun rooted.never-cancelled)
          [(PopulatingErr _) (test.assert-true false "c3 pop")]
          [(PopulatingOk pop0)
            (let
              [pop : txn.PopulatingStage pop0]
              [data : String "cancel-verify"]
              (test.assert-true
                (txn.report-ok?
                  (&
                    (txn.open-component-writer!
                      (&mut pop)
                      "app"
                      rooted.never-cancelled)))
                "c3 open")
              (test.assert-true
                (txn.report-ok?
                  (&
                    (txn.write-component-chunk!
                      (&mut pop)
                      (byte_buf.str-as-bytes (& data))
                      rooted.never-cancelled)))
                "c3 write")
              (match (txn.seal-stage pop rooted.never-cancelled)
                [(SealStageErr _) (test.assert-true false "c3 seal")]
                [(SealStageOk sealed)
                  (with
                    ([res
                        (txn.verify-stage
                          sealed
                          txn.accept-all-verifier
                          cancel-always)
                        txn.drop-verify-stage-result])
                    (test.assert-true
                      (match res
                        [(VerifyStageErr rep)
                          (and
                            (txn.cleanup-ok? (& rep.cleanup))
                            (match rep.primary
                              [(Cancelled) true]
                              [_ false]))]
                        [_ false])
                      "verify-stage cancellation cleans up"))]))])])
    (test.assert-i64-eq (dir-entry-count (& out)) 0 "out completely clean")
    (cleanup-test-tree (& root))))

;; 8. Canonical bindings digest framing prevents cross-record/field collisions.
(test
  canonical-bindings-digest-framing
  (let
    [root (make-test-root "typelisp-txn-framing")]
    [out-a (join-path (& root) "out-a")]
    [out-b (join-path (& root) "out-b")]
    (make-dir-checked (& out-a))
    (make-dir-checked (& out-b))
    ;; On Linux, names may contain spaces and newlines; prove a crafted
    ;; 1-component name cannot collide with a 2-component plan.
    (cfg
      (not windows)
      (let
        [cfg (txn.default-stage-config)]
        [crafted-name : String
          "x 0 e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855 0644 0\nb y"]
        [plan1
          (make-single-plan
            "a"
            (& crafted-name)
            rooted.RegularFile
            (txn.Visible)
            0)]
        [specs2 : (__tl_dyn-array txn.ComponentSpec)
          (__tl_make-array txn.ComponentSpec 2)]
        (set!
          (array-ref specs2 0)
          (one-spec "a" "x" rooted.RegularFile (txn.Visible) 0))
        (set!
          (array-ref specs2 1)
          (one-spec "b" "y" rooted.RegularFile (txn.Visible) 0))
        (match (txn.make-plan (& specs2))
          [(PlanErr _ _) (test.assert-true false "framing plan2 valid")]
          [(PlanOk plan2)
            (match (txn.begin-stage
              (& out-a)
              (& cfg)
              (& plan1)
              rooted.never-cancelled)
              [(BeginStageErr _) (test.assert-true false "framing p1 begin")]
              [(BeginStageOk begun1)
                (match (txn.begin-populating begun1 rooted.never-cancelled)
                  [(PopulatingErr _) (test.assert-true false "framing p1 pop")]
                  [(PopulatingOk pop1-0)
                    (let
                      [pop1 : txn.PopulatingStage pop1-0]
                      (test.assert-true
                        (txn.report-ok?
                          (&
                            (txn.open-component-writer!
                              (&mut pop1)
                              "a"
                              rooted.never-cancelled)))
                        "framing p1 open")
                      (test.assert-true
                        (txn.report-ok?
                          (&
                            (txn.finish-component-write!
                              (&mut pop1)
                              rooted.never-cancelled)))
                        "framing p1 finish")
                      (match (txn.seal-stage pop1 rooted.never-cancelled)
                        [(SealStageErr _)
                          (test.assert-true false "framing p1 seal")]
                        [(SealStageOk s1)
                          (match (txn.verify-stage
                            s1
                            txn.accept-all-verifier
                            rooted.never-cancelled)
                            [(VerifyStageErr _)
                              (test.assert-true false "framing p1 verify")]
                            [(VerifyStageOk v1)
                              (match (txn.begin-stage
                                (& out-b)
                                (& cfg)
                                (& plan2)
                                rooted.never-cancelled)
                                [(BeginStageErr _)
                                  (let
                                    [_ (txn.abort-verified! v1)]
                                    (test.assert-true false "framing p2 begin"))]
                                [(BeginStageOk begun2)
                                  (match (txn.begin-populating
                                    begun2
                                    rooted.never-cancelled)
                                    [(PopulatingErr _)
                                      (let
                                        [_ (txn.abort-verified! v1)]
                                        (test.assert-true
                                          false
                                          "framing p2 pop"))]
                                    [(PopulatingOk pop2-0)
                                      (let
                                        [pop2 : txn.PopulatingStage pop2-0]
                                        (test.assert-true
                                          (txn.report-ok?
                                            (&
                                              (txn.open-component-writer!
                                                (&mut pop2)
                                                "a"
                                                rooted.never-cancelled)))
                                          "framing p2 open a")
                                        (test.assert-true
                                          (txn.report-ok?
                                            (&
                                              (txn.finish-component-write!
                                                (&mut pop2)
                                                rooted.never-cancelled)))
                                          "framing p2 finish a")
                                        (test.assert-true
                                          (txn.report-ok?
                                            (&
                                              (txn.open-component-writer!
                                                (&mut pop2)
                                                "b"
                                                rooted.never-cancelled)))
                                          "framing p2 open b")
                                        (test.assert-true
                                          (txn.report-ok?
                                            (&
                                              (txn.finish-component-write!
                                                (&mut pop2)
                                                rooted.never-cancelled)))
                                          "framing p2 finish b")
                                        (match (txn.seal-stage
                                          pop2
                                          rooted.never-cancelled)
                                          [(SealStageErr _)
                                            (let
                                              [_ (txn.abort-verified! v1)]
                                              (test.assert-true
                                                false
                                                "framing p2 seal"))]
                                          [(SealStageOk s2)
                                            (match (txn.verify-stage
                                              s2
                                              txn.accept-all-verifier
                                              rooted.never-cancelled)
                                              [(VerifyStageErr _)
                                                (let
                                                  [_ (txn.abort-verified! v1)]
                                                  (test.assert-true
                                                    false
                                                    "framing p2 verify"))]
                                              [(VerifyStageOk v2)
                                                (match (txn.canonical-bindings-digest
                                                  (& v1))
                                                  [(Sha256FinalizeOk d1)
                                                    (match (txn.canonical-bindings-digest
                                                      (& v2))
                                                      [(Sha256FinalizeOk d2)
                                                        (test.assert-true
                                                          (not
                                                            (sha.digest-eq?
                                                              (& d1)
                                                              (& d2)))
                                                          "1-component crafted name must not collide with 2-component plan")]
                                                      [_
                                                        (test.assert-true
                                                          false
                                                          "framing d2 ok")])]
                                                  [_
                                                    (test.assert-true
                                                      false
                                                      "framing d1 ok")])
                                                (test.assert-true
                                                  (txn.cleanup-ok?
                                                    (& (txn.abort-verified! v1)))
                                                  "framing v1 cleanup ok")
                                                (test.assert-true
                                                  (txn.cleanup-ok?
                                                    (& (txn.abort-verified! v2)))
                                                  "framing v2 cleanup ok")])]))])])])]))])])]))
      unit)
    (test.assert-i64-eq (dir-entry-count (& out-a)) 0 "framing out-a clean")
    (test.assert-i64-eq (dir-entry-count (& out-b)) 0 "framing out-b clean")
    (cleanup-test-tree (& root))))

;; 9. Cancellation at every scratch-import poll boundary (including final
;;    observation snapshot) must report Cancelled, never InputChanged.
(test
  scratch-import-cancellation-at-every-poll-boundary
  (let
    [root (make-test-root "typelisp-txn-scratch-cancel")]
    [out (join-path (& root) "out")]
    [scratch (join-path (& root) "scratch")]
    [plan (make-single-plan "blob" "b.bin" rooted.RegularFile (txn.Visible) 0)]
    [cfg (txn.default-stage-config)]
    [src-path (join-path (& scratch) "snap.bin")]
    (make-dir-checked (& out))
    (make-dir-checked (& scratch))
    (write-raw-file (& src-path) "data")
    (with
      ([sdir
          (rooted.open-root (& scratch) rooted.never-cancelled)
          rooted.drop-directory])
      (let
        [total-polls : i64 0]
        ;; Measure exact total cancellation polls for a clean scratch import.
        (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
          [(BeginStageErr _) (test.assert-true false "sc-measure begin")]
          [(BeginStageOk begun)
            (match (txn.begin-populating begun rooted.never-cancelled)
              [(PopulatingErr _) (test.assert-true false "sc-measure pop")]
              [(PopulatingOk pop0)
                (let
                  [pop : txn.PopulatingStage pop0]
                  (set! test-poll-count 0)
                  (set! test-trigger-poll 0)
                  (let
                    [rep
                      (txn.import-component-from-scratch!
                        (&mut pop)
                        "blob"
                        (& sdir)
                        "snap.bin"
                        cancel-on-nth-poll)]
                    (test.assert-true
                      (txn.report-ok? (& rep))
                      "baseline scratch import succeeds")
                    (set! total-polls test-poll-count))
                  (test.assert-true
                    (txn.cleanup-ok? (& (txn.abort-populating! pop)))
                    "sc-measure cleanup ok"))])])
        (test.assert-true
          (>= total-polls 8)
          "scratch import polls cancel through open/read/write/obs-snapshot/seal")
        ;; Trigger cancellation at every single poll boundary 1..total-polls,
        ;; including the observation reader-snapshot boundary.
        (for [k (iterator.range 1 (+ total-polls 1))]
          (match (txn.begin-stage
            (& out)
            (& cfg)
            (& plan)
            rooted.never-cancelled)
            [(BeginStageErr _) (test.assert-true false "sc-k begin")]
            [(BeginStageOk begun)
              (match (txn.begin-populating begun rooted.never-cancelled)
                [(PopulatingErr _) (test.assert-true false "sc-k pop")]
                [(PopulatingOk pop0)
                  (let
                    [pop : txn.PopulatingStage pop0]
                    (set! test-poll-count 0)
                    (set! test-trigger-poll k)
                    (let
                      [rep
                        (txn.import-component-from-scratch!
                          (&mut pop)
                          "blob"
                          (& sdir)
                          "snap.bin"
                          cancel-on-nth-poll)]
                      (test.assert-true
                        (match rep.primary
                          [(Cancelled) true]
                          [_ false])
                        "every scratch-import cancel boundary reports Cancelled"))
                    (test.assert-true
                      (txn.cleanup-ok? (& (txn.abort-populating! pop)))
                      "sc-k cleanup ok"))])]))
        (set! test-trigger-poll 0))
      (let
        [_ (rooted.close-directory! (&mut sdir))]
        unit))
    (test.assert-i64-eq (dir-entry-count (& out)) 0 "sc out clean")
    (cleanup-test-tree (& root))))

;; 10. Cancellation at every begin-stage poll boundary, including the
;;     post-create boundary after exclusive stage creation, removes any
;;     created stage directory and leaves the parent completely clean.
(test
  begin-stage-cancellation-at-every-poll-boundary
  (let
    [root (make-test-root "typelisp-txn-begin-cancel")]
    [out (join-path (& root) "out")]
    [plan (make-single-plan "blob" "b.bin" rooted.RegularFile (txn.Visible) 0)]
    [cfg (txn.default-stage-config)]
    [total-polls : i64 0]
    (make-dir-checked (& out))
    (set! test-poll-count 0)
    (set! test-trigger-poll 0)
    (match (txn.begin-stage (& out) (& cfg) (& plan) cancel-on-nth-poll)
      [(BeginStageErr _) (test.assert-true false "bs-measure begin ok")]
      [(BeginStageOk begun)
        (set! total-polls test-poll-count)
        (test.assert-true
          (txn.cleanup-ok? (& (txn.abort-begun! begun)))
          "bs-measure cleanup ok")])
    (test.assert-true
      (>= total-polls 5)
      "begin-stage polls cancel before open-root, in open-root, before create, and after create")
    (for [k (iterator.range 1 (+ total-polls 1))]
      (set! test-poll-count 0)
      (set! test-trigger-poll k)
      (with
        ([res
            (txn.begin-stage (& out) (& cfg) (& plan) cancel-on-nth-poll)
            txn.drop-begin-stage-result])
        (test.assert-true
          (match res
            [(BeginStageErr rep)
              (and
                (txn.cleanup-ok? (& rep.cleanup))
                (match rep.primary
                  [(Cancelled) true]
                  [_ false])
                (if (= k total-polls)
                  (and
                    rep.cleanup.attempted
                    (rooted.ok? rep.cleanup.remove-stage))
                  true))]
            [_ false])
          "every begin-stage cancel boundary reports Cancelled and cleans up"))
      (test.assert-i64-eq
        (dir-entry-count (& out))
        0
        "begin-stage cancel leaves no stage directory"))
    (set! test-trigger-poll 0)
    (cleanup-test-tree (& root))))

;; 11. seal-stage polls cancel even when no active writer is open (after
;;     finish-component-write!, import-component-from-stream!, or
;;     import-component-from-scratch!), and open-component-writer! cleans up
;;     on every poll boundary including post-create cancel.
(test
  seal-stage-cancellation-without-active-writer
  (let
    [root (make-test-root "typelisp-txn-seal-cancel")]
    [out (join-path (& root) "out")]
    [scratch (join-path (& root) "scratch")]
    [plan (make-single-plan "blob" "b.bin" rooted.RegularFile (txn.Visible) 0)]
    [cfg (txn.default-stage-config)]
    [src-path (join-path (& scratch) "src.bin")]
    (make-dir-checked (& out))
    (make-dir-checked (& scratch))
    (write-raw-file (& src-path) "sealed-data")
    ;; Route A: direct write + finish-component-write! -> seal-stage cancel.
    (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
      [(BeginStageErr _) (test.assert-true false "seal-a begin")]
      [(BeginStageOk begun)
        (match (txn.begin-populating begun rooted.never-cancelled)
          [(PopulatingErr _) (test.assert-true false "seal-a pop")]
          [(PopulatingOk pop0)
            (let
              [pop : txn.PopulatingStage pop0]
              [data : String "direct-bytes"]
              (test.assert-true
                (txn.report-ok?
                  (&
                    (txn.open-component-writer!
                      (&mut pop)
                      "blob"
                      rooted.never-cancelled)))
                "seal-a open")
              (test.assert-true
                (txn.report-ok?
                  (&
                    (txn.write-component-chunk!
                      (&mut pop)
                      (byte_buf.str-as-bytes (& data))
                      rooted.never-cancelled)))
                "seal-a write")
              (test.assert-true
                (txn.report-ok?
                  (&
                    (txn.finish-component-write!
                      (&mut pop)
                      rooted.never-cancelled)))
                "seal-a finish")
              (with
                ([res
                    (txn.seal-stage pop cancel-always)
                    txn.drop-seal-stage-result])
                (test.assert-true
                  (match res
                    [(SealStageErr rep)
                      (and
                        (txn.cleanup-ok? (& rep.cleanup))
                        rep.cleanup.attempted
                        (rooted.ok? rep.cleanup.remove-stage)
                        (match rep.primary
                          [(Cancelled) true]
                          [_ false]))]
                    [_ false])
                  "seal-stage cancel after finish-component-write! cleans up")))])])
    (test.assert-i64-eq (dir-entry-count (& out)) 0 "seal-a out clean")
    ;; Route B: import-component-from-stream! -> seal-stage cancel.
    (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
      [(BeginStageErr _) (test.assert-true false "seal-b begin")]
      [(BeginStageOk begun)
        (match (txn.begin-populating begun rooted.never-cancelled)
          [(PopulatingErr _) (test.assert-true false "seal-b pop")]
          [(PopulatingOk pop0)
            (let
              [pop : txn.PopulatingStage pop0]
              (set! test-short-sent false)
              (test.assert-true
                (txn.report-ok?
                  (&
                    (txn.import-component-from-stream!
                      (&mut pop)
                      "blob"
                      2
                      short-stream-reader
                      rooted.never-cancelled)))
                "seal-b stream import")
              (with
                ([res
                    (txn.seal-stage pop cancel-always)
                    txn.drop-seal-stage-result])
                (test.assert-true
                  (match res
                    [(SealStageErr rep)
                      (and
                        (txn.cleanup-ok? (& rep.cleanup))
                        rep.cleanup.attempted
                        (rooted.ok? rep.cleanup.remove-stage)
                        (match rep.primary
                          [(Cancelled) true]
                          [_ false]))]
                    [_ false])
                  "seal-stage cancel after import-component-from-stream! cleans up")))])])
    (test.assert-i64-eq (dir-entry-count (& out)) 0 "seal-b out clean")
    ;; Route C: import-component-from-scratch! -> seal-stage cancel.
    (with
      ([sdir
          (rooted.open-root (& scratch) rooted.never-cancelled)
          rooted.drop-directory])
      (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "seal-c begin")]
        [(BeginStageOk begun)
          (match (txn.begin-populating begun rooted.never-cancelled)
            [(PopulatingErr _) (test.assert-true false "seal-c pop")]
            [(PopulatingOk pop0)
              (let
                [pop : txn.PopulatingStage pop0]
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.import-component-from-scratch!
                        (&mut pop)
                        "blob"
                        (& sdir)
                        "src.bin"
                        rooted.never-cancelled)))
                  "seal-c scratch import")
                (with
                  ([res
                      (txn.seal-stage pop cancel-always)
                      txn.drop-seal-stage-result])
                  (test.assert-true
                    (match res
                      [(SealStageErr rep)
                        (and
                          (txn.cleanup-ok? (& rep.cleanup))
                          rep.cleanup.attempted
                          (rooted.ok? rep.cleanup.remove-stage)
                          (match rep.primary
                            [(Cancelled) true]
                            [_ false]))]
                      [_ false])
                    "seal-stage cancel after import-component-from-scratch! cleans up")))])])
      (let
        [_ (rooted.close-directory! (&mut sdir))]
        unit))
    (test.assert-i64-eq (dir-entry-count (& out)) 0 "seal-c out clean")
    ;; Sibling check: open-component-writer! at every poll boundary (including
    ;; post-create inside rooted.create-file) leaves no leaked component file.
    (let
      [open-polls : i64 0]
      (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
        [(BeginStageErr _) (test.assert-true false "ocw-measure begin")]
        [(BeginStageOk begun)
          (match (txn.begin-populating begun rooted.never-cancelled)
            [(PopulatingErr _) (test.assert-true false "ocw-measure pop")]
            [(PopulatingOk pop0)
              (let
                [pop : txn.PopulatingStage pop0]
                (set! test-poll-count 0)
                (set! test-trigger-poll 0)
                (test.assert-true
                  (txn.report-ok?
                    (&
                      (txn.open-component-writer!
                        (&mut pop)
                        "blob"
                        cancel-on-nth-poll)))
                  "ocw-measure open")
                (set! open-polls test-poll-count)
                (test.assert-true
                  (txn.cleanup-ok? (& (txn.abort-populating! pop)))
                  "ocw-measure cleanup ok"))])])
      (test.assert-true
        (>= open-polls 3)
        "open-component-writer! polls before and after file creation")
      (for [k (iterator.range 1 (+ open-polls 1))]
        (match (txn.begin-stage (& out) (& cfg) (& plan) rooted.never-cancelled)
          [(BeginStageErr _) (test.assert-true false "ocw-k begin")]
          [(BeginStageOk begun)
            (match (txn.begin-populating begun rooted.never-cancelled)
              [(PopulatingErr _) (test.assert-true false "ocw-k pop")]
              [(PopulatingOk pop0)
                (let
                  [pop : txn.PopulatingStage pop0]
                  (set! test-poll-count 0)
                  (set! test-trigger-poll k)
                  (let
                    [rep
                      (txn.open-component-writer!
                        (&mut pop)
                        "blob"
                        cancel-on-nth-poll)]
                    (test.assert-true
                      (match rep.primary
                        [(Cancelled) true]
                        [_ false])
                      "open-component-writer! poll boundary reports Cancelled"))
                  (test.assert-true
                    (txn.cleanup-ok? (& (txn.abort-populating! pop)))
                    "ocw-k cleanup ok"))])])
        (test.assert-i64-eq (dir-entry-count (& out)) 0 "ocw-k out clean"))
      (set! test-trigger-poll 0))
    (cleanup-test-tree (& root))))

;; Helper: produce a verified single-primary stage for cutover tests.
(define (make-verified-primary
  [out : (& str)]
  [role : (& str)]
  [staged-name : (& str)]
  [mode : rooted.FileMode]
  [durability : txn.Durability]
  [payload : (& str)]
  [verify
    : (-> (& txn.VerifierInput) (&mut rooted.Reader) txn.VerifierDecision)]) : txn.VerifiedStage
  (let
    [plan (make-single-plan role staged-name mode durability 7615)]
    [cfg (txn.default-stage-config)]
    (match (txn.begin-stage out (& cfg) (& plan) rooted.never-cancelled)
      [(BeginStageErr _) (io.panic "make-verified-primary: begin-stage failed")]
      [(BeginStageOk begun)
        (match (txn.begin-populating begun rooted.never-cancelled)
          [(PopulatingErr _)
            (io.panic "make-verified-primary: begin-populating failed")]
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
                (io.panic "make-verified-primary: open-writer failed"))
              (unless
                (txn.report-ok?
                  (&
                    (txn.write-component-chunk!
                      (&mut pop)
                      (byte_buf.str-as-bytes payload)
                      rooted.never-cancelled)))
                (io.panic "make-verified-primary: write-chunk failed"))
              (unless
                (txn.report-ok?
                  (&
                    (txn.finish-component-write!
                      (&mut pop)
                      rooted.never-cancelled)))
                (io.panic "make-verified-primary: finish-writer failed"))
              (match (txn.seal-stage pop rooted.never-cancelled)
                [(SealStageErr _)
                  (io.panic "make-verified-primary: seal-stage failed")]
                [(SealStageOk sealed)
                  (match (txn.verify-stage sealed verify rooted.never-cancelled)
                    [(VerifyStageErr _)
                      (io.panic "make-verified-primary: verify-stage failed")]
                    [(VerifyStageOk verified) verified])]))])])))

;; Verifier that tags accepted artifacts with their byte length so different
;; payloads produce distinct verifier tags as well as distinct SHA-256 digests.
(define (length-tag-verifier
  [input : (& txn.VerifierInput)]
  [_reader : (&mut rooted.Reader)]) : txn.VerifierDecision
  (txn.VerifierAccept input.length))

;; 12. Happy-path single-primary cutover (fresh + replacing open destination)
;;     and durability tiers (Visible, FileData, Namespace on Linux vs Windows).
(test
  commit-single-primary-happy-path-and-durability-tiers
  (let
    [root (make-test-root "typelisp-txn-commit-happy")]
    [out (join-path (& root) "out")]
    [final-path (join-path (& out) "app.bin")]
    [sibling-path (join-path (& out) "sibling.keep")]
    (make-dir-checked (& out))
    (write-raw-file (& sibling-path) "keep-sibling")
    ;; Fresh cutover with Visible durability.
    (let
      [v1
        (make-verified-primary
          (& out)
          "primary"
          "staged.bin"
          rooted.RegularFile
          (txn.Visible)
          "artifact-v1-visible"
          length-tag-verifier)]
      [req (txn.default-commit-request "primary" "app.bin" (txn.Visible))]
      [rep
        (txn.commit-single-primary!
          v1
          (& req)
          length-tag-verifier
          rooted.never-cancelled)]
      (test.assert-true (txn.commit-committed? (& rep)) "v1 committed")
      (test.assert-true (txn.commit-current? (& rep)) "v1 current")
      (test.assert-true
        (not (txn.commit-superseded? (& rep)))
        "v1 not superseded")
      (test.assert-true (txn.commit-fully-clean? (& rep)) "v1 fully clean")
      (test.assert-true
        (and
          rep.observed-current.present
          rep.observed-current.same-physical-identity
          rep.observed-current.equal-binding
          (= rep.observed-current.length 19)
          (= rep.observed-current.verifier-tag 19))
        "v1 observed current matches")
      (test.assert-true
        (match rep.durability-outcome
          [(Closed) true]
          [_ false])
        "Visible skips parent flush")
      (test.assert-true
        (string.eq (& (read-raw-string (& final-path))) "artifact-v1-visible")
        "v1 bytes on disk"))
    (test.assert-i64-eq (dir-entry-count (& out)) 2 "v1 stage cleaned")
    ;; Replace existing destination while an old reader is open, with FileData.
    (with
      ([parent-dir
          (rooted.open-root (& out) rooted.never-cancelled)
          rooted.drop-directory])
      (with
        ([old-reader
            (rooted.open-reader (& parent-dir) "app.bin" rooted.continue-read)
            rooted.drop-reader])
        (test.assert-true
          (rooted.ok? (rooted.reader-status (& old-reader)).operation)
          "old reader open")
        (let
          [v2
            (make-verified-primary
              (& out)
              "primary"
              "staged-v2.bin"
              rooted.ExecutableFile
              (txn.FileData)
              "artifact-v2-filedata-exec"
              length-tag-verifier)]
          [req (txn.default-commit-request "primary" "app.bin" (txn.FileData))]
          [rep
            (txn.commit-single-primary!
              v2
              (& req)
              length-tag-verifier
              rooted.never-cancelled)]
          (test.assert-true (txn.commit-current? (& rep)) "v2 current")
          (test.assert-true (txn.commit-fully-clean? (& rep)) "v2 fully clean")
          (test.assert-true
            (string.eq
              (& (read-raw-string (& final-path)))
              "artifact-v2-filedata-exec")
            "v2 replaced destination"))
        ;; Old reader still observes complete v1 bytes.
        (let
          [buf (byte_buf.from-string "................................")]
          (match (rooted.read-into!
            (&mut old-reader)
            (byte_buf.as-mut-bytes (&mut buf))
            32
            rooted.continue-read)
            [(Ok n)
              (let
                [got (string.substring (& (byte_buf.to-string buf)) 0 n)]
                (test.assert-true
                  (string.eq (& got) "artifact-v1-visible")
                  "old reader retains complete v1"))]
            [_ (test.assert-true false "old reader read failed")]))
        (let
          [_ (rooted.close-reader! (&mut old-reader))]
          unit))
      (let
        [_ (rooted.close-directory! (&mut parent-dir))]
        unit))
    (test.assert-i64-eq (dir-entry-count (& out)) 2 "v2 stage cleaned")
    ;; Namespace durability: Linux succeeds with Ok parent flush; Windows
    ;; rejects pre-cutover with UnsupportedDurability leaving v2 intact.
    (let
      [v3
        (make-verified-primary
          (& out)
          "primary"
          "staged-v3.bin"
          rooted.RegularFile
          (txn.Namespace)
          "artifact-v3-namespace"
          length-tag-verifier)]
      [req (txn.default-commit-request "primary" "app.bin" (txn.Namespace))]
      [rep
        (txn.commit-single-primary!
          v3
          (& req)
          length-tag-verifier
          rooted.never-cancelled)]
      (cfg
        windows
        (begin
          (test.assert-true
            (not (txn.commit-committed? (& rep)))
            "windows Namespace rejected pre-cutover")
          (test.assert-true
            (match rep.status
              [(CommitInvalidStage) true]
              [_ false])
            "windows Namespace status CommitInvalidStage")
          (test.assert-true
            (match rep.primary
              [(UnsupportedDurability) true]
              [_ false])
            "windows Namespace primary UnsupportedDurability")
          (test.assert-true
            (txn.cleanup-ok? (& rep.cleanup))
            "windows Namespace cleaned private stage")
          (test.assert-true
            (string.eq
              (& (read-raw-string (& final-path)))
              "artifact-v2-filedata-exec")
            "windows Namespace left prior destination intact"))
        (begin
          (test.assert-true
            (txn.commit-current? (& rep))
            "linux Namespace committed current")
          (test.assert-true
            (rooted.ok? rep.durability-outcome)
            "linux Namespace parent flush Ok")
          (test.assert-true
            (txn.commit-fully-clean? (& rep))
            "linux Namespace fully clean")
          (test.assert-true
            (string.eq
              (& (read-raw-string (& final-path)))
              "artifact-v3-namespace")
            "linux Namespace bytes committed"))))
    ;; Visible stage cannot satisfy FileData or Namespace cutover request.
    (let
      [prior (read-raw-string (& final-path))]
      [v4
        (make-verified-primary
          (& out)
          "primary"
          "vis.bin"
          rooted.RegularFile
          (txn.Visible)
          "should-not-commit"
          length-tag-verifier)]
      [req (txn.default-commit-request "primary" "app.bin" (txn.FileData))]
      [rep
        (txn.commit-single-primary!
          v4
          (& req)
          length-tag-verifier
          rooted.never-cancelled)]
      (test.assert-true
        (and
          (not (txn.commit-committed? (& rep)))
          (match rep.status
            [(CommitInvalidStage) true]
            [_ false])
          (match rep.primary
            [(DurabilityNotSatisfied) true]
            [_ false])
          (txn.cleanup-ok? (& rep.cleanup)))
        "Visible stage rejected for FileData commit")
      (test.assert-true
        (string.eq (& (read-raw-string (& final-path))) (& prior))
        "prior destination untouched on DurabilityNotSatisfied"))
    (test.assert-true
      (string.eq (& (read-raw-string (& sibling-path))) "keep-sibling")
      "unrelated sibling untouched")
    (test.assert-i64-eq (dir-entry-count (& out)) 2 "all stages cleaned")
    (cleanup-test-tree (& root))))

;; 13. Pre-cutover validation rejections (multi-component stage, wrong role,
;;     invalid final names, final-name == stage-name, swapped stage dir,
;;     unsupported volume/namespace, directory target) preserve prior authority.
(test
  commit-pre-cutover-validation-and-stage-swap-rejections
  (let
    [root (make-test-root "typelisp-txn-commit-pre")]
    [out (join-path (& root) "out")]
    [final-path (join-path (& out) "auth.bin")]
    [dir-target (join-path (& out) "existing-dir")]
    (make-dir-checked (& out))
    (make-dir-checked (& dir-target))
    (write-raw-file (& final-path) "prior-authoritative")
    ;; A. Multi-component stage (2 components) -> NotSinglePrimary.
    (let
      [specs : (__tl_dyn-array txn.ComponentSpec)
        (__tl_make-array txn.ComponentSpec 2)]
      (set!
        (array-ref specs 0)
        (one-spec "a" "a.bin" rooted.RegularFile (txn.FileData) 1))
      (set!
        (array-ref specs 1)
        (one-spec "b" "b.bin" rooted.RegularFile (txn.FileData) 2))
      (match (txn.make-plan (& specs))
        [(PlanErr _ _) (test.assert-true false "multi plan ok")]
        [(PlanOk plan)
          (let
            [cfg (txn.default-stage-config)]
            (match (txn.begin-stage
              (& out)
              (& cfg)
              (& plan)
              rooted.never-cancelled)
              [(BeginStageErr _) (test.assert-true false "multi begin")]
              [(BeginStageOk begun)
                (match (txn.begin-populating begun rooted.never-cancelled)
                  [(PopulatingErr _) (test.assert-true false "multi pop")]
                  [(PopulatingOk pop0)
                    (let
                      [pop : txn.PopulatingStage pop0]
                      [d1 : String "aa"]
                      [d2 : String "bb"]
                      (test.assert-true
                        (txn.report-ok?
                          (&
                            (txn.open-component-writer!
                              (&mut pop)
                              "a"
                              rooted.never-cancelled)))
                        "open a")
                      (test.assert-true
                        (txn.report-ok?
                          (&
                            (txn.write-component-chunk!
                              (&mut pop)
                              (byte_buf.str-as-bytes (& d1))
                              rooted.never-cancelled)))
                        "write a")
                      (test.assert-true
                        (txn.report-ok?
                          (&
                            (txn.finish-component-write!
                              (&mut pop)
                              rooted.never-cancelled)))
                        "finish a")
                      (test.assert-true
                        (txn.report-ok?
                          (&
                            (txn.open-component-writer!
                              (&mut pop)
                              "b"
                              rooted.never-cancelled)))
                        "open b")
                      (test.assert-true
                        (txn.report-ok?
                          (&
                            (txn.write-component-chunk!
                              (&mut pop)
                              (byte_buf.str-as-bytes (& d2))
                              rooted.never-cancelled)))
                        "write b")
                      (test.assert-true
                        (txn.report-ok?
                          (&
                            (txn.finish-component-write!
                              (&mut pop)
                              rooted.never-cancelled)))
                        "finish b")
                      (match (txn.seal-stage pop rooted.never-cancelled)
                        [(SealStageErr _) (test.assert-true false "multi seal")]
                        [(SealStageOk sealed)
                          (match (txn.verify-stage
                            sealed
                            txn.accept-all-verifier
                            rooted.never-cancelled)
                            [(VerifyStageErr _)
                              (test.assert-true false "multi verify")]
                            [(VerifyStageOk verified)
                              (let
                                [req
                                  (txn.default-commit-request
                                    "a"
                                    "auth.bin"
                                    (txn.FileData))]
                                [rep
                                  (txn.commit-single-primary!
                                    verified
                                    (& req)
                                    txn.accept-all-verifier
                                    rooted.never-cancelled)]
                                (test.assert-true
                                  (and
                                    (not rep.committed)
                                    (match rep.status
                                      [(CommitInvalidStage) true]
                                      [_ false])
                                    (match rep.primary
                                      [(NotSinglePrimary) true]
                                      [_ false])
                                    (txn.cleanup-ok? (& rep.cleanup)))
                                  "2-component stage rejected as NotSinglePrimary"))])]))])]))]))
    ;; B. Wrong role and invalid role.
    (let
      [v
        (make-verified-primary
          (& out)
          "primary"
          "p.bin"
          rooted.RegularFile
          (txn.FileData)
          "new-data"
          txn.accept-all-verifier)]
      [req (txn.default-commit-request "other" "auth.bin" (txn.FileData))]
      [rep
        (txn.commit-single-primary!
          v
          (& req)
          txn.accept-all-verifier
          rooted.never-cancelled)]
      (test.assert-true
        (and
          (not rep.committed)
          (match rep.primary
            [(PrimaryRoleMismatch) true]
            [_ false])
          (txn.cleanup-ok? (& rep.cleanup)))
        "mismatched role rejected pre-cutover"))
    (let
      [v
        (make-verified-primary
          (& out)
          "primary"
          "p.bin"
          rooted.RegularFile
          (txn.FileData)
          "new-data"
          txn.accept-all-verifier)]
      [req (txn.default-commit-request "bad/role" "auth.bin" (txn.FileData))]
      [rep
        (txn.commit-single-primary!
          v
          (& req)
          txn.accept-all-verifier
          rooted.never-cancelled)]
      (test.assert-true
        (and
          (not rep.committed)
          (match rep.primary
            [(InvalidRole) true]
            [_ false])
          (txn.cleanup-ok? (& rep.cleanup)))
        "invalid role rejected pre-cutover"))
    ;; C. Invalid final names.
    (let
      [bad-names : (Array String 6) (array "" "." ".." "a/b" "a\\b" "C:foo")]
      (for [bad (& bad-names)]
        (let
          [v
            (make-verified-primary
              (& out)
              "primary"
              "p.bin"
              rooted.RegularFile
              (txn.FileData)
              "new-data"
              txn.accept-all-verifier)]
          [req (txn.default-commit-request "primary" bad (txn.FileData))]
          [rep
            (txn.commit-single-primary!
              v
              (& req)
              txn.accept-all-verifier
              rooted.never-cancelled)]
          (test.assert-true
            (and
              (not rep.committed)
              (match rep.status
                [(CommitInvalidStage) true]
                [_ false])
              (match rep.primary
                [(InvalidComponentName) true]
                [_ false])
              (txn.cleanup-ok? (& rep.cleanup)))
            "invalid final name rejected pre-cutover"))))
    ;; D. final-name == stage-name collision rejected pre-cutover.
    (let
      [v
        (make-verified-primary
          (& out)
          "primary"
          "p.bin"
          rooted.RegularFile
          (txn.FileData)
          "new-data"
          txn.accept-all-verifier)]
      [sname : String (string.copy (txn.verified-stage-name (& v)))]
      [req (txn.default-commit-request "primary" (& sname) (txn.FileData))]
      [rep
        (txn.commit-single-primary!
          v
          (& req)
          txn.accept-all-verifier
          rooted.never-cancelled)]
      (test.assert-true
        (and
          (not rep.committed)
          (match rep.status
            [(CommitInvalidStage) true]
            [_ false])
          (match rep.primary
            [(FinalNameCollidesWithStage) true]
            [_ false])
          (txn.cleanup-ok? (& rep.cleanup)))
        "final-name == stage-name rejected pre-cutover"))
    ;; E. Faulted unsupported Namespace and unsupported volume fail pre-cutover.
    (let
      [v
        (make-verified-primary
          (& out)
          "primary"
          "p.bin"
          rooted.RegularFile
          (txn.Namespace)
          "new-data"
          txn.accept-all-verifier)]
      [req
        (txn.CommitRequest
          (string.copy "primary")
          (string.copy "auth.bin")
          (txn.Namespace)
          (txn.CommitFaultUnsupportedNamespace))]
      [rep
        (txn.commit-single-primary!
          v
          (& req)
          txn.accept-all-verifier
          rooted.never-cancelled)]
      (test.assert-true
        (and
          (not rep.committed)
          (match rep.status
            [(CommitInvalidStage) true]
            [_ false])
          (match rep.primary
            [(UnsupportedDurability) true]
            [_ false])
          (txn.cleanup-ok? (& rep.cleanup)))
        "unsupported Namespace fails pre-cutover"))
    (let
      [v
        (make-verified-primary
          (& out)
          "primary"
          "p.bin"
          rooted.RegularFile
          (txn.FileData)
          "new-data"
          txn.accept-all-verifier)]
      [req
        (txn.CommitRequest
          (string.copy "primary")
          (string.copy "auth.bin")
          (txn.FileData)
          (txn.CommitFaultUnsupportedVolume))]
      [rep
        (txn.commit-single-primary!
          v
          (& req)
          txn.accept-all-verifier
          rooted.never-cancelled)]
      (test.assert-true
        (and
          (not rep.committed)
          (match rep.status
            [(CommitPreFailure) true]
            [_ false])
          (match rep.primary
            [(RootedError (Unsupported)) true]
            [_ false])
          (txn.cleanup-ok? (& rep.cleanup)))
        "unsupported volume fails pre-cutover"))
    ;; F. Replacing an existing directory with a regular file fails pre-cutover.
    (let
      [v
        (make-verified-primary
          (& out)
          "primary"
          "p.bin"
          rooted.RegularFile
          (txn.FileData)
          "new-data"
          txn.accept-all-verifier)]
      [req (txn.default-commit-request "primary" "existing-dir" (txn.FileData))]
      [rep
        (txn.commit-single-primary!
          v
          (& req)
          txn.accept-all-verifier
          rooted.never-cancelled)]
      (test.assert-true
        (and
          (not rep.committed)
          (match rep.status
            [(CommitPreFailure) true]
            [_ false])
          (match rep.rename-operation
            [(or (WrongKind) (PermissionDenied)) true]
            [_ false])
          (txn.cleanup-ok? (& rep.cleanup)))
        "file-over-directory rename fails pre-cutover")
      (test.assert-i64-eq
        (fs.file-kind-status-no-follow (& dir-target))
        fs.fs-file-kind-directory-code
        "existing directory preserved"))
    ;; G. Stage directory swapped for a foreign directory before cutover fails
    ;;    pre-cutover at directory-at and does NOT delete the foreign directory.
    ;;    On Windows, NTFS refuses renaming a directory while a live verified
    ;;    Reader handle is open inside it (ERROR_ACCESS_DENIED / EACCES), so
    ;;    verify that NTFS blocks the swap and clean abort leaves prior intact.
    (let
      [v
        (make-verified-primary
          (& out)
          "primary"
          "p.bin"
          rooted.RegularFile
          (txn.FileData)
          "new-data"
          txn.accept-all-verifier)]
      [sname : String (string.copy (txn.verified-stage-name (& v)))]
      [orig-stage (join-path (& out) (& sname))]
      [moved-stage (join-path (& root) "moved-stage")]
      (cfg
        (not windows)
        (let
          [foreign-marker (join-path (& orig-stage) "foreign.txt")]
          (test.assert-i64-eq
            (fs.rename-status (& orig-stage) (& moved-stage))
            0
            "move stage aside")
          (make-dir-checked (& orig-stage))
          (write-raw-file (& foreign-marker) "do-not-delete")
          (let
            [req
              (txn.default-commit-request "primary" "auth.bin" (txn.FileData))]
            [rep
              (txn.commit-single-primary!
                v
                (& req)
                txn.accept-all-verifier
                rooted.never-cancelled)]
            (test.assert-true
              (and
                (not rep.committed)
                (match rep.status
                  [(CommitPreFailure) true]
                  [_ false])
                (match rep.primary
                  [(RootedError (UnsafeResolution)) true]
                  [_ false]))
              "swapped stage detected pre-cutover"))
          (test.assert-true
            (string.eq (& (read-raw-string (& foreign-marker))) "do-not-delete")
            "foreign dir at stage-name preserved"))
        (begin
          (test.assert-true
            (!= (fs.rename-status (& orig-stage) (& moved-stage)) 0)
            "windows blocks renaming stage while verified reader is live")
          (test.assert-true
            (not (entry-exists? (& moved-stage)))
            "windows stage not moved while verified handle live")
          (test.assert-true
            (txn.cleanup-ok? (& (txn.abort-verified! v)))
            "windows verified stage aborts cleanly"))))
    (test.assert-true
      (string.eq (& (read-raw-string (& final-path))) "prior-authoritative")
      "prior destination remained intact across all pre-cutover rejections")
    (cleanup-test-tree (& root))))

;; 14. Exhaustive CommitFault matrix covering every pre-cutover and
;;     post-cutover fault boundary. Post-cutover faults MUST remain committed
;;     and NEVER roll back or delete the committed destination.
(test
  commit-fault-injection-matrix
  (let
    [root (make-test-root "typelisp-txn-commit-faults")]
    [out (join-path (& root) "out")]
    [final-path (join-path (& out) "target.bin")]
    (make-dir-checked (& out))
    (write-raw-file (& final-path) "prior-v0")
    ;; Pre-cutover rename faults: CrossDevice, PermissionDenied, SharingViolation, IoFailure.
    (let
      [pre-faults : (Array txn.CommitFault 4)
        (array
          (txn.CommitFaultRenameCrossDevice)
          (txn.CommitFaultRenamePermissionDenied)
          (txn.CommitFaultRenameSharingViolation)
          (txn.CommitFaultRenameIoFailure))]
      (for [i (iterator.range 0 4)]
        (let
          [v
            (make-verified-primary
              (& out)
              "bin"
              "s.bin"
              rooted.RegularFile
              (txn.FileData)
              "should-not-land"
              txn.accept-all-verifier)]
          [f : txn.CommitFault (array-ref pre-faults i)]
          [req
            (txn.CommitRequest
              (string.copy "bin")
              (string.copy "target.bin")
              (txn.FileData)
              f)]
          [rep
            (txn.commit-single-primary!
              v
              (& req)
              txn.accept-all-verifier
              rooted.never-cancelled)]
          (test.assert-true
            (and
              (not rep.committed)
              (match rep.status
                [(CommitPreFailure) true]
                [_ false])
              (txn.cleanup-ok? (& rep.cleanup)))
            "pre-cutover rename fault fails pre-commit and cleans stage")
          (test.assert-true
            (match i
              [0
                (match rep.rename-operation
                  [(CrossDevice) true]
                  [_ false])]
              [1
                (match rep.rename-operation
                  [(PermissionDenied) true]
                  [_ false])]
              [2
                (match rep.rename-operation
                  [(SharingViolation) true]
                  [_ false])]
              [_
                (match rep.rename-operation
                  [(IoFailure) true]
                  [_ false])])
            "rename fault preserves exact RootedError outcome")
          (test.assert-true
            (string.eq (& (read-raw-string (& final-path))) "prior-v0")
            "prior destination untouched on rename fault")
          (test.assert-i64-eq
            (dir-entry-count (& out))
            1
            "stage cleaned after rename fault"))))
    ;; Post-cutover faults: ALL stay committed and preserve committed bytes.
    (let
      [post-faults : (Array txn.CommitFault 14)
        (array
          (txn.CommitFaultRenameCloseFailure)
          (txn.CommitFaultSelectedSnapshotFailure)
          (txn.CommitFaultSelectedRewindFailure)
          (txn.CommitFaultSelectedReadFailure)
          (txn.CommitFaultSelectedDigestMismatch)
          (txn.CommitFaultCurrentReopenFailure)
          (txn.CommitFaultCurrentSnapshotFailure)
          (txn.CommitFaultCurrentReadFailure)
          (txn.CommitFaultCurrentDigestMismatch)
          (txn.CommitFaultCurrentVerifierReject)
          (txn.CommitFaultCurrentCloseFailure)
          (txn.CommitFaultParentFlushFailure)
          (txn.CommitFaultParentFlushUnsupported)
          (txn.CommitFaultCleanupRmdirFailure))]
      (for [i (iterator.range 0 14)]
        (let
          [is-flush-case : bool (or (= i 11) (= i 12))]
          ;; On Windows, real Namespace fails pre-cutover; test flush faults on Linux.
          (when
            (cfg windows (not is-flush-case) true)
            (let
              [payload : String
                (cat.str-cat "committed-post-fault-" (string.int->string i))]
              [dur : txn.Durability
                (if is-flush-case
                  (txn.Namespace)
                  (txn.FileData))]
              [v
                (make-verified-primary
                  (& out)
                  "bin"
                  "s.bin"
                  rooted.RegularFile
                  (if is-flush-case
                    (txn.Namespace)
                    (txn.FileData))
                  (& payload)
                  txn.accept-all-verifier)]
              [req
                (txn.CommitRequest
                  (string.copy "bin")
                  (string.copy "target.bin")
                  dur
                  (array-ref post-faults i))]
              [rep
                (txn.commit-single-primary!
                  v
                  (& req)
                  txn.accept-all-verifier
                  rooted.never-cancelled)]
              (test.assert-true
                rep.committed
                "post-cutover fault MUST stay committed")
              (test.assert-true
                (rooted.ok? rep.rename-operation)
                "post-cutover rename-operation stays Ok")
              (test.assert-true
                (string.eq (& (read-raw-string (& final-path))) (& payload))
                "post-cutover fault MUST NEVER roll back or delete destination")
              (test.assert-true
                (match i
                  [0
                    (and
                      (txn.commit-current? (& rep))
                      (not (txn.commit-fully-clean? (& rep)))
                      (match rep.rename-close
                        [(CloseFailure) true]
                        [_ false]))]
                  [1
                    (match rep.status
                      [(CommittedSelectedVerifyFailed) true]
                      [_ false])]
                  [2
                    (match rep.status
                      [(CommittedSelectedVerifyFailed) true]
                      [_ false])]
                  [3
                    (match rep.status
                      [(CommittedSelectedVerifyFailed) true]
                      [_ false])]
                  [4
                    (and
                      (match rep.status
                        [(CommittedSelectedVerifyFailed) true]
                        [_ false])
                      (match rep.selected-verify
                        [(DigestMismatch) true]
                        [_ false]))]
                  [5
                    (match rep.status
                      [(CommittedCurrentVerifyFailed) true]
                      [_ false])]
                  [6
                    (match rep.status
                      [(CommittedCurrentVerifyFailed) true]
                      [_ false])]
                  [7
                    (match rep.status
                      [(CommittedCurrentVerifyFailed) true]
                      [_ false])]
                  [8
                    (and
                      (match rep.status
                        [(CommittedCurrentVerifyFailed) true]
                        [_ false])
                      (match rep.current-verify
                        [(DigestMismatch) true]
                        [_ false]))]
                  [9
                    (and
                      (match rep.status
                        [(CommittedCurrentVerifyFailed) true]
                        [_ false])
                      (= rep.current-verifier-code -7615)
                      (match rep.current-verify
                        [(VerifierRejected -7615) true]
                        [_ false]))]
                  [10
                    (and
                      (txn.commit-current? (& rep))
                      (not (txn.commit-fully-clean? (& rep)))
                      (match rep.current-close
                        [(CloseFailure) true]
                        [_ false]))]
                  [11
                    (and
                      (match rep.status
                        [(CommittedDurabilityFailed) true]
                        [_ false])
                      (match rep.durability-outcome
                        [(FlushFailure) true]
                        [_ false]))]
                  [12
                    (and
                      (match rep.status
                        [(CommittedDurabilityFailed) true]
                        [_ false])
                      (match rep.durability-outcome
                        [(Unsupported) true]
                        [_ false]))]
                  [_
                    (and
                      (txn.commit-current? (& rep))
                      (not (txn.commit-fully-clean? (& rep)))
                      (not (txn.cleanup-ok? (& rep.cleanup)))
                      (match rep.cleanup.remove-stage
                        [(IoFailure) true]
                        [_ false]))])
                "post-cutover fault matches exact expected status/outcome")
              (test.assert-i64-eq
                (dir-entry-count (& out))
                1
                "stage directory removed on post-cutover fault"))))))
    ;; Cleanup close fault after commit.
    (let
      [v
        (make-verified-primary
          (& out)
          "bin"
          "s.bin"
          rooted.RegularFile
          (txn.FileData)
          "cleanup-close-payload"
          txn.accept-all-verifier)]
      [req
        (txn.CommitRequest
          (string.copy "bin")
          (string.copy "target.bin")
          (txn.FileData)
          (txn.CommitFaultCleanupCloseFailure))]
      [rep
        (txn.commit-single-primary!
          v
          (& req)
          txn.accept-all-verifier
          rooted.never-cancelled)]
      (test.assert-true
        (and
          rep.committed
          (txn.commit-current? (& rep))
          (not (txn.commit-fully-clean? (& rep)))
          (match rep.cleanup.stage-close
            [(CloseFailure) true]
            [_ false])
          (string.eq
            (& (read-raw-string (& final-path)))
            "cleanup-close-payload"))
        "cleanup close fault stays committed and reports CloseFailure"))
    (cleanup-test-tree (& root))))

;; 15. Cancellation swept across EVERY single poll boundary of
;;     commit-single-primary!: every pre-cutover cancel preserves prior
;;     authority and cleans stage; every post-cutover cancel stays committed
;;     and preserves the new destination without rollback.
(test
  commit-cancellation-at-every-poll-boundary
  (let
    [root (make-test-root "typelisp-txn-commit-cancel")]
    [out (join-path (& root) "out")]
    [final-path (join-path (& out) "target.bin")]
    [dur : txn.Durability (cfg windows (txn.FileData) (txn.Namespace))]
    [total-polls : i64 0]
    [saw-pre-cancel : bool false]
    [saw-post-cancel : bool false]
    (make-dir-checked (& out))
    (write-raw-file (& final-path) "prior-v0")
    ;; Measure total cancel polls on an uncancelled commit.
    (let
      [v
        (make-verified-primary
          (& out)
          "bin"
          "s.bin"
          rooted.RegularFile
          (cfg windows (txn.FileData) (txn.Namespace))
          "measured-v1"
          txn.accept-all-verifier)]
      [req (txn.default-commit-request "bin" "target.bin" dur)]
      (set! test-poll-count 0)
      (set! test-trigger-poll 0)
      (let
        [rep
          (txn.commit-single-primary!
            v
            (& req)
            txn.accept-all-verifier
            cancel-on-nth-poll)]
        (test.assert-true (txn.commit-fully-clean? (& rep)) "measure commit ok")
        (set! total-polls test-poll-count)))
    (test.assert-true
      (>= total-polls 8)
      "commit-single-primary! polls across pre-cutover and post-cutover steps")
    (for [k (iterator.range 1 (+ total-polls 1))]
      (write-raw-file (& final-path) "prior-v0")
      (let
        [v
          (make-verified-primary
            (& out)
            "bin"
            "s.bin"
            rooted.RegularFile
            (cfg windows (txn.FileData) (txn.Namespace))
            "new-v1"
            txn.accept-all-verifier)]
        [req
          (txn.default-commit-request
            "bin"
            "target.bin"
            (cfg windows (txn.FileData) (txn.Namespace)))]
        (set! test-poll-count 0)
        (set! test-trigger-poll k)
        (let
          [rep
            (txn.commit-single-primary!
              v
              (& req)
              txn.accept-all-verifier
              cancel-on-nth-poll)]
          (test.assert-true
            (txn.cleanup-ok? (& rep.cleanup))
            "cancel boundary cleans stage")
          (test.assert-i64-eq
            (dir-entry-count (& out))
            1
            "no stage dir leaked on cancel")
          (if rep.committed
            (begin
              (set! saw-post-cancel true)
              (test.assert-true
                (and
                  (rooted.ok? rep.rename-operation)
                  (match rep.primary
                    [(Cancelled) true]
                    [_ false])
                  (match rep.status
                    [(or (CommittedSelectedVerifyFailed)
                         (CommittedCurrentVerifyFailed)
                         (CommittedDurabilityFailed))
                      true]
                    [_ false]))
                "post-cutover cancel reports committed cancelled verification/durability")
              (test.assert-true
                (string.eq (& (read-raw-string (& final-path))) "new-v1")
                "post-cutover cancel NEVER rolls back or deletes destination"))
            (begin
              (set! saw-pre-cancel true)
              (test.assert-true
                (and
                  (match rep.status
                    [(CommitPreFailure) true]
                    [_ false])
                  (match rep.primary
                    [(Cancelled) true]
                    [_ false]))
                "pre-cutover cancel reports CommitPreFailure(Cancelled)")
              (test.assert-true
                (string.eq (& (read-raw-string (& final-path))) "prior-v0")
                "pre-cutover cancel preserves prior destination"))))))
    (set! test-trigger-poll 0)
    (test.assert-true
      (and saw-pre-cancel saw-post-cancel)
      "sweep covered both pre-cutover and post-cutover cancel boundaries")
    (cleanup-test-tree (& root))))

;; Globals for deterministic post-cutover writer interleaving and symlink swap.
(define test-interleave-armed : bool
  false)
(define test-interleave-done : bool
  false)
(define test-interleave-out : String
  "")
(define test-interleave-final : String
  "")
(define test-interleave-trigger-payload : String
  "")
(define test-interleave-second-payload : String
  "")
(define test-interleave-symlink-target : String
  "")
(define test-interleave-mode : i64
  0)

(define (interleave-replace-primary-file!
  [out-dir : (& str)]
  [final-name : (& str)]
  [payload : (& str)]) : unit
  (with
    ([parent
        (rooted.open-root out-dir rooted.never-cancelled)
        rooted.drop-directory])
    (let
      [pstatus : rooted.Status (rooted.directory-status (& parent))]
      (unless
        (rooted.ok? pstatus.operation)
        (io.panic "interleaved writer open-root failed"))
      (let
        [tmp-name : String ".tl-interleave-second.tmp"]
        [raw (byte_buf.str-as-bytes payload)]
        (with
          ([f
              (rooted.create-file
                (& parent)
                (& tmp-name)
                rooted.never-cancelled)
              rooted.drop-file])
          (let
            [fstatus : rooted.Status (rooted.file-status (& f))]
            (unless
              (rooted.ok? fstatus.operation)
              (io.panic "interleaved writer create-file failed"))
            (let
              [fin : rooted.Finished
                (rooted.finish!
                  (&mut f)
                  raw
                  (byte_buf.bytes-length raw)
                  rooted.RegularFile
                  true
                  rooted.never-cancelled)]
              (unless
                (rooted.finished? fin)
                (io.panic "interleaved writer finish! failed")))))
        (let
          [rep : rooted.Mutation
            (rooted.replace-entry!
              (& parent)
              (& tmp-name)
              (& parent)
              final-name
              rooted.never-cancelled)]
          (unless
            (and
              (rooted.ok? rep.operation)
              (or
                (rooted.ok? rep.close)
                (match rep.close
                  [(Closed) true]
                  [_ false])))
            (io.panic "interleaved writer replace-entry! failed"))))
      (unless
        (rooted.ok? (rooted.close-directory! (&mut parent)))
        (io.panic "interleaved writer close-directory! failed")))))

(define (post-cutover-interleave-hook) : bool
  (when
    (and test-interleave-armed (not test-interleave-done))
    (let
      [final-path (join-path (& test-interleave-out) (& test-interleave-final))]
      (when
        (and
          (entry-exists? (& final-path))
          (string.eq
            (& (read-raw-string (& final-path)))
            (& test-interleave-trigger-payload)))
        (set! test-interleave-done true)
        (cond
          [(= test-interleave-mode 1)
            ;; Atomically replace final-name with a distinct physical file
            ;; right after the first writer's rename succeeded. Avoid calling
            ;; `begin-stage` (`fill-random!`) inside this cancel callback so
            ;; Windows `BCryptGenRandom` `CFunc` dispatch stays out of the
            ;; callback arena-escape graph in `--combined` test chunks.
            (interleave-replace-primary-file!
              (& test-interleave-out)
              (& test-interleave-final)
              (& test-interleave-second-payload))]
          [(= test-interleave-mode 2)
            ;; Replace final-name with a pre-created symlink to outside sentinel
            ;; post-cutover (Linux). Avoid raw `(syscall ...)` inside this cancel
            ;; callback so `--combined` arena-escape analysis never treats it as
            ;; an unconstrained indirect call.
            (cfg
              (not windows)
              (when
                (!=
                  (fs.rename-status
                    (& test-interleave-symlink-target)
                    (& final-path))
                  0)
                (io.panic "post-cutover symlink swap failed"))
              unit)]
          [else unit]))))
  false)

;; 16. Deterministic equal-content convergence (`CommittedCurrent` with
;;     `same-physical-identity == false, equal-binding == true`) and
;;     different-content supersession (`CommittedThenSuperseded`).
(test
  commit-deterministic-equal-and-different-writer-interleaving
  (let
    [root (make-test-root "typelisp-txn-commit-interleave")]
    [out (join-path (& root) "out")]
    [final-path (join-path (& out) "app.bin")]
    (make-dir-checked (& out))
    (write-raw-file (& final-path) "prior-v0")
    ;; Case A: Different concurrent writer supersedes Writer A right after A's rename.
    (let
      [v1
        (make-verified-primary
          (& out)
          "primary"
          "first.bin"
          rooted.RegularFile
          (txn.FileData)
          "writer-A-payload"
          length-tag-verifier)]
      [req (txn.default-commit-request "primary" "app.bin" (txn.FileData))]
      (set! test-interleave-out (string.copy (& out)))
      (set! test-interleave-final (string.copy "app.bin"))
      (set! test-interleave-trigger-payload (string.copy "writer-A-payload"))
      (set!
        test-interleave-second-payload
        (string.copy "writer-B-different-longer-payload"))
      (set! test-interleave-mode 1)
      (set! test-interleave-done false)
      (set! test-interleave-armed true)
      (let
        [rep
          (txn.commit-single-primary!
            v1
            (& req)
            length-tag-verifier
            post-cutover-interleave-hook)]
        (set! test-interleave-armed false)
        (test.assert-true test-interleave-done "different writer interleaved")
        (test.assert-true rep.committed "A stayed committed")
        (test.assert-true
          (txn.commit-superseded? (& rep))
          "A classified as CommittedThenSuperseded")
        (test.assert-true
          (and
            rep.superseded
            (txn.commit-fully-clean? (& rep))
            rep.observed-current.present
            (not rep.observed-current.same-physical-identity)
            (not rep.observed-current.equal-binding)
            (= rep.observed-current.length 33)
            (= rep.observed-current.verifier-tag 33))
          "A observed B's distinct complete artifact")
        (test.assert-true
          (string.eq
            (& (read-raw-string (& final-path)))
            "writer-B-different-longer-payload")
          "A never deleted or rolled back B's winning artifact")))
    (test.assert-i64-eq (dir-entry-count (& out)) 1 "no stages left after A/B")
    ;; Case B: Equal concurrent writer commits identical bytes on a different
    ;; physical object right after Writer A's rename -> converges to CommittedCurrent!
    (write-raw-file (& final-path) "prior-v0")
    (let
      [v1
        (make-verified-primary
          (& out)
          "primary"
          "first.bin"
          rooted.RegularFile
          (txn.FileData)
          "identical-shared-bytes"
          length-tag-verifier)]
      [req (txn.default-commit-request "primary" "app.bin" (txn.FileData))]
      (set! test-interleave-out (string.copy (& out)))
      (set! test-interleave-final (string.copy "app.bin"))
      (set!
        test-interleave-trigger-payload
        (string.copy "identical-shared-bytes"))
      (set!
        test-interleave-second-payload
        (string.copy "identical-shared-bytes"))
      (set! test-interleave-mode 1)
      (set! test-interleave-done false)
      (set! test-interleave-armed true)
      (let
        [rep
          (txn.commit-single-primary!
            v1
            (& req)
            length-tag-verifier
            post-cutover-interleave-hook)]
        (set! test-interleave-armed false)
        (test.assert-true test-interleave-done "equal writer interleaved")
        (test.assert-true rep.committed "equal A committed")
        (test.assert-true
          (txn.commit-current? (& rep))
          "equal concurrent writers converge to CommittedCurrent")
        (test.assert-true
          (and
            (not rep.superseded)
            (txn.commit-fully-clean? (& rep))
            rep.observed-current.present
            (not rep.observed-current.same-physical-identity)
            rep.observed-current.equal-binding
            (= rep.observed-current.length 22))
          "equal convergence distinguishes physical identity from semantic binding")
        (test.assert-true
          (string.eq
            (& (read-raw-string (& final-path)))
            "identical-shared-bytes")
          "equal bytes intact on disk")))
    (test.assert-i64-eq (dir-entry-count (& out)) 1 "all stages cleaned")
    (cleanup-test-tree (& root))))

;; Diagnostic formatters for concurrent cutover failures.
(define (rooted-outcome-name [outcome : (& rooted.Outcome)]) : String
  (match outcome
    [(Ok) (string.copy "Ok")]
    [(InvalidComponent) (string.copy "InvalidComponent")]
    [(InvalidUtf8 off)
      (cat.str-cat (string.copy "InvalidUtf8(") (string.int->string off) ")")]
    [(NameTooLong) (string.copy "NameTooLong")]
    [(NotFound) (string.copy "NotFound")]
    [(AlreadyExists) (string.copy "AlreadyExists")]
    [(UnsafeResolution) (string.copy "UnsafeResolution")]
    [(WrongKind) (string.copy "WrongKind")]
    [(PermissionDenied) (string.copy "PermissionDenied")]
    [(Unsupported) (string.copy "Unsupported")]
    [(IoFailure) (string.copy "IoFailure")]
    [(Cancelled) (string.copy "Cancelled")]
    [(LengthMismatch) (string.copy "LengthMismatch")]
    [(WriteFailure) (string.copy "WriteFailure")]
    [(ModeFailure) (string.copy "ModeFailure")]
    [(FlushFailure) (string.copy "FlushFailure")]
    [(CloseFailure) (string.copy "CloseFailure")]
    [(Closed) (string.copy "Closed")]
    [(SharingViolation) (string.copy "SharingViolation")]
    [(ReadOnly) (string.copy "ReadOnly")]
    [(CrossDevice) (string.copy "CrossDevice")]))

(define (commit-status-name [status : (& txn.CommitStatus)]) : String
  (match status
    [(CommitInvalidStage) (string.copy "CommitInvalidStage")]
    [(CommitPreFailure) (string.copy "CommitPreFailure")]
    [(CommittedCurrent) (string.copy "CommittedCurrent")]
    [(CommittedThenSuperseded) (string.copy "CommittedThenSuperseded")]
    [(CommittedDurabilityFailed) (string.copy "CommittedDurabilityFailed")]
    [(CommittedSelectedVerifyFailed)
      (string.copy "CommittedSelectedVerifyFailed")]
    [(CommittedCurrentVerifyFailed)
      (string.copy "CommittedCurrentVerifyFailed")]))

(define (stage-failure-name [kind : (& txn.StageFailureKind)]) : String
  (match kind
    [(Ok) (string.copy "Ok")]
    [(Cancelled) (string.copy "Cancelled")]
    [(SizeOverflow) (string.copy "SizeOverflow")]
    [(ZeroProgress) (string.copy "ZeroProgress")]
    [(ShortInput) (string.copy "ShortInput")]
    [(InputChanged) (string.copy "InputChanged")]
    [(ModeMismatch) (string.copy "ModeMismatch")]
    [(LinkCountMismatch) (string.copy "LinkCountMismatch")]
    [(LengthMismatch) (string.copy "LengthMismatch")]
    [(DigestMismatch) (string.copy "DigestMismatch")]
    [(DigestError) (string.copy "DigestError")]
    [(VerifierRejected code)
      (cat.str-cat
        (string.copy "VerifierRejected(")
        (string.int->string code)
        ")")]
    [(SelectedIdentityMismatch) (string.copy "SelectedIdentityMismatch")]
    [(DurabilityNotSatisfied) (string.copy "DurabilityNotSatisfied")]
    [(UnsupportedDurability) (string.copy "UnsupportedDurability")]
    [(RootedError out)
      (cat.str-cat
        (string.copy "RootedError(")
        (rooted-outcome-name (& out))
        ")")]
    [_ (string.copy "OtherStageFailure")]))

(define (format-commit-failure [rep : (& txn.CommitReport)]) : String
  (cat.str-cat
    (string.copy "status=")
    (commit-status-name (& rep.status))
    " primary="
    (stage-failure-name (& rep.primary))
    " rename="
    (rooted-outcome-name (& rep.rename-operation))
    "/"
    (rooted-outcome-name (& rep.rename-close))
    " selected="
    (stage-failure-name (& rep.selected-verify))
    " current="
    (stage-failure-name (& rep.current-verify))
    "/"
    (rooted-outcome-name (& rep.current-close))
    " durability="
    (rooted-outcome-name (& rep.durability-outcome))
    " cleanup=("
    (if (txn.cleanup-ok? (& rep.cleanup))
      "ok"
      "FAIL")
    " writers="
    (rooted-outcome-name (& rep.cleanup.writer-close))
    " readers="
    (rooted-outcome-name (& rep.cleanup.readers-close))
    " id="
    (rooted-outcome-name (& rep.cleanup.stage-identity))
    "/"
    (rooted-outcome-name (& rep.cleanup.stage-identity-close))
    " unlink="
    (rooted-outcome-name (& rep.cleanup.unlink-components))
    " rmdir="
    (rooted-outcome-name (& rep.cleanup.remove-stage))
    "/"
    (rooted-outcome-name (& rep.cleanup.remove-stage-close))
    " stage-close="
    (rooted-outcome-name (& rep.cleanup.stage-close))
    " parent-close="
    (rooted-outcome-name (& rep.cleanup.parent-close))
    ")"))

;; Globals & workers for real OS-thread concurrent writer tests.
(define test-conc-out : String
  "")
(define test-conc-equal-mode : bool
  true)

(define (concurrent-writer-worker [worker-id : i64]) : i64
  (let
    [out : String (string.copy (& test-conc-out))]
    [payload : String
      (if test-conc-equal-mode
        (string.copy "concurrent-equal-payload-7615")
        (if (= worker-id 0)
          (string.copy "concurrent-writer-alpha-payload")
          (string.copy "concurrent-writer-beta-different-payload")))]
    (for [iter (iterator.range 0 10)]
      (let
        [v
          (make-verified-primary
            (& out)
            "primary"
            "item.bin"
            rooted.RegularFile
            (txn.FileData)
            (& payload)
            length-tag-verifier)]
        [req (txn.default-commit-request "primary" "shared.bin" (txn.FileData))]
        [rep
          (txn.commit-single-primary!
            v
            (& req)
            length-tag-verifier
            rooted.never-cancelled)]
        (unless
          (txn.commit-fully-clean? (& rep))
          (let
            [detail : String (format-commit-failure (& rep))]
            (io.eprintln
              "concurrent-writer-worker {} iter {} not clean: {}"
              worker-id
              iter
              (& detail)))
          (return 10))
        (if test-conc-equal-mode
          (unless
            (txn.commit-current? (& rep))
            (let
              [detail : String (format-commit-failure (& rep))]
              (io.eprintln
                "concurrent-writer-worker {} iter {} not current: {}"
                worker-id
                iter
                (& detail)))
            (return 11))
          (unless
            (or (txn.commit-current? (& rep)) (txn.commit-superseded? (& rep)))
            (let
              [detail : String (format-commit-failure (& rep))]
              (io.eprintln
                "concurrent-writer-worker {} iter {} bad status: {}"
                worker-id
                iter
                (& detail)))
            (return 12)))))
    0))

(define (concurrent-reader-worker) : i64
  (let
    [final-path (join-path (& test-conc-out) "shared.bin")]
    (for [_i (iterator.range 0 40)]
      (let
        [got : String (read-raw-string (& final-path))]
        (if test-conc-equal-mode
          (unless
            (string.eq (& got) "concurrent-equal-payload-7615")
            (return 21))
          (unless
            (or
              (string.eq (& got) "concurrent-writer-alpha-payload")
              (string.eq (& got) "concurrent-writer-beta-different-payload")
              (string.eq (& got) "concurrent-initial-seed"))
            (return 22)))))
    0))

;; 17. Real multi-threaded concurrent equal and different writers + live reader.
(test
  commit-concurrent-multithreaded-equal-and-different-writers
  (let
    [root (make-test-root "typelisp-txn-commit-conc")]
    [out (join-path (& root) "out")]
    [final-path (join-path (& out) "shared.bin")]
    (make-dir-checked (& out))
    ;; Equal concurrent writers.
    (write-raw-file (& final-path) "concurrent-equal-payload-7615")
    (set! test-conc-out (string.copy (& out)))
    (set! test-conc-equal-mode true)
    (match (unsafe
      (thread.spawn concurrent-writer-worker 0))
      [(ThreadSpawnErr _) (test.assert-true false "spawn eq w0")]
      [(ThreadSpawnOk w0)
        (match (unsafe
          (thread.spawn concurrent-writer-worker 1))
          [(ThreadSpawnErr _) (test.assert-true false "spawn eq w1")]
          [(ThreadSpawnOk w1)
            (let
              [r-rc (concurrent-reader-worker)]
              [rc0
                (match (unsafe
                  (thread.join w0))
                  [(ThreadJoinOk code) code]
                  [(ThreadJoinErr _) -1])]
              [rc1
                (match (unsafe
                  (thread.join w1))
                  [(ThreadJoinOk code) code]
                  [(ThreadJoinErr _) -1])]
              (test.assert-i64-eq rc0 0 "equal writer 0 clean")
              (test.assert-i64-eq rc1 0 "equal writer 1 clean")
              (test.assert-i64-eq r-rc 0 "equal reader saw complete bytes"))])])
    (test.assert-true
      (string.eq
        (& (read-raw-string (& final-path)))
        "concurrent-equal-payload-7615")
      "equal writers converged")
    (test.assert-i64-eq
      (dir-entry-count (& out))
      1
      "equal writers left no stages")
    ;; Different concurrent writers.
    (write-raw-file (& final-path) "concurrent-initial-seed")
    (set! test-conc-equal-mode false)
    (match (unsafe
      (thread.spawn concurrent-writer-worker 0))
      [(ThreadSpawnErr _) (test.assert-true false "spawn diff w0")]
      [(ThreadSpawnOk w0)
        (match (unsafe
          (thread.spawn concurrent-writer-worker 1))
          [(ThreadSpawnErr _) (test.assert-true false "spawn diff w1")]
          [(ThreadSpawnOk w1)
            (let
              [r-rc (concurrent-reader-worker)]
              [rc0
                (match (unsafe
                  (thread.join w0))
                  [(ThreadJoinOk code) code]
                  [(ThreadJoinErr _) -1])]
              [rc1
                (match (unsafe
                  (thread.join w1))
                  [(ThreadJoinOk code) code]
                  [(ThreadJoinErr _) -1])]
              (test.assert-i64-eq rc0 0 "different writer 0 clean")
              (test.assert-i64-eq rc1 0 "different writer 1 clean")
              (test.assert-i64-eq r-rc 0 "different reader saw complete bytes"))])])
    (let
      [final-got (read-raw-string (& final-path))]
      (test.assert-true
        (or
          (string.eq (& final-got) "concurrent-writer-alpha-payload")
          (string.eq (& final-got) "concurrent-writer-beta-different-payload"))
        "last completed different writer won cleanly"))
    (test.assert-i64-eq
      (dir-entry-count (& out))
      1
      "different writers left no stages")
    (cleanup-test-tree (& root))))

;; Globals & workers for tight back-to-back replace-entry! concurrency stress
;; (exercises Windows NTFS FILE_SHARE_DELETE on ReplaceExisting handles with
;; concurrent open-reader and a held destination reader).
(define test-rapid-out : String
  "")
(define test-rapid-count : i64
  32)

(define (rapid-replace-writer-worker [worker-id : i64]) : i64
  (let
    [out : String (string.copy (& test-rapid-out))]
    [stage-name : String
      (cat.str-cat (string.copy "rapid-stage-") (string.int->string worker-id))]
    (with
      ([parent
          (rooted.open-root (& out) rooted.never-cancelled)
          rooted.drop-directory])
      (unless
        (rooted.ok? (rooted.directory-status (& parent)).operation)
        (return 30))
      (with
        ([stage
            (rooted.reopen-directory
              (& parent)
              (& stage-name)
              rooted.never-cancelled)
            rooted.drop-directory])
        (unless
          (rooted.ok? (rooted.directory-status (& stage)).operation)
          (return 31))
        (for [i (iterator.range 0 test-rapid-count)]
          (let
            [src : String
              (cat.str-cat (string.copy "f-") (string.int->string i))]
            [cut : rooted.Mutation
              (rooted.replace-entry!
                (& stage)
                (& src)
                (& parent)
                "rapid-shared.bin"
                rooted.never-cancelled)]
            (unless
              (and
                (rooted.ok? cut.operation)
                (or
                  (rooted.ok? cut.close)
                  (match cut.close
                    [(Closed) true]
                    [_ false])))
              (let
                [op-name : String (rooted-outcome-name (& cut.operation))]
                [cl-name : String (rooted-outcome-name (& cut.close))]
                (io.eprintln
                  "rapid-replace-writer {} iter {} failed: op={} close={}"
                  worker-id
                  i
                  (& op-name)
                  (& cl-name)))
              (return 32))))
        (unless (rooted.ok? (rooted.close-directory! (&mut stage))) (return 33)))
      (unless (rooted.ok? (rooted.close-directory! (&mut parent))) (return 34)))
    0))

(define (rapid-replace-reader-worker) : i64
  (let
    [out : String (string.copy (& test-rapid-out))]
    (with
      ([parent
          (rooted.open-root (& out) rooted.never-cancelled)
          rooted.drop-directory])
      (unless
        (rooted.ok? (rooted.directory-status (& parent)).operation)
        (return 40))
      (for [_i (iterator.range 0 64)]
        (let
          [buf : byte_buf.ByteBuf (byte_buf.from-array (__tl_make-array u8 64))]
          (with
            ([r
                (rooted.open-reader
                  (& parent)
                  "rapid-shared.bin"
                  rooted.continue-read)
                rooted.drop-reader])
            (let
              [st : rooted.Status (rooted.reader-status (& r))]
              (unless
                (rooted.ok? st.operation)
                (let
                  [op-name : String (rooted-outcome-name (& st.operation))]
                  [cl-name : String (rooted-outcome-name (& st.close))]
                  (io.eprintln
                    "rapid-replace-reader open failed: op={} close={}"
                    (& op-name)
                    (& cl-name)))
                (return 41))
              (match (rooted.read-into!
                (&mut r)
                (byte_buf.as-mut-bytes (&mut buf))
                64
                rooted.continue-read)
                [(Ok n)
                  (let
                    [got : String
                      (string.substring (& (byte_buf.to-string buf)) 0 n)]
                    (unless
                      (or
                        (string.eq (& got) "rapid-initial-seed")
                        (string.eq (& got) "rapid-payload-writer-0")
                        (string.eq (& got) "rapid-payload-writer-1-longer"))
                      (return 42)))]
                [(Err why)
                  (let
                    [why-name : String (rooted-outcome-name (& why))]
                    (io.eprintln
                      "rapid-replace-reader read failed: {}"
                      (& why-name)))
                  (return 43)])
              (unless (rooted.ok? (rooted.close-reader! (&mut r))) (return 44))))))
      (unless (rooted.ok? (rooted.close-directory! (&mut parent))) (return 45)))
    0))

;; 17b. Regression test for #13289: tight concurrent replace-entry! bursts with
;;      a held destination reader and concurrent open-reader loop.
(test
  replace-entry-concurrent-share-delete-stress
  (let
    [root (make-test-root "typelisp-txn-rapid-replace")]
    [out (join-path (& root) "out")]
    [final-path (join-path (& out) "rapid-shared.bin")]
    (make-dir-checked (& out))
    (write-raw-file (& final-path) "rapid-initial-seed")
    ;; Pre-stage all files before spawning threads so both writers execute
    ;; tight back-to-back replace-entry! loops with maximal NTFS overlap.
    (for [w (iterator.range 0 2)]
      (let
        [sdir
          (join-path
            (& out)
            (&
              (cat.str-cat (string.copy "rapid-stage-") (string.int->string w))))]
        [payload : String
          (if (= w 0)
            (string.copy "rapid-payload-writer-0")
            (string.copy "rapid-payload-writer-1-longer"))]
        (make-dir-checked (& sdir))
        (for [i (iterator.range 0 test-rapid-count)]
          (write-raw-file
            (&
              (join-path
                (& sdir)
                (& (cat.str-cat (string.copy "f-") (string.int->string i)))))
            (& payload)))))
    (set! test-rapid-out (string.copy (& out)))
    (with
      ([parent
          (rooted.open-root (& out) rooted.never-cancelled)
          rooted.drop-directory])
      (test.assert-true
        (rooted.ok? (rooted.directory-status (& parent)).operation)
        "rapid stress open-root")
      ;; Hold a destination reader open across the entire concurrent burst.
      (with
        ([held
            (rooted.open-reader
              (& parent)
              "rapid-shared.bin"
              rooted.continue-read)
            rooted.drop-reader])
        (test.assert-true
          (rooted.ok? (rooted.reader-status (& held)).operation)
          "rapid stress held reader")
        (match (unsafe
          (thread.spawn rapid-replace-writer-worker 0))
          [(ThreadSpawnErr _) (test.assert-true false "spawn rapid w0")]
          [(ThreadSpawnOk w0)
            (match (unsafe
              (thread.spawn rapid-replace-writer-worker 1))
              [(ThreadSpawnErr _) (test.assert-true false "spawn rapid w1")]
              [(ThreadSpawnOk w1)
                (let
                  [r-rc (rapid-replace-reader-worker)]
                  [rc0
                    (match (unsafe
                      (thread.join w0))
                      [(ThreadJoinOk code) code]
                      [(ThreadJoinErr _) -1])]
                  [rc1
                    (match (unsafe
                      (thread.join w1))
                      [(ThreadJoinOk code) code]
                      [(ThreadJoinErr _) -1])]
                  (test.assert-i64-eq rc0 0 "rapid writer 0 clean")
                  (test.assert-i64-eq rc1 0 "rapid writer 1 clean")
                  (test.assert-i64-eq r-rc 0 "rapid reader clean"))])])
        ;; The held reader must still read the original unlinked payload cleanly.
        (let
          [buf : byte_buf.ByteBuf (byte_buf.from-array (__tl_make-array u8 64))]
          (match (rooted.read-into!
            (&mut held)
            (byte_buf.as-mut-bytes (&mut buf))
            64
            rooted.continue-read)
            [(Ok n)
              (test.assert-true
                (string.eq
                  (& (string.substring (& (byte_buf.to-string buf)) 0 n))
                  "rapid-initial-seed")
                "held reader preserved initial bytes")]
            [(Err _) (test.assert-true false "held reader read ok")]))
        (test.assert-true
          (rooted.ok? (rooted.close-reader! (&mut held)))
          "held reader close ok"))
      (test.assert-true
        (rooted.ok? (rooted.close-directory! (&mut parent)))
        "rapid stress close parent"))
    (let
      [final-got (read-raw-string (& final-path))]
      (test.assert-true
        (or
          (string.eq (& final-got) "rapid-payload-writer-0")
          (string.eq (& final-got) "rapid-payload-writer-1-longer"))
        "rapid stress left complete winning payload"))
    (cleanup-test-tree (& root))))

;; 18. Final symlink replacement without traversal, post-cutover symlink
;;     substitution detection, ancestor replacement, permission failure, and
;;     outside sentinel preservation.
(test
  commit-symlink-ancestor-permission-and-outside-sentinel
  (let
    [root (make-test-root "typelisp-txn-commit-adv")]
    [out (join-path (& root) "out")]
    [outside (join-path (& root) "outside")]
    [sentinel (join-path (& outside) "sentinel.txt")]
    (make-dir-checked (& out))
    (make-dir-checked (& outside))
    (write-raw-file (& sentinel) "OUTSIDE-SENTINEL-IMMUTABLE")
    ;; A. Linux: destination is a symlink to outside sentinel -> replace-entry!
    ;;    replaces the symlink entry itself and NEVER writes through to sentinel.
    (cfg
      (not windows)
      (begin
        (let
          [sym-dest (join-path (& out) "target.bin")]
          (test.assert-i64-eq
            (linux-symlink-status (& sentinel) (& sym-dest))
            0
            "create destination symlink")
          (let
            [v
              (make-verified-primary
                (& out)
                "primary"
                "s.bin"
                rooted.RegularFile
                (txn.Namespace)
                "replaced-symlink-entry"
                txn.accept-all-verifier)]
            [req
              (txn.default-commit-request
                "primary"
                "target.bin"
                (txn.Namespace))]
            [rep
              (txn.commit-single-primary!
                v
                (& req)
                txn.accept-all-verifier
                rooted.never-cancelled)]
            (test.assert-true
              (txn.commit-current? (& rep))
              "replacing symlink succeeds as CommittedCurrent")
            (test.assert-true
              (txn.commit-fully-clean? (& rep))
              "replacing symlink fully clean")
            (test.assert-i64-eq
              (fs.file-kind-status-no-follow (& sym-dest))
              fs.fs-file-kind-regular-code
              "destination is now a physical regular file, not a symlink")
            (test.assert-true
              (string.eq
                (& (read-raw-string (& sym-dest)))
                "replaced-symlink-entry")
              "destination has new bytes")
            (test.assert-true
              (string.eq
                (& (read-raw-string (& sentinel)))
                "OUTSIDE-SENTINEL-IMMUTABLE")
              "outside sentinel completely untouched")))
        ;; B. Post-cutover symlink substitution detected without following link.
        (let
          [pre-sym (join-path (& root) "post-cutover-sym-swap")]
          (test.assert-i64-eq
            (linux-symlink-status (& sentinel) (& pre-sym))
            0
            "pre-create post-cutover replacement symlink")
          (let
            [v
              (make-verified-primary
                (& out)
                "primary"
                "s2.bin"
                rooted.RegularFile
                (txn.FileData)
                "before-post-symlink"
                txn.accept-all-verifier)]
            [req
              (txn.default-commit-request "primary" "target.bin" (txn.FileData))]
            (set! test-interleave-out (string.copy (& out)))
            (set! test-interleave-final (string.copy "target.bin"))
            (set!
              test-interleave-trigger-payload
              (string.copy "before-post-symlink"))
            (set! test-interleave-symlink-target (string.copy (& pre-sym)))
            (set! test-interleave-mode 2)
            (set! test-interleave-done false)
            (set! test-interleave-armed true)
            (let
              [rep
                (txn.commit-single-primary!
                  v
                  (& req)
                  txn.accept-all-verifier
                  post-cutover-interleave-hook)]
              (set! test-interleave-armed false)
              (test.assert-true
                (and
                  test-interleave-done
                  rep.committed
                  (match rep.status
                    [(CommittedCurrentVerifyFailed) true]
                    [_ false])
                  (match rep.current-verify
                    [(RootedError (UnsafeResolution)) true]
                    [_ false])
                  (txn.cleanup-ok? (& rep.cleanup)))
                "post-cutover symlink substitution refused with UnsafeResolution"))
            (let
              [_
                (fs.try-remove-file-if-exists
                  (& (join-path (& out) "target.bin")))]
              unit)))
        ;; C. Permission failure on read-only parent directory fails pre-cutover.
        (let
          [perm-dir (join-path (& root) "perm-out")]
          [perm-final (join-path (& perm-dir) "auth.bin")]
          (make-dir-checked (& perm-dir))
          (write-raw-file (& perm-final) "prior-perm-ok")
          (let
            [v
              (make-verified-primary
                (& perm-dir)
                "primary"
                "p.bin"
                rooted.RegularFile
                (txn.FileData)
                "blocked-by-perm"
                txn.accept-all-verifier)]
            (test.assert-i64-eq
              (linux-chmod-status (& perm-dir) 365)
              0
              "chmod parent 0555")
            (let
              [req
                (txn.default-commit-request "primary" "auth.bin" (txn.FileData))]
              [rep
                (txn.commit-single-primary!
                  v
                  (& req)
                  txn.accept-all-verifier
                  rooted.never-cancelled)]
              (test.assert-i64-eq
                (linux-chmod-status (& perm-dir) 493)
                0
                "restore parent 0755")
              (test.assert-true
                (and
                  (not rep.committed)
                  (match rep.status
                    [(CommitPreFailure) true]
                    [_ false])
                  (match rep.rename-operation
                    [(PermissionDenied) true]
                    [_ false]))
                "read-only parent fails pre-cutover with PermissionDenied")
              (test.assert-true
                (string.eq (& (read-raw-string (& perm-final))) "prior-perm-ok")
                "prior destination intact after PermissionDenied")))
          (cleanup-test-tree (& perm-dir))))
      unit)
    ;; D. Ancestor replacement (Linux & Windows): rename `anc-out` -> `anc-moved`
    ;;    after verify, put fake replacement dir at `anc-out`; cutover follows
    ;;    the retained handle (`anc-moved`) and never touches fake `anc-out`.
    (let
      [anc-out (join-path (& root) "anc-out")]
      [anc-moved (join-path (& root) "anc-moved")]
      (make-dir-checked (& anc-out))
      (write-raw-file (& (join-path (& anc-out) "final.bin")) "old-in-retained")
      (let
        [v
          (make-verified-primary
            (& anc-out)
            "primary"
            "p.bin"
            rooted.RegularFile
            (txn.FileData)
            "new-in-retained"
            txn.accept-all-verifier)]
        [moved-rc : i64 (fs.rename-status (& anc-out) (& anc-moved))]
        (cfg
          (not windows)
          (test.assert-i64-eq moved-rc 0 "linux ancestor rename")
          unit)
        (if (= moved-rc 0)
          (begin
            (make-dir-checked (& anc-out))
            (write-raw-file
              (& (join-path (& anc-out) "final.bin"))
              "fake-ancestor-sentinel")
            (let
              [req
                (txn.default-commit-request
                  "primary"
                  "final.bin"
                  (txn.FileData))]
              [rep
                (txn.commit-single-primary!
                  v
                  (& req)
                  txn.accept-all-verifier
                  rooted.never-cancelled)]
              (test.assert-true
                (and
                  (txn.commit-current? (& rep))
                  (txn.commit-fully-clean? (& rep)))
                "cutover through retained parent succeeds across ancestor rename")
              (test.assert-true
                (string.eq
                  (&
                    (read-raw-string (& (join-path (& anc-moved) "final.bin"))))
                  "new-in-retained")
                "retained parent received new artifact")
              (test.assert-true
                (string.eq
                  (& (read-raw-string (& (join-path (& anc-out) "final.bin"))))
                  "fake-ancestor-sentinel")
                "replacement ancestor directory completely untouched")))
          (let
            [req
              (txn.default-commit-request "primary" "final.bin" (txn.FileData))]
            [rep
              (txn.commit-single-primary!
                v
                (& req)
                txn.accept-all-verifier
                rooted.never-cancelled)]
            (test.assert-true
              (and
                (txn.commit-current? (& rep))
                (txn.commit-fully-clean? (& rep)))
              "cutover through retained parent succeeds when OS refuses ancestor rename")))))
    (test.assert-true
      (string.eq
        (& (read-raw-string (& sentinel)))
        "OUTSIDE-SENTINEL-IMMUTABLE")
      "outside sentinel preserved across all adversarial cases")
    (cleanup-test-tree (& root))))

(cfg
  (not windows)
  (define (linux-fork) : i64
    (unsafe
      (syscall 57))))

(cfg
  (not windows)
  (define (linux-kill-self-sigkill) : unit
    (let
      [pid : i64
        (unsafe
          (syscall 39))]
      [_ : i64
        (unsafe
          (syscall 62 pid 9))]
      unit)))

(cfg
  (not windows)
  (define (linux-kill-pid-sigkill [pid : i64]) : unit
    (let
      [_ : i64
        (unsafe
          (syscall 62 pid 9))]
      unit)))

(cfg
  (not windows)
  (define (linux-waitpid-status [pid : i64]) : i64
    (let
      [status : i32 (cast 0 : i32)]
      [_ : i64
        (unsafe
          (syscall 61 pid (cast (ptr->int (ptr-addr-of status)) : i64) 0 0))]
      (cast status : i64))))

(define test-death-out : String
  "")
(define test-death-final : String
  "")
(define test-death-trigger : String
  "")
(define test-death-ready : String
  "")

;; Signal readiness via a regular file and pause until parent sends SIGKILL,
;; avoiding raw `(syscall ...)` inside this `(-> bool)` cancel callback so
;; `--combined` arena-escape analysis never treats it as an unconstrained
;; indirect call.
(define (kill-self-after-cutover-hook) : bool
  (let
    [final-path (join-path (& test-death-out) (& test-death-final))]
    (when
      (and
        (entry-exists? (& final-path))
        (string.eq (& (read-raw-string (& final-path))) (& test-death-trigger)))
      (write-raw-file (& test-death-ready) "ready")
      (while true
        (let
          [_ (time.sleep-ms 1)]
          unit))))
  false)

;; 19. Process-death visibility: sudden child process termination (SIGKILL on
;;     Linux) before cutover leaves exact complete old artifact; sudden death
;;     immediately after cutover leaves exact complete new artifact.
(test
  commit-process-death-visibility
  (let
    [root (make-test-root "typelisp-txn-commit-death")]
    [out (join-path (& root) "out")]
    [final-path (join-path (& out) "prod.bin")]
    (make-dir-checked (& out))
    (write-raw-file (& final-path) "complete-old-v1-artifact")
    (cfg
      (not windows)
      (begin
        ;; Child 1: SIGKILL right before commit-single-primary!.
        (let
          [pid1 : i64 (linux-fork)]
          (if (= pid1 0)
            (begin
              (let
                [_v
                  (make-verified-primary
                    (& out)
                    "primary"
                    "p.bin"
                    rooted.RegularFile
                    (txn.FileData)
                    "complete-new-v2-artifact"
                    txn.accept-all-verifier)]
                (linux-kill-self-sigkill)
                (txn.abort-verified! _v))
              unit)
            (begin
              (let
                [st1 : i64 (linux-waitpid-status pid1)]
                (test.assert-i64-eq
                  (bit-and st1 127)
                  9
                  "child1 died by SIGKILL"))
              (test.assert-true
                (string.eq
                  (& (read-raw-string (& final-path)))
                  "complete-old-v1-artifact")
                "pre-cutover SIGKILL leaves complete old artifact authoritative"))))
        ;; Child 2: SIGKILL immediately after replace-entry! succeeds (before
        ;; post-commit verification, flush, and cleanup).
        (let
          [ready-path (join-path (& root) "child2-cutover-ready")]
          (set! test-death-out (string.copy (& out)))
          (set! test-death-final (string.copy "prod.bin"))
          (set! test-death-trigger (string.copy "complete-new-v2-artifact"))
          (set! test-death-ready (string.copy (& ready-path)))
          (let
            [pid2 : i64 (linux-fork)]
            (if (= pid2 0)
              (begin
                (let
                  [v2
                    (make-verified-primary
                      (& out)
                      "primary"
                      "p.bin"
                      rooted.RegularFile
                      (txn.Namespace)
                      "complete-new-v2-artifact"
                      txn.accept-all-verifier)]
                  [req
                    (txn.default-commit-request
                      "primary"
                      "prod.bin"
                      (txn.Namespace))]
                  [_rep
                    (txn.commit-single-primary!
                      v2
                      (& req)
                      txn.accept-all-verifier
                      kill-self-after-cutover-hook)]
                  unit))
              (begin
                (let
                  [waited : i64 0]
                  (while (and
                    (< waited 10000)
                    (not (entry-exists? (& ready-path))))
                    (let
                      [_ (time.sleep-ms 1)]
                      unit)
                    (+= waited 1)))
                (test.assert-true
                  (entry-exists? (& ready-path))
                  "child2 reached post-cutover hook before SIGKILL")
                (linux-kill-pid-sigkill pid2)
                (let
                  [st2 : i64 (linux-waitpid-status pid2)]
                  (test.assert-i64-eq
                    (bit-and st2 127)
                    9
                    "child2 died by SIGKILL"))
                (test.assert-true
                  (string.eq
                    (& (read-raw-string (& final-path)))
                    "complete-new-v2-artifact")
                  "post-cutover SIGKILL leaves complete new artifact authoritative"))))))
      ;; Windows: abrupt pre-cutover drop preserves complete old artifact, and
      ;; live cutover publishes complete new artifact with no partial window.
      (begin
        (with
          ([v1
              (make-verified-primary
                (& out)
                "primary"
                "p.bin"
                rooted.RegularFile
                (txn.FileData)
                "complete-new-v2-artifact"
                txn.accept-all-verifier)
              txn.drop-verified-stage])
          (test.assert-i64-eq (txn.verified-component-count (& v1)) 1 "staged"))
        (test.assert-true
          (string.eq
            (& (read-raw-string (& final-path)))
            "complete-old-v1-artifact")
          "abrupt drop before cutover leaves complete old artifact")
        (let
          [v2
            (make-verified-primary
              (& out)
              "primary"
              "p.bin"
              rooted.RegularFile
              (txn.FileData)
              "complete-new-v2-artifact"
              txn.accept-all-verifier)]
          [req (txn.default-commit-request "primary" "prod.bin" (txn.FileData))]
          [rep
            (txn.commit-single-primary!
              v2
              (& req)
              txn.accept-all-verifier
              rooted.never-cancelled)]
          (test.assert-true (txn.commit-fully-clean? (& rep)) "v2 clean")
          (test.assert-true
            (string.eq
              (& (read-raw-string (& final-path)))
              "complete-new-v2-artifact")
            "cutover publishes complete new artifact"))))
    (cleanup-test-tree (& root))))

;; ============================================================================
;; #7616 Tests: Immutable Support-Generation Publication & Canonical Record
;; ============================================================================
;; Build a verified 2-component support stage (`exec` + `meta`) with caller
;; durability, modes, and payloads.
(define (make-verified-two-support
  [out-dir : (& str)]
  [durability : txn.Durability]
  [exec-payload : (& str)]
  [meta-payload : (& str)]
  [stage-cfg : (& txn.StageConfig)]
  [comp-verify
    : (-> (& vi txn.VerifierInput) (&mut rd rooted.Reader) txn.VerifierDecision)]) : txn.VerifiedStage
  (let
    [specs : (__tl_dyn-array txn.ComponentSpec)
      (__tl_make-array txn.ComponentSpec 2)]
    (set!
      (array-ref specs 0)
      (one-spec
        "exec"
        "tool.bin"
        rooted.ExecutableFile
        (match durability
          [(Visible) (txn.Visible)]
          [(FileData) (txn.FileData)]
          [(Namespace) (txn.Namespace)])
        101))
    (set!
      (array-ref specs 1)
      (one-spec
        "meta"
        "info.dat"
        rooted.RegularFile
        (match durability
          [(Visible) (txn.Visible)]
          [(FileData) (txn.FileData)]
          [(Namespace) (txn.Namespace)])
        202))
    (match (txn.make-plan (& specs))
      [(PlanErr _ _) (io.panic "make-verified-two-support plan failed")]
      [(PlanOk plan)
        (match (txn.begin-stage
          out-dir
          stage-cfg
          (& plan)
          rooted.never-cancelled)
          [(BeginStageErr _)
            (io.panic "make-verified-two-support begin failed")]
          [(BeginStageOk begun)
            (match (txn.begin-populating begun rooted.never-cancelled)
              [(PopulatingErr _)
                (io.panic "make-verified-two-support populate failed")]
              [(PopulatingOk pop0)
                (let
                  [pop : txn.PopulatingStage pop0]
                  (unless
                    (txn.report-ok?
                      (&
                        (txn.open-component-writer!
                          (&mut pop)
                          "exec"
                          rooted.never-cancelled)))
                    (io.panic "open exec failed"))
                  (unless
                    (txn.report-ok?
                      (&
                        (txn.write-component-chunk!
                          (&mut pop)
                          (byte_buf.str-as-bytes exec-payload)
                          rooted.never-cancelled)))
                    (io.panic "write exec failed"))
                  (unless
                    (txn.report-ok?
                      (&
                        (txn.finish-component-write!
                          (&mut pop)
                          rooted.never-cancelled)))
                    (io.panic "finish exec failed"))
                  (unless
                    (txn.report-ok?
                      (&
                        (txn.open-component-writer!
                          (&mut pop)
                          "meta"
                          rooted.never-cancelled)))
                    (io.panic "open meta failed"))
                  (unless
                    (txn.report-ok?
                      (&
                        (txn.write-component-chunk!
                          (&mut pop)
                          (byte_buf.str-as-bytes meta-payload)
                          rooted.never-cancelled)))
                    (io.panic "write meta failed"))
                  (unless
                    (txn.report-ok?
                      (&
                        (txn.finish-component-write!
                          (&mut pop)
                          rooted.never-cancelled)))
                    (io.panic "finish meta failed"))
                  (match (txn.seal-stage pop rooted.never-cancelled)
                    [(SealStageErr _)
                      (io.panic "make-verified-two-support seal failed")]
                    [(SealStageOk sealed)
                      (match (txn.verify-stage
                        sealed
                        comp-verify
                        rooted.never-cancelled)
                        [(VerifyStageErr _)
                          (io.panic "make-verified-two-support verify failed")]
                        [(VerifyStageOk verified) verified])]))])])])))

;; Cross-artifact verifier that opens every declared support file relative to
;; `dir` and verifies that `meta` starts with 'M' and `exec` starts with "ELF!".
(define (test-cross-verifier
  [input : (& txn.CrossVerifyInput)]
  [dir : (& rooted.Directory)]) : txn.VerifierDecision
  (let
    [n : i64 (array-length input.bindings)]
    (when (!= n 2) (return (txn.VerifierReject 71)))
    (for [i (iterator.range 0 n)]
      (let
        [b (& (array-ref input.bindings i))]
        [fname (& (array-ref input.names i))]
        (with
          ([rd
              (rooted.open-reader dir fname rooted.continue-read)
              rooted.drop-reader])
          (unless
            (rooted.ok? (rooted.reader-status (& rd)).operation)
            (return (txn.VerifierReject 72)))
          (let
            [buf : byte_buf.ByteBuf
              (byte_buf.from-array (__tl_make-array u8 4))]
            (match (rooted.read-into!
              (&mut rd)
              (byte_buf.as-mut-bytes (&mut buf))
              4
              rooted.continue-read)
              [(Ok got)
                (when (< got 4) (return (txn.VerifierReject 73)))
                (when
                  (and
                    (string.eq (& b.role) "exec")
                    (not
                      (and
                        (= (byte_buf.ref buf 0) (cast 69 : u8))
                        (= (byte_buf.ref buf 1) (cast 76 : u8)))))
                  (return (txn.VerifierReject 74)))
                (when
                  (and
                    (string.eq (& b.role) "meta")
                    (!= (byte_buf.ref buf 0) (cast 77 : u8)))
                  (return (txn.VerifierReject 75)))]
              [(Err _) (return (txn.VerifierReject 76))]))
          (let
            [_ (rooted.close-reader! (&mut rd))]
            unit))))
    (txn.VerifierAccept 7616)))

;; Build a consumer-supplied canonical UTF-8 commit record payload from
;; `PublishedSupport` (schema=typelisp.test.gen, version=1).
(define (build-canonical-utf8-record [pub : (& txn.PublishedSupport)]) : txn.CommitRecordPayload
  (let
    [refs (txn.build-record-support-refs pub)]
    [n : i64 (array-length refs)]
    [out : String
      (cat.str-cat
        "schema=typelisp.test.gen\nversion=1\nkind="
        (if (txn.published-support-is-directory? pub)
          "dir"
          "files")
        "\nsupport_dir="
        (string.copy (txn.published-support-dir-name pub))
        "\ncount="
        (string.int->string n)
        "\n")]
    (for [i (iterator.range 0 n)]
      (let
        [r (& (array-ref refs i))]
        (set!
          out
          (cat.str-cat
            out
            "item="
            (string.copy (& r.role))
            " name="
            (string.copy (& r.name))
            " len="
            (string.int->string r.length)
            " sha256="
            (sha.to-hex (& r.digest))
            " tag="
            (string.int->string r.verifier-tag)
            "\n"))))
    (txn.CommitRecordPayload
      (string.copy "typelisp.test.gen")
      1
      (txn.RecordUtf8Canonical)
      refs
      (byte_buf.from-string out))))

;; Structural verifier for consumer UTF-8 commit records (checks prefix "schema=").
(define (test-record-verifier
  [input : (& txn.VerifierInput)]
  [reader : (&mut rooted.Reader)]) : txn.VerifierDecision
  (when (< input.length 16) (return (txn.VerifierReject 301)))
  (let
    [buf : byte_buf.ByteBuf (byte_buf.from-array (__tl_make-array u8 7))]
    (match (rooted.read-into!
      reader
      (byte_buf.as-mut-bytes (&mut buf))
      7
      rooted.continue-read)
      [(Ok 7)
        (if (string.eq (& (byte_buf.to-string buf)) "schema=")
          (txn.VerifierAccept 8801)
          (txn.VerifierReject 302))]
      [_ (txn.VerifierReject 303)])))

;; Reader-side structural verifier (checks role & magic bytes without requiring
;; the producer's transient verifier-context).
(define (reader-magic-verifier
  [input : (& txn.VerifierInput)]
  [reader : (&mut rooted.Reader)]) : txn.VerifierDecision
  (let
    [buf : byte_buf.ByteBuf (byte_buf.from-array (__tl_make-array u8 4))]
    (match (rooted.read-into!
      reader
      (byte_buf.as-mut-bytes (&mut buf))
      4
      rooted.continue-read)
      [(Ok n)
        (cond
          [(and (string.eq (& input.role) "exec") (= n 4))
            (if (and
              (= (byte_buf.ref buf 0) (cast 69 : u8))
              (= (byte_buf.ref buf 1) (cast 76 : u8))
              (= (byte_buf.ref buf 2) (cast 70 : u8))
              (= (byte_buf.ref buf 3) (cast 33 : u8)))
              (txn.VerifierAccept 1101)
              (txn.VerifierReject 11))]
          [(and (string.eq (& input.role) "meta") (= n 4))
            (if (= (byte_buf.ref buf 0) (cast 77 : u8))
              (txn.VerifierAccept 1202)
              (txn.VerifierReject 12))]
          [else (txn.VerifierReject 99)])]
      [(Err _) (txn.VerifierReject 98)])))

;; 20. Fresh immutable support directory & declared immutable support files
;;     publication, canonical commit-record cutover, canonical digest
;;     determinism, and rooted reader resolution (#7530).
(test
  support-dir-and-files-fresh-publish-record-cutover-and-reader-verify
  (let
    [root (make-test-root "typelisp-txn-support-fresh")]
    [out-a (join-path (& root) "out-a")]
    [out-b (join-path (& root) "out-b")]
    [out-files (join-path (& root) "out-files")]
    [cfg (txn.default-stage-config)]
    [tier : txn.Durability (cfg windows (txn.FileData) (txn.Namespace))]
    (make-dir-checked (& out-a))
    (make-dir-checked (& out-b))
    (make-dir-checked (& out-files))
    ;; A. SupportDirectory mode in two different output directories with
    ;;    different stage names -> identical canonical-support-dir-name & digest.
    (let
      [v-a
        (make-verified-two-support
          (& out-a)
          (cfg windows (txn.FileData) (txn.Namespace))
          "ELF!-binary-payload-v1"
          "META-manifest-v1"
          (& cfg)
          structural-magic-verifier)]
      [v-b
        (make-verified-two-support
          (& out-b)
          (cfg windows (txn.FileData) (txn.Namespace))
          "ELF!-binary-payload-v1"
          "META-manifest-v1"
          (& cfg)
          structural-magic-verifier)]
      [dname-a : String
        (match (txn.canonical-support-dir-name (& v-a) "gen")
          [(CandidateNameOk s) s]
          [(CandidateNameErr _) (io.panic "dir name a")])]
      [dname-b : String
        (match (txn.canonical-support-dir-name (& v-b) "gen")
          [(CandidateNameOk s) s]
          [(CandidateNameErr _) (io.panic "dir name b")])]
      (test.assert-true
        (string.eq (& dname-a) (& dname-b))
        "deterministic content-addressed support dir name across parents")
      (let
        [req-a
          (txn.default-support-dir-request
            (& dname-a)
            (cfg windows (txn.FileData) (txn.Namespace)))]
        [req-b
          (txn.default-support-dir-request
            (& dname-b)
            (cfg windows (txn.FileData) (txn.Namespace)))]
        (match (txn.publish-support!
          v-a
          (& req-a)
          structural-magic-verifier
          test-cross-verifier
          rooted.never-cancelled)
          [(PublishSupportErr _)
            (let
              [_ (txn.abort-verified! v-b)]
              (test.assert-true false "publish dir a"))]
          [(PublishSupportOk pub-a)
            (let
              [rep-a (txn.published-support-report (& pub-a))]
              (test.assert-true
                (txn.support-publish-fully-clean? rep-a)
                "pub-a fully clean")
              (test.assert-true
                (match rep-a.status
                  [(SupportPublishedFresh) true]
                  [_ false])
                "pub-a fresh")
              (test.assert-true
                (match rep-a.ownership
                  [(OwnershipSharedPublished) true]
                  [_ false])
                "pub-a ownership transferred to shared")
              (cfg
                (not windows)
                (test.assert-true
                  (and
                    (match rep-a.support-dir-flush
                      [(Ok) true]
                      [_ false])
                    (match rep-a.parent-flush
                      [(Ok) true]
                      [_ false]))
                  "Linux Namespace flushed support dir and parent")
                unit))
            (match (txn.publish-support!
              v-b
              (& req-b)
              structural-magic-verifier
              test-cross-verifier
              rooted.never-cancelled)
              [(PublishSupportErr _)
                (let
                  [_ (txn.abort-published-support! pub-a)]
                  (test.assert-true false "publish dir b"))]
              [(PublishSupportOk pub-b)
                ;; Canonical support digest is identical across parents/stages.
                (let
                  [da
                    (match (txn.canonical-support-digest (& pub-a))
                      [(Sha256FinalizeOk d) d]
                      [_ (io.panic "digest a")])]
                  [db
                    (match (txn.canonical-support-digest (& pub-b))
                      [(Sha256FinalizeOk d) d]
                      [_ (io.panic "digest b")])]
                  (test.assert-true
                    (sha.digest-eq? (& da) (& db))
                    "canonical-support-digest independent of parent and stage name"))
                ;; Save bindings for reader verification before committing.
                (let
                  [n : i64 (txn.published-support-component-count (& pub-a))]
                  [saved-bindings : (__tl_dyn-array txn.ComponentBinding)
                    (__tl_make-array txn.ComponentBinding n)]
                  [saved-ctag : i64
                    (txn.published-support-cross-verifier-tag (& pub-a))]
                  (for [i (iterator.range 0 n)]
                    (let
                      [b (txn.published-support-binding-at (& pub-a) i)]
                      (set!
                        (array-ref saved-bindings i)
                        (txn.ComponentBinding
                          (string.copy (& b.role))
                          (string.copy (& b.name))
                          b.length
                          (sha.Sha256Digest (sha.digest-bytes (& b.digest)))
                          (match b.mode
                            [(RegularFile) rooted.RegularFile]
                            [(ExecutableFile) rooted.ExecutableFile]
                            [(PrivateFile) rooted.PrivateFile])
                          b.verifier-tag))))
                  (let
                    [payload (build-canonical-utf8-record (& pub-a))]
                    [rec-req
                      (txn.default-record-commit-request
                        "CURRENT.rec"
                        (cfg windows (txn.FileData) (txn.Namespace)))]
                    [rec-rep
                      (txn.commit-support-record!
                        pub-a
                        (& payload)
                        (& rec-req)
                        test-record-verifier
                        rooted.never-cancelled)]
                    (test.assert-true
                      (txn.record-current? (& rec-rep))
                      "record committed current")
                    (test.assert-true
                      (txn.record-fully-clean? (& rec-rep))
                      "record commit fully clean")
                    (test.assert-true
                      (match rec-rep.support-ownership
                        [(OwnershipSharedPublished) true]
                        [_ false])
                      "record report preserves shared ownership")
                    (cfg
                      (not windows)
                      (test.assert-true
                        (rooted.ok? rec-rep.commit-report.durability-outcome)
                        "Linux Namespace flushed output parent post-record")
                      unit))
                  ;; Only 2 entries in out-a: CURRENT.rec and `dname-a`.
                  (test.assert-i64-eq
                    (dir-entry-count (& out-a))
                    2
                    "out-a contains only record and immutable support dir")
                  ;; Reader resolution via retained root + #7530 reopen-directory.
                  (with
                    ([rroot
                        (rooted.inspect-root (& out-a))
                        rooted.drop-directory])
                    (with
                      ([rrd
                          (rooted.open-reader
                            (& rroot)
                            "CURRENT.rec"
                            rooted.continue-read)
                          rooted.drop-reader])
                      (test.assert-true
                        (rooted.ok? (rooted.reader-status (& rrd)).operation)
                        "reader opens committed record")
                      (let
                        [_ (rooted.close-reader! (&mut rrd))]
                        unit))
                    (let
                      [sv
                        (txn.verify-published-support-directory!
                          (& rroot)
                          (& dname-a)
                          (& saved-bindings)
                          saved-ctag
                          reader-magic-verifier
                          test-cross-verifier
                          rooted.never-cancelled)]
                      (test.assert-true
                        (and sv.ok (= sv.cross-verifier-tag 7616))
                        "rooted reader independently verifies published support dir"))
                    (let
                      [_ (rooted.close-directory! (&mut rroot))]
                      unit)))
                (let
                  [_ (txn.abort-published-support! pub-b)]
                  unit)])])))
    ;; B. Declared immutable SupportFiles mode + binary canonical record + reader.
    (let
      [v-f
        (make-verified-two-support
          (& out-files)
          (cfg windows (txn.FileData) (txn.Namespace))
          "ELF!-file-mode-payload"
          "META-file-mode-payload"
          (& cfg)
          structural-magic-verifier)]
      [targets : (__tl_dyn-array txn.SupportFileTarget)
        (__tl_make-array txn.SupportFileTarget 2)]
      (set!
        (array-ref targets 0)
        (txn.SupportFileTarget
          (string.copy "exec")
          (string.copy "imm-exec-0001.bin")))
      (set!
        (array-ref targets 1)
        (txn.SupportFileTarget
          (string.copy "meta")
          (string.copy "imm-meta-0001.dat")))
      (let
        [req-f
          (txn.default-support-files-request
            targets
            (cfg windows (txn.FileData) (txn.Namespace)))]
        (match (txn.publish-support!
          v-f
          (& req-f)
          structural-magic-verifier
          test-cross-verifier
          rooted.never-cancelled)
          [(PublishSupportErr _)
            (test.assert-true false "publish support files")]
          [(PublishSupportOk pub-f)
            (test.assert-true
              (and
                (not (txn.published-support-is-directory? (& pub-f)))
                (txn.support-publish-fully-clean?
                  (txn.published-support-report (& pub-f))))
              "support files published cleanly")
            ;; Save bindings & targets for reader verification.
            (let
              [n : i64 (txn.published-support-component-count (& pub-f))]
              [saved-bindings : (__tl_dyn-array txn.ComponentBinding)
                (__tl_make-array txn.ComponentBinding n)]
              [saved-targets : (__tl_dyn-array txn.SupportFileTarget)
                (__tl_make-array txn.SupportFileTarget n)]
              [saved-ctag : i64
                (txn.published-support-cross-verifier-tag (& pub-f))]
              (for [i (iterator.range 0 n)]
                (let
                  [b (txn.published-support-binding-at (& pub-f) i)]
                  [fn (txn.published-support-final-name-at (& pub-f) i)]
                  (set!
                    (array-ref saved-bindings i)
                    (txn.ComponentBinding
                      (string.copy (& b.role))
                      (string.copy (& b.name))
                      b.length
                      (sha.Sha256Digest (sha.digest-bytes (& b.digest)))
                      (match b.mode
                        [(RegularFile) rooted.RegularFile]
                        [(ExecutableFile) rooted.ExecutableFile]
                        [(PrivateFile) rooted.PrivateFile])
                      b.verifier-tag))
                  (set!
                    (array-ref saved-targets i)
                    (txn.SupportFileTarget
                      (string.copy (& b.role))
                      (string.copy fn)))))
              ;; Binary canonical record payload.
              (let
                [refs (txn.build-record-support-refs (& pub-f))]
                [bin-bytes : byte_buf.ByteBuf (make-pattern-bytes 64 17)]
                [payload
                  (txn.CommitRecordPayload
                    (string.copy "typelisp.test.binrec")
                    2
                    (txn.RecordBinaryCanonical)
                    refs
                    bin-bytes)]
                [rec-req
                  (txn.default-record-commit-request "CURRENT.binrec" tier)]
                [rec-rep
                  (txn.commit-support-record!
                    pub-f
                    (& payload)
                    (& rec-req)
                    txn.accept-all-verifier
                    rooted.never-cancelled)]
                (test.assert-true
                  (and
                    (txn.record-current? (& rec-rep))
                    (txn.record-fully-clean? (& rec-rep)))
                  "binary canonical record committed cleanly"))
              ;; 3 entries in out-files: CURRENT.binrec + 2 immutable support files.
              (test.assert-i64-eq
                (dir-entry-count (& out-files))
                3
                "out-files has record + 2 immutable files, zero stages")
              (with
                ([froot
                    (rooted.inspect-root (& out-files))
                    rooted.drop-directory])
                (let
                  [sv
                    (txn.verify-published-support-files!
                      (& froot)
                      (& saved-targets)
                      (& saved-bindings)
                      saved-ctag
                      reader-magic-verifier
                      test-cross-verifier
                      rooted.never-cancelled)]
                  (test.assert-true
                    (and sv.ok (= sv.cross-verifier-tag 7616))
                    "rooted reader verifies published immutable support files"))
                (let
                  [_ (rooted.close-directory! (&mut froot))]
                  unit)))])))
    (cleanup-test-tree (& root))))

;; 21. No-replace collision reuse (dir, files, mixed) vs conflict/corrupt
;;     winner rejection (extra file, missing file, wrong kind, symlink/outside
;;     sentinel, length/digest/mode/verifier/cross-verifier mismatch, and
;;     partial files leaving already-published file intact).
(test
  support-collision-reuse-vs-conflict-corrupt-winner
  (let
    [root (make-test-root "typelisp-txn-support-col")]
    [out (join-path (& root) "out")]
    [outside (join-path (& root) "outside")]
    [sentinel (join-path (& outside) "sentinel.dat")]
    [cfg (txn.default-stage-config)]
    (make-dir-checked (& out))
    (make-dir-checked (& outside))
    (write-raw-file (& sentinel) "SENTINEL-DO-NOT-TOUCH")
    ;; A. SupportDirectory: Writer 1 publishes fresh, Writer 2 collides & reuses.
    (let
      [v1
        (make-verified-two-support
          (& out)
          (txn.FileData)
          "ELF!-shared-gen-1"
          "META-shared-gen-1"
          (& cfg)
          structural-magic-verifier)]
      [req1 (txn.default-support-dir-request "gen-shared" (txn.FileData))]
      (match (txn.publish-support!
        v1
        (& req1)
        structural-magic-verifier
        test-cross-verifier
        rooted.never-cancelled)
        [(PublishSupportErr _) (test.assert-true false "w1 fresh dir")]
        [(PublishSupportOk pub1)
          (test.assert-true
            (match (txn.published-support-report (& pub1)).status
              [(SupportPublishedFresh) true]
              [_ false])
            "w1 fresh")
          (let
            [_ (txn.abort-published-support! pub1)]
            unit)]))
    (let
      [v2
        (make-verified-two-support
          (& out)
          (txn.FileData)
          "ELF!-shared-gen-1"
          "META-shared-gen-1"
          (& cfg)
          structural-magic-verifier)]
      [req2 (txn.default-support-dir-request "gen-shared" (txn.FileData))]
      (match (txn.publish-support!
        v2
        (& req2)
        structural-magic-verifier
        test-cross-verifier
        rooted.never-cancelled)
        [(PublishSupportErr _) (test.assert-true false "w2 collision reuse")]
        [(PublishSupportOk pub2)
          (let
            [rep2 (txn.published-support-report (& pub2))]
            (test.assert-true
              (and
                (txn.support-publish-fully-clean? rep2)
                (match rep2.status
                  [(SupportReusedExisting) true]
                  [_ false])
                (match rep2.ownership
                  [(OwnershipSharedReused) true]
                  [_ false])
                (match rep2.publish-operation
                  [(AlreadyExists) true]
                  [_ false]))
              "w2 independently verified and reused existing support dir"))
          (let
            [_ (txn.abort-published-support! pub2)]
            unit)]))
    (test.assert-i64-eq
      (dir-entry-count (& out))
      1
      "collision reuse cleaned up private stage")
    ;; B. Conflict: extra undeclared file in existing support directory.
    (let
      [extra-path (join-path (& (join-path (& out) "gen-shared")) "rogue.tmp")]
      (write-raw-file (& extra-path) "rogue")
      (let
        [v3
          (make-verified-two-support
            (& out)
            (txn.FileData)
            "ELF!-shared-gen-1"
            "META-shared-gen-1"
            (& cfg)
            structural-magic-verifier)]
        [req3 (txn.default-support-dir-request "gen-shared" (txn.FileData))]
        (with
          ([res3
              (txn.publish-support!
                v3
                (& req3)
                structural-magic-verifier
                test-cross-verifier
                rooted.never-cancelled)
              txn.drop-publish-support-result])
          (test.assert-true
            (match (& res3)
              [(PublishSupportErr rep)
                (and
                  (match rep.status
                    [(SupportConflictCorruptWinner) true]
                    [_ false])
                  (match rep.collision-detail
                    [(SupportExtraChild) true]
                    [_ false])
                  (txn.cleanup-ok? (& rep.cleanup)))]
              [_ false])
            "extra undeclared file rejected as SupportExtraChild")))
      (let
        [_ (fs.try-remove-file-if-exists (& extra-path))]
        unit))
    ;; C. Conflict: missing declared file in existing support directory.
    (let
      [miss-dir (join-path (& out) "gen-missing")]
      (make-dir-checked (& miss-dir))
      (write-raw-file
        (& (join-path (& miss-dir) "tool.bin"))
        "ELF!-shared-gen-1")
      (let
        [v4
          (make-verified-two-support
            (& out)
            (txn.FileData)
            "ELF!-shared-gen-1"
            "META-shared-gen-1"
            (& cfg)
            structural-magic-verifier)]
        [req4 (txn.default-support-dir-request "gen-missing" (txn.FileData))]
        (with
          ([res4
              (txn.publish-support!
                v4
                (& req4)
                structural-magic-verifier
                test-cross-verifier
                rooted.never-cancelled)
              txn.drop-publish-support-result])
          (test.assert-true
            (match (& res4)
              [(PublishSupportErr rep)
                (and
                  (match rep.status
                    [(SupportConflictCorruptWinner) true]
                    [_ false])
                  (match rep.collision-detail
                    [(SupportMissingChild) true]
                    [_ false])
                  (txn.cleanup-ok? (& rep.cleanup)))]
              [_ false])
            "missing declared file rejected as SupportMissingChild"))))
    ;; D. Conflict: digest mismatch (same length, different byte).
    (let
      [v5
        (make-verified-two-support
          (& out)
          (txn.FileData)
          "ELF!-shared-gen-2"
          "META-shared-gen-1"
          (& cfg)
          structural-magic-verifier)]
      [req5 (txn.default-support-dir-request "gen-shared" (txn.FileData))]
      (with
        ([res5
            (txn.publish-support!
              v5
              (& req5)
              structural-magic-verifier
              test-cross-verifier
              rooted.never-cancelled)
            txn.drop-publish-support-result])
        (test.assert-true
          (match (& res5)
            [(PublishSupportErr rep)
              (and
                (match rep.status
                  [(SupportConflictCorruptWinner) true]
                  [_ false])
                (match rep.collision-detail
                  [(DigestMismatch) true]
                  [_ false])
                (txn.cleanup-ok? (& rep.cleanup)))]
            [_ false])
          "same-name different-digest rejected as DigestMismatch")))
    ;; E. Conflict: wrong kind (regular file at support dir target).
    (write-raw-file (& (join-path (& out) "gen-file-kind")) "not-a-dir")
    (let
      [v6
        (make-verified-two-support
          (& out)
          (txn.FileData)
          "ELF!-shared-gen-1"
          "META-shared-gen-1"
          (& cfg)
          structural-magic-verifier)]
      [req6 (txn.default-support-dir-request "gen-file-kind" (txn.FileData))]
      (with
        ([res6
            (txn.publish-support!
              v6
              (& req6)
              structural-magic-verifier
              test-cross-verifier
              rooted.never-cancelled)
            txn.drop-publish-support-result])
        (test.assert-true
          (match (& res6)
            [(PublishSupportErr rep)
              (and
                (match rep.status
                  [(SupportConflictCorruptWinner) true]
                  [_ false])
                (match rep.collision-detail
                  [(RootedError (WrongKind)) true]
                  [_ false])
                (txn.cleanup-ok? (& rep.cleanup)))]
            [_ false])
          "regular file at support dir name rejected as WrongKind")))
    ;; F. Linux: mode mismatch (`chmod 0644` on executable child) & symlink
    ;;    at support dir -> UnsafeResolution without touching outside sentinel.
    (cfg
      (not windows)
      (begin
        (let
          [exec-in-shared
            (join-path (& (join-path (& out) "gen-shared")) "tool.bin")]
          (test.assert-i64-eq
            (linux-chmod-status (& exec-in-shared) 420)
            0
            "chmod tool.bin to 0644")
          (let
            [v7
              (make-verified-two-support
                (& out)
                (txn.FileData)
                "ELF!-shared-gen-1"
                "META-shared-gen-1"
                (& cfg)
                structural-magic-verifier)]
            [req7 (txn.default-support-dir-request "gen-shared" (txn.FileData))]
            (with
              ([res7
                  (txn.publish-support!
                    v7
                    (& req7)
                    structural-magic-verifier
                    test-cross-verifier
                    rooted.never-cancelled)
                  txn.drop-publish-support-result])
              (test.assert-true
                (match (& res7)
                  [(PublishSupportErr rep)
                    (and
                      (match rep.status
                        [(SupportConflictCorruptWinner) true]
                        [_ false])
                      (match rep.collision-detail
                        [(ModeMismatch) true]
                        [_ false])
                      (txn.cleanup-ok? (& rep.cleanup)))]
                  [_ false])
                "mode mismatch rejected on collision")))
          (test.assert-i64-eq
            (linux-chmod-status (& exec-in-shared) 493)
            0
            "restore tool.bin 0755"))
        (let
          [sym-dir (join-path (& out) "gen-symlink")]
          (test.assert-i64-eq
            (linux-symlink-status (& outside) (& sym-dir))
            0
            "create symlink at support dir")
          (let
            [v8
              (make-verified-two-support
                (& out)
                (txn.FileData)
                "ELF!-shared-gen-1"
                "META-shared-gen-1"
                (& cfg)
                structural-magic-verifier)]
            [req8
              (txn.default-support-dir-request "gen-symlink" (txn.FileData))]
            (with
              ([res8
                  (txn.publish-support!
                    v8
                    (& req8)
                    structural-magic-verifier
                    test-cross-verifier
                    rooted.never-cancelled)
                  txn.drop-publish-support-result])
              (test.assert-true
                (match (& res8)
                  [(PublishSupportErr rep)
                    (and
                      (match rep.status
                        [(SupportConflictCorruptWinner) true]
                        [_ false])
                      (match rep.collision-detail
                        [(RootedError (UnsafeResolution)) true]
                        [(RootedError (WrongKind)) true]
                        [_ false])
                      (txn.cleanup-ok? (& rep.cleanup)))]
                  [_ false])
                "symlink at support dir rejected as conflict/corrupt winner")))
          ;; Also test a symlink child inside an existing support directory:
          ;; `open-reader` refuses the symlink with `UnsafeResolution`.
          (let
            [sym-child-dir (join-path (& out) "gen-sym-child")]
            (make-dir-checked (& sym-child-dir))
            (test.assert-i64-eq
              (linux-symlink-status
                (& sentinel)
                (& (join-path (& sym-child-dir) "tool.bin")))
              0
              "create symlink child inside support dir")
            (write-raw-file
              (& (join-path (& sym-child-dir) "info.dat"))
              "META-shared-gen-1")
            (let
              [v8b
                (make-verified-two-support
                  (& out)
                  (txn.FileData)
                  "ELF!-shared-gen-1"
                  "META-shared-gen-1"
                  (& cfg)
                  structural-magic-verifier)]
              [req8b
                (txn.default-support-dir-request "gen-sym-child" (txn.FileData))]
              (with
                ([res8b
                    (txn.publish-support!
                      v8b
                      (& req8b)
                      structural-magic-verifier
                      test-cross-verifier
                      rooted.never-cancelled)
                    txn.drop-publish-support-result])
                (test.assert-true
                  (match (& res8b)
                    [(PublishSupportErr rep)
                      (and
                        (match rep.status
                          [(SupportConflictCorruptWinner) true]
                          [_ false])
                        (match rep.collision-detail
                          [(RootedError (UnsafeResolution)) true]
                          [_ false])
                        (txn.cleanup-ok? (& rep.cleanup)))]
                    [_ false])
                  "symlink child in support dir rejected with UnsafeResolution"))))))
      unit)
    ;; G. SupportFiles: mixed reuse + fresh publish, AND partial failure
    ;;    (file 0 published fresh, file 1 corrupt winner -> file 0 survives!).
    (let
      [out-f (join-path (& root) "out-files-col")]
      (make-dir-checked (& out-f))
      ;; Pre-publish corrupt second file so file 0 publishes fresh and file 1 conflicts.
      (write-raw-file
        (& (join-path (& out-f) "f-meta-corrupt.dat"))
        "META-WRONG-CONTENT")
      (let
        [vf1
          (make-verified-two-support
            (& out-f)
            (txn.FileData)
            "ELF!-file-0-fresh"
            "META-file-1-expected"
            (& cfg)
            structural-magic-verifier)]
        [t1 : (__tl_dyn-array txn.SupportFileTarget)
          (__tl_make-array txn.SupportFileTarget 2)]
        (set!
          (array-ref t1 0)
          (txn.SupportFileTarget
            (string.copy "exec")
            (string.copy "f-exec-fresh.bin")))
        (set!
          (array-ref t1 1)
          (txn.SupportFileTarget
            (string.copy "meta")
            (string.copy "f-meta-corrupt.dat")))
        (let
          [reqf1 (txn.default-support-files-request t1 (txn.FileData))]
          (with
            ([resf1
                (txn.publish-support!
                  vf1
                  (& reqf1)
                  structural-magic-verifier
                  test-cross-verifier
                  rooted.never-cancelled)
                txn.drop-publish-support-result])
            (test.assert-true
              (match (& resf1)
                [(PublishSupportErr rep)
                  (and
                    (match rep.status
                      [(SupportConflictCorruptWinner) true]
                      [_ false])
                    (match rep.ownership
                      [(OwnershipSharedPartial) true]
                      [_ false])
                    (match (array-ref rep.dispositions 0)
                      [(ItemPublished) true]
                      [_ false])
                    (match (array-ref rep.dispositions 1)
                      [(ItemConflict) true]
                      [_ false])
                    (txn.cleanup-ok? (& rep.cleanup)))]
                [_ false])
              "partial files publish reports OwnershipSharedPartial and cleans private stage"))))
      ;; File 0 MUST survive in shared namespace; corrupt file 1 untouched; zero stages!
      (test.assert-true
        (string.eq
          (& (read-raw-string (& (join-path (& out-f) "f-exec-fresh.bin"))))
          "ELF!-file-0-fresh")
        "already-published file 0 survived later component conflict")
      (test.assert-true
        (string.eq
          (& (read-raw-string (& (join-path (& out-f) "f-meta-corrupt.dat"))))
          "META-WRONG-CONTENT")
        "corrupt winner file 1 untouched")
      (test.assert-i64-eq
        (dir-entry-count (& out-f))
        2
        "zero leftover stage directories after partial files conflict")
      ;; Now a second writer reuses `f-exec-fresh.bin` and publishes `f-meta-ok.dat` -> Mixed!
      (let
        [vf2
          (make-verified-two-support
            (& out-f)
            (txn.FileData)
            "ELF!-file-0-fresh"
            "META-file-1-expected"
            (& cfg)
            structural-magic-verifier)]
        [t2 : (__tl_dyn-array txn.SupportFileTarget)
          (__tl_make-array txn.SupportFileTarget 2)]
        (set!
          (array-ref t2 0)
          (txn.SupportFileTarget
            (string.copy "exec")
            (string.copy "f-exec-fresh.bin")))
        (set!
          (array-ref t2 1)
          (txn.SupportFileTarget
            (string.copy "meta")
            (string.copy "f-meta-ok.dat")))
        (let
          [reqf2 (txn.default-support-files-request t2 (txn.FileData))]
          (match (txn.publish-support!
            vf2
            (& reqf2)
            structural-magic-verifier
            test-cross-verifier
            rooted.never-cancelled)
            [(PublishSupportErr _)
              (test.assert-true false "mixed files publish should succeed")]
            [(PublishSupportOk pubm)
              (let
                [repm (txn.published-support-report (& pubm))]
                (test.assert-true
                  (and
                    (txn.support-publish-fully-clean? repm)
                    (match repm.status
                      [(SupportPublishedMixed) true]
                      [_ false])
                    (match repm.ownership
                      [(OwnershipSharedMixed) true]
                      [_ false])
                    (match (array-ref repm.dispositions 0)
                      [(ItemReused) true]
                      [_ false])
                    (match (array-ref repm.dispositions 1)
                      [(ItemPublished) true]
                      [_ false]))
                  "mixed reuse + fresh publish reports SupportPublishedMixed"))
              (let
                [_ (txn.abort-published-support! pubm)]
                unit)]))))
    (test.assert-true
      (string.eq (& (read-raw-string (& sentinel))) "SENTINEL-DO-NOT-TOUCH")
      "outside sentinel completely untouched")
    (cleanup-test-tree (& root))))

;; 22. #7654 Negative Oracle: post-publish record failure + injected cleanup
;;     failure + repeated cleanup MUST leave published support bytes/name
;;     intact and preserve shared ownership without reclassifying as private.
(test
  support-post-publish-record-failure-and-double-cleanup-oracle
  (let
    [root (make-test-root "typelisp-txn-support-oracle")]
    [out (join-path (& root) "out")]
    [rec-path (join-path (& out) "CURRENT.rec")]
    [cfg (txn.default-stage-config)]
    (make-dir-checked (& out))
    (write-raw-file (& rec-path) "schema=prior-v0\n")
    ;; Case 1: Support dir publishes fresh, then record verifier rejects AND
    ;;         record cleanup has injected rmdir failure -> support survives
    ;;         both cleanup passes and ownership remains OwnershipSharedPublished!
    (let
      [v1
        (make-verified-two-support
          (& out)
          (txn.FileData)
          "ELF!-oracle-dir-1"
          "META-oracle-dir-1"
          (& cfg)
          structural-magic-verifier)]
      [req1 (txn.default-support-dir-request "gen-oracle-1" (txn.FileData))]
      (match (txn.publish-support!
        v1
        (& req1)
        structural-magic-verifier
        test-cross-verifier
        rooted.never-cancelled)
        [(PublishSupportErr _) (test.assert-true false "oracle1 support")]
        [(PublishSupportOk pub1)
          (let
            [payload (build-canonical-utf8-record (& pub1))]
            [fault-cfg
              (txn.StageConfig
                (string.copy ".tl-rec")
                16
                txn.default-max-component-bytes
                (txn.RandomStageNames)
                (txn.FaultCleanupRmdirFailure))]
            [rec-req
              (txn.RecordCommitRequest
                (string.copy "commit-record")
                (string.copy "rec.tmp")
                (string.copy "CURRENT.rec")
                rooted.RegularFile
                (txn.FileData)
                0
                fault-cfg
                (txn.CommitFaultNone))]
            [rec-rep
              (txn.commit-support-record!
                pub1
                (& payload)
                (& rec-req)
                reject-verifier
                rooted.never-cancelled)]
            (test.assert-true
              (and
                (not rec-rep.committed)
                (match rec-rep.status
                  [(RecordStageFailed) true]
                  [_ false])
                (match rec-rep.primary
                  [(VerifierRejected 404) true]
                  [_ false])
                (match rec-rep.support-ownership
                  [(OwnershipSharedPublished) true]
                  [_ false])
                (not (txn.cleanup-ok? (& rec-rep.cleanup)))
                (match rec-rep.cleanup.remove-stage
                  [(IoFailure) true]
                  [_ false]))
              "record failure + injected cleanup failure preserves OwnershipSharedPublished"))]))
    (test.assert-true
      (string.eq (& (read-raw-string (& rec-path))) "schema=prior-v0\n")
      "prior record stays authoritative after record verify failure")
    (test.assert-true
      (and
        (string.eq
          (&
            (read-raw-string
              (& (join-path (& (join-path (& out) "gen-oracle-1")) "tool.bin"))))
          "ELF!-oracle-dir-1")
        (string.eq
          (&
            (read-raw-string
              (& (join-path (& (join-path (& out) "gen-oracle-1")) "info.dat"))))
          "META-oracle-dir-1"))
      "published support dir survived record failure and double cleanup")
    ;; Case 2: Support dir publishes fresh, then record cutover fails pre-cutover
    ;;         (`CommitFaultRenameIoFailure` + `CommitFaultCleanupCloseFailure`).
    (let
      [v2
        (make-verified-two-support
          (& out)
          (txn.FileData)
          "ELF!-oracle-dir-2"
          "META-oracle-dir-2"
          (& cfg)
          structural-magic-verifier)]
      [req2 (txn.default-support-dir-request "gen-oracle-2" (txn.FileData))]
      (match (txn.publish-support!
        v2
        (& req2)
        structural-magic-verifier
        test-cross-verifier
        rooted.never-cancelled)
        [(PublishSupportErr _) (test.assert-true false "oracle2 support")]
        [(PublishSupportOk pub2)
          (let
            [payload (build-canonical-utf8-record (& pub2))]
            [rec-req
              (txn.RecordCommitRequest
                (string.copy "commit-record")
                (string.copy "rec.tmp")
                (string.copy "CURRENT.rec")
                rooted.RegularFile
                (txn.FileData)
                0
                (txn.default-stage-config)
                (txn.CommitFaultRenameIoFailure))]
            [rec-rep
              (txn.commit-support-record!
                pub2
                (& payload)
                (& rec-req)
                test-record-verifier
                rooted.never-cancelled)]
            (test.assert-true
              (and
                (not rec-rep.committed)
                (match rec-rep.status
                  [(RecordPreCutoverFailed) true]
                  [_ false])
                (match rec-rep.support-ownership
                  [(OwnershipSharedPublished) true]
                  [_ false])
                (txn.cleanup-ok? (& rec-rep.cleanup)))
              "record cutover failure preserves shared ownership and cleans record stage"))]))
    (test.assert-true
      (and
        (string.eq (& (read-raw-string (& rec-path))) "schema=prior-v0\n")
        (string.eq
          (&
            (read-raw-string
              (& (join-path (& (join-path (& out) "gen-oracle-2")) "tool.bin"))))
          "ELF!-oracle-dir-2"))
      "published support dir 2 intact after record rename failure")
    ;; Case 3: Parent flush failure after no-replace support publish (Linux
    ;;         Namespace) -> SupportDurabilityFailed, OwnershipSharedPublished,
    ;;         published support NOT unlinked!
    (cfg
      (not windows)
      (begin
        (let
          [v3
            (make-verified-two-support
              (& out)
              (txn.Namespace)
              "ELF!-oracle-dir-3"
              "META-oracle-dir-3"
              (& cfg)
              structural-magic-verifier)]
          [req3
            (txn.SupportPublishRequest
              (txn.SupportDirectory (string.copy "gen-oracle-3"))
              (txn.Namespace)
              (txn.SupportFaultParentFlushFailure))]
          (with
            ([res3
                (txn.publish-support!
                  v3
                  (& req3)
                  structural-magic-verifier
                  test-cross-verifier
                  rooted.never-cancelled)
                txn.drop-publish-support-result])
            (test.assert-true
              (match (& res3)
                [(PublishSupportErr rep)
                  (and
                    (match rep.status
                      [(SupportDurabilityFailed) true]
                      [_ false])
                    (match rep.ownership
                      [(OwnershipSharedPublished) true]
                      [_ false])
                    (match rep.parent-flush
                      [(FlushFailure) true]
                      [_ false]))]
                [_ false])
              "parent flush failure returns SupportDurabilityFailed with OwnershipSharedPublished")))
        (test.assert-true
          (string.eq
            (&
              (read-raw-string
                (&
                  (join-path (& (join-path (& out) "gen-oracle-3")) "tool.bin"))))
            "ELF!-oracle-dir-3")
          "published support survived parent flush failure without unlinking"))
      unit)
    (cleanup-test-tree (& root))))

(define (copy-record-ref [r : (& txn.RecordSupportRef)]) : txn.RecordSupportRef
  (txn.RecordSupportRef
    (string.copy (& r.role))
    (string.copy (& r.support-dir))
    (string.copy (& r.name))
    r.length
    (sha.Sha256Digest (sha.digest-bytes (& r.digest)))
    (match r.mode
      [(RegularFile) rooted.RegularFile]
      [(ExecutableFile) rooted.ExecutableFile]
      [(PrivateFile) rooted.PrivateFile])
    r.verifier-tag))

;; 23. Canonical record payload rejections & durability tier/downgrade rules.
(test
  record-payload-validation-and-durability-ordering
  (let
    [root (make-test-root "typelisp-txn-rec-validate")]
    [out (join-path (& root) "out")]
    [cfg (txn.default-stage-config)]
    (make-dir-checked (& out))
    ;; Helper check: publish support with `sup-dur`, attempt commit with
    ;; custom payload/req, assert `RecordInvalidInput` and exact `primary`.
    ;; A. Invalid schema version (0).
    (let
      [v
        (make-verified-two-support
          (& out)
          (txn.FileData)
          "ELF!-rv-1"
          "META-rv-1"
          (& cfg)
          structural-magic-verifier)]
      [sreq (txn.default-support-dir-request "gen-rv" (txn.FileData))]
      (match (txn.publish-support!
        v
        (& sreq)
        structural-magic-verifier
        test-cross-verifier
        rooted.never-cancelled)
        [(PublishSupportErr _) (test.assert-true false "rv seed")]
        [(PublishSupportOk pub)
          (let
            [refs (txn.build-record-support-refs (& pub))]
            [bad
              (txn.CommitRecordPayload
                (string.copy "typelisp.test.gen")
                0
                (txn.RecordUtf8Canonical)
                refs
                (byte_buf.from-string "schema=x\n"))]
            [rreq (txn.default-record-commit-request "R.rec" (txn.FileData))]
            [rep
              (txn.commit-support-record!
                pub
                (& bad)
                (& rreq)
                txn.accept-all-verifier
                rooted.never-cancelled)]
            (test.assert-true
              (and
                (not rep.committed)
                (match rep.primary
                  [(InvalidRecordVersion) true]
                  [_ false]))
              "schema version 0 rejected"))]))
    ;; B. Unsorted bindings, duplicate bindings, incomplete bindings, undeclared role.
    (for [case-id (iterator.range 0 9)]
      (let
        [v
          (make-verified-two-support
            (& out)
            (txn.FileData)
            "ELF!-rv-1"
            "META-rv-1"
            (& cfg)
            structural-magic-verifier)]
        [sreq (txn.default-support-dir-request "gen-rv" (txn.FileData))]
        (match (txn.publish-support!
          v
          (& sreq)
          structural-magic-verifier
          test-cross-verifier
          rooted.never-cancelled)
          [(PublishSupportErr _) (test.assert-true false "rv loop reuse")]
          [(PublishSupportOk pub)
            (let
              [refs (txn.build-record-support-refs (& pub))]
              [rreq (txn.default-record-commit-request "R.rec" (txn.FileData))]
              (cond
                [(= case-id 0)
                  ;; Unsorted refs (swap 0 and 1: "meta" before "exec").
                  (let
                    [swapped : (__tl_dyn-array txn.RecordSupportRef)
                      (__tl_make-array txn.RecordSupportRef 2)]
                    (set!
                      (array-ref swapped 0)
                      (copy-record-ref (& (array-ref refs 1))))
                    (set!
                      (array-ref swapped 1)
                      (copy-record-ref (& (array-ref refs 0))))
                    (let
                      [bad
                        (txn.CommitRecordPayload
                          (string.copy "typelisp.test.gen")
                          1
                          (txn.RecordUtf8Canonical)
                          swapped
                          (byte_buf.from-string "schema=x\n"))]
                      [rep
                        (txn.commit-support-record!
                          pub
                          (& bad)
                          (& rreq)
                          txn.accept-all-verifier
                          rooted.never-cancelled)]
                      (test.assert-true
                        (match rep.primary
                          [(RecordUnsortedBindings) true]
                          [_ false])
                        "unsorted refs rejected")))]
                [(= case-id 1)
                  ;; Duplicate ref ("exec", "exec").
                  (let
                    [dups : (__tl_dyn-array txn.RecordSupportRef)
                      (__tl_make-array txn.RecordSupportRef 2)]
                    [r0 (& (array-ref refs 0))]
                    (set!
                      (array-ref dups 0)
                      (txn.RecordSupportRef
                        (string.copy (& r0.role))
                        (string.copy (& r0.support-dir))
                        (string.copy (& r0.name))
                        r0.length
                        (sha.Sha256Digest (sha.digest-bytes (& r0.digest)))
                        rooted.ExecutableFile
                        r0.verifier-tag))
                    (set!
                      (array-ref dups 1)
                      (txn.RecordSupportRef
                        (string.copy (& r0.role))
                        (string.copy (& r0.support-dir))
                        (string.copy (& r0.name))
                        r0.length
                        (sha.Sha256Digest (sha.digest-bytes (& r0.digest)))
                        rooted.ExecutableFile
                        r0.verifier-tag))
                    (let
                      [bad
                        (txn.CommitRecordPayload
                          (string.copy "typelisp.test.gen")
                          1
                          (txn.RecordUtf8Canonical)
                          dups
                          (byte_buf.from-string "schema=x\n"))]
                      [rep
                        (txn.commit-support-record!
                          pub
                          (& bad)
                          (& rreq)
                          txn.accept-all-verifier
                          rooted.never-cancelled)]
                      (test.assert-true
                        (match rep.primary
                          [(RecordDuplicateBinding) true]
                          [_ false])
                        "duplicate ref rejected")))]
                [(= case-id 2)
                  ;; Incomplete refs (only 1 of 2).
                  (let
                    [one : (__tl_dyn-array txn.RecordSupportRef)
                      (__tl_make-array txn.RecordSupportRef 1)]
                    (set!
                      (array-ref one 0)
                      (copy-record-ref (& (array-ref refs 0))))
                    (let
                      [bad
                        (txn.CommitRecordPayload
                          (string.copy "typelisp.test.gen")
                          1
                          (txn.RecordUtf8Canonical)
                          one
                          (byte_buf.from-string "schema=x\n"))]
                      [rep
                        (txn.commit-support-record!
                          pub
                          (& bad)
                          (& rreq)
                          txn.accept-all-verifier
                          rooted.never-cancelled)]
                      (test.assert-true
                        (match rep.primary
                          [(RecordIncompleteBindings) true]
                          [_ false])
                        "incomplete refs rejected")))]
                [(= case-id 3)
                  ;; Undeclared role.
                  (let
                    [r0 (& (array-ref refs 0))]
                    [bad-refs : (__tl_dyn-array txn.RecordSupportRef)
                      (__tl_make-array txn.RecordSupportRef 1)]
                    (set!
                      (array-ref bad-refs 0)
                      (txn.RecordSupportRef
                        (string.copy "undeclared")
                        (string.copy (& r0.support-dir))
                        (string.copy (& r0.name))
                        r0.length
                        (sha.Sha256Digest (sha.digest-bytes (& r0.digest)))
                        rooted.ExecutableFile
                        r0.verifier-tag))
                    (let
                      [bad
                        (txn.CommitRecordPayload
                          (string.copy "typelisp.test.gen")
                          1
                          (txn.RecordUtf8Canonical)
                          bad-refs
                          (byte_buf.from-string "schema=x\n"))]
                      [rep
                        (txn.commit-support-record!
                          pub
                          (& bad)
                          (& rreq)
                          txn.accept-all-verifier
                          rooted.never-cancelled)]
                      (test.assert-true
                        (match rep.primary
                          [(RecordUndeclaredRole) true]
                          [_ false])
                        "undeclared role rejected")))]
                [(= case-id 4)
                  ;; Absolute POSIX path in UTF-8 record bytes.
                  (let
                    [bad
                      (txn.CommitRecordPayload
                        (string.copy "typelisp.test.gen")
                        1
                        (txn.RecordUtf8Canonical)
                        refs
                        (byte_buf.from-string "path=/tmp/scratch/tool.bin\n"))]
                    [rep
                      (txn.commit-support-record!
                        pub
                        (& bad)
                        (& rreq)
                        txn.accept-all-verifier
                        rooted.never-cancelled)]
                    (test.assert-true
                      (match rep.primary
                        [(RecordContainsForbiddenPath) true]
                        [_ false])
                      "absolute POSIX path rejected"))]
                [(= case-id 5)
                  ;; Windows drive path in UTF-8 record bytes.
                  (let
                    [bad
                      (txn.CommitRecordPayload
                        (string.copy "typelisp.test.gen")
                        1
                        (txn.RecordUtf8Canonical)
                        refs
                        (byte_buf.from-string "path=C:\\build\\tool.bin\n"))]
                    [rep
                      (txn.commit-support-record!
                        pub
                        (& bad)
                        (& rreq)
                        txn.accept-all-verifier
                        rooted.never-cancelled)]
                    (test.assert-true
                      (match rep.primary
                        [(RecordContainsForbiddenPath) true]
                        [_ false])
                      "Windows drive path rejected"))]
                [(= case-id 6)
                  ;; Parent traversal `../` in UTF-8 record bytes.
                  (let
                    [bad
                      (txn.CommitRecordPayload
                        (string.copy "typelisp.test.gen")
                        1
                        (txn.RecordUtf8Canonical)
                        refs
                        (byte_buf.from-string "dir=../outside\n"))]
                    [rep
                      (txn.commit-support-record!
                        pub
                        (& bad)
                        (& rreq)
                        txn.accept-all-verifier
                        rooted.never-cancelled)]
                    (test.assert-true
                      (match rep.primary
                        [(RecordContainsForbiddenPath) true]
                        [_ false])
                      "relative parent traversal rejected"))]
                [(= case-id 7)
                  ;; Record final name colliding case-insensitively with support dir.
                  (let
                    [good (build-canonical-utf8-record (& pub))]
                    [bad-req
                      (txn.default-record-commit-request
                        "GEN-RV"
                        (txn.FileData))]
                    [rep
                      (txn.commit-support-record!
                        pub
                        (& good)
                        (& bad-req)
                        txn.accept-all-verifier
                        rooted.never-cancelled)]
                    (test.assert-true
                      (match rep.primary
                        [(RecordCollidesWithSupport) true]
                        [_ false])
                      "record colliding with support dir rejected"))]
                [else
                  ;; Durability downgrade prevention: FileData support -> Namespace record.
                  (let
                    [good (build-canonical-utf8-record (& pub))]
                    [bad-req
                      (txn.default-record-commit-request
                        "R.rec"
                        (txn.Namespace))]
                    [rep
                      (txn.commit-support-record!
                        pub
                        (& good)
                        (& bad-req)
                        txn.accept-all-verifier
                        rooted.never-cancelled)]
                    (test.assert-true
                      (match rep.primary
                        [(DurabilityNotSatisfied) true]
                        [_ false])
                      "Namespace record over FileData support rejected"))]))])))
    ;; C. Stage-path leak detection in record bytes (using scripted stage name).
    (let
      [scripted : (__tl_dyn-array String) (__tl_make-array String 1)]
      (set! (array-ref scripted 0) (string.copy ".tl-stage-secret-7616"))
      (let
        [scfg
          (txn.StageConfig
            (string.copy ".tl-stage")
            4
            txn.default-max-component-bytes
            (txn.ScriptedStageNames scripted)
            (txn.FaultNone))]
        [vs
          (make-verified-two-support
            (& out)
            (txn.FileData)
            "ELF!-rv-1"
            "META-rv-1"
            (& scfg)
            structural-magic-verifier)]
        [sreq (txn.default-support-dir-request "gen-rv" (txn.FileData))]
        (match (txn.publish-support!
          vs
          (& sreq)
          structural-magic-verifier
          test-cross-verifier
          rooted.never-cancelled)
          [(PublishSupportErr _) (test.assert-true false "stage leak reuse")]
          [(PublishSupportOk pub)
            (let
              [refs (txn.build-record-support-refs (& pub))]
              [bad
                (txn.CommitRecordPayload
                  (string.copy "typelisp.test.gen")
                  1
                  (txn.RecordUtf8Canonical)
                  refs
                  (byte_buf.from-string
                    "schema=x\nstage=.tl-stage-secret-7616\n"))]
              [rreq (txn.default-record-commit-request "R.rec" (txn.FileData))]
              [rep
                (txn.commit-support-record!
                  pub
                  (& bad)
                  (& rreq)
                  txn.accept-all-verifier
                  rooted.never-cancelled)]
              (test.assert-true
                (match rep.primary
                  [(RecordContainsStagePath) true]
                  [_ false])
                "record containing private stage name rejected"))])))
    ;; D. Visible support stage cannot publish as FileData or Namespace.
    (let
      [vv
        (make-verified-two-support
          (& out)
          (txn.Visible)
          "ELF!-rv-vis"
          "META-rv-vis"
          (& cfg)
          structural-magic-verifier)]
      [sreq (txn.default-support-dir-request "gen-vis" (txn.FileData))]
      (with
        ([res
            (txn.publish-support!
              vv
              (& sreq)
              structural-magic-verifier
              test-cross-verifier
              rooted.never-cancelled)
            txn.drop-publish-support-result])
        (test.assert-true
          (match (& res)
            [(PublishSupportErr rep)
              (and
                (match rep.status
                  [(SupportInvalidStage) true]
                  [_ false])
                (match rep.primary
                  [(DurabilityNotSatisfied) true]
                  [_ false])
                (txn.cleanup-ok? (& rep.cleanup)))]
            [_ false])
          "Visible support stage cannot publish as FileData")))
    ;; E. Windows: Namespace fails pre-publish as UnsupportedDurability;
    ;;    Linux: Namespace support can commit a strictly weaker FileData record.
    (let
      [vn
        (make-verified-two-support
          (& out)
          (txn.Namespace)
          "ELF!-rv-ns"
          "META-rv-ns"
          (& cfg)
          structural-magic-verifier)]
      [sreq (txn.default-support-dir-request "gen-ns" (txn.Namespace))]
      (cfg
        windows
        (with
          ([res
              (txn.publish-support!
                vn
                (& sreq)
                structural-magic-verifier
                test-cross-verifier
                rooted.never-cancelled)
              txn.drop-publish-support-result])
          (test.assert-true
            (match (& res)
              [(PublishSupportErr rep)
                (and
                  (match rep.status
                    [(SupportInvalidStage) true]
                    [_ false])
                  (match rep.primary
                    [(UnsupportedDurability) true]
                    [_ false]))]
              [_ false])
            "Windows rejects Namespace support publish pre-publish"))
        (match (txn.publish-support!
          vn
          (& sreq)
          structural-magic-verifier
          test-cross-verifier
          rooted.never-cancelled)
          [(PublishSupportErr _) (test.assert-true false "Linux Namespace ok")]
          [(PublishSupportOk pub)
            (let
              [good (build-canonical-utf8-record (& pub))]
              [rreq (txn.default-record-commit-request "R.rec" (txn.FileData))]
              [rep
                (txn.commit-support-record!
                  pub
                  (& good)
                  (& rreq)
                  test-record-verifier
                  rooted.never-cancelled)]
              (test.assert-true
                (and
                  (txn.record-current? (& rep))
                  (txn.record-fully-clean? (& rep)))
                "Namespace support allows FileData record commit"))])))
    (cleanup-test-tree (& root))))

;; 24. Support fault injection matrix & cancellation boundaries (dir & files).
(test
  support-fault-injection-and-cancellation-boundaries
  (let
    [root (make-test-root "typelisp-txn-support-faults")]
    [out (join-path (& root) "out")]
    [cfg (txn.default-stage-config)]
    (make-dir-checked (& out))
    ;; Seed one valid existing support dir for collision fault injection.
    (let
      [seed
        (make-verified-two-support
          (& out)
          (txn.FileData)
          "ELF!-fault-seed"
          "META-fault-seed"
          (& cfg)
          structural-magic-verifier)]
      [sreq (txn.default-support-dir-request "gen-fseed" (txn.FileData))]
      (match (txn.publish-support!
        seed
        (& sreq)
        structural-magic-verifier
        test-cross-verifier
        rooted.never-cancelled)
        [(PublishSupportErr _) (test.assert-true false "fault seed")]
        [(PublishSupportOk pub)
          (let
            [_ (txn.abort-published-support! pub)]
            unit)]))
    ;; Exercise key SupportPublishFault cases.
    (for [fidx (iterator.range 0 14)]
      (let
        [fault : txn.SupportPublishFault
          (cond
            [(= fidx 0) (txn.SupportFaultUnsupportedVolume)]
            [(= fidx 1) (txn.SupportFaultUnsupportedNamespace)]
            [(= fidx 2) (txn.SupportFaultReadersCloseFailure)]
            [(= fidx 3) (txn.SupportFaultCrossVerifyReject)]
            [(= fidx 4) (txn.SupportFaultPublishUnsupported)]
            [(= fidx 5) (txn.SupportFaultPublishCrossDevice)]
            [(= fidx 6) (txn.SupportFaultPublishPermissionDenied)]
            [(= fidx 7) (txn.SupportFaultPublishIoFailure)]
            [(= fidx 8) (txn.SupportFaultCollisionReopenFailure)]
            [(= fidx 9) (txn.SupportFaultCollisionListFailure)]
            [(= fidx 10) (txn.SupportFaultCollisionChildReadFailure)]
            [(= fidx 11) (txn.SupportFaultCollisionChildDigestMismatch)]
            [(= fidx 12) (txn.SupportFaultCollisionChildVerifierReject)]
            [else (txn.SupportFaultCollisionCrossVerifyReject)])]
        [dur : txn.Durability
          (if (= fidx 1)
            (txn.Namespace)
            (txn.FileData))]
        [target : String
          (if (>= fidx 8)
            (string.copy "gen-fseed")
            (cat.str-cat "gen-f-" (string.int->string fidx)))]
        [v
          (make-verified-two-support
            (& out)
            (match dur
              [(Namespace) (txn.Namespace)]
              [_ (txn.FileData)])
            "ELF!-fault-seed"
            "META-fault-seed"
            (& cfg)
            structural-magic-verifier)]
        [req
          (txn.SupportPublishRequest (txn.SupportDirectory target) dur fault)]
        (with
          ([res
              (txn.publish-support!
                v
                (& req)
                structural-magic-verifier
                test-cross-verifier
                rooted.never-cancelled)
              txn.drop-publish-support-result])
          (test.assert-true
            (match (& res)
              [(PublishSupportErr rep)
                (and
                  (not (txn.support-publish-ok? rep))
                  (txn.cleanup-ok? (& rep.cleanup))
                  (if (>= fidx 11)
                    (match rep.status
                      [(SupportConflictCorruptWinner) true]
                      [_ false])
                    true))]
              [_ false])
            "injected support fault fails cleanly and cleans private stage"))))
    ;; Pre-publish cancel leaves out clean (only `gen-fseed` present).
    (let
      [vc
        (make-verified-two-support
          (& out)
          (txn.FileData)
          "ELF!-cancel-me"
          "META-cancel-me"
          (& cfg)
          structural-magic-verifier)]
      [req (txn.default-support-dir-request "gen-cancelled" (txn.FileData))]
      (with
        ([res
            (txn.publish-support!
              vc
              (& req)
              structural-magic-verifier
              test-cross-verifier
              cancel-always)
            txn.drop-publish-support-result])
        (test.assert-true
          (match (& res)
            [(PublishSupportErr rep)
              (and
                (match rep.primary
                  [(Cancelled) true]
                  [_ false])
                (match rep.ownership
                  [(OwnershipPrivate) true]
                  [_ false])
                (txn.cleanup-ok? (& rep.cleanup)))]
            [_ false])
          "pre-publish cancel reports Cancelled and cleans stage")))
    ;; Pre-record cancel leaves published support intact and prior record intact.
    (write-raw-file (& (join-path (& out) "C.rec")) "prior-cancel")
    (let
      [vc2
        (make-verified-two-support
          (& out)
          (txn.FileData)
          "ELF!-cancel-rec"
          "META-cancel-rec"
          (& cfg)
          structural-magic-verifier)]
      [req
        (txn.default-support-dir-request
          "gen-keep-on-rec-cancel"
          (txn.FileData))]
      (match (txn.publish-support!
        vc2
        (& req)
        structural-magic-verifier
        test-cross-verifier
        rooted.never-cancelled)
        [(PublishSupportErr _) (test.assert-true false "keep-on-cancel pub")]
        [(PublishSupportOk pub)
          (let
            [payload (build-canonical-utf8-record (& pub))]
            [rreq (txn.default-record-commit-request "C.rec" (txn.FileData))]
            [rep
              (txn.commit-support-record!
                pub
                (& payload)
                (& rreq)
                test-record-verifier
                cancel-always)]
            (test.assert-true
              (and
                (not rep.committed)
                (match rep.primary
                  [(Cancelled) true]
                  [_ false])
                (match rep.support-ownership
                  [(OwnershipSharedPublished) true]
                  [_ false]))
              "pre-record cancel keeps support shared and leaves prior record"))]))
    (test.assert-true
      (and
        (string.eq
          (& (read-raw-string (& (join-path (& out) "C.rec"))))
          "prior-cancel")
        (entry-exists? (& (join-path (& out) "gen-keep-on-rec-cancel"))))
      "published support survived pre-record cancel")
    (test.assert-i64-eq
      (dir-entry-count (& out))
      3
      "only gen-fseed, gen-keep-on-rec-cancel, and C.rec remain")
    (cleanup-test-tree (& root))))

;; Globals & workers for concurrent #7616 writers + racing reader test.
(define test-gen-conc-out : String
  "")
(define test-gen-conc-equal : bool
  true)

(define (gen-concurrent-writer [worker-id : i64]) : i64
  (let
    [out : String (string.copy (& test-gen-conc-out))]
    [cfg (txn.default-stage-config)]
    [exec-p : String
      (if test-gen-conc-equal
        (string.copy "ELF!-conc-equal-7616")
        (if (= worker-id 0)
          (string.copy "ELF!-conc-alpha-7616")
          (string.copy "ELF!-conc-beta-different-7616")))]
    [meta-p : String
      (if test-gen-conc-equal
        (string.copy "META-conc-equal-7616")
        (if (= worker-id 0)
          (string.copy "META-conc-alpha-7616")
          (string.copy "META-conc-beta-different-7616")))]
    (for [_i (iterator.range 0 6)]
      (let
        [v
          (make-verified-two-support
            (& out)
            (txn.FileData)
            (& exec-p)
            (& meta-p)
            (& cfg)
            structural-magic-verifier)]
        [dname : String
          (match (txn.canonical-support-dir-name (& v) "gen")
            [(CandidateNameOk s) s]
            [(CandidateNameErr _)
              (let
                [_ (txn.abort-verified! v)]
                (return 11))])]
        [sreq (txn.default-support-dir-request (& dname) (txn.FileData))]
        (match (txn.publish-support!
          v
          (& sreq)
          structural-magic-verifier
          test-cross-verifier
          rooted.never-cancelled)
          [(PublishSupportErr _) (return 12)]
          [(PublishSupportOk pub)
            (let
              [payload (build-canonical-utf8-record (& pub))]
              [rreq
                (txn.default-record-commit-request "CURRENT.rec" (txn.FileData))]
              [rrep
                (txn.commit-support-record!
                  pub
                  (& payload)
                  (& rreq)
                  test-record-verifier
                  rooted.never-cancelled)]
              (unless
                (and
                  rrep.committed
                  (or
                    (txn.record-current? (& rrep))
                    (txn.record-superseded? (& rrep)))
                  (txn.record-fully-clean? (& rrep)))
                (return 13)))])))
    0))

(define (parse-record-support-dir [rec-text : (& str)]) : String
  (let
    [prefix : String "support_dir="]
    [plen : i64 (string.string-length (& prefix))]
    [n : i64 (string.string-length rec-text)]
    [pos : i64 0]
    (while (< pos n)
      (let
        [end : i64 pos]
        (while (and
          (< end n)
          (!= (string.char-at rec-text end) (cast 10 : char)))
          (+= end 1))
        (when
          (and
            (> (- end pos) plen)
            (string.eq (& (string.substring rec-text pos plen)) (& prefix)))
          (return (string.substring rec-text (+ pos plen) (- end (+ pos plen)))))
        (set! pos (+ end 1))))
    ""))

(define (gen-concurrent-reader) : i64
  (let
    [out : String (string.copy (& test-gen-conc-out))]
    (with
      ([rroot (rooted.inspect-root (& out)) rooted.drop-directory])
      (unless
        (rooted.ok? (rooted.directory-status (& rroot)).operation)
        (return 21))
      (for [_i (iterator.range 0 24)]
        (with
          ([rd
              (rooted.open-reader (& rroot) "CURRENT.rec" rooted.continue-read)
              rooted.drop-reader])
          (unless
            (rooted.ok? (rooted.reader-status (& rd)).operation)
            (return 22))
          (let
            [buf : byte_buf.ByteBuf
              (byte_buf.from-array (__tl_make-array u8 4096))]
            (match (rooted.read-into!
              (&mut rd)
              (byte_buf.as-mut-bytes (&mut buf))
              4096
              rooted.continue-read)
              [(Err _) (return 23)]
              [(Ok got)
                (when (<= got 0) (return 24))
                (let
                  [rec-str : String
                    (string.substring (& (byte_buf.to-string buf)) 0 got)]
                  [sdir : String (parse-record-support-dir (& rec-str))]
                  (when (= (string.string-length (& sdir)) 0) (return 25))
                  ;; Reopen referenced immutable support dir via #7530 and prove
                  ;; both declared children exist and match expected prefix.
                  (with
                    ([gdir
                        (rooted.reopen-directory
                          (& rroot)
                          (& sdir)
                          rooted.never-cancelled)
                        rooted.drop-directory])
                    (unless
                      (rooted.ok? (rooted.directory-status (& gdir)).operation)
                      (return 26))
                    (let
                      [list
                        (rooted.list-directory
                          (& gdir)
                          1024
                          8
                          rooted.continue-read)]
                      (unless
                        (and
                          (rooted.ok? list.status.operation)
                          (= list.count 2))
                        (return 27)))
                    (let
                      [_ (rooted.close-directory! (&mut gdir))]
                      unit)))]))
          (let
            [_ (rooted.close-reader! (&mut rd))]
            unit)))
      (let
        [_ (rooted.close-directory! (&mut rroot))]
        unit))
    0))

;; 25. Concurrent equal/different writers + racing reader resolving committed
;;     record via #7530, process-death visibility, and ancestor replacement.
(test
  support-concurrent-writers-racing-reader-and-process-death
  (let
    [root (make-test-root "typelisp-txn-support-conc")]
    [out-eq (join-path (& root) "out-eq")]
    [out-diff (join-path (& root) "out-diff")]
    [cfg (txn.default-stage-config)]
    (make-dir-checked (& out-eq))
    (make-dir-checked (& out-diff))
    ;; Seed initial valid generation in both directories so racing reader always
    ;; observes a valid committed record from tick 0.
    (for [mode (iterator.range 0 2)]
      (let
        [dir : String
          (if (= mode 0)
            (string.copy (& out-eq))
            (string.copy (& out-diff)))]
        [vs
          (make-verified-two-support
            (& dir)
            (txn.FileData)
            "ELF!-conc-equal-7616"
            "META-conc-equal-7616"
            (& cfg)
            structural-magic-verifier)]
        [dn : String
          (match (txn.canonical-support-dir-name (& vs) "gen")
            [(CandidateNameOk s) s]
            [(CandidateNameErr _) (io.panic "conc seed name")])]
        [sreq (txn.default-support-dir-request (& dn) (txn.FileData))]
        (match (txn.publish-support!
          vs
          (& sreq)
          structural-magic-verifier
          test-cross-verifier
          rooted.never-cancelled)
          [(PublishSupportErr _) (test.assert-true false "conc seed pub")]
          [(PublishSupportOk pub)
            (let
              [pl (build-canonical-utf8-record (& pub))]
              [rr
                (txn.default-record-commit-request "CURRENT.rec" (txn.FileData))]
              [rep
                (txn.commit-support-record!
                  pub
                  (& pl)
                  (& rr)
                  test-record-verifier
                  rooted.never-cancelled)]
              (test.assert-true
                (txn.record-fully-clean? (& rep))
                "conc seed committed"))])))
    ;; A. Equal concurrent writers + racing reader.
    (set! test-gen-conc-out (string.copy (& out-eq)))
    (set! test-gen-conc-equal true)
    (match (unsafe
      (thread.spawn gen-concurrent-writer 0))
      [(ThreadSpawnErr _) (test.assert-true false "spawn gen eq 0")]
      [(ThreadSpawnOk w0)
        (match (unsafe
          (thread.spawn gen-concurrent-writer 1))
          [(ThreadSpawnErr _) (test.assert-true false "spawn gen eq 1")]
          [(ThreadSpawnOk w1)
            (let
              [rrc (gen-concurrent-reader)]
              [rc0
                (match (unsafe
                  (thread.join w0))
                  [(ThreadJoinOk c) c]
                  [(ThreadJoinErr _) -1])]
              [rc1
                (match (unsafe
                  (thread.join w1))
                  [(ThreadJoinOk c) c]
                  [(ThreadJoinErr _) -1])]
              (test.assert-i64-eq rc0 0 "equal gen writer 0 ok")
              (test.assert-i64-eq rc1 0 "equal gen writer 1 ok")
              (test.assert-i64-eq
                rrc
                0
                "racing reader always saw valid support"))])])
    (test.assert-i64-eq
      (dir-entry-count (& out-eq))
      2
      "equal concurrent writers left only CURRENT.rec + 1 immutable support dir")
    ;; B. Different concurrent writers + racing reader.
    (set! test-gen-conc-out (string.copy (& out-diff)))
    (set! test-gen-conc-equal false)
    (match (unsafe
      (thread.spawn gen-concurrent-writer 0))
      [(ThreadSpawnErr _) (test.assert-true false "spawn gen diff 0")]
      [(ThreadSpawnOk w0)
        (match (unsafe
          (thread.spawn gen-concurrent-writer 1))
          [(ThreadSpawnErr _) (test.assert-true false "spawn gen diff 1")]
          [(ThreadSpawnOk w1)
            (let
              [rrc (gen-concurrent-reader)]
              [rc0
                (match (unsafe
                  (thread.join w0))
                  [(ThreadJoinOk c) c]
                  [(ThreadJoinErr _) -1])]
              [rc1
                (match (unsafe
                  (thread.join w1))
                  [(ThreadJoinOk c) c]
                  [(ThreadJoinErr _) -1])]
              (test.assert-i64-eq rc0 0 "diff gen writer 0 ok")
              (test.assert-i64-eq rc1 0 "diff gen writer 1 ok")
              (test.assert-i64-eq
                rrc
                0
                "racing reader saw complete verified support"))])])
    ;; Seed + alpha + beta + CURRENT.rec = 4 entries, zero leftover stages.
    (test.assert-i64-eq
      (dir-entry-count (& out-diff))
      4
      "different concurrent writers left only record + immutable support dirs")
    ;; C. Ancestor replacement: rename `anc-out` -> `anc-moved` after
    ;;    verify-stage; BOTH publish-support! AND commit-support-record! keep
    ;;    root authority on `anc-moved` and never touch fake `anc-out`.
    (let
      [anc-out (join-path (& root) "anc-gen-out")]
      [anc-moved (join-path (& root) "anc-gen-moved")]
      (make-dir-checked (& anc-out))
      (let
        [va
          (make-verified-two-support
            (& anc-out)
            (txn.FileData)
            "ELF!-anc-gen"
            "META-anc-gen"
            (& cfg)
            structural-magic-verifier)]
        [moved-rc : i64 (fs.rename-status (& anc-out) (& anc-moved))]
        (if (= moved-rc 0)
          (begin
            (make-dir-checked (& anc-out))
            (write-raw-file
              (& (join-path (& anc-out) "CURRENT.rec"))
              "fake-ancestor-record")
            (let
              [sreq (txn.default-support-dir-request "gen-anc" (txn.FileData))]
              (match (txn.publish-support!
                va
                (& sreq)
                structural-magic-verifier
                test-cross-verifier
                rooted.never-cancelled)
                [(PublishSupportErr _) (test.assert-true false "anc publish")]
                [(PublishSupportOk pub)
                  (let
                    [pl (build-canonical-utf8-record (& pub))]
                    [rr
                      (txn.default-record-commit-request
                        "CURRENT.rec"
                        (txn.FileData))]
                    [rep
                      (txn.commit-support-record!
                        pub
                        (& pl)
                        (& rr)
                        test-record-verifier
                        rooted.never-cancelled)]
                    (test.assert-true
                      (and
                        (txn.record-current? (& rep))
                        (txn.record-fully-clean? (& rep)))
                      "support publish + record cutover followed retained parent"))]))
            (test.assert-true
              (and
                (entry-exists? (& (join-path (& anc-moved) "gen-anc")))
                (entry-exists? (& (join-path (& anc-moved) "CURRENT.rec")))
                (string.eq
                  (&
                    (read-raw-string (& (join-path (& anc-out) "CURRENT.rec"))))
                  "fake-ancestor-record"))
              "retained parent received support+record; fake ancestor untouched"))
          (let
            [sreq (txn.default-support-dir-request "gen-anc" (txn.FileData))]
            (match (txn.publish-support!
              va
              (& sreq)
              structural-magic-verifier
              test-cross-verifier
              rooted.never-cancelled)
              [(PublishSupportErr _) (test.assert-true false "win anc pub")]
              [(PublishSupportOk pub)
                (let
                  [pl (build-canonical-utf8-record (& pub))]
                  [rr
                    (txn.default-record-commit-request
                      "CURRENT.rec"
                      (txn.FileData))]
                  [rep
                    (txn.commit-support-record!
                      pub
                      (& pl)
                      (& rr)
                      test-record-verifier
                      rooted.never-cancelled)]
                  (test.assert-true
                    (txn.record-fully-clean? (& rep))
                    "Windows support+record clean"))])))))
    ;; D. Linux process-death visibility: SIGKILL after support publish & before
    ;;    record cutover leaves old record authoritative and support inert.
    (cfg
      (not windows)
      (let
        [pd-out (join-path (& root) "pd-out")]
        [pd-rec (join-path (& pd-out) "CURRENT.rec")]
        (make-dir-checked (& pd-out))
        (write-raw-file (& pd-rec) "schema=old-v1\n")
        (let
          [pid : i64 (linux-fork)]
          (if (= pid 0)
            (begin
              (let
                [vp
                  (make-verified-two-support
                    (& pd-out)
                    (txn.Namespace)
                    "ELF!-death-gen"
                    "META-death-gen"
                    (& cfg)
                    structural-magic-verifier)]
                [sreq
                  (txn.default-support-dir-request
                    "gen-after-death"
                    (txn.Namespace))]
                (match (txn.publish-support!
                  vp
                  (& sreq)
                  structural-magic-verifier
                  test-cross-verifier
                  rooted.never-cancelled)
                  [(PublishSupportErr _) (linux-kill-self-sigkill)]
                  [(PublishSupportOk _pub)
                    (linux-kill-self-sigkill)
                    (let
                      [_ (txn.abort-published-support! _pub)]
                      unit)]))
              unit)
            (begin
              (let
                [st : i64 (linux-waitpid-status pid)]
                (test.assert-i64-eq
                  (bit-and st 127)
                  9
                  "child died by SIGKILL after support publish"))
              (test.assert-true
                (string.eq (& (read-raw-string (& pd-rec))) "schema=old-v1\n")
                "old record remains authoritative after post-support SIGKILL")
              (test.assert-true
                (string.eq
                  (&
                    (read-raw-string
                      (&
                        (join-path
                          (& (join-path (& pd-out) "gen-after-death"))
                          "tool.bin"))))
                  "ELF!-death-gen")
                "published immutable support remained complete and inert")))))
      unit)
    (cleanup-test-tree (& root))))

;; Globals for deterministic 64 KiB streaming generator across 4 KiB..64 MiB.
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
    [fill : u8 (cast (% (+ test-stream-seed 17) 251) : u8)]
    (for [i (iterator.range 0 take)]
      (byte_buf.bytes-set! buf i fill))
    (-= test-stream-remaining take)
    (+= test-stream-seed 1)
    (txn.StreamBytes take)))

;; Run full stage -> verify -> publish-support! -> collision reuse ->
;; commit-support-record! -> rooted reader verify for `artifact-bytes`,
;; returning (alloc-total-delta, peak-live-delta).
(define (run-streaming-support-generation
  [out-dir : (& str)]
  [dir-name : (& str)]
  [artifact-bytes : i64]) : (Tuple i64 i64)
  (let
    [cfg (txn.default-stage-config)]
    [plan
      (make-single-plan "blob" "big.bin" rooted.RegularFile (txn.FileData) 0)]
    (profile.alloc-reset-peak)
    (let
      [alloc-before : i64 (profile.alloc-total)]
      [live-before : i64 (profile.alloc-live)]
      ;; Pass 1: fresh streaming publish + commit record.
      (match (txn.begin-stage out-dir (& cfg) (& plan) rooted.never-cancelled)
        [(BeginStageErr _) (io.panic "stream begin1")]
        [(BeginStageOk b1)
          (match (txn.begin-populating b1 rooted.never-cancelled)
            [(PopulatingErr _) (io.panic "stream pop1")]
            [(PopulatingOk p1-0)
              (let
                [p1 : txn.PopulatingStage p1-0]
                (set! test-stream-remaining artifact-bytes)
                (set! test-stream-seed 1)
                (unless
                  (txn.report-ok?
                    (&
                      (txn.import-component-from-stream!
                        (&mut p1)
                        "blob"
                        artifact-bytes
                        stream-pattern-source
                        rooted.never-cancelled)))
                  (io.panic "stream import1"))
                (match (txn.seal-stage p1 rooted.never-cancelled)
                  [(SealStageErr _) (io.panic "stream seal1")]
                  [(SealStageOk s1)
                    (match (txn.verify-stage
                      s1
                      txn.accept-all-verifier
                      rooted.never-cancelled)
                      [(VerifyStageErr _) (io.panic "stream verify1")]
                      [(VerifyStageOk v1)
                        (let
                          [sreq
                            (txn.default-support-dir-request
                              dir-name
                              (txn.FileData))]
                          (match (txn.publish-support!
                            v1
                            (& sreq)
                            txn.accept-all-verifier
                            txn.accept-all-cross-verifier
                            rooted.never-cancelled)
                            [(PublishSupportErr _) (io.panic "stream pub1")]
                            [(PublishSupportOk pub1)
                              (let
                                [pl (build-canonical-utf8-record (& pub1))]
                                [rr
                                  (txn.default-record-commit-request
                                    "STREAM.rec"
                                    (txn.FileData))]
                                [rep
                                  (txn.commit-support-record!
                                    pub1
                                    (& pl)
                                    (& rr)
                                    test-record-verifier
                                    rooted.never-cancelled)]
                                (unless
                                  (txn.record-fully-clean? (& rep))
                                  (io.panic "stream rec1")))]))])]))])])
      ;; Pass 2: collision reuse (streams 64 KiB again to verify winner!).
      (match (txn.begin-stage out-dir (& cfg) (& plan) rooted.never-cancelled)
        [(BeginStageErr _) (io.panic "stream begin2")]
        [(BeginStageOk b2)
          (match (txn.begin-populating b2 rooted.never-cancelled)
            [(PopulatingErr _) (io.panic "stream pop2")]
            [(PopulatingOk p2-0)
              (let
                [p2 : txn.PopulatingStage p2-0]
                (set! test-stream-remaining artifact-bytes)
                (set! test-stream-seed 1)
                (unless
                  (txn.report-ok?
                    (&
                      (txn.import-component-from-stream!
                        (&mut p2)
                        "blob"
                        artifact-bytes
                        stream-pattern-source
                        rooted.never-cancelled)))
                  (io.panic "stream import2"))
                (match (txn.seal-stage p2 rooted.never-cancelled)
                  [(SealStageErr _) (io.panic "stream seal2")]
                  [(SealStageOk s2)
                    (match (txn.verify-stage
                      s2
                      txn.accept-all-verifier
                      rooted.never-cancelled)
                      [(VerifyStageErr _) (io.panic "stream verify2")]
                      [(VerifyStageOk v2)
                        (let
                          [sreq
                            (txn.default-support-dir-request
                              dir-name
                              (txn.FileData))]
                          (match (txn.publish-support!
                            v2
                            (& sreq)
                            txn.accept-all-verifier
                            txn.accept-all-cross-verifier
                            rooted.never-cancelled)
                            [(PublishSupportErr _) (io.panic "stream pub2")]
                            [(PublishSupportOk pub2)
                              (unless
                                (match (txn.published-support-report (& pub2)).status
                                  [(SupportReusedExisting) true]
                                  [_ false])
                                (io.panic "stream expected reuse"))
                              (let
                                [_ (txn.abort-published-support! pub2)]
                                unit)]))])]))])])
      (let
        [alloc-delta : i64 (- (profile.alloc-total) alloc-before)]
        [peak-delta : i64 (- (profile.alloc-peak) live-before)]
        (tuple alloc-delta peak-delta)))))

;; 26. Constant streaming allocations and peak memory across 4 KiB..64 MiB.
(test
  support-constant-streaming-memory-4kib-to-64mib
  (let
    [root (make-test-root "typelisp-txn-support-mem")]
    [out-4k (join-path (& root) "out-4k")]
    [out-1m (join-path (& root) "out-1m")]
    [out-64m (join-path (& root) "out-64m")]
    (make-dir-checked (& out-4k))
    (make-dir-checked (& out-1m))
    (make-dir-checked (& out-64m))
    (let
      [m4k (run-streaming-support-generation (& out-4k) "gen-4k" 4096)]
      [m1m (run-streaming-support-generation (& out-1m) "gen-1m" 1048576)]
      [m64m (run-streaming-support-generation (& out-64m) "gen-64m" 67108864)]
      [alloc-4k : i64 (tuple-ref m4k 0)]
      [peak-4k : i64 (tuple-ref m4k 1)]
      [alloc-1m : i64 (tuple-ref m1m 0)]
      [peak-1m : i64 (tuple-ref m1m 1)]
      [alloc-64m : i64 (tuple-ref m64m 0)]
      [peak-64m : i64 (tuple-ref m64m 1)]
      ;; Total allocations and peak live memory must remain bounded by the
      ;; 64 KiB streaming buffer + O(component count), NEVER scaling with 64 MiB.
      (test.assert-true
        (and (< peak-4k 2097152) (< peak-1m 2097152) (< peak-64m 2097152))
        "peak memory stays strictly under 2 MiB across 4 KiB..64 MiB")
      (test.assert-true
        (and (< alloc-4k 4194304) (< alloc-1m 4194304) (< alloc-64m 4194304))
        "total allocations stay constant (< 4 MiB) across 4 KiB..64 MiB")
      (test.assert-true
        (<= (- alloc-64m alloc-4k) 1048576)
        "64 MiB total alloc delta vs 4 KiB is bounded (< 1 MiB)"))
    (cleanup-test-tree (& root))))

(cfg
  (not windows)
  (define (linux-probe-next-fd [path : (& str)]) : i64
    (let
      [cpath (io.c-string path)]
      [fd : i64
        (unsafe
          (syscall
            2
            (cast
              (ptr->int (ptr-cast (__tl_array-data cpath) : (Ptr u8)))
              : i64)
            0
            0))]
      (when
        (>= fd 0)
        (let
          [_ : i64
            (unsafe
              (syscall 3 fd))]
          unit))
      fd)))

(cfg
  (not windows)
  (define (linux-lower-nofile-limit! [cur : i64]) : i64
    (let
      [rl : (__tl_dyn-array i64) (__tl_make-array i64 2)]
      [g : i64
        (unsafe
          (syscall
            97
            7
            (cast (ptr->int (ptr-cast (__tl_array-data rl) : (Ptr i64))) : i64)))]
      (when (< g 0) (return g))
      (let
        [old-cur : i64 (array-ref rl 0)]
        (when (< cur old-cur) (set! (array-ref rl 0) cur))
        (unsafe
          (syscall
            160
            7
            (cast (ptr->int (ptr-cast (__tl_array-data rl) : (Ptr i64))) : i64)))))))

;; Globals for Linux EMFILE post-rename observation regression test.
(define test-emfile-dummy-path : String
  "")
(define test-emfile-cancel-calls : i64
  0)
(define test-emfile-triggered : bool
  false)
(define test-emfile-hit-limit : bool
  false)

;; Safe stdlib-only `(-> bool)` hook (zero raw syscalls): right before
;; `renameat2` (3rd cancel poll in `FileData` `SupportDirectory` mode), exhaust
;; the forked child's lowered `RLIMIT_NOFILE` so any post-rename `openat2`
;; would fail with `EMFILE`.
(define (exhaust-fds-before-rename-hook) : bool
  (+= test-emfile-cancel-calls 1)
  (when
    (= test-emfile-cancel-calls 3)
    (set! test-emfile-triggered true)
    (for [_i (iterator.range 0 64)]
      (let
        [tok : i64
          (unsafe
            (io.file-open-status (string.copy (& test-emfile-dummy-path)) 0))]
        (when
          (< tok 0)
          (when (= tok -24) (set! test-emfile-hit-limit true))
          (break)))))
  false)

;; Globals for relocated-stage defense-in-depth check in `cross-verify`.
(define test-reloc-src : String
  "")
(define test-reloc-dst : String
  "")
(define test-reloc-reject? : bool
  false)

(define (relocate-stage-cross-verifier
  [_input : (& txn.CrossVerifyInput)]
  [_dir : (& rooted.Directory)]) : txn.VerifierDecision
  (when
    (!= (fs.rename-status (& test-reloc-src) (& test-reloc-dst)) 0)
    (return (txn.VerifierReject -999)))
  (if test-reloc-reject?
    (txn.VerifierReject -77)
    (txn.VerifierAccept 7616)))

;; 27. Regression for Finding 1: Linux `SupportDirectory` publication uses
;;     `publish-entry!` as a single non-retracting linearization point (no
;;     post-rename observation open or move-back), closes `stage-dir` cleanly
;;     without calling `cleanup-with-stage-dir!`, and gates `SupportDirectory`
;;     cleanup unlinks on `stage-identity`.
(test
  support-dir-linux-no-retraction-and-identity-gated-cleanup
  (let
    [root (make-test-root "typelisp-txn-support-noretract")]
    [out (join-path (& root) "out")]
    [dummy (join-path (& root) "dummy.txt")]
    [cfg (txn.default-stage-config)]
    (make-dir-checked (& out))
    (write-raw-file (& dummy) "fd-filler")
    ;; Part A (Linux): Exhaust all free fds right before `renameat2` in an
    ;; isolated forked child so any post-rename `openat2` would hit `EMFILE`.
    ;; Publication must still succeed fresh with zero retraction or unlink.
    (cfg
      (not windows)
      (let
        [out-emfile (join-path (& root) "out-emfile")]
        (make-dir-checked (& out-emfile))
        (let
          [pid : i64 (linux-fork)]
          (if (= pid 0)
            (let
              [v
                (make-verified-two-support
                  (& out-emfile)
                  (txn.FileData)
                  "ELF!-emfile-tool"
                  "M{\"emfile\":true}"
                  (& cfg)
                  txn.accept-all-verifier)]
              [next-fd : i64 (linux-probe-next-fd (& dummy))]
              (when (< next-fd 0) (io.linux-exit 11))
              (when
                (< (linux-lower-nofile-limit! (+ next-fd 8)) 0)
                (io.linux-exit 12))
              (set! test-emfile-dummy-path (string.copy (& dummy)))
              (set! test-emfile-cancel-calls 0)
              (set! test-emfile-triggered false)
              (set! test-emfile-hit-limit false)
              (let
                [req
                  (txn.default-support-dir-request "gen-emfile" (txn.FileData))]
                (match (txn.publish-support!
                  v
                  (& req)
                  txn.accept-all-verifier
                  test-cross-verifier
                  exhaust-fds-before-rename-hook)
                  [(PublishSupportErr _) (io.linux-exit 13)]
                  [(PublishSupportOk pub)
                    (unless test-emfile-triggered (io.linux-exit 14))
                    (unless test-emfile-hit-limit (io.linux-exit 15))
                    (unless
                      (match (txn.published-support-report (& pub)).status
                        [(SupportPublishedFresh) true]
                        [_ false])
                      (io.linux-exit 16))
                    (unless
                      (match (txn.published-support-report (& pub)).ownership
                        [(OwnershipSharedPublished) true]
                        [_ false])
                      (io.linux-exit 17))
                    (let
                      [_ (txn.abort-published-support! pub)]
                      (io.linux-exit 0))])))
            (let
              [st : i64 (linux-waitpid-status pid)]
              [exit-code : i64 (/ (bit-and st 65280) 256)]
              (test.assert-i64-eq
                (bit-and st 127)
                0
                "emfile child exited normally")
              (test.assert-i64-eq
                exit-code
                0
                "emfile post-rename observation immunity child succeeded")
              (test.assert-true
                (string.eq
                  (&
                    (read-raw-string
                      (&
                        (join-path
                          (& (join-path (& out-emfile) "gen-emfile"))
                          "tool.bin"))))
                  "ELF!-emfile-tool")
                "published tool.bin intact after EMFILE right before rename")
              (test.assert-true
                (string.eq
                  (&
                    (read-raw-string
                      (&
                        (join-path
                          (& (join-path (& out-emfile) "gen-emfile"))
                          "info.dat"))))
                  "M{\"emfile\":true}")
                "published info.dat intact after EMFILE right before rename")))))
      unit)
    ;; Part B: Injected post-publish errors (`SupportFaultParentFlushFailure`
    ;; on Linux Namespace, `SupportFaultCleanupCloseFailure` on all platforms)
    ;; never retract or unlink published support.
    (let
      [v-close
        (make-verified-two-support
          (& out)
          (txn.FileData)
          "ELF!-post-close"
          "M{\"c\":1}"
          (& cfg)
          txn.accept-all-verifier)]
      [sname (string.copy (txn.verified-stage-name (& v-close)))]
      [req-close
        (txn.SupportPublishRequest
          (txn.SupportDirectory (string.copy "gen-post-close"))
          (txn.FileData)
          (txn.SupportFaultCleanupCloseFailure))]
      (match (txn.publish-support!
        v-close
        (& req-close)
        txn.accept-all-verifier
        test-cross-verifier
        rooted.never-cancelled)
        [(PublishSupportErr _)
          (test.assert-true
            false
            "stage-close failure after publish still returns PublishedSupport")]
        [(PublishSupportOk pub)
          (let
            [rep (txn.published-support-report (& pub))]
            (test.assert-true
              (and
                (match rep.status
                  [(SupportPublishedFresh) true]
                  [_ false])
                (match rep.ownership
                  [(OwnershipSharedPublished) true]
                  [_ false])
                (match rep.cleanup.stage-close
                  [(CloseFailure) true]
                  [_ false])
                (not (txn.cleanup-ok? (& rep.cleanup))))
              "post-publish stage-close failure reported independently"))
          (let
            [_ (txn.abort-published-support! pub)]
            unit)])
      (test.assert-true
        (not (entry-exists? (& (join-path (& out) (& sname)))))
        "stage name not retracted after post-publish close error")
      (test.assert-true
        (string.eq
          (&
            (read-raw-string
              (&
                (join-path (& (join-path (& out) "gen-post-close")) "tool.bin"))))
          "ELF!-post-close")
        "published tool.bin survives post-publish stage-close failure"))
    (cfg
      (not windows)
      (let
        [v-flush
          (make-verified-two-support
            (& out)
            (txn.Namespace)
            "ELF!-post-flush"
            "M{\"f\":1}"
            (& cfg)
            txn.accept-all-verifier)]
        [sname (string.copy (txn.verified-stage-name (& v-flush)))]
        [req-flush
          (txn.SupportPublishRequest
            (txn.SupportDirectory (string.copy "gen-post-flush"))
            (txn.Namespace)
            (txn.SupportFaultParentFlushFailure))]
        (match (txn.publish-support!
          v-flush
          (& req-flush)
          txn.accept-all-verifier
          test-cross-verifier
          rooted.never-cancelled)
          [(PublishSupportOk pub)
            (let
              [_ (txn.abort-published-support! pub)]
              (test.assert-true false "parent flush failure must fail"))]
          [(PublishSupportErr rep)
            (test.assert-true
              (and
                (match rep.status
                  [(SupportDurabilityFailed) true]
                  [_ false])
                (match rep.ownership
                  [(OwnershipSharedPublished) true]
                  [_ false]))
              "post-publish parent flush failure reports shared ownership")])
        (test.assert-true
          (not (entry-exists? (& (join-path (& out) (& sname)))))
          "stage name not retracted after post-publish parent flush failure")
        (test.assert-true
          (string.eq
            (&
              (read-raw-string
                (&
                  (join-path
                    (& (join-path (& out) "gen-post-flush"))
                    "tool.bin"))))
            "ELF!-post-flush")
          "published tool.bin survives post-publish parent flush failure"))
      unit)
    ;; Part C (Linux): If stage is moved to another name before publication
    ;; (both when cross-verify accepts and when cross-verify rejects),
    ;; `SupportDirectory` cleanup sees `stage-identity` failure and MUST NOT
    ;; unlink any files out of the moved directory.
    (cfg
      (not windows)
      (for [subcase (iterator.range 0 2)]
        (let
          [target-name
            (if (= subcase 0)
              (string.copy "gen-reloc-accept")
              (string.copy "gen-reloc-reject"))]
          [v
            (make-verified-two-support
              (& out)
              (txn.FileData)
              "ELF!-reloc-keep"
              "M{\"keep\":1}"
              (& cfg)
              txn.accept-all-verifier)]
          [sname (string.copy (txn.verified-stage-name (& v)))]
          [stage-path (join-path (& out) (& sname))]
          [moved-path (join-path (& out) (& target-name))]
          [req (txn.default-support-dir-request (& target-name) (txn.FileData))]
          (set! test-reloc-src (string.copy (& stage-path)))
          (set! test-reloc-dst (string.copy (& moved-path)))
          (set! test-reloc-reject? (= subcase 1))
          (match (txn.publish-support!
            v
            (& req)
            txn.accept-all-verifier
            relocate-stage-cross-verifier
            rooted.never-cancelled)
            [(PublishSupportOk pub)
              (let
                [_ (txn.abort-published-support! pub)]
                (test.assert-true false "relocated stage must fail publish"))]
            [(PublishSupportErr rep)
              (test.assert-true
                (match rep.cleanup.stage-identity
                  [(NotFound) true]
                  [_ false])
                "relocated support-dir cleanup detects missing stage-identity")
              (test.assert-true
                (match rep.cleanup.unlink-components
                  [(Closed) true]
                  [_ false])
                "relocated support-dir cleanup skipped component unlinks")
              (test.assert-true
                (not (txn.cleanup-ok? (& rep.cleanup)))
                "relocated support-dir cleanup failure not hidden")])
          (test.assert-true
            (string.eq
              (& (read-raw-string (& (join-path (& moved-path) "tool.bin"))))
              "ELF!-reloc-keep")
            "moved directory tool.bin not unlinked when stage-identity failed")
          (test.assert-true
            (string.eq
              (& (read-raw-string (& (join-path (& moved-path) "info.dat"))))
              "M{\"keep\":1}")
            "moved directory info.dat not unlinked when stage-identity failed")))
      unit)
    (cleanup-test-tree (& root))))

;; 28. Regression for Finding 2: `validate-utf8-record-bytes` rejects trailing
;;     `/..`, trailing `\..`, standalone `..` token/segment, and single leading
;;     `\` after token boundaries, while accepting valid canonical records.
(test
  record-utf8-path-hygiene-trailing-dotdot-and-leading-backslash
  (let
    [root (make-test-root "typelisp-txn-record-hygiene")]
    [out (join-path (& root) "out")]
    [cfg (txn.default-stage-config)]
    (make-dir-checked (& out))
    (let
      [bad-payloads : (__tl_dyn-array String) (__tl_make-array String 14)]
      (set! (array-ref bad-payloads 0) (string.copy "dir=foo/..\n"))
      (set! (array-ref bad-payloads 1) (string.copy "dir=foo/.."))
      (set! (array-ref bad-payloads 2) (string.copy "dir=foo/.. next=1\n"))
      (set! (array-ref bad-payloads 3) (string.copy "dir=\"foo/..\"\n"))
      (set! (array-ref bad-payloads 4) (string.copy "dir=foo\\..\n"))
      (set! (array-ref bad-payloads 5) (string.copy "dir=foo\\.."))
      (set! (array-ref bad-payloads 6) (string.copy "dir=..\n"))
      (set! (array-ref bad-payloads 7) (string.copy "dir=.."))
      (set! (array-ref bad-payloads 8) (string.copy ".."))
      (set! (array-ref bad-payloads 9) (string.copy "dir=\"..\"\n"))
      (set! (array-ref bad-payloads 10) (string.copy "path=\\Windows\\foo\n"))
      (set! (array-ref bad-payloads 11) (string.copy "path: \\Windows\\foo\n"))
      (set! (array-ref bad-payloads 12) (string.copy "\\Windows\\foo\n"))
      (set!
        (array-ref bad-payloads 13)
        (string.copy "path=\"\\Windows\\foo\"\n"))
      (for [i (iterator.range 0 14)]
        (let
          [v
            (make-verified-two-support
              (& out)
              (txn.FileData)
              "ELF!-hygiene"
              "M{\"h\":1}"
              (& cfg)
              txn.accept-all-verifier)]
          [sreq (txn.default-support-dir-request "gen-hygiene" (txn.FileData))]
          (match (txn.publish-support!
            v
            (& sreq)
            txn.accept-all-verifier
            test-cross-verifier
            rooted.never-cancelled)
            [(PublishSupportErr _) (test.assert-true false "hygiene pub ok")]
            [(PublishSupportOk pub)
              (let
                [refs (txn.build-record-support-refs (& pub))]
                [bad
                  (txn.CommitRecordPayload
                    (string.copy "typelisp.test.gen")
                    1
                    (txn.RecordUtf8Canonical)
                    refs
                    (byte_buf.from-string
                      (string.copy (& (array-ref bad-payloads i)))))]
                [rreq
                  (txn.default-record-commit-request "H.rec" (txn.FileData))]
                [rep
                  (txn.commit-support-record!
                    pub
                    (& bad)
                    (& rreq)
                    txn.accept-all-verifier
                    rooted.never-cancelled)]
                (test.assert-true
                  (and
                    (match rep.status
                      [(RecordInvalidInput) true]
                      [_ false])
                    (match rep.primary
                      [(RecordContainsForbiddenPath) true]
                      [_ false])
                    (not rep.committed))
                  "forbidden record-byte path pattern rejected"))]))))
    ;; Valid control 1: canonical record with safe dot/relative forms accepted.
    (let
      [v-ok
        (make-verified-two-support
          (& out)
          (txn.FileData)
          "ELF!-hygiene"
          "M{\"h\":1}"
          (& cfg)
          txn.accept-all-verifier)]
      [sreq (txn.default-support-dir-request "gen-hygiene" (txn.FileData))]
      (match (txn.publish-support!
        v-ok
        (& sreq)
        txn.accept-all-verifier
        test-cross-verifier
        rooted.never-cancelled)
        [(PublishSupportErr _)
          (test.assert-true false "hygiene control pub ok")]
        [(PublishSupportOk pub)
          (let
            [refs (txn.build-record-support-refs (& pub))]
            [good-text : String
              "schema=typelisp.test.gen\nversion=1.2.3\nname=a..b.bin\nrange=1..10\nrel=gen-hygiene/tool.bin\ndotfile=.hidden\nellipsis=...\n"]
            [good
              (txn.CommitRecordPayload
                (string.copy "typelisp.test.gen")
                1
                (txn.RecordUtf8Canonical)
                refs
                (byte_buf.from-string (string.copy (& good-text))))]
            [rreq (txn.default-record-commit-request "H.rec" (txn.FileData))]
            [rep
              (txn.commit-support-record!
                pub
                (& good)
                (& rreq)
                test-record-verifier
                rooted.never-cancelled)]
            (test.assert-true
              (txn.record-fully-clean? (& rep))
              "valid canonical record with safe dot/relative tokens accepted"))]))
    ;; Valid control 2: standard `build-canonical-utf8-record` still accepted.
    (let
      [v-ok2
        (make-verified-two-support
          (& out)
          (txn.FileData)
          "ELF!-hygiene"
          "M{\"h\":1}"
          (& cfg)
          txn.accept-all-verifier)]
      [sreq (txn.default-support-dir-request "gen-hygiene" (txn.FileData))]
      (match (txn.publish-support!
        v-ok2
        (& sreq)
        txn.accept-all-verifier
        test-cross-verifier
        rooted.never-cancelled)
        [(PublishSupportErr _)
          (test.assert-true false "hygiene control2 pub ok")]
        [(PublishSupportOk pub)
          (let
            [good (build-canonical-utf8-record (& pub))]
            [rreq (txn.default-record-commit-request "H2.rec" (txn.FileData))]
            [rep
              (txn.commit-support-record!
                pub
                (& good)
                (& rreq)
                test-record-verifier
                rooted.never-cancelled)]
            (test.assert-true
              (txn.record-fully-clean? (& rep))
              "standard canonical UTF-8 record accepted"))]))
    (cleanup-test-tree (& root))))