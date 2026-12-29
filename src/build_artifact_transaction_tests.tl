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
(import stdlib.string)
(import stdlib.str_cat_runtime as cat)
(import stdlib.test)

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
        (syscall 90 (cast (ptr->int (io.array-const-ptr cpath)) : i64) mode)))))

(cfg
  (not windows)
  (define (linux-link-status [old-path : (& str)] [new-path : (& str)]) : i64
    (let
      [old-c (io.c-string old-path)]
      [new-c (io.c-string new-path)]
      (unsafe
        (syscall
          86
          (cast (ptr->int (io.array-const-ptr old-c)) : i64)
          (cast (ptr->int (io.array-const-ptr new-c)) : i64))))))

(cfg
  (not windows)
  (define (linux-symlink-status [target : (& str)] [link-path : (& str)]) : i64
    (let
      [target-c (io.c-string target)]
      [link-c (io.c-string link-path)]
      (unsafe
        (syscall
          88
          (cast (ptr->int (io.array-const-ptr target-c)) : i64)
          (cast (ptr->int (io.array-const-ptr link-c)) : i64))))))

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