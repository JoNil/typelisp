;; Authoritative v2 package generation tests (#7412 / #7616 / #7664):
;; - strict canonical v2 record codec (bin + staticlib, zero forbidden paths,
;;   legacy v1 & `external` rejection);
;; - `#7616` immutable support publication, collision reuse, corrupt-winner
;;   recovery, and move-only `VerifiedSupportGeneration` resolution;
;; - pre-commit fault isolation vs separate post-commit view failure outcome;
;; - poisoned/deleted conventional views never invalidate freshness;
;; - Linux + Windows coexistence sharing one immutable host-TLCI generation;
;; - `#7664` run-snapshot handoff executing exact built generation under
;;   concurrent record swap and poisoned view.
(import build_artifact_generation as gen)
(import build_artifact_transaction as txn)
(import build_consumer_snapshot as snap)
(import build_package_generation as pg)
(import compiler_abi)
(import compiler_archive as archive)
(import compiler_backend_state as target_state)
(import compiler_build_identity as identity)
(import compiler_ffi_abi as ffi_abi)
(import compiler_object_archive as obj_archive)
(import compiler_tli_codec as codec)
(import compiler_tli_types as tli)
(import ffi_header_core as ffi_header)
(import stdlib.byte_buf)
(import stdlib.crypto_sha256 as sha)
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.process)
(import stdlib.string)
(import stdlib.str_cat)
(import stdlib.test)
(import stdlib.thread)
(import stdlib.vector)
(import (vector.vector String) as test_svec)
(import (vector.vector ffi_abi.FfiAbiType core) as test_type_vec)
(import (vector.vector ffi_abi.FfiAbiStruct core) as test_struct_vec)
(import (vector.vector ffi_abi.FfiAbiExport core) as test_export_vec)

(define (temp-dir) : String
  (match (fs.try-create-temp-dir "typelisp-generation")
    [(OkIoString path) path]
    [(ErrIoString why) (io.panic (io.error-message why))]))

(define (names-in [dir : (& str)]) : (__tl_dyn-array String)
  (with
    ([root (gen.inspect-root dir) rooted.drop-directory])
    (unless
      (rooted.ok? (gen.dir-outcome (& root)))
      (return (__tl_make-array String 0)))
    (let
      [listed (gen.list-names (& root))]
      (if (rooted.ok? (rooted.close-directory! (&mut root)))
        (match listed
          [(Listed names) names]
          [_ (__tl_make-array String 0)])
        (__tl_make-array String 0)))))

(define (remove-tree [path : (& str)]) : unit
  (when
    (= (fs.file-kind-status-no-follow path) fs.fs-file-kind-directory-code)
    (let
      [names : (__tl_dyn-array String) (names-in path)]
      (for [name (& names)]
        (remove-tree (& (gen.join-child path name)))))
    (let
      [_ (fs.try-remove-dir-if-exists path)]
      unit))
  (let
    [_ (fs.try-remove-file-if-exists path)]
    unit))

(define (read-text [path : (& str)]) : String
  (match (io.try-read-file path)
    [(OkIoBytes bytes) (byte_buf.bytes-to-string (byte_buf.as-bytes (& bytes)))]
    [(ErrIoBytes _) (string.copy "<missing>")]))

(define (write-text [path : (& str)] [text : (& str)]) : unit
  (test.assert-true
    (io.result-unit-ok? (io.try-write-file path (byte_buf.str-as-bytes text)))
    (str_cat.str-cat "write " (string.copy path))))

(define (expect [actual : (& str)] [expected : (& str)] [what : (& str)]) : unit
  (test.assert-true
    (string.eq actual expected)
    (str_cat.str-cat
      (string.copy what)
      ": expected "
      (string.copy expected)
      ", got "
      (string.copy actual))))

(define (move! [from : (& str)] [to : (& str)]) : unit
  (test.assert-true (io.result-unit-ok? (fs.try-rename from to)) "rename"))

(define (make-dir-link! [link : (& str)] [target : (& str)]) : unit
  (test.assert-true
    (process.result-success?
      (process.output
        (cfg
          windows
          (process.command
            "C:\\Windows\\System32\\cmd.exe"
            (process.args-cons
              "/D"
              (process.args-cons
                "/C"
                (process.args-cons
                  "mklink"
                  (process.args-cons
                    "/J"
                    (process.args-cons
                      (string.replace (string.copy link) "/" "\\")
                      (process.args-cons
                        (string.replace (string.copy target) "/" "\\")
                        (process.args-empty))))))))
          (process.command
            "/bin/ln"
            (process.args-cons
              "-s"
              (process.args-cons
                (string.copy target)
                (process.args-cons (string.copy link) (process.args-empty))))))))
    (str_cat.str-cat "link " (string.copy link))))

(define (restore-link! [link : (& str)] [target : (& str)]) : unit
  (test.assert-true
    (io.result-unit-ok?
      (cfg windows (fs.try-remove-dir link) (fs.try-remove-file link)))
    "remove link")
  (move! target link))

(define (malformed? [text : String]) : bool
  (match (pg.decode text)
    [(Malformed _) true]
    [_ false]))

(define (seal [body : (& str)]) : String
  (str_cat.str-cat
    (string.copy body)
    "end "
    (gen.bytes-digest (byte_buf.str-as-bytes body))
    "\n"))

(define (sha-digest-of [text : (& str)]) : sha.Sha256Digest
  (match (sha.digest (byte_buf.str-as-bytes text))
    [(Sha256FinalizeOk d) d]
    [(Sha256FinalizeErr _) (io.panic "sha256 failed")]))

(define (txn-binding
  [role : (& str)]
  [name : (& str)]
  [text : (& str)]
  [mode : rooted.FileMode]) : txn.ComponentBinding
  (txn.ComponentBinding
    (string.copy role)
    (string.copy name)
    (string.string-length text)
    (sha-digest-of text)
    mode
    0))

(define (sample-bin-meta [debug? : bool]) : pg.RecordMeta
  (pg.RecordMeta
    "bin"
    "app"
    "dev"
    (if debug?
      "x86_64-pc-windows-msvc"
      "x86_64-unknown-linux-gnu")
    "0"
    (pg.debug-token debug?)
    "0123456789abcdef0123456789abcdef01234567"
    (pg.host-binding)
    (gen.bytes-digest (byte_buf.str-as-bytes "inputs"))))

(define (sample-bin-record [debug? : bool]) : pg.Record
  (let
    [count : i64
      (if debug?
        5
        4)]
    [runtime : (__tl_dyn-array txn.ComponentBinding)
      (__tl_make-array txn.ComponentBinding count)]
    (if debug?
      (begin
        (set!
          (array-ref runtime 0)
          (txn-binding "assembly" "a.s" "asm" rooted.RegularFile))
        (set!
          (array-ref runtime 1)
          (txn-binding "debug-symbols" "r.pdb" "pdb" rooted.RegularFile))
        (set!
          (array-ref runtime 2)
          (txn-binding "object" "o.obj" "obj" rooted.RegularFile))
        (set!
          (array-ref runtime 3)
          (txn-binding "runtime" "r.exe" "exe" rooted.ExecutableFile))
        (set!
          (array-ref runtime 4)
          (txn-binding
            "runtime-inputs"
            "f.runtime-inputs"
            "in"
            rooted.RegularFile)))
      (begin
        (set!
          (array-ref runtime 0)
          (txn-binding "assembly" "a.s" "asm" rooted.RegularFile))
        (set!
          (array-ref runtime 1)
          (txn-binding "object" "o.o" "obj" rooted.RegularFile))
        (set!
          (array-ref runtime 2)
          (txn-binding "runtime" "r" "exe" rooted.ExecutableFile))
        (set!
          (array-ref runtime 3)
          (txn-binding
            "runtime-inputs"
            "f.runtime-inputs"
            "in"
            rooted.RegularFile))))
    (pg.Record
      (sample-bin-meta debug?)
      (__tl_make-array txn.ComponentBinding 0)
      runtime
      (__tl_make-array txn.ComponentBinding 0))))

(define (mutate [text : (& str)] [old : (& str)] [new : (& str)]) : String
  (let
    [end : i64 (- (string.string-length text) 70)]
    [body : String (string.substring text 0 end)]
    [at : i64 -1]
    (for [i (iterator.range 0 (string.string-length (& body)))]
      (when
        (and (< at 0) (string.is-string-prefix-at (& body) old i))
        (set! at i)))
    (test.assert-true
      (>= at 0)
      (str_cat.str-cat "mutation target " (string.copy old)))
    (seal
      (&
        (str_cat.str-cat
          (string.substring (& body) 0 at)
          (string.copy new)
          (string.substring
            (& body)
            (+ at (string.string-length old))
            (-
              (string.string-length (& body))
              (+ at (string.string-length old)))))))))

(test
  package-generation-record-v2-codec-is-strict
  (for [shape (iterator.range 0 2)]
    (let
      [record (sample-bin-record (= shape 1))]
      [text : String (pg.encode (& record))]
      (test.assert-true
        (txn.failure-ok?
          (txn.validate-utf8-record-bytes (byte_buf.str-as-bytes (& text))))
        "v2 record passes #7616 utf8 path hygiene")
      (match (pg.decode (string.copy (& text)))
        [(Admitted back)
          (expect (& (pg.encode (& back))) (& text) "round trip")]
        [(Malformed why)
          (test.assert-true false (str_cat.str-cat "decode: " why))]
        [(Absent) (test.assert-true false "absent")])))
  (let
    [text : String (pg.encode (& (sample-bin-record false)))]
    (test.assert-false
      (malformed? (string.copy (& text)))
      "canonical v2 record")
    (test.assert-true
      (malformed? (str_cat.str-cat (string.copy (& text)) "x"))
      "trailing bytes")
    (test.assert-true
      (malformed?
        (string.substring (& text) 0 (- (string.string-length (& text)) 1)))
      "truncated")
    (test.assert-true
      (malformed? (mutate (& text) "generation v2" "generation v1"))
      "legacy v1 header rejected")
    (test.assert-true
      (malformed?
        (string.copy
          "typelisp library generation v1\nmetadata 0000000000000000000000000000000000000000000000000000000000000000 2\n"))
      "legacy library v1 rejected")
    (test.assert-true
      (malformed? (mutate (& text) "object o.o" "objects o.o"))
      "unknown role")
    (test.assert-true
      (malformed? (mutate (& text) "object o.o" "object a.s"))
      "duplicate name")
    (test.assert-true
      (malformed? (mutate (& text) "runtime r " "runtime ../r "))
      "multi-component name")
    (test.assert-true
      (malformed? (mutate (& text) "package app" "package /abs/app"))
      "absolute path forbidden")
    (test.assert-true
      (malformed? (mutate (& text) "object o.o 3" "object o.o 03"))
      "non-canonical size")
    (test.assert-true
      (malformed? (mutate (& text) "object o.o 3" "object o.o 4"))
      "generation id mismatch")
    (test.assert-true
      (malformed? (mutate (& text) "0755 0" "0644 0"))
      "non-executable bin runtime rejected")
    (test.assert-true
      (malformed? (mutate (& text) "runtime " "external -\nruntime "))
      "legacy external record line is malformed")
    (test.assert-true
      (malformed? (mutate (& text) "object o.o" "object  o.o"))
      "double space")
    (test.assert-true
      (malformed?
        (str_cat.str-cat
          (string.substring (& text) 0 (- (string.string-length (& text)) 2))
          "0\n"))
      "trailer digest")
    (let
      [dir (temp-dir)]
      [path : String (fs.path-join (& dir) "app.generation")]
      (match (pg.read-record (& path))
        [(Absent) unit]
        [_ (test.assert-true false "missing record is absent")])
      (let
        [big : String ""]
        (for [_ (iterator.range 0 50)]
          (set!
            big
            (str_cat.str-cat
              big
              (string.copy
                "xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx"))))
        (write-text (& path) (& big)))
      (match (pg.read-record (& path))
        [(Malformed _) unit]
        [_ (test.assert-true false "oversized record is malformed")])
      (remove-tree (& dir)))))

(define (build-bin-scratch [out : (& str)] [runtime : (& str)]) : (__tl_dyn-array
    pg.Component)
  (let
    [scratch : String
      (match (pg.create-build-scratch! out)
        [(ScratchOk path) path]
        [(ScratchErr why) (io.panic why)])]
    [names : (Array String 4) (array "a.s" "o.o" "r" "f.runtime-inputs")]
    [roles : (Array String 4)
      (array "assembly" "object" "runtime" "runtime-inputs")]
    [views : (Array String 4)
      (array "app.s" "app.o" "app" "app.runtime-inputs")]
    [out-components : (__tl_dyn-array pg.Component)
      (__tl_make-array pg.Component 4)]
    (for [i (iterator.range 0 4)]
      (let
        [path : String (gen.join-child (& scratch) (& (array-ref names i)))]
        (write-text
          (& path)
          (&
            (str_cat.str-cat
              (string.copy (& (array-ref roles i)))
              ":"
              (string.copy runtime))))
        (set!
          (array-ref out-components i)
          (pg.Component
            (string.copy (& (array-ref roles i)))
            path
            (gen.join-child out (& (array-ref views i)))))))
    out-components))

(define (bin-pub [out : (& str)] [components : (__tl_dyn-array pg.Component)]) : pg.BinPublication
  (pg.BinPublication
    (string.copy out)
    (pg.record-path (& (gen.join-child out "app")))
    (sample-bin-meta false)
    components
    ""))

(define (commit-text [result : (& pg.Committed)]) : String
  (match result
    [(Committed) (string.copy "committed")]
    [(CommitFailed why) (str_cat.str-cat "failed: " (string.copy why))]
    [(ViewsFailed why) (str_cat.str-cat "views: " (string.copy why))]))

(define (commit-bin-status
  [out : (& str)]
  [runtime : (& str)]
  [faults : (& pg.PublishFaults)]) : String
  (let
    [components (build-bin-scratch out runtime)]
    [scratch : String (gen.host-dirname (& (array-ref components 0).scratch))]
    [p : pg.BinPublication (bin-pub out components)]
    [status : String
      (match (pg.commit-bin-with-faults! (& p) faults pg.never-cancel)
        [(BinCommitted vgen)
          (let
            [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
            (string.copy "committed"))]
        [(BinCommitFailed why) (str_cat.str-cat "failed: " why)]
        [(BinViewsFailed vgen why)
          (let
            [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
            (str_cat.str-cat "views: " why))])]
    (test.assert-false
      (gen.absent? (& scratch))
      "commit-bin preserves caller scratch until explicit cleanup")
    (test.assert-true (pg.remove-scratch! (& scratch)) "remove scratch")
    status))

(define (current [out : (& str)]) : pg.Record
  (match (pg.read-record (& (pg.record-path (& (gen.join-child out "app")))))
    [(Admitted record) record]
    [(Malformed why) (io.panic (str_cat.str-cat "record malformed: " why))]
    [(Absent) (io.panic "record absent")]))

(define (bin-fresh-with-debug?
  [out : (& str)]
  [runtime : (& str)]
  [has-debug? : bool]) : bool
  (let
    [adm (pg.read-record (& (pg.record-path (& (gen.join-child out "app")))))]
    [meta (sample-bin-meta has-debug?)]
    [asm (str_cat.str-cat "assembly:" (string.copy runtime))]
    (match (pg.resolve-fresh-bin-generation!
      out
      (& adm)
      (& meta)
      has-debug?
      (& asm)
      pg.never-cancel)
      [(BinFresh vgen)
        (let
          [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
          true)]
      [(BinStale) false])))

(define (bin-fresh? [out : (& str)] [runtime : (& str)]) : bool
  (bin-fresh-with-debug? out runtime false))

(define (generation-count [out : (& str)]) : i64
  (let
    [count : i64 0]
    [names : (__tl_dyn-array String) (names-in (& (pg.generations-dir out)))]
    (for [name (& names)]
      (when (gen.hex-digest? name) (+= count 1)))
    count))

(define (stage-count [out : (& str)]) : i64
  (let
    [count : i64 0]
    [names : (__tl_dyn-array String) (names-in (& (pg.generations-dir out)))]
    (for [name (& names)]
      (when
        (or
          (string.is-string-prefix-at name ".stage-" 0)
          (string.is-string-prefix-at name ".tl-stage-" 0)
          (string.is-string-prefix-at name ".tl-scratch-" 0))
        (+= count 1)))
    count))

(test
  package-generation-freshness-and-poisoned-views
  (let
    [out (temp-dir)]
    (expect
      (& (commit-bin-status (& out) "one" (& (pg.no-publish-faults))))
      "committed"
      "first build")
    (let
      [first (current (& out))]
      [rt-dir : String (pg.txn-generation-dir (& out) (& first.runtime))]
      [object : String (fs.path-join (& rt-dir) "o.o")]
      (test.assert-true (bin-fresh? (& out) "one") "first build is fresh")
      (test.assert-false (bin-fresh? (& out) "two") "asm change is stale")
      (expect
        (& (read-text (& (fs.path-join (& out) "app"))))
        "runtime:one"
        "runtime view copy")
      ;; Poisoning or deleting conventional views NEVER affects freshness!
      (write-text (& (fs.path-join (& out) "app")) "POISONED-VIEW")
      (test.assert-true (bin-fresh? (& out) "one") "poisoned view stays fresh")
      (test.assert-true (gen.remove-file-at! (& out) "app") "delete view")
      (test.assert-true (bin-fresh? (& out) "one") "deleted view stays fresh")
      ;; Same-size or length change to the authoritative generation IS stale!
      (write-text (& object) "object:ONE")
      (test.assert-false
        (bin-fresh? (& out) "one")
        "same-size generation damage is stale")
      ;; Rebuild replaces the damaged generation cleanly.
      (expect
        (& (commit-bin-status (& out) "one" (& (pg.no-publish-faults))))
        "committed"
        "rebuild damaged generation")
      (test.assert-true (bin-fresh? (& out) "one") "restored generation fresh")
      (expect
        (& (read-text (& (fs.path-join (& out) "app"))))
        "runtime:one"
        "view restored on dirty rebuild")
      ;; Second build collects unreferenced generation.
      (expect
        (& (commit-bin-status (& out) "two" (& (pg.no-publish-faults))))
        "committed"
        "second build")
      (test.assert-true (bin-fresh? (& out) "two") "second build fresh")
      (test.assert-i64-eq (generation-count (& out)) 1 "old collected")
      (test.assert-i64-eq (stage-count (& out)) 0 "no leaked stages"))
    (remove-tree (& out))))

(test
  package-generation-fault-isolation-and-view-separation
  (let
    [out (temp-dir)]
    [rec-path (pg.record-path (& (fs.path-join (& out) "app")))]
    (expect
      (& (commit-bin-status (& out) "one" (& (pg.no-publish-faults))))
      "committed"
      "seed")
    (let
      [before (read-text (& rec-path))]
      ;; Pre-commit stage write failure keeps old record & generation intact.
      (let
        [f1
          (pg.PublishFaults
            (txn.StageFault.FaultWriteFailure)
            (txn.SupportPublishFault.SupportFaultNone)
            (txn.CommitFault.CommitFaultNone)
            false)]
        (test.assert-true
          (string.is-string-prefix-at
            (& (commit-bin-status (& out) "two" (& f1)))
            "failed: "
            0)
          "stage write fault fails pre-commit")
        (expect (& (read-text (& rec-path))) (& before) "record untouched")
        (test.assert-true (bin-fresh? (& out) "one") "old generation fresh")
        (test.assert-i64-eq (stage-count (& out)) 0 "no leaked stages"))
      ;; Pre-commit support publish failure keeps old record intact.
      (let
        [f2
          (pg.PublishFaults
            (txn.StageFault.FaultNone)
            (txn.SupportPublishFault.SupportFaultPublishIoFailure)
            (txn.CommitFault.CommitFaultNone)
            false)]
        (test.assert-true
          (string.is-string-prefix-at
            (& (commit-bin-status (& out) "two" (& f2)))
            "failed: "
            0)
          "support publish fault fails pre-commit")
        (expect (& (read-text (& rec-path))) (& before) "record untouched")
        (test.assert-true (bin-fresh? (& out) "one") "old generation fresh")
        (test.assert-i64-eq (stage-count (& out)) 0 "no leaked stages"))
      ;; Pre-commit record rename failure keeps old record intact.
      (let
        [f3
          (pg.PublishFaults
            (txn.StageFault.FaultNone)
            (txn.SupportPublishFault.SupportFaultNone)
            (txn.CommitFault.CommitFaultRenameIoFailure)
            false)]
        (test.assert-true
          (string.is-string-prefix-at
            (& (commit-bin-status (& out) "two" (& f3)))
            "failed: "
            0)
          "record rename fault fails pre-commit")
        (expect (& (read-text (& rec-path))) (& before) "record untouched")
        (test.assert-true (bin-fresh? (& out) "one") "old generation fresh"))
      ;; Post-commit view failure NEVER rolls back committed authority!
      (let
        [f4
          (pg.PublishFaults
            (txn.StageFault.FaultNone)
            (txn.SupportPublishFault.SupportFaultNone)
            (txn.CommitFault.CommitFaultNone)
            true)]
        (test.assert-true
          (string.is-string-prefix-at
            (& (commit-bin-status (& out) "two" (& f4)))
            "views: "
            0)
          "view failure reported separately")
        (test.assert-false
          (string.eq (& (read-text (& rec-path))) (& before))
          "new record remained committed")
        (test.assert-true
          (bin-fresh? (& out) "two")
          "new committed generation is fresh despite view failure")
        ;; Old conventional view was untouched by failed view update.
        (expect
          (& (read-text (& (fs.path-join (& out) "app"))))
          "runtime:one"
          "old view untouched")))
    (remove-tree (& out))))

(test
  package-generation-handoff-survives-record-swap-and-poisoned-view
  (let
    [out (temp-dir)]
    [components (build-bin-scratch (& out) "first-gen")]
    [scratch (gen.host-dirname (& (array-ref components 0).scratch))]
    [p (bin-pub (& out) components)]
    [rec-path (pg.record-path (& (fs.path-join (& out) "app")))]
    (match (pg.commit-bin! (& p))
      [(BinCommitted vgen0)
        (let
          [vgen : txn.VerifiedSupportGeneration vgen0]
          (test.assert-true (pg.remove-scratch! (& scratch)) "clean scratch")
          ;; Swap the authoritative record on disk AND poison the conventional
          ;; view before materialization.
          (write-text (& rec-path) "swapped-record-content\n")
          (write-text (& (fs.path-join (& out) "app")) "POISONED")
          ;; Materialize from the handed-off move-only VerifiedSupportGeneration
          ;; via #7664: MUST still materialize `runtime:first-gen`!
          (let
            [cfg (snap.default-snapshot-config)]
            [gdir (pg.generations-dir (& out))]
            (match (snap.materialize-run-snapshot!
              (& gdir)
              (& cfg)
              (&mut vgen)
              "executable"
              "runtime"
              "r"
              pg.never-cancel)
              [(SnapshotOkResult snapshot)
                ;; Now run a full second build that replaces the record AND
                ;; collects the first generation, plus poison the view again.
                (expect
                  (&
                    (commit-bin-status
                      (& out)
                      "second-gen"
                      (& (pg.no-publish-faults))))
                  "committed"
                  "concurrent second build")
                (write-text (& (fs.path-join (& out) "app")) "POISONED-AGAIN")
                (expect
                  (& (read-text (snap.snapshot-path-at (& snapshot) 0)))
                  "runtime:first-gen"
                  "handed-off snapshot materialized exact first generation")
                (let
                  [clean (snap.close-snapshot! snapshot)]
                  (test.assert-true (snap.cleanup-ok? (& clean)) "clean snap"))]
              [(SnapshotErr _)
                (test.assert-true false "materialize-run-snapshot failed")]))
          (let
            [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
            unit))]
      [(BinViewsFailed vgen why)
        (let
          [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
          (test.assert-true false (str_cat.str-cat "views failed: " why)))]
      [(BinCommitFailed why)
        (test.assert-true false (str_cat.str-cat "commit-bin! failed: " why))])
    (remove-tree (& out))))

(test
  package-generation-replaces-a-damaged-generation-and-skips-collection
  (let
    [out (temp-dir)]
    (expect
      (& (commit-bin-status (& out) "one" (& (pg.no-publish-faults))))
      "committed"
      "first build")
    (let
      [first (current (& out))]
      [runtime-dir : String (pg.txn-generation-dir (& out) (& first.runtime))]
      ;; Damage the published runtime generation: a rebuild of the same bytes
      ;; replaces it whole instead of reusing it.
      (write-text (& (gen.join-child (& runtime-dir) "r")) "tampered")
      (test.assert-false (bin-fresh? (& out) "one") "damage is not fresh")
      (expect
        (& (commit-bin-status (& out) "one" (& (pg.no-publish-faults))))
        "committed"
        "rebuild")
      (test.assert-true (bin-fresh? (& out) "one") "replaced generation")
      ;; An unreadable sibling record may name any generation: nothing is collected.
      (write-text (& (gen.join-child (& out) "other.generation")) "garbage")
      (expect
        (& (commit-bin-status (& out) "two" (& (pg.no-publish-faults))))
        "committed"
        "build beside a malformed record")
      (match (pg.resolve-section-generation!
        (& out)
        (& first.runtime)
        pg.never-cancel)
        [(ResolveSupportOk vgen)
          (let
            [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
            unit)]
        [(ResolveSupportErr _)
          (test.assert-true
            false
            "unnamed generation kept while a record is malformed")]))
    (remove-tree (& out))))

(test
  package-generation-removal-never-follows-a-link
  (let
    [out (temp-dir)]
    [outside : String (fs.path-join (& out) "outside")]
    [sentinel : String (fs.path-join (& outside) "sentinel")]
    [generations : String (pg.generations-dir (& out))]
    [hex-link : String
      (fs.path-join
        (& generations)
        (& (gen.bytes-digest (byte_buf.str-as-bytes "planted"))))]
    [stage-link : String (fs.path-join (& generations) ".stage-0-0")]
    (expect
      (& (commit-bin-status (& out) "one" (& (pg.no-publish-faults))))
      "committed"
      "first build")
    (test.assert-true (io.result-unit-ok? (fs.try-mkdir (& outside))) "outside")
    (write-text (& sentinel) "kept")
    (make-dir-link! (& hex-link) (& outside))
    (make-dir-link! (& stage-link) (& outside))
    (expect
      (& (commit-bin-status (& out) "two" (& (pg.no-publish-faults))))
      "committed"
      "collecting build")
    (expect (& (read-text (& sentinel))) "kept" "file beside a link target")
    (test.assert-true (gen.absent? (& hex-link)) "generation link removed")
    (test.assert-true (gen.absent? (& stage-link)) "stage link removed")
    (remove-tree (& out))))

(test
  generation-stage-skips-a-name-in-use
  (let
    [out (temp-dir)]
    [probe : gen.Txn (gen.txn (gen.no-faults))]
    [taken : String (fs.path-join (& out) (& (gen.stage-name (&mut probe) "")))]
    [txn : gen.Txn (gen.txn (gen.no-faults))]
    (test.assert-true (io.result-unit-ok? (fs.try-mkdir (& taken))) "taken")
    (match (gen.create-stage! (&mut txn) (& out) "")
      [(StageDir stage)
        (test.assert-false (string.eq (& stage) (& taken)) "a fresh name")]
      [(StageFailed why) (test.assert-true false why)])
    (remove-tree (& out))))

(test
  generation-publishes-only-the-claimed-stage
  (let
    [out (temp-dir)]
    [held (fs.path-join (& out) "held")]
    [target (fs.path-join (& out) "target")]
    [txn (gen.txn (gen.no-faults))]
    (with
      ([stage
          (match (gen.claim-stage! (&mut txn) (& out) "")
            [(Claimed owned) owned]
            [(ClaimFailed why) (io.panic why)])
          gen.drop-stage])
      (write-text (& (fs.path-join (& stage.path) "member")) "ours")
      (move! (& stage.path) (& held))
      (test.assert-true
        (io.result-unit-ok? (fs.try-mkdir (& stage.path)))
        "swap")
      (let
        [member (fs.path-join (& stage.path) "member")]
        (write-text (& member) "other")
        (test.assert-false
          (string.eq
            (&
              (gen.install!
                (&mut txn)
                (&mut stage)
                "target"
                gen.remove-generation-in!))
            "")
          "refuse the replacement")
        (test.assert-true (gen.absent? (& target)) "no publication")
        (test.assert-false
          (gen.discard-stage! (&mut stage) gen.remove-generation-in!)
          "refuse cleanup of the replacement")
        (expect (& (read-text (& member))) "other" "replacement intact"))
      (move! (& stage.path) (& (fs.path-join (& out) "other")))
      (move! (& held) (& stage.path))
      (expect
        (&
          (gen.install!
            (&mut txn)
            (&mut stage)
            "target"
            gen.remove-generation-in!))
        ""
        "publish the original"))
    (expect
      (& (read-text (& (fs.path-join (& target) "member"))))
      "ours"
      "published bytes")
    (remove-tree (& out))))

(test
  generation-close-failure-after-rename-keeps-publication
  (let
    [out (temp-dir)]
    [target (fs.path-join (& out) "published")]
    [txn (gen.txn (gen.no-faults))]
    (with
      ([stage
          (match (gen.claim-stage! (&mut txn) (& out) "")
            [(Claimed owned) owned]
            [(ClaimFailed why) (io.panic why)])
          gen.drop-stage])
      (write-text (& (fs.path-join (& stage.path) "member")) "ours")
      (move! (& stage.path) (& target))
      (let
        [result (rooted.Mutation rooted.Ok rooted.Closed rooted.CloseFailure)]
        [why (gen.finish-install! (&mut stage) result)]
        (test.assert-false (string.eq (& why) "") "report close failure")
        (test.assert-true stage.published? "rename completed")
        (test.assert-true
          (gen.discard-stage! (&mut stage) gen.remove-generation-in!)
          "no stage left")))
    (expect
      (& (read-text (& (fs.path-join (& target) "member"))))
      "ours"
      "live generation")
    (remove-tree (& out))))

(test
  package-generation-rejects-linked-output
  (let
    [out (temp-dir)]
    [outside (temp-dir)]
    [held (fs.path-join (& outside) "held")]
    [parent (pg.generations-dir (& out))]
    [p (bin-pub (& out) (build-bin-scratch (& out) "one"))]
    [stage (& (array-ref p.runtime 0).scratch)]
    [orphan
      (fs.path-join
        (& parent)
        (& (gen.bytes-digest (byte_buf.str-as-bytes "unused"))))]
    (write-text (& orphan) "keep")
    (move! (& out) (& held))
    (make-dir-link! (& out) (& held))
    (match (pg.commit-bin! (& p))
      [(BinCommitFailed _) unit]
      [(BinCommitted vgen)
        (let
          [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
          (test.assert-true false "publish through a linked output"))]
      [(BinViewsFailed vgen _)
        (let
          [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
          (test.assert-true false "publish through a linked output"))])
    (let
      [sample (sample-bin-record false)]
      (match (pg.resolve-section-generation!
        (& out)
        (& sample.runtime)
        pg.never-cancel)
        [(ResolveSupportErr _) unit]
        [(ResolveSupportOk vgen)
          (let
            [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
            (test.assert-true false "resolve through a linked output"))]))
    (pg.collect! (& out))
    (match (pg.create-build-scratch! (& out))
      [(ScratchErr _) unit]
      [(ScratchOk _) (test.assert-true false "scratch through a linked output")])
    (match (pg.create-view-aside-dir! (& out))
      [(ScratchErr _) unit]
      [(ScratchOk _) (test.assert-true false "aside through a linked output")])
    (let
      [prefix (coordinate)]
      [lib (pg.empty-library)]
      [lpub
        (pg.LibraryPublication
          (pg.Component "assembly" "" "")
          (pg.Component "archive" "" (gen.join-child (& out) "libsample.a"))
          (pg.Component "c-header" "" "")
          (pg.Component "c-abi-manifest" "" "")
          (pg.Component
            "interface"
            (string.copy stage)
            (gen.join-child (& out) "sample.tli"))
          (pg.Component
            "transcript"
            (gen.join-child (& (gen.host-dirname stage)) "f.runtime-inputs")
            "")
          (pg.Component "tlci" "" "")
          (pg.Component "lint" "" "")
          "0"
          "0"
          false
          false
          false
          false
          false)]
      (set!
        lib.request
        (str_cat.str-cat (string.copy (& prefix)) (pg.field "mode" "interface")))
      (set! lib.resolved "linked-lib")
      (match (pg.commit-library! (&mut lib) (&mut lpub) (& prefix) 0 cancelled?)
        [(CommitFailed _) unit]
        [_ (test.assert-true false "library commit through a linked output")]))
    (restore-link! (& out) (& held))
    (test.assert-i64-eq (generation-count (& out)) 1 "no outside publication")
    (expect (& (read-text stage)) "assembly:one" "outside scratch")
    (expect (& (read-text (& orphan))) "keep" "outside generation")
    (expect
      (& (commit-bin-status (& out) "two" (& (pg.no-publish-faults))))
      "committed"
      "restored output")
    (test.assert-true (gen.absent? stage) "clean recovered scratch")
    (test.assert-true (gen.absent? (& orphan)) "collect recovered orphan")
    (remove-tree (& out))
    (remove-tree (& outside))))

(test
  package-generation-rejects-linked-parent-and-repairs-invalid-members
  (let
    [out (temp-dir)]
    [outside (temp-dir)]
    [held (fs.path-join (& outside) "held")]
    [parent (pg.generations-dir (& out))]
    (expect
      (& (commit-bin-status (& out) "one" (& (pg.no-publish-faults))))
      "committed"
      "first build")
    (let
      [first (current (& out))]
      [dir (pg.txn-generation-dir (& out) (& first.runtime))]
      [first-gen-bindings (pg.txn-bindings->gen-bindings (& first.runtime))]
      [object (fs.path-join (& dir) "o.o")]
      [stage (fs.path-join (& parent) ".stage-7-1")]
      [orphan
        (fs.path-join
          (& parent)
          (& (gen.bytes-digest (byte_buf.str-as-bytes "orphan"))))]
      (with
        ([parent-root (rooted.inspect-root (& parent)) rooted.drop-directory]
          [gen-root (rooted.inspect-root (& dir)) rooted.drop-directory])
        (test.assert-false
          (gen.unlink-reparse-in!
            (& parent-root)
            (& (gen.host-basename (& dir))))
          "keep a physical generation")
        (test.assert-false
          (gen.unlink-reparse-in! (& gen-root) "o.o")
          "keep a regular file"))
      (move! (& parent) (& held))
      (make-dir-link! (& parent) (& held))
      (test.assert-false (bin-fresh? (& out) "one") "linked parent")
      (write-text (& stage) "stage")
      (write-text (& orphan) "orphan")
      (match (pg.create-build-scratch! (& out))
        [(ScratchErr _) unit]
        [(ScratchOk _) (test.assert-true false "scratch under linked parent")])
      (pg.collect! (& out))
      (restore-link! (& parent) (& held))
      (expect (& (read-text (& stage))) "stage" "outside stage")
      (expect (& (read-text (& orphan))) "orphan" "outside orphan")
      (test.assert-true (bin-fresh? (& out) "one") "restored parent")
      (move! (& dir) (& held))
      (make-dir-link! (& dir) (& held))
      (test.assert-false (bin-fresh? (& out) "one") "linked generation")
      (expect
        (& (commit-bin-status (& out) "one" (& (pg.no-publish-faults))))
        "committed"
        "replace link")
      (expect
        (& (read-text (& (fs.path-join (& held) "o.o"))))
        "object:one"
        "outside object")
      (match (gen.read-generation
        (& outside)
        ""
        "held"
        (gen.Bound (& first-gen-bindings)))
        [(Verified _) unit]
        [_ (test.assert-true false "outside generation must remain intact")])
      (test.assert-true (bin-fresh? (& out) "one") "physical replacement")
      (let
        [saved (fs.path-join (& outside) "saved")]
        (move! (& object) (& saved))
        (make-dir-link! (& object) (cfg windows (& held) (& saved)))
        (test.assert-false (bin-fresh? (& out) "one") "linked component")
        (expect
          (& (commit-bin-status (& out) "one" (& (pg.no-publish-faults))))
          "committed"
          "replace component link")
        (expect (& (read-text (& saved))) "object:one" "outside component")
        (test.assert-true (bin-fresh? (& out) "one") "restored component"))
      (write-text (& (fs.path-join (& dir) "extra")) "unexpected")
      (test.assert-false (bin-fresh? (& out) "one") "extra member")
      (expect
        (& (commit-bin-status (& out) "one" (& (pg.no-publish-faults))))
        "committed"
        "replace extra")
      (test.assert-true (bin-fresh? (& out) "one") "restored membership")
      (test.assert-true
        (gen.absent? (& (fs.path-join (& dir) "extra")))
        "extra member removed"))
    (remove-tree (& outside))
    (remove-tree (& out))))

(test
  safe-component-and-rooted-removal-semantics
  (let
    [nul-buf
      (byte_buf.push
        (byte_buf.push (byte_buf.new) (cast 'a' : u8))
        (cast 0 : u8))]
    [nul-name (byte_buf.to-string nul-buf)]
    [out (temp-dir)]
    [outside (temp-dir)]
    (test.assert-false (gen.safe-component? "") "empty")
    (test.assert-false (gen.safe-component? ".") "dot")
    (test.assert-false (gen.safe-component? "..") "dotdot")
    (test.assert-false (gen.safe-component? "a/b") "slash")
    (test.assert-false (gen.safe-component? "a\\b") "backslash")
    (test.assert-false (gen.safe-component? (& nul-name)) "nul")
    (test.assert-true (gen.safe-component? ".stage-1-2") "valid stage")
    (let
      [dir (gen.join-child (& out) "sub")]
      [file (gen.join-child (& dir) "keep")]
      [link (gen.join-child (& out) "link")]
      [target-file (gen.join-child (& outside) "target")]
      (test.assert-true (io.result-unit-ok? (fs.try-mkdir (& dir))) "mkdir")
      (write-text (& file) "kept")
      (write-text (& target-file) "safe")
      (make-dir-link! (& link) (& outside))
      (with
        ([root (rooted.inspect-root (& out)) rooted.drop-directory])
        (test.assert-true
          (rooted.ok? (rooted.directory-status (& root)).operation)
          "open root")
        (test.assert-true
          (match (rooted.unlink-entry! (& root) "sub" rooted.never-cancelled).operation
            [(WrongKind) true]
            [_ false])
          "unlink-entry refuses dir")
        (test.assert-true
          (match (rooted.remove-empty-directory!
            (& root)
            "link"
            rooted.never-cancelled).operation
            [(or (UnsafeResolution) (WrongKind)) true]
            [_ false])
          "remove-empty-directory refuses link")
        (test.assert-true
          (rooted.ok?
            (rooted.unlink-entry! (& root) "link" rooted.never-cancelled).operation)
          "unlink-entry removes link")
        (test.assert-true (gen.absent? (& link)) "link gone")
        (expect (& (read-text (& target-file))) "safe" "link target preserved")
        (test.assert-false
          (rooted.ok?
            (rooted.remove-empty-directory!
              (& root)
              "sub"
              rooted.never-cancelled).operation)
          "non-empty dir refused")
        (expect (& (read-text (& file))) "kept" "child preserved")
        (with
          ([sub
              (rooted.reopen-directory (& root) "sub" rooted.never-cancelled)
              rooted.drop-directory])
          (test.assert-true
            (match (rooted.remove-empty-directory!
              (& sub)
              "keep"
              rooted.never-cancelled).operation
              [(WrongKind) true]
              [_ false])
            "remove-empty-directory refuses file")
          (test.assert-true
            (rooted.ok?
              (rooted.unlink-entry! (& sub) "keep" rooted.never-cancelled).operation)
            "unlink file")
          (test.assert-true
            (rooted.ok? (rooted.close-directory! (&mut sub)))
            "close sub"))
        (test.assert-true
          (rooted.ok?
            (rooted.remove-empty-directory!
              (& root)
              "sub"
              rooted.never-cancelled).operation)
          "remove empty dir")
        (test.assert-true (gen.absent? (& dir)) "dir gone")))
    (remove-tree (& outside))
    (remove-tree (& out))))

(cfg
  (not windows)
  (test
    package-generation-preserves-backslash-entries-and-handles-backslash-root
    (let
      [base (temp-dir)]
      [outside (temp-dir)]
      [out (gen.join-child (& base) "out\\root")]
      [parent (pg.generations-dir (& out))]
      (test.assert-true
        (io.result-unit-ok? (fs.try-mkdir (& out)))
        "mkdir root")
      (expect
        (& (commit-bin-status (& out) "one" (& (pg.no-publish-faults))))
        "committed"
        "first build in backslash root")
      (let
        [dead-id (gen.bytes-digest (byte_buf.str-as-bytes "dead-pkg-gen"))]
        [dead-dir (gen.join-child (& parent) (& dead-id))]
        [bs-rec-stage (gen.join-child (& out) "foo\\bar.generation.stage-1-1")]
        [ok-rec-stage (gen.join-child (& out) "app.generation.stage-9-1")]
        [bs-rec (gen.join-child (& out) "foo\\bar.generation")]
        [foo-dir (gen.join-child (& out) "foo")]
        [foo-rec (gen.join-child (& foo-dir) "bar.generation")]
        [bs-stage (gen.join-child (& parent) ".stage-1\\victim")]
        [real-stage-dir (gen.join-child (& parent) ".stage-1")]
        [real-sub-dir (gen.join-child (& real-stage-dir) "sub")]
        [real-sub-keep (gen.join-child (& real-sub-dir) "keep")]
        [bs-symlink (gen.join-child (& parent) ".stage-1\\sub")]
        [outside-target (gen.join-child (& outside) "target")]
        [dirty-stage (gen.join-child (& parent) ".stage-2-1")]
        [dirty-keep (gen.join-child (& dirty-stage) "keep\\file")]
        [valid-stage (gen.join-child (& parent) ".stage-3-1")]
        (test.assert-true (bin-fresh? (& out) "one") "fresh in backslash root")
        (write-text (& bs-rec-stage) "keep-bs-rec-stage")
        (write-text (& ok-rec-stage) "remove-rec-stage")
        (write-text (& bs-rec) "keep-bs-rec")
        (test.assert-true
          (io.result-unit-ok? (fs.try-mkdir (& foo-dir)))
          "mkdir foo")
        (write-text (& foo-rec) "garbage-if-split")
        (write-text (& bs-stage) "keep-bs-stage")
        (test.assert-true
          (io.result-unit-ok? (fs.try-mkdir (& real-stage-dir)))
          "mkdir .stage-1")
        (test.assert-true
          (io.result-unit-ok? (fs.try-mkdir (& real-sub-dir)))
          "mkdir .stage-1/sub")
        (write-text (& real-sub-keep) "keep-sub")
        (write-text (& outside-target) "keep-target")
        (make-dir-link! (& bs-symlink) (& outside))
        (test.assert-true
          (io.result-unit-ok? (fs.try-mkdir (& dirty-stage)))
          "mkdir dirty stage")
        (write-text (& dirty-keep) "keep-inner-bs")
        (test.assert-true
          (io.result-unit-ok? (fs.try-mkdir (& valid-stage)))
          "mkdir valid stage")
        (write-text (& (gen.join-child (& valid-stage) "junk")) "junk")
        (test.assert-true
          (io.result-unit-ok? (fs.try-mkdir (& dead-dir)))
          "mkdir dead gen")
        (write-text (& (gen.join-child (& dead-dir) "old")) "old")
        (match (pg.create-build-scratch! (& out))
          [(ScratchOk scratch)
            (pg.collect! (& out))
            ;; Valid dead stages and dead generations are cleaned up.
            (test.assert-true
              (gen.absent? (& ok-rec-stage))
              "valid record stage removed")
            (test.assert-true
              (gen.absent? (& valid-stage))
              "valid stage removed")
            (test.assert-true
              (gen.absent? (& dead-dir))
              "dead generation collected")
            ;; All backslash-named entries, real subdirs, and symlink targets survive.
            (expect
              (& (read-text (& bs-rec-stage)))
              "keep-bs-rec-stage"
              "bs record stage")
            (expect (& (read-text (& bs-rec))) "keep-bs-rec" "bs record")
            (expect
              (& (read-text (& foo-rec)))
              "garbage-if-split"
              "split target untouched")
            (expect
              (& (read-text (& bs-stage)))
              "keep-bs-stage"
              "bs stage file")
            (expect
              (& (read-text (& real-sub-keep)))
              "keep-sub"
              "real .stage-1/sub/keep")
            (test.assert-false
              (gen.absent? (& bs-symlink))
              "bs symlink preserved")
            (expect
              (& (read-text (& outside-target)))
              "keep-target"
              "symlink target preserved")
            (expect
              (& (read-text (& dirty-keep)))
              "keep-inner-bs"
              "inner keep\\file preserved")
            (test.assert-true
              (bin-fresh? (& out) "one")
              "live generation intact")
            (remove-tree (& scratch))]
          [(ScratchErr why) (test.assert-true false why)]))
      (remove-tree (& outside))
      (remove-tree (& base)))))

(test
  generations-dir-uses-package-slash-separator
  (expect
    (& (pg.generations-dir "D:/pkg/target/dev"))
    "D:/pkg/target/dev/.generations"
    "package generations path")
  (expect (& (pg.generations-dir "")) "" "empty output dir"))

(test
  generation-empty-and-trailing-slash-dirs
  (let
    [out (temp-dir)]
    [slash-out (str_cat.str-cat (string.copy (& out)) "/")]
    [data (byte_buf.from-string "payload")]
    [gtxn (gen.txn (gen.no-faults))]
    [fail-txn (gen.txn (gen.Faults 5 false))]
    ;; Empty dir never escapes to `/` or CWD.
    (expect
      (& (gen.join-child "" "selected-linux.selection"))
      ""
      "empty join-child")
    (test.assert-false
      (string.eq (& (gen.replace-file! (&mut gtxn) "" "rec" (& data))) "")
      "replace-file rejects empty dir")
    (test.assert-true
      (match (gen.read-path-at "" "rec" (gen.Keep 64))
        [(FileFailed _) true]
        [_ false])
      "read-path-at rejects empty dir")
    (test.assert-true
      (match (pg.create-build-scratch! "")
        [(ScratchErr _) true]
        [_ false])
      "create-build-scratch rejects empty dir")
    (test.assert-true
      (match (pg.create-view-aside-dir! "")
        [(ScratchErr _) true]
        [_ false])
      "create-view-aside-dir rejects empty dir")
    (let
      [sample (sample-bin-record false)]
      (test.assert-true
        (match (pg.resolve-section-generation!
          ""
          (& sample.runtime)
          pg.never-cancel)
          [(ResolveSupportErr _) true]
          [(ResolveSupportOk vgen)
            (let
              [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
              false)])
        "resolve-section-generation rejects empty dir"))
    (pg.collect! "")
    ;; Linux join-child and host-dirname normalize trailing slashes.
    (cfg
      (not windows)
      (begin
        (expect
          (& (gen.join-child "/tmp/out/" "foo"))
          "/tmp/out/foo"
          "trailing slash join")
        (expect (& (gen.join-child "/" "foo")) "/foo" "root join")
        (expect
          (& (gen.host-dirname "/tmp/out//foo"))
          "/tmp/out"
          "double slash dirname"))
      unit)
    ;; Trailing-slash dir succeeds in replace-file! and cleans stages on fault.
    (expect
      (& (gen.replace-file! (&mut gtxn) (& slash-out) "rec" (& data)))
      ""
      "replace-file trailing slash")
    (expect
      (& (read-text (& (gen.join-child (& out) "rec"))))
      "payload"
      "replaced bytes")
    (test.assert-false
      (string.eq
        (& (gen.replace-file! (&mut fail-txn) (& slash-out) "rec" (& data)))
        "")
      "injected rename fault")
    (let
      [entries (names-in (& out))]
      (for [name (& entries)]
        (test.assert-false
          (string.contains name ".stage-")
          "no leaked stage after fault in trailing-slash dir")))
    ;; Package generation commit, freshness, and collect work with trailing-slash dir.
    (expect
      (& (commit-bin-status (& slash-out) "one" (& (pg.no-publish-faults))))
      "committed"
      "commit with trailing slash")
    (test.assert-true (bin-fresh? (& slash-out) "one") "fresh trailing slash")
    (pg.collect! (& slash-out))
    (test.assert-true (bin-fresh? (& out) "one") "live after collect")
    (remove-tree (& out))))

(define (coordinate) : String
  (pg.coordinate
    "sample"
    "1"
    "dev"
    "x86_64-unknown-linux-gnu"
    true
    (& (identity.compiler-build-producer-identity))))

(define (cancelled? [mask : i64]) : bool
  (!= mask 0))

(define (commit-interface
  [out : (& str)]
  [resolved : String]
  [faults : (& pg.PublishFaults)]
  [mask : i64]) : pg.Committed
  (commit-interface-for
    out
    "sample"
    "x86_64-unknown-linux-gnu"
    "libsample.a"
    resolved
    faults
    mask))

(define (commit-interface-for
  [out : (& str)]
  [package : (& str)]
  [triple : (& str)]
  [archive : (& str)]
  [resolved : String]
  [faults : (& pg.PublishFaults)]
  [mask : i64]) : pg.Committed
  (let
    [prefix
      (pg.coordinate
        package
        "1"
        "dev"
        (string.copy triple)
        true
        (& (identity.compiler-build-producer-identity)))]
    [dir
      (match (pg.create-build-scratch! out)
        [(ScratchOk path) path]
        [(ScratchErr why) (io.panic why)])]
    [bundle
      (tli.TliBundle
        0
        (identity.compiler-build-producer-identity)
        (string.copy triple)
        (__tl_make-array tli.TliModuleRecord 0)
        (__tl_make-array tli.TliCompactGlobal 0)
        (__tl_make-array tli.TliCompactBodyEntry 0))]
    [pub
      (pg.LibraryPublication
        (pg.Component "assembly" "" "")
        (pg.Component "archive" "" (fs.path-join out archive))
        (pg.Component "c-header" "" "")
        (pg.Component "c-abi-manifest" "" "")
        (pg.Component
          "interface"
          (fs.path-join (& dir) "i.tli")
          (fs.path-join out (& (str_cat.str-cat (string.copy package) ".tli"))))
        (pg.Component "transcript" (fs.path-join (& dir) "f.runtime-inputs") "")
        (pg.Component "tlci" "" "")
        (pg.Component "lint" "" "")
        "0"
        "0"
        false
        false
        false
        false
        false)]
    [lib (pg.empty-library)]
    [wire (byte_buf.from-array (codec.tli-encode-bundle (& bundle)))]
    (test.assert-true
      (io.result-unit-ok?
        (io.try-write-file
          (& pub.interface.scratch)
          (byte_buf.as-bytes (& wire))))
      "write staged interface")
    (set!
      lib.request
      (str_cat.str-cat (string.copy (& prefix)) (pg.field "mode" "interface")))
    (set! lib.resolved resolved)
    (let
      [result
        (pg.commit-library-with-faults!
          (&mut lib)
          (&mut pub)
          (& prefix)
          mask
          cancelled?
          faults)]
      (test.assert-true (pg.remove-scratch! (& dir)) "cleanup scratch")
      result)))

(define (expect-resolution [out : (& str)] [expected : (& str)]) : unit
  (let
    [lib
      (pg.open-library (& (fs.path-join out "libsample.a")) (& (coordinate)))]
    (expect (& lib.resolved) expected "library resolution")
    (test.assert-true (not (pg.has-runtime? (& lib))) "interface only")))

(test
  package-library-failure-recovery
  (let
    [faults : (Array pg.PublishFaults 4)
      (array
        (pg.PublishFaults
          (txn.StageFault.FaultWriteFailure)
          (txn.SupportPublishFault.SupportFaultNone)
          (txn.CommitFault.CommitFaultNone)
          false)
        (pg.PublishFaults
          (txn.StageFault.FaultNone)
          (txn.SupportPublishFault.SupportFaultPublishIoFailure)
          (txn.CommitFault.CommitFaultNone)
          false)
        (pg.PublishFaults
          (txn.StageFault.FaultNone)
          (txn.SupportPublishFault.SupportFaultNone)
          (txn.CommitFault.CommitFaultRenameIoFailure)
          false)
        (pg.PublishFaults
          (txn.StageFault.FaultNone)
          (txn.SupportPublishFault.SupportFaultNone)
          (txn.CommitFault.CommitFaultNone)
          true))]
    (for [idx (iterator.range 0 4)]
      (let
        [out (temp-dir)]
        [record (pg.record-path (& (fs.path-join (& out) "libsample.a")))]
        [f (& (array-ref faults idx))]
        (expect
          (&
            (commit-text
              (& (commit-interface (& out) "old" (& (pg.no-publish-faults)) 0))))
          "committed"
          "seed")
        (let
          [before (read-text (& record))]
          (if (< idx 3)
            (match (commit-interface (& out) "new" f 0)
              [(CommitFailed _)
                (expect
                  (& (read-text (& record)))
                  (& before)
                  "unchanged before commit")
                (expect-resolution (& out) "old")]
              [_ (test.assert-true false "pre-commit fault must fail closed")])
            (match (commit-interface (& out) "new" f 0)
              [(ViewsFailed _) (expect-resolution (& out) "new")]
              [_ (test.assert-true false "view fault keeps committed library")])))
        (expect
          (&
            (commit-text
              (& (commit-interface (& out) "next" (& (pg.no-publish-faults)) 0))))
          "committed"
          "retry")
        (expect-resolution (& out) "next")
        (test.assert-i64-eq (stage-count (& out)) 0 "no leaked stages")
        (test.assert-i64-eq
          (generation-count (& out))
          1
          "unreachable generations collected")
        (remove-tree (& out))))))

(test
  package-library-cancellation
  (let
    [out (temp-dir)]
    (expect
      (&
        (commit-text
          (& (commit-interface (& out) "old" (& (pg.no-publish-faults)) 0))))
      "committed"
      "seed")
    (expect
      (&
        (commit-text
          (& (commit-interface (& out) "new" (& (pg.no-publish-faults)) 1))))
      "failed: library publication cancelled"
      "cancelled")
    (expect-resolution (& out) "old")
    (pg.collect! (& out))
    (test.assert-i64-eq (generation-count (& out)) 1 "cancelled generation")
    (remove-tree (& out))))

(test
  package-generation-image-and-symbols
  (let
    [out (temp-dir)]
    (for [tag (array "first" "second")]
      (let
        [scratch : String
          (match (pg.create-build-scratch! (& out))
            [(ScratchOk path) path]
            [(ScratchErr why) (io.panic why)])]
        [names : (Array String 5)
          (array "a.s" "r.pdb" "o.obj" "r.exe" "f.runtime-inputs")]
        [roles : (Array String 5)
          (array "assembly" "debug-symbols" "object" "runtime" "runtime-inputs")]
        [views : (Array String 5)
          (array "app.s" "app.pdb" "app.obj" "app.exe" "app.runtime-inputs")]
        [components : (__tl_dyn-array pg.Component)
          (__tl_make-array pg.Component 5)]
        (for [i (iterator.range 0 5)]
          (let
            [path : String (gen.join-child (& scratch) (& (array-ref names i)))]
            [body : String
              (if (= i 1)
                (string.copy tag)
                (str_cat.str-cat
                  (string.copy (& (array-ref roles i)))
                  ":"
                  (string.copy tag)))]
            (write-text (& path) (& body))
            (set!
              (array-ref components i)
              (pg.Component
                (string.copy (& (array-ref roles i)))
                path
                (gen.join-child (& out) (& (array-ref views i)))))))
        (let
          [pub
            (pg.BinPublication
              (string.copy (& out))
              (pg.record-path (& (gen.join-child (& out) "app")))
              (sample-bin-meta true)
              components
              "")]
          (match (pg.commit-bin! (& pub))
            [(BinCommitted vgen)
              (let
                [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
                unit)]
            [(BinViewsFailed vgen why)
              (let
                [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
                (test.assert-true false (str_cat.str-cat "views: " why)))]
            [(BinCommitFailed why)
              (test.assert-true false (str_cat.str-cat "commit: " why))])
          (test.assert-false
            (gen.absent? (& scratch))
            "debug scratch preserved until explicit cleanup")
          (test.assert-true
            (pg.remove-scratch! (& scratch))
            "cleanup debug stage")
          (expect
            (& (read-text (& (gen.join-child (& out) "app.pdb"))))
            tag
            "debug symbols view")
          (test.assert-true
            (bin-fresh-with-debug? (& out) tag true)
            "5-component debug generation fresh")
          (test.assert-false
            (bin-fresh-with-debug? (& out) tag false)
            "4-component expectation is stale for 5-component record")
          (test.assert-false
            (bin-fresh-with-debug? (& out) "other" true)
            "different asm is stale"))))
    (remove-tree (& out))))

(define (sample-c-abi-table) : ffi_abi.FfiAbiTable
  (let
    [params : test_type_vec.Vec (test_type_vec.new)]
    [exports : test_export_vec.Vec (test_export_vec.new)]
    (test_type_vec.push-ref! (&mut params) (ffi_abi.FfiAbiType.Int 32 true))
    (test_export_vec.push-ref!
      (&mut exports)
      (ffi_abi.FfiAbiExport
        (ffi_abi.FfiAbiExportKind.Function)
        "sample_inc"
        (ffi_abi.ffi-abi-link-identity
          compiler_abi.CompilerRegTargetAbi.Linux
          "sample_inc")
        (ffi_abi.FfiAbiType.Int 32 true)
        params
        "src/lib.tl"
        (ffi_abi.FfiAbiSpan 1 1 2 5)))
    (ffi_abi.FfiAbiTable
      ffi_abi.ffi-abi-schema-version
      compiler_abi.CompilerRegTargetAbi.Linux
      "sample"
      (test_svec.new)
      (test_struct_vec.new)
      exports)))

(define (empty-gnu-archive-bytes) : byte_buf.ByteBuf
  (let
    [objs (__tl_make-array obj_archive.Member 1)]
    (set!
      (array-ref objs 0)
      (obj_archive.Member
        "000_sample.o"
        (target_state.CompilerBackendTarget.Linux)
        (obj_archive.Object "obj" (obj_archive.empty-summary))))
    (match (archive.encode
      objs
      (target_state.CompilerBackendTarget.Linux)
      (archive.default-limits))
      [(Ok bytes) bytes]
      [(Err why) (io.panic why)])))

(define (commit-staticlib-c-abi
  [out : (& str)]
  [with-c-abi? : bool]
  [override-manifest : (& str)]) : pg.Committed
  (let
    [producer (identity.compiler-build-producer-identity)]
    [prefix
      (pg.coordinate
        "sample"
        "1"
        "dev"
        "x86_64-unknown-linux-gnu"
        false
        (& producer))]
    [dir
      (match (pg.create-build-scratch! out)
        [(ScratchOk path) path]
        [(ScratchErr why) (io.panic why)])]
    [bundle
      (tli.TliBundle
        0
        (string.copy (& producer))
        "x86_64-unknown-linux-gnu"
        (__tl_make-array tli.TliModuleRecord 0)
        (__tl_make-array tli.TliCompactGlobal 0)
        (__tl_make-array tli.TliCompactBodyEntry 0))]
    [table (sample-c-abi-table)]
    [canonical-table
      (if with-c-abi?
        (ffi_abi.ffi-abi-table-canonical-serialize (& table))
        "")]
    [abi-dig
      (if with-c-abi?
        (ffi_abi.ffi-abi-canonical-semantic-digest (& canonical-table))
        "")]
    [hdr-text (ffi_header.ffi-header-render (& table))]
    [arch-buf (empty-gnu-archive-bytes)]
    [arch-art
      (ffi_header.FfiCAbiArtifact
        "libsample.a"
        (byte_buf.len (& arch-buf))
        (gen.bytes-digest (byte_buf.as-bytes (& arch-buf))))]
    [hdr-art
      (ffi_header.FfiCAbiArtifact
        "sample.h"
        (string.string-length (& hdr-text))
        (pg.digest (& hdr-text)))]
    [man-text
      (if (string.eq override-manifest "")
        (ffi_header.ffi-c-abi-manifest-encode-canonical
          ffi_header.ffi-c-abi-manifest-schema-version
          (& producer)
          "sample"
          "1"
          "linux-x86_64"
          "dev"
          (& abi-dig)
          (& arch-art)
          (& hdr-art)
          (& canonical-table))
        (string.copy override-manifest))]
    [pub
      (pg.LibraryPublication
        (pg.Component
          "assembly"
          (fs.path-join (& dir) "a.s")
          (fs.path-join out "sample.s"))
        (pg.Component
          "archive"
          (fs.path-join (& dir) "r.a")
          (fs.path-join out "libsample.a"))
        (pg.Component
          "c-header"
          (fs.path-join (& dir) "h.h")
          (fs.path-join out "sample.h"))
        (pg.Component
          "c-abi-manifest"
          (fs.path-join (& dir) "m.c-abi-manifest")
          (fs.path-join out "sample.c-abi-manifest"))
        (pg.Component
          "interface"
          (fs.path-join (& dir) "i.tli")
          (fs.path-join out "sample.tli"))
        (pg.Component
          "transcript"
          (fs.path-join (& dir) "f.runtime-inputs")
          (fs.path-join out "libsample.a.runtime-inputs"))
        (pg.Component "tlci" "" "")
        (pg.Component "lint" "" "")
        "0"
        "0"
        with-c-abi?
        true
        false
        false
        false)]
    [lib (pg.empty-library)]
    [wire (byte_buf.from-array (codec.tli-encode-bundle (& bundle)))]
    (write-text (& pub.assembly.scratch) "; empty library package\n")
    (test.assert-true
      (io.result-unit-ok?
        (io.try-write-file
          (& pub.archive.scratch)
          (byte_buf.as-bytes (& arch-buf))))
      "write staged archive")
    (when
      with-c-abi?
      (write-text (& pub.c-header.scratch) (& hdr-text))
      (write-text (& pub.c-manifest.scratch) (& man-text)))
    (test.assert-true
      (io.result-unit-ok?
        (io.try-write-file
          (& pub.interface.scratch)
          (byte_buf.as-bytes (& wire))))
      "write staged interface")
    (set!
      lib.request
      (str_cat.str-cat (string.copy (& prefix)) (pg.field "mode" "archive")))
    (set! lib.resolved "resolved")
    (set!
      lib.native
      (str_cat.str-cat
        (pg.field "archive-route" "in-process-assembler-exports")
        (pg.field "archive-profile" (archive.profile-name (Linux)))
        (pg.field "empty" "000_sample.s")
        (pg.field "partitions" "")
        (pg.field "identities" "")
        (pg.field "providers" "")
        (pg.field "c-abi" (string.copy (& abi-dig)))))
    (test_svec.push-ref! (&mut lib.members) "000_sample.o")
    (let
      [result
        (pg.commit-library! (&mut lib) (&mut pub) (& prefix) 0 cancelled?)]
      (test.assert-true (pg.remove-scratch! (& dir)) "cleanup scratch")
      result)))

(test
  package-library-c-abi-generation-and-retirement
  (let
    [out (temp-dir)]
    [producer (identity.compiler-build-producer-identity)]
    [prefix
      (pg.coordinate
        "sample"
        "1"
        "dev"
        "x86_64-unknown-linux-gnu"
        false
        (& producer))]
    [arch-path (fs.path-join (& out) "libsample.a")]
    [hdr-path (fs.path-join (& out) "sample.h")]
    [man-path (fs.path-join (& out) "sample.c-abi-manifest")]
    ;; Unknown schema manifest fails closed before commit.
    (match (commit-staticlib-c-abi
      (& out)
      true
      "typelisp-c-abi-manifest 2\nschema 2\n")
      [(CommitFailed _) unit]
      [_ (test.assert-true false "unknown schema manifest must fail")])
    ;; Valid 4-component native generation commits and opens cleanly.
    (expect
      (& (commit-text (& (commit-staticlib-c-abi (& out) true ""))))
      "committed"
      "c-abi library commit")
    (let
      [opened (pg.open-library (& arch-path) (& prefix))]
      (test.assert-true (pg.has-c-abi? (& opened)) "opened has c-abi")
      (test.assert-false (gen.absent? (& hdr-path)) "header view exists")
      (test.assert-false (gen.absent? (& man-path)) "manifest view exists")
      ;; Poisoning or deleting conventional views NEVER affects freshness!
      (write-text (& hdr-path) "/* poisoned */")
      (test.assert-true
        (pg.has-runtime? (& (pg.open-library (& arch-path) (& prefix))))
        "poisoned header view does not invalidate authority")
      (test.assert-true (gen.remove-file-at! (& out) "sample.h") "rm hdr")
      (test.assert-true
        (pg.has-runtime? (& (pg.open-library (& arch-path) (& prefix))))
        "deleted header view does not invalidate authority")
      ;; Damaging the authoritative generation file DOES fail closed!
      (let
        [gen-man (pg.component-path (& out) (& opened.runtime) 2)]
        [saved-man (read-text (& gen-man))]
        (write-text (& gen-man) "tampered\n")
        (test.assert-false
          (pg.has-runtime? (& (pg.open-library (& arch-path) (& prefix))))
          "tampered authoritative generation fails closed")
        (write-text (& gen-man) (& saved-man)))
      ;; Wrong profile coordinate fails closed.
      (let
        [rel-prefix
          (pg.coordinate
            "sample"
            "1"
            "release"
            "x86_64-unknown-linux-gnu"
            false
            (& producer))]
        (test.assert-false
          (pg.has-runtime? (& (pg.open-library (& arch-path) (& rel-prefix))))
          "wrong profile coordinate fails closed"))
      ;; Transition to 0 C exports retires stale header & manifest views.
      (expect
        (& (commit-text (& (commit-staticlib-c-abi (& out) false ""))))
        "committed"
        "retire c-abi commit")
      (test.assert-true (gen.absent? (& hdr-path)) "header retired")
      (test.assert-true (gen.absent? (& man-path)) "manifest retired")
      (let
        [retired (pg.open-library (& arch-path) (& prefix))]
        (test.assert-true (pg.has-runtime? (& retired)) "retired opens")
        (test.assert-false (pg.has-c-abi? (& retired)) "retired has no c-abi")))
    (remove-tree (& out))))

(test
  create-build-scratch-removes-empty-link-cwd-only
  (let
    [out (temp-dir)]
    [parent (pg.generations-dir (& out))]
    [empty-stage (gen.join-child (& parent) ".stage-10-1")]
    [empty-cwd (gen.join-child (& empty-stage) "o.obj.link-cwd")]
    [nonempty-stage (gen.join-child (& parent) ".stage-11-1")]
    [nonempty-cwd (gen.join-child (& nonempty-stage) "o.obj.link-cwd")]
    [keep (gen.join-child (& nonempty-cwd) "keep")]
    (test.assert-true
      (io.result-unit-ok? (fs.try-mkdir (& parent)))
      "mkdir generations")
    (test.assert-true
      (io.result-unit-ok? (fs.try-mkdir (& empty-stage)))
      "mkdir empty-cwd stage")
    (test.assert-true
      (io.result-unit-ok? (fs.try-mkdir (& empty-cwd)))
      "mkdir empty link-cwd")
    (write-text (& (gen.join-child (& empty-stage) "o.obj")) "obj")
    (test.assert-true
      (io.result-unit-ok? (fs.try-mkdir (& nonempty-stage)))
      "mkdir nonempty-cwd stage")
    (test.assert-true
      (io.result-unit-ok? (fs.try-mkdir (& nonempty-cwd)))
      "mkdir nonempty link-cwd")
    (write-text (& keep) "keep")
    (match (pg.create-build-scratch! (& out))
      [(ScratchOk scratch)
        (test.assert-true
          (gen.absent? (& empty-stage))
          "stage with empty o.obj.link-cwd removed")
        (test.assert-false
          (gen.absent? (& nonempty-stage))
          "stage with nonempty o.obj.link-cwd preserved")
        (expect (& (read-text (& keep))) "keep" "nonempty link-cwd untouched")
        (remove-tree (& scratch))]
      [(ScratchErr why) (test.assert-true false why)])
    (remove-tree (& out))))

(test
  package-generation-view-aside-preserves-active-scratch-and-sweeps
  (let
    [out (temp-dir)]
    (match (pg.create-build-scratch! (& out))
      [(ScratchErr why) (test.assert-true false why)]
      [(ScratchOk scratch)
        (let
          [live-file (gen.join-child (& scratch) "a.s")]
          (write-text (& live-file) "live-scratch")
          (match (pg.create-view-aside-dir! (& out))
            [(ScratchErr why) (test.assert-true false why)]
            [(ScratchOk aside)
              ;; Aside dir lives directly under output-dir and NEVER sweeps the
              ;; caller's active .tl-scratch-* build stage.
              (expect (& (gen.host-dirname (& aside))) (& out) "aside parent")
              (test.assert-true
                (string.is-string-prefix-at
                  (& (gen.host-basename (& aside)))
                  ".tl-aside-"
                  0)
                "aside prefix")
              (expect
                (& (read-text (& live-file)))
                "live-scratch"
                "active build scratch preserved")
              (write-text (& (gen.join-child (& aside) "0")) "old-view")
              (test.assert-true
                (pg.remove-scratch! (& aside))
                "remove aside directory")
              (test.assert-true (gen.absent? (& aside)) "aside dir gone")
              (expect
                (& (read-text (& live-file)))
                "live-scratch"
                "active build scratch still intact after aside cleanup")])
          (test.assert-true
            (pg.remove-scratch! (& scratch))
            "remove live scratch"))])
    ;; Leftover .tl-aside-* directories under output-dir are swept on next scratch.
    (let
      [leftover (gen.join-child (& out) ".tl-aside-999-deadbeef-0")]
      (test.assert-true
        (io.result-unit-ok? (fs.try-mkdir (& leftover)))
        "mkdir leftover aside")
      (write-text (& (gen.join-child (& leftover) "0")) "stale-view")
      (match (pg.create-build-scratch! (& out))
        [(ScratchErr why) (test.assert-true false why)]
        [(ScratchOk next-scratch)
          (test.assert-true
            (gen.absent? (& leftover))
            "leftover aside dir under output-dir swept")
          (test.assert-true
            (pg.remove-scratch! (& next-scratch))
            "remove next scratch")]))
    (remove-tree (& out))))

(test
  selected-archive-verification-and-companion-identity
  (let
    [out (temp-dir)]
    [producer (identity.compiler-build-producer-identity)]
    [prefix
      (pg.coordinate
        "sample"
        "1"
        "dev"
        "x86_64-unknown-linux-gnu"
        false
        (& producer))]
    [arch-path (fs.path-join (& out) "libsample.a")]
    (expect
      (& (commit-text (& (commit-staticlib-c-abi (& out) false ""))))
      "committed"
      "commit sample archive")
    (let
      [opened (pg.open-library (& arch-path) (& prefix))]
      [selected (pg.selected-archive (& arch-path) (& out) (& opened))]
      (test.assert-true
        (pg.verify-selected-archive? (& selected))
        "verified selected archive passes #7616 check")
      ;; Poisoning and deleting conventional view leaves authoritative binding valid.
      (write-text (& arch-path) "POISONED-CONVENTIONAL")
      (test.assert-true
        (pg.verify-selected-archive? (& selected))
        "poisoned conventional archive does not affect authoritative verification")
      (test.assert-true (gen.remove-file-at! (& out) "libsample.a") "rm conv")
      (test.assert-true
        (pg.verify-selected-archive? (& selected))
        "deleted conventional archive does not affect authoritative verification")
      ;; Companion identity is empty when no host companion exists and has no path separators.
      (expect (& (pg.companion-identity (& opened))) "" "no host companion")
      ;; Opening live generation succeeds and closes cleanly.
      (match (pg.open-selected-archive-generation! (& selected))
        [(SelectedArchiveErr why) (test.assert-true false why)]
        [(SelectedArchiveOk rgen)
          (test.assert-true
            (rooted.ok? (txn.close-verified-generation! rgen))
            "close verified selected archive generation")])
      ;; Superseding the v2 record fails closed.
      (let
        [rec (pg.record-path (& arch-path))]
        [saved (read-text (& rec))]
        (write-text (& rec) "typelisp package generation v2\nsuperseded\n")
        (test.assert-false
          (pg.verify-selected-archive? (& selected))
          "superseded record fails selected archive verification")
        (write-text (& rec) (& saved))
        (test.assert-true
          (pg.verify-selected-archive? (& selected))
          "restored record passes selected archive verification")))
    (remove-tree (& out))))

;; ============================================================================
;; #7412 Slice C (A14 / A15 / A16): Reachability GC, Fault Boundaries, &
;; Concurrent Writers
;; ============================================================================
(test
  package-generation-clean-reachability-malformed-and-snapshots
  (let
    [out (temp-dir)]
    [parent (pg.generations-dir (& out))]
    ;; Commit app ("one") and a custom-profile sibling ("sib") that ALSO shares
    ;; a common runtime generation with app, plus an orphan generation, leftover
    ;; non-active stages, and an active #7664 consumer snapshot `.tl-snap-*`.
    (expect
      (& (commit-bin-status (& out) "one" (& (pg.no-publish-faults))))
      "committed"
      "commit app")
    (let
      [app-rec (current (& out))]
      [app-gen-id (pg.canonical-bindings-id (& app-rec.runtime))]
      [app-gen-dir (gen.join-child (& parent) (& app-gen-id))]
      ;; Build a second generation for sibling `sib` under a custom profile
      ;; token (`bench`, preserving #7663), plus a shared generation referenced
      ;; by `sib`.
      [sib-components (build-bin-scratch (& out) "sib-only")]
      [sib-scratch (gen.host-dirname (& (array-ref sib-components 0).scratch))]
      [sib-meta
        (pg.RecordMeta
          "bin"
          "sib"
          "bench"
          "x86_64-unknown-linux-gnu"
          "0"
          "0"
          "0123456789abcdef0123456789abcdef01234567"
          (pg.host-binding)
          (gen.bytes-digest (byte_buf.str-as-bytes "sib-inputs")))]
      [sib-rec-path (pg.record-path (& (gen.join-child (& out) "sib")))]
      [sib-pub
        (pg.BinPublication
          (string.copy (& out))
          (string.copy (& sib-rec-path))
          sib-meta
          sib-components
          "")]
      [shared-rec-path (pg.record-path (& (gen.join-child (& out) "shared")))]
      [orphan-id (gen.bytes-digest (byte_buf.str-as-bytes "orphan-gen-c"))]
      [orphan-dir (gen.join-child (& parent) (& orphan-id))]
      [stale-stage (gen.join-child (& parent) ".tl-stage-999-deadbeef-0")]
      [stale-aside (gen.join-child (& out) ".tl-aside-999-deadbeef-0")]
      [active-snap (gen.join-child (& parent) ".tl-snap-777-cafe0001-0")]
      [active-snap-file (gen.join-child (& active-snap) "r")]
      (match (pg.commit-bin! (& sib-pub))
        [(BinCommitted vgen)
          (let
            [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
            unit)]
        [(BinViewsFailed vgen why)
          (let
            [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
            (test.assert-true false (str_cat.str-cat "sib views: " why)))]
        [(BinCommitFailed why)
          (test.assert-true false (str_cat.str-cat "sib commit: " why))])
      (test.assert-true (pg.remove-scratch! (& sib-scratch)) "rm sib scratch")
      ;; Create a sibling record that ALSO references `app-gen-id` (shared gen).
      (let
        [shared-rec
          (pg.Record
            (pg.RecordMeta
              "bin"
              "shared"
              "custom-prof"
              "x86_64-unknown-linux-gnu"
              "0"
              "0"
              "0123456789abcdef0123456789abcdef01234567"
              (pg.host-binding)
              (gen.bytes-digest (byte_buf.str-as-bytes "shared-inputs")))
            (__tl_make-array txn.ComponentBinding 0)
            app-rec.runtime
            (__tl_make-array txn.ComponentBinding 0))]
        (write-text (& shared-rec-path) (& (pg.encode (& shared-rec)))))
      ;; Seed an orphan generation, leftover stages, and an active `.tl-snap-*`.
      (test.assert-true
        (io.result-unit-ok? (fs.try-mkdir (& orphan-dir)))
        "mk orphan")
      (write-text (& (gen.join-child (& orphan-dir) "r")) "orphan")
      (test.assert-true
        (io.result-unit-ok? (fs.try-mkdir (& stale-stage)))
        "mk stage")
      (write-text (& (gen.join-child (& stale-stage) "x")) "stage")
      (test.assert-true
        (io.result-unit-ok? (fs.try-mkdir (& stale-aside)))
        "mk aside")
      (write-text (& (gen.join-child (& stale-aside) "0")) "aside")
      (test.assert-true
        (io.result-unit-ok? (fs.try-mkdir (& active-snap)))
        "mk snap")
      (write-text (& active-snap-file) "active-consumer-snapshot")
      ;; Remove app's own record, then run `pg.clean-generations!`:
      ;; - orphan & non-active stages MUST be removed;
      ;; - `app-gen-dir` (still referenced by `shared.generation`), `sib`'s gen,
      ;;   AND active `.tl-snap-*` consumer snapshot MUST ALL survive!
      (test.assert-true
        (gen.remove-file-at! (& out) "app.generation")
        "rm app rec")
      (test.assert-true (pg.clean-generations! (& out)) "clean-generations! 1")
      (test.assert-true (gen.absent? (& orphan-dir)) "orphan reclaimed")
      (test.assert-true (gen.absent? (& stale-stage)) "stale stage swept")
      (test.assert-true (gen.absent? (& stale-aside)) "stale aside swept")
      (test.assert-false (gen.absent? (& app-gen-dir)) "shared gen preserved")
      (expect
        (& (read-text (& active-snap-file)))
        "active-consumer-snapshot"
        "active consumer snapshot preserved")
      ;; Now remove `shared.generation`, corrupt `sib.generation` (malformed!),
      ;; and plant a second orphan. Fail-closed MUST preserve ALL generations!
      (test.assert-true
        (gen.remove-file-at! (& out) "shared.generation")
        "rm shared rec")
      (write-text
        (& sib-rec-path)
        "typelisp package generation v1\nmalformed\n")
      (let
        [orphan2-id (gen.bytes-digest (byte_buf.str-as-bytes "orphan-gen-2"))]
        [orphan2-dir (gen.join-child (& parent) (& orphan2-id))]
        (test.assert-true
          (io.result-unit-ok? (fs.try-mkdir (& orphan2-dir)))
          "mk orphan2")
        (write-text (& (gen.join-child (& orphan2-dir) "r")) "orphan2")
        (test.assert-true (pg.clean-generations! (& out)) "fail-closed clean")
        (test.assert-false
          (gen.absent? (& app-gen-dir))
          "malformed sibling fail-closed preserves app gen")
        (test.assert-false
          (gen.absent? (& orphan2-dir))
          "malformed sibling fail-closed preserves orphan2")
        (expect
          (& (read-text (& active-snap-file)))
          "active-consumer-snapshot"
          "active consumer snapshot still preserved")
        ;; Remove malformed sibling record: now unreachable gens are reclaimed,
        ;; while active `.tl-snap-*` still survives and keeps `.generations/`.
        (test.assert-true
          (gen.remove-file-at! (& out) "sib.generation")
          "rm malformed sib")
        (test.assert-true
          (pg.clean-generations! (& out))
          "clean after sib removed")
        (test.assert-true
          (gen.absent? (& app-gen-dir))
          "now-unreachable gen reclaimed")
        (test.assert-true (gen.absent? (& orphan2-dir)) "orphan2 reclaimed")
        (test.assert-false
          (gen.absent? (& active-snap))
          "active snap still survives")
        (test.assert-false
          (gen.absent? (& parent))
          ".generations kept while snap active")
        ;; Consumer closes its snapshot -> subsequent clean removes `.generations/`.
        (remove-tree (& active-snap))
        (test.assert-true (pg.clean-generations! (& out)) "final clean")
        (test.assert-true (gen.absent? (& parent)) "empty .generations removed")))
    (remove-tree (& out))))

(test
  package-generation-fault-boundaries-preserve-published-support
  (let
    [out (temp-dir)]
    [rec-path (pg.record-path (& (gen.join-child (& out) "app")))]
    (expect
      (& (commit-bin-status (& out) "seed" (& (pg.no-publish-faults))))
      "committed"
      "seed bin")
    (let
      [before-rec (read-text (& rec-path))]
      [before-rec-obj (current (& out))]
      [before-id (pg.canonical-bindings-id (& before-rec-obj.runtime))]
      ;; 1. Stage boundary faults (write, mode, close, reopen/verify).
      (let
        [stage-faults : (Array txn.StageFault 4)
          (array
            (txn.StageFault.FaultWriteFailure)
            (txn.StageFault.FaultModeFailure)
            (txn.StageFault.FaultCloseFailure)
            (txn.StageFault.FaultReopenFailure))]
        (for [i (iterator.range 0 4)]
          (let
            [f
              (pg.PublishFaults
                (txn.copy-fault (& (array-ref stage-faults i)))
                (txn.SupportPublishFault.SupportFaultNone)
                (txn.CommitFault.CommitFaultNone)
                false)]
            (test.assert-true
              (string.is-string-prefix-at
                (& (commit-bin-status (& out) "stage-fail" (& f)))
                "failed: "
                0)
              "stage boundary fault fails closed")
            (test.assert-true
              (string.eq (& (read-text (& rec-path))) (& before-rec))
              "record intact after stage fault")
            (test.assert-true (bin-fresh? (& out) "seed") "seed still fresh")
            (test.assert-i64-eq (stage-count (& out)) 0 "no leaked stages"))))
      ;; 2. Verify / support publish boundary faults (cross-verify reject & EACCES).
      (let
        [pub-faults : (Array txn.SupportPublishFault 2)
          (array
            (txn.SupportPublishFault.SupportFaultCrossVerifyReject)
            (txn.SupportPublishFault.SupportFaultPublishPermissionDenied))]
        (for [i (iterator.range 0 2)]
          (let
            [f
              (pg.PublishFaults
                (txn.StageFault.FaultNone)
                (match (array-ref pub-faults i)
                  [(SupportFaultCrossVerifyReject)
                    (txn.SupportPublishFault.SupportFaultCrossVerifyReject)]
                  [_
                    (txn.SupportPublishFault.SupportFaultPublishPermissionDenied)])
                (txn.CommitFault.CommitFaultNone)
                false)]
            (test.assert-true
              (string.is-string-prefix-at
                (& (commit-bin-status (& out) "pub-fail" (& f)))
                "failed: "
                0)
              "publish/verify boundary fault fails closed")
            (expect (& (read-text (& rec-path))) (& before-rec) "record intact")
            (test.assert-true (bin-fresh? (& out) "seed") "seed still fresh")
            (test.assert-i64-eq (stage-count (& out)) 0 "no leaked stages"))))
      ;; 3. Record-cutover fault: support generation WAS globally published
      ;;    and MUST NEVER be rollback-deleted when record rename fails!
      (let
        [f-cutover
          (pg.PublishFaults
            (txn.StageFault.FaultNone)
            (txn.SupportPublishFault.SupportFaultNone)
            (txn.CommitFault.CommitFaultRenamePermissionDenied)
            false)]
        (test.assert-true
          (string.is-string-prefix-at
            (& (commit-bin-status (& out) "cutover-fail" (& f-cutover)))
            "failed: "
            0)
          "record cutover fault fails closed")
        ;; Old record remains authoritative.
        (expect
          (& (read-text (& rec-path)))
          (& before-rec)
          "old record authoritative")
        (test.assert-true (bin-fresh? (& out) "seed") "old gen still fresh")
        ;; Globally published new support generation was NEVER rollback-deleted
        ;; (so BOTH old and new generation directories exist under `.generations/`).
        (test.assert-i64-eq
          (generation-count (& out))
          2
          "globally published support never rollback-deleted on cutover failure")
        ;; Explicit reachability collect reclaims the unreferenced new generation
        ;; while preserving the authoritative seed generation.
        (pg.collect! (& out))
        (test.assert-i64-eq
          (generation-count (& out))
          1
          "collect reclaims unreferenced")
        (test.assert-true
          (not
            (gen.absent?
              (&
                (gen.join-child (& (pg.generations-dir (& out))) (& before-id)))))
          "authoritative seed gen preserved"))
      ;; 4. Equal-content cutover failure: globally published shared generation
      ;;    stays intact and authoritative!
      (let
        [f-eq
          (pg.PublishFaults
            (txn.StageFault.FaultNone)
            (txn.SupportPublishFault.SupportFaultNone)
            (txn.CommitFault.CommitFaultRenameIoFailure)
            false)]
        (test.assert-true
          (string.is-string-prefix-at
            (& (commit-bin-status (& out) "seed" (& f-eq)))
            "failed: "
            0)
          "equal-content cutover fault fails closed")
        (test.assert-true
          (bin-fresh? (& out) "seed")
          "equal-content generation untouched after cutover failure")))
    (remove-tree (& out))))

(define conc-pg-out : String
  "")
(define conc-pg-lock : String
  "")
(define conc-pg-equal? : bool
  true)

(define (conc-pg-writer [id : i64]) : i64
  (let
    [out (string.copy (& conc-pg-out))]
    [lock-path (string.copy (& conc-pg-lock))]
    [tag : String
      (if conc-pg-equal?
        "same-payload"
        (if (= (% id 2) 0)
          "writer-alpha"
          "writer-beta"))]
    (for [_ (iterator.range 0 6)]
      (match (fs.file-lock-acquire (& lock-path))
        [(ErrFsFileLock _) (return 10)]
        [(OkFsFileLock lk)
          (let
            [res (commit-bin-status (& out) (& tag) (& (pg.no-publish-faults)))]
            [u (fs.file-lock-release lk)]
            (unless (io.result-unit-ok? u) (return 11))
            (unless (string.eq (& res) "committed") (return 12)))]))
    0))

(test
  package-generation-concurrent-equal-and-different-writers
  (let
    [root (temp-dir)]
    [out (gen.join-child (& root) "dev")]
    [lock-path
      (str_cat.str-cat (string.copy (& out)) ".typelisp-artifact.lock")]
    (test.assert-true (io.result-unit-ok? (fs.try-mkdir (& out))) "mk out")
    ;; Seed initial generation and materialize a #7664 consumer snapshot BEFORE
    ;; concurrent writers start.
    (expect
      (& (commit-bin-status (& out) "initial-seed" (& (pg.no-publish-faults))))
      "committed"
      "seed concurrent out")
    (let
      [seed-rec (current (& out))]
      (match (pg.resolve-section-generation!
        (& out)
        (& seed-rec.runtime)
        pg.never-cancel)
        [(ResolveSupportErr _) (test.assert-true false "resolve seed")]
        [(ResolveSupportOk vgen0)
          (let
            [vgen : txn.VerifiedSupportGeneration vgen0]
            [scfg (snap.default-snapshot-config)]
            [gdir (pg.generations-dir (& out))]
            (match (snap.materialize-run-snapshot!
              (& gdir)
              (& scfg)
              (&mut vgen)
              "executable"
              "runtime"
              "r"
              pg.never-cancel)
              [(SnapshotErr _) (test.assert-true false "materialize seed snap")]
              [(SnapshotOkResult snapshot)
                ;; Phase 1: Concurrent equal writers.
                (set! conc-pg-out (string.copy (& out)))
                (set! conc-pg-lock (string.copy (& lock-path)))
                (set! conc-pg-equal? true)
                (match (unsafe
                  (thread.spawn conc-pg-writer 0))
                  [(ThreadSpawnErr _) (test.assert-true false "spawn eq 0")]
                  [(ThreadSpawnOk t0)
                    (match (unsafe
                      (thread.spawn conc-pg-writer 1))
                      [(ThreadSpawnErr _)
                        (let
                          [_
                            (unsafe
                              (thread.join t0))]
                          (test.assert-true false "spawn eq 1"))]
                      [(ThreadSpawnOk t1)
                        (let
                          [r0
                            (match (unsafe
                              (thread.join t0))
                              [(ThreadJoinOk c) c]
                              [(ThreadJoinErr _) -1])]
                          [r1
                            (match (unsafe
                              (thread.join t1))
                              [(ThreadJoinOk c) c]
                              [(ThreadJoinErr _) -1])]
                          (test.assert-i64-eq r0 0 "eq writer 0 ok")
                          (test.assert-i64-eq r1 0 "eq writer 1 ok"))])])
                (test.assert-true
                  (bin-fresh? (& out) "same-payload")
                  "equal writers converged cleanly")
                (test.assert-i64-eq
                  (generation-count (& out))
                  1
                  "1 live gen after eq")
                (test.assert-i64-eq
                  (stage-count (& out))
                  0
                  "0 leaked stages after eq")
                ;; Phase 2: Concurrent different writers.
                (set! conc-pg-equal? false)
                (match (unsafe
                  (thread.spawn conc-pg-writer 0))
                  [(ThreadSpawnErr _) (test.assert-true false "spawn diff 0")]
                  [(ThreadSpawnOk t0)
                    (match (unsafe
                      (thread.spawn conc-pg-writer 1))
                      [(ThreadSpawnErr _)
                        (let
                          [_
                            (unsafe
                              (thread.join t0))]
                          (test.assert-true false "spawn diff 1"))]
                      [(ThreadSpawnOk t1)
                        (let
                          [r0
                            (match (unsafe
                              (thread.join t0))
                              [(ThreadJoinOk c) c]
                              [(ThreadJoinErr _) -1])]
                          [r1
                            (match (unsafe
                              (thread.join t1))
                              [(ThreadJoinOk c) c]
                              [(ThreadJoinErr _) -1])]
                          (test.assert-i64-eq r0 0 "diff writer 0 ok")
                          (test.assert-i64-eq r1 0 "diff writer 1 ok"))])])
                ;; Final authoritative record must be ONE complete valid generation
                ;; (either writer-alpha or writer-beta, never mixed or corrupted).
                (test.assert-true
                  (or
                    (bin-fresh? (& out) "writer-alpha")
                    (bin-fresh? (& out) "writer-beta"))
                  "different writers converged to a complete valid generation")
                (test.assert-i64-eq
                  (generation-count (& out))
                  1
                  "1 live gen after diff")
                (test.assert-i64-eq
                  (stage-count (& out))
                  0
                  "0 leaked stages after diff")
                ;; Consumer snapshot materialized BEFORE concurrent writers MUST
                ;; still hold the exact initial-seed bytes!
                (expect
                  (& (read-text (snap.snapshot-path-at (& snapshot) 0)))
                  "runtime:initial-seed"
                  "consumer snapshot survived concurrent writers and GC")
                (let
                  [clean (snap.close-snapshot! snapshot)]
                  (test.assert-true (snap.cleanup-ok? (& clean)) "close snap"))])
            (let
              [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
              unit))]))
    (remove-tree (& root))))