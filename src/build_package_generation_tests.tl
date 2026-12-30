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
        [path : String (fs.path-join (& scratch) (& (array-ref names i)))]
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
            (fs.path-join out (& (array-ref views i)))))))
    out-components))

(define (bin-pub [out : (& str)] [components : (__tl_dyn-array pg.Component)]) : pg.BinPublication
  (pg.BinPublication
    (string.copy out)
    (pg.record-path (& (fs.path-join out "app")))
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
    (test.assert-true (pg.remove-scratch! (& scratch)) "remove scratch")
    status))

(define (current [out : (& str)]) : pg.Record
  (match (pg.read-record (& (pg.record-path (& (gen.join-child out "app")))))
    [(Admitted record) record]
    [(Malformed why) (io.panic (str_cat.str-cat "record malformed: " why))]
    [(Absent) (io.panic "record absent")]))

(define (bin-fresh? [out : (& str)] [runtime : (& str)]) : bool
  (let
    [adm (pg.read-record (& (pg.record-path (& (gen.join-child out "app")))))]
    [meta (sample-bin-meta false)]
    [asm (str_cat.str-cat "assembly:" (string.copy runtime))]
    (match (pg.resolve-fresh-bin-generation!
      out
      (& adm)
      (& meta)
      false
      (& asm)
      pg.never-cancel)
      [(BinFresh vgen)
        (let
          [_ : rooted.Outcome (txn.close-verified-generation! vgen)]
          true)]
      [(BinStale) false])))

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
  generations-dir-uses-package-slash-separator
  (expect
    (& (pg.generations-dir "D:/pkg/target/dev"))
    "D:/pkg/target/dev/.generations"
    "package generations path"))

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
  [faults : gen.Faults]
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
  [_faults : gen.Faults]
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
        (pg.commit-library! (&mut lib) (&mut pub) (& prefix) mask cancelled?)]
      (test.assert-true (pg.remove-scratch! (& dir)) "cleanup scratch")
      result)))

(define (expect-resolution [out : (& str)] [expected : (& str)]) : unit
  (let
    [lib
      (pg.open-library (& (fs.path-join out "libsample.a")) (& (coordinate)))]
    (expect (& lib.resolved) expected "library resolution")
    (test.assert-true (not (pg.has-runtime? (& lib))) "interface only")))

(test
  package-library-cancellation
  (let
    [out (temp-dir)]
    (expect
      (& (commit-text (& (commit-interface (& out) "old" (gen.no-faults) 0))))
      "committed"
      "seed")
    (expect
      (& (commit-text (& (commit-interface (& out) "new" (gen.no-faults) 1))))
      "failed: library publication cancelled"
      "cancelled")
    (expect-resolution (& out) "old")
    (pg.collect! (& out))
    (test.assert-i64-eq (generation-count (& out)) 1 "cancelled generation")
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