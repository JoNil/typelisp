;; Executable package generation records (#7412): the record codec admits
;; exactly one canonical v1 record; freshness rejects any byte change to a
;; generation or copy, even one that keeps its size; publication keeps the
;; old record in charge through every injected failure or abandoned writer,
;; replaces damaged generations, and collects only when every record can be
;; read. Fake scratch outputs only.
(import build_artifact_generation as gen)
(import build_package_generation as pg)
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.process)
(import stdlib.string)
(import stdlib.str_cat)
(import stdlib.test)

(define (temp-dir) : String
  (match (fs.try-create-temp-dir "typelisp-generation")
    [(OkIoString path) path]
    [(ErrIoString why) (io.panic (io.error-message why))]))

(define (remove-tree [path : (& str)]) : unit
  (when
    (= (fs.file-kind-status-no-follow path) fs.fs-file-kind-directory-code)
    (let
      [names : (__tl_dyn-array String) (gen.names-in path)]
      (for [name (& names)]
        (remove-tree (& (fs.path-join path name)))))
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

(define (admitted? [admission : (& pg.Admission)]) : bool
  (match admission
    [(Admitted _) true]
    [_ false]))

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

(define (binding [role : (& str)] [name : (& str)] [text : (& str)]) : gen.Binding
  (gen.Binding
    (string.copy role)
    (string.copy name)
    (string.string-length text)
    (gen.bytes-digest (byte_buf.str-as-bytes text))))

(define (sample-record [debug? : bool]) : pg.Record
  (let
    [count : i64
      (if debug?
        5
        4)]
    [runtime : (__tl_dyn-array gen.Binding) (__tl_make-array gen.Binding count)]
    (set! (array-ref runtime 0) (binding "assembly" "a.s" "asm"))
    (set! (array-ref runtime 1) (binding "object" "o.o" "obj"))
    (set! (array-ref runtime 2) (binding "runtime" "r" "exe"))
    (when
      debug?
      (set! (array-ref runtime 3) (binding "debug-symbols" "r.pdb" "pdb")))
    (set!
      (array-ref runtime (- count 1))
      (binding "runtime-inputs" "f.runtime-inputs" "in"))
    (pg.Record
      (gen.bytes-digest (byte_buf.str-as-bytes "inputs"))
      (string.copy "-")
      runtime)))

;: `text` with `old` replaced once by `new`, resealed.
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
  package-generation-record-codec-is-strict
  (for [shape (iterator.range 0 2)]
    (let
      [record (sample-record (= shape 1))]
      [text : String (pg.encode (& record))]
      (match (pg.decode (string.copy (& text)))
        [(Admitted back)
          (expect (& (pg.encode (& back))) (& text) "round trip")]
        [(Malformed why)
          (test.assert-true false (str_cat.str-cat "decode: " why))]
        [(Absent) (test.assert-true false "absent")])))
  (let
    [text : String (pg.encode (& (sample-record false)))]
    (test.assert-false (malformed? (string.copy (& text))) "canonical record")
    (test.assert-true
      (malformed? (str_cat.str-cat (string.copy (& text)) "x"))
      "trailing bytes")
    (test.assert-true
      (malformed?
        (string.substring (& text) 0 (- (string.string-length (& text)) 1)))
      "truncated")
    (test.assert-true
      (malformed? (mutate (& text) "generation v1" "generation v2"))
      "unknown version")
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
      (malformed? (mutate (& text) "object o.o 3" "object o.o 03"))
      "non-canonical size")
    (test.assert-true
      (malformed? (mutate (& text) "object o.o 3" "object o.o 4"))
      "generation name no longer matches")
    (test.assert-true
      (malformed? (mutate (& text) "external -" "external x"))
      "bad external identity")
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

;: A fake build of `app` whose runtime bytes are `runtime`.
(define (build-scratch
  [txn : (&mut gen.Txn)]
  [out : (& str)]
  [runtime : (& str)]) : (__tl_dyn-array pg.Component)
  (let
    [scratch : String
      (match (pg.begin-scratch! txn out)
        [(StageDir path) path]
        [(StageFailed why) (io.panic why)])]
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

(define (publication
  [out : (& str)]
  [components : (__tl_dyn-array pg.Component)]) : pg.Publication
  (pg.Publication
    (string.copy out)
    (pg.record-path (& (fs.path-join out "app")))
    components
    (gen.bytes-digest (byte_buf.str-as-bytes "inputs"))
    (string.copy "-")
    (string.copy "")))

(define (commit-text [result : (& pg.Committed)]) : String
  (match result
    [(Committed) (string.copy "committed")]
    [(CommitFailed why) (str_cat.str-cat "failed: " (string.copy why))]
    [(ViewsFailed why) (str_cat.str-cat "views: " (string.copy why))]))

(define (commit [out : (& str)] [runtime : (& str)] [faults : gen.Faults]) : pg.Committed
  (let
    [txn : gen.Txn (gen.txn (gen.no-faults))]
    [components (build-scratch (&mut txn) out runtime)]
    [scratch : String (fs.dirname (& (array-ref components 0).scratch))]
    [p : pg.Publication (publication out components)]
    ;; Faults count from the commit; the caller owns its scratch.
    (set! txn.faults faults)
    (let
      [result (pg.commit! (&mut txn) (& p))]
      (unless
        txn.abandoned
        (let
          [_ (gen.remove-generation! (& scratch))]
          unit))
      result)))

(define (current [out : (& str)]) : pg.Record
  (match (pg.read-record (& (pg.record-path (& (fs.path-join out "app")))))
    [(Admitted record) record]
    [(Malformed why) (io.panic (str_cat.str-cat "record malformed: " why))]
    [(Absent) (io.panic "record absent")]))

(define (fresh? [out : (& str)] [record : (& pg.Record)] [runtime : (& str)]) : bool
  (let
    [views : (__tl_dyn-array String) (__tl_make-array String 4)]
    [names : (Array String 4)
      (array "app.s" "app.o" "app" "app.runtime-inputs")]
    [asm : String (str_cat.str-cat "assembly:" (string.copy runtime))]
    (for [i (iterator.range 0 4)]
      (set! (array-ref views i) (fs.path-join out (& (array-ref names i)))))
    (pg.runtime-fresh?
      out
      record
      (& (gen.bytes-digest (byte_buf.str-as-bytes "inputs")))
      (& asm)
      (& views))))

(define (generation-count [out : (& str)]) : i64
  (let
    [count : i64 0]
    [names : (__tl_dyn-array String)
      (gen.names-in (& (pg.generations-dir out)))]
    (for [name (& names)]
      (when (gen.hex-digest? name) (+= count 1)))
    count))

(define (stage-count [out : (& str)]) : i64
  (let
    [count : i64 0]
    [names : (__tl_dyn-array String)
      (gen.names-in (& (pg.generations-dir out)))]
    (for [name (& names)]
      (when (string.is-string-prefix-at name ".stage-" 0) (+= count 1)))
    count))

(test
  package-generation-freshness-verifies-every-byte
  (let
    [out (temp-dir)]
    (expect
      (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
      "committed"
      "first build")
    (let
      [first (current (& out))]
      [object : String
        (fs.path-join (& (pg.generation-dir (& out) (& first.runtime))) "o.o")]
      (test.assert-true (fresh? (& out) (& first) "one") "first build is fresh")
      (test.assert-false (fresh? (& out) (& first) "two") "change is dirty")
      (expect
        (& (read-text (& (fs.path-join (& out) "app"))))
        "runtime:one"
        "runtime copy")
      ;; Same-size changes to a generation file or a copy are dirty.
      (write-text (& object) "object:ONE")
      (test.assert-false
        (fresh? (& out) (& first) "one")
        "same-size generation change is dirty")
      (write-text (& object) "object:one")
      (write-text (& (fs.path-join (& out) "app")) "runtime:ONE")
      (test.assert-false
        (fresh? (& out) (& first) "one")
        "same-size copy change is dirty")
      (expect
        (& (commit-text (& (commit (& out) "two" (gen.no-faults)))))
        "committed"
        "second build")
      (test.assert-true
        (fresh? (& out) (& (current (& out))) "two")
        "second build is fresh")
      (test.assert-i64-eq
        (generation-count (& out))
        1
        "old generation collected")
      (test.assert-i64-eq (stage-count (& out)) 0 "no stage left"))
    (remove-tree (& out))))

(test
  package-generation-failures-keep-the-old-record
  (for [abandon (iterator.range 0 2)]
    (let
      [step : i64 0]
      [done : bool false]
      (while (not done)
        (let
          [out (temp-dir)]
          [record-path : String
            (pg.record-path (& (fs.path-join (& out) "app")))]
          (expect
            (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
            "committed"
            "first build")
          (let
            [before : String (read-text (& record-path))]
            [old (current (& out))]
            [result (commit (& out) "two" (gen.Faults step (= abandon 1)))]
            [what : String
              (str_cat.str-cat
                "step "
                (string.int->string step)
                (if (= abandon 1)
                  " abandoned"
                  " failed"))]
            (match (& result)
              [(Committed) (set! done true)]
              [(CommitFailed _)
                ;; The old record stays in charge and its generation whole.
                (expect (& (read-text (& record-path))) (& before) (& what))
                (test.assert-true
                  (gen.generation-holds?
                    (& (pg.generations-dir (& out)))
                    (& old.runtime))
                  (string.copy (& what)))]
              [(ViewsFailed _)
                ;; Committed: the new record names a complete generation.
                (let
                  [now (current (& out))]
                  (test.assert-true
                    (gen.generation-holds?
                      (& (pg.generations-dir (& out)))
                      (& now.runtime))
                    (string.copy (& what))))])
            (unless
              done
              ;; The next writer removes every stage and finishes the build.
              (expect
                (& (commit-text (& (commit (& out) "two" (gen.no-faults)))))
                "committed"
                (& (str_cat.str-cat (string.copy (& what)) " retry")))
              (test.assert-true
                (fresh? (& out) (& (current (& out))) "two")
                (string.copy (& what)))
              (test.assert-i64-eq
                (stage-count (& out))
                0
                (string.copy (& what)))
              (test.assert-i64-eq
                (generation-count (& out))
                1
                (string.copy (& what)))))
          (remove-tree (& out))
          (+= step 1))))))

(test
  package-generation-replaces-a-damaged-generation-and-skips-collection
  (let
    [out (temp-dir)]
    (expect
      (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
      "committed"
      "first build")
    (let
      [first (current (& out))]
      [runtime-dir : String (pg.generation-dir (& out) (& first.runtime))]
      ;; Damage the published runtime generation: a rebuild of the same bytes
      ;; replaces it whole instead of reusing it.
      (write-text (& (fs.path-join (& runtime-dir) "r")) "tampered")
      (test.assert-false
        (gen.generation-holds?
          (& (pg.generations-dir (& out)))
          (& first.runtime))
        "damaged generation")
      (test.assert-false (fresh? (& out) (& first) "one") "damage is not fresh")
      (expect
        (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
        "committed"
        "rebuild")
      (test.assert-true
        (gen.generation-holds?
          (& (pg.generations-dir (& out)))
          (& first.runtime))
        "replaced generation")
      ;; An unreadable record may name any generation: nothing is collected.
      (write-text (& (fs.path-join (& out) "other.generation")) "garbage")
      (expect
        (& (commit-text (& (commit (& out) "two" (gen.no-faults)))))
        "committed"
        "build beside a malformed record")
      (test.assert-true
        (gen.generation-holds?
          (& (pg.generations-dir (& out)))
          (& first.runtime))
        "unnamed generation kept while a record is malformed"))
    (remove-tree (& out))))

;: Link `link` to the directory `target`: a symlink, or on Windows an
;: unprivileged junction.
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

;; Links planted under a generation's or a stage's name are unlinked
;; themselves by stage removal and collection, never followed to the files
;; beside their targets.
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
      (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
      "committed"
      "first build")
    (test.assert-true (io.result-unit-ok? (fs.try-mkdir (& outside))) "outside")
    (write-text (& sentinel) "kept")
    (make-dir-link! (& hex-link) (& outside))
    (make-dir-link! (& stage-link) (& outside))
    (expect
      (& (commit-text (& (commit (& out) "two" (gen.no-faults)))))
      "committed"
      "collecting build")
    (expect (& (read-text (& sentinel))) "kept" "file beside a link target")
    (test.assert-true (gen.absent? (& hex-link)) "generation link removed")
    (test.assert-true (gen.absent? (& stage-link)) "stage link removed")
    (remove-tree (& out))))

;; A stage that cannot be removed yet (on Windows, one holding a running
;; image) keeps its name; a later writer with the same process id takes the
;; next one.
(test
  generation-stage-skips-a-name-in-use
  (let
    [out (temp-dir)]
    [probe : gen.Txn (gen.txn (gen.no-faults))]
    [taken : String (fs.path-join (& out) (& (gen.stage-name (&mut probe) "")))]
    [txn : gen.Txn (gen.txn (gen.no-faults))]
    (test.assert-true (io.result-unit-ok? (fs.try-mkdir (& taken))) "taken")
    (match (gen.create-stage! (&mut txn) (& out))
      [(StageDir stage)
        (test.assert-false (string.eq (& stage) (& taken)) "a fresh name")]
      [(StageFailed why) (test.assert-true false why)])
    (remove-tree (& out))))

(define (move! [from : (& str)] [to : (& str)]) : unit
  (test.assert-true (io.result-unit-ok? (fs.try-rename from to)) "rename"))

(test
  generation-publishes-only-the-claimed-stage
  (let
    [out (temp-dir)]
    [held (fs.path-join (& out) "held")]
    [target (fs.path-join (& out) "target")]
    [txn (gen.txn (gen.no-faults))]
    (with
      ([stage
          (match (gen.claim-stage! (&mut txn) (& out))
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
                gen.remove-generation!))
            "")
          "refuse the replacement")
        (test.assert-true (gen.absent? (& target)) "no publication")
        (test.assert-false
          (gen.discard-stage! (&mut stage) gen.remove-generation!)
          "refuse cleanup of the replacement")
        (expect (& (read-text (& member))) "other" "replacement intact"))
      (move! (& stage.path) (& (fs.path-join (& out) "other")))
      (move! (& held) (& stage.path))
      (expect
        (&
          (gen.install! (&mut txn) (&mut stage) "target" gen.remove-generation!))
        ""
        "publish the original"))
    (expect
      (& (read-text (& (fs.path-join (& target) "member"))))
      "ours"
      "published bytes")
    (remove-tree (& out))))

(define (restore-link! [link : (& str)] [target : (& str)]) : unit
  (test.assert-true
    (io.result-unit-ok?
      (cfg windows (fs.try-remove-dir link) (fs.try-remove-file link)))
    "remove link")
  (move! target link))

(test
  generation-close-failure-after-rename-keeps-publication
  (let
    [out (temp-dir)]
    [target (fs.path-join (& out) "published")]
    [txn (gen.txn (gen.no-faults))]
    (with
      ([stage
          (match (gen.claim-stage! (&mut txn) (& out))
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
          (gen.discard-stage! (&mut stage) gen.remove-generation!)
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
    [txn (gen.txn (gen.no-faults))]
    [p (publication (& out) (build-scratch (&mut txn) (& out) "one"))]
    [stage (& (array-ref p.runtime 0).scratch)]
    [orphan
      (fs.path-join
        (& parent)
        (& (gen.bytes-digest (byte_buf.str-as-bytes "unused"))))]
    (write-text (& orphan) "keep")
    (move! (& out) (& held))
    (make-dir-link! (& out) (& held))
    (match (pg.commit! (&mut txn) (& p))
      [(CommitFailed _) unit]
      [_ (test.assert-true false "publish through a linked output")])
    (pg.collect! (& out))
    (match (pg.begin-scratch! (&mut txn) (& out))
      [(StageFailed _) unit]
      [_ (test.assert-true false "scratch through a linked output")])
    (restore-link! (& out) (& held))
    (test.assert-i64-eq (generation-count (& out)) 1 "no outside publication")
    (expect (& (read-text stage)) "assembly:one" "outside scratch")
    (expect (& (read-text (& orphan))) "keep" "outside generation")
    (expect
      (& (commit-text (& (commit (& out) "two" (gen.no-faults)))))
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
      (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
      "committed"
      "first build")
    (let
      [first (current (& out))]
      [dir (pg.generation-dir (& out) (& first.runtime))]
      [object (fs.path-join (& dir) "o.o")]
      [stage (fs.path-join (& parent) ".stage-7-1")]
      [orphan
        (fs.path-join
          (& parent)
          (& (gen.bytes-digest (byte_buf.str-as-bytes "orphan"))))]
      [txn (gen.txn (gen.no-faults))]
      (cfg
        windows
        (begin
          (test.assert-false
            (gen.unlink-junction! (& parent) (& (fs.basename (& dir))))
            "keep a physical generation")
          (test.assert-false
            (gen.unlink-junction! (& dir) "o.o")
            "keep a regular file")))
      (move! (& parent) (& held))
      (make-dir-link! (& parent) (& held))
      (test.assert-false (fresh? (& out) (& first) "one") "linked parent")
      (write-text (& stage) "stage")
      (write-text (& orphan) "orphan")
      (match (pg.begin-scratch! (&mut txn) (& out))
        [(StageFailed _) unit]
        [_ (test.assert-true false "scratch under linked parent")])
      (pg.collect! (& out))
      (restore-link! (& parent) (& held))
      (expect (& (read-text (& stage))) "stage" "outside stage")
      (expect (& (read-text (& orphan))) "orphan" "outside orphan")
      (test.assert-true (fresh? (& out) (& first) "one") "restored parent")
      (move! (& dir) (& held))
      (make-dir-link! (& dir) (& held))
      (test.assert-false (fresh? (& out) (& first) "one") "linked generation")
      (expect
        (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
        "committed"
        "replace link")
      (expect
        (& (read-text (& (fs.path-join (& held) "o.o"))))
        "object:one"
        "outside object")
      (match (gen.read-generation
        (& outside)
        "held"
        (gen.Bound (& first.runtime)))
        [(Verified _) unit]
        [_ (test.assert-true false "outside generation must remain intact")])
      (test.assert-true (fresh? (& out) (& first) "one") "physical replacement")
      (let
        [saved (fs.path-join (& outside) "saved")]
        (move! (& object) (& saved))
        (make-dir-link! (& object) (cfg windows (& held) (& saved)))
        (test.assert-false (fresh? (& out) (& first) "one") "linked component")
        (expect
          (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
          "committed"
          "replace component link")
        (expect (& (read-text (& saved))) "object:one" "outside component")
        (test.assert-true (fresh? (& out) (& first) "one") "restored component"))
      (write-text (& (fs.path-join (& dir) "extra")) "unexpected")
      (test.assert-false (fresh? (& out) (& first) "one") "extra member")
      (expect
        (& (commit-text (& (commit (& out) "one" (gen.no-faults)))))
        "committed"
        "replace extra")
      (test.assert-true (fresh? (& out) (& first) "one") "restored membership"))
    (remove-tree (& outside))
    (remove-tree (& out))))