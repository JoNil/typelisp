;; Executable package generation records (#7412): the record codec admits
;; exactly one canonical v1 record; publication keeps the old record in
;; charge through every injected failure or abandoned writer, reuses the
;; clean side's generation, replaces damaged ones, and collects only when
;; every record can be read. Fake scratch outputs only.
(import build_artifact_generation as gen)
(import build_package_generation as pg)
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.iterator)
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

(define (sample-record [debug? : bool] [tlci? : bool]) : pg.Record
  (let
    [count : i64
      (if debug?
        5
        4)]
    [runtime : (__tl_dyn-array gen.Binding) (__tl_make-array gen.Binding count)]
    [tlci : (__tl_dyn-array gen.Binding)
      (__tl_make-array
        gen.Binding
        (if tlci?
          1
          0))]
    (set! (array-ref runtime 0) (binding "assembly" "a.s" "asm"))
    (set! (array-ref runtime 1) (binding "object" "o.o" "obj"))
    (set! (array-ref runtime 2) (binding "runtime" "r" "exe"))
    (when
      debug?
      (set! (array-ref runtime 3) (binding "debug-symbols" "r.pdb" "pdb")))
    (set!
      (array-ref runtime (- count 1))
      (binding "runtime-inputs" "f.runtime-inputs" "in"))
    (when tlci? (set! (array-ref tlci 0) (binding "tlci" "t.tlci" "tlci")))
    (pg.Record
      (gen.bytes-digest (byte_buf.str-as-bytes "inputs"))
      (string.copy "-")
      runtime
      tlci)))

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
  (for [shape (iterator.range 0 4)]
    (let
      [record (sample-record (>= shape 2) (= (% shape 2) 1))]
      [text : String (pg.encode (& record))]
      (match (pg.decode (string.copy (& text)))
        [(Admitted back)
          (expect (& (pg.encode (& back))) (& text) "round trip")]
        [(Malformed why)
          (test.assert-true false (str_cat.str-cat "decode: " why))]
        [(Absent) (test.assert-true false "absent")])))
  (let
    [text : String (pg.encode (& (sample-record false true)))]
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
      (malformed? (mutate (& text) "tlci t.tlci" "tlci  t.tlci"))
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

;: A fake build of `app` whose runtime bytes are `runtime` and TLCI `tlci`.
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
  [components : (__tl_dyn-array pg.Component)]
  [tlci : (& str)]) : pg.Publication
  (pg.Publication
    (string.copy out)
    (pg.record-path (& (fs.path-join out "app")))
    components
    (string.copy "t.tlci")
    (string.copy tlci)
    (fs.path-join out "app.tlci")
    (gen.bytes-digest (byte_buf.str-as-bytes "inputs"))
    (string.copy "-")
    (string.copy "")))

(define (commit-text [result : (& pg.Committed)]) : String
  (match result
    [(Committed) (string.copy "committed")]
    [(CommitFailed why) (str_cat.str-cat "failed: " (string.copy why))]
    [(ViewsFailed why) (str_cat.str-cat "views: " (string.copy why))]))

(define (commit
  [out : (& str)]
  [runtime : (& str)]
  [tlci : (& str)]
  [runtime-dirty : bool]
  [tlci-dirty : bool]
  [faults : gen.Faults]) : pg.Committed
  (let
    [txn : gen.Txn (gen.txn (gen.no-faults))]
    [components (build-scratch (&mut txn) out runtime)]
    [scratch : String (fs.dirname (& (array-ref components 0).scratch))]
    [old : pg.Admission
      (pg.read-record (& (pg.record-path (& (fs.path-join out "app")))))]
    [p : pg.Publication (publication out components tlci)]
    ;; Faults count from the commit; the caller owns its scratch.
    (set! txn.faults faults)
    (let
      [result (pg.commit! (&mut txn) (& p) (& old) runtime-dirty tlci-dirty)]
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

(define (fresh?
  [out : (& str)]
  [record : (& pg.Record)]
  [runtime : (& str)]
  [tlci : (& str)]) : bool
  (let
    [views : (__tl_dyn-array String) (__tl_make-array String 4)]
    [names : (Array String 4)
      (array "app.s" "app.o" "app" "app.runtime-inputs")]
    [asm : String (str_cat.str-cat "assembly:" (string.copy runtime))]
    (for [i (iterator.range 0 4)]
      (set! (array-ref views i) (fs.path-join out (& (array-ref names i)))))
    (and
      (pg.runtime-fresh?
        out
        record
        (& (gen.bytes-digest (byte_buf.str-as-bytes "inputs")))
        (& asm)
        (& views)
        true)
      (pg.tlci-fresh? out record (& (fs.path-join out "app.tlci")) tlci))))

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
  package-generation-publishes-one-side-and-reuses-the-other
  (let
    [out (temp-dir)]
    (expect
      (&
        (commit-text (& (commit (& out) "one" "T1" true true (gen.no-faults)))))
      "committed"
      "first build")
    (let
      [first (current (& out))]
      [tlci-name : String (gen.generation-name (& first.tlci))]
      (test.assert-true
        (fresh? (& out) (& first) "one" "T1")
        "first build is fresh")
      (test.assert-false
        (fresh? (& out) (& first) "two" "T1")
        "runtime change is dirty")
      (test.assert-false
        (fresh? (& out) (& first) "one" "T2")
        "TLCI change is dirty")
      (expect
        (& (read-text (& (fs.path-join (& out) "app"))))
        "runtime:one"
        "runtime copy")
      (expect
        (& (read-text (& (fs.path-join (& out) "app.tlci"))))
        "T1"
        "TLCI copy")
      ;; Runtime-only: a new runtime generation, the same TLCI generation.
      (expect
        (&
          (commit-text
            (& (commit (& out) "two" "T1" true false (gen.no-faults)))))
        "committed"
        "runtime-only build")
      (let
        [second (current (& out))]
        (test.assert-true
          (fresh? (& out) (& second) "two" "T1")
          "runtime-only build is fresh")
        (expect
          (& (gen.generation-name (& second.tlci)))
          (& tlci-name)
          "TLCI generation kept")
        (test.assert-i64-eq
          (generation-count (& out))
          2
          "old runtime generation collected")
        (test.assert-i64-eq (stage-count (& out)) 0 "no stage left")
        ;; TLCI-only: the runtime generation stays.
        (expect
          (&
            (commit-text
              (& (commit (& out) "two" "T2" false true (gen.no-faults)))))
          "committed"
          "TLCI-only build")
        (let
          [third (current (& out))]
          (test.assert-true
            (fresh? (& out) (& third) "two" "T2")
            "TLCI-only build is fresh")
          (expect
            (& (gen.generation-name (& third.runtime)))
            (& (gen.generation-name (& second.runtime)))
            "runtime generation kept")
          (expect
            (& (read-text (& (fs.path-join (& out) "app"))))
            "runtime:two"
            "runtime copy kept"))))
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
            (&
              (commit-text
                (& (commit (& out) "one" "T1" true true (gen.no-faults)))))
            "committed"
            "first build")
          (let
            [before : String (read-text (& record-path))]
            [old (current (& out))]
            [result
              (commit
                (& out)
                "two"
                "T2"
                true
                true
                (gen.Faults step (= abandon 1)))]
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
                ;; The old record stays in charge and its generations whole.
                (expect (& (read-text (& record-path))) (& before) (& what))
                (test.assert-true
                  (gen.generation-holds?
                    (& (pg.generation-dir (& out) (& old.runtime)))
                    (& old.runtime)
                    true)
                  (string.copy (& what)))
                (test.assert-true
                  (gen.generation-holds?
                    (& (pg.generation-dir (& out) (& old.tlci)))
                    (& old.tlci)
                    true)
                  (string.copy (& what)))]
              [(ViewsFailed _)
                ;; Committed: the new record names complete generations.
                (let
                  [now (current (& out))]
                  (test.assert-true
                    (gen.generation-holds?
                      (& (pg.generation-dir (& out) (& now.runtime)))
                      (& now.runtime)
                      true)
                    (string.copy (& what))))])
            (unless
              done
              ;; The next writer removes every stage and finishes the build.
              (expect
                (&
                  (commit-text
                    (& (commit (& out) "two" "T2" true true (gen.no-faults)))))
                "committed"
                (& (str_cat.str-cat (string.copy (& what)) " retry")))
              (test.assert-true
                (fresh? (& out) (& (current (& out))) "two" "T2")
                (string.copy (& what)))
              (test.assert-i64-eq
                (stage-count (& out))
                0
                (string.copy (& what)))
              (test.assert-i64-eq
                (generation-count (& out))
                2
                (string.copy (& what)))))
          (remove-tree (& out))
          (+= step 1))))))

(test
  package-generation-replaces-a-damaged-generation-and-skips-collection
  (let
    [out (temp-dir)]
    (expect
      (&
        (commit-text (& (commit (& out) "one" "T1" true true (gen.no-faults)))))
      "committed"
      "first build")
    (let
      [first (current (& out))]
      [runtime-dir : String (pg.generation-dir (& out) (& first.runtime))]
      ;; Damage the published runtime generation: a rebuild of the same bytes
      ;; replaces it whole instead of reusing it.
      (write-text (& (fs.path-join (& runtime-dir) "r")) "tampered")
      (test.assert-false
        (gen.generation-holds? (& runtime-dir) (& first.runtime) true)
        "damaged generation")
      (test.assert-false
        (fresh? (& out) (& first) "one" "T1")
        "damage is not fresh")
      (expect
        (&
          (commit-text
            (& (commit (& out) "one" "T1" true false (gen.no-faults)))))
        "committed"
        "rebuild")
      (test.assert-true
        (gen.generation-holds? (& runtime-dir) (& first.runtime) true)
        "replaced generation")
      ;; An unreadable record may name any generation: nothing is collected.
      (write-text (& (fs.path-join (& out) "other.generation")) "garbage")
      (expect
        (&
          (commit-text
            (& (commit (& out) "two" "T1" true false (gen.no-faults)))))
        "committed"
        "build beside a malformed record")
      (test.assert-true
        (gen.generation-holds? (& runtime-dir) (& first.runtime) true)
        "unnamed generation kept while a record is malformed"))
    (remove-tree (& out))))