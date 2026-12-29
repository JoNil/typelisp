;; Generation-addressed publication of stored toolchain profiles (#7368):
;; every injected failure or abandoned writer leaves readers the complete old
;; or new generation, recovery removes exactly the stages and orphans, a
;; stale observation or selection is a conflict, and swapped, partial or
;; unknown-version records are refused. Fake roots and stores only.
(import toolchain_profile_store as store)
(import build_artifact_generation as gen)
(import toolchain_profile_revalidate as rv)
(import toolchain_profile_linux_import as li)
(import toolchain_profile_linux_import_types as t)
(import tests.toolchain_profile_linux_import_tests as linux-fixture)
(import build_package_generation_tests as pgt)
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.process)
(import stdlib.string)
(import stdlib.str_cat)
(import stdlib.test)

;: One imported profile of the fake Linux tree with its frame and the
;: bindings of its roots beneath `host`.
(defstruct Fixture
  (id String)
  (mode String)
  (key String)
  (frame (__tl_dyn-array u8))
  (bindings rv.ToolchainRootBindings))

(define (fixture [mode : i64] [host : (& str)]) : Fixture
  (let
    [req (linux-fixture.fake-request false)]
    [bound (linux-fixture.fake-binding (& req) host)]
    [result
      (linux-fixture.imported (li.import-linux-profiles (& req) (& bound)))]
    (match (& (array-ref result.modes mode).status)
      [(t.ModeProfile profile frame _)
        (let
          [key : String (store.import-key (& profile.id) (& (mode-key mode)))]
          (Fixture
            (string.copy (& profile.id))
            (mode-key mode)
            key
            (store.copy-array frame)
            (rv.ToolchainRootBindings
              rv.bindings-version
              (rv.copy-roots (& bound.roots)))))]
      [_ (io.panic "missing fake Linux profile")])))

(define (mode-key [mode : i64]) : String
  (if (= mode 1)
    "dyn-nonpie"
    "pie"))

(define (temp-store) : String
  (match (fs.try-create-temp-dir "typelisp-store")
    [(OkIoString path) path]
    [(ErrIoString why) (io.panic (io.error-message why))]))

;: Remove `path` and everything beneath it.
(define (remove-tree [path : (& str)]) : unit
  (when
    (= (fs.file-kind-status-no-follow path) fs.fs-file-kind-directory-code)
    (let
      [names : (__tl_dyn-array String) (pgt.names-in path)]
      (for [name (& names)]
        (remove-tree (& (gen.join-child path name)))))
    (let
      [_ (fs.try-remove-dir-if-exists path)]
      unit))
  (let
    [_ (fs.try-remove-file-if-exists path)]
    unit))

(define (remove-gen! [dir : (& str)] [id : (& str)]) : bool
  (with
    ([root
        (match (gen.open-generations dir (& store.generations-child) false)
          [(Opened d) d]
          [_ (return false)])
        rooted.drop-directory])
    (and
      (store.remove-generation-in! (& root) id)
      (rooted.ok? (rooted.close-directory! (&mut root))))))

(define (save
  [dir : (& str)]
  [f : (& Fixture)]
  [expected : (& str)]
  [faults : gen.Faults]) : store.SaveResult
  (store.save!
    dir
    (& f.id)
    (& f.mode)
    (& f.key)
    (& f.frame)
    (& f.bindings)
    expected
    true
    faults))

(define (observed [dir : (& str)] [f : (& Fixture)]) : String
  (store.observe-head dir (& f.id) (& f.mode)))

(define (result-text [result : (& store.SaveResult)]) : String
  (match result
    [(Saved) (string.copy "saved")]
    [(Unchanged) (string.copy "unchanged")]
    [(Conflict why) (str_cat.str-cat "conflict: " (string.copy why))]
    [(SaveFailed why) (str_cat.str-cat "failed: " (string.copy why))]))

;: The generation `f`'s entry loads at, or the reason it does not load.
(define (loaded [dir : (& str)] [f : (& Fixture)]) : String
  (match (store.load dir (& f.id) (& f.mode) (& f.key))
    [(Loaded stored) stored.generation]
    [(Stale why) (str_cat.str-cat "stale: " why)]))

;: Whether `a` sorts before `b` bytewise.
(define (before? [a : (& str)] [b : (& str)]) : bool
  (let
    [la : i64 (string.string-length a)]
    [lb : i64 (string.string-length b)]
    (for [i
      (iterator.range
        0
        (if (< la lb)
          la
          lb))]
      (let
        [ca : i64 (cast (string.string-ref a i) : i64)]
        [cb : i64 (cast (string.string-ref b i) : i64)]
        (when (!= ca cb) (return (< ca cb)))))
    (< la lb)))

;: `names` sorted bytewise, joined by spaces.
(define (joined [names : (& (__tl_dyn-array String))]) : String
  (let
    [count : i64 (array-length (deref names))]
    [sorted : (__tl_dyn-array String) (__tl_make-array String count)]
    [out : String ""]
    (for [i (iterator.range 0 count)]
      (set! (array-ref sorted i) (string.copy (& (array-ref (deref names) i)))))
    (for [i (iterator.range 0 count)]
      (for [j (iterator.range (+ i 1) count)]
        (when
          (before? (& (array-ref sorted j)) (& (array-ref sorted i)))
          (let
            [low : String (string.copy (& (array-ref sorted j)))]
            (set! (array-ref sorted j) (string.copy (& (array-ref sorted i))))
            (set! (array-ref sorted i) low)))))
    (for [i (iterator.range 0 count)]
      (set!
        out
        (str_cat.str-cat
          out
          (if (= i 0)
            ""
            " ")
          (string.copy (& (array-ref sorted i))))))
    out))

;: The names in `dir` in key order, joined by spaces: directory order varies
;: by host.
(define (listing [dir : (& str)]) : String
  (joined (& (pgt.names-in dir))))

(define (pair [first : (& str)] [second : (& str)]) : String
  (sorted (str_cat.str-cat (string.copy first) " " (string.copy second))))

;: The space-separated words of `text`, sorted.
(define (sorted [text : String]) : String
  (let
    [count : i64 1]
    [length : i64 (string.string-length (& text))]
    (for [i (iterator.range 0 length)]
      (when (= (string.string-ref (& text) i) ' ') (set! count (+ count 1))))
    (let
      [words : (__tl_dyn-array String) (__tl_make-array String count)]
      [start : i64 0]
      [k : i64 0]
      (for [i (iterator.range 0 (+ length 1))]
        (when
          (or (= i length) (= (string.string-ref (& text) i) ' '))
          (set!
            (array-ref words k)
            (string.substring (& text) start (- i start)))
          (set! k (+ k 1))
          (set! start (+ i 1))))
      (joined (& words)))))

(define (head-file [dir : (& str)] [f : (& Fixture)]) : String
  (store.head-path dir (& f.id) (& f.mode)))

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

(define (expect-prefix [actual : (& str)] [prefix : (& str)] [what : (& str)]) : unit
  (test.assert-true
    (string.is-string-prefix-at actual prefix 0)
    (str_cat.str-cat
      (string.copy what)
      ": expected "
      (string.copy prefix)
      "..., got "
      (string.copy actual))))

;: Write `f` as a generation and head of `dir` without the writer's
;: admission or lock, as another program could: its generation.
(define (plant! [dir : (& str)] [f : (& Fixture)]) : String
  (let
    [profile : byte_buf.ByteBuf (store.encode-profile (& f.frame))]
    [record : byte_buf.ByteBuf
      (store.encode-bindings (& f.key) (& profile) (& f.bindings))]
    [generation : String (store.buf-trailer-hex (& record))]
    [path : String (store.generation-dir dir (& generation))]
    (test.assert-true (store.ensure-dir (& path)) "plant generation")
    (test.assert-true
      (io.result-unit-ok?
        (io.try-write-file
          (& (fs.path-join (& path) "profile"))
          (byte_buf.as-bytes (& profile))))
      "plant profile")
    (test.assert-true
      (io.result-unit-ok?
        (io.try-write-file
          (& (fs.path-join (& path) "bindings"))
          (byte_buf.as-bytes (& record))))
      "plant bindings")
    (write-text
      (& (head-file dir f))
      (&
        (str_cat.str-cat
          (string.copy (& store.head-magic))
          (string.copy (& generation))
          "\n")))
    generation))

(test
  toolchain-store-identical-save-writes-nothing
  (let
    [dir (temp-store)]
    [a (fixture 2 (cfg windows "C:/sdk" "/sdk"))]
    (expect
      (& (result-text (& (save (& dir) (& a) "" (gen.no-faults)))))
      "saved"
      "first save")
    (let
      [generation (loaded (& dir) (& a))]
      [head-before (read-text (& (head-file (& dir) (& a))))]
      (test.assert-true (gen.hex-digest? (& generation)) "loads a generation")
      ;; Any write would reach the first fault point; an identical save
      ;; reaches none, so the head and generation files keep their mtimes.
      (for [abandon (iterator.range 0 2)]
        (expect
          (&
            (result-text
              (&
                (save (& dir) (& a) (& generation) (gen.Faults 0 (= abandon 1))))))
          "unchanged"
          "identical save"))
      (expect
        (& (read-text (& (head-file (& dir) (& a)))))
        (& head-before)
        "head bytes")
      (expect
        (& (listing (& (store.generations-dir (& dir)))))
        (& generation)
        "one generation")
      (remove-tree (& dir)))))

;; Fail or abandon each fault point of a reimport in turn: a reader sees the
;; complete old or new generation, a failure leaves exactly the old store,
;; and the next committing writer removes whatever an abandoned one left.
(test
  toolchain-store-faults-leave-a-complete-generation
  (let
    [dir (temp-store)]
    [a (fixture 2 (cfg windows "C:/sdk" "/sdk"))]
    [b (fixture 2 (cfg windows "C:/moved" "/moved"))]
    (expect
      (& (result-text (& (save (& dir) (& a) "" (gen.no-faults)))))
      "saved"
      "save old")
    (let
      [old (loaded (& dir) (& a))]
      [points : i64 0]
      (for [abandon (iterator.range 0 2)]
        (let
          [step : i64 0]
          [done : bool false]
          (while (not done)
            (let
              [result
                (save (& dir) (& b) (& old) (gen.Faults step (= abandon 1)))]
              [text (result-text (& result))]
              [seen (loaded (& dir) (& b))]
              (if (string.eq (& text) "saved")
                (begin
                  (set! done true)
                  (when (= abandon 0) (set! points step)))
                (begin
                  (expect-prefix
                    (& text)
                    (if (= abandon 1)
                      "failed: abandoned at "
                      "failed: injected failure at ")
                    "faulted save")
                  (test.assert-true
                    (or (string.eq (& seen) (& old)) (gen.hex-digest? (& seen)))
                    (str_cat.str-cat "reader after " text ": " seen))
                  (when
                    (= abandon 0)
                    (expect (& seen) (& old) (& text))
                    (expect
                      (& (listing (& (store.generations-dir (& dir)))))
                      (& old)
                      (& (str_cat.str-cat "exact cleanup after " text))))
                  ;; Recover: commit the new generation, then the old again.
                  (let
                    [now (observed (& dir) (& b))]
                    [_ (save (& dir) (& b) (& now) (gen.no-faults))]
                    (expect
                      (&
                        (result-text
                          (&
                            (save
                              (& dir)
                              (& a)
                              (& (observed (& dir) (& a)))
                              (gen.no-faults)))))
                      "saved"
                      "restore old"))
                  (expect
                    (& (listing (& (store.generations-dir (& dir)))))
                    (& old)
                    (& (str_cat.str-cat "recovered after " text)))
                  (expect
                    (& (listing (& dir)))
                    (& (listing-of (& dir) (& a)))
                    "no stages")))
              (set! step (+ step 1))))
          ;; The final save committed: reset for the next pass.
          (let
            [_
              (save (& dir) (& a) (& (observed (& dir) (& a))) (gen.no-faults))]
            unit)))
      (test.assert-true (= points 18) "every fault point was injected")
      (remove-tree (& dir)))))

;: The top-level names of a store holding `f`'s entry alone.
(define (listing-of [dir : (& str)] [f : (& Fixture)]) : String
  (sorted
    (str_cat.str-cat
      (fs.basename (& (head-file dir f)))
      " "
      (string.copy "generations")
      " "
      (string.copy "store.lock"))))

(test
  toolchain-store-conflicts-refuse-stale-observations
  (let
    [dir (temp-store)]
    [a (fixture 2 (cfg windows "C:/sdk" "/sdk"))]
    [b (fixture 2 (cfg windows "C:/moved" "/moved"))]
    [before (observed (& dir) (& a))]
    (expect (& before) "" "no head yet")
    (expect
      (& (result-text (& (save (& dir) (& a) (& before) (gen.no-faults)))))
      "saved"
      "first importer")
    (let
      [old (loaded (& dir) (& a))]
      ;; A second importer that observed the empty store must not overwrite.
      (expect-prefix
        (& (result-text (& (save (& dir) (& b) (& before) (gen.no-faults)))))
        "conflict: "
        "second importer")
      (expect (& (loaded (& dir) (& a))) (& old) "first import stays")
      ;; A selector that checked `old` loses to a reimport committed meanwhile.
      (expect
        (& (result-text (& (save (& dir) (& b) (& old) (gen.no-faults)))))
        "saved"
        "reimport")
      (expect-prefix
        (&
          (result-text
            (& (store.select! (& dir) (& a.id) (& old) (gen.no-faults)))))
        "conflict: "
        "stale selector")
      (match (store.read-selection (& dir) true)
        [(NoSelection) unit]
        [_ (test.assert-true false "a conflict writes no selection")])
      ;; A writer that cannot take the lock now skips the save.
      (match (fs.file-lock-acquire (& (fs.path-join (& dir) "store.lock")))
        [(OkFsFileLock lock)
          (expect
            (&
              (result-text
                (&
                  (store.save!
                    (& dir)
                    (& a.id)
                    (& a.mode)
                    (& a.key)
                    (& a.frame)
                    (& a.bindings)
                    (& (observed (& dir) (& a)))
                    false
                    (gen.no-faults)))))
            "failed: the profile store is busy"
            "busy store")
          (let
            [_ (fs.file-lock-release lock)]
            unit)]
        [(ErrFsFileLock _) (test.assert-true false "lock the fake store")])
      (remove-tree (& dir)))))

;; A selection keeps its pinned generation through a reimport; selecting
;; again releases it. A faulted selection leaves the previous one.
(test
  toolchain-store-selection-pins-its-generation
  (let
    [dir (temp-store)]
    [a (fixture 2 (cfg windows "C:/sdk" "/sdk"))]
    [b (fixture 2 (cfg windows "C:/moved" "/moved"))]
    [other (fixture 1 (cfg windows "C:/sdk" "/sdk"))]
    (expect
      (& (result-text (& (save (& dir) (& a) "" (gen.no-faults)))))
      "saved"
      "save")
    (expect
      (& (result-text (& (save (& dir) (& other) "" (gen.no-faults)))))
      "saved"
      "save other")
    (let
      [old (loaded (& dir) (& a))]
      [go (loaded (& dir) (& other))]
      (expect
        (&
          (result-text
            (& (store.select! (& dir) (& a.id) (& old) (gen.no-faults)))))
        "saved"
        "select")
      (expect
        (&
          (result-text
            (& (store.select! (& dir) (& a.id) (& old) (gen.no-faults)))))
        "unchanged"
        "select again")
      (for [step (iterator.range 0 8)]
        (for [abandon (iterator.range 0 2)]
          (let
            [text
              (result-text
                (&
                  (store.select!
                    (& dir)
                    (& other.id)
                    (& go)
                    (gen.Faults step (= abandon 1)))))]
            [committed? : bool (or (= step 6) (= step 7))]
            (if (string.eq (& text) "saved")
              (test.assert-true
                (and committed? (or (= step 7) (= abandon 0)))
                (str_cat.str-cat
                  "only a collect failure or no fault commits: "
                  (string.int->string step)))
              (match (store.read-selection (& dir) true)
                [(Selected id _)
                  (unless committed? (expect (& id) (& a.id) (& text)))]
                [_ (test.assert-true false text)]))
            (expect
              (&
                (result-text
                  (& (store.select! (& dir) (& a.id) (& old) (gen.no-faults)))))
              (if committed?
                "saved"
                "unchanged")
              "restore selection")
            (expect
              (& (listing (& dir)))
              (&
                (sorted
                  (str_cat.str-cat
                    (fs.basename (& (head-file (& dir) (& a))))
                    " "
                    (fs.basename (& (head-file (& dir) (& other))))
                    " generations selected-linux.selection store.lock")))
              "no stages"))))
      (expect
        (& (result-text (& (save (& dir) (& b) (& old) (gen.no-faults)))))
        "saved"
        "reimport")
      (let
        [new (loaded (& dir) (& b))]
        (match (store.load-selected (& dir) (& a.id) (& old))
          [(Loaded stored)
            (expect (& stored.generation) (& old) "pinned generation")]
          [(Stale why)
            (test.assert-true false (str_cat.str-cat "pinned: " why))])
        (expect
          (& (listing (& (store.generations-dir (& dir)))))
          (&
            (sorted
              (str_cat.str-cat
                (string.copy (& old))
                " "
                (string.copy (& new))
                " "
                (string.copy (& go)))))
          "pinned generation kept")
        (expect
          (&
            (result-text
              (& (store.select! (& dir) (& a.id) (& new) (gen.no-faults)))))
          "saved"
          "reselect")
        (expect
          (& (listing (& (store.generations-dir (& dir)))))
          (& (pair (& new) (& go)))
          "old generation released")
        (expect
          (&
            (result-text
              (& (store.clear-selection! (& dir) true (gen.no-faults)))))
          "saved"
          "clear")
        (expect
          (&
            (result-text
              (& (store.clear-selection! (& dir) true (gen.no-faults)))))
          "unchanged"
          "clear again"))
      (remove-tree (& dir)))))

;; Records another program swapped, cut short or wrote in an unknown version
;; are refused, never repaired; recovery removes exactly the stages and
;; orphaned generations and leaves foreign and old v1 names alone.
(test
  toolchain-store-refuses-swapped-partial-and-unknown-records
  (let
    [dir (temp-store)]
    [a (fixture 2 (cfg windows "C:/sdk" "/sdk"))]
    [other (fixture 1 (cfg windows "C:/sdk" "/sdk"))]
    [ga (plant! (& dir) (& a))]
    [go (plant! (& dir) (& other))]
    [path-a (store.generation-dir (& dir) (& ga))]
    [path-o (store.generation-dir (& dir) (& go))]
    (expect (& (loaded (& dir) (& a))) (& ga) "planted generation loads")
    (let
      [bindings-a (read-text (& (fs.path-join (& path-a) "bindings")))]
      [profile-a (read-text (& (fs.path-join (& path-a) "profile")))]
      ;; Swap in the other generation's bindings, then its profile.
      (write-text
        (& (fs.path-join (& path-a) "bindings"))
        (& (read-text (& (fs.path-join (& path-o) "bindings")))))
      (expect
        (& (loaded (& dir) (& a)))
        "stale: bindings belong to another generation"
        "swapped bindings")
      (write-text (& (fs.path-join (& path-a) "bindings")) (& bindings-a))
      (write-text
        (& (fs.path-join (& path-a) "profile"))
        (& (read-text (& (fs.path-join (& path-o) "profile")))))
      (expect
        (& (loaded (& dir) (& a)))
        "stale: profile belongs to another generation"
        "swapped profile")
      ;; A partial generation, then a head naming none.
      (let
        [_ (fs.try-remove-file (& (fs.path-join (& path-a) "profile")))]
        (expect
          (& (loaded (& dir) (& a)))
          "stale: the generation has no profile record"
          "partial generation"))
      (write-text (& (fs.path-join (& path-a) "profile")) (& profile-a))
      (expect (& (loaded (& dir) (& a))) (& ga) "restored generation")
      (write-text
        (& (head-file (& dir) (& a)))
        (&
          (str_cat.str-cat
            (string.copy (& store.head-magic))
            (string.copy (& go))
            "\n")))
      (expect
        (& (loaded (& dir) (& a)))
        "stale: record key differs"
        "head of another entry")
      (write-text
        (& (head-file (& dir) (& a)))
        (&
          (str_cat.str-cat
            (string.copy (& store.head-magic))
            "0000000000000000000000000000000000000000000000000000000000000000"
            "\n")))
      (expect
        (& (loaded (& dir) (& a)))
        (&
          (str_cat.str-cat "stale: " (string.copy (& store.missing-generation))))
        "missing generation")
      ;; Unknown versions.
      (write-text
        (& (head-file (& dir) (& a)))
        (&
          (str_cat.str-cat
            "typelisp toolchain head v3\n"
            (string.copy (& ga))
            "\n")))
      (expect-prefix
        (& (loaded (& dir) (& a)))
        "stale: head version differs"
        "unknown head version")
      (expect (& (observed (& dir) (& a))) "?" "unknown head observed")
      (write-text
        (& (store.selection-path (& dir) true))
        (&
          (str_cat.str-cat
            "typelisp toolchain selection v1\n"
            (string.copy (& a.id))
            "\n"
            (string.copy (& ga))
            "\n")))
      (match (store.read-selection (& dir) true)
        [(SelectionBad why)
          (expect-prefix
            (& why)
            "selection version differs"
            "unknown selection version")]
        [_ (test.assert-true false "an unknown selection version is refused")])
      (let
        [_ (fs.try-remove-file (& (store.selection-path (& dir) true)))]
        unit)
      (let
        [record : byte_buf.ByteBuf
          (store.sealed
            (store.put-u32
              (byte_buf.from-string (string.copy (& store.profile-magic)))
              (cast 3 : u32)))]
        (write-text
          (& (head-file (& dir) (& a)))
          (&
            (str_cat.str-cat
              (string.copy (& store.head-magic))
              (string.copy (& ga))
              "\n")))
        (test.assert-true
          (io.result-unit-ok?
            (io.try-write-file
              (& (fs.path-join (& path-a) "profile"))
              (byte_buf.as-bytes (& record))))
          "write v3 profile")
        (expect
          (& (loaded (& dir) (& a)))
          "stale: profile record version differs; reimport the toolchain"
          "unknown record version"))
      ;; Leftovers of killed writers, an orphaned generation, foreign names.
      (test.assert-true
        (store.ensure-dir
          (& (fs.path-join (& (store.generations-dir (& dir))) ".stage-1-1")))
        "plant stage")
      (write-text
        (&
          (fs.path-join
            (& (fs.path-join (& (store.generations-dir (& dir))) ".stage-1-1"))
            "profile"))
        "partial")
      (write-text
        (& (str_cat.str-cat (head-file (& dir) (& a)) ".stage-9-9"))
        "partial")
      (write-text (& (fs.path-join (& dir) "notes.txt")) "kept")
      (write-text (& (fs.path-join (& dir) "0123.pie.profile")) "old v1 record")
      ;; The writer replaces the damaged entry it commits; the other entry's
      ;; generation stays named, and the damaged generation goes unnamed.
      (test.assert-true
        (store.ensure-dir
          (&
            (store.generation-dir
              (& dir)
              "1111111111111111111111111111111111111111111111111111111111111111")))
        "plant orphan")
      (write-text
        (&
          (fs.path-join
            (&
              (store.generation-dir
                (& dir)
                "1111111111111111111111111111111111111111111111111111111111111111"))
            "bindings"))
        "orphan")
      (expect
        (&
          (result-text
            (&
              (save (& dir) (& a) (& (observed (& dir) (& a))) (gen.no-faults)))))
        "saved"
        "replace damaged entry")
      (let
        [ga2 (loaded (& dir) (& a))]
        (expect (& ga2) (& ga) "the same bytes give the same generation")
        (expect
          (& (listing (& (store.generations-dir (& dir)))))
          (& (pair (& ga) (& go)))
          "no stage or orphan remains")
        (test.assert-true
          (io.file-exists? (fs.path-join (& dir) "notes.txt"))
          "foreign name kept")
        (test.assert-true
          (io.file-exists? (fs.path-join (& dir) "0123.pie.profile"))
          "v1 name kept")
        (test.assert-true
          (not
            (io.file-exists?
              (str_cat.str-cat (head-file (& dir) (& a)) ".stage-9-9")))
          "head stage removed"))
      (remove-tree (& dir)))))

;; Removal takes a generation's bindings before its profile: a reader that
;; read the bindings of a generation removed meanwhile finds both gone and
;; retries from the head, and no removal leaves a profile without bindings
;; as damage would.
(test
  toolchain-store-reader-racing-removal-retries
  (let
    [dir (temp-store)]
    [a (fixture 2 (cfg windows "C:/sdk" "/sdk"))]
    [ga (plant! (& dir) (& a))]
    [path (store.generation-dir (& dir) (& ga))]
    [bindings (fs.path-join (& path) "bindings")]
    [pair (store.read-pair (& dir) (& ga))]
    (test.assert-true (remove-gen! (& dir) (& ga)) "remove generation")
    (match (store.decode-pair pair (& ga) (& a.key))
      [(Loaded stored) (expect (& stored.generation) (& ga) "retained records")]
      [(Stale why) (test.assert-true false why)])
    (match (store.load-generation (& dir) (& ga) (& a.key))
      [(Stale why)
        (expect
          (& why)
          (& store.missing-generation)
          "bindings read, then removed")]
      [(Loaded _) (test.assert-true false "a removed generation loads")])
    ;; Bindings that cannot be removed keep the profile beside them.
    (expect (& (plant! (& dir) (& a))) (& ga) "plant again")
    (let
      [_ (fs.try-remove-file (& bindings))]
      unit)
    (test.assert-true (store.ensure-dir (& bindings)) "bindings directory")
    (write-text (& (fs.path-join (& bindings) "kept")) "kept")
    (test.assert-true
      (not (remove-gen! (& dir) (& ga)))
      "undeletable bindings fail the removal")
    (test.assert-true
      (io.file-exists? (fs.path-join (& path) "profile"))
      "the profile stays while its bindings do")
    (remove-tree (& dir))))

(test
  toolchain-store-retries-disappearance-only
  (let
    [dir (temp-store)]
    [a (fixture 2 (cfg windows "C:/sdk" "/sdk"))]
    [id (plant! (& dir) (& a))]
    [parent (store.generations-dir (& dir))]
    [path (store.generation-dir (& dir) (& id))]
    [names : (Array String 2) (array "bindings" "profile")]
    (with
      ([root (rooted.inspect-root (& parent)) rooted.drop-directory]
        [held
          (rooted.reopen-directory (& root) (& id) rooted.never-cancelled)
          rooted.drop-directory])
      (pgt.move! (& path) (& (fs.path-join (& parent) "removed")))
      (match (gen.read-members
        (& root)
        (& id)
        (& held)
        (gen.Records (& names) store.max-record-bytes))
        [(NoGeneration) unit]
        [_ (test.assert-true false "generation disappeared after opening")]))
    (let
      [statuses
        (array
          (rooted.Status rooted.NotFound rooted.Closed)
          (rooted.Status rooted.NotFound rooted.Ok)
          (rooted.Status rooted.NotFound rooted.CloseFailure)
          (rooted.Status rooted.IoFailure rooted.Closed)
          (rooted.Status rooted.Ok rooted.CloseFailure))]
      (for [i (iterator.range 0 (array-length statuses))]
        (let
          [failure
            (gen.read-failure
              (gen.checked-outcome (array-ref statuses i))
              "cannot list")]
          (match (store.decode-pair failure (& id) (& a.key))
            [(Stale why)
              (cond
                [(< i 2)
                  (expect
                    (& why)
                    (& store.missing-generation)
                    "missing listing")]
                [(= i 3) (expect (& why) "cannot list" "listing refused")]
                [else
                  (expect (& why) "cannot close generation" "close failure")])]
            [_ (test.assert-true false "bad listing accepted")]))))
    (remove-tree (& dir))))

(define (chmod! [mode : (& str)] [path : (& str)]) : unit
  (match (process.output
    (process.command
      "/bin/chmod"
      (process.args-cons
        (string.copy mode)
        (process.args-cons (string.copy path) (process.args-empty)))))
    [(OkProcessOutput _) unit]
    [(ErrProcessOutput _) (io.panic "chmod failed")]))

;; Only an invalid head or selection names no generation. One that cannot
;; be read may name a live one, so that collection pass removes nothing;
;; the next one, with the head readable again, removes the orphans.
(test
  toolchain-store-unreadable-head-skips-collection
  (cfg
    windows
    unit
    (let
      [dir (temp-store)]
      [a (fixture 2 "/sdk")]
      [b (fixture 2 "/moved")]
      [other (fixture 1 "/sdk")]
      (expect
        (& (result-text (& (save (& dir) (& a) "" (gen.no-faults)))))
        "saved"
        "save")
      (expect
        (& (result-text (& (save (& dir) (& other) "" (gen.no-faults)))))
        "saved"
        "save other")
      (let
        [ga (loaded (& dir) (& a))]
        [go (loaded (& dir) (& other))]
        [head-o (head-file (& dir) (& other))]
        (chmod! "000" (& head-o))
        ;; A privileged test run reads the head anyway: nothing to check.
        (match (io.try-read-file (& head-o))
          [(OkIoBytes _) unit]
          [(ErrIoBytes _)
            (expect
              (& (result-text (& (save (& dir) (& b) (& ga) (gen.no-faults)))))
              "saved"
              "reimport")
            (let
              [gb (loaded (& dir) (& b))]
              (expect
                (& (listing (& (store.generations-dir (& dir)))))
                (&
                  (sorted
                    (str_cat.str-cat
                      (string.copy (& ga))
                      " "
                      (string.copy (& gb))
                      " "
                      (string.copy (& go)))))
                "an unreadable head keeps every generation")
              (chmod! "600" (& head-o))
              (expect
                (&
                  (result-text (& (save (& dir) (& a) (& gb) (gen.no-faults)))))
                "saved"
                "restore")
              (expect
                (& (listing (& (store.generations-dir (& dir)))))
                (& (pair (& ga) (& go)))
                "a readable head lets the orphan go"))])
        (chmod! "600" (& head-o))
        (remove-tree (& dir))))))

;; Clearing a selection recovers like every writer: a killed writer's stages
;; go before it commits.
(test
  toolchain-store-clear-selection-removes-stages
  (let
    [dir (temp-store)]
    [a (fixture 2 (cfg windows "C:/sdk" "/sdk"))]
    (expect
      (& (result-text (& (save (& dir) (& a) "" (gen.no-faults)))))
      "saved"
      "save")
    (let
      [ga (loaded (& dir) (& a))]
      [stage (fs.path-join (& (store.generations-dir (& dir))) ".stage-1-1")]
      (expect
        (&
          (result-text
            (& (store.select! (& dir) (& a.id) (& ga) (gen.no-faults)))))
        "saved"
        "select")
      (test.assert-true (store.ensure-dir (& stage)) "plant stage")
      (write-text (& (fs.path-join (& stage) "profile")) "partial")
      (write-text
        (& (str_cat.str-cat (head-file (& dir) (& a)) ".stage-9-9"))
        "partial")
      (expect
        (&
          (result-text
            (& (store.clear-selection! (& dir) true (gen.no-faults)))))
        "saved"
        "clear")
      (expect (& (listing (& dir))) (& (listing-of (& dir) (& a))) "no stages")
      (expect
        (& (listing (& (store.generations-dir (& dir)))))
        (& ga)
        "no generation stage"))
    (remove-tree (& dir))))

;; A link planted under a generation's name is unlinked itself, never
;; followed to the profile and bindings beside its target.
(test
  toolchain-store-removal-never-follows-a-link
  (let
    [dir (temp-store)]
    [outside : String (fs.path-join (& dir) "outside")]
    [link-id : String (gen.bytes-digest (byte_buf.str-as-bytes "planted"))]
    [link : String (store.generation-dir (& dir) (& link-id))]
    (test.assert-true (store.ensure-dir (& outside)) "outside")
    (test.assert-true
      (store.ensure-dir (& (store.generations-dir (& dir))))
      "generations")
    (write-text (& (fs.path-join (& outside) "bindings")) "kept")
    (write-text (& (fs.path-join (& outside) "profile")) "kept")
    (pgt.make-dir-link! (& link) (& outside))
    (test.assert-true (remove-gen! (& dir) (& link-id)) "remove the link")
    (test.assert-true (gen.absent? (& link)) "link removed")
    (expect
      (& (read-text (& (fs.path-join (& outside) "bindings"))))
      "kept"
      "bindings beside the link target")
    (expect
      (& (read-text (& (fs.path-join (& outside) "profile"))))
      "kept"
      "profile beside the link target")
    (remove-tree (& dir))))

(define (refused [dir : (& str)] [f : (& Fixture)] [id : (& str)]) : unit
  (expect-prefix (& (loaded dir f)) "stale: " "load")
  (match (store.load-selected dir (& f.id) id)
    [(Stale _) unit]
    [_ (test.assert-true false "pinned load")])
  (expect-prefix
    (& (result-text (& (save dir f id (gen.no-faults)))))
    "failed: "
    "identical save")
  (expect (& (observed dir f)) id "unchanged head"))

(test
  toolchain-store-refuses-malformed-membership-without-damaging-the-pair
  (let
    [dir (temp-store)]
    [a (fixture 2 (cfg windows "C:/sdk" "/sdk"))]
    [id (plant! (& dir) (& a))]
    [path (store.generation-dir (& dir) (& id))]
    [profile (fs.path-join (& path) "profile")]
    [bindings (fs.path-join (& path) "bindings")]
    [extra (fs.path-join (& path) "extra")]
    [head (head-file (& dir) (& a))]
    [before (read-text (& head))]
    [frame (read-text (& profile))]
    [roots (read-text (& bindings))]
    (let
      [names : (Array String 2) (array "bindings" "profile")]
      [limit (string.string-length (& frame))]
      (match (gen.read-generation
        (& dir)
        (& store.generations-child)
        (& id)
        (gen.Records (& names) limit))
        [(Verified files)
          (test.assert-i64-eq
            (array-length (array-ref files 1))
            limit
            "record at byte limit")]
        [_ (test.assert-true false "record at byte limit")])
      (match (gen.read-generation
        (& dir)
        (& store.generations-child)
        (& id)
        (gen.Records (& names) (- limit 1)))
        [(Refused _) unit]
        [_ (test.assert-true false "record over byte limit")]))
    (write-text (& extra) "keep")
    (refused (& dir) (& a) (& id))
    (expect (& (read-text (& profile))) (& frame) "profile preserved")
    (expect (& (read-text (& bindings))) (& roots) "bindings preserved")
    (expect (& (read-text (& head))) (& before) "head preserved")
    (expect (& (read-text (& extra))) "keep" "foreign file preserved")
    (test.assert-true (gen.remove-file-at! (& path) "extra") "remove extra")
    (pgt.move! (& profile) (& extra))
    (refused (& dir) (& a) (& id))
    (pgt.move! (& extra) (& profile))
    (expect (& (loaded (& dir) (& a))) (& id) "restored names")
    (expect
      (& (result-text (& (save (& dir) (& a) (& id) (gen.no-faults)))))
      "unchanged"
      "valid reuse")
    (remove-tree (& dir))))

(test
  toolchain-store-refuses-a-linked-store-root
  (let
    [dir (temp-store)]
    [outside (temp-store)]
    [held (fs.path-join (& outside) "held")]
    [a (fixture 2 (cfg windows "C:/sdk" "/sdk"))]
    [id (plant! (& dir) (& a))]
    [stage (fs.path-join (& (store.generations-dir (& dir))) ".stage-1-2")]
    [sentinel (fs.path-join (& stage) "profile")]
    (test.assert-true (store.ensure-dir (& stage)) "plant stage")
    (write-text (& sentinel) "keep")
    (pgt.move! (& dir) (& held))
    (pgt.make-dir-link! (& dir) (& held))
    (store.remove-stages! (& dir))
    (expect (& (read-text (& sentinel))) "keep" "outside stage")
    (match (store.load-selected (& dir) (& a.id) (& id))
      [(Stale _) unit]
      [_ (test.assert-true false "pinned load through linked store")])
    (expect-prefix
      (& (result-text (& (save (& dir) (& a) (& id) (gen.no-faults)))))
      "failed: "
      "linked store")
    (test.assert-false (remove-gen! (& dir) (& id)) "linked store removal")
    (pgt.restore-link! (& dir) (& held))
    (test.assert-true
      (gen.absent? (& (gen.join-child (& dir) (& store.lock-name))))
      "no outside lock")
    (expect (& (loaded (& dir) (& a))) (& id) "restored store")
    (expect
      (& (result-text (& (save (& dir) (& a) (& id) (gen.no-faults)))))
      "unchanged"
      "valid reuse")
    (test.assert-true (gen.absent? (& stage)) "recovered stage")
    (remove-tree (& dir))
    (remove-tree (& outside))))

(test
  toolchain-store-rejects-links-without-touching-their-targets
  (let
    [dir (temp-store)]
    [outside (temp-store)]
    [held (fs.path-join (& outside) "held")]
    [a (fixture 2 (cfg windows "C:/sdk" "/sdk"))]
    [id (plant! (& dir) (& a))]
    [parent (store.generations-dir (& dir))]
    [path (store.generation-dir (& dir) (& id))]
    [profile (fs.path-join (& path) "profile")]
    [stage (fs.path-join (& parent) ".stage-3-1")]
    [sentinel (fs.path-join (& stage) "profile")]
    (test.assert-true (store.ensure-dir (& stage)) "plant stage")
    (write-text (& sentinel) "keep")
    (pgt.move! (& parent) (& held))
    (pgt.make-dir-link! (& parent) (& held))
    (refused (& dir) (& a) (& id))
    (store.collect! (& dir) "")
    (test.assert-false (remove-gen! (& dir) (& id)) "refuse linked parent")
    (pgt.restore-link! (& parent) (& held))
    (expect (& (read-text (& sentinel))) "keep" "outside stage")
    (expect (& (loaded (& dir) (& a))) (& id) "restored parent")
    (pgt.move! (& path) (& held))
    (pgt.make-dir-link! (& path) (& held))
    (refused (& dir) (& a) (& id))
    (pgt.restore-link! (& path) (& held))
    (expect (& (loaded (& dir) (& a))) (& id) "restored generation")
    (pgt.move! (& profile) (& held))
    (pgt.make-dir-link! (& profile) (cfg windows (& outside) (& held)))
    (refused (& dir) (& a) (& id))
    (pgt.restore-link! (& profile) (& held))
    (expect (& (loaded (& dir) (& a))) (& id) "restored profile")
    (remove-tree (& dir))
    (remove-tree (& outside))))

(test
  toolchain-store-failed-repair-preserves-selected-generation
  (let
    [dir (temp-store)]
    [a (fixture 2 (cfg windows "C:/sdk" "/sdk"))]
    [b (fixture 2 (cfg windows "C:/other" "/other"))]
    [id (plant! (& dir) (& a))]
    [path (store.generation-dir (& dir) (& id))]
    [profile (fs.path-join (& path) "profile")]
    [bindings (fs.path-join (& path) "bindings")]
    [roots (read-text (& bindings))]
    (expect
      (&
        (result-text
          (& (store.select! (& dir) (& a.id) (& id) (gen.no-faults)))))
      "saved"
      "pin")
    (write-text (& profile) "damaged")
    (for [step (iterator.range 0 12)]
      (expect-prefix
        (&
          (result-text (& (save (& dir) (& a) (& id) (gen.Faults step false)))))
        "failed: injected failure"
        "stage fault")
      (expect (& (read-text (& profile))) "damaged" "profile stays")
      (expect (& (read-text (& bindings))) (& roots) "bindings stay")
      (expect (& (observed (& dir) (& a))) (& id) "head stays"))
    (expect
      (& (result-text (& (save (& dir) (& b) (& id) (gen.no-faults)))))
      "saved"
      "move head")
    (let
      [new (loaded (& dir) (& b))]
      [orphan
        (store.generation-dir
          (& dir)
          (& (gen.bytes-digest (byte_buf.str-as-bytes "unrelated"))))]
      (test.assert-true (store.ensure-dir (& orphan)) "plant orphan")
      (expect-prefix
        (& (result-text (& (save (& dir) (& a) (& new) (gen.Faults 12 false)))))
        "failed: injected failure at stage create"
        "head fault")
      (test.assert-false
        (gen.absent? (& orphan))
        "failed save only cleans its own files")
      (expect (& (loaded (& dir) (& b))) (& new) "current generation")
      (match (store.load-selected (& dir) (& a.id) (& id))
        [(Loaded stored) (expect (& stored.generation) (& id) "pinned repair")]
        [(Stale why) (test.assert-true false why)]))
    (remove-tree (& dir))))

(cfg
  (not windows)
  (test
    toolchain-store-preserves-backslash-entries-and-handles-backslash-root
    (let
      [base (temp-store)]
      [outside (temp-store)]
      [dir (gen.join-child (& base) "store\\root")]
      [parent (store.generations-dir (& dir))]
      [a (fixture 2 "/sdk")]
      (test.assert-true (store.ensure-dir (& dir)) "mkdir backslash store")
      (let
        [id (plant! (& dir) (& a))]
        [dead-id (gen.bytes-digest (byte_buf.str-as-bytes "dead-profile-gen"))]
        [dead-dir (gen.join-child (& parent) (& dead-id))]
        [bs-head-stage (gen.join-child (& dir) "foo\\bar.head.stage-1-1")]
        [ok-head-stage (gen.join-child (& dir) "dead.head.stage-1-1")]
        [bs-head (gen.join-child (& dir) "foo\\bar.head")]
        [foo-dir (gen.join-child (& dir) "foo")]
        [foo-head (gen.join-child (& foo-dir) "bar.head")]
        [bs-stage (gen.join-child (& parent) ".stage-1\\victim")]
        [real-stage (gen.join-child (& parent) ".stage-1")]
        [real-victim (gen.join-child (& real-stage) "victim")]
        [real-sub (gen.join-child (& real-stage) "sub")]
        [real-sub-keep (gen.join-child (& real-sub) "keep")]
        [bs-symlink (gen.join-child (& parent) ".stage-1\\sub")]
        [out-bindings (gen.join-child (& outside) "bindings")]
        [out-profile (gen.join-child (& outside) "profile")]
        [dirty-stage (gen.join-child (& parent) ".stage-2-1")]
        [dirty-keep (gen.join-child (& dirty-stage) "keep\\file")]
        [valid-stage (gen.join-child (& parent) ".stage-3-1")]
        (expect
          (&
            (result-text
              (& (store.select! (& dir) (& a.id) (& id) (gen.no-faults)))))
          "saved"
          "select in backslash root")
        (write-text (& bs-head-stage) "keep-bs-head-stage")
        (write-text (& ok-head-stage) "remove-head-stage")
        (write-text (& bs-head) "keep-bs-head")
        (test.assert-true (store.ensure-dir (& foo-dir)) "mkdir foo")
        (write-text (& foo-head) "split-head-sentinel")
        (write-text (& bs-stage) "keep-bs-stage")
        (test.assert-true (store.ensure-dir (& real-sub)) "mkdir .stage-1/sub")
        (write-text (& real-victim) "keep-real-victim")
        (write-text (& real-sub-keep) "keep-real-sub")
        (write-text (& out-bindings) "keep-out-bindings")
        (write-text (& out-profile) "keep-out-profile")
        (pgt.make-dir-link! (& bs-symlink) (& outside))
        (test.assert-true
          (store.ensure-dir (& dirty-stage))
          "mkdir dirty stage")
        (write-text (& (gen.join-child (& dirty-stage) "bindings")) "b")
        (write-text (& (gen.join-child (& dirty-stage) "profile")) "p")
        (write-text (& dirty-keep) "keep-inner-bs")
        (test.assert-true
          (store.ensure-dir (& valid-stage))
          "mkdir valid stage")
        (write-text (& (gen.join-child (& valid-stage) "bindings")) "b")
        (write-text (& (gen.join-child (& valid-stage) "profile")) "p")
        (test.assert-true (store.ensure-dir (& dead-dir)) "mkdir dead gen")
        (write-text (& (gen.join-child (& dead-dir) "bindings")) "b")
        (write-text (& (gen.join-child (& dead-dir) "profile")) "p")
        ;; Observe ignores backslash-named head while observing valid head.
        (let
          [obs (store.observe (& dir))]
          (expect
            (& (store.observed-head (& obs) (& dir) (& a.id) (& a.mode)))
            (& id)
            "observed valid head"))
        ;; Cleanup removes valid dead stages and dead generation, preserving all else.
        (store.remove-stages! (& dir))
        (store.collect! (& dir) "")
        (test.assert-true
          (gen.absent? (& ok-head-stage))
          "valid head stage removed")
        (test.assert-true (gen.absent? (& valid-stage)) "valid stage removed")
        (test.assert-true
          (gen.absent? (& dead-dir))
          "dead generation collected")
        (expect
          (& (read-text (& bs-head-stage)))
          "keep-bs-head-stage"
          "bs head stage")
        (expect (& (read-text (& bs-head))) "keep-bs-head" "bs head")
        (expect
          (& (read-text (& foo-head)))
          "split-head-sentinel"
          "foo/bar.head untouched")
        (expect (& (read-text (& bs-stage))) "keep-bs-stage" "bs stage file")
        (expect
          (& (read-text (& real-victim)))
          "keep-real-victim"
          ".stage-1/victim")
        (expect
          (& (read-text (& real-sub-keep)))
          "keep-real-sub"
          ".stage-1/sub/keep")
        (test.assert-false (gen.absent? (& bs-symlink)) "bs symlink preserved")
        (expect
          (& (read-text (& out-bindings)))
          "keep-out-bindings"
          "target bindings")
        (expect
          (& (read-text (& out-profile)))
          "keep-out-profile"
          "target profile")
        (expect
          (& (read-text (& dirty-keep)))
          "keep-inner-bs"
          "inner keep\\file preserved")
        (expect (& (loaded (& dir) (& a))) (& id) "live profile intact")
        (expect
          (&
            (result-text
              (& (store.clear-selection! (& dir) true (gen.no-faults)))))
          "saved"
          "clear selection in backslash root"))
      (remove-tree (& outside))
      (remove-tree (& base)))))

(test
  toolchain-store-handles-empty-and-trailing-slash-dirs
  (let
    [dir (temp-store)]
    [slash-dir (str_cat.str-cat (string.copy (& dir)) "/")]
    [a (fixture 2 (cfg windows "C:/sdk" "/sdk"))]
    ;; Empty dir must never escape to `/` or CWD.
    (test.assert-true
      (match (store.read-selection "" true)
        [(SelectionBad _) true]
        [_ false])
      "read-selection rejects empty dir")
    (expect
      (& (store.observe-head "" (& a.id) (& a.mode)))
      "?"
      "observe-head empty dir")
    (test.assert-true
      (match (store.load "" (& a.id) (& a.mode) "")
        [(Stale _) true]
        [_ false])
      "load rejects empty dir")
    (expect-prefix
      (& (result-text (& (store.clear-selection! "" true (gen.no-faults)))))
      "failed: "
      "clear-selection rejects empty dir")
    ;; Trailing-slash dir works end to end without failing inspect-root or leaking stages.
    (expect
      (& (result-text (& (save (& slash-dir) (& a) "" (gen.no-faults)))))
      "saved"
      "save trailing slash")
    (let
      [id (loaded (& slash-dir) (& a))]
      [obs (store.observe (& slash-dir))]
      (expect
        (& (store.observed-head (& obs) (& slash-dir) (& a.id) (& a.mode)))
        (& id)
        "observe trailing slash")
      (expect
        (& (store.observe-head (& slash-dir) (& a.id) (& a.mode)))
        (& id)
        "observe-head trailing slash")
      (expect
        (&
          (result-text
            (& (store.select! (& slash-dir) (& a.id) (& id) (gen.no-faults)))))
        "saved"
        "select trailing slash")
      (test.assert-true
        (match (store.read-selection (& slash-dir) true)
          [(Selected sid sgen)
            (and (string.eq (& sid) (& a.id)) (string.eq (& sgen) (& id)))]
          [_ false])
        "read-selection trailing slash")
      (expect
        (&
          (result-text
            (& (store.select! (& slash-dir) (& a.id) (& id) (gen.no-faults)))))
        "unchanged"
        "select unchanged trailing slash")
      (expect
        (&
          (result-text
            (& (store.clear-selection! (& slash-dir) true (gen.no-faults)))))
        "saved"
        "clear-selection trailing slash")
      (store.collect! (& slash-dir) "")
      (expect (& (loaded (& dir) (& a))) (& id) "live after collect"))
    (let
      [root-entries (pgt.names-in (& dir))]
      [gen-entries (pgt.names-in (& (store.generations-dir (& dir))))]
      (for [name (& root-entries)]
        (test.assert-false
          (string.contains name ".stage-")
          "no leaked root stage"))
      (for [name (& gen-entries)]
        (test.assert-false
          (string.contains name ".stage-")
          "no leaked gen stage")))
    (remove-tree (& dir))))