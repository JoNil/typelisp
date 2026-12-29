;; package_cache_smoke.tl - Runnable package cache helper smoke.
(import package_cache_core as cache)
(import package_cache_transaction as tx)
(import stdlib.fs_rooted as rooted)
(cfg
  (all linux fs-rooted-linux-test-hooks)
  (import stdlib.fs_rooted_linux as native))
(import package_cache_inventory as proof)
(import git_checkout_materialize_core as writer)
(import git_checkout_plan_core as plan)
(import git_object_core as git)
(import git_pack_core as pack)
(import stdlib.byte_buf_core as buffer)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.fs)
(import stdlib.byte_buf)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)

(define (package-cache-then-mkdir [result : io.ResultIoUnit] [path : String])
  (:cold) : io.ResultIoUnit
  (let
    [_ (try result)]
    (fs.try-mkdir-if-missing (& path))))

(define (package-cache-prepare-entry-parents [root : (& str)])
  (:cold) : io.ResultIoUnit
  (package-cache-then-mkdir
    (fs.try-mkdir-if-missing root)
    (cache.package-cache-git-dir root)))

(define (main) : i64
  (package-cache-self-test))

(define (package-cache-parse-pin-kind [value : String]) : cache.ResultPackageCachePinKind
  (cond
    [(string.eq value "rev") (Ok (Rev))]
    [(string.eq value "tag") (Ok (Tag))]
    [(string.eq value "branch") (Ok (Branch))]
    [else
      (Err
        (str_cat.str-cat
          "package-cache: unsupported remote pin kind '"
          value
          "'"))]))

(define (package-cache-find-code-from
  [text : (& text str)]
  [needle : i64]
  [start : i64]) : i64
  (let
    [n : i64 (string.string-length text)]
    [i : i64 start]
    [found : i64 -1]
    (while (and (= found -1) (< i n))
      (if (= (cast (string.string-ref text i) : i64) needle)
        (set! found i)
        (+= i 1)))
    found))

(define (package-cache-parse-normalized-remote [dep : (& dep str)]) : cache.ResultPackageCacheRemoteSpec
  (let
    [n : i64 (string.string-length dep)]
    [hash : i64 (package-cache-find-code-from dep 35 0)]
    (if (or (<= hash 0) (>= hash (- n 1)))
      (Err "package-cache: remote dependency must be URL#rev|tag|branch=value")
      (let
        [url : String (string.substring dep 0 hash)]
        [fragment : String (string.substring dep (+ hash 1) (- n (+ hash 1)))]
        [eq : i64 (package-cache-find-code-from fragment 61 0)]
        [fragment-len : i64 (string.string-length fragment)]
        (if (or (<= eq 0) (>= eq (- fragment-len 1)))
          (Err
            "package-cache: remote dependency pin must be rev|tag|branch=value")
          (let
            [kind-text : String (string.substring fragment 0 eq)]
            [pin-value : String
              (string.substring fragment (+ eq 1) (- fragment-len (+ eq 1)))]
            (if (= (string.string-length pin-value) 0)
              (Err "package-cache: remote dependency pin must not be empty")
              (let
                [kind (try (package-cache-parse-pin-kind kind-text))]
                (Ok (cache.PackageCacheRemoteSpec url kind pin-value))))))))))

(define (package-cache-key-from-spec [spec : cache.PackageCacheRemoteSpec]) : cache.ResultPackageCacheKey
  (let
    [kind : cache.PackageCachePinKind spec.pin-kind]
    (match kind
      [(Rev)
        (let
          [commit : String spec.pin-value]
          (if (= (string.string-length commit) 0)
            (Err "package-cache: exact commit must not be empty")
            (Ok (cache.PackageCacheKey spec.url commit))))]
      [_
        (Err
          (str_cat.str-cat
            "package-cache: cache key requires exact rev pin, got "
            (cache.package-cache-pin-kind-name kind)
            ""))])))

(define (package-cache-key-from-normalized-remote [dep : String]) : cache.ResultPackageCacheKey
  (let
    [spec (try (package-cache-parse-normalized-remote dep))]
    (package-cache-key-from-spec spec)))

(define (package-cache-entry-reusable? [state : cache.PackageCacheEntryState]) : bool
  (match state
    [(CompleteHit _) true]
    [_ false]))

(define (package-cache-prepare-entry-dir
  [root : (& root str)]
  [key : (& key cache.PackageCacheKey)]) : io.ResultIoUnit
  (let
    [entry : String (cache.package-cache-entry-path root key)]
    (package-cache-then-mkdir (package-cache-prepare-entry-parents root) entry)))

(define (package-cache-parse-ok?
  [dep : String]
  [expected-url : String]
  [expected-kind : cache.PackageCachePinKind]
  [expected-pin : String]) : bool
  (match (package-cache-parse-normalized-remote dep)
    [(Err _) false]
    [(Ok spec)
      (and
        (string.eq spec.url expected-url)
        (cache.package-cache-pin-kind-eq? spec.pin-kind expected-kind)
        (string.eq spec.pin-value expected-pin))]))

(define (package-cache-parse-rejects? [dep : String]) : bool
  (match (package-cache-parse-normalized-remote dep)
    [(Err _) true]
    [(Ok _) false]))

(define (package-cache-key-ok? [dep : String] [expected-commit : String]) : bool
  (match (package-cache-key-from-normalized-remote dep)
    [(Err _) false]
    [(Ok key) (string.eq key.commit expected-commit)]))

(define (package-cache-key-rejects? [dep : String]) : bool
  (match (package-cache-key-from-normalized-remote dep)
    [(Err _) true]
    [(Ok _) false]))

(define (package-cache-state-complete? [state : cache.PackageCacheEntryState]) : bool
  (match state
    [(CompleteHit _) true]
    [_ false]))

(define (package-cache-state-miss? [state : cache.PackageCacheEntryState]) : bool
  (match state
    [(Miss _) true]
    [_ false]))

(define (package-cache-state-partial? [state : cache.PackageCacheEntryState]) : bool
  (match state
    [(PartialOrCorrupt _ _) true]
    [_ false]))

(define (package-cache-expect-key [dep : String]) : cache.PackageCacheKey
  (match (package-cache-key-from-normalized-remote dep)
    [(Ok key) key]
    [(Err message) (io.panic message)]))

(define (package-cache-expect-ok [result : io.ResultIoUnit] [message : String]) : unit
  (match result
    [(OkIoUnit) unit]
    [(ErrIoUnit error)
      (io.panic (str_cat.str-cat message (io.error-message error)))]))

(define (package-cache-expect-temp [result : io.ResultIoString]) : String
  (match result
    [(OkIoString value) value]
    [(ErrIoString error)
      (io.panic
        (str_cat.str-cat
          "package-cache: temp dir failed: "
          (io.error-message error)))]))

(define (package-cache-pure-self-test-ok?) : bool
  (let
    [dep-a : String "https://github.com/owner/repo.git#rev=abc123"]
    [dep-b : String "https://github.com/owner/repo.git#rev=def456"]
    [dep-c : String "https://github.com/owner/other.git#rev=abc123"]
    [key-a : cache.PackageCacheKey
      (package-cache-expect-key (string.copy (& dep-a)))]
    [key-b : cache.PackageCacheKey (package-cache-expect-key dep-b)]
    [key-c : cache.PackageCacheKey (package-cache-expect-key dep-c)]
    [dot-key : cache.PackageCacheKey
      (package-cache-expect-key "https://github.com/owner/repo.git#rev=..")]
    [root : String "root"]
    [path-a : String (cache.package-cache-entry-path root (& key-a))]
    [path-a-again : String (cache.package-cache-entry-path root (& key-a))]
    [path-b : String (cache.package-cache-entry-path root (& key-b))]
    [path-c : String (cache.package-cache-entry-path root (& key-c))]
    [path-dot : String (cache.package-cache-entry-path root (& dot-key))]
    [parent-segment : String ".."]
    [stage-root : String (cache.package-cache-staging-root (& root))]
    (and
      (package-cache-parse-ok?
        (string.copy (& dep-a))
        "https://github.com/owner/repo.git"
        (Rev)
        "abc123")
      (package-cache-parse-ok?
        "https://github.com/owner/repo.git#tag=v1.0.0"
        "https://github.com/owner/repo.git"
        (Tag)
        "v1.0.0")
      (package-cache-parse-ok?
        "https://github.com/owner/repo.git#branch=main"
        "https://github.com/owner/repo.git"
        (Branch)
        "main")
      (package-cache-parse-rejects? "https://github.com/owner/repo.git")
      (package-cache-parse-rejects?
        "https://github.com/owner/repo.git#sha=abc123")
      (package-cache-key-ok? dep-a "abc123")
      (package-cache-key-rejects?
        "https://github.com/owner/repo.git#tag=v1.0.0")
      (string.eq path-a path-a-again)
      (not (string.eq path-a path-b))
      (not (string.eq path-a path-c))
      (not (string.contains (& path-dot) (& parent-segment)))
      (not
        (string.eq stage-root (cache.package-cache-entry-path root (& key-a)))))))

;; The writer calls the lookup in a scratch arena. Decode the fixed SHA-1
;; fixture into local storage, without importing the materializer test suite.
(define (fixture-bytes [hex : (& str)]) : String
  (let
    [size (/ (string.string-length hex) 2)]
    [data (byte_buf.from-array (__tl_make-array u8 size))]
    (for [i (iterator.range 0 size)]
      (let
        [high (git.git-object-hex-digit (git.git-object-byte hex (* i 2)))]
        [low (git.git-object-hex-digit (git.git-object-byte hex (+ (* i 2) 1)))]
        (byte_buf.bytes-set!
          (byte_buf.as-mut-bytes (&mut data))
          i
          (cast (+ (* high 16) low) : u8))))
    (byte_buf.bytes-to-string (byte_buf.as-bytes (& data)))))

(define (fixture-object
  [hex : String]
  [ceiling : i64]
  [kind : git.GitObjectKind]
  [body : (& str)]) : plan.SourceResult
  (let
    [size (/ (string.string-length body) 2)]
    (if (> size ceiling)
      (OverLimit)
      (Object
        (git.GitObjectRecord
          (git.GitObjectId (Sha1) (fixture-bytes (& hex)) hex)
          kind
          (fixture-bytes body))
        size))))

;; The transaction must receive creation evidence from the real writer,
;; including for the peer used by the relocation and winner tests.
(define (package-object [hex : String] [ceiling : i64]) : plan.SourceResult
  (cond
    [(string.eq (& hex) "b6fc4c620b67d95f953a5c1c1230aaab5db5a1b0")
      (fixture-object hex ceiling (Blob) "68656c6c6f")]
    [(string.eq (& hex) "c21b2b64943bc265f7466fdf531d105376150bd2")
      (fixture-object
        hex
        ceiling
        (Tree)
        "313030363434206c65616600b6fc4c620b67d95f953a5c1c1230aaab5db5a1b0")]
    [(string.eq (& hex) "dc7768497192bea319b0e79bc584e02eb6841f2d")
      (fixture-object
        hex
        ceiling
        (Blob)
        "287061636b61676520286e616d652022696e76656e746f72795f666978747572652229202876657273696f6e202231222920286b696e64207374617469636c696229290a")]
    [(string.eq (& hex) "1588cb5c17f5a41f720bc67daa296d638ec51ac6")
      (fixture-object
        hex
        ceiling
        (Tree)
        "34303030302073726300c21b2b64943bc265f7466fdf531d105376150bd231303036343420747970656c6973702e706b6700dc7768497192bea319b0e79bc584e02eb6841f2d")]
    [(string.eq (& hex) "b921d026e0289e054b417ce7dcbab47c4985a484")
      (fixture-object
        hex
        ceiling
        (Commit)
        "7472656520313538386362356331376635613431663732306263363764616132393664363338656335316163360a617574686f722046697874757265203c66697874757265406578616d706c652e696e76616c69643e20313030202b303030300a636f6d6d69747465722046697874757265203c66697874757265406578616d706c652e696e76616c69643e20313030202b303030300a0a666978747572650a")]
    [else (Missing)]))

(define (package-cache-write-fixture
  [stage : (&mut tx.Stage)]
  [key : (& cache.PackageCacheKey)]) : io.ResultIoUnit
  (let
    [digest (writer.native-digest (Sha1))]
    [refs : (__tl_dyn-array git.GitAdvertisedRef)
      (__tl_make-array git.GitAdvertisedRef 1)]
    [_
      (set!
        (array-ref refs 0)
        (match (git.git-object-advertised-ref
          (Sha1)
          "HEAD"
          (& key.commit)
          ""
          "")
          [(Ok ref) ref]
          [(Err message) (io.panic message)]))]
    [commit
      (match (git.git-object-resolve-verified-commit
        (Sha1)
        (git.ExactId (string.copy (& key.commit)))
        (& refs)
        (& (git.GitObjectLimits 4096 10 0 0 1 0 1))
        (lambda ([hex : String]) : git.ResultGitObjectRecord
          (match (package-object hex 4096)
            [(Object record _) (Ok record)]
            [_ (Missing)]))
        digest)
        [(Ok verified) verified]
        [_ (io.panic "fixture commit")])]
    [raw
      (match (package-object (string.copy (& key.commit)) 4096)
        [(Object record _) record.content]
        [_ (io.panic "missing commit")])]
    [checked
      (match (plan.build-plan (& commit) (plan.v1-limits) package-object digest)
        [(Ok verified) verified]
        [_ (io.panic "fixture plan")])]
    [encoded
      (match (writer.materialize-into
        (& checked)
        (tx.stage-directory (& stage))
        package-object
        writer.never-cancelled
        (writer.Options false))
        [(Ok inventory) inventory]
        [_ (io.panic "fixture checkout")])]
    [error (tx.write-proofs! stage key (& raw) encoded tx.never-cancelled)]
    (unless (string.eq (& error) "") (io.panic (& error)))
    (OkIoUnit)))

(define (transaction-admit
  [candidate : (& str)]
  [key : (& cache.PackageCacheKey)]
  [checkout : (proof.Checkout dir)]) : tx.Admission
  (match (cache.package-cache-verify-checkout candidate key checkout)
    [(Ok proof) (Admitted proof)]
    [(Err failure)
      (let
        [message (proof.verification-message (& failure) (& failure.path))]
        (if failure.unavailable
          (Unavailable message)
          (Invalid message)))]))

(define (transaction-winner-unavailable
  [candidate : (& str)]
  [key : (& cache.PackageCacheKey)]
  [checkout : (proof.Checkout dir)]) : tx.Admission
  (let
    [name : String (fs.basename candidate)]
    (if (string.eq (& name) "slot")
      (Unavailable "fixture read failure")
      (transaction-admit candidate key checkout))))

(cfg
  (all linux fs-rooted-linux-test-hooks)
  (define (transaction-busy-reader
    [candidate : (& str)]
    [key : (& cache.PackageCacheKey)]
    [checkout : (proof.Checkout dir)]) : tx.Admission
    (when
      (string.eq (& (fs.basename candidate)) "busy")
      (let
        [kind native.fs-linux-rooted-syscall-kind-reopen]
        (native.linux-rooted-test-fail-on!
          kind
          (+ (native.linux-rooted-test-call-count kind) 1)
          11)))
    (transaction-admit candidate key checkout)))

(define (transaction-require [condition : bool] [message : (& str)]) : unit
  (unless condition (io.panic message)))

(define (transaction-stage [parent : (& rooted.Directory)] [path : (& str)]) : tx.Stage
  (match (tx.begin-stage parent path tx.never-cancelled)
    [(Ok attempt) attempt]
    [(or (Err reason) (CleanupFailed reason)) (io.panic (& reason))]))

(define (transaction-finish
  [stage : (&mut tx.Stage)]
  [parent : (& rooted.Directory)]) : unit
  (let
    [reason : String (tx.finish! stage parent)]
    (unless (string.eq (& reason) "") (io.panic (& reason)))))

(define (transaction-read-file [path : String]) : String
  (let
    [content : byte_buf.ByteBuf (io.read-file path)]
    (byte_buf.bytes-to-string (byte_buf.as-bytes (& content)))))

(define repair-quarantine-started : bool
  false)

(define (cancel-rename-after-quarantine [phase : tx.Checkpoint]) : bool
  (match phase
    [(Quarantine)
      (set! repair-quarantine-started true)
      false]
    [(Rename) repair-quarantine-started]
    [_ false]))

(define (transaction-repair
  [staging : (& rooted.Directory)]
  [staging-path : (& str)]
  [destination : (& rooted.Directory)]
  [destination-path : (& str)]
  [key : (& cache.PackageCacheKey)]) : unit
  (let
    [entry : String (fs.path-join destination-path "repair")]
    [first-backup : String (fs.path-join destination-path "repair.corrupt.1")]
    [backup : String (fs.path-join destination-path "repair.corrupt.2")]
    (package-cache-expect-ok
      (fs.try-mkdir (& entry))
      "create incomplete entry: ")
    (package-cache-expect-ok
      (cache.package-cache-write-file (& entry) "original" "corrupt")
      "write incomplete entry: ")
    (package-cache-expect-ok
      (cache.package-cache-write-file
        destination-path
        "repair.corrupt.1"
        "older backup")
      "write prior backup: ")
    (with
      ([stage (transaction-stage staging staging-path) tx.drop-stage])
      (let
        [stage-path : String (string.copy (tx.stage-path (& stage)))]
        (package-cache-expect-ok
          (package-cache-write-fixture (&mut stage) key)
          "write repair stage: ")
        (match (tx.publish!
          (&mut stage)
          staging
          destination
          destination-path
          "repair"
          key
          (lambda ([phase : tx.Checkpoint]) : bool
            (match phase
              [(Quarantine) true]
              [_ false]))
          transaction-admit)
          [(Err message)
            (transaction-require
              (string.contains (& message) "cancelled before quarantine")
              (& message))]
          [(Ok _) (io.panic "cancelled repair published")])
        (transaction-require
          (io.file-exists? (string.copy (& entry)))
          "quarantine moved the entry after cancellation")
        (transaction-require
          (not (io.file-exists? (string.copy (& backup))))
          "unexpected backup before quarantine")
        (set! repair-quarantine-started false)
        (match (tx.publish!
          (&mut stage)
          staging
          destination
          destination-path
          "repair"
          key
          cancel-rename-after-quarantine
          transaction-admit)
          [(Err message)
            (transaction-require
              (string.contains (& message) "cancelled")
              (& message))]
          [(Ok _) (io.panic "repair published after cancellation")])
        (transaction-finish (&mut stage) staging)
        (transaction-require
          (not (io.file-exists? (string.copy (& entry))))
          "repair left a visible incomplete slot")
        (transaction-require
          (not (io.file-exists? stage-path))
          "repair stage was not cleaned")
        (transaction-require
          (string.eq (transaction-read-file first-backup) "older backup")
          "quarantine overwrote an older backup")
        (transaction-require
          (string.eq
            (transaction-read-file (fs.path-join (& backup) "original"))
            "corrupt")
          "quarantine lost the incomplete entry")))
    (with
      ([retry (transaction-stage staging staging-path) tx.drop-stage])
      (package-cache-expect-ok
        (package-cache-write-fixture (&mut retry) key)
        "write retry stage: ")
      (match (tx.publish!
        (&mut retry)
        staging
        destination
        destination-path
        "repair"
        key
        tx.never-cancelled
        transaction-admit)
        [(Ok result)
          (match result.outcome
            [(Published) unit]
            [(ReusedWinner) (io.panic "empty slot unexpectedly reused")])]
        [(Err reason) (io.panic (& reason))])
      (transaction-finish (&mut retry) staging))
    (match (cache.package-cache-verify-entry (& entry) key proof.Cached)
      [(Ok _) unit]
      [_ (io.panic "repair retry did not publish an admitted entry")])))

(define changed-path : String
  "")
(define change-on-repair : bool
  false)
(define changed-name : String
  "")

(define (change-stage-at-checkpoint [phase : tx.Checkpoint]) : bool
  ;; A validation phase also polls during enumeration and file reads. Inject
  ;; the selected change just once, at entry to the phase.
  (when (string.eq (& changed-path) "") (return false))
  (when
    (match phase
      [(Quarantine)
        (set! change-on-repair false)
        false]
      [(ValidateStage) (not change-on-repair)]
      [_ false])
    (let
      [path (fs.path-join (& changed-path) (& changed-name))]
      (cond
        [(string.eq (& changed-name) "target")
          (package-cache-expect-ok (fs.try-mkdir (& path)) "plant target: ")]
        [(string.eq (& changed-name) "src/leaf")
          (package-cache-expect-ok
            (cache.package-cache-write-file (& changed-path) "src/leaf" "world")
            "change staged file: ")]
        [else
          (package-cache-expect-ok
            (cache.package-cache-write-file
              (& changed-path)
              (& changed-name)
              "corrupt")
            "corrupt proof: ")]))
    (set! changed-path ""))
  false)

(define (transaction-changed-stage
  [staging : (& rooted.Directory)]
  [staging-path : (& str)]
  [destination : (& rooted.Directory)]
  [destination-path : (& str)]
  [key : (& cache.PackageCacheKey)]
  [repair : bool]) : unit
  (let
    [slot : String
      (if repair
        "changed-repair"
        "changed")]
    [entry : String (fs.path-join destination-path (& slot))]
    (when
      repair
      (package-cache-expect-ok
        (fs.try-mkdir (& entry))
        "create incomplete winner: "))
    (with
      ([stage (transaction-stage staging staging-path) tx.drop-stage])
      (let
        [path : String (string.copy (tx.stage-path (& stage)))]
        (set! changed-path (string.copy (& path)))
        (set! change-on-repair repair)
        (package-cache-expect-ok
          (package-cache-write-fixture (&mut stage) key)
          "write stage: ")
        (match (tx.publish!
          (&mut stage)
          staging
          destination
          destination-path
          (& slot)
          key
          change-stage-at-checkpoint
          transaction-admit)
          [(Ok _)
            (io.panic
              (str_cat.str-cat
                "published changed "
                (string.copy (& changed-name))))]
          [(Err message)
            (transaction-require
              (string.contains
                (& message)
                (cond
                  [(string.eq (& changed-name) "src/leaf") "src/leaf"]
                  [(string.eq (& changed-name) "target")
                    "unexpected checkout entries"]
                  [(string.eq
                      (& changed-name)
                      (& proof.package-cache-commit-proof-name))
                    "commit proof"]
                  [else "mismatch"]))
              (& message))])
        (transaction-finish (&mut stage) staging)
        (transaction-require
          (not (io.file-exists? path))
          "failed stage remained")
        (transaction-require
          (not (io.file-exists? entry))
          "changed stage was visible")))))

(define (stage-children [path : (& str)]) : fs.FsStringVector
  (match (fs.try-read-dir path)
    [(OkIoStringVector names) names]
    [(ErrIoStringVector error) (io.panic (& (io.error-message error)))]))

(define (move-stage-children [from : (& str)] [to : (& str)]) : unit
  (let
    [names (stage-children from)]
    (for [i (iterator.range 0 (fs.string-vector-len (& names)))]
      (let
        [name (fs.string-vector-get (& names) i "")]
        (package-cache-expect-ok
          (fs.try-rename
            (& (fs.path-join from (& name)))
            (& (fs.path-join to (& name))))
          "move stage child: ")))))

;; Windows can reject a rename with open descendants. Retain every pin
;; and move the fixture bottom-up, then restore it under the same owner.
(define (move-stage [from : (& str)] [to : (& str)]) : unit
  (let
    [parent (fs.dirname from)]
    [held (fs.path-join (& parent) "held")]
    [leaf (fs.path-join (& parent) "leaf")]
    (package-cache-expect-ok
      (fs.try-mkdir (& held))
      "create holding directory: ")
    (package-cache-expect-ok
      (fs.try-rename (& (fs.path-join from "src/leaf")) (& leaf))
      "move stage leaf: ")
    (transaction-require
      (=
        0
        (fs.string-vector-len
          (& (stage-children (& (fs.path-join from "src"))))))
      "moving populated source directory")
    (move-stage-children from (& held))
    (transaction-require
      (= 0 (fs.string-vector-len (& (stage-children from))))
      "moving populated stage")
    (package-cache-expect-ok (fs.try-rename from to) "move retained stage: ")
    (move-stage-children (& held) to)
    (package-cache-expect-ok
      (fs.try-rename (& leaf) (& (fs.path-join to "src/leaf")))
      "restore stage leaf: ")
    (package-cache-expect-ok
      (fs.try-remove-dir (& held))
      "remove holding directory: ")))

;; A valid checkout at the old name must not authorize the moved owner.
;; Windows publishes that owner by handle even when its name has changed.
(define (relocate-stage [path : (& str)] [moved : (& str)] [peer : (& str)]) : unit
  (move-stage path moved)
  (move-stage peer path)
  (package-cache-expect-ok
    (cache.package-cache-write-file moved "unexpected" "extra")
    "change retained stage: "))

;; Move immediately after admission on the retry, before the rename poll.
;; Directory scans cannot run in the cancellation callback's scratch arenas.
(define (relocate-after-quarantine
  [candidate : (& str)]
  [key : (& cache.PackageCacheKey)]
  [checkout : (proof.Checkout dir)]) : tx.Admission
  (let
    [admission (transaction-admit candidate key checkout)]
    (when
      repair-quarantine-started
      (set! repair-quarantine-started false)
      (let
        [parent (fs.dirname candidate)]
        [moved (fs.path-join (& parent) "relocated")]
        [peer (fs.path-join (& parent) (& changed-name))]
        (relocate-stage candidate (& moved) (& peer))))
    admission))

(define (unexpected-admission
  [_candidate : (& str)]
  [_key : (& cache.PackageCacheKey)]
  [_checkout : (proof.Checkout dir)]) : tx.Admission
  (io.panic "admitted relocated stage"))

(define (transaction-relocated-stage
  [staging : (& rooted.Directory)]
  [staging-path : (& str)]
  [destination : (& rooted.Directory)]
  [destination-path : (& str)]
  [key : (& cache.PackageCacheKey)]
  [repair : bool]) : unit
  (with
    ([stage (transaction-stage staging staging-path) tx.drop-stage]
      [peer (transaction-stage staging staging-path) tx.drop-stage])
    (let
      [path (string.copy (tx.stage-path (& stage)))]
      [other (string.copy (tx.stage-path (& peer)))]
      [moved (fs.path-join staging-path "relocated")]
      [entry (fs.path-join destination-path "relocation")]
      [leaf (fs.path-join (& moved) "src/leaf")]
      [missing (fs.path-join staging-path "missing")]
      (package-cache-expect-ok
        (package-cache-write-fixture (&mut stage) key)
        "write stage: ")
      (package-cache-expect-ok
        (package-cache-write-fixture (&mut peer) key)
        "write peer: ")
      (set! repair-quarantine-started false)
      (when
        repair
        (set! changed-name (fs.basename (& other)))
        (package-cache-expect-ok
          (fs.try-mkdir (& entry))
          "create corrupt winner: "))
      (unless repair (relocate-stage (& path) (& moved) (& other)))
      (match (tx.publish!
        (&mut stage)
        staging
        destination
        destination-path
        "relocation"
        key
        (if repair
          cancel-rename-after-quarantine
          tx.never-cancelled)
        (if repair
          relocate-after-quarantine
          unexpected-admission))
        [(Ok _) (io.panic "published relocated stage")]
        [(Err reason)
          (transaction-require
            (string.contains (& reason) "cache stage identity")
            (& reason))])
      (transaction-require
        (not (io.file-exists? entry))
        "relocated stage was visible")
      (when
        repair
        (transaction-require
          (io.file-exists?
            (fs.path-join destination-path "relocation.corrupt.1"))
          "relocation did not reach the post-quarantine retry"))
      (match (transaction-admit
        (& path)
        key
        (tx.stage-checkout (& peer) tx.never-cancelled tx.ValidateStage))
        [(Admitted _) unit]
        [_ (io.panic "replacement checkout was invalid")])
      ;; The path now holds a valid peer with the same proofs. Admission
      ;; through the retained stage must still see the original's extra file.
      (match (transaction-admit
        (& path)
        key
        (tx.stage-checkout (& stage) tx.never-cancelled tx.ValidateStage))
        [(Invalid reason)
          (transaction-require
            (string.contains (& reason) "unexpected checkout entries")
            (& reason))]
        [_ (io.panic "inventory followed the replacement checkout")])
      (package-cache-expect-ok
        (fs.try-rename (& leaf) (& missing))
        "move retained leaf aside: ")
      (match (transaction-admit
        (& path)
        key
        (tx.stage-checkout (& stage) tx.never-cancelled tx.ValidateStage))
        [(Invalid reason)
          (transaction-require
            (string.contains
              (& reason)
              "missing or unsupported path at `src/leaf`")
            (& reason))]
        [_ (io.panic "inventory read a missing leaf through the peer")])
      (package-cache-expect-ok
        (fs.try-rename (& missing) (& leaf))
        "restore retained leaf: ")
      (move-stage (& path) (& other))
      (move-stage (& moved) (& path))
      (transaction-finish (&mut stage) staging)
      (transaction-finish (&mut peer) staging)
      (transaction-require
        (and (not (io.file-exists? path)) (not (io.file-exists? other)))
        "restored stages survived cleanup"))))

;; Even if the retained parent still has the claimed name, the path used
;; for admission can point at a different parent with an identical name.
(define (transaction-wrong-parent
  [staging : (& rooted.Directory)]
  [staging-path : (& str)]
  [destination : (& rooted.Directory)]
  [destination-path : (& str)]
  [key : (& cache.PackageCacheKey)]) : unit
  (with
    ([stage (transaction-stage staging destination-path) tx.drop-stage]
      [peer (transaction-stage destination destination-path) tx.drop-stage])
    (let
      [peer-path (string.copy (tx.stage-path (& peer)))]
      [path (& peer-path)]
      [actual (fs.path-join staging-path (& (fs.basename path)))]
      [entry (fs.path-join destination-path "wrong-parent")]
      (transaction-require
        (string.eq path (tx.stage-path (& stage)))
        "fixture names differ")
      (package-cache-expect-ok
        (package-cache-write-fixture (&mut peer) key)
        "write peer: ")
      (package-cache-expect-ok
        (cache.package-cache-write-file (& actual) "unexpected" "extra")
        "change retained stage: ")
      (let
        [raw
          (transaction-read-file
            (fs.path-join path (& proof.package-cache-commit-proof-name)))]
        [encoded
          (transaction-read-file
            (fs.path-join path (& proof.package-cache-inventory-name)))]
        [error
          (tx.write-proofs!
            (&mut stage)
            key
            (& raw)
            (& encoded)
            tx.never-cancelled)]
        (transaction-require (string.eq (& error) "") (& error)))
      (match (tx.publish!
        (&mut stage)
        staging
        destination
        destination-path
        "wrong-parent"
        key
        tx.never-cancelled
        transaction-admit)
        [(Ok _) (io.panic "published stage with mismatched parent")]
        [(Err reason)
          (transaction-require
            (string.contains (& reason) "cache staging parent")
            (& reason))])
      (transaction-require
        (not (io.file-exists? entry))
        "wrong stage was visible")
      (transaction-finish (&mut stage) staging)
      (transaction-finish (&mut peer) destination))))

(define admission-cancelled : bool
  false)
(define inventory-polls : i64
  0)

;; Cancel once at each actual poll, including inside directory scans and
;; streaming reads. Every interrupted attempt must leave the stage reusable.
(define (transaction-interrupt-walk
  [stage : (& tx.Stage)]
  [key : (& cache.PackageCacheKey)]) : unit
  (for [limit (iterator.range 1 256)]
    (set! inventory-polls 0)
    (match (transaction-admit
      (tx.stage-path stage)
      key
      (tx.stage-checkout
        stage
        (lambda ([_phase : tx.Checkpoint]) : bool
          (+= inventory-polls 1)
          (= inventory-polls limit))
        tx.ValidateStage))
      [(Admitted _)
        (transaction-require
          (and (> inventory-polls 5) (< inventory-polls limit))
          "inventory missed cancellation")
        (return unit)]
      [(Unavailable detail)
        (transaction-require
          (string.contains (& detail) "cancelled")
          (& detail))]
      [(Invalid _) (io.panic "cancelled inventory classified as corrupt")]))
  (io.panic "inventory cancellation sweep did not finish"))

(define (cancel-during-admission
  [candidate : (& str)]
  [key : (& cache.PackageCacheKey)]
  [checkout : (proof.Checkout dir)]) : tx.Admission
  (let
    [admission : tx.Admission (transaction-admit candidate key checkout)]
    (set! admission-cancelled true)
    admission))

(define (transaction-cancel-during-admission
  [staging : (& rooted.Directory)]
  [staging-path : (& str)]
  [destination : (& rooted.Directory)]
  [destination-path : (& str)]
  [key : (& cache.PackageCacheKey)]) : unit
  (with
    ([stage (transaction-stage staging staging-path) tx.drop-stage])
    (let
      [path : String (string.copy (tx.stage-path (& stage)))]
      (package-cache-expect-ok
        (package-cache-write-fixture (&mut stage) key)
        "write stage: ")
      (transaction-interrupt-walk (& stage) key)
      (set! admission-cancelled false)
      (match (tx.publish!
        (&mut stage)
        staging
        destination
        destination-path
        "cancelled"
        key
        (lambda ([_phase : tx.Checkpoint]) : bool
          admission-cancelled)
        cancel-during-admission)
        [(Ok _) (io.panic "published after cancellation during admission")]
        [(Err reason)
          (transaction-require
            (string.contains (& reason) "cancelled")
            (& reason))])
      (transaction-finish (&mut stage) staging)
      (transaction-require
        (not (io.file-exists? path))
        "cancelled stage remained")
      (transaction-require
        (not (io.file-exists? (fs.path-join destination-path "cancelled")))
        "cancelled stage was visible"))))

(defstruct LargeFixture
  (pkg-hex String)
  (pkg-body String)
  (leaf-hex String)
  (leaf-body String)
  (sub-hex String)
  (sub-body String)
  (root-hex String)
  (root-body String)
  (commit-hex String)
  (commit-body String))

(define large-fixture : LargeFixture
  (LargeFixture "" "" "" "" "" "" "" "" "" ""))
(define large-fd-baseline : i64
  0)
(define large-fd-max-delta : i64
  0)
(define large-fd-polls : i64
  0)

(define (large-git-id [kind : git.GitObjectKind] [body : (& str)]) : git.GitObjectId
  (match (pack.identity (Sha1) kind body)
    [(Ok id) id]
    [(Err _) (io.panic "large fixture object identity")]))

(define (large-digit [n : i64]) : u8
  (cast (+ 48 n) : u8))

(define (large-dir-name [i : i64]) : String
  (let
    [raw : buffer.ByteBufBuilder (buffer.byte-buf-builder-new)]
    (buffer.byte-buf-builder-push (&mut raw) (cast 100 : u8))
    (buffer.byte-buf-builder-push (&mut raw) (large-digit (/ i 10)))
    (buffer.byte-buf-builder-push (&mut raw) (large-digit (% i 10)))
    (buffer.byte-buf-builder-finish-string (& raw))))

(define (large-file-name [i : i64]) : String
  (let
    [raw : buffer.ByteBufBuilder (buffer.byte-buf-builder-new)]
    (buffer.byte-buf-builder-push (&mut raw) (cast 102 : u8))
    (buffer.byte-buf-builder-push (&mut raw) (large-digit (/ i 100)))
    (buffer.byte-buf-builder-push (&mut raw) (large-digit (% (/ i 10) 10)))
    (buffer.byte-buf-builder-push (&mut raw) (large-digit (% i 10)))
    (buffer.byte-buf-builder-finish-string (& raw))))

(define (large-object-entry
  [hex : String]
  [ceiling : i64]
  [kind : git.GitObjectKind]
  [body : (& str)]) : plan.SourceResult
  (let
    [size (string.string-length body)]
    (if (> size ceiling)
      (OverLimit)
      (Object
        (git.GitObjectRecord
          (git.GitObjectId (Sha1) (fixture-bytes (& hex)) hex)
          kind
          (string.copy body))
        size))))

(define (large-object [hex : String] [ceiling : i64]) : plan.SourceResult
  (cond
    [(string.eq (& hex) (& large-fixture.leaf-hex))
      (large-object-entry hex ceiling (Blob) (& large-fixture.leaf-body))]
    [(string.eq (& hex) (& large-fixture.pkg-hex))
      (large-object-entry hex ceiling (Blob) (& large-fixture.pkg-body))]
    [(string.eq (& hex) (& large-fixture.sub-hex))
      (large-object-entry hex ceiling (Tree) (& large-fixture.sub-body))]
    [(string.eq (& hex) (& large-fixture.root-hex))
      (large-object-entry hex ceiling (Tree) (& large-fixture.root-body))]
    [(string.eq (& hex) (& large-fixture.commit-hex))
      (large-object-entry hex ceiling (Commit) (& large-fixture.commit-body))]
    [else (Missing)]))

(cfg
  linux
  (define (open-fd-count) : i64
    (match (fs.try-read-dir "/proc/self/fd")
      [(OkIoStringVector names) (fs.string-vector-len (& names))]
      [(ErrIoStringVector error) (io.panic (& (io.error-message error)))])))

(define (large-cancel [at : writer.Poll]) : bool
  (when
    (= at (writer.Advanced))
    (+= large-fd-polls 1)
    (cfg
      linux
      (when
        (= (% large-fd-polls 256) 0)
        (let
          [delta (- (open-fd-count) large-fd-baseline)]
          (when (> delta large-fd-max-delta) (set! large-fd-max-delta delta))))))
  false)

;; Stage, tamper-check, publish, and verify a 4,222-entry repository (21
;; subdirectories x 200 files + typelisp.pkg) with O(depth) open handles.
(define (transaction-large-checkout
  [staging : (& rooted.Directory)]
  [staging-path : (& str)]
  [destination : (& rooted.Directory)]
  [destination-path : (& str)]) : unit
  (let
    [pkg-body
      "(package (name \"large_fixture\") (version \"1\") (kind staticlib))\n"]
    [leaf-body "hello\n"]
    [pkg-id (large-git-id (Blob) (& pkg-body))]
    [leaf-id (large-git-id (Blob) (& leaf-body))]
    [sub-raw : buffer.ByteBufBuilder (buffer.byte-buf-builder-new)]
    [_
      (for [i (iterator.range 0 200)]
        (buffer.byte-buf-builder-append-string (&mut sub-raw) "100644 ")
        (buffer.byte-buf-builder-append-string
          (&mut sub-raw)
          (large-file-name i))
        (buffer.byte-buf-builder-push (&mut sub-raw) (cast 0 : u8))
        (buffer.byte-buf-builder-append-string
          (&mut sub-raw)
          (string.copy (& leaf-id.binary))))]
    [sub-body (buffer.byte-buf-builder-finish-string (& sub-raw))]
    [sub-id (large-git-id (Tree) (& sub-body))]
    [root-raw : buffer.ByteBufBuilder (buffer.byte-buf-builder-new)]
    [_
      (for [i (iterator.range 0 21)]
        (buffer.byte-buf-builder-append-string (&mut root-raw) "40000 ")
        (buffer.byte-buf-builder-append-string
          (&mut root-raw)
          (large-dir-name i))
        (buffer.byte-buf-builder-push (&mut root-raw) (cast 0 : u8))
        (buffer.byte-buf-builder-append-string
          (&mut root-raw)
          (string.copy (& sub-id.binary))))]
    [_
      (begin
        (buffer.byte-buf-builder-append-string
          (&mut root-raw)
          "100644 typelisp.pkg")
        (buffer.byte-buf-builder-push (&mut root-raw) (cast 0 : u8))
        (buffer.byte-buf-builder-append-string
          (&mut root-raw)
          (string.copy (& pkg-id.binary))))]
    [root-body (buffer.byte-buf-builder-finish-string (& root-raw))]
    [root-id (large-git-id (Tree) (& root-body))]
    [commit-body
      (str_cat.str-cat
        "tree "
        (string.copy (& root-id.hex))
        "\nauthor Fixture <fixture@example.invalid> 100 +0000\ncommitter Fixture <fixture@example.invalid> 100 +0000\n\nlarge\n")]
    [commit-id (large-git-id (Commit) (& commit-body))]
    [key
      (cache.PackageCacheKey
        "https://github.com/owner/large.git"
        (string.copy (& commit-id.hex)))]
    [digest (writer.native-digest (Sha1))]
    [refs : (__tl_dyn-array git.GitAdvertisedRef)
      (__tl_make-array git.GitAdvertisedRef 1)]
    (set!
      large-fixture
      (LargeFixture
        (string.copy (& pkg-id.hex))
        pkg-body
        (string.copy (& leaf-id.hex))
        leaf-body
        (string.copy (& sub-id.hex))
        sub-body
        (string.copy (& root-id.hex))
        root-body
        (string.copy (& commit-id.hex))
        commit-body))
    (set!
      (array-ref refs 0)
      (match (git.git-object-advertised-ref (Sha1) "HEAD" (& key.commit) "" "")
        [(Ok ref) ref]
        [(Err message) (io.panic message)]))
    (let
      [commit
        (match (git.git-object-resolve-verified-commit
          (Sha1)
          (git.ExactId (string.copy (& key.commit)))
          (& refs)
          (& (git.GitObjectLimits 65536 10 0 0 1 0 1))
          (lambda ([hex : String]) : git.ResultGitObjectRecord
            (match (large-object hex 65536)
              [(Object record _) (Ok record)]
              [_ (Missing)]))
          digest)
          [(Ok verified) verified]
          [_ (io.panic "large fixture commit")])]
      [checked
        (match (plan.build-plan (& commit) (plan.v1-limits) large-object digest)
          [(Ok verified) verified]
          [_ (io.panic "large fixture plan")])]
      [entry (fs.path-join destination-path "large")]
      (transaction-require
        (= (plan.plan-usage (& checked)).entries 4222)
        "large fixture entry count")
      (with
        ([stage (transaction-stage staging staging-path) tx.drop-stage])
        (let
          [stage-path (string.copy (tx.stage-path (& stage)))]
          (cfg linux (set! large-fd-baseline (open-fd-count)))
          (set! large-fd-max-delta 0)
          (set! large-fd-polls 0)
          (let
            [encoded
              (match (writer.materialize-into
                (& checked)
                (tx.stage-directory (& stage))
                large-object
                large-cancel
                (writer.Options false))
                [(Ok inventory) inventory]
                [_ (io.panic "large checkout materialization failed")])]
            (transaction-require
              (> large-fd-polls 4096)
              "large checkout did not advance past 4096 entries")
            (cfg
              linux
              (transaction-require
                (<= large-fd-max-delta 16)
                "large checkout open descriptors exceeded O(depth)"))
            (let
              [error
                (tx.write-proofs!
                  (&mut stage)
                  (& key)
                  (& large-fixture.commit-body)
                  encoded
                  tx.never-cancelled)]
              (transaction-require (string.eq (& error) "") (& error)))
            (package-cache-expect-ok
              (cache.package-cache-write-file
                (& stage-path)
                "d10/f100"
                "tampr\n")
              "tamper large staged file: ")
            (match (tx.publish!
              (&mut stage)
              staging
              destination
              destination-path
              "large"
              (& key)
              tx.never-cancelled
              transaction-admit)
              [(Ok _) (io.panic "published tampered large checkout")]
              [(Err message)
                (transaction-require
                  (string.contains (& message) "changed file at `d10/f100`")
                  (& message))])
            (package-cache-expect-ok
              (cache.package-cache-write-file
                (& stage-path)
                "d10/f100"
                "hello\n")
              "restore large staged file: ")
            (match (tx.publish!
              (&mut stage)
              staging
              destination
              destination-path
              "large"
              (& key)
              tx.never-cancelled
              transaction-admit)
              [(Ok publication)
                (match publication.outcome
                  [(Published) unit]
                  [_ (io.panic "large checkout did not publish")])]
              [(Err reason) (io.panic (& reason))])
            (transaction-finish (&mut stage) staging))))
      (match (cache.package-cache-verify-entry (& entry) (& key) proof.Cached)
        [(Ok _) unit]
        [_ (io.panic "published large checkout failed Cached verification")])
      (let
        [removed (rooted.remove-entry-tree! destination "large")]
        (transaction-require
          (rooted.ok? removed.operation)
          "cleanup large checkout")))))

(define (transaction-exercise
  [root-path : (& str)]
  [root : (& rooted.Directory)]
  [key : (& cache.PackageCacheKey)]) : unit
  (let
    [staging-path : String (fs.path-join root-path "attempts")]
    [destination-path : String (fs.path-join root-path "slots")]
    [entry : String (fs.path-join (& destination-path) "slot")]
    (with
      ([staging (tx.open-parent root "attempts") rooted.drop-directory]
        [destination (tx.open-parent root "slots") rooted.drop-directory])
      (with
        ([first (transaction-stage (& staging) (& staging-path)) tx.drop-stage]
          [second
            (transaction-stage (& staging) (& staging-path))
            tx.drop-stage])
        (let
          [first-path : String (string.copy (tx.stage-path (& first)))]
          [second-path : String (string.copy (tx.stage-path (& second)))]
          (transaction-require
            (not (string.eq (& first-path) (& second-path)))
            "active attempts must acquire different directories")
          (package-cache-expect-ok
            (package-cache-write-fixture (&mut first) key)
            "write first stage: ")
          (package-cache-expect-ok
            (package-cache-write-fixture (&mut second) key)
            "write second stage: ")
          (match (tx.publish!
            (&mut first)
            (& staging)
            (& destination)
            (& destination-path)
            "slot"
            key
            tx.never-cancelled
            transaction-admit)
            [(Ok publication)
              (match publication.outcome
                [(Published) unit]
                [_ (io.panic "first stage did not publish")])]
            [(Err reason) (io.panic (& reason))])
          (transaction-finish (&mut first) (& staging))
          ;; Outputs created after publication are allowed on winner reuse.
          (package-cache-expect-ok
            (fs.try-mkdir (& (fs.path-join (& entry) "target")))
            "create derived directory: ")
          (package-cache-expect-ok
            (cache.package-cache-write-file (& entry) "target/out" "generated")
            "create derived output: ")
          ;; So is the root `.git` of an entry published by host Git.
          (package-cache-expect-ok
            (fs.try-mkdir (& (fs.path-join (& entry) ".git")))
            "create legacy Git directory: ")
          (package-cache-expect-ok
            (cache.package-cache-write-file (& entry) ".git/config" "legacy")
            "create legacy Git file: ")
          (match (tx.publish!
            (&mut second)
            (& staging)
            (& destination)
            (& destination-path)
            "slot"
            key
            (lambda ([phase : tx.Checkpoint]) : bool
              (match phase
                [(ValidateWinner) true]
                [_ false]))
            transaction-admit)
            [(Err reason)
              (transaction-require
                (string.contains
                  (& reason)
                  "cancelled before winner validation")
                (& reason))]
            [_ (io.panic "cancelled winner validation reused an entry")])
          (match (tx.publish!
            (&mut second)
            (& staging)
            (& destination)
            (& destination-path)
            "slot"
            key
            (lambda ([phase : tx.Checkpoint]) : bool
              (match phase
                [(ReuseWinner) true]
                [_ false]))
            transaction-admit)
            [(Err reason)
              (transaction-require
                (string.contains (& reason) "cancelled before winner reuse")
                (& reason))]
            [_ (io.panic "cancelled winner reuse succeeded")])
          (match (tx.publish!
            (&mut second)
            (& staging)
            (& destination)
            (& destination-path)
            "slot"
            key
            tx.never-cancelled
            transaction-winner-unavailable)
            [(Err reason)
              (transaction-require
                (string.eq
                  (& reason)
                  "cache publish race: could not validate winner: fixture read failure")
                "winner I/O failure was flattened")]
            [_ (io.panic "unreadable winner was reused or moved")])
          (cfg
            (all linux fs-rooted-linux-test-hooks)
            (let
              ;; Use an unpinned slot so an incorrect corruption verdict can
              ;; actually quarantine the winner.
              [busy (fs.path-join (& destination-path) "busy")]
              (transaction-require
                (= (fs.rename-status (& entry) (& busy)) 0)
                "move to unpinned slot")
              (match (tx.publish!
                (&mut second)
                (& staging)
                (& destination)
                (& destination-path)
                "busy"
                key
                tx.never-cancelled
                transaction-busy-reader)
                [(Err reason)
                  (transaction-require
                    (and
                      (string.contains (& reason) "could not validate winner")
                      (string.contains
                        (& reason)
                        "cannot read file at `src/leaf`")
                      (string.eq
                        (&
                          (transaction-read-file
                            (fs.path-join (& busy) "target/out")))
                        "generated")
                      (not
                        (io.file-exists?
                          (fs.path-join (& destination-path) "busy.corrupt.1"))))
                    (& reason))]
                [_ (io.panic "EAGAIN replaced or reused a valid winner")])
              (transaction-require
                (= (fs.rename-status (& busy) (& entry)) 0)
                "return unpinned winner")))
          (match (tx.publish!
            (&mut second)
            (& staging)
            (& destination)
            (& destination-path)
            "slot"
            key
            tx.never-cancelled
            transaction-admit)
            [(Ok publication)
              (match publication.outcome
                [(ReusedWinner) unit]
                [_ (io.panic "second stage did not reuse winner")])]
            [(Err reason) (io.panic (& reason))])
          ;; The stage which lost the slot is removed with deep untracked data.
          (let
            [path : String (fs.path-join (& second-path) "deep")]
            [depth : i64 0]
            (package-cache-expect-ok
              (fs.try-mkdir (& path))
              "create deep fixture: ")
            (while (< depth 65)
              (set! path (fs.path-join (& path) "d"))
              (package-cache-expect-ok
                (fs.try-mkdir (& path))
                "create deep stage directory: ")
              (+= depth 1))
            (package-cache-expect-ok
              (cache.package-cache-write-file (& path) "leaf" "payload")
              "write deep leaf: "))
          (transaction-finish (&mut second) (& staging))
          (transaction-require
            (and
              (not (io.file-exists? first-path))
              (not (io.file-exists? second-path)))
            "a finished stage remained in the staging namespace")))
      (with
        ([failed (transaction-stage (& staging) (& staging-path)) tx.drop-stage])
        (let
          [path : String (string.copy (tx.stage-path (& failed)))]
          [nested : String (fs.path-join (& path) "nested")]
          (package-cache-expect-ok
            (fs.try-mkdir (& nested))
            "create nested stage directory: ")
          (package-cache-expect-ok
            (cache.package-cache-write-file (& nested) "partial" "fixture")
            "write partial stage: ")
          (match (cache.package-cache-write-file
            (& path)
            "unavailable/proof"
            "fixture")
            [(ErrIoUnit _) unit]
            [_ (io.panic "the injected stage write should fail")])
          (match (tx.publish!
            (&mut failed)
            (& staging)
            (& destination)
            (& destination-path)
            "never-published"
            key
            tx.never-cancelled
            transaction-admit)
            [(Err _) unit]
            [_ (io.panic "incomplete stage was published")])
          (transaction-finish (&mut failed) (& staging))
          (transaction-require
            (not (io.file-exists? path))
            "failed attempt was left behind")
          (transaction-require
            (not
              (io.file-exists?
                (fs.path-join (& destination-path) "never-published")))
            "failed attempt exposed a final path")))
      (transaction-cancel-during-admission
        (& staging)
        (& staging-path)
        (& destination)
        (& destination-path)
        key)
      (let
        [changes
          (array
            "src/leaf"
            "target"
            (string.copy (& proof.package-cache-commit-proof-name))
            (string.copy (& proof.package-cache-inventory-name))
            (string.copy (& proof.package-cache-metadata-name))
            (string.copy (& proof.package-cache-complete-marker-name)))]
        (for [name (& changes)]
          (set! changed-name (string.copy name))
          (for [attempt (iterator.range 0 2)]
            (transaction-changed-stage
              (& staging)
              (& staging-path)
              (& destination)
              (& destination-path)
              key
              (= attempt 1)))))
      (transaction-wrong-parent
        (& staging)
        (& staging-path)
        (& destination)
        (& destination-path)
        key)
      (for [pass (iterator.range 0 2)]
        (transaction-relocated-stage
          (& staging)
          (& staging-path)
          (& destination)
          (& destination-path)
          key
          (= pass 1)))
      (transaction-repair
        (& staging)
        (& staging-path)
        (& destination)
        (& destination-path)
        key)
      (transaction-large-checkout
        (& staging)
        (& staging-path)
        (& destination)
        (& destination-path))
      (match (cache.package-cache-verify-entry (& entry) key proof.Cached)
        [(Ok _) unit]
        [_ (io.panic "the earlier winner was lost")]))))

(define (package-cache-filesystem-self-test-ok?) : bool
  (let
    [temp-prefix : String "typelisp-package-cache"]
    [root : String
      (package-cache-expect-temp (fs.try-create-temp-dir (& temp-prefix)))]
    [key : cache.PackageCacheKey
      (package-cache-expect-key "https://github.com/owner/repo.git#rev=abc123")]
    [missing : String (cache.package-cache-entry-path root (& key))]
    [complete-key : cache.PackageCacheKey
      (package-cache-expect-key
        "https://github.com/owner/repo.git#rev=b921d026e0289e054b417ce7dcbab47c4985a484")]
    [partial-key : cache.PackageCacheKey
      (package-cache-expect-key "https://github.com/owner/repo.git#rev=feed01")]
    [mismatch-key : cache.PackageCacheKey
      (package-cache-expect-key "https://github.com/owner/repo.git#rev=bad999")]
    [wrong-key : cache.PackageCacheKey
      (package-cache-expect-key "https://github.com/owner/repo.git#rev=other")]
    [complete : String (fs.path-join (& root) "slots/slot")]
    [partial : String (cache.package-cache-entry-path root (& partial-key))]
    [mismatch : String (cache.package-cache-entry-path root (& mismatch-key))]
    [partial-metadata-path : String (cache.package-cache-metadata-path partial)]
    [mismatch-metadata-path : String
      (cache.package-cache-metadata-path mismatch)]
    [mismatch-marker-path : String
      (cache.package-cache-complete-marker-path mismatch)]
    [partial-metadata : String
      (cache.package-cache-metadata-content (& partial-key) "")]
    [wrong-metadata : String
      (cache.package-cache-metadata-content (& wrong-key) "")]
    [marker : String (cache.package-cache-complete-marker-content)]
    (package-cache-expect-ok
      (package-cache-prepare-entry-dir root (& partial-key))
      "prepare partial entry: ")
    (package-cache-expect-ok
      (io.try-write-file
        (& partial-metadata-path)
        (byte_buf.str-as-bytes (& partial-metadata)))
      "write partial metadata: ")
    (package-cache-expect-ok
      (package-cache-prepare-entry-dir root (& mismatch-key))
      "prepare mismatch entry: ")
    (package-cache-expect-ok
      (io.try-write-file
        (& mismatch-metadata-path)
        (byte_buf.str-as-bytes (& wrong-metadata)))
      "write mismatch metadata: ")
    (package-cache-expect-ok
      (io.try-write-file
        (& mismatch-marker-path)
        (byte_buf.str-as-bytes (& marker)))
      "write mismatch marker: ")
    (with
      ([anchor
          (rooted.open-root (& root) rooted.never-cancelled)
          rooted.drop-directory])
      (transaction-exercise (& root) (& anchor) (& complete-key)))
    (and
      (package-cache-state-miss?
        (cache.package-cache-entry-state missing (& key)))
      (package-cache-state-complete?
        (cache.package-cache-entry-state complete (& complete-key)))
      (package-cache-entry-reusable?
        (cache.package-cache-entry-state complete (& complete-key)))
      (package-cache-state-partial?
        (cache.package-cache-entry-state partial (& partial-key)))
      (not
        (package-cache-entry-reusable?
          (cache.package-cache-entry-state partial (& partial-key))))
      (package-cache-state-partial?
        (cache.package-cache-entry-state mismatch (& mismatch-key))))))

(define (package-cache-self-test) : i64
  (if (and
    (package-cache-pure-self-test-ok?)
    (package-cache-filesystem-self-test-ok?))
    42
    (io.panic "package-cache: self-test mismatch")))

(test
  package-cache-canonical-commits
  (if (and
    (cache.package-cache-canonical-commit?
      "0123456789abcdef0123456789abcdef01234567")
    (cache.package-cache-canonical-commit?
      "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef")
    (not (cache.package-cache-canonical-commit? ""))
    (not (cache.package-cache-canonical-commit? "main"))
    (not
      (cache.package-cache-canonical-commit?
        "0123456789abcdef0123456789abcdef0123456"))
    (not
      (cache.package-cache-canonical-commit?
        "0123456789abcdef0123456789abcdef012345678"))
    (not
      (cache.package-cache-canonical-commit?
        "0123456789ABCDEF0123456789abcdef01234567"))
    (not
      (cache.package-cache-canonical-commit?
        "g123456789abcdef0123456789abcdef01234567"))
    (not
      (cache.package-cache-canonical-commit?
        "0123456789abcdef0123456789abcdef01234567\n")))
    unit
    (io.panic "package-cache: canonical commit admission mismatch")))

(test
  package-cache-parse-key-and-paths
  (if (package-cache-pure-self-test-ok?)
    unit
    (io.panic "package-cache: pure inline test mismatch")))