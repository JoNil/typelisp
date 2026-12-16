;# Persisted sealed toolchain profiles (#11469, #7368). One record holds one
;# admitted profile's canonical frame and the machine-local bindings of its
;# logical roots under a caller-defined key text; a reader gets either a
;# record whose key, versions, digest and canonical frame all check, or a
;# stale reason, never a partial or mixed pair. A record is published by a
;# create-only stage beside the entry, flushed and closed, then atomically
;# renamed over it, so a concurrent writer of the same entry leaves one
;# complete record. Loading never runs a tool: every use of a loaded profile
;# still revalidates each sealed file (`toolchain_profile_revalidate`).
;#
;# Limitation: only the driver's own bytes and the sealed files are checked.
;# While those are unchanged, a toolchain installed later that the driver would
;# now prefer (a newer GCC for Clang), or a wrapper driver pointed at another
;# compiler, goes unnoticed. Deleting the entry forces rediscovery.
;#
;# Record v1, little-endian: the 8-byte magic `TLTCPROF`, then u32 store
;# version, u32 bindings version, the key text, the profile frame, a u32 root
;# count and each root's id and host path (every text and the frame a u32
;# length and its bytes), then the SHA-256 of everything before it.
(import native_link_manifest_types as n)
(import native_link_manifest_core as core)
(import native_link_manifest_profile_codec as profile_codec)
(import toolchain_profile_admit as admit)
(import toolchain_profile_linux_import_core as import_core)
(import toolchain_profile_windows_import_core as wi)
(import toolchain_profile_revalidate as rv)
(import user_config_core as user_config)
(import stdlib.byte_buf)
(import stdlib.crypto_sha256 as sha)
(import stdlib.env)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat_runtime as cat)

(define store-version : u32
  (cast 1 : u32))
(define magic : String
  "TLTCPROF")

;: Largest record a reader accepts.
(define max-record-bytes : i64
  16777216)

;: Only an explicit import carries a checked mode. The driver cache uses
;: its own keys and has no import mode. `generation` is the hex SHA-256
;: trailer of the record's bytes: a selection pins it.
(defstruct StoredProfile
  (key String)
  (mode String)
  (profile n.NativeToolchainProfile)
  (frame (__tl_dyn-array u8))
  (bindings rv.ToolchainRootBindings)
  (generation String))

(defenum LoadResult
  (Loaded StoredProfile)
  (Stale String))

(define (mode-suffix? [id : (& str)] [mode : (& str)]) : bool
  (let
    [start (- (string.string-length id) (string.string-length mode))]
    (and
      (> start 1)
      (= (string.string-ref id (- start 1)) '.')
      (string.is-string-prefix-at id mode start))))

;; Recover only modes the importers can emit. The key and file name are
;; checked against this identity, never used to supply it.
(define (import-mode [profile : (& p n.NativeToolchainProfile)]) : String
  (unless
    (and (core.id? (& profile.id)) (= (array-length (& profile.outputs)) 1))
    (return ""))
  (let
    [output (core.output-index (& (array-ref profile.outputs 0)))]
    (match profile.target
      [(n.LinuxX86_64)
        (for [i (iterator.range 0 import_core.mode-count)]
          (when
            (= output (core.output-index (& (import_core.mode-output i))))
            (let
              [mode (import_core.mode-key i)]
              (when (mode-suffix? (& profile.id) (& mode)) (return mode)))))]
      [(n.WindowsX86_64)
        (let
          [crt (wi.stored-crt profile)]
          (when
            (>= crt 0)
            (match (& profile.entry)
              [(n.RuntimeEntry name)
                (for [i (iterator.range 0 wi.output-count)]
                  (when
                    (and
                      (= output (core.output-index (& (wi.native-output i))))
                      (string.eq name (& (wi.output-entry i))))
                    (let
                      [mode (wi.profile-mode crt i)]
                      (when
                        (mode-suffix? (& profile.id) (& mode))
                        (return mode)))))]
              [_ unit])))])
    ""))

;; Record encoding.
(define (put-u32 [buf : byte_buf.ByteBuf] [value : u32]) : byte_buf.ByteBuf
  (let
    [out : byte_buf.ByteBuf buf]
    [v : i64 (cast value : i64)]
    (for [i (iterator.range 0 4)]
      (set! out (byte_buf.push out (cast (bit-and (shr v (* 8 i)) 255) : u8))))
    out))

(define (put-bytes [buf : byte_buf.ByteBuf] [data : (& bytes)]) : byte_buf.ByteBuf
  (byte_buf.append-bytes
    (put-u32 buf (cast (byte_buf.bytes-length data) : u32))
    data))

(define (put-text [buf : byte_buf.ByteBuf] [text : (& str)]) : byte_buf.ByteBuf
  (put-bytes buf (byte_buf.str-as-bytes text)))

;: The record bytes of `frame` and `bindings` under `key`.
(define (encode-record
  [key : (& str)]
  [frame : (& (__tl_dyn-array u8))]
  [bindings : (& b rv.ToolchainRootBindings)]) : byte_buf.ByteBuf
  (let
    [buf : byte_buf.ByteBuf (byte_buf.from-string (string.copy (& magic)))]
    [frame-buf : byte_buf.ByteBuf (byte_buf.from-array (copy-array frame))]
    (set! buf (put-u32 buf store-version))
    (set! buf (put-u32 buf bindings.version))
    (set! buf (put-text buf key))
    (set! buf (put-bytes buf (byte_buf.as-bytes (& frame-buf))))
    (set! buf (put-u32 buf (cast (array-length bindings.roots) : u32)))
    (for [i (iterator.range 0 (array-length bindings.roots))]
      (let
        [root : (& b n.NativeRootBinding) (& (array-ref bindings.roots i))]
        (set! buf (put-text buf (& root.root-id)))
        (set! buf (put-text buf (& root.host-path)))))
    (match (sha.digest (byte_buf.as-bytes (& buf)))
      [(Sha256FinalizeOk digest)
        (let
          [sum : (Array u8 32) (sha.digest-bytes (& digest))]
          (for [i (iterator.range 0 32)]
            (set! buf (byte_buf.push buf (array-ref sum i))))
          buf)]
      [_ (byte_buf.new)])))

(define (copy-array [data : (& (__tl_dyn-array u8))]) : (__tl_dyn-array u8)
  (let
    [out : (__tl_dyn-array u8) (__tl_make-array u8 (array-length data))]
    (for [i (iterator.range 0 (array-length data))]
      (set! (array-ref out i) (array-ref data i)))
    out))

;; Record decoding: a cursor over the record body; `at` is -1 once a read ran
;; past the body.
(defstruct Cursor
  (data (__tl_dyn-array u8))
  (end i64)
  (at i64))

(define (take! [c : (&mut Cursor)] [count : i64]) : i64
  (let
    [start : i64 c.at]
    (if (or (< start 0) (< count 0) (> count (- c.end start)))
      (begin
        (set! c.at -1)
        -1)
      (begin
        (set! c.at (+ start count))
        start))))

(define (get-u32 [c : (&mut Cursor)]) : i64
  (let
    [start : i64 (take! c 4)]
    [value : i64 0]
    (when (< start 0) (return -1))
    (for [i (iterator.range 0 4)]
      (set!
        value
        (bit-or value (shl (cast (array-ref c.data (+ start i)) : i64) (* 8 i)))))
    value))

(define (get-bytes [c : (&mut Cursor)]) : (__tl_dyn-array u8)
  (let
    [count : i64 (get-u32 c)]
    [start : i64 (take! c count)]
    (if (< start 0)
      (__tl_make-array u8 0)
      (let
        [out : (__tl_dyn-array u8) (__tl_make-array u8 count)]
        (for [i (iterator.range 0 count)]
          (set! (array-ref out i) (array-ref c.data (+ start i))))
        out))))

(define (get-text [c : (&mut Cursor)]) : String
  (let
    [data : byte_buf.ByteBuf (byte_buf.from-array (get-bytes c))]
    (byte_buf.bytes-to-string (byte_buf.as-bytes (& data)))))

(define (trailer-ok? [data : (& (__tl_dyn-array u8))]) : bool
  (let
    [body : i64 (- (array-length data) 32)]
    [buf : byte_buf.ByteBuf (byte_buf.from-array (copy-array data))]
    (match (sha.digest
      (byte_buf.bytes-slice-view (byte_buf.as-bytes (& buf)) 0 body))
      [(Sha256FinalizeOk digest)
        (let
          [sum : (Array u8 32) (sha.digest-bytes (& digest))]
          (for [i (iterator.range 0 32)]
            (when
              (!= (array-ref sum i) (array-ref data (+ body i)))
              (return false)))
          true)]
      [_ false])))

;: The hex text of a checked record's SHA-256 trailer.
(define (trailer-hex [data : (& (__tl_dyn-array u8))]) : String
  (let
    [body : i64 (- (array-length data) 32)]
    [octets : (Array u8 32) (make-array u8 32)]
    (for [i (iterator.range 0 32)]
      (set! (array-ref octets i) (array-ref data (+ body i))))
    (sha.to-hex (& (sha.Sha256Digest octets)))))

(define import-prefix : String
  "import profile ")

(defenum FrameAdmission
  (Admitted n.NativeToolchainProfile String)
  (Rejected String))

;; Ordinary Windows discovery returns tool identities separately. An explicit
;; import must carry each required role in the frame itself, exactly once.
;; File and tool ids came from a single selected file table. A tool shares
;; no root with any library or startup object, nor a path with another role.
(define (tool-overlaps?
  [profile : (& p n.NativeToolchainProfile)]
  [index : i64]) : bool
  (let
    [tool : (& p n.ProfileTool) (& (array-ref profile.tools index))]
    (or
      (any? [i (iterator.range 0 (array-length (& profile.files)))]
        (let
          [file : (& p n.ProfileFile) (& (array-ref profile.files i))]
          (or
            (string.eq (& tool.id) (& file.id))
            (string.eq (& tool.root-id) (& file.path.root-id)))))
      (any? [i (iterator.range 0 (array-length (& profile.tools)))]
        (let
          [other : (& p n.ProfileTool) (& (array-ref profile.tools i))]
          (and
            (!= i index)
            (string.eq (& tool.root-id) (& other.root-id))
            (string.eq (& tool.relative) (& other.relative))))))))

(define (valid-import-tools? [profile : (& p n.NativeToolchainProfile)]) : bool
  (let
    [seen : (Array bool 4) (make-array bool 4)]
    (for [i (iterator.range 0 (array-length (& profile.tools)))]
      (let
        [tool : (& p n.ProfileTool) (& (array-ref profile.tools i))]
        [role
          (match tool.role
            [(n.AssemblerRole) 0]
            [(n.ArchiverRole) 1]
            [(n.LinkerRole) 2]
            [(n.DriverRole) 3])]
        (when
          (or
            (array-ref seen role)
            (> tool.size (cast rv.max-file-bytes : u64))
            (tool-overlaps? profile i))
          (return false))
        (set! (array-ref seen role) true)))
    (and
      (array-ref seen 1)
      (array-ref seen 2)
      (match profile.target
        [(n.LinuxX86_64) (array-ref seen 0)]
        [(n.WindowsX86_64) (wi.stored-tools? profile)]))))

;; The inventory check covers paths in use. The declared roots, including
;; unused roots of a particular mode, must also match the bindings exactly.
(define (import-roots?
  [profile : (& n.NativeToolchainProfile)]
  [bindings : (& rv.ToolchainRootBindings)]) : bool
  (and
    (= (array-length (& bindings.roots)) (array-length (& profile.roots)))
    (all? [root (& profile.roots)]
      (and
        (match root.identity
          [(n.UnspecifiedContent) true]
          [_ false])
        (>= (rv.bound-root bindings (& root.id)) 0)))))

;; Writers and readers check the same canonical bytes, versions, bindings
;; and import identity. No inspection of the local files is needed here.
(define (admit-frame
  [key : (& str)]
  [frame : (& (__tl_dyn-array u8))]
  [bindings : (& rv.ToolchainRootBindings)]) : FrameAdmission
  (let
    [limits (core.default-limits)]
    (match (profile_codec.decode-profile-record frame (& limits.wire))
      [(NativeProfileFailed _) (Rejected "profile frame is not canonical")]
      [(NativeProfile profile)
        (unless
          (core.supported-profile-version? (& profile))
          (return (Rejected "unsupported profile version")))
        (match (rv.validate bindings (& (rv.profile-seals (& profile))))
          [(InventoryRejected why)
            (return (Rejected (rv.reason-name (& why.reason))))]
          [(InventoryAdmitted _) unit])
        (unless
          (string.is-string-prefix-at key (& import-prefix) 0)
          (return (Admitted profile "")))
        (let
          [mode (import-mode (& profile))]
          (cond
            [(string.eq (& mode) "") (Rejected "unknown profile mode")]
            [(not (string.eq key (& (import-key (& profile.id) (& mode)))))
              (Rejected "import key differs")]
            [(not (valid-import-tools? (& profile)))
              (Rejected "invalid import tool roles")]
            [(not (import-roots? (& profile) bindings))
              (Rejected "invalid import roots")]
            [else
              ;; Both importers use this validator. Non-freestanding profiles
              ;; require exact SHA-256 v1 content on every file and tool,
              ;; including files not scheduled for this particular output.
              (match (admit.admit profile)
                [(AdmitRejected field _) (Rejected field)]
                [(Admitted checked _ _) (Admitted checked mode)])]))])))

;: Decode `data` as a record under any key. The frame must re-encode
;: byte-identically and the bindings must cover every seal.
(define (decode-record [data : (__tl_dyn-array u8)]) : LoadResult
  (let
    [length : i64 (array-length data)]
    (when (< length (+ 8 32)) (return (Stale "record is truncated")))
    (for [i (iterator.range 0 8)]
      (when
        (!=
          (cast (array-ref data i) : i64)
          (cast (string.string-ref (& magic) i) : i64))
        (return (Stale "record magic differs"))))
    (when (not (trailer-ok? (& data))) (return (Stale "record digest differs")))
    (let
      [generation : String (trailer-hex (& data))]
      [c : Cursor (Cursor data (- length 32) 8)]
      (when
        (!= (get-u32 (&mut c)) (cast store-version : i64))
        (return (Stale "store version differs")))
      (when
        (!= (get-u32 (&mut c)) (cast rv.bindings-version : i64))
        (return (Stale "bindings version differs")))
      (let
        [key : String (get-text (&mut c))]
        [frame : (__tl_dyn-array u8) (get-bytes (&mut c))]
        [count : i64 (get-u32 (&mut c))]
        (when
          (or (< c.at 0) (> count rv.max-rows))
          (return (Stale "record is malformed")))
        (let
          [roots : (__tl_dyn-array n.NativeRootBinding)
            (__tl_make-array n.NativeRootBinding count)]
          (for [i (iterator.range 0 count)]
            (let
              [id : String (get-text (&mut c))]
              [host : String (get-text (&mut c))]
              (set! (array-ref roots i) (n.NativeRootBinding id host))))
          (when (!= c.at c.end) (return (Stale "record is malformed")))
          (let
            [bindings (rv.ToolchainRootBindings rv.bindings-version roots)]
            (match (admit-frame (& key) (& frame) (& bindings))
              [(Rejected why) (Stale why)]
              [(Admitted profile mode)
                (Loaded
                  (StoredProfile key mode profile frame bindings generation))])))))))

;; Entries on disk.
;: Load the record at `path` under any key.
(define (load-any [path : (& str)]) : LoadResult
  (match (fs.try-file-metadata path)
    [(ErrFsMetadata _) (Stale "no record")]
    [(OkFsMetadata metadata)
      (cond
        [(not (fs.file-kind-regular? (fs.metadata-kind metadata)))
          (Stale "record is not a regular file")]
        [(> (fs.metadata-size metadata) max-record-bytes)
          (Stale "record exceeds its byte limit")]
        [else
          (match (io.try-read-file path)
            [(ErrIoBytes _) (Stale "record cannot be read")]
            [(OkIoBytes bytes) (decode-record (byte_buf.to-array bytes))])])]))

;: Load the record at `path` under `key`.
(define (load [path : (& str)] [key : (& str)]) : LoadResult
  (match (load-any path)
    [(Stale why) (Stale why)]
    [(Loaded stored)
      (if (string.eq (& stored.key) key)
        (Loaded stored)
        (Stale "record key differs"))]))

;: The rejection text of the first file `profile` seals that no longer
;: matches its row, or "" when every one does.
(define (stale-file
  [profile : (& n.NativeToolchainProfile)]
  [bindings : (& rv.ToolchainRootBindings)]) : String
  (match (rv.revalidate
    bindings
    (& (rv.profile-seals profile))
    false
    rv.max-total-bytes)
    [(InventoryRejected why) (rv.rejection-text (& why))]
    [_ ""]))

;: Load the record at `path` under `key` while every file its profile seals
;: still matches its row: the reuse check every use repeats.
(define (load-revalidated [path : (& str)] [key : (& str)]) : LoadResult
  (match (load path key)
    [(Stale why) (Stale why)]
    [(Loaded stored)
      (let
        [stale : String (stale-file (& stored.profile) (& stored.bindings))]
        (if (string.eq (& stale) "")
          (Loaded stored)
          (Stale (cat.str-cat "sealed file changed: " stale))))]))

(define (stage-path [path : (& str)] [attempt : i64]) : String
  (cat.str-cat
    (string.copy path)
    ".stage."
    (string.int->string (fs.process-id))
    "."
    (string.int->string attempt)))

(define (write-stage [stage : (& str)] [data : (& bytes)]) : String
  (match (io.file-open stage (OpenWriteCreateNew))
    [(ErrIoFile why) (io.error-message why)]
    [(OkIoFile handle)
      (let
        [why : String
          (match (io.file-write (& handle) data)
            [(ErrIoUnit why) (io.error-message why)]
            [(OkIoUnit)
              (match (io.file-flush (& handle))
                [(ErrIoUnit why) (io.error-message why)]
                [(OkIoUnit) ""])])]
        (match (io.file-close handle)
          [(ErrIoUnit close-why)
            (if (string.eq (& why) "")
              (io.error-message close-why)
              why)]
          [(OkIoUnit) why]))]))

;: Remove the stages a killed writer left beside the entry at `path`. A
;: concurrent writer whose stage goes fails its rename and keeps no record.
(define (remove-stale-stages! [path : (& str)]) : unit
  (let
    [prefix : String (cat.str-cat (fs.basename path) ".stage.")]
    [dir : String (fs.dirname path)]
    (match (fs.try-read-dir (& dir))
      [(OkIoStringVector names)
        (for [i (iterator.range 0 (fs.string-vector-len (& names)))]
          (let
            [name : String (fs.string-vector-get (& names) i "")]
            (when
              (string.is-string-prefix-at (& name) (& prefix) 0)
              (let
                [_
                  (fs.try-remove-file-if-exists
                    (& (fs.path-join (& dir) (& name))))]
                unit))))]
      [_ unit])))

;: Whether the entry at `path` holds exactly `record`'s bytes.
(define (holds? [path : (& str)] [record : (& byte_buf.ByteBuf)]) : bool
  (match (fs.try-file-metadata path)
    [(ErrFsMetadata _) false]
    [(OkFsMetadata metadata)
      (and
        (fs.file-kind-regular? (fs.metadata-kind metadata))
        (= (fs.metadata-size metadata) (byte_buf.len record))
        (match (io.try-read-file path)
          [(ErrIoBytes _) false]
          [(OkIoBytes held)
            (all? [i (iterator.range 0 (byte_buf.len record))]
              (=
                (byte_buf.get (& held) i (cast 0 : u8))
                (byte_buf.get record i (cast 0 : u8))))]))]))

;: Publish a record at `path` (its directory must exist). The frame must
;: decode as a profile and re-encode byte-identically first; an entry that
;: already holds the same bytes is left untouched (`Unchanged`). Otherwise a
;: create-only stage, flushed and closed, is atomically renamed over it.
(defenum SaveResult
  (Saved)
  (Unchanged)
  (SaveFailed String))

(define (save!
  [path : (& str)]
  [key : (& str)]
  [frame : (& (__tl_dyn-array u8))]
  [bindings : (& rv.ToolchainRootBindings)]) : SaveResult
  (match (admit-frame key frame bindings)
    [(Rejected problem) (return (SaveFailed problem))]
    [(Admitted _ _) unit])
  (let
    [record : byte_buf.ByteBuf (encode-record key frame bindings)]
    (if (byte_buf.empty? (& record))
      (SaveFailed "cannot encode the record")
      (publish! path (& record)))))

;: Publish `record` at `path`: unchanged when it already holds those bytes,
;: else a create-only stage, flushed and closed, atomically renamed over it.
(define (publish! [path : (& str)] [record : (& byte_buf.ByteBuf)]) : SaveResult
  (let
    [why : String "cannot stage the record"]
    (when (holds? path record) (return (Unchanged)))
    (remove-stale-stages! path)
    (for [attempt (iterator.range 0 8)]
      (let
        [stage : String (stage-path path attempt)]
        (set! why (write-stage (& stage) (byte_buf.as-bytes record)))
        (when
          (string.eq (& why) "")
          (return
            (match (fs.try-atomic-replace (& stage) path)
              [(OkIoUnit) (Saved)]
              [(ErrIoUnit replace-why)
                (let
                  [_ (fs.try-remove-file-if-exists (& stage))]
                  (SaveFailed (io.error-message replace-why)))])))
        (let
          [_ (fs.try-remove-file-if-exists (& stage))]
          unit)))
    (SaveFailed why)))

;: Create `dir` and each missing ancestor; false when it is not a directory
;: afterwards. A symbolic link to a directory, as a relocated `~/.cache` is,
;: counts as one.
(define (ensure-dir [dir : (& str)]) : bool
  (let
    [parent : String (fs.dirname dir)]
    (unless
      (or
        (= (fs.file-kind-status dir) fs.fs-file-kind-directory-code)
        (string.eq (& parent) dir)
        (string.eq (& parent) ""))
      (when
        (ensure-dir (& parent))
        (let
          [_ (fs.try-mkdir-if-missing dir)]
          unit)))
    (= (fs.file-kind-status dir) fs.fs-file-kind-directory-code)))

(define (absolute? [path : (& str)]) : bool
  (and (> (string.string-length path) 0) (fs.path-absolute? path)))

;: The rebuildable entries' directory under the user cache root
;: (`$XDG_CACHE_HOME`, else `$HOME/.cache`; `%LOCALAPPDATA%` on Windows),
;: created on demand; "" when no absolute root exists or it cannot be made.
(define (cache-dir) : String
  (let
    [base : String
      (cfg
        windows
        (env.var-value "LOCALAPPDATA")
        (let
          [xdg : String (env.var-value "XDG_CACHE_HOME")]
          [home : String (env.var-value "HOME")]
          (cond
            [(absolute? (& xdg)) xdg]
            [(absolute? (& home)) (fs.path-join (& home) ".cache")]
            [else (string.copy "")])))]
    (if (absolute? (& base))
      (let
        [dir : String (fs.path-join (& base) "typelisp/toolchain-profiles/v1")]
        (if (ensure-dir (& dir))
          dir
          ""))
      "")))

;: The imported profiles' directory beside the machine-local user
;: configuration (`$XDG_CONFIG_HOME/typelisp`, else `$HOME/.config/typelisp`;
;: `%APPDATA%\typelisp` on Windows), created on demand when `create?`; ""
;: when no absolute root exists or it cannot be made.
(define (config-dir [create? : bool]) : String
  (let
    [config : String (user_config.user-config-path)]
    (if (string.eq (& config) "")
      ""
      (let
        [dir : String
          (fs.path-join (& (fs.dirname (& config))) "toolchain-profiles")]
        (if (or (not create?) (ensure-dir (& dir)))
          dir
          "")))))

;: The key of an explicitly imported profile: its id and output mode.
(define (import-key [profile-id : (& str)] [mode : (& str)]) : String
  (cat.str-cat
    (string.copy (& import-prefix))
    (string.copy profile-id)
    " mode "
    (string.copy mode)))

;: The entry path for `name` in `dir`: a hex SHA-256 of the name keeps any
;: host spelling out of the file name.
(define (entry-path [dir : (& str)] [name : (& str)] [suffix : (& str)]) : String
  (match (sha.digest (byte_buf.str-as-bytes name))
    [(Sha256FinalizeOk digest)
      (fs.path-join
        dir
        (&
          (cat.str-cat
            (sha.to-hex (& digest))
            "."
            (string.copy suffix)
            ".profile")))]
    [_ ""]))

;; Selection (#7368). One machine-local record per target names the stored
;; import builds use and pins the generation (record digest) it was selected
;; at, so a record replaced since (a reimport, or a crash between the record
;; and the selection) is refused rather than used: rerun `toolchain select`.
;: The mode an id names by its suffix and whether it is a Linux import;
;: mode "" when the id ends in no importer mode.
(defstruct IdMode
  (mode String)
  (linux? bool))

(define (id-mode [id : (& str)]) : IdMode
  (unless (core.id? id) (return (IdMode "" false)))
  (for [i (iterator.range 0 import_core.mode-count)]
    (let
      [mode (import_core.mode-key i)]
      (when (mode-suffix? id (& mode)) (return (IdMode mode true)))))
  (for [crt (iterator.range 0 4)]
    (for [output (iterator.range 0 wi.output-count)]
      (let
        [mode (wi.profile-mode crt output)]
        (when (mode-suffix? id (& mode)) (return (IdMode mode false))))))
  (IdMode "" false))

(define selection-magic : String
  "typelisp toolchain selection v1\n")

;: The selection record of Linux (`linux?`) or Windows builds in `dir`.
(define (selection-path [dir : (& str)] [linux? : bool]) : String
  (fs.path-join
    dir
    (if linux?
      "selected-linux.selection"
      "selected-windows.selection")))

(defenum SelectionRead
  (NoSelection)
  (Selected String String)
  (SelectionBad String))

(define (hex-digest? [text : (& str)]) : bool
  (and
    (= (string.string-length text) 64)
    (all? [i (iterator.range 0 64)]
      (let
        [c (string.string-ref text i)]
        (or (and (>= c '0') (<= c '9')) (and (>= c 'a') (<= c 'f')))))))

;: The selection in `dir` for Linux (`linux?`) or Windows builds: its id and
;: pinned generation. A record that is not exactly one v1 selection of an
;: id of that target is bad, never ignored.
(define (read-selection [dir : (& str)] [linux? : bool]) : SelectionRead
  (let
    [path : String (selection-path dir linux?)]
    (match (fs.try-file-metadata (& path))
      [(ErrFsMetadata _) (NoSelection)]
      [(OkFsMetadata metadata)
        (unless
          (and
            (fs.file-kind-regular? (fs.metadata-kind metadata))
            (<= (fs.metadata-size metadata) 4096))
          (return (SelectionBad "selection is not a small regular file")))
        (match (io.try-read-file (& path))
          [(ErrIoBytes _) (SelectionBad "selection cannot be read")]
          [(OkIoBytes bytes)
            (let
              [text : String
                (byte_buf.bytes-to-string (byte_buf.as-bytes (& bytes)))]
              [head : i64 (string.string-length (& selection-magic))]
              [length : i64 (string.string-length (& text))]
              (unless
                (string.is-string-prefix-at (& text) (& selection-magic) 0)
                (return (SelectionBad "selection version differs")))
              (let
                [id-end : i64 (string.index-of-byte (& text) head 10)]
                [generation-end : i64
                  (if (< id-end 0)
                    -1
                    (string.index-of-byte (& text) (+ id-end 1) 10))]
                (unless
                  (= generation-end (- length 1))
                  (return (SelectionBad "selection is malformed")))
                (let
                  [id : String (string.substring (& text) head (- id-end head))]
                  [generation : String
                    (string.substring
                      (& text)
                      (+ id-end 1)
                      (- generation-end (+ id-end 1)))]
                  [mode : IdMode (id-mode (& id))]
                  (cond
                    [(or
                        (string.eq (& mode.mode) "")
                        (!= mode.linux? linux?)
                        (not (hex-digest? (& generation))))
                      (SelectionBad "selection is malformed")]
                    [else (Selected id generation)]))))])])))

;: Select `stored` for builds of its target in `dir`, pinning its generation.
(define (select! [dir : (& str)] [stored : (& StoredProfile)]) : SaveResult
  (publish!
    (&
      (selection-path
        dir
        (match stored.profile.target
          [(n.LinuxX86_64) true]
          [_ false])))
    (&
      (byte_buf.from-string
        (cat.str-cat
          (string.copy (& selection-magic))
          (string.copy (& stored.profile.id))
          "\n"
          (string.copy (& stored.generation))
          "\n")))))

;: Remove the selection of Linux (`linux?`) or Windows builds in `dir`.
(define (clear-selection! [dir : (& str)] [linux? : bool]) : bool
  (match (fs.try-remove-file-if-exists (& (selection-path dir linux?)))
    [(OkIoUnit) true]
    [_ false]))

;: The record of the stored import `id` in `dir`, at `generation` when that
;: is not "". Revalidating its files is the caller's next step.
(define (load-selected [dir : (& str)] [id : (& str)] [generation : (& str)]) : LoadResult
  (let
    [mode : IdMode (id-mode id)]
    (when
      (string.eq (& mode.mode) "")
      (return (Stale "not a stored profile id (it must end in an import mode)")))
    (when
      (string.eq dir "")
      (return (Stale "no configuration root holds stored profiles")))
    (match (load
      (& (entry-path dir id (& mode.mode)))
      (& (import-key id (& mode.mode))))
      [(Stale why)
        (Stale
          (if (string.eq (& why) "no record")
            "no stored profile has this id (see toolchain show)"
            why))]
      [(Loaded stored)
        (if (or
          (string.eq generation "")
          (string.eq (& stored.generation) generation))
          (Loaded stored)
          (Stale
            "the stored record was replaced after it was selected; rerun toolchain select"))])))