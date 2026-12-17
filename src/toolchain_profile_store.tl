;# Persisted sealed toolchain profiles (#11469, #7368) as immutable
;# generations. A generation is the directory `generations/<G>` holding two
;# versioned records: `profile`, one admitted profile's canonical frame, and
;# `bindings`, the machine-local host paths of its logical roots under a
;# caller-defined key text with the profile record's SHA-256. `<G>` is the hex
;# SHA-256 trailer of the bindings record, so it fixes both. An entry's head
;# file `<sha(name)>.<suffix>.head` names its current generation; a target's
;# selection file names a stored id and the generation it pins.
;#
;# Writers (`save!`, `select!`, `clear-selection!`) hold one stable advisory
;# lock, `store.lock`, for the whole commit. A new generation is written in a
;# unique create-only stage directory, each file flushed, closed and read back,
;# then renamed to its final name in one step. The head or selection is a
;# create-only stage file, flushed, closed and read back, atomically renamed
;# over the old one. A writer whose entry no longer has the head its caller
;# observed reports a conflict and changes nothing; a save of the bytes
;# already stored writes nothing at all, so their mtimes stay. A failed commit
;# removes exactly the stages and generation it created.
;#
;# Recovery runs in every writer under the lock and never in a reader. Before
;# the commit every stage name is removed: only a killed writer leaves one.
;# After it, every generation that no valid head or selection names is
;# removed; a record or listing that cannot be read skips that pass, since it
;# may name one. A head, selection or generation of an unknown version, or one
;# whose digests disagree, is never migrated or repaired: readers refuse it
;# (reimport or reselect), recovery cannot follow it, and a writer replaces it
;# only by committing that same entry. No recovery step runs a tool, discovers
;# a toolchain or picks another generation. Names outside this layout are left
;# untouched.
;#
;# Readers take no lock: they get one complete generation or a refusal, never
;# a mixed pair. A generation removed after its head was read is retried once
;# from the head. Removal takes `bindings` before `profile`, so a profile
;# missing once its bindings are gone is such a removal, not damage. Loading never runs a tool: every use of a loaded profile
;# still revalidates each sealed file (`toolchain_profile_revalidate`).
;#
;# Limitation: only the driver's own bytes and the sealed files are checked.
;# While those are unchanged, a toolchain installed later that the driver would
;# now prefer (a newer GCC for Clang), or a wrapper driver pointed at another
;# compiler, goes unnoticed. Deleting the entry forces rediscovery.
;#
;# Records v2, little-endian, each ending in the SHA-256 of everything before
;# it (every text and the frame a u32 length and its bytes). Profile: the
;# 8-byte magic `TLTCPROF`, u32 version 2 and the frame. Bindings: the magic
;# `TLTCBIND`, u32 version 2, u32 bindings version, the key text, the profile
;# record's 32-byte digest, a u32 root count and each root's id and host path.
;# Head: `typelisp toolchain head v2`, then the generation, each line ending
;# in a newline.
(import native_link_manifest_types as n)
(import native_link_manifest_core as core)
(import native_link_manifest_profile_codec as profile_codec)
(import toolchain_profile_admit as admit)
(import toolchain_profile_host as host)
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
(import stdlib.vector)
(import (vector.vector String) as svec)

(define store-version : u32
  (cast 2 : u32))
(define profile-magic : String
  "TLTCPROF")
(define bindings-magic : String
  "TLTCBIND")
(define head-magic : String
  "typelisp toolchain head v2\n")

;: Largest record a reader accepts.
(define max-record-bytes : i64
  16777216)

;: Only an explicit import carries a checked mode. The driver cache uses
;: its own keys and has no import mode. `generation` names the generation the
;: profile and bindings were read from: a selection pins it.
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

;: `buf` followed by the SHA-256 of its bytes; empty when hashing fails.
(define (sealed [buf : byte_buf.ByteBuf]) : byte_buf.ByteBuf
  (match (sha.digest (byte_buf.as-bytes (& buf)))
    [(Sha256FinalizeOk digest)
      (let
        [out : byte_buf.ByteBuf buf]
        [sum : (Array u8 32) (sha.digest-bytes (& digest))]
        (for [i (iterator.range 0 32)]
          (set! out (byte_buf.push out (array-ref sum i))))
        out)]
    [_ (byte_buf.new)]))

;: The profile record of `frame`.
(define (encode-profile [frame : (& (__tl_dyn-array u8))]) : byte_buf.ByteBuf
  (let
    [buf : byte_buf.ByteBuf
      (byte_buf.from-string (string.copy (& profile-magic)))]
    [frame-buf : byte_buf.ByteBuf (byte_buf.from-array (copy-array frame))]
    (set! buf (put-u32 buf store-version))
    (set! buf (put-bytes buf (byte_buf.as-bytes (& frame-buf))))
    (sealed buf)))

;: The bindings record of `bindings` under `key` for the profile record
;: `profile`: its generation is this record's trailer.
(define (encode-bindings
  [key : (& str)]
  [profile : (& byte_buf.ByteBuf)]
  [bindings : (& b rv.ToolchainRootBindings)]) : byte_buf.ByteBuf
  (let
    [buf : byte_buf.ByteBuf
      (byte_buf.from-string (string.copy (& bindings-magic)))]
    [length : i64 (byte_buf.len profile)]
    (set! buf (put-u32 buf store-version))
    (set! buf (put-u32 buf bindings.version))
    (set! buf (put-text buf key))
    (set!
      buf
      (put-bytes
        buf
        (byte_buf.bytes-slice-view (byte_buf.as-bytes profile) (- length 32) 32)))
    (set! buf (put-u32 buf (cast (array-length bindings.roots) : u32)))
    (for [i (iterator.range 0 (array-length bindings.roots))]
      (let
        [root : (& b n.NativeRootBinding) (& (array-ref bindings.roots i))]
        (set! buf (put-text buf (& root.root-id)))
        (set! buf (put-text buf (& root.host-path)))))
    (sealed buf)))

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
;; Record decoding.
(defenum Record
  (RecordOk Cursor)
  (RecordBad String))

;: A cursor past the magic and version of the checked record `data`.
(define (open-record [data : (__tl_dyn-array u8)] [record-magic : (& str)]) : Record
  (let
    [length : i64 (array-length data)]
    (when (< length (+ 12 32)) (return (RecordBad "record is truncated")))
    (for [i (iterator.range 0 8)]
      (when
        (!=
          (cast (array-ref data i) : i64)
          (cast (string.string-ref record-magic i) : i64))
        (return (RecordBad "record magic differs"))))
    (when
      (not (trailer-ok? (& data)))
      (return (RecordBad "record digest differs")))
    (let
      [c : Cursor (Cursor data (- length 32) 8)]
      (if (= (get-u32 (&mut c)) (cast store-version : i64))
        (RecordOk c)
        (RecordBad "record version differs; reimport the toolchain")))))

(defenum FileRead
  (FileBytes (__tl_dyn-array u8))
  (FileMissing)
  (FileBad String)
  (FileFailed String))

;: The bytes of the regular file `path` of at most `limit` bytes. `FileBad`
;: is a file that is no such record; `FileFailed` an I/O failure, which says
;: nothing about what the file holds.
(define (read-small [path : (& str)] [limit : i64]) : FileRead
  (match (fs.try-file-metadata-no-follow path)
    [(ErrFsMetadata error)
      (if (io.error-not-found? error)
        (FileMissing)
        (FileFailed "record cannot be inspected"))]
    [(OkFsMetadata metadata)
      (cond
        [(not (fs.file-kind-regular? (fs.metadata-kind metadata)))
          (FileBad "record is not a regular file")]
        [(> (fs.metadata-size metadata) limit)
          (FileBad "record exceeds its byte limit")]
        [else
          (match (io.try-read-file path)
            [(ErrIoBytes error)
              (if (io.error-not-found? error)
                (FileMissing)
                (FileFailed "record cannot be read"))]
            [(OkIoBytes bytes) (FileBytes (byte_buf.to-array bytes))])])]))

(define (generations-dir [dir : (& str)]) : String
  (fs.path-join dir "generations"))

(define (generation-dir [dir : (& str)] [generation : (& str)]) : String
  (fs.path-join (& (generations-dir dir)) generation))

(define missing-generation : String
  "the stored generation is gone; rerun toolchain select or reimport")

;: The generation `generation` in `dir` under `key` (any key when ""): both
;: records checked against each other and the name, and the frame admitted.
(define (load-generation [dir : (& str)] [generation : (& str)] [key : (& str)]) : LoadResult
  (unless
    (hex-digest? generation)
    (return (Stale "generation name is malformed")))
  (let
    [path : String (generation-dir dir generation)]
    (match (read-small (& (fs.path-join (& path) "bindings")) max-record-bytes)
      [(FileMissing) (Stale (string.copy (& missing-generation)))]
      [(or (FileBad why) (FileFailed why)) (Stale why)]
      [(FileBytes data)
        (match (open-record data (& bindings-magic))
          [(RecordBad why) (Stale (cat.str-cat "bindings " why))]
          [(RecordOk opened)
            (let
              [c : Cursor opened]
              (unless
                (string.eq (& (trailer-hex (& c.data))) generation)
                (return (Stale "bindings belong to another generation")))
              (when
                (!= (get-u32 (&mut c)) (cast rv.bindings-version : i64))
                (return
                  (Stale "bindings version differs; reimport the toolchain")))
              (let
                [stored-key : String (get-text (&mut c))]
                [digest : (__tl_dyn-array u8) (get-bytes (&mut c))]
                [count : i64 (get-u32 (&mut c))]
                (when
                  (or
                    (< c.at 0)
                    (!= (array-length digest) 32)
                    (> count rv.max-rows))
                  (return (Stale "bindings record is malformed")))
                (let
                  [roots : (__tl_dyn-array n.NativeRootBinding)
                    (__tl_make-array n.NativeRootBinding count)]
                  (for [i (iterator.range 0 count)]
                    (let
                      [id : String (get-text (&mut c))]
                      [host-path : String (get-text (&mut c))]
                      (set!
                        (array-ref roots i)
                        (n.NativeRootBinding id host-path))))
                  (when
                    (!= c.at c.end)
                    (return (Stale "bindings record is malformed")))
                  (when
                    (and
                      (not (string.eq key ""))
                      (not (string.eq (& stored-key) key)))
                    (return (Stale "record key differs")))
                  (load-profile
                    (& path)
                    stored-key
                    (& digest)
                    (rv.ToolchainRootBindings rv.bindings-version roots)
                    generation))))])])))

(define (load-profile
  [path : (& str)]
  [key : String]
  [digest : (& (__tl_dyn-array u8))]
  [bindings : rv.ToolchainRootBindings]
  [generation : (& str)]) : LoadResult
  (match (read-small (& (fs.path-join path "profile")) max-record-bytes)
    [(FileMissing)
      ;; Removal takes the bindings first: with them gone too, this is the
      ;; generation removed after its bindings were read.
      (Stale
        (match (read-small (& (fs.path-join path "bindings")) max-record-bytes)
          [(FileMissing) (string.copy (& missing-generation))]
          [_ (string.copy "the generation has no profile record")]))]
    [(or (FileBad why) (FileFailed why)) (Stale why)]
    [(FileBytes data)
      (match (open-record data (& profile-magic))
        [(RecordBad why) (Stale (cat.str-cat "profile " why))]
        [(RecordOk opened)
          (let
            [c : Cursor opened]
            [frame : (__tl_dyn-array u8) (get-bytes (&mut c))]
            (when
              (!= c.at c.end)
              (return (Stale "profile record is malformed")))
            (unless
              (all? [i (iterator.range 0 32)]
                (= (array-ref c.data (+ c.end i)) (array-ref digest i)))
              (return (Stale "profile belongs to another generation")))
            (match (admit-frame (& key) (& frame) (& bindings))
              [(Rejected why) (Stale why)]
              [(Admitted profile mode)
                (Loaded
                  (StoredProfile
                    key
                    mode
                    profile
                    frame
                    bindings
                    (string.copy generation)))]))])]))

;; Heads.
;: The head file of the entry `name` with `suffix` in `dir`: a hex SHA-256
;: of the name keeps any host spelling out of the file name.
(define (head-path [dir : (& str)] [name : (& str)] [suffix : (& str)]) : String
  (match (sha.digest (byte_buf.str-as-bytes name))
    [(Sha256FinalizeOk digest)
      (fs.path-join
        dir
        (&
          (cat.str-cat (sha.to-hex (& digest)) "." (string.copy suffix) ".head")))]
    [_ ""]))

(defenum HeadRead
  (NoHead)
  (Head String)
  (HeadBad String))

;: The text of a small record file: `magic` and then exactly `lines`
;: newline-ended lines, as one string without the magic; "" when the file is
;: something else.
(define (small-lines
  [data : (& (__tl_dyn-array u8))]
  [text-magic : (& str)]
  [lines : i64]) : String
  (let
    [buf : byte_buf.ByteBuf (byte_buf.from-array (copy-array data))]
    [text : String (byte_buf.bytes-to-string (byte_buf.as-bytes (& buf)))]
    [head : i64 (string.string-length text-magic)]
    [length : i64 (string.string-length (& text))]
    [at : i64 head]
    (unless (string.is-string-prefix-at (& text) text-magic 0) (return ""))
    (for [_ (iterator.range 0 lines)]
      (let
        [end : i64 (string.index-of-byte (& text) at 10)]
        (when (< end at) (return ""))
        (set! at (+ end 1))))
    (if (= at length)
      (string.substring (& text) head (- length head))
      "")))

;: The head file at `path`: its generation, or why it names none.
(define (read-head [path : (& str)]) : HeadRead
  (match (read-small path 4096)
    [(FileMissing) (NoHead)]
    [(or (FileBad why) (FileFailed why)) (HeadBad why)]
    [(FileBytes data) (head-of (& data))]))

;: The generation the head file bytes `data` name, or why they name none.
(define (head-of [data : (& (__tl_dyn-array u8))]) : HeadRead
  (let
    [body : String (small-lines data (& head-magic) 1)]
    [length : i64 (string.string-length (& body))]
    [generation : String
      (if (> length 0)
        (string.substring (& body) 0 (- length 1))
        "")]
    (if (hex-digest? (& generation))
      (Head generation)
      (HeadBad "head version differs or is malformed; reimport the toolchain"))))

;: What a writer compares its caller's observation with: the generation the
;: entry's head names, "" for no head, or "?" for an unreadable one.
(define (observe-head [dir : (& str)] [name : (& str)] [suffix : (& str)]) : String
  (head-observation (& (head-path dir name suffix))))

(define (head-observation [path : (& str)]) : String
  (match (read-head path)
    [(NoHead) (string.copy "")]
    [(Head generation) generation]
    [(HeadBad _) (string.copy "?")]))

;: The heads of every entry in `dir`, by file name, observed at once before
;: a long import, so its commits refuse entries changed meanwhile.
(defstruct Observed
  (names svec.Vec)
  (heads svec.Vec))

(define (observe [dir : (& str)]) : Observed
  (let
    [names : svec.Vec (svec.new)]
    [heads : svec.Vec (svec.new)]
    (unless
      (string.eq dir "")
      (match (fs.try-read-dir dir)
        [(OkIoStringVector entries)
          (for [i (iterator.range 0 (fs.string-vector-len (& entries)))]
            (let
              [name : String (fs.string-vector-get (& entries) i "")]
              (when
                (has-suffix? (& name) ".head")
                (svec.push-ref!
                  (&mut heads)
                  (head-observation (& (fs.path-join dir (& name)))))
                (svec.push-ref! (&mut names) name))))]
        [_ unit]))
    (Observed names heads)))

;: The observed head of the entry `name` with `suffix` in `dir`.
(define (observed-head
  [observed : (& Observed)]
  [dir : (& str)]
  [name : (& str)]
  [suffix : (& str)]) : String
  (let
    [file : String (fs.basename (& (head-path dir name suffix)))]
    (for [i (iterator.range 0 (svec.len (& observed.names)))]
      (when
        (string.eq (& (svec.get (& observed.names) i "")) (& file))
        (return (svec.get (& observed.heads) i ""))))
    (string.copy "")))

(define (has-suffix? [name : (& str)] [suffix : (& str)]) : bool
  (let
    [start : i64 (- (string.string-length name) (string.string-length suffix))]
    (and (>= start 0) (string.is-string-prefix-at name suffix start))))

;: The current generation of the entry `name` with `suffix` in `dir` under
;: `key` (any key when "").
(define (load
  [dir : (& str)]
  [name : (& str)]
  [suffix : (& str)]
  [key : (& str)]) : LoadResult
  (load-head dir (& (head-path dir name suffix)) key))

;: The generation the head file at `path` in `dir` names. One removed after
;: the head was read is retried once from the head.
(define (load-head [dir : (& str)] [path : (& str)] [key : (& str)]) : LoadResult
  (for [attempt (iterator.range 0 2)]
    (match (read-head path)
      [(NoHead) (return (Stale "no record"))]
      [(HeadBad why) (return (Stale why))]
      [(Head generation)
        (match (load-generation dir (& generation) key)
          [(Loaded stored) (return (Loaded stored))]
          [(Stale why)
            (unless
              (and (= attempt 0) (string.eq (& why) (& missing-generation)))
              (return (Stale why)))])]))
  (Stale (string.copy (& missing-generation))))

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

;: The host path of `relative` beneath the root `root-id` is bound to in
;: `roots`; "" when it is unbound.
(define (bound-path
  [roots : (& r (__tl_dyn-array n.NativeRootBinding))]
  [root-id : (& str)]
  [relative : (& str)]) : String
  (for [i (iterator.range 0 (array-length roots))]
    (let
      [root : (& r n.NativeRootBinding) (& (array-ref (deref roots) i))]
      (when
        (string.eq (& root.root-id) root-id)
        (return (host.child (& root.host-path) relative)))))
  "")

;; Writers.
;: The hex SHA-256 trailer of the encoded record `buf`.
(define (buf-trailer-hex [buf : (& byte_buf.ByteBuf)]) : String
  (let
    [octets : (Array u8 32) (make-array u8 32)]
    [body : i64 (- (byte_buf.len buf) 32)]
    (for [i (iterator.range 0 32)]
      (set! (array-ref octets i) (byte_buf.get buf (+ body i) (cast 0 : u8))))
    (sha.to-hex (& (sha.Sha256Digest octets)))))

;: Test-only fault injection: the `step`th fault point fails, or with
;: `abandon?` stops as a killed writer would (lock released, nothing cleaned).
;: Production passes `no-faults`; nothing reads it from the environment.
(defstruct Faults
  (step i64)
  (abandon? bool))

(define (no-faults) : Faults
  (Faults -1 false))

(defstruct Txn
  (faults Faults)
  (at i64)
  (abandoned bool)
  (stages i64))

;: Fault point `label`: "" to go on, else the injected failure.
(define (point! [txn : (&mut Txn)] [label : (& str)]) : String
  (let
    [at : i64 txn.at]
    (set! txn.at (+ at 1))
    (if (= at txn.faults.step)
      (begin
        (set! txn.abandoned txn.faults.abandon?)
        (cat.str-cat
          (if txn.faults.abandon?
            "abandoned at "
            "injected failure at ")
          (string.copy label)))
      "")))

(defenum SaveResult
  (Saved)
  (Unchanged)
  (Conflict String)
  (SaveFailed String))

(define stage-infix : String
  ".stage-")

;: A stage name unique to this writer.
(define (stage-name [txn : (&mut Txn)] [base : (& str)]) : String
  (set! txn.stages (+ txn.stages 1))
  (cat.str-cat
    (string.copy base)
    (string.copy (& stage-infix))
    (string.int->string (fs.process-id))
    "-"
    (string.int->string txn.stages)))

;: Whether `path` is a regular file holding exactly `data`.
(define (holds? [path : (& str)] [data : (& byte_buf.ByteBuf)]) : bool
  (match (read-small path max-record-bytes)
    [(FileBytes held)
      (and
        (= (array-length held) (byte_buf.len data))
        (all? [i (iterator.range 0 (array-length held))]
          (= (array-ref held i) (byte_buf.get data i (cast 0 : u8)))))]
    [_ false]))

;: Write `data` to the new file `path`, flushed, closed and read back: "" or
;: why not. The caller removes the file on failure.
(define (write-new!
  [txn : (&mut Txn)]
  [path : (& str)]
  [data : (& byte_buf.ByteBuf)]) : String
  (let
    [why : String (point! txn "stage create")]
    (unless (string.eq (& why) "") (return why))
    (match (io.file-open path (OpenWriteCreateNew))
      [(ErrIoFile error) (io.error-message error)]
      [(OkIoFile handle)
        (set! why (point! txn "stage write"))
        (when
          (string.eq (& why) "")
          (match (io.file-write (& handle) (byte_buf.as-bytes data))
            [(ErrIoUnit error) (set! why (io.error-message error))]
            [(OkIoUnit) (set! why (point! txn "stage flush"))]))
        (when
          (string.eq (& why) "")
          (match (io.file-flush (& handle))
            [(ErrIoUnit error) (set! why (io.error-message error))]
            [(OkIoUnit) (set! why (point! txn "stage close"))]))
        (match (io.file-close handle)
          [(ErrIoUnit error)
            (when (string.eq (& why) "") (set! why (io.error-message error)))]
          [(OkIoUnit) unit])
        (when (string.eq (& why) "") (set! why (point! txn "stage verify")))
        (when
          (and (string.eq (& why) "") (not (holds? path data)))
          (set! why (cat.str-cat "staged bytes differ: " (string.copy path))))
        why])))

(define (remove-file! [path : (& str)]) : bool
  (match (fs.try-remove-file-if-exists path)
    [(OkIoUnit) true]
    [(ErrIoUnit _) false]))

;: Remove the generation or stage directory `path`: its bindings, then its
;: profile, then the directory, which fails when anything else is inside. A
;: reader that finds a profile missing knows from the missing bindings that
;: the generation was removed, so no profile goes while its bindings stay.
(define (remove-generation! [path : (& str)]) : bool
  (and
    (remove-file! (& (fs.path-join path "bindings")))
    (remove-file! (& (fs.path-join path "profile")))
    (match (fs.try-remove-dir-if-exists path)
      [(OkIoUnit) true]
      [(ErrIoUnit _) false])))

;: Whether the generation directory `path` holds exactly these records.
(define (generation-holds?
  [path : (& str)]
  [profile : (& byte_buf.ByteBuf)]
  [bindings : (& byte_buf.ByteBuf)]) : bool
  (and
    (holds? (& (fs.path-join path "profile")) profile)
    (holds? (& (fs.path-join path "bindings")) bindings)))

;: Publish the generation `generation` of `dir` from a stage directory: ""
;: or why not. On failure nothing it created remains, unless abandoned.
(define (publish-generation!
  [txn : (&mut Txn)]
  [dir : (& str)]
  [generation : (& str)]
  [profile : (& byte_buf.ByteBuf)]
  [bindings : (& byte_buf.ByteBuf)]) : String
  (let
    [parent : String (generations-dir dir)]
    [final : String (generation-dir dir generation)]
    [stage : String (fs.path-join (& parent) (& (stage-name txn "")))]
    [why : String (point! txn "generation stage")]
    (unless (string.eq (& why) "") (return why))
    (unless
      (ensure-dir (& parent))
      (return (cat.str-cat "cannot create " (string.copy (& parent)))))
    (match (fs.try-mkdir (& stage))
      [(ErrIoUnit error) (return (io.error-message error))]
      [(OkIoUnit) unit])
    (set! why (write-new! txn (& (fs.path-join (& stage) "profile")) profile))
    (when
      (string.eq (& why) "")
      (set!
        why
        (write-new! txn (& (fs.path-join (& stage) "bindings")) bindings)))
    (when (string.eq (& why) "") (set! why (point! txn "generation rename")))
    ;; A damaged generation of this name is no one's: replace it whole.
    (when
      (and (string.eq (& why) "") (not (remove-generation! (& final))))
      (set!
        why
        (cat.str-cat
          "cannot remove the damaged generation "
          (string.copy (& final)))))
    (when
      (string.eq (& why) "")
      (match (fs.try-rename (& stage) (& final))
        [(ErrIoUnit error) (set! why (io.error-message error))]
        [(OkIoUnit) unit]))
    (when
      (not (or (string.eq (& why) "") txn.abandoned))
      (let
        [_ (remove-generation! (& stage))]
        unit))
    why))

;: Atomically replace the file `path` with `data` from a stage beside it: ""
;: or why not. On failure the stage is gone, unless abandoned.
(define (replace-file!
  [txn : (&mut Txn)]
  [path : (& str)]
  [data : (& byte_buf.ByteBuf)]) : String
  (let
    [stage : String (stage-name txn path)]
    [why : String (write-new! txn (& stage) data)]
    (when (string.eq (& why) "") (set! why (point! txn "rename")))
    (when
      (string.eq (& why) "")
      (match (fs.try-atomic-replace (& stage) path)
        [(ErrIoUnit error) (set! why (io.error-message error))]
        [(OkIoUnit) unit]))
    (when
      (not (or (string.eq (& why) "") txn.abandoned))
      (let
        [_ (remove-file! (& stage))]
        unit))
    why))

(defenum Locked
  (Held fs.FsFileLock)
  (LockBusy)
  (LockFailed String))

(define (lock-path [dir : (& str)]) : String
  (fs.path-join dir "store.lock"))

;: Take the store's one writer lock, waiting for it when `wait?`.
(define (lock! [dir : (& str)] [wait? : bool]) : Locked
  (let
    [path : String (lock-path dir)]
    (if wait?
      (match (fs.file-lock-acquire (& path))
        [(OkFsFileLock lock) (Held lock)]
        [(ErrFsFileLock error) (LockFailed (io.error-message error))])
      (match (fs.file-lock-try-acquire (& path))
        [(LockedFsFileTryLock lock) (Held lock)]
        [(BusyFsFileTryLock) (LockBusy)]
        [(ErrFsFileTryLock error) (LockFailed (io.error-message error))]))))

(define (unlock! [lock : fs.FsFileLock]) : unit
  (let
    [_ (fs.file-lock-release lock)]
    unit))

;: Whether `name` is a stage of a head or selection file.
(define (file-stage? [name : (& str)]) : bool
  (any? [i (iterator.range 0 (string.string-length name))]
    (and
      (string.is-string-prefix-at name (& stage-infix) i)
      (let
        [base : String (string.substring name 0 i)]
        (or (has-suffix? (& base) ".head") (has-suffix? (& base) ".selection"))))))

(define (names-in [dir : (& str)]) : (__tl_dyn-array String)
  (match (fs.try-read-dir dir)
    [(OkIoStringVector entries) (entry-names (& entries))]
    [_ (__tl_make-array String 0)]))

(define (entry-names [entries : (& fs.FsStringVector)]) : (__tl_dyn-array
    String)
  (let
    [count : i64 (fs.string-vector-len entries)]
    [out : (__tl_dyn-array String) (__tl_make-array String count)]
    (for [i (iterator.range 0 count)]
      (set! (array-ref out i) (fs.string-vector-get entries i "")))
    out))

;: Remove every stage in `dir`: under the lock, each is a killed writer's.
(define (remove-stages! [dir : (& str)]) : unit
  (let
    [parent : String (generations-dir dir)]
    [files : (__tl_dyn-array String) (names-in dir)]
    [stages : (__tl_dyn-array String) (names-in (& parent))]
    (for [name (& files)]
      (when
        (file-stage? name)
        (let
          [_ (remove-file! (& (fs.path-join dir name)))]
          unit)))
    (for [name (& stages)]
      (when
        (string.is-string-prefix-at name (& stage-infix) 0)
        (let
          [_ (remove-generation! (& (fs.path-join (& parent) name)))]
          unit)))))

;: Remove every generation no valid head or selection in `dir` names. Only
;: a record that is no valid one names none: a head or selection that cannot
;: be read, or a store that cannot be listed, may name any, so that pass
;: removes nothing.
(define (collect! [dir : (& str)]) : unit
  (let
    [live : svec.Vec (svec.new)]
    [parent : String (generations-dir dir)]
    [files : (__tl_dyn-array String)
      (match (fs.try-read-dir dir)
        [(OkIoStringVector entries) (entry-names (& entries))]
        [(ErrIoStringVector _) (return unit)])]
    [generations : (__tl_dyn-array String) (names-in (& parent))]
    (for [name (& files)]
      (when
        (has-suffix? name ".head")
        (match (read-small (& (fs.path-join dir name)) 4096)
          [(FileFailed _) (return unit)]
          [(FileBytes data)
            (match (head-of (& data))
              [(Head generation) (svec.push-ref! (&mut live) generation)]
              [_ unit])]
          [_ unit])))
    (for [i (iterator.range 0 2)]
      (match (read-small (& (selection-path dir (= i 0))) 4096)
        [(FileFailed _) (return unit)]
        [(FileBytes data)
          (match (selection-of (& data) (= i 0))
            [(Selected _ generation) (svec.push-ref! (&mut live) generation)]
            [_ unit])]
        [_ unit]))
    (for [name (& generations)]
      (when
        (and
          (hex-digest? name)
          (not
            (any? [i (iterator.range 0 (svec.len (& live)))]
              (string.eq (& (svec.get (& live) i "")) name))))
        (let
          [_ (remove-generation! (& (fs.path-join (& parent) name)))]
          unit)))))

;: Store `frame` and `bindings` as the current generation of the entry
;: `name` with `suffix` in `dir` under `key`. The frame must decode as a
;: profile and re-encode byte-identically first. `expected` is the head the
;: caller observed (`observe-head`); another head is a conflict. A store
;: already holding these bytes is left untouched (`Unchanged`). Without
;: `wait?` a busy lock skips the save. `dir` must exist.
(define (save!
  [dir : (& str)]
  [name : (& str)]
  [suffix : (& str)]
  [key : (& str)]
  [frame : (& (__tl_dyn-array u8))]
  [bindings : (& rv.ToolchainRootBindings)]
  [expected : (& str)]
  [wait? : bool]
  [faults : Faults]) : SaveResult
  (match (admit-frame key frame bindings)
    [(Rejected problem) (return (SaveFailed problem))]
    [(Admitted _ _) unit])
  (let
    [profile : byte_buf.ByteBuf (encode-profile frame)]
    [record : byte_buf.ByteBuf
      (if (byte_buf.empty? (& profile))
        (byte_buf.new)
        (encode-bindings key (& profile) bindings))]
    [head : String (head-path dir name suffix)]
    (when
      (or (byte_buf.empty? (& record)) (string.eq (& head) ""))
      (return (SaveFailed "cannot encode the record")))
    (let
      [generation : String (buf-trailer-hex (& record))]
      (match (lock! dir wait?)
        [(LockBusy) (SaveFailed "the profile store is busy")]
        [(LockFailed why)
          (SaveFailed (cat.str-cat "cannot lock the profile store: " why))]
        [(Held lock)
          (let
            [txn : Txn (Txn faults 0 false 0)]
            [result : SaveResult
              (commit!
                (&mut txn)
                dir
                (& head)
                (& generation)
                (& profile)
                (& record)
                expected)]
            (unlock! lock)
            result)]))))

(define (commit!
  [txn : (&mut Txn)]
  [dir : (& str)]
  [head : (& str)]
  [generation : (& str)]
  [profile : (& byte_buf.ByteBuf)]
  [record : (& byte_buf.ByteBuf)]
  [expected : (& str)]) : SaveResult
  (remove-stages! dir)
  (let
    [current : String (head-observation head)]
    [final : String (generation-dir dir generation)]
    [published? : bool (generation-holds? (& final) profile record)]
    (unless
      (string.eq (& current) expected)
      (return
        (Conflict "the stored profile changed during this import; rerun it")))
    (when
      (and published? (string.eq (& current) generation))
      (return (Unchanged)))
    (let
      [why : String
        (if published?
          ""
          (publish-generation! txn dir generation profile record))]
      (when
        (string.eq (& why) "")
        (set!
          why
          (replace-file!
            txn
            head
            (&
              (byte_buf.from-string
                (cat.str-cat
                  (string.copy (& head-magic))
                  (string.copy generation)
                  "\n"))))))
      (if (string.eq (& why) "")
        (finish! txn dir)
        (begin
          ;; The generation this commit published is no one's yet.
          (when
            (not (or published? txn.abandoned))
            (let
              [_ (remove-generation! (& final))]
              unit))
          (SaveFailed why))))))

;: After a commit: remove the generations it left unnamed. The commit stands
;: whether or not this runs: the next writer collects what is left.
(define (finish! [txn : (&mut Txn)] [dir : (& str)]) : SaveResult
  (let
    [why : String (point! txn "collect")]
    (cond
      [txn.abandoned (SaveFailed why)]
      [(string.eq (& why) "")
        (collect! dir)
        (Saved)]
      [else (Saved)])))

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
        [dir : String (fs.path-join (& base) "typelisp/toolchain-profiles/v2")]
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
  "typelisp toolchain selection v2\n")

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
;: pinned generation. A record that is not exactly one v2 selection of an
;: id of that target is bad, never ignored.
(define (read-selection [dir : (& str)] [linux? : bool]) : SelectionRead
  (match (read-small (& (selection-path dir linux?)) 4096)
    [(FileMissing) (NoSelection)]
    [(FileBad _) (SelectionBad "selection is not a small regular file")]
    [(FileFailed _) (SelectionBad "selection cannot be read")]
    [(FileBytes data) (selection-of (& data) linux?)]))

;: The selection the record bytes `data` hold for Linux (`linux?`) or
;: Windows builds.
(define (selection-of [data : (& (__tl_dyn-array u8))] [linux? : bool]) : SelectionRead
  (let
    [body : String (small-lines data (& selection-magic) 2)]
    [id-end : i64 (string.index-of-byte (& body) 0 10)]
    (when
      (string.eq (& body) "")
      (return (SelectionBad "selection version differs or is malformed")))
    (let
      [id : String (string.substring (& body) 0 id-end)]
      [generation : String
        (string.substring
          (& body)
          (+ id-end 1)
          (- (string.string-length (& body)) (+ id-end 2)))]
      [mode : IdMode (id-mode (& id))]
      (if (or
        (string.eq (& mode.mode) "")
        (!= mode.linux? linux?)
        (not (hex-digest? (& generation))))
        (SelectionBad "selection is malformed")
        (Selected id generation)))))

;: Select the stored import `id` at `generation` in `dir` for builds of its
;: target. The entry's head must still name that generation: a reimport since
;: the caller checked it is a conflict.
(define (select!
  [dir : (& str)]
  [id : (& str)]
  [generation : (& str)]
  [faults : Faults]) : SaveResult
  (let
    [mode : IdMode (id-mode id)]
    [path : String (selection-path dir mode.linux?)]
    [record : byte_buf.ByteBuf
      (byte_buf.from-string
        (cat.str-cat
          (string.copy (& selection-magic))
          (string.copy id)
          "\n"
          (string.copy generation)
          "\n"))]
    (when
      (string.eq (& mode.mode) "")
      (return (SaveFailed "not a stored profile id")))
    (match (lock! dir true)
      [(LockBusy) (SaveFailed "the profile store is busy")]
      [(LockFailed why)
        (SaveFailed (cat.str-cat "cannot lock the profile store: " why))]
      [(Held lock)
        (let
          [txn : Txn (Txn faults 0 false 0)]
          [result : SaveResult
            (begin
              (remove-stages! dir)
              (cond
                [(not
                    (string.eq
                      (& (observe-head dir id (& mode.mode)))
                      generation))
                  (Conflict
                    "the stored profile was reimported while it was checked; rerun toolchain select")]
                [(holds? (& path) (& record)) (Unchanged)]
                [else
                  (let
                    [why : String
                      (replace-file! (&mut txn) (& path) (& record))]
                    (if (string.eq (& why) "")
                      (finish! (&mut txn) dir)
                      (SaveFailed why)))]))]
          (unlock! lock)
          result)])))

;: Remove the selection of Linux (`linux?`) or Windows builds in `dir`.
(define (clear-selection! [dir : (& str)] [linux? : bool] [faults : Faults]) : SaveResult
  (match (read-small (& (selection-path dir linux?)) 4096)
    [(FileMissing) (return (Unchanged))]
    [_ unit])
  (match (lock! dir true)
    [(LockBusy) (SaveFailed "the profile store is busy")]
    [(LockFailed why)
      (SaveFailed (cat.str-cat "cannot lock the profile store: " why))]
    [(Held lock)
      (let
        [txn : Txn (Txn faults 0 false 0)]
        [path : String (selection-path dir linux?)]
        [result : SaveResult
          (begin
            (remove-stages! dir)
            (let
              [why : String (point! (&mut txn) "remove")]
              (cond
                [(not (string.eq (& why) "")) (SaveFailed why)]
                [(not (remove-file! (& path)))
                  (SaveFailed "cannot remove the selection")]
                [else (finish! (&mut txn) dir)])))]
        (unlock! lock)
        result)]))

;: The record of the stored import `id` in `dir`: the generation
;: `generation` pins, else its current one.
(define (load-selected [dir : (& str)] [id : (& str)] [generation : (& str)]) : LoadResult
  (let
    [mode : IdMode (id-mode id)]
    (when
      (string.eq (& mode.mode) "")
      (return (Stale "not a stored profile id (it must end in an import mode)")))
    (when
      (string.eq dir "")
      (return (Stale "no configuration root holds stored profiles")))
    (let
      [key : String (import-key id (& mode.mode))]
      (match (if (string.eq generation "")
        (load dir id (& mode.mode) (& key))
        (load-generation dir generation (& key)))
        [(Stale why)
          (Stale
            (if (string.eq (& why) "no record")
              "no stored profile has this id (see toolchain show)"
              why))]
        [(Loaded stored) (Loaded stored)]))))

;: `load-selected` for builds of its target, with every file it seals
;: revalidated when `revalidate?`: the check every selection use shares.
(define (load-checked
  [dir : (& str)]
  [id : (& str)]
  [generation : (& str)]
  [revalidate? : bool]) : LoadResult
  (match (load-selected dir id generation)
    [(Stale why) (Stale why)]
    [(Loaded stored)
      (let
        [stale : String
          (if revalidate?
            (stale-file (& stored.profile) (& stored.bindings))
            "")]
        (if (string.eq (& stale) "")
          (Loaded stored)
          (Stale
            (cat.str-cat
              "sealed file changed: "
              stale
              "; reimport and reselect the toolchain (--store --select)"))))]))