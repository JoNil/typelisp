;; native_link_lower.tl - the one lowering from ordered native link facts to a
;; validated `NativeLinkManifest` (#7421): the profile's startup inputs; the
;; object, or an archive's members; the root package's, `extern`, dependency and
;; command line rows; the runtime archives; the profile's other inputs and
;; controls. Every row is one event, which only a consumer coalesces. Nothing
;; here reads a file, environment variable or working directory; host
;; directories stay in the root bindings.
(import package_archive as pa)
(import compiler_source_overlay as overlay)
(import native_link_facts as nlf)
(import native_link_manifest_builder as builder)
(import native_link_manifest_codec as codec)
(import native_link_manifest_core as core)
(import native_link_manifest_profile_codec as record_codec)
(import native_link_manifest_profiles as profiles)
(import native_link_manifest_records as records)
(import native_link_manifest_types as n)
(import stdlib.byte_buf)
(import stdlib.clone)
(import stdlib.fs)
(import stdlib.hashmap)
(import stdlib.iterator)
(import stdlib.math)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.vector)
(import (hashmap.hashmap String i64) as root_map)
(import (vector.vector n.NativeRootBinding core) as bindings)
(import (vector.vector i64 core) as ints)

(defstruct LowerDiagnostic
  (reason String)
  (event-id String)
  (field String)
  (detail String))

(import (vector.vector LowerDiagnostic core) as diag_vec)

(defstruct LowerFailure
  (message String)
  (diagnostics (__tl_dyn-array LowerDiagnostic)))

(define (format-diagnostic [d : (& LowerDiagnostic)]) : String
  (str_cat.str-cat
    "["
    (& d.event-id)
    "] "
    (& d.reason)
    " "
    (& d.field)
    ": "
    (& d.detail)))

(define (format-diagnostics [items : (& (__tl_dyn-array LowerDiagnostic))]) : String
  (let
    [out : String ""]
    (for [i (iterator.range 0 (array-length items))]
      (when (> i 0) (set! out (str_cat.str-cat out "\n")))
      (set!
        out
        (str_cat.str-cat out (format-diagnostic (& (array-ref items i))))))
    out))

;: The most fact rows, and archive members, one link may have.
(define max-rows : i64
  2048)
(define max-members : i64
  65535)

;: The longest value of one row, and of all rows with what declares them.
(define max-value-bytes : i64
  16384)
(define max-total-bytes : i64
  1048576)

;; Room for any facts within these limits, including `max-members` archive
;; members (one event and one root per member plus controls) and the
;; validator's root scans. `max-nodes` and `max-string-bytes` match the 16 GiB
;; retained cap (`16 GiB / 4096` and `16 GiB / 256`).
(define (lower-limits) : core.NativeLinkLimits
  (let
    [limits : core.NativeLinkLimits (core.default-limits)]
    (set! limits.max-events 69632)
    (set! limits.wire.max-bytes 134217728)
    (set! limits.wire.max-string-bytes 67108864)
    (set! limits.wire.max-nodes 4194304)
    (set! limits.wire.max-work 68719476736)
    (set! limits.wire.max-retained-bytes 17179869184)
    limits))

;; Whether `c` separates names on the target. On Linux `\` is part of a name.
(define (separator? [windows? : bool] [c : char]) : bool
  (or (string.char-eq c '/') (and windows? (string.char-eq c '\\'))))

;; Where the file name of `path` starts.
(define (name-start [windows? : bool] [path : (& str)]) : i64
  (let
    [start : i64 (string.string-length path)]
    (while (and
      (> start 0)
      (not (separator? windows? (string.string-ref path (- start 1)))))
      (-= start 1))
    start))

;; `fs.dirname` by the target's rules.
(define (directory [windows? : bool] [path : (& str)]) : String
  (let
    [start : i64 (name-start windows? path)]
    (if (= start 0)
      "."
      (string.substring path 0 (math.i64-max 1 (- start 1))))))

;: All limit or rule violations in `facts`, each with its reason and event id.
;: `link-problem` checks these before allocating for manifest lowering.
(define (link-faults [facts : (& nlf.NativeLinkFacts)] [windows? : bool]) : (__tl_dyn-array
    LowerDiagnostic)
  (let
    [left : i64 max-total-bytes]
    [out : diag_vec.Vec (diag_vec.new)]
    (when
      (> (nlf.native-link-facts-len facts) max-rows)
      (diag_vec.push-ref!
        (&mut out)
        (LowerDiagnostic
          "resource-limit"
          "manifest"
          "manifest.rows"
          "Error: native link input: more than 2048 declarations")))
    (for [idx (iterator.range 0 (nlf.native-link-facts-len facts))]
      (let
        [fact (nlf.native-link-facts-ref facts idx)]
        [event-id : String (str_cat.str-cat "row-" (string.int->string idx))]
        ;; The value, and the names and paths that declare it.
        [size : i64
          (+
            (string.string-length (& fact.value))
            (string.string-length (& facts.root-package))
            (string.string-length (& facts.root-path))
            (match (& fact.origin)
              [(Extern pkg name path module _)
                (+
                  (string.string-length pkg)
                  (string.string-length name)
                  (string.string-length path)
                  (string.string-length module))]
              [(or (Package name path _ _) (DependencyArchive name path))
                (+ (string.string-length name) (string.string-length path))]
              [_ 0]))]
        [bad-row? : bool false]
        (when
          (> (string.string-length (& fact.value)) max-value-bytes)
          (set! bad-row? true)
          (diag_vec.push-ref!
            (&mut out)
            (LowerDiagnostic
              "resource-limit"
              (string.copy (& event-id))
              "input.value"
              (str_cat.str-cat
                "Error: native link input: "
                (nlf.native-link-kind-name (& fact.kind))
                " declared by "
                (nlf.native-link-declared-at fact)
                " is longer than 16384 bytes"))))
        (when
          (> size left)
          (set! bad-row? true)
          (diag_vec.push-ref!
            (&mut out)
            (LowerDiagnostic
              "resource-limit"
              (string.copy (& event-id))
              "input.size"
              (str_cat.str-cat
                "Error: native link input: "
                (nlf.native-link-kind-name (& fact.kind))
                " declared by "
                (nlf.native-link-declared-at fact)
                " exceeds the size limit of all link inputs"))))
        (when
          (string.contains-char (& fact.value) (cast 0 : char))
          (set! bad-row? true)
          (diag_vec.push-ref!
            (&mut out)
            (LowerDiagnostic
              "invalid-name"
              (string.copy (& event-id))
              "input.value"
              (str_cat.str-cat
                "Error: native link input: "
                (nlf.native-link-kind-name (& fact.kind))
                " declared by "
                (nlf.native-link-declared-at fact)
                " contains a NUL byte"))))
        (when
          (and
            (nlf.native-link-kind? fact (& (nlf.NativeLinkKind.Library)))
            (> (name-start windows? (& fact.value)) 0))
          (set! bad-row? true)
          (diag_vec.push-ref!
            (&mut out)
            (LowerDiagnostic
              "unsealed-path"
              (string.copy (& event-id))
              "input.library"
              (str_cat.str-cat
                "Error: native link input: "
                (nlf.native-link-kind-name (& fact.kind))
                " declared by "
                (nlf.native-link-declared-at fact)
                " names a path, `"
                (& fact.value)
                "`: a library name has no path separator; give its directory as a search path (`--link-search`)"))))
        (unless bad-row? (-= left size))
        (when (>= out.len 64) (break))))
    (let
      [res : (__tl_dyn-array LowerDiagnostic)
        (__tl_make-array LowerDiagnostic out.len)]
      (for [i (iterator.range 0 out.len)]
        (set!
          (array-ref res i)
          (replace! (array-ref out.slots i) (LowerDiagnostic "" "" "" ""))))
      res)))

;: Which limit or rule `facts` break, or "". `link-problem` checks it before
;: it allocates for them.
(define (link-fault [facts : (& nlf.NativeLinkFacts)] [windows? : bool]) : String
  (let
    [faults : (__tl_dyn-array LowerDiagnostic) (link-faults facts windows?)]
    (if (= (array-length (& faults)) 0)
      ""
      (let
        [out : String ""]
        (for [i (iterator.range 0 (array-length (& faults)))]
          (when (> i 0) (set! out (str_cat.str-cat out "\n")))
          (set!
            out
            (str_cat.str-cat out (string.copy (& (array-ref faults i).detail)))))
        out))))

(defstruct Lowered
  (input n.NativeLinkSemanticInput)
  (roots (__tl_dyn-array n.NativeRootBinding))
  (manifest-bytes (__tl_dyn-array u8)))

(defenum ResultLowered
  (:must-use)
  (Ok Lowered)
  (Err String))

(defenum ResultLoweredDetailed
  (:must-use)
  (OkDetailed Lowered)
  (ErrDetailed LowerFailure))

(defstruct Lowering
  (windows? bool)
  ;; The root package's directory, or the entry file's.
  (root String)
  (events builder.NativeEventBuilder)
  (roots bindings.Vec)
  (host-roots root_map.Map)
  (id-counts root_map.Map)
  (used-ids root_map.Map))

;; `path` normalized by the target's rules, with a `/` after each name, or ""
;; for ".". A byte an id does not keep, `:` and `_` are `_<code>_`, so distinct
;; paths differ.
(define (place [windows? : bool] [path : (& str)]) : String
  (let
    [out : byte_buf.ByteBuf (byte_buf.new)]
    [drive? : bool (and windows? (fs.path-drive-qualified? path))]
    [rooted? : bool (fs.path-absolute? path)]
    (for [i (iterator.range 0 (string.string-length path))]
      (let
        [c : i64 (cast (string.string-ref path i) : i64)]
        (set!
          out
          (byte_buf.append-string
            out
            (cond
              ;; Only Windows has `//server/share`.
              [(and (= c 47) (= i 0) (not windows?)) "/./"]
              [(separator? windows? (string.string-ref path i)) "/"]
              [(if (= c 58)
                  (and drive? rooted? (= i 1))
                  (and (!= c 95) (core.id? (& (string.substring path i 1)))))
                (string.substring path i 1)]
              [else (str_cat.str-cat "_" (string.int->string c) "_")])))))
    (let
      [text : String (byte_buf.to-string out)]
      ;; `C:x` is relative to that drive's directory, which nothing here knows.
      (when (or rooted? (not drive?)) (set! text (fs.path-normalize (& text))))
      (cond
        [(string.eq (& text) ".") ""]
        [(fs.path-ends-separator? (& text)) text]
        [else (str_cat.str-cat text "/")]))))

;; The logical id of `path`, as `base` with id `id` names it: `id`, `:..` for
;; each directory of `base` to leave, then the rest of `path`. Below the link's
;; root directory it is `root:<rest>`, a relative path `base` cannot reach is
;; `invocation:<path>`, and an absolute one that shares no directory with `base`
;; is "external", a fact of this machine. No id holds a name of `base` or of the
;; root directory unless `path` leaves it by `..` and names it again. A module's
;; id never becomes `root`: a dependency's files are absolute paths even where
;; the root directory is not.
(define (logical-id
  [l : (& Lowering)]
  [id : (& str)]
  [base : (& str)]
  [path : (& str)]) : String
  (with-scratch
    (let
      [to : String (place l.windows? path)]
      [key : String (string.copy (& to))]
      ;; `directory` leaves `C:` of a drive's root directory.
      [from : String (place l.windows? (& (str_cat.str-cat base "/")))]
      [root : String (place l.windows? (& (str_cat.str-cat (& l.root) "/")))]
      [rooted? : bool (fs.path-absolute? (& to))]
      [text : byte_buf.ByteBuf (byte_buf.from-string (string.copy id))]
      ;; Windows ignores the case of a name.
      (when
        l.windows?
        (set! key (overlay.compiler-source-ascii-lower (& to)))
        (set! from (overlay.compiler-source-ascii-lower (& from)))
        (set! root (overlay.compiler-source-ascii-lower (& root))))
      (when
        (and
          (not (string.is-string-prefix-at id "module:" 0))
          (not (string.is-string-prefix-at (& key) (& from) 0))
          (= rooted? (fs.path-absolute? (& root)))
          (string.is-string-prefix-at (& key) (& root) 0)
          (not
            (string.is-string-prefix-at
              (& key)
              "../"
              (string.string-length (& root)))))
        (set! text (byte_buf.from-string "root"))
        (set! from root))
      (let
        [cut : i64 (string.string-length (& from))]
        [known? : bool (= rooted? (fs.path-absolute? (& from)))]
        (while (and
          known?
          (not
            (string.is-string-prefix-at
              (& key)
              (string.slice-view (& from) 0 cut)
              0)))
          (set! cut (name-start false (string.slice-view (& from) 0 (- cut 1))))
          (set! text (byte_buf.append-string text ":.."))
          ;; A root is no shared directory, and `..` leaves an unknown one.
          (set!
            known?
            (cond
              [(not rooted?)
                (not (string.is-string-prefix-at (& from) "../" cut))]
              [(fs.path-drive-qualified? (& from)) (> cut 3)]
              [else (> cut (+ (fs.path-unc-anchor-end (& from)) 1))])))
        (unless
          known?
          (when rooted? (return "external"))
          (set! text (byte_buf.from-string "invocation"))
          (set! cut 0))
        (set! text (byte_buf.append-string text ":"))
        (for [i (iterator.range cut (string.string-length (& to)))]
          (set!
            text
            (byte_buf.push
              text
              (cast
                (if (string.char-eq (string.string-ref (& to) i) '/')
                  ':'
                  (string.string-ref (& to) i))
                : u8))))
        ;; Without the last `:`.
        (-= text.len 1)
        (byte_buf.to-string text)))))

;; The root `id` bound to `host`. Directories that want one id, such as those
;; of equally named packages, get distinct ids in event order; no path has the
;; empty name in `::`.
(define (bind-root! [l : (&mut Lowering)] [id : (& str)] [host : (& str)]) : String
  (let
    [host-key : String
      (str_cat.str-cat
        (string.int->string (string.string-length id))
        ":"
        id
        "|"
        host)]
    [existing : i64
      (root_map.lookup-value-or
        (root_map.get-borrowed (& l.host-roots) (& host-key))
        -1)]
    (when
      (>= existing 0)
      (return (string.copy (& (array-ref l.roots.slots existing).root-id))))
    (let
      [copies : i64
        (+
          (root_map.lookup-value-or
            (root_map.get-borrowed (& l.id-counts) id)
            0)
          1)]
      [name : String
        (if (= copies 1)
          (string.copy id)
          (str_cat.str-cat id "::" (string.int->string copies)))]
      (while (>=
        (root_map.lookup-value-or
          (root_map.get-borrowed (& l.used-ids) (& name))
          -1)
        0)
        (+= copies 1)
        (set! name (str_cat.str-cat id "::" (string.int->string copies))))
      (let
        [index : i64 l.roots.len]
        (bindings.push-ref!
          (&mut l.roots)
          (n.NativeRootBinding (string.copy (& name)) (string.copy host)))
        (root_map.insert-ref! (&mut l.host-roots) host-key index)
        (when
          (not (string.eq (& name) id))
          (root_map.insert-ref!
            (&mut l.host-roots)
            (str_cat.str-cat
              (string.int->string (string.string-length (& name)))
              ":"
              (& name)
              "|"
              host)
            index))
        (root_map.insert-ref! (&mut l.id-counts) (string.copy id) copies)
        (root_map.insert-ref! (&mut l.used-ids) (string.copy (& name)) index)
        name))))

(define (place-file-with-content!
  [l : (&mut Lowering)]
  [id : (& str)]
  [base : (& str)]
  [path : (& str)]
  [kind : n.NativeFileKind]
  [content : n.ExpectedContent]) : n.NativePathRef
  (let
    [start : i64 (name-start l.windows? path)]
    [dir : String (directory l.windows? path)]
    (n.NativePathRef
      (bind-root! l (& (logical-id l id base (& dir))) (& dir))
      (string.substring path start (- (string.string-length path) start))
      kind
      content)))

(define (place-file!
  [l : (&mut Lowering)]
  [id : (& str)]
  [base : (& str)]
  [path : (& str)]
  [kind : n.NativeFileKind]) : n.NativePathRef
  (place-file-with-content! l id base path kind (n.UnspecifiedContent)))

(define (archive-content [item : (& pa.Archive)]) : n.ExpectedContent
  (if (string.eq (& item.digest) "")
    (n.UnspecifiedContent)
    (n.ExactContent (n.ContentIdentity (cast 1 : u32) (pa.sha256 item)))))

(define (archive-path!
  [l : (&mut Lowering)]
  [id : (& str)]
  [base : (& str)]
  [archives : (& pa.Selections)]
  [value : (& str)]) : n.NativePathRef
  (let
    [i (pa.find archives value)]
    (when (< i 0) (return (place-file! l id base value (n.StaticArchiveFile))))
    (let
      [item (& (array-ref archives.items.slots i))]
      (if (and
        (not (string.eq (& item.file) ""))
        (or
          (not (pa.under-path-dir? item))
          (string.contains (& item.file) ".tl-snap-")))
        (let
          [snap-dir (directory l.windows? (& item.file))]
          (place-file-with-content!
            l
            "snapshot"
            (& snap-dir)
            (& item.file)
            (n.StaticArchiveFile)
            (archive-content item)))
        (let
          [path (place-file! l id base value (n.StaticArchiveFile))]
          (n.NativePathRef
            path.root-id
            (if (string.eq (& item.file) "")
              path.relative
              (pa.relative item))
            (n.StaticArchiveFile)
            (archive-content item)))))))

;; The manifest path of the package that declared `fact`, or "".
(define (declaring-manifest [fact : (& fact nlf.NativeLinkFact)]) : (& fact str)
  (match (& fact.origin)
    [(or (Package _ path _ _) (DependencyArchive _ path)) path]
    [_ (string.slice-view (& fact.value) 0 0)]))

;; Append the event of row `index`. `rank` counts the rows before it in its
;; class.
(define (append-row!
  [l : (&mut Lowering)]
  [facts : (& nlf.NativeLinkFacts)]
  [index : i64]
  [rank : i64]) : unit
  (let
    [fact (nlf.native-link-facts-ref facts index)]
    [value (& fact.value)]
    ;; The root that names the row's directories, and its host directory.
    [id : String "invocation"]
    [base : String "."]
    [origin : n.NativeLinkProvenance
      (match (& fact.origin)
        [(Cli _ _) (n.CommandLineOrigin (cast rank : u64))]
        [(Extern package symbol path module span)
          (set! base (directory l.windows? path))
          (set!
            id
            (if (string.eq module "")
              "source"
              (logical-id l "module" "." module)))
          (n.SourceOrigin
            (if (string.eq package "")
              (string.copy (& facts.root-package))
              (string.copy package))
            (if (string.eq module "")
              (logical-id l "source" (& l.root) path)
              (string.copy (& id)))
            (string.copy symbol)
            span)]
        [(or (Package package path _ _) (DependencyArchive package path))
          (set! base (directory l.windows? path))
          (set!
            id
            (bind-root! l (& (str_cat.str-cat "package." package)) (& base)))
          (let
            [element : u64
              (match (& fact.origin)
                [(Package _ _ _ position) (cast position : u64)]
                [_ (cast 0 : u64)])]
            [manifest : n.NativePathRef
              (place-file! l (& id) (& base) path (n.PackageManifestFile))]
            (if (string.eq path (& facts.root-path))
              (n.PackageOrigin
                manifest
                (string.copy package)
                (nlf.native-link-field fact)
                element)
              (n.DependencyOrigin
                ;; A test program has no package of its own.
                (if (string.eq (& facts.root-package) "")
                  "program"
                  (string.copy (& facts.root-package)))
                (string.copy package)
                manifest
                (nlf.native-link-field fact)
                element)))]
        [(Undeclared)
          (set! id "runtime")
          (set! base (directory l.windows? value))
          (n.CompilerRuntimeOrigin "typelisp.hydrated-stdlib" (cast rank : u64))])]
    [payload : n.NativeEventPayload
      (match (& fact.kind)
        [(Library) (n.LibraryLookup (string.copy value))]
        [(SearchPath)
          (n.SearchRoot
            (bind-root! l (& (logical-id l (& id) (& base) value)) value))]
        [(RawArg)
          (n.ExternalArgument (n.ExternalCompatibilityArg (string.copy value)))]
        [(Archive)
          (n.FileInput
            (archive-path! l (& id) (& base) (& facts.archives) value))]
        [(WindowsResource)
          (n.ResourceInput
            (place-file! l (& id) (& base) value (n.ResourceFile)))]
        ;; Lowered once from `facts.windows-manifest` into a canonical
        ;; `WindowsManifestControl` event.
        [(WindowsManifest) (return unit)])]
    (builder.append! (&mut l.events) origin payload)))

;; Append to `order` the indices of the rows of one schedule step: the root
;; package's rows, `extern` rows, dependency rows, command line rows, then
;; runtime archives. A package's rows are adjacent and take their field order
;; (`native-link-kind-tag`), without a Windows manifest, which is no input.
(define (append-class!
  [order : (&mut ints.Vec)]
  [facts : (& nlf.NativeLinkFacts)]
  [class : i64]) : unit
  (let
    [count : i64 (nlf.native-link-facts-len facts)]
    [first : i64 0]
    (while (< first count)
      (let
        [fact (nlf.native-link-facts-ref facts first)]
        [end : i64 (+ first 1)]
        (when
          (=
            class
            (match (& fact.origin)
              [(Extern _ _ _ _ _) 1]
              [(Cli _ _) 3]
              [(Undeclared) 4]
              [_
                (if (string.eq (declaring-manifest fact) (& facts.root-path))
                  0
                  2)]))
          (while (and
            (< end count)
            (not (string.eq (declaring-manifest fact) ""))
            (string.eq
              (declaring-manifest (nlf.native-link-facts-ref facts end))
              (declaring-manifest fact)))
            (+= end 1))
          (for [kind (iterator.range 0 5)]
            (for [i (iterator.range first end)]
              (when
                (=
                  (nlf.native-link-kind-tag
                    (& (array-ref facts.rows.slots i).kind))
                  kind)
                (ints.push-ref! order i)))))
        (set! first end)))))

;; The profile's startup inputs, or its remaining ones, in profile order.
(define (append-profile-inputs!
  [l : (&mut Lowering)]
  [profile : (& n.NativeToolchainProfile)]
  [startup? : bool]) : unit
  (for [item (& profile.inputs)]
    (for [file (& profile.files)]
      (when
        (and
          (=
            startup?
            (core.same-position? (& item.position) (& (n.StartupInput))))
          (string.eq (& file.id) (& item.file-id)))
        (let
          [row : n.ProfileInput (n.clone-profile-input item)]
          (builder.append!
            (&mut l.events)
            row.provenance
            (n.ProfileFileInput
              row.position
              (n.clone-native-path-ref (& file.path))
              row.as-needed)))
        (break)))))

(define (append-group!
  [l : (&mut Lowering)]
  [index : i64]
  [payload : n.NativeEventPayload]) : unit
  (builder.append!
    (&mut l.events)
    (n.ArtifactOrigin "typelisp.build" "link-group" (cast index : u64))
    payload))

(define (append-windows-manifest!
  [l : (&mut Lowering)]
  [facts : (& nlf.NativeLinkFacts)]) : unit
  (when (not l.windows?) (return unit))
  (let
    [id : String "invocation"]
    [base : String "."]
    [origin : n.NativeLinkProvenance
      (match (& facts.windows-manifest-origin)
        [(Package package path _ position)
          (set! base (directory l.windows? path))
          (set!
            id
            (bind-root! l (& (str_cat.str-cat "package." package)) (& base)))
          (let
            [manifest : n.NativePathRef
              (place-file! l (& id) (& base) path (n.PackageManifestFile))]
            (if (string.eq path (& facts.root-path))
              (n.PackageOrigin
                manifest
                (string.copy package)
                "windows-manifest"
                (cast position : u64))
              (n.DependencyOrigin
                (if (string.eq (& facts.root-package) "")
                  "program"
                  (string.copy (& facts.root-package)))
                (string.copy package)
                manifest
                "windows-manifest"
                (cast position : u64))))]
        [_
          (n.CompilerRuntimeOrigin
            "typelisp.build.windows-manifest"
            (cast 0 : u64))])]
    (match (& facts.windows-manifest)
      [(nlf.UnsetManifest) unit]
      [(nlf.DefaultManifest)
        (builder.append!
          (&mut l.events)
          origin
          (n.Control (n.WindowsManifestControl (n.DefaultWindowsManifest))))]
      [(nlf.NoManifest)
        (builder.append!
          (&mut l.events)
          origin
          (n.Control (n.WindowsManifestControl (n.NoWindowsManifest))))]
      [(nlf.StructuredManifest level utf8?)
        (builder.append!
          (&mut l.events)
          origin
          (n.Control
            (n.WindowsManifestControl
              (n.StructuredWindowsManifest
                (n.clone-windows-manifest-execution-level level)
                utf8?))))]
      [(nlf.FileManifest path content)
        (let
          [ref : n.NativePathRef
            (place-file-with-content!
              l
              (& id)
              (& base)
              path
              (n.ResourceFile)
              (clone.deep content))]
          (builder.append!
            (&mut l.events)
            origin
            (n.Control (n.WindowsManifestControl (n.FileWindowsManifest ref)))))])))

(define (single-failure
  [reason : String]
  [event-id : String]
  [field : String]
  [detail : String]) : LowerFailure
  (let
    [diags : (__tl_dyn-array LowerDiagnostic)
      (__tl_make-array LowerDiagnostic 1)]
    (set! (array-ref diags 0) (LowerDiagnostic reason event-id field detail))
    (LowerFailure (format-diagnostics (& diags)) diags)))

;: The validated manifest of one link and the host directories of its roots,
;: returning all validation diagnostics with event IDs on failure.
(define (lower-detailed
  [facts : (& nlf.NativeLinkFacts)]
  [profile : n.NativeToolchainProfile]
  [output : n.NativeOutputKind]
  ;; The program object's host path, or an archive's member names.
  [objects : (& (__tl_dyn-array String))]
  [canonical-bytes? : bool]
  [validate? : bool]) : ResultLoweredDetailed
  (let
    [limits : core.NativeLinkLimits (lower-limits)]
    [link? : bool
      (match (& output)
        [(n.StaticArchive) false]
        [_ true])]
    [count : i64 (array-length objects)]
    [rows : i64 (nlf.native-link-facts-len facts)]
    [windows? : bool (= (core.target-index (& profile.target)) 1)]
    [group? : bool (and (> rows 0) (not windows?))]
    (when
      (> count max-members)
      (return
        (ErrDetailed
          (single-failure
            "resource-limit"
            "manifest"
            "manifest.objects"
            "more than 65535 archive members"))))
    (when
      (> rows max-rows)
      (return
        (ErrDetailed
          (single-failure
            "resource-limit"
            "manifest"
            "manifest.rows"
            "a native link takes at most 2048 inputs"))))
    (let
      [l : Lowering
        (Lowering
          windows?
          (directory windows? (& facts.root-path))
          (builder.event-builder
            (+
              count
              (if link?
                (+ rows (array-length profile.inputs))
                0)
              19))
          (bindings.new)
          (root_map.new)
          (root_map.new)
          (root_map.new))]
      (when link? (append-profile-inputs! (&mut l) (& profile) true))
      (for [i (iterator.range 0 count)]
        (let
          [path (& (array-ref objects i))]
          [file : n.NativePathRef
            (place-file!
              (&mut l)
              "object"
              (& (directory windows? path))
              path
              (n.ObjectFile))]
          (builder.append!
            (&mut l.events)
            (n.ArtifactOrigin "typelisp.build" "native-object" (cast i : u64))
            (n.FileInput file))))
      (when
        link?
        ;; One group holds every row and the runtime archives, which may all
        ;; need each other.
        (when group? (append-group! (&mut l) 0 (n.BeginGroup (cast 1 : u64))))
        (let
          [order : ints.Vec (ints.new)]
          (for [class (iterator.range 0 5)]
            (let
              [first : i64 order.len]
              (append-class! (&mut order) facts class)
              (for [i (iterator.range first order.len)]
                (append-row!
                  (&mut l)
                  facts
                  (array-ref order.slots i)
                  (- i first))))))
        (when group? (append-group! (&mut l) 1 (n.EndGroup (cast 1 : u64))))
        (append-profile-inputs! (&mut l) (& profile) false))
      (builder.append-controls-with-section-gc!
        (&mut l.events)
        (& profile)
        (& output)
        (if link?
          (n.CollectUnusedSections)
          (n.KeepAllSections))
        (builder.ExplicitSectionGcOrigin
          (n.CompilerRuntimeOrigin "typelisp.build.section-gc" (cast 0 : u64)))
        (& limits))
      (when link? (append-windows-manifest! (&mut l) facts))
      (let
        [logical : (__tl_dyn-array n.LogicalRoot)
          (__tl_make-array n.LogicalRoot l.roots.len)]
        [roots : (__tl_dyn-array n.NativeRootBinding)
          (__tl_make-array n.NativeRootBinding l.roots.len)]
        (for [i (iterator.range 0 l.roots.len)]
          (set!
            (array-ref roots i)
            (replace! (array-ref l.roots.slots i) (n.NativeRootBinding "" "")))
          (set!
            (array-ref logical i)
            (n.LogicalRoot
              (string.copy (& (array-ref roots i).root-id))
              (n.UnspecifiedContent))))
        (let
          [manifest : n.NativeLinkManifest
            (match (builder.finish-with-profile-binding
              l.events
              (& profile)
              output
              "typelisp.build"
              logical
              (if (and
                link?
                (nlf.native-link-has? facts (nlf.NativeLinkKind.RawArg)))
                (n.ExplicitExternalCompatibility)
                (n.HermeticInputs))
              (& limits)
              (profiles.reserved-profile-identity (& profile.id)))
              [(builder.BuiltManifest manifest) manifest]
              [(builder.BuildRejected why)
                (return
                  (ErrDetailed
                    (single-failure
                      "invalid-control"
                      "manifest"
                      "manifest.build"
                      why)))])]
          [encoded : (__tl_dyn-array u8) (__tl_make-array u8 0)]
          ;; Consumers get what the bytes say when canonical bytes are requested.
          [decoded : n.NativeLinkManifest
            (if canonical-bytes?
              (match (records.encode-manifest-record
                (& manifest)
                (& limits.wire))
                [(codec.NativeBytes data)
                  (match (record_codec.decode-manifest-record
                    (& data)
                    (& limits.wire))
                    [(record_codec.NativeManifest value)
                      (set! encoded data)
                      value]
                    [(record_codec.NativeManifestFailed _)
                      (return
                        (ErrDetailed
                          (single-failure
                            "invalid-version"
                            "manifest"
                            "manifest.encode"
                            "native link manifest has no canonical encoding")))])]
                [(codec.NativeEncodeFailed _)
                  (return
                    (ErrDetailed
                      (single-failure
                        "invalid-version"
                        "manifest"
                        "manifest.encode"
                        "native link manifest has no canonical encoding")))])
              (records.normalize-manifest manifest))]
          [input (n.NativeLinkSemanticInput decoded profile)]
          (when
            validate?
            (let
              [checked : core.NativeLinkValidation
                (core.validate-into!
                  (& input)
                  (& limits)
                  (codec.TrustReservedProfile))]
              (unless
                checked.ok
                (let
                  [diags : (__tl_dyn-array LowerDiagnostic)
                    (__tl_make-array LowerDiagnostic checked.count)]
                  [event-count : i64 (array-length (& input.manifest.events))]
                  (for [i (iterator.range 0 checked.count)]
                    (let
                      [d : (& checked core.NativeLinkDiagnostic)
                        (& (array-ref checked.diagnostics i))]
                      [eid : String
                        (if (and
                          (>= d.event-ordinal 0)
                          (< d.event-ordinal event-count))
                          (string.copy
                            (&
                              (array-ref input.manifest.events d.event-ordinal).id))
                          "manifest")]
                      (set!
                        (array-ref diags i)
                        (LowerDiagnostic
                          (core.reason-name (& d.reason))
                          eid
                          (string.copy (& d.field))
                          (string.copy (& d.detail))))))
                  (return
                    (ErrDetailed
                      (LowerFailure
                        (str_cat.str-cat
                          "native link manifest: "
                          (format-diagnostics (& diags)))
                        diags)))))))
          (OkDetailed (Lowered input roots encoded)))))))

;: The validated manifest of one link and the host directories of its roots.
;: `facts` are the link's rows, which the caller has checked with
;: `link-fault`; a static archive leaves its rows to its consumers.
(define (lower
  [facts : (& nlf.NativeLinkFacts)]
  [profile : n.NativeToolchainProfile]
  [output : n.NativeOutputKind]
  ;; The program object's host path, or an archive's member names.
  [objects : (& (__tl_dyn-array String))]) : ResultLowered
  (match (lower-detailed facts profile output objects true true)
    [(OkDetailed value) (Ok value)]
    [(ErrDetailed failure) (Err failure.message)]))

;: Why the declared inputs `facts` cannot be linked, or "". Every link and
;: report checks this once, before it orders the rows or opens an output. The
;: compiler's own archives need no manifest to be checked.
(define (link-problem [facts : (& nlf.NativeLinkFacts)] [windows? : bool]) : String
  (let
    [why : String (link-fault facts windows?)]
    [declared? : bool false]
    (for [fact (& facts.rows)]
      (match (& fact.origin)
        [(Undeclared) unit]
        [_ (set! declared? true)]))
    (when (or (not declared?) (not (string.eq (& why) ""))) (return why))
    (match (lower
      facts
      (profiles.native-inputs-profile windows?)
      (n.FreestandingStaticExecutable)
      (& (__tl_make-array String 0)))
      [(Ok _) ""]
      [(Err why) (str_cat.str-cat "Error: cannot link: " why)])))

;: The rows of a link whose object the caller holds, in the order of their
;: manifest events and without the repeats that link once.
(define (link-rows [facts : (& nlf.NativeLinkFacts)]) : nlf.NativeLinkFacts
  (let
    [order : ints.Vec (ints.new)]
    (for [class (iterator.range 0 5)]
      (append-class! (&mut order) facts class))
    (nlf.native-link-linked facts (& order))))