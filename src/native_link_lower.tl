;; native_link_lower.tl - the one lowering from ordered native link facts to a
;; validated `NativeLinkManifest` (#7421), in one schedule: the profile's
;; startup inputs; the object, or an archive's members; the root package's
;; rows; `extern` rows; each dependency's archive and rows; command line rows;
;; the runtime archives, then the profile's remaining inputs and controls. A
;; package's fields have no order across each other, so its rows are search
;; paths, libraries, raw arguments, then resources, all-target rows first.
;; Every row is one event: a consumer coalesces, never this module. It reads
;; no file, environment variable or working directory; host directories stay
;; in the root bindings.
(import native_link_facts as nlf)
(import native_link_manifest_builder as builder)
(import native_link_manifest_codec as codec)
(import native_link_manifest_core as core)
(import native_link_manifest_profile_codec as record_codec)
(import native_link_manifest_profiles as profiles)
(import native_link_manifest_records as records)
(import native_link_manifest_types as n)
(import stdlib.fs)
(import stdlib.iterator)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector n.NativeRootBinding core) as bindings)

;: The most fact rows, or archive members, one link may have.
(define max-rows : i64
  8192)

;: The longest value of one row, and of all rows together.
(define max-value-bytes : i64
  16384)
(define max-total-bytes : i64
  4194304)

;; `max-rows` binds before these.
(define (lower-limits) : core.NativeLinkLimits
  (let
    [limits : core.NativeLinkLimits (core.default-limits)]
    (set! limits.wire.max-nodes 1048576)
    (set! limits.wire.max-work 17179869184)
    (set! limits.wire.max-retained-bytes 17179869184)
    limits))

;: Why `facts` cannot be linked, or "". Every link checks its facts before it
;: allocates for them or opens an output.
(define (link-fault [facts : (& nlf.NativeLinkFacts)] [windows? : bool]) : String
  (let
    [count : i64 (nlf.native-link-facts-len facts)]
    [left : i64 max-total-bytes]
    (when
      (> count max-rows)
      (return "Error: native link input: more than 8192 declarations"))
    (for [i (iterator.range 0 count)]
      (let
        [fact (nlf.native-link-facts-ref facts i)]
        [size : i64 (string.string-length (& fact.value))]
        [why : String
          (cond
            [(> size max-value-bytes) "is longer than 16384 bytes"]
            [(> size left) "exceeds the size limit of all link inputs"]
            [else ""])]
        (-= left size)
        (for [at (iterator.range 0 size)]
          (let
            [c : char (string.string-ref (& fact.value) at)]
            (when (= c (cast 0 : char)) (set! why "contains a NUL byte"))
            (when
              (and
                (or (= c '/') (and windows? (= c '\\')))
                (string.eq (& why) "")
                (nlf.native-link-kind? fact (& (nlf.NativeLinkKind.Library))))
              (set!
                why
                (str_cat.str-cat
                  "names a path, `"
                  (& fact.value)
                  "`: a library name has no path separator; give its directory as a search path (`--link-search`)")))))
        (unless
          (string.eq (& why) "")
          (return
            (str_cat.str-cat
              "Error: native link input: "
              (nlf.native-link-kind-name (& fact.kind))
              " declared by "
              (nlf.native-link-declared-by fact)
              " "
              why)))))
    ""))

(defstruct Lowered
  (input n.NativeLinkSemanticInput)
  (roots (__tl_dyn-array n.NativeRootBinding)))

(defenum ResultLowered
  (:must-use)
  (Ok Lowered)
  (Err String))

(defstruct Lowering
  (events builder.NativeEventBuilder)
  (roots bindings.Vec))

;; A relative path as part of a logical id: `/` is `:`, and any other byte an
;; id does not keep is `_<code>_`, so distinct paths differ.
(define (path-id [path : (& str)]) : String
  (let
    [out : String ""]
    (for [i (iterator.range 0 (string.string-length path))]
      (let
        [piece : String (string.substring path i 1)]
        [c : i64 (cast (string.string-ref path i) : i64)]
        (set!
          out
          (str_cat.str-cat
            out
            (cond
              [(= c 47) ":"]
              [(and (!= c 58) (!= c 95) (core.id? (& piece))) piece]
              [else (str_cat.str-cat "_" (string.int->string c) "_")])))))
    out))

;; The logical id of `path`, as `base` with id `id` names it: `id` for `base`
;; itself, `id:<relative>` below it, or "external" outside it, since such a
;; spelling is a fact of this machine.
(define (logical-id [id : (& str)] [base : (& str)] [path : (& str)]) : String
  (let
    [size : i64 (string.string-length base)]
    [length : i64 (string.string-length path)]
    [relative : String
      (cond
        [(or (= length 0) (string.eq base path)) "."]
        [(string.eq base ".") (string.copy path)]
        [(and
            (string.is-string-prefix-at path base 0)
            (string.is-string-prefix-at path "/" size))
          (string.substring path (+ size 1) (- length (+ size 1)))]
        [else ""])]
    (cond
      [(string.eq (& relative) ".") (string.copy id)]
      [(core.relative? (& relative))
        (str_cat.str-cat id ":" (path-id (& relative)))]
      [else "external"])))

;; The root `id` bound to `host`. Directories that want one id, such as those
;; of equally named packages, get distinct ids in event order.
(define (bind-root! [l : (&mut Lowering)] [id : (& str)] [host : (& str)]) : String
  (let
    [name : String (string.copy id)]
    [copies : i64 1]
    (for [i (iterator.range 0 l.roots.len)]
      (let
        [root (& (array-ref l.roots.slots i))]
        (when
          (string.eq (& root.root-id) (& name))
          (when (string.eq (& root.host-path) host) (return name))
          (+= copies 1)
          (set! name (str_cat.str-cat id "." (string.int->string copies))))))
    (bindings.push-ref!
      (&mut l.roots)
      (n.NativeRootBinding (string.copy (& name)) (string.copy host)))
    name))

(define (place-file!
  [l : (&mut Lowering)]
  [id : (& str)]
  [base : (& str)]
  [path : (& str)]
  [kind : n.NativeFileKind]) : n.NativePathRef
  (let
    [dir : String (fs.dirname path)]
    (n.NativePathRef
      (bind-root! l (& (logical-id id base (& dir))) (& dir))
      (fs.basename path)
      kind
      (n.UnspecifiedContent))))

;; The manifest path of the package that declared `fact`, or "".
(define (declaring-manifest [fact : (& nlf.NativeLinkFact)]) : String
  (match (& fact.origin)
    [(or (Package _ path _ _) (DependencyArchive _ path)) (string.copy path)]
    [_ ""]))

;; The schedule step of row `index`: the root package's rows, `extern` rows,
;; dependency rows, command line rows, then runtime archives.
(define (row-class [facts : (& nlf.NativeLinkFacts)] [index : i64]) : i64
  (match (& (array-ref facts.rows.slots index).origin)
    [(or (Package _ path _ _) (DependencyArchive _ path))
      (if (string.eq path (& facts.root-path))
        0
        2)]
    [(Extern _ _) 1]
    [(Cli _ _) 3]
    [(Undeclared) 4]))

;; Append the event of row `index`. `rank` counts the rows before it in its
;; class, so an option that is no link input never moves a command line row.
(define (append-row!
  [l : (&mut Lowering)]
  [facts : (& nlf.NativeLinkFacts)]
  [index : i64]
  [rank : i64]) : unit
  (let
    [fact (nlf.native-link-facts-ref facts index)]
    ;; The root that names the row's directories, and its host directory.
    [id : String "invocation"]
    [base : String "."]
    [origin : n.NativeLinkProvenance
      (match (& fact.origin)
        [(Cli _ _) (n.CommandLineOrigin (cast rank : u64))]
        [(Extern symbol path)
          (let
            [root : String (fs.dirname (& facts.root-path))]
            (n.SourceOrigin
              (logical-id "source" (& root) path)
              (string.copy symbol)
              ;; The surface AST keeps no item span yet.
              (n.SourceSpan (cast 0 : u64) (cast 0 : u64))))]
        [(or (Package package path _ _) (DependencyArchive package path))
          (let
            [index : u64
              (match (& fact.origin)
                [(Package _ _ _ element) (cast element : u64)]
                [_ (cast 0 : u64)])]
            (set! base (fs.dirname path))
            (set!
              id
              (bind-root! l (& (str_cat.str-cat "package." package)) (& base)))
            (let
              [manifest : n.NativePathRef
                (place-file! l (& id) (& base) path (n.PackageManifestFile))]
              (cond
                [(string.eq path (& facts.root-path))
                  (n.PackageOrigin
                    manifest
                    (string.copy package)
                    (nlf.native-link-field fact)
                    index)]
                [else
                  (n.DependencyOrigin
                    ;; A test program has no package of its own.
                    (if (string.eq (& facts.root-package) "")
                      "program"
                      (string.copy (& facts.root-package)))
                    (string.copy package)
                    manifest
                    (nlf.native-link-field fact)
                    index)])))]
        [(Undeclared)
          (set! id "runtime")
          (set! base (fs.dirname (& fact.value)))
          (n.CompilerRuntimeOrigin "typelisp.hydrated-stdlib" (cast rank : u64))])]
    [payload : n.NativeEventPayload
      (match (& fact.kind)
        [(Library) (n.LibraryLookup (string.copy (& fact.value)))]
        [(SearchPath)
          (n.SearchRoot
            (bind-root!
              l
              (& (logical-id (& id) (& base) (& fact.value)))
              (& fact.value)))]
        [(RawArg)
          (n.ExternalArgument
            (n.ExternalCompatibilityArg (string.copy (& fact.value))))]
        [(Archive)
          (n.FileInput
            (place-file! l (& id) (& base) (& fact.value) (n.StaticArchiveFile)))]
        [(WindowsResource)
          (n.ResourceInput
            (place-file! l (& id) (& base) (& fact.value) (n.ResourceFile)))]
        ;; No v1 event; see `SourceToolNativeLink.windows-manifest`.
        [(WindowsManifest) (return unit)])]
    (builder.append! (&mut l.events) origin payload)))

;; The rows of one schedule step. A package's rows are adjacent and take their
;; field order (`native-link-kind-tag`); other rows keep declaration order.
(define (append-class!
  [l : (&mut Lowering)]
  [facts : (& nlf.NativeLinkFacts)]
  [class : i64]) : unit
  (let
    [count : i64 (nlf.native-link-facts-len facts)]
    [first : i64 0]
    [rank : i64 0]
    (while (< first count)
      (let
        [manifest : String
          (declaring-manifest (nlf.native-link-facts-ref facts first))]
        [package? : bool (not (string.eq (& manifest) ""))]
        [end : i64 (+ first 1)]
        (while (and
          package?
          (< end count)
          (string.eq
            (& (declaring-manifest (nlf.native-link-facts-ref facts end)))
            (& manifest)))
          (+= end 1))
        (when
          (= (row-class facts first) class)
          (for [order
            (iterator.range
              0
              (if package?
                5
                1))]
            (for [i (iterator.range first end)]
              (when
                (or
                  (not package?)
                  (=
                    (nlf.native-link-kind-tag
                      (& (array-ref facts.rows.slots i).kind))
                    order))
                (append-row! l facts i rank)
                (+= rank 1)))))
        (set! first end)))))

;; The profile's startup inputs, or its remaining ones, in profile order.
(define (append-profile-inputs!
  [l : (&mut Lowering)]
  [profile : (& n.NativeToolchainProfile)]
  [startup? : bool]) : unit
  (for [i (iterator.range 0 (array-length profile.inputs))]
    (let
      [row : n.ProfileInput
        (n.clone-profile-input (& (array-ref profile.inputs i)))]
      (for [k (iterator.range 0 (array-length profile.files))]
        (when
          (and
            (=
              startup?
              (core.same-position? (& row.position) (& (n.StartupInput))))
            (string.eq (& (array-ref profile.files k).id) (& row.file-id)))
          (builder.append!
            (&mut l.events)
            row.provenance
            (n.ProfileFileInput
              row.position
              (n.clone-native-path-ref (& (array-ref profile.files k).path))
              row.as-needed))
          (break))))))

(define (append-group!
  [l : (&mut Lowering)]
  [index : i64]
  [payload : n.NativeEventPayload]) : unit
  (builder.append!
    (&mut l.events)
    (n.ArtifactOrigin "typelisp.build" "link-group" (cast index : u64))
    payload))

;; Encode the manifest, decode it, and validate what the bytes say. Consumers
;; get the decoded value.
(define (admit
  [manifest : (& n.NativeLinkManifest)]
  [profile : n.NativeToolchainProfile]
  [roots : (__tl_dyn-array n.NativeRootBinding)]
  [limits : (& core.NativeLinkLimits)]) : ResultLowered
  (let
    [decoded : n.NativeLinkManifest
      (match (match (records.encode-manifest-record manifest (& limits.wire))
        [(codec.NativeBytes data)
          (record_codec.decode-manifest-record (& data) (& limits.wire))]
        [(codec.NativeEncodeFailed why) (record_codec.NativeManifestFailed why)])
        [(record_codec.NativeManifest value) value]
        [(record_codec.NativeManifestFailed _)
          (return (Err "native link manifest has no canonical encoding"))])]
    [input : n.NativeLinkSemanticInput
      (n.NativeLinkSemanticInput decoded profile)]
    [checked : core.NativeLinkValidation
      (core.validate-into! (& input) limits (codec.TrustReservedProfile))]
    (if checked.ok
      (Ok (Lowered input roots))
      (Err
        (str_cat.str-cat
          "native link manifest: "
          (string.copy (& (array-ref checked.diagnostics 0).field))
          ": "
          (string.copy (& (array-ref checked.diagnostics 0).detail)))))))

;: The validated manifest of one link and the host directories of its roots.
;: `facts` are the link's rows, which the caller has checked with
;: `link-fault`; a static archive leaves its rows to its consumers.
(define (lower
  [facts : (& nlf.NativeLinkFacts)]
  [profile : n.NativeToolchainProfile]
  [output : n.NativeOutputKind]
  ;; The program object's host path, or an archive's member names.
  [objects : (& (__tl_dyn-array String))]) : ResultLowered
  (let
    [limits : core.NativeLinkLimits (lower-limits)]
    [link? : bool
      (match (& output)
        [(n.StaticArchive) false]
        [_ true])]
    [count : i64 (array-length objects)]
    [rows : i64 (nlf.native-link-facts-len facts)]
    [group? : bool
      (and
        (> rows 0)
        (match (& profile.target)
          [(n.LinuxX86_64) true]
          [_ false]))]
    (when
      (or (> count max-rows) (> rows max-rows))
      (return (Err "a native link takes at most 8192 inputs")))
    (let
      [l : Lowering
        (Lowering
          (builder.event-builder
            (+ count rows (array-length profile.inputs) 18))
          (bindings.new))]
      (when link? (append-profile-inputs! (&mut l) (& profile) true))
      (for [i (iterator.range 0 count)]
        (let
          [path (& (array-ref objects i))]
          [file : n.NativePathRef
            (place-file!
              (&mut l)
              "object"
              (& (fs.dirname path))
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
        (for [class (iterator.range 0 5)]
          (append-class! (&mut l) facts class))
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
      (let
        [logical : (__tl_dyn-array n.LogicalRoot)
          (__tl_make-array n.LogicalRoot l.roots.len)]
        [roots : (__tl_dyn-array n.NativeRootBinding)
          (__tl_make-array n.NativeRootBinding l.roots.len)]
        [opaque? : bool
          (and link? (nlf.native-link-has? facts (nlf.NativeLinkKind.RawArg)))]
        (for [i (iterator.range 0 l.roots.len)]
          (let
            [root (& (array-ref l.roots.slots i))]
            (set!
              (array-ref logical i)
              (n.LogicalRoot
                (string.copy (& root.root-id))
                (n.UnspecifiedContent)))
            (set!
              (array-ref roots i)
              (n.NativeRootBinding
                (string.copy (& root.root-id))
                (string.copy (& root.host-path))))))
        (match (builder.finish-with-profile-binding
          l.events
          (& profile)
          output
          "typelisp.build"
          logical
          (if opaque?
            (n.ExplicitExternalCompatibility)
            (n.HermeticInputs))
          (& limits)
          (profiles.reserved-profile-identity (& profile.id)))
          [(builder.BuiltManifest manifest)
            (admit (& manifest) profile roots (& limits))]
          [(builder.BuildRejected why)
            (Err (str_cat.str-cat "native link manifest: " why))])))))