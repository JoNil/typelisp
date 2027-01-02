;# Windows MSVC/UCRT discovery and explicit-root lowering (#7512, #7513).
;#
;# `import-layout` pins the selected library/tool files of one explicit
;# layout (a VS toolset plus SDK, or an xwin-style downloaded tree), lowers
;# them into the explicit importer's request and revalidates every pinned file
;# before returning. `vs-layout` derives that layout from one caller-selected
;# Visual Studio installation and one Windows SDK root with strict, bounded
;# version selection. Only `run-vswhere` and `probe-crt` launch anything, and
;# both require the setup-only probe authority; normal builds never call here.
(import native_link_manifest_types as n)
(import toolchain_profile_probe as probe)
(import toolchain_profile_host as host)
(import toolchain_profile_windows_import_types as t)
(import toolchain_profile_windows_import_core as wi)
(import toolchain_profile_windows_vswhere as vswhere)
(import linker_coff_object_reader as cor)
(import linker_coff_directive_reader as dr)
(import stdlib.byte_buf)
(import stdlib.clone)
(import stdlib.env)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.sort)
(import stdlib.string)
(import stdlib.str_cat)
(import stdlib.text_buf)
(import stdlib.vector)
(import (vector.vector String) as svec)
(cfg windows (import stdlib.ffi))

(define max-library-bytes : i64
  268435456)
(define max-dir-entries : i64
  8192)
(define max-object-bytes : i64
  1048576)

;: One explicit layout: library directories, tool paths in role order
;: compiler, linker, archiver, assembler (`""` when absent) and versions.
(defstruct WindowsLayout
  (family t.WindowsToolFamily)
  (toolset-version String)
  (sdk-version String)
  (vc-lib String)
  (ucrt-lib String)
  (um-lib String)
  (tools (Array String 4)))

(defenum ResultLayout
  (OkLayout WindowsLayout)
  (ErrLayout String))

;: A pinned host file, the root it must stay under ("" for an explicitly
;: named tool) and its observation. Stored tools require a non-link leaf.
(defstruct Pin
  (host String)
  (root String)
  (facts probe.ImageFacts))

;: Discovery and import metrics reported on stderr by `discover-windows`.
(defstruct WindowsMetrics
  (probes i64)
  (output-bytes i64)
  (elapsed-ms i64)
  (files-hashed i64)
  (bytes-hashed u64))

;: Zero-valued metrics for imports without discovery probes.
(define (empty-metrics) : WindowsMetrics
  (WindowsMetrics 0 0 0 0 (cast 0 : u64)))

;: The lowered request with its operational binding, import outcome and hash metrics.
(defstruct WindowsImport
  (request t.WindowsImportRequest)
  (binding t.WindowsImportBinding)
  (outcome t.WindowsImportOutcome)
  (files-hashed i64)
  (bytes-hashed u64))

(defenum ResultImport
  (OkImport WindowsImport)
  (ErrImport String))

(defenum ResultKitsRoot
  (OkKitsRoot String)
  (ErrKitsRoot String))

(defenum ResultVsDiscovery
  (OkVsDiscovery vswhere.VsInstance i64 i64 i64)
  (ErrVsDiscovery String))

(defenum ResultEvidence
  (OkEvidence t.WindowsDirectiveEvidence)
  (ErrEvidence String))

;: Probe rows with the compiler identity pinned across the whole probe.
(defenum ResultEvidenceRows
  (OkEvidenceRows
    (__tl_dyn-array t.WindowsDirectiveEvidence)
    probe.ImageFacts
    i64
    i64
    i64)
  (ErrEvidenceRows String))

;; Bounded names of `dir`, or an error text in the first slot.
(define (list-dir [dir : (& str)] [names : (&mut v svec.Vec)]) : String
  (match (fs.read-dir-payload (string.copy dir) (cast 10 : u8))
    [(DirectoryError _) (str_cat.str-cat "cannot list " (string.copy dir))]
    [(DirectoryPayload entries)
      (let
        [start : i64 0]
        [length : i64 (string.string-length (& entries))]
        (for [i (iterator.range 0 (+ length 1))]
          (when
            (or
              (= i length)
              (= (cast (string.string-ref (& entries) i) : i64) 10))
            (when
              (> i start)
              (when
                (>= (svec.len names) max-dir-entries)
                (return
                  (str_cat.str-cat
                    "directory exceeds its entry cap: "
                    (string.copy dir))))
              (svec.push-ref!
                names
                (string.substring (& entries) start (- i start))))
            (set! start (+ i 1))))
        "")]))

;; The one file of `dir` whose name folds to `leaf`; Windows names are case
;; insensitive, so a case-sensitive host needs the listing. Several names are
;; admitted only as aliases of one file identity (xwin links case variants);
;; the exact name, else the least name, is chosen.
(defenum LeafResult
  (LeafFound String)
  (LeafMissing)
  (LeafError String))

(define (same-identity? [left : (& str)] [right : (& str)]) : bool
  (match (fs.file-identity left)
    [(ErrFsFileIdentity _) false]
    [(OkFsFileIdentity a)
      (match (fs.file-identity right)
        [(ErrFsFileIdentity _) false]
        [(OkFsFileIdentity b) (and (= a.device b.device) (= a.file b.file))])]))

(define (find-leaf [dir : (& str)] [leaf : (& str)]) : LeafResult
  (let
    [names : svec.Vec (svec.new)]
    [found : String ""]
    [problem : String (list-dir dir (&mut names))]
    (when (> (string.string-length (& problem)) 0) (return (LeafError problem)))
    (for [i (iterator.range 0 (svec.len (& names)))]
      (let
        [name : String (svec.get (& names) i "")]
        (when
          (string.eq (& (wi.lower (& name))) leaf)
          (cond
            [(= (string.string-length (& found)) 0) (set! found name)]
            [(not
                (same-identity?
                  (& (host.child dir (& found)))
                  (& (host.child dir (& name)))))
              (return
                (LeafError
                  (str_cat.str-cat
                    "ambiguous case-folded file "
                    (string.copy leaf)
                    " in "
                    (string.copy dir))))]
            [(and
                (not (string.eq (& found) leaf))
                (or
                  (string.eq (& name) leaf)
                  (sort.string-less-borrowed? (& name) (& found))))
              (set! found name)]
            [else unit]))))
    (if (> (string.string-length (& found)) 0)
      (LeafFound found)
      (LeafMissing))))

(define (regular-leaf? [path : (& str)]) : bool
  (match (fs.try-file-kind-no-follow path)
    [(OkFsFileKind kind) (fs.file-kind-regular? kind)]
    [_ false]))

;; A stored tool is reopened by its leaf under the bound parent. Check the
;; leaf without following links at both observations. Ordinary imports can
;; still report a caller-named tool alias outside the library roots.
(define (measure-pin [pin : (& Pin)] [seal-tools? : bool]) : probe.ImageFacts
  (when
    (and
      seal-tools?
      (string.eq (& pin.root) "")
      (not (regular-leaf? (& pin.host))))
    (return
      (probe.image-failure
        "stored tool must be a regular file without a symlink")))
  (probe.measure-file (& pin.host) max-library-bytes))

;; "" when the pinned identity `device`/`file` of `path` is a non-link entry
;; under `root`: `path` itself, or the target of a link inside the root (xwin
;; trees link case variants), or `root` is "". A bounded no-follow walk; a
;; link that escapes, or one not confirmed within the entry cap, is an error.
(define (containment-error
  [root : (& str)]
  [path : (& str)]
  [device : u64]
  [file : u64]) : String
  (when (or (= (string.string-length root) 0) (regular-leaf? path)) (return ""))
  (let
    [dirs : svec.Vec (svec.new)]
    [next : i64 0]
    [seen : i64 0]
    (svec.push-ref! (&mut dirs) (string.copy root))
    (while (< next (svec.len (& dirs)))
      (let
        [dir : String (svec.get (& dirs) next "")]
        [names : svec.Vec (svec.new)]
        [problem : String (list-dir (& dir) (&mut names))]
        (set! next (+ next 1))
        (when (> (string.string-length (& problem)) 0) (return problem))
        (set! seen (+ seen (svec.len (& names))))
        (when
          (> seen max-dir-entries)
          (return
            (str_cat.str-cat
              "link target is not confirmed inside its root within the entry cap: "
              (string.copy path))))
        (for [i (iterator.range 0 (svec.len (& names)))]
          (let
            [entry : String (host.child (& dir) (& (svec.get (& names) i "")))]
            (match (fs.try-file-kind-no-follow (& entry))
              [(OkFsFileKind kind)
                (cond
                  [(fs.file-kind-directory? kind)
                    (svec.push-ref! (&mut dirs) entry)]
                  [(fs.file-kind-regular? kind)
                    (match (fs.file-identity (& entry))
                      [(OkFsFileIdentity id)
                        (when
                          (and (= id.device device) (= id.file file))
                          (return ""))]
                      [(ErrFsFileIdentity _) unit])]
                  [else unit])]
              [(ErrFsFileKind _) unit])))))
    (str_cat.str-cat "file escapes its root: " (string.copy path))))

(define (hex-value [c : i64]) : i64
  (cond
    [(and (>= c 48) (<= c 57)) (- c 48)]
    [(and (>= c 97) (<= c 102)) (- c 87)]
    [else -1]))

(define (content-of [digest : (& str)]) : n.ContentIdentity
  (let
    [bytes : (Array u8 32) (make-array u8 32)]
    (for [k (iterator.range 0 32)]
      (set!
        (array-ref bytes k)
        (cast
          (bit-and
            (+
              (* 16 (hex-value (cast (string.string-ref digest (* 2 k)) : i64)))
              (hex-value (cast (string.string-ref digest (+ 1 (* 2 k))) : i64)))
            255)
          : u8)))
    (n.ContentIdentity (cast 1 : u32) bytes)))

(define tool-keys : (Array String 4)
  (array "compiler" "linker" "archiver" "assembler"))

(define (tool-role [k : i64]) : t.WindowsFileRole
  (cond
    [(= k 0) (t.CompilerTool)]
    [(= k 1) (t.LinkerTool)]
    [(= k 2) (t.ArchiverTool)]
    [else (t.AssemblerTool)]))

(define (library-role [k : i64]) : t.WindowsFileRole
  (let
    [mode : t.WindowsCrtMode (wi.mode-of (- k (* 4 (/ k 4))))]
    (cond
      [(< k 4) (t.CrtStartupLib mode)]
      [(< k 8) (t.VcruntimeLib mode)]
      [(< k 12) (t.UcrtLib mode)]
      [else (t.Kernel32Lib)])))

(define (fail-import [text : String]) : ResultImport
  (ErrImport text))

;: Pin and import `layout` for the selected CRT `modes`. Every file is pinned
;: (regular, size, SHA-256, identity, contained in its root) before import
;: and re-measured after it; any change is an error. When `probed` holds the
;: compiler pin of the CRT probe that produced `evidence`, the compiler pin
;: must equal it. Host paths stay in the binding only.
(define (import-layout
  [layout : (& l WindowsLayout)]
  [modes : (& m (Array bool 4))]
  [evidence : (__tl_dyn-array t.WindowsDirectiveEvidence)]
  [probed : (& p probe.ImageFacts)]
  [profile-id : (& str)]
  [seal-tools? : bool]
  [hardening : (__tl_dyn-array n.HardeningRow)]) : ResultImport
  (let
    [dirs : (Array String 3)
      (array
        (string.copy (& layout.vc-lib))
        (string.copy (& layout.ucrt-lib))
        (string.copy (& layout.um-lib)))]
    [root-ids : (Array String 3) (array "vc-lib" "ucrt-lib" "um-lib")]
    [roles : (Array t.WindowsRootRole 3)
      (array (t.VcLibRoot) (t.UcrtLibRoot) (t.UmLibRoot))]
    [roots : (__tl_dyn-array t.WindowsImportRoot)
      (__tl_make-array t.WindowsImportRoot 7)]
    [bindings : (__tl_dyn-array n.NativeRootBinding)
      (__tl_make-array n.NativeRootBinding 7)]
    [files : (__tl_dyn-array t.WindowsImportFile)
      (__tl_make-array t.WindowsImportFile 17)]
    [pins : (__tl_dyn-array Pin) (__tl_make-array Pin 17)]
    [root-count : i64 0]
    [file-count : i64 0]
    [files-hashed : i64 0]
    [bytes-hashed : u64 (cast 0 : u64)]
    (when
      (and
        probed.ok
        (= (string.string-length (& (array-ref layout.tools 0))) 0))
      (return (fail-import "CRT probe evidence needs the probed compiler")))
    (for [k (iterator.range 0 3)]
      (when
        (or
          (not (fs.path-absolute? (& (array-ref dirs k))))
          (not (host.directory? (& (array-ref dirs k)))))
        (return
          (fail-import
            (str_cat.str-cat
              "library root is not an absolute directory: "
              (string.copy (& (array-ref dirs k)))))))
      (set!
        (array-ref roots k)
        (t.WindowsImportRoot
          (string.copy (& (array-ref root-ids k)))
          (array-ref roles k)))
      (set!
        (array-ref bindings k)
        (n.NativeRootBinding
          (string.copy (& (array-ref root-ids k)))
          (string.copy (& (array-ref dirs k))))))
    (set! root-count 3)
    (for [k (iterator.range 0 13)]
      (when
        (or (= k 12) (array-ref modes (- k (* 4 (/ k 4)))))
        (let
          [root : i64 (cond [(< k 8) 0] [(< k 12) 1] [else 2])]
          [stem : String (string.copy (& (array-ref wi.library-stems k)))]
          [leaf : String
            (match (find-leaf
              (& (array-ref dirs root))
              (& (str_cat.str-cat (string.copy (& stem)) ".lib")))
              [(LeafFound name) name]
              [(LeafError text) (return (fail-import text))]
              [(LeafMissing)
                (return
                  (fail-import
                    (str_cat.str-cat
                      "missing library "
                      stem
                      ".lib in "
                      (string.copy (& (array-ref dirs root))))))])]
          (set!
            (array-ref files file-count)
            (t.WindowsImportFile
              stem
              (library-role k)
              (string.copy (& (array-ref root-ids root)))
              (string.copy (& leaf))))
          (set!
            (array-ref pins file-count)
            (Pin
              (host.child (& (array-ref dirs root)) (& leaf))
              (string.copy (& (array-ref dirs root)))
              (probe.image-failure "")))
          (set! file-count (+ file-count 1)))))
    (for [k (iterator.range 0 4)]
      (let
        [path (& (array-ref layout.tools k))]
        (when
          (> (string.string-length path) 0)
          (let
            [id : String
              (str_cat.str-cat
                "tool-"
                (string.copy (& (array-ref tool-keys k))))]
            [parent (host.parent path)]
            [leaf (host.leaf path)]
            (when
              (not (fs.path-absolute? path))
              (return
                (fail-import
                  (str_cat.str-cat
                    "tool path must be absolute: "
                    (string.copy path)))))
            (set!
              (array-ref roots root-count)
              (t.WindowsImportRoot (string.copy (& id)) (t.ToolRoot)))
            (set!
              (array-ref bindings root-count)
              (n.NativeRootBinding (string.copy (& id)) parent))
            (set! root-count (+ root-count 1))
            (set!
              (array-ref files file-count)
              (t.WindowsImportFile
                (string.copy (& (array-ref tool-keys k)))
                (tool-role k)
                id
                leaf))
            (set!
              (array-ref pins file-count)
              (Pin (string.copy path) "" (probe.image-failure "")))
            (set! file-count (+ file-count 1))))))
    (let
      [observations : (__tl_dyn-array t.WindowsFileObservation)
        (__tl_make-array t.WindowsFileObservation file-count)]
      [selected-files : (__tl_dyn-array t.WindowsImportFile)
        (__tl_make-array t.WindowsImportFile file-count)]
      [selected-roots : (__tl_dyn-array t.WindowsImportRoot)
        (__tl_make-array t.WindowsImportRoot root-count)]
      [selected-bindings : (__tl_dyn-array n.NativeRootBinding)
        (__tl_make-array n.NativeRootBinding root-count)]
      [mode-rows : (__tl_dyn-array t.WindowsImportMode)
        (__tl_make-array t.WindowsImportMode 4)]
      (for [i (iterator.range 0 root-count)]
        (set! (array-ref selected-roots i) (clone.deep (array-ref roots i)))
        (set!
          (array-ref selected-bindings i)
          (n.NativeRootBinding
            (string.copy (& (array-ref bindings i).root-id))
            (string.copy (& (array-ref bindings i).host-path)))))
      (for [i (iterator.range 0 file-count)]
        (let
          [facts : probe.ImageFacts
            (measure-pin (& (array-ref pins i)) seal-tools?)]
          (when
            (not facts.ok)
            (return
              (fail-import
                (str_cat.str-cat
                  (string.copy (& facts.reason))
                  ": "
                  (string.copy (& (array-ref pins i).host))))))
          (set! files-hashed (+ files-hashed 1))
          (set! bytes-hashed (+ bytes-hashed (cast facts.size : u64)))
          (set!
            (array-ref observations i)
            (t.WindowsFileObservation
              (string.copy (& (array-ref files i).root-id))
              (string.copy (& (array-ref files i).relative))
              true
              (cast facts.size : u64)
              (content-of (& facts.digest))))
          (let
            [escape : String
              (containment-error
                (& (array-ref pins i).root)
                (& (array-ref pins i).host)
                facts.device
                facts.file)]
            (when
              (> (string.string-length (& escape)) 0)
              (return (fail-import escape))))
          (when
            (and
              probed.ok
              (string.eq (& (array-ref files i).root-id) "tool-compiler")
              (or
                (!= facts.size probed.size)
                (!= facts.device probed.device)
                (!= facts.file probed.file)
                (not (string.eq (& facts.digest) (& probed.digest)))))
            (return
              (fail-import
                (str_cat.str-cat
                  "compiler changed between the CRT probe and import: "
                  (string.copy (& (array-ref pins i).host))))))
          (set! (array-ref pins i).facts facts)
          (set! (array-ref selected-files i) (clone.deep (array-ref files i)))))
      (for [m (iterator.range 0 4)]
        (set!
          (array-ref mode-rows m)
          (t.WindowsImportMode
            (wi.mode-of m)
            (if (array-ref modes m)
              (t.CrtSupported)
              (t.CrtUnsupported (n.NotImplemented))))))
      (let
        [request : t.WindowsImportRequest
          (t.WindowsImportRequest
            t.windows-import-schema-version
            (string.copy profile-id)
            (cast 1 : u32)
            (match layout.family
              [(t.FamilyLlvm) (t.FamilyLlvm)]
              [_ (t.FamilyMsvc)])
            (string.copy (& layout.toolset-version))
            (string.copy (& layout.sdk-version))
            (string.copy (& layout.sdk-version))
            selected-roots
            selected-files
            mode-rows
            evidence
            (n.DebugPolicy (n.NoDebug) (n.NoBuildId) (n.NoPdb) true)
            hardening)]
        [binding : t.WindowsImportBinding
          (t.WindowsImportBinding selected-bindings observations)]
        [outcome : t.WindowsImportOutcome
          (wi.import-request (& request) (& binding) seal-tools?)]
        (for [i (iterator.range 0 file-count)]
          (let
            [pin (& (array-ref pins i))]
            [again : probe.ImageFacts (measure-pin pin seal-tools?)]
            (when
              (or
                (not again.ok)
                (!= again.size pin.facts.size)
                (!= again.device pin.facts.device)
                (!= again.file pin.facts.file)
                (not (string.eq (& again.digest) (& pin.facts.digest))))
              (return
                (fail-import
                  (str_cat.str-cat
                    "file changed during import: "
                    (string.copy (& pin.host))))))
            (set! files-hashed (+ files-hashed 1))
            (set! bytes-hashed (+ bytes-hashed (cast again.size : u64)))))
        (OkImport
          (WindowsImport request binding outcome files-hashed bytes-hashed))))))

;; The bytes of a small regular file, or "" when unreadable or over `cap`.
(define (read-small [path : (& str)] [cap : i64]) : String
  (match (fs.try-file-metadata path)
    [(ErrFsMetadata _) ""]
    [(OkFsMetadata metadata)
      (if (or
        (not (fs.file-kind-regular? (fs.metadata-kind metadata)))
        (> (fs.metadata-size metadata) cap))
        ""
        (match (io.try-read-file path)
          [(ErrIoBytes _) ""]
          [(OkIoBytes bytes) (byte_buf.to-string bytes)]))]))

;: The strict toolset version recorded in a default-version file: one
;: dotted-decimal line, optionally ended by LF or CRLF.
(define (default-version [text : (& str)]) : String
  (let
    [length : i64 (string.string-length text)]
    [end : i64 length]
    (when
      (and (> end 0) (= (cast (string.string-ref text (- end 1)) : i64) 10))
      (set! end (- end 1)))
    (when
      (and (> end 0) (= (cast (string.string-ref text (- end 1)) : i64) 13))
      (set! end (- end 1)))
    (let
      [line : String (string.substring text 0 end)]
      [fields : (Array i64 4) (make-array i64 4)]
      (if (= (wi.parse-version (& line) (&mut fields)) 3)
        line
        ""))))

(define (join-all [base : (& str)] [parts : (& p (Slice String))]) : String
  (let
    [path : String (string.copy base)]
    (for [part parts]
      (set! path (host.child (& path) part)))
    path))

;: Derive the layout of one Visual Studio installation and one Windows SDK
;: root. Versions are the caller's exact choices, or else the recorded
;: default toolset file and the single complete SDK version present.
(define (vs-layout
  [vs-root : (& str)]
  [sdk-root : (& str)]
  [toolset : (& str)]
  [sdk : (& str)]
  [family : t.WindowsToolFamily]
  [arch : (& str)]) : ResultLayout
  (when
    (not (string.eq arch "x64"))
    (return
      (ErrLayout
        (str_cat.str-cat
          "unsupported architecture "
          (string.copy arch)
          ": only x64 host and target are admitted"))))
  (when
    (or
      (not (fs.path-absolute? vs-root))
      (not (fs.path-absolute? sdk-root))
      (not (host.directory? vs-root))
      (not (host.directory? sdk-root)))
    (return
      (ErrLayout "--vs-root and --sdk-root must name absolute directories")))
  (let
    [toolset-version : String (string.copy toolset)]
    [sdk-version : String (string.copy sdk)]
    [fields : (Array i64 4) (make-array i64 4)]
    (when
      (= (string.string-length (& toolset-version)) 0)
      (set!
        toolset-version
        (default-version
          (&
            (read-small
              (&
                (join-all
                  vs-root
                  (&
                    (array
                      "VC"
                      "Auxiliary"
                      "Build"
                      "Microsoft.VCToolsVersion.default.txt"))))
              64)))))
    (when
      (!= (wi.parse-version (& toolset-version) (&mut fields)) 3)
      (return
        (ErrLayout
          "no strict three-field toolset version from --toolset-version or Microsoft.VCToolsVersion.default.txt")))
    (when
      (= (string.string-length (& sdk-version)) 0)
      (let
        [names : svec.Vec (svec.new)]
        [problem : String
          (list-dir (& (host.child sdk-root "Lib")) (&mut names))]
        [count : i64 0]
        (when
          (> (string.string-length (& problem)) 0)
          (return (ErrLayout problem)))
        (for [i (iterator.range 0 (svec.len (& names)))]
          (let
            [name : String (svec.get (& names) i "")]
            (when
              (and
                (= (wi.parse-version (& name) (&mut fields)) 4)
                (host.directory?
                  (&
                    (join-all
                      sdk-root
                      (& (array "Lib" (string.copy (& name)) "ucrt" "x64")))))
                (host.directory?
                  (&
                    (join-all
                      sdk-root
                      (& (array "Lib" (string.copy (& name)) "um" "x64")))))
                (host.directory?
                  (&
                    (join-all
                      sdk-root
                      (& (array "Include" (string.copy (& name))))))))
              (set! count (+ count 1))
              (set! sdk-version name))))
        (when
          (!= count 1)
          (return
            (ErrLayout
              (if (= count 0)
                "the SDK root has no complete x64 Windows SDK version"
                "the SDK root has several complete versions; name one with --sdk-version"))))))
    (when
      (!= (wi.parse-version (& sdk-version) (&mut fields)) 4)
      (return (ErrLayout "SDK version is not a strict four-field version")))
    (let
      [vc : String
        (join-all
          vs-root
          (& (array "VC" "Tools" "MSVC" (string.copy (& toolset-version)))))]
      [llvm : bool
        (match family
          [(t.FamilyLlvm) true]
          [_ false])]
      [bin : String
        (if llvm
          (join-all vs-root (& (array "VC" "Tools" "Llvm" "x64" "bin")))
          (join-all (& vc) (& (array "bin" "Hostx64" "x64"))))]
      [tools : (Array String 4) (array "" "" "" "")]
      (when
        (not (host.directory? (& vc)))
        (return
          (ErrLayout (str_cat.str-cat "toolset directory is missing: " vc))))
      (for [k (iterator.range 0 4)]
        (let
          [path : String
            (host.child
              (& bin)
              (& (str_cat.str-cat (wi.tool-stem (+ k 13) llvm) ".exe")))]
          (when (host.regular-file? (& path)) (set! (array-ref tools k) path))))
      (OkLayout
        (WindowsLayout
          family
          toolset-version
          (string.copy (& sdk-version))
          (join-all (& vc) (& (array "lib" "x64")))
          (join-all
            sdk-root
            (& (array "Lib" (string.copy (& sdk-version)) "ucrt" "x64")))
          (join-all
            sdk-root
            (& (array "Lib" (string.copy (& sdk-version)) "um" "x64")))
          tools)))))

;: Normalize one Windows Kits registry root for conflict comparison:
;: ASCII-lowercased, backslashes converted to `/`, trailing separators stripped.
(define (normalize-kits-root [raw : (& str)]) : String
  (let
    [length : i64 (string.string-length raw)]
    [end : i64 length]
    (while (and
      (> end 0)
      (let
        [c : i64 (cast (string.string-ref raw (- end 1)) : i64)]
        (or (= c 47) (= c 92))))
      (set! end (- end 1)))
    (let
      [buf : byte_buf.ByteBuf (byte_buf.new)]
      (for [i (iterator.range 0 end)]
        (let
          [c : i64 (cast (string.string-ref raw i) : i64)]
          (cond
            [(= c 92) (set! buf (byte_buf.push buf (cast 47 : u8)))]
            [(and (>= c 65) (<= c 90))
              (set! buf (byte_buf.push buf (cast (+ c 32) : u8)))]
            [else (set! buf (byte_buf.push buf (cast c : u8)))])))
      (byte_buf.to-string buf))))

;: True when `raw` looks like a rooted absolute Windows path without `..` or NUL.
(define (valid-kits-root? [raw : (& str)]) : bool
  (let
    [length : i64 (string.string-length raw)]
    (when (< length 3) (return false))
    (for [i (iterator.range 0 length)]
      (let
        [c : i64 (cast (string.string-ref raw i) : i64)]
        (when (or (< c 32) (= c 127)) (return false))))
    (let
      [c0 : i64 (cast (string.string-ref raw 0) : i64)]
      [c1 : i64 (cast (string.string-ref raw 1) : i64)]
      [c2 : i64 (cast (string.string-ref raw 2) : i64)]
      [drive? : bool
        (and
          (or (and (>= c0 65) (<= c0 90)) (and (>= c0 97) (<= c0 122)))
          (= c1 58)
          (or (= c2 47) (= c2 92)))]
      (when (not drive?) (return false)))
    (let
      [start : i64 0]
      (for [i (iterator.range 0 (+ length 1))]
        (when
          (or
            (= i length)
            (let
              [c : i64 (cast (string.string-ref raw i) : i64)]
              (or (= c 47) (= c 92))))
          (when
            (and
              (= (- i start) 2)
              (= (cast (string.string-ref raw start) : i64) 46)
              (= (cast (string.string-ref raw (+ start 1)) : i64) 46))
            (return false))
          (set! start (+ i 1)))))
    true))

;: Reconcile the 64-bit and 32-bit registry views of `KitsRoot10`.
;: Missing both is an error; conflicting normalized paths are rejected.
(define (resolve-kits-roots [view64 : (& str)] [view32 : (& str)]) : ResultKitsRoot
  (let
    [has64 : bool (> (string.string-length view64) 0)]
    [has32 : bool (> (string.string-length view32) 0)]
    (cond
      [(and (not has64) (not has32))
        (ErrKitsRoot
          "Windows Kits KitsRoot10 is not registered; pass --sdk-root <dir>")]
      [(and has64 (not (valid-kits-root? view64)))
        (ErrKitsRoot
          "Windows Kits 64-bit KitsRoot10 value is not a valid absolute path")]
      [(and has32 (not (valid-kits-root? view32)))
        (ErrKitsRoot
          "Windows Kits 32-bit KitsRoot10 value is not a valid absolute path")]
      [(and has64 has32)
        (if (string.eq
          (& (normalize-kits-root view64))
          (& (normalize-kits-root view32)))
          (OkKitsRoot (string.copy view64))
          (ErrKitsRoot
            "conflicting Windows Kits KitsRoot10 registry roots across 64-bit and 32-bit views; pass --sdk-root <dir>"))]
      [has64 (OkKitsRoot (string.copy view64))]
      [else (OkKitsRoot (string.copy view32))])))

(cfg
  windows
  (unsafe
    (extern (kits-get-system-directory-w
      [buffer : (MutPtr u16)]
      [capacity : u32]) : u32 (:symbol "GetSystemDirectoryW"))))

(cfg
  windows
  (unsafe
    (extern (kits-load-library-ex-w
      [name : (Ptr u16)]
      [file : u64]
      [flags : u32]) : u64 (:symbol "LoadLibraryExW"))))

(cfg
  windows
  (unsafe
    (extern (kits-get-module-file-name-w
      [module : u64]
      [buffer : (MutPtr u16)]
      [capacity : u32]) : u32 (:symbol "GetModuleFileNameW"))))

(cfg
  windows
  (unsafe
    (extern (kits-compare-string-ordinal
      [left : (Ptr u16)]
      [left-len : i32]
      [right : (Ptr u16)]
      [right-len : i32]
      [ignore-case : i32]) : i32 (:symbol "CompareStringOrdinal"))))

(cfg
  windows
  (unsafe
    (extern (kits-free-library [module : u64]) : i32 (:symbol "FreeLibrary"))))

(cfg
  windows
  (unsafe
    (extern (kits-get-proc-reg-open [module : u64] [name : (Ptr u8)]) : (CFunc
      unsafe-nullable
      (-> u64 (Ptr u16) u32 u32 (MutPtr u64) i32)) (:symbol "GetProcAddress"))))

(cfg
  windows
  (unsafe
    (extern (kits-get-proc-reg-query [module : u64] [name : (Ptr u8)]) : (CFunc
      unsafe-nullable
      (-> u64 (Ptr u16) (Ptr u32) (MutPtr u32) (MutPtr u8) (MutPtr u32) i32)) (:symbol "GetProcAddress"))))

(cfg
  windows
  (unsafe
    (extern (kits-get-proc-reg-close [module : u64] [name : (Ptr u8)]) : (CFunc
      unsafe-nullable
      (-> u64 i32)) (:symbol "GetProcAddress"))))

(cfg
  windows
  (define (ascii-wide-z [text : (& str)]) : (__tl_dyn-array u16)
    (let
      [n : i64 (string.string-length text)]
      [out : (__tl_dyn-array u16) (__tl_make-array u16 (+ n 1))]
      (for [i (iterator.range 0 n)]
        (set! (array-ref out i) (cast (string.string-ref text i) : u16)))
      (set! (array-ref out n) (cast 0 : u16))
      out)))

(cfg
  windows
  (unsafe
    (define (system32-advapi32-path) : (__tl_dyn-array u16)
      (let
        [tail : String "\\advapi32.dll"]
        [n : i64 (string.string-length (& tail))]
        [capacity : i64 260]
        (while true
          (let
            [buf : (__tl_dyn-array u16) (__tl_make-array u16 capacity)]
            (for [i (iterator.range 0 capacity)]
              (set! (array-ref buf i) (cast 65535 : u16)))
            (let
              [count : i64
                (cast
                  (unsafe
                    (kits-get-system-directory-w
                      (__tl_array-data buf)
                      (cast capacity : u32)))
                  : i64)]
              (when
                (or (= count 0) (> count (- 32767 n)))
                (return (__tl_make-array u16 0)))
              (if (>= count capacity)
                (let
                  [next : i64 (- 32767 n)]
                  (when (>= capacity next) (return (__tl_make-array u16 0)))
                  (set! capacity next))
                (let
                  [out : (__tl_dyn-array u16)
                    (__tl_make-array u16 (+ count n 1))]
                  (when
                    (!= (array-ref buf count) (cast 0 : u16))
                    (return (__tl_make-array u16 0)))
                  (for [i (iterator.range 0 count)]
                    (when
                      (= (array-ref buf i) (cast 0 : u16))
                      (return (__tl_make-array u16 0)))
                    (set! (array-ref out i) (array-ref buf i)))
                  (for [i (iterator.range 0 n)]
                    (set!
                      (array-ref out (+ count i))
                      (cast (string.string-ref (& tail) i) : u16)))
                  (set! (array-ref out (+ count n)) (cast 0 : u16))
                  (return out))))))
        (__tl_make-array u16 0)))))

(cfg
  windows
  (unsafe
    (define (verify-advapi32-module
      [module : u64]
      [expected : (& (__tl_dyn-array u16))]) : bool
      (let
        [n : i64 (array-length (deref expected))]
        [actual : (__tl_dyn-array u16) (__tl_make-array u16 n)]
        [got : i64
          (cast
            (unsafe
              (kits-get-module-file-name-w
                module
                (__tl_array-data actual)
                (cast n : u32)))
            : i64)]
        (and
          (= got (- n 1))
          (= (array-ref actual got) (cast 0 : u16))
          (=
            (unsafe
              (kits-compare-string-ordinal
                (ptr-cast (__tl_array-data (deref expected)) : (Ptr u16))
                (cast got : i32)
                (ptr-cast (__tl_array-data actual) : (Ptr u16))
                (cast got : i32)
                (cast 1 : i32)))
            (cast 2 : i32)))))))

(cfg
  windows
  (define (push-utf8-scalar [buf : byte_buf.ByteBuf] [cp : i64]) : byte_buf.ByteBuf
    (cond
      [(<= cp 0x7f) (byte_buf.push buf (cast cp : u8))]
      [(<= cp 0x7ff)
        (byte_buf.push
          (byte_buf.push buf (cast (bit-or 0xc0 (shr cp 6)) : u8))
          (cast (bit-or 0x80 (bit-and cp 0x3f)) : u8))]
      [(<= cp 0xffff)
        (byte_buf.push
          (byte_buf.push
            (byte_buf.push buf (cast (bit-or 0xe0 (shr cp 12)) : u8))
            (cast (bit-or 0x80 (bit-and (shr cp 6) 0x3f)) : u8))
          (cast (bit-or 0x80 (bit-and cp 0x3f)) : u8))]
      [else
        (byte_buf.push
          (byte_buf.push
            (byte_buf.push
              (byte_buf.push buf (cast (bit-or 0xf0 (shr cp 18)) : u8))
              (cast (bit-or 0x80 (bit-and (shr cp 12) 0x3f)) : u8))
            (cast (bit-or 0x80 (bit-and (shr cp 6) 0x3f)) : u8))
          (cast (bit-or 0x80 (bit-and cp 0x3f)) : u8))])))

(cfg
  windows
  (define (reg-u16-at [bytes : (& (__tl_dyn-array u8))] [idx : i64]) : i64
    (bit-or
      (cast (array-ref (deref bytes) (* idx 2)) : i64)
      (shl (cast (array-ref (deref bytes) (+ (* idx 2) 1)) : i64) 8))))

(cfg
  windows
  (define (decode-reg-sz [bytes : (& (__tl_dyn-array u8))] [byte-len : i64]) : ResultKitsRoot
    (when
      (or (<= byte-len 0) (!= (bit-and byte-len 1) 0))
      (return
        (ErrKitsRoot "Windows Kits KitsRoot10 registry value is malformed")))
    (let
      [units : i64 (/ byte-len 2)]
      [end : i64
        (if (= (reg-u16-at bytes (- units 1)) 0)
          (- units 1)
          units)]
      [out : byte_buf.ByteBuf (byte_buf.new)]
      [i : i64 0]
      (while (< i end)
        (let
          [u : i64 (reg-u16-at bytes i)]
          (when
            (= u 0)
            (return
              (ErrKitsRoot
                "Windows Kits KitsRoot10 registry value contains an embedded NUL")))
          (cond
            [(and (>= u 0xd800) (<= u 0xdbff))
              (when
                (>= (+ i 1) end)
                (return
                  (ErrKitsRoot
                    "Windows Kits KitsRoot10 registry value has an unpaired surrogate")))
              (let
                [low : i64 (reg-u16-at bytes (+ i 1))]
                (when
                  (or (< low 0xdc00) (> low 0xdfff))
                  (return
                    (ErrKitsRoot
                      "Windows Kits KitsRoot10 registry value has an unpaired surrogate")))
                (set!
                  out
                  (push-utf8-scalar
                    out
                    (+ 0x10000 (shl (- u 0xd800) 10) (- low 0xdc00))))
                (set! i (+ i 2)))]
            [(and (>= u 0xdc00) (<= u 0xdfff))
              (return
                (ErrKitsRoot
                  "Windows Kits KitsRoot10 registry value has an unpaired surrogate"))]
            [else
              (set! out (push-utf8-scalar out u))
              (set! i (+ i 1))])))
      (OkKitsRoot (byte_buf.to-string out)))))

(cfg
  windows
  (unsafe
    (define (query-kits-view
      [reg-open
        : (CFunc unsafe-non-null (-> u64 (Ptr u16) u32 u32 (MutPtr u64) i32))]
      [reg-query
        : (CFunc
          unsafe-non-null
          (-> u64 (Ptr u16) (Ptr u32) (MutPtr u32) (MutPtr u8) (MutPtr u32) i32))]
      [reg-close : (CFunc unsafe-non-null (-> u64 i32))]
      [view-flag : u32]) : ResultKitsRoot
      (let
        [hklm : u64 (cast -2147483646 : u64)]
        [subkey : (__tl_dyn-array u16)
          (ascii-wide-z "SOFTWARE\\Microsoft\\Windows Kits\\Installed Roots")]
        [value-name : (__tl_dyn-array u16) (ascii-wide-z "KitsRoot10")]
        [hkey : u64 (cast 0 : u64)]
        [sam : u32 (bit-or (cast 0x20019 : u32) view-flag)]
        [open-status : i32
          (unsafe
            (reg-open
              hklm
              (ptr-cast (__tl_array-data subkey) : (Ptr u16))
              (cast 0 : u32)
              sam
              (ptr-addr-of hkey)))]
        (when (= open-status (cast 2 : i32)) (return (OkKitsRoot "")))
        (when
          (!= open-status (cast 0 : i32))
          (return
            (ErrKitsRoot
              (str_cat.str-cat
                "cannot open Windows Kits registry key (error "
                (string.int->string (cast open-status : i64))
                ")"))))
        (let
          [value-type : u32 (cast 0 : u32)]
          [buffer : (__tl_dyn-array u8) (__tl_make-array u8 8192)]
          [byte-len : u32 (cast 8192 : u32)]
          [query-status : i32
            (unsafe
              (reg-query
                hkey
                (ptr-cast (__tl_array-data value-name) : (Ptr u16))
                (ptr-null : (Ptr u32))
                (ptr-addr-of value-type)
                (__tl_array-data buffer)
                (ptr-addr-of byte-len)))]
          (let
            [_ignored : i32
              (unsafe
                (reg-close hkey))]
            unit)
          (when (= query-status (cast 2 : i32)) (return (OkKitsRoot "")))
          (when
            (!= query-status (cast 0 : i32))
            (return
              (ErrKitsRoot
                (str_cat.str-cat
                  "cannot read Windows Kits KitsRoot10 value (error "
                  (string.int->string (cast query-status : i64))
                  ")"))))
          (when
            (!= value-type (cast 1 : u32))
            (return
              (ErrKitsRoot
                "Windows Kits KitsRoot10 registry value is not REG_SZ")))
          (decode-reg-sz (& buffer) (cast byte-len : i64)))))))

(cfg
  windows
  (unsafe
    (define (free-advapi32! [module : u64]) : unit
      (let
        [_status : i32
          (unsafe
            (kits-free-library module))]
        unit))))

;: Query `HKLM\SOFTWARE\Microsoft\Windows Kits\Installed Roots\KitsRoot10`
;: across both 64-bit and 32-bit registry views through a System32-constrained,
;: verified `advapi32.dll` load that is freed before returning. Setup-only;
;: never adds a static `advapi32` import.
(cfg
  windows
  (define (query-kits-root10) : ResultKitsRoot
    (unsafe
      (let
        [path : (__tl_dyn-array u16) (system32-advapi32-path)]
        (when
          (= (array-length (& path)) 0)
          (return
            (ErrKitsRoot
              "cannot resolve System32 path for advapi32.dll; pass --sdk-root <dir>")))
        ;; LOAD_LIBRARY_SEARCH_SYSTEM32 = 0x800.
        (let
          [module : u64
            (kits-load-library-ex-w
              (ptr-cast (__tl_array-data path) : (Ptr u16))
              (cast 0 : u64)
              (cast 0x800 : u32))]
          (when
            (= module (cast 0 : u64))
            (return
              (ErrKitsRoot
                "cannot load System32\\advapi32.dll; pass --sdk-root <dir>")))
          (when
            (not (verify-advapi32-module module (& path)))
            (free-advapi32! module)
            (return
              (ErrKitsRoot
                "loaded advapi32.dll does not match System32\\advapi32.dll")))
          (let
            [open-fn (kits-get-proc-reg-open module (ffi.cstr "RegOpenKeyExW"))]
            [query-fn
              (kits-get-proc-reg-query module (ffi.cstr "RegQueryValueExW"))]
            [close-fn (kits-get-proc-reg-close module (ffi.cstr "RegCloseKey"))]
            (when
              (or (ptr-null? open-fn) (ptr-null? query-fn) (ptr-null? close-fn))
              (free-advapi32! module)
              (return
                (ErrKitsRoot
                  "System32\\advapi32.dll is missing required registry exports")))
            (let
              [r64 : ResultKitsRoot
                (query-kits-view
                  (c-fn-check open-fn)
                  (c-fn-check query-fn)
                  (c-fn-check close-fn)
                  (cast 0x0100 : u32))]
              [r32 : ResultKitsRoot
                (query-kits-view
                  (c-fn-check open-fn)
                  (c-fn-check query-fn)
                  (c-fn-check close-fn)
                  (cast 0x0200 : u32))]
              (free-advapi32! module)
              (match r64
                [(ErrKitsRoot err) (ErrKitsRoot err)]
                [(OkKitsRoot v64)
                  (match r32
                    [(ErrKitsRoot err) (ErrKitsRoot err)]
                    [(OkKitsRoot v32) (resolve-kits-roots (& v64) (& v32))])]))))))))

(cfg
  (not windows)
  (define (query-kits-root10) : ResultKitsRoot
    (ErrKitsRoot
      "Windows Kits registry lookup requires a Windows host; pass --sdk-root <dir>")))

(defstruct VswhereEnv
  (extra-env-names svec.Vec)
  (env-names svec.Vec)
  (env-values svec.Vec))

(defenum ResultVswhereEnv
  (OkVswhereEnv VswhereEnv)
  (ErrVswhereEnv String))

(define (read-env-value [name : (& str)]) : String
  (match (env.get name)
    [(EnvNoString) ""]
    [(EnvSomeString value) value]))

;: Build the exact environment passed to `vswhere.exe`.
;: vswhere's Setup Configuration COM server requires `ProgramData` to locate
;: `%ProgramData%\Microsoft\VisualStudio\Packages\_Instances` (and `SystemRoot`
;: for Windows COM). All `VS*`/`LIB`/`INCLUDE`/`PATH` variables stay excluded.
(define (build-vswhere-env
  [program-data : (& str)]
  [system-root : (& str)]
  [require-program-data : bool]) : ResultVswhereEnv
  (when
    (and require-program-data (= (string.string-length program-data) 0))
    (return
      (ErrVswhereEnv
        "vswhere requires non-empty ProgramData environment variable")))
  (let
    [extra : svec.Vec (svec.new)]
    [names : svec.Vec (svec.new)]
    [values : svec.Vec (svec.new)]
    (when
      (> (string.string-length program-data) 0)
      (svec.push-ref! (&mut extra) "ProgramData")
      (svec.push-ref! (&mut names) "ProgramData")
      (svec.push-ref! (&mut values) (string.copy program-data)))
    (when
      (> (string.string-length system-root) 0)
      (svec.push-ref! (&mut extra) "SystemRoot")
      (svec.push-ref! (&mut names) "SystemRoot")
      (svec.push-ref! (&mut values) (string.copy system-root)))
    (OkVswhereEnv (VswhereEnv extra names values))))

;: Run the trusted, caller-named vswhere with the fixed argv and only
;: `ProgramData` (and `SystemRoot` when set), then parse and select one
;: installation.
(define (run-vswhere
  [authority : probe.ProbeAuthority]
  [path : (& str)]
  [scratch : (& str)]
  [family : (& f t.WindowsToolFamily)]
  [prerelease : bool]
  [wanted : (& str)]) : ResultVsDiscovery
  (let
    [program-data : String (read-env-value "ProgramData")]
    [system-root : String (read-env-value "SystemRoot")]
    [require-program-data : bool (cfg windows true false)]
    (match (build-vswhere-env
      (& program-data)
      (& system-root)
      require-program-data)
      [(ErrVswhereEnv message) (ErrVsDiscovery message)]
      [(OkVswhereEnv venv)
        (let
          [limits : probe.ProbeLimits (probe.default-limits)]
          (set! limits.probe-count 1)
          (set! limits.stdout-bytes 8388608)
          (match (probe.open-session
            authority
            path
            scratch
            limits
            venv.extra-env-names)
            [(ErrProbeSession failure)
              (ErrVsDiscovery (probe.failure-message (& failure)))]
            [(OkProbeSession opened)
              (with
                ([session opened probe.cleanup-probe-session])
                (match (probe.run
                  (&mut session)
                  (&
                    (probe.request
                      (vswhere.vswhere-argv family prerelease)
                      venv.env-names
                      venv.env-values
                      "")))
                  [(ProbeErr failure)
                    (ErrVsDiscovery (probe.failure-message (& failure)))]
                  [(ProbeOk transcript)
                    (match (probe.finish (& session))
                      [(ErrProbeProvenance failure)
                        (ErrVsDiscovery (probe.failure-message (& failure)))]
                      [(OkProbeProvenance provenance)
                        (match (vswhere.parse-instances
                          (& (byte_buf.to-string transcript.stdout))
                          family
                          prerelease)
                          [(ErrVsInstances text) (ErrVsDiscovery text)]
                          [(OkVsInstances instances)
                            (match (vswhere.select-instance
                              (& instances)
                              wanted)
                              [(ErrVsInstance text) (ErrVsDiscovery text)]
                              [(OkVsInstance chosen)
                                (OkVsDiscovery
                                  chosen
                                  provenance.probes
                                  provenance.output-bytes
                                  provenance.elapsed-ms)])])])]))]))])))

;: Typed `.drectve` evidence of one compile-only probe object: exactly one
;: checked AMD64 object with exactly one `.drectve`, holding only
;: `/DEFAULTLIB` and `/FAILIFMISMATCH` rows. The importer judges the rows.
(define (object-evidence [mode : i64] [data : (& d (__tl_dyn-array u8))]) : ResultEvidence
  (match (cor.read data (& (cor.default-limits)))
    [(Object object)
      (let
        [found : i64 -1]
        (for [i (iterator.range 0 object.sections.len)]
          (when
            (string.eq (& (array-ref object.sections.slots i).name) ".drectve")
            (when
              (>= found 0)
              (return
                (ErrEvidence "probe object has more than one .drectve section")))
            (set! found i)))
        (when
          (< found 0)
          (return (ErrEvidence "probe object has no .drectve section")))
        (let
          [h (& (array-ref object.sections.slots found))]
          [section : dr.CoffDirectiveSection
            (dr.CoffDirectiveSection
              "probe"
              (+ found 1)
              ".drectve"
              h.characteristics
              h.relocation-count
              h.line-count)]
          (match (dr.read-directives
            (& section)
            data
            h.offset
            h.size
            (& (dr.default-limits)))
            [(Err error) (ErrEvidence (string.copy (& error.message)))]
            [(Ok records)
              (let
                [libs : svec.Vec (svec.new)]
                [mismatches : svec.Vec (svec.new)]
                (for [i (iterator.range 0 records.len)]
                  (match (& (array-ref records.slots i).directive)
                    [(DefaultLib name)
                      (svec.push-ref! (&mut libs) (string.copy name))]
                    [(FailIfMismatch key value)
                      (svec.push-ref!
                        (&mut mismatches)
                        (str_cat.str-cat
                          (string.copy key)
                          "="
                          (string.copy value)))]
                    [_
                      (return
                        (ErrEvidence
                          (str_cat.str-cat
                            "probe object carries an unexpected directive: "
                            (string.copy
                              (& (array-ref records.slots i).spelling)))))]))
                (OkEvidence
                  (t.WindowsDirectiveEvidence
                    (wi.mode-of mode)
                    (host.to-array (& libs))
                    (host.to-array (& mismatches)))))])))]
    [(ShortImport)
      (ErrEvidence "probe output is an import member, not an object")]
    [(Failed error) (ErrEvidence (cor.describe (& error)))]))

(defstruct ProbeEnv
  (extra-env-names svec.Vec)
  (env-names svec.Vec)
  (env-values svec.Vec))

;; Replace `/` separators with `\` for Windows command-line arguments that
;; interpret `/` as an option prefix (MSVC `cl.exe`).
(define (backslash-path [raw : (& str)]) : String
  (let
    [length : i64 (string.string-length raw)]
    [buf : byte_buf.ByteBuf (byte_buf.new)]
    (for [i (iterator.range 0 length)]
      (let
        [c : i64 (cast (string.string-ref raw i) : i64)]
        (set!
          buf
          (byte_buf.push
            buf
            (cast
              (if (= c 47)
                92
                c)
              : u8)))))
    (byte_buf.to-string buf)))

;: Build the exact environment passed to the CRT probe compiler.
;: MSVC `cl.exe` needs `SystemRoot` to resolve system DLLs (it does not expand
;: `%SystemRoot%` itself) and writable `TMP`/`TEMP` for intermediate files.
;: `PATH`, `INCLUDE`, `LIB`, `VS*`, `CL` and `_CL_` stay excluded.
(define (build-probe-env [temp-dir : (& str)] [system-root : (& str)]) : ProbeEnv
  (let
    [extra : svec.Vec (svec.new)]
    [names : svec.Vec (svec.new)]
    [values : svec.Vec (svec.new)]
    [temp-path : String (backslash-path temp-dir)]
    (svec.push-ref! (&mut extra) "TMP")
    (svec.push-ref! (&mut names) "TMP")
    (svec.push-ref! (&mut values) (string.copy (& temp-path)))
    (svec.push-ref! (&mut extra) "TEMP")
    (svec.push-ref! (&mut names) "TEMP")
    (svec.push-ref! (&mut values) (string.copy (& temp-path)))
    (when
      (> (string.string-length system-root) 0)
      (svec.push-ref! (&mut extra) "SystemRoot")
      (svec.push-ref! (&mut names) "SystemRoot")
      (svec.push-ref! (&mut values) (string.copy system-root)))
    (ProbeEnv extra names values)))

(define probe-source : String
  "int typelisp_probe(void) { return 0; }\n")

(define (mode-switch [mode : i64]) : String
  (cond [(= mode 0) "/MD"] [(= mode 1) "/MDd"] [(= mode 2) "/MT"] [else "/MTd"]))

(define (probe-mode-argv [mode : i64] [object : (& str)] [source : (& str)]) : svec.Vec
  (let
    [argv : svec.Vec (svec.new)]
    [fixed : (Array String 3) (array "/c" "/nologo" "/TC")]
    [object-path : String (backslash-path object)]
    [source-path : String (backslash-path source)]
    (for [item (& fixed)]
      (svec.push-ref! (&mut argv) (string.copy item)))
    (svec.push-ref! (&mut argv) (mode-switch mode))
    (svec.push-ref!
      (&mut argv)
      (str_cat.str-cat "/Fo" (string.copy (& object-path))))
    (svec.push-ref! (&mut argv) source-path)
    argv))

;; Remove leftover compiler temp files and `dir`, returning whether both the
;; files and the directory are gone.
(define (remove-probe-temp [dir : (& str)]) : bool
  (let
    [names : svec.Vec (svec.new)]
    [problem : String (list-dir dir (&mut names))]
    (if (> (string.string-length (& problem)) 0)
      false
      (let
        [ok : bool true]
        (for [i (iterator.range 0 (svec.len (& names)))]
          (let
            [entry : String (host.child dir (& (svec.get (& names) i "")))]
            (match (fs.try-remove-file-if-exists (& entry))
              [(OkIoUnit) unit]
              [(ErrIoUnit _) (set! ok false)])))
        (and
          ok
          (match (fs.try-remove-dir dir)
            [(OkIoUnit) true]
            [(ErrIoUnit _) false]))))))

(define (probe-mode
  [session : (&mut probe.ProbeSession)]
  [private : (& str)]
  [probe-env : (& ProbeEnv)]
  [mode : i64]) : ResultEvidence
  (let
    [source : String (host.child private "probe.c")]
    [object : String
      (host.child private (& (str_cat.str-cat (wi.mode-key mode) ".obj")))]
    [argv : svec.Vec (probe-mode-argv mode (& object) (& source))]
    (let
      [result : ResultEvidence
        (match (probe.run
          session
          (&
            (probe.request
              argv
              (svec.clone-vec (& probe-env.env-names))
              (svec.clone-vec (& probe-env.env-values))
              "")))
          [(ProbeErr failure) (ErrEvidence (probe.failure-message (& failure)))]
          [(ProbeOk _)
            (if (> (fs.file-size (& object)) max-object-bytes)
              (ErrEvidence "probe object exceeds its byte cap")
              (match (io.try-read-file (& object))
                [(ErrIoBytes _) (ErrEvidence "probe object cannot be read")]
                [(OkIoBytes bytes)
                  (object-evidence mode (& (byte_buf.to-array bytes)))]))])]
      (match (fs.try-remove-file-if-exists (& object))
        [(OkIoUnit) result]
        [(ErrIoUnit _) (ErrEvidence "probe object could not be removed")]))))

;: Run the fixed four-mode compile-only CRT probe matrix with the pinned
;: compiler in a private directory under `scratch`, removed on every path.
;: The rows come with the compiler pin the session held from acquisition to
;: its final revalidation; `import-layout` requires its own pin to equal it.
(define (probe-crt
  [authority : probe.ProbeAuthority]
  [compiler : (& str)]
  [scratch : (& str)]
  [modes : (& m (Array bool 4))]) : ResultEvidenceRows
  (when
    (not (fs.path-absolute? scratch))
    (return (ErrEvidenceRows "scratch directory must be absolute")))
  (match (fs.try-create-temp-dir-in scratch "typelisp-crt-probe")
    [(ErrIoString _)
      (ErrEvidenceRows
        "a private probe directory could not be created in scratch")]
    [(OkIoString private)
      (let
        [source : String (host.child (& private) "probe.c")]
        [temp-dir : String (host.child (& private) "tmp")]
        [system-root : String (read-env-value "SystemRoot")]
        [probe-env : ProbeEnv (build-probe-env (& temp-dir) (& system-root))]
        [limits : probe.ProbeLimits (probe.default-limits)]
        [rows : (__tl_dyn-array t.WindowsDirectiveEvidence)
          (__tl_make-array t.WindowsDirectiveEvidence 0)]
        [error : String ""]
        [temp-created : bool false]
        [compiler-facts : probe.ImageFacts (probe.image-failure "")]
        [probes : i64 0]
        [output-bytes : i64 0]
        [elapsed-ms : i64 0]
        (set! limits.probe-count 4)
        (cond
          [(not
              (match (fs.try-mkdir (& temp-dir))
                [(OkIoUnit) true]
                [(ErrIoUnit _) false]))
            (set! error "the probe temp directory could not be created")]
          [else
            (set! temp-created true)
            (if (not (host.write-new (& source) (& probe-source)))
              (set! error "the probe source could not be created")
              (match (probe.open-session
                authority
                compiler
                (& private)
                limits
                (svec.clone-vec (& probe-env.extra-env-names)))
                [(ErrProbeSession failure)
                  (set! error (probe.failure-message (& failure)))]
                [(OkProbeSession opened)
                  (with
                    ([session opened probe.cleanup-probe-session])
                    (let
                      [count : i64 0]
                      (for [m (iterator.range 0 4)]
                        (when (array-ref modes m) (set! count (+ count 1))))
                      (set!
                        rows
                        (__tl_make-array t.WindowsDirectiveEvidence count))
                      (set! count 0)
                      (for [m (iterator.range 0 4)]
                        (when
                          (and
                            (array-ref modes m)
                            (= (string.string-length (& error)) 0))
                          (match (probe-mode
                            (&mut session)
                            (& private)
                            (& probe-env)
                            m)
                            [(ErrEvidence text) (set! error text)]
                            [(OkEvidence row)
                              (set! (array-ref rows count) row)
                              (set! count (+ count 1))])))
                      (match (probe.finish (& session))
                        [(ErrProbeProvenance failure)
                          (when
                            (= (string.string-length (& error)) 0)
                            (set! error (probe.failure-message (& failure))))]
                        [(OkProbeProvenance provenance)
                          (set! probes provenance.probes)
                          (set! output-bytes provenance.output-bytes)
                          (set! elapsed-ms provenance.elapsed-ms)
                          (set!
                            compiler-facts
                            (probe.ImageFacts
                              true
                              ""
                              session.pinned.size
                              (string.copy (& session.pinned.digest))
                              session.pinned.device
                              session.pinned.file))])))]))])
        (let
          [cleaned : bool
            (and
              (match (fs.try-remove-file-if-exists (& source))
                [(OkIoUnit) true]
                [(ErrIoUnit _) false])
              (if temp-created
                (remove-probe-temp (& temp-dir))
                true)
              (match (fs.try-remove-dir (& private))
                [(OkIoUnit) true]
                [(ErrIoUnit _) false]))]
          (cond
            [(> (string.string-length (& error)) 0) (ErrEvidenceRows error)]
            [(not cleaned)
              (ErrEvidenceRows
                "the private probe directory could not be removed")]
            [else
              (OkEvidenceRows
                rows
                compiler-facts
                probes
                output-bytes
                elapsed-ms)])))]))

(define (hex [content : (& c n.ContentIdentity)]) : String
  (let
    [digits : String "0123456789abcdef"]
    [out : text_buf.TextBuf (text_buf.empty)]
    (for [k (iterator.range 0 32)]
      (let
        [b : i64 (cast (array-ref content.sha256 k) : i64)]
        (text_buf.append! out (string.substring (& digits) (/ b 16) 1))
        (text_buf.append!
          out
          (string.substring (& digits) (- b (* 16 (/ b 16))) 1))))
    (text_buf.render out)))

(define (reason-key [reason : (& r n.CapabilityReason)]) : String
  (match reason
    [(n.Implemented) "implemented"]
    [(n.CompilerFreestandingOnly) "compiler-freestanding-only"]
    [(n.TargetMismatch) "target-mismatch"]
    [(n.RequiresSealedRuntime) "requires-sealed-runtime"]
    [(n.RequiresTargetConsumer) "requires-target-consumer"]
    [(n.NotImplemented) "not-implemented"]
    [(n.ExternalAdapterOnly) "external-adapter-only"]
    [(n.UnsupportedHardening) "unsupported-hardening"]))

;: Canonical text of an import: request facts, pinned files, every
;: profile's identity, and the operational root bindings last.
(define (render [value : (& v WindowsImport)]) : String
  (let
    [out : text_buf.TextBuf (text_buf.empty)]
    [request (& value.request)]
    (text_buf.append!
      out
      (str_cat.str-cat
        "schema 1\nfamily "
        (match request.family
          [(t.FamilyLlvm) "llvm"]
          [_ "msvc"])
        "\ntoolset "
        (string.copy (& request.toolset-version))
        "\nsdk "
        (string.copy (& request.sdk-version))
        "\n"))
    (for [i (iterator.range 0 (array-length (& request.files)))]
      (let
        [file (& (array-ref request.files i))]
        [seen (& (array-ref value.binding.observations i))]
        (text_buf.append!
          out
          (str_cat.str-cat
            "file "
            (string.copy (& file.id))
            " "
            (string.copy (& file.root-id))
            " "
            (host.quoted (& file.relative))
            " size "
            (string.int->string (cast seen.size : i64))
            " sha256 "
            (hex (& seen.content))
            "\n"))))
    (match (& value.outcome)
      [(t.ErrWindowsImport error)
        (text_buf.append!
          out
          (str_cat.str-cat
            "error "
            (string.copy (& error.field))
            ": "
            (string.copy (& error.detail))
            "\n"))]
      [(t.OkWindowsImport result)
        (for [i (iterator.range 0 (array-length (& result.profiles)))]
          (let
            [row (& (array-ref result.profiles i))]
            [key : String
              (wi.profile-mode
                (wi.mode-index (& row.mode))
                (% i wi.output-count))]
            (text_buf.append!
              out
              (match (& row.status)
                [(t.WindowsProfile profile frame identity)
                  (str_cat.str-cat
                    "profile "
                    (string.copy (& profile.id))
                    " bytes "
                    (string.int->string (array-length frame))
                    " sha256 "
                    (hex identity)
                    "\n")]
                [(t.WindowsNotSupported reason)
                  (str_cat.str-cat
                    "profile "
                    key
                    " unsupported "
                    (reason-key reason)
                    "\n")]))))])
    (for [i (iterator.range 0 (array-length (& value.binding.roots)))]
      (let
        [row (& (array-ref value.binding.roots i))]
        (text_buf.append!
          out
          (str_cat.str-cat
            "root "
            (string.copy (& row.root-id))
            " "
            (host.quoted (& row.host-path))
            "\n"))))
    (text_buf.render out)))

;: Whether the import produced profiles; its error text otherwise.
(define (import-error [value : (& v WindowsImport)]) : String
  (match (& value.outcome)
    [(t.ErrWindowsImport error)
      (str_cat.str-cat
        (string.copy (& error.field))
        ": "
        (string.copy (& error.detail)))]
    [(t.OkWindowsImport _) ""]))