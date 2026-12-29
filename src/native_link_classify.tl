;; One-shot native-link route classification (#7424): lower all ordered link
;; facts, validate and canonical-round-trip the manifest/profile, classify the
;; complete job once as internal, external, or rejected before creating or
;; truncating any output, and carry a typed primary + private-scratch
;; side-artifact inventory for transactional publication (#7411).
;;
;; Auto mode depends strictly on the validated manifest/profile capability
;; contract, never on ambient PATH/CC/LIB/msvc.find-tool discovery, partial
;; execution, or whether archive inputs happen to be nonempty.
(import compiler_backend_state as be_state)
(import native_link_facts as nlf)
(import native_link_lower as lower)
(import native_link_manifest_codec as codec)
(import native_link_manifest_core as core)
(import native_link_manifest_profiles as profiles)
(import native_link_manifest_records as records)
(import native_link_manifest_types as n)
(import native_tool_config_core as native_tools)
(import stdlib.clone as clone_gen)
(import stdlib.iterator)
(import stdlib.str_cat)
(import stdlib.string)

(defenum LinkRoute
  (InternalStaticElf)
  (InternalDynamicElf)
  (InternalStaticPe)
  (ExternalLinuxFreestanding)
  (ExternalWindowsSealed)
  (RejectedLink))

(clone_gen.gen-clone LinkRoute)

(defenum LinkRejectKind
  (NoRejection)
  (UnsupportedFormat)
  (UnsupportedSemanticField)
  (UnsealedInput)
  (ExternalCompatibilityArg)
  (ValidationFailed))

(clone_gen.gen-clone LinkRejectKind)

(define (reject-kind-name [kind : (& LinkRejectKind)]) : String
  (match kind
    [(NoRejection) "ok"]
    [(UnsupportedFormat) "unsupported-format"]
    [(UnsupportedSemanticField) "unsupported-semantic-field"]
    [(UnsealedInput) "unsealed-input"]
    [(ExternalCompatibilityArg) "external-compatibility-arg"]
    [(ValidationFailed) "validation-failed"]))

(define (route-name [route : (& LinkRoute)]) : String
  (match route
    [(InternalStaticElf) "typelisp-static-elf-v1"]
    [(InternalDynamicElf) "typelisp-dynamic-elf-v1"]
    [(InternalStaticPe) "typelisp-static-pe-v1"]
    [(ExternalLinuxFreestanding) "external-linux-freestanding-v1"]
    [(ExternalWindowsSealed) "external-windows-sealed-v1"]
    [(RejectedLink) "rejected"]))

;; Typed output + private-scratch side-artifact inventory handed to #7411
;; transactional publication.
(defstruct NativeArtifactInventory
  (primary-path String)
  (debug-path String)
  (implib-path String)
  (exp-path String)
  (scratch-manifest-res String)
  (scratch-runtime-obj String)
  (scratch-cwd String))

(clone_gen.gen-clone NativeArtifactInventory)

(define (empty-inventory [primary : (& str)]) : NativeArtifactInventory
  (NativeArtifactInventory (string.copy primary) "" "" "" "" "" ""))

;; One-shot classification outcome for a complete output link job.
(defstruct ClassifiedLinkJob
  (route LinkRoute)
  (mode native_tools.LinkMode)
  (manifest-bytes (__tl_dyn-array u8))
  (reject-kind LinkRejectKind)
  (reject-message String)
  (diagnostics (__tl_dyn-array lower.LowerDiagnostic))
  (classify-count i64))

(define (backend-choice [mode : (& native_tools.LinkMode)]) : core.NativeBackendChoice
  (match mode
    [(native_tools.LinkModeAuto) (core.AutoBackend)]
    [(native_tools.LinkModeInternal) (core.InternalBackend)]
    [(native_tools.LinkModeExternal) (core.ExternalBackend)]))

(define (rejected-job
  [mode : native_tools.LinkMode]
  [kind : LinkRejectKind]
  [event-id : String]
  [field : String]
  [message : String]) : ClassifiedLinkJob
  (let
    [diags : (__tl_dyn-array lower.LowerDiagnostic)
      (__tl_make-array lower.LowerDiagnostic 1)]
    (set!
      (array-ref diags 0)
      (lower.LowerDiagnostic
        (reject-kind-name (& kind))
        event-id
        field
        (string.copy (& message))))
    (ClassifiedLinkJob
      (RejectedLink)
      mode
      (__tl_make-array u8 0)
      kind
      message
      diags
      1)))

(define (rejected-with-diagnostics
  [mode : native_tools.LinkMode]
  [kind : LinkRejectKind]
  [message : String]
  [diags : (__tl_dyn-array lower.LowerDiagnostic)]) : ClassifiedLinkJob
  (ClassifiedLinkJob
    (RejectedLink)
    mode
    (__tl_make-array u8 0)
    kind
    message
    diags
    1))

;; Whether `facts` declare inputs that require a Linux C-runtime dynamic
;; executable profile (`Library`, `SearchPath`, or `RawArg`). Static archives
;; alone are freestanding and never switch Linux to a C-runtime route.
(define (linux-needs-c-runtime? [facts : (& nlf.NativeLinkFacts)]) : bool
  (or
    (nlf.native-link-has? facts (nlf.NativeLinkKind.Library))
    (nlf.native-link-has? facts (nlf.NativeLinkKind.SearchPath))
    (nlf.native-link-has? facts (nlf.NativeLinkKind.RawArg))))

;; Whether `facts` include at least one package dependency static archive.
(define (has-dependency-archive? [facts : (& nlf.NativeLinkFacts)]) : bool
  (any? [row (& facts.rows)]
    (and
      (nlf.native-link-kind? row (& (nlf.NativeLinkKind.Archive)))
      (match (& row.origin)
        [(nlf.NativeLinkOrigin.DependencyArchive _ _) true]
        [_ false]))))

(define (encode-lowered-bytes [lowered : (& lower.Lowered)]) : (__tl_dyn-array
    u8)
  (let
    [limits : core.NativeLinkLimits (lower.lower-limits)]
    (match (records.encode-manifest-record
      (& lowered.input.manifest)
      (& limits.wire))
      [(codec.NativeBytes data) data]
      [_ (__tl_make-array u8 0)])))

(define (diagnostics-from-validation
  [input : (& n.NativeLinkSemanticInput)]
  [v : (& v core.NativeLinkValidation)]) : (__tl_dyn-array
    lower.LowerDiagnostic)
  (let
    [diags : (__tl_dyn-array lower.LowerDiagnostic)
      (__tl_make-array lower.LowerDiagnostic v.count)]
    [event-count : i64 (array-length (& input.manifest.events))]
    (for [i (iterator.range 0 v.count)]
      (let
        [d : (& v core.NativeLinkDiagnostic) (& (array-ref v.diagnostics i))]
        [eid : String
          (if (and (>= d.event-ordinal 0) (< d.event-ordinal event-count))
            (string.copy
              (& (array-ref input.manifest.events d.event-ordinal).id))
            "manifest")]
        (set!
          (array-ref diags i)
          (lower.LowerDiagnostic
            (core.reason-name (& d.reason))
            eid
            (string.copy (& d.field))
            (string.copy (& d.detail))))))
    diags))

(define (classify-reject-kind-from-validation
  [v : (& core.NativeLinkValidation)]) : LinkRejectKind
  (for [i (iterator.range 0 v.count)]
    (match (& (array-ref v.diagnostics i).reason)
      [(or (core.ExternalOnly) (core.AutoCannotPreserve))
        (return (ExternalCompatibilityArg))]
      [(or (core.InvalidTarget) (core.InvalidOutput) (core.InvalidVersion))
        (return (UnsupportedFormat))]
      [(or (core.UnknownRoot) (core.InvalidPath) (core.ProfileMismatch))
        (return (UnsealedInput))]
      [(or (core.MissingCapability) (core.UnsupportedCapability)
           (core.InvalidControl) (core.InvalidRuntime))
        (return (UnsupportedSemanticField))]
      [_ unit]))
  (ValidationFailed))

;: Validate, canonical-round-trip, and classify a complete link job exactly
;: once before output creation.
;:
;: `windows-libs-local?` reports whether every Windows `Library` / `SearchPath`
;: row resolved beneath declared search directories without ambient `LIB`;
;: `windows-reason` names the first unresolved Windows library/search/raw-arg
;: when `windows-libs-local?` is false.
(define (classify-once
  [tools : (& native_tools.SourceToolBindings)]
  [target : be_state.CompilerBackendTarget]
  [facts : (& nlf.NativeLinkFacts)]
  [debug? : bool]
  [windows-libs-local? : bool]
  [windows-reason : (& str)]) : ClassifiedLinkJob
  (let
    [windows? : bool
      (match target
        [(be_state.Windows) true]
        [(be_state.Linux) false])]
    [mode : native_tools.LinkMode
      (native_tools.clone-link-mode (& tools.link-mode))]
    [faults : (__tl_dyn-array lower.LowerDiagnostic)
      (lower.link-faults facts windows?)]
    (when
      (> (array-length (& faults)) 0)
      (return
        (rejected-with-diagnostics
          mode
          (ValidationFailed)
          (lower.link-fault facts windows?)
          faults)))
    ;; A rejected or unresolved toolchain selection fails deterministically
    ;; before any route runs or output is created.
    (let
      [sel-problem : String (native_tools.selection-problem tools)]
      (unless
        (string.eq (& sel-problem) "")
        (return
          (rejected-job
            mode
            (UnsealedInput)
            "manifest"
            "toolchain.profile"
            (str_cat.str-cat "Error: " sel-problem)))))
    (let
      [limits : core.NativeLinkLimits (lower.lower-limits)]
      [objects : (__tl_dyn-array String) (__tl_make-array String 0)]
      (if (not windows?)
        ;; --- Linux x86-64 ---
        (if (linux-needs-c-runtime? facts)
          (let
            [lowered : lower.Lowered
              (match (lower.lower-detailed
                facts
                (profiles.native-inputs-profile false)
                (n.FreestandingStaticExecutable)
                (& objects))
                [(lower.OkDetailed value) value]
                [(lower.ErrDetailed fail)
                  (return
                    (rejected-with-diagnostics
                      mode
                      (ValidationFailed)
                      (str_cat.str-cat "Error: cannot link: " fail.message)
                      fail.diagnostics))])]
            [bytes : (__tl_dyn-array u8) (encode-lowered-bytes (& lowered))]
            (match (& tools.selection)
              [(native_tools.ProfileSealed sealed)
                (cond
                  [(not sealed.is-dynamic)
                    (rejected-job
                      mode
                      (UnsupportedFormat)
                      "manifest"
                      "toolchain.profile"
                      (str_cat.str-cat
                        "Error: dynamic ELF link: toolchain profile "
                        (string.copy (& sealed.source.id))
                        " is not a dyn-nonpie import; a C-runtime link needs one"))]
                  [(match (& mode)
                      [(native_tools.LinkModeExternal) true]
                      [_ false])
                    (rejected-job
                      mode
                      (UnsupportedSemanticField)
                      "manifest"
                      "link.mode"
                      "Error: --link-mode external is not supported for Linux C-runtime links; use auto or internal")]
                  [else
                    (ClassifiedLinkJob
                      (InternalDynamicElf)
                      mode
                      bytes
                      (NoRejection)
                      ""
                      (__tl_make-array lower.LowerDiagnostic 0)
                      1)])]
              [_
                (rejected-job
                  mode
                  (UnsealedInput)
                  "manifest"
                  "toolchain.profile"
                  "Error: dynamic ELF link requires a selected Linux toolchain profile (run `typelisp toolchain discover-linux --store --select dyn-nonpie` or pass `--toolchain-profile <id>`)")]))
          ;; Linux freestanding (objects + 0..N static archives):
          (let
            [profile : n.NativeToolchainProfile
              (if debug?
                (profiles.freestanding-elf-dwarf-profile)
                (profiles.freestanding-profile (n.LinuxX86_64)))]
            [lowered : lower.Lowered
              (match (lower.lower-detailed
                facts
                profile
                (n.FreestandingStaticExecutable)
                (& objects))
                [(lower.OkDetailed value) value]
                [(lower.ErrDetailed fail)
                  (return
                    (rejected-with-diagnostics
                      mode
                      (ValidationFailed)
                      (str_cat.str-cat "Error: cannot link: " fail.message)
                      fail.diagnostics))])]
            [decision : core.NativeCapabilityDecision
              (core.classify-reserved-profile
                (& lowered.input)
                (backend-choice (& mode))
                (& limits))]
            (unless
              decision.validation.ok
              (let
                [diags : (__tl_dyn-array lower.LowerDiagnostic)
                  (diagnostics-from-validation
                    (& lowered.input)
                    (& decision.validation))]
                [rk : LinkRejectKind
                  (classify-reject-kind-from-validation (& decision.validation))]
                (return
                  (rejected-with-diagnostics
                    mode
                    rk
                    (str_cat.str-cat
                      "Error: native link rejected: "
                      (lower.format-diagnostics (& diags)))
                    diags))))
            (let
              [bytes : (__tl_dyn-array u8) (encode-lowered-bytes (& lowered))]
              ;; Multi-CU DWARF merging across dependency archives is not
              ;; supported by the internal static ELF linker; classify once
              ;; onto the sealed external linker in auto/external mode, or
              ;; reject fail-closed in internal/unsealed mode.
              (when
                (and debug? (has-dependency-archive? facts))
                (return
                  (match (& mode)
                    [(native_tools.LinkModeInternal)
                      (rejected-job
                        mode
                        (UnsupportedSemanticField)
                        "manifest"
                        "debug"
                        "Error: --link-mode internal does not support multi-archive DWARF debug links on Linux; select a Linux toolchain profile or build without --debug")]
                    [_
                      (match (& tools.selection)
                        [(native_tools.ProfileSealed sealed)
                          (if sealed.has-linker
                            (ClassifiedLinkJob
                              (ExternalLinuxFreestanding)
                              mode
                              bytes
                              (NoRejection)
                              ""
                              (__tl_make-array lower.LowerDiagnostic 0)
                              1)
                            (rejected-job
                              mode
                              (UnsealedInput)
                              "manifest"
                              "toolchain.profile"
                              (str_cat.str-cat
                                "Error: Linux --debug link with dependency archives requires a linker tool in toolchain profile "
                                (string.copy (& sealed.source.id)))))]
                        [_
                          (rejected-job
                            mode
                            (UnsealedInput)
                            "manifest"
                            "toolchain.profile"
                            "Error: Linux --debug link with dependency archives requires a selected Linux toolchain profile (run `typelisp toolchain discover-linux --store --select dyn-nonpie` or pass `--toolchain-profile <id>`)")])])))
              (match (& decision.representation)
                [(core.InternalRepresentationAvailable)
                  (ClassifiedLinkJob
                    (InternalStaticElf)
                    mode
                    bytes
                    (NoRejection)
                    ""
                    (__tl_make-array lower.LowerDiagnostic 0)
                    1)]
                [(core.ExternalAdapterAdmissionRequired)
                  (match (& tools.selection)
                    [(native_tools.ProfileSealed sealed)
                      (if sealed.has-linker
                        (ClassifiedLinkJob
                          (ExternalLinuxFreestanding)
                          mode
                          bytes
                          (NoRejection)
                          ""
                          (__tl_make-array lower.LowerDiagnostic 0)
                          1)
                        (rejected-job
                          mode
                          (UnsealedInput)
                          "manifest"
                          "toolchain.profile"
                          (str_cat.str-cat
                            "Error: external link requires a linker tool in toolchain profile "
                            (string.copy (& sealed.source.id)))))]
                    [_
                      (rejected-job
                        mode
                        (UnsealedInput)
                        "manifest"
                        "toolchain.profile"
                        "Error: --link-mode external requires a selected Linux toolchain profile (pass `--toolchain-profile <id>` or run `typelisp toolchain select <id>`)")])]
                [(core.UnsupportedRepresentation)
                  (rejected-job
                    mode
                    (UnsupportedSemanticField)
                    "manifest"
                    "manifest"
                    "Error: native link representation unsupported")]))))
        ;; --- Windows x86-64 ---
        (let
          [has-native? : bool
            (or
              (nlf.native-link-has? facts (nlf.NativeLinkKind.Library))
              (nlf.native-link-has? facts (nlf.NativeLinkKind.SearchPath))
              (nlf.native-link-has? facts (nlf.NativeLinkKind.RawArg))
              (nlf.native-link-has? facts (nlf.NativeLinkKind.WindowsResource)))]
          [profile : n.NativeToolchainProfile
            (if has-native?
              (profiles.native-inputs-profile true)
              (profiles.freestanding-profile (n.WindowsX86_64)))]
          [lowered : lower.Lowered
            (match (lower.lower-detailed
              facts
              profile
              (n.FreestandingStaticExecutable)
              (& objects))
              [(lower.OkDetailed value) value]
              [(lower.ErrDetailed fail)
                (return
                  (rejected-with-diagnostics
                    mode
                    (ValidationFailed)
                    (str_cat.str-cat "Error: cannot link: " fail.message)
                    fail.diagnostics))])]
          [bytes : (__tl_dyn-array u8) (encode-lowered-bytes (& lowered))]
          [has-raw-arg? : bool
            (nlf.native-link-has? facts (nlf.NativeLinkKind.RawArg))]
          [win-choice : core.NativeBackendChoice
            (if has-raw-arg?
              (match (& mode)
                [(native_tools.LinkModeInternal) (core.InternalBackend)]
                [_ (core.ExternalBackend)])
              (backend-choice (& mode)))]
          [decision : core.NativeCapabilityDecision
            (core.classify-reserved-profile
              (& lowered.input)
              win-choice
              (& limits))]
          ;; Raw external arguments are rejected fail-closed in internal mode.
          (when
            (and
              has-raw-arg?
              (match (& mode)
                [(native_tools.LinkModeInternal) true]
                [_ false]))
            (let
              [diags : (__tl_dyn-array lower.LowerDiagnostic)
                (if (> decision.validation.count 0)
                  (diagnostics-from-validation
                    (& lowered.input)
                    (& decision.validation))
                  (__tl_make-array
                    (lower.LowerDiagnostic
                      "external-compatibility-arg"
                      "manifest"
                      "event.external-argument"
                      "ExternalCompatibilityArg is rejected fail-closed in internal mode")))]
              (return
                (rejected-with-diagnostics
                  mode
                  (ExternalCompatibilityArg)
                  (str_cat.str-cat
                    "Error: external link plan rejected: unsafe-argument: "
                    (lower.format-diagnostics (& diags)))
                  diags))))
          (unless
            decision.validation.ok
            (let
              [diags : (__tl_dyn-array lower.LowerDiagnostic)
                (diagnostics-from-validation
                  (& lowered.input)
                  (& decision.validation))]
              [rk : LinkRejectKind
                (classify-reject-kind-from-validation (& decision.validation))]
              (return
                (rejected-with-diagnostics
                  mode
                  rk
                  (str_cat.str-cat
                    "Error: native link rejected: "
                    (lower.format-diagnostics (& diags)))
                  diags))))
          (match (& mode)
            [(native_tools.LinkModeInternal)
              (if windows-libs-local?
                (ClassifiedLinkJob
                  (InternalStaticPe)
                  mode
                  bytes
                  (NoRejection)
                  ""
                  (__tl_make-array lower.LowerDiagnostic 0)
                  1)
                (rejected-job
                  mode
                  (UnsupportedSemanticField)
                  "manifest"
                  "link.mode"
                  (str_cat.str-cat
                    "Error: --link-mode internal cannot satisfy "
                    (string.copy windows-reason)
                    "; supply the archive via --link-search or select a sealed Windows toolchain profile")))]
            [(native_tools.LinkModeExternal)
              (match (& tools.selection)
                [(native_tools.ProfileSealed sealed)
                  (if sealed.has-linker
                    (ClassifiedLinkJob
                      (ExternalWindowsSealed)
                      mode
                      bytes
                      (NoRejection)
                      ""
                      (__tl_make-array lower.LowerDiagnostic 0)
                      1)
                    (rejected-job
                      mode
                      (UnsealedInput)
                      "manifest"
                      "toolchain.profile"
                      (str_cat.str-cat
                        "Error: external link requires a linker tool in toolchain profile "
                        (string.copy (& sealed.source.id)))))]
                [_
                  (rejected-job
                    mode
                    (UnsealedInput)
                    "manifest"
                    "toolchain.profile"
                    "Error: --link-mode external requires a selected Windows toolchain profile (run `typelisp toolchain discover-windows --store` or `typelisp toolchain import-windows --store`)")])]
            [(native_tools.LinkModeAuto)
              (if windows-libs-local?
                (ClassifiedLinkJob
                  (InternalStaticPe)
                  mode
                  bytes
                  (NoRejection)
                  ""
                  (__tl_make-array lower.LowerDiagnostic 0)
                  1)
                (match (& tools.selection)
                  [(native_tools.ProfileSealed sealed)
                    (if sealed.has-linker
                      (ClassifiedLinkJob
                        (ExternalWindowsSealed)
                        mode
                        bytes
                        (NoRejection)
                        ""
                        (__tl_make-array lower.LowerDiagnostic 0)
                        1)
                      (rejected-job
                        mode
                        (UnsealedInput)
                        "manifest"
                        "toolchain.profile"
                        (str_cat.str-cat
                          "Error: external link requires a linker tool in toolchain profile "
                          (string.copy (& sealed.source.id)))))]
                  [_
                    (rejected-job
                      mode
                      (UnsealedInput)
                      "manifest"
                      "toolchain.profile"
                      (str_cat.str-cat
                        "Error: Windows external link for "
                        (string.copy windows-reason)
                        " requires a selected toolchain profile (run `typelisp toolchain discover-windows --store` or `typelisp toolchain import-windows --store`, then `--toolchain-profile <id>` or `typelisp toolchain select <id>`)"))]))]))))))