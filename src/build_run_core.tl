(import package_archive as pa)
(import build_artifact_transaction as txn)
(import build_consumer_snapshot as snap)
(import build_package_generation as pg)
(import stdlib.fs_rooted as rooted)
(import toolchain_profile_revalidate as rv)
(import compiler_backend_runtime_common as runtime_common)
(import package_lock_core as package_edit)
(import package_cache_core)
(import cli_event_core as events)
(import compiler_diagnostic as cdiag)
(import package_source_core)
(import user_config_core as user_config)
(import native_tool_config_core as native_tools)
(import external_link_plan as external_plan)
(import external_link_plan_windows as win_plan)
(import external_link_plan_exec as external_exec)
(import build_native_dynamic_link as native_dynamic)
(import (vector.vector load.ResolvedCompilerOrigin core) as worker_origins)
(import package_profile_core as pkg_profile)
(import native_link_facts as nlf)
(import native_link_lower as native_lower)
(import native_link_classify as link_classify)
(import native_link_manifest_builder as native_builder)
(import native_link_manifest_profiles as native_profiles)
(import native_link_manifest_types as native_types)
(import stdlib.crypto_sha256 as sha256)

;; build_run_core.tl - Shared selfhost source build/run execution helpers.
(import stdlib.clone as clone_gen)
(import compiler_backend_program_facts as be_facts)
(import compiler_backend_state as be_state)
(import stdlib.iterator)
(import cli_option_core as cli_option)
(import compiler_target_cfg_core as target_cfg)
(import stdlib.vector)
(import (vector.vector String) as cli_svec)
(import compiler_driver_core)
(import compiler_check_core)
(import compiler_cfg_core as cfg_core)
(import compiler_lower)
(import stdlib.arena)
(import compiler_backend as backend)
(import compiler_archive as archive)
(import compiler_object_archive as archive_object)
(import compiler_assemble_linux_x64 as linux_asm)
(import linker_elf_static as static_elf)
(import compiler_opt_level as opt_level)
(import compiler_optimize as opt)
(import linker_pe_static as static_pe)
(import linker_pe_manifest as pe_manifest)
(import linker_pe_pair as pe_pair)
(import linker_static_graph as link_graph)
(import compiler_assemble_windows_x64 as windows_asm)
(import compiler_x64_mir_object as mir_obj)
(import compiler_x64_mir_print as mir_print)
(import compiler_ast_types as ast)
(import compiler_ir_types as ir)
(import compiler_builtin_ids as cbi)
(import compiler_intern as ci)
(import compiler_load as load)
(import tli_cli_core as tli_cli)
(import package_dep_core)
(import package_policy_core as pkg_policy)
(import compiler_runtime_bindings as runtime_bindings)
(import stdlib.byte_buf)
(import stdlib.json)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.process)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import sym_i64_env)

(cfg
  embedded-stdlib-tlci
  (include-bin windows-runtime "../target/embedded-stdlib-tlci/stdlib.tlci.obj"))

(define (source-tool-windows-runtime [selected : bool]) : (__tl_dyn-array u8)
  (if selected
    (cfg
      embedded-stdlib-tlci
      (byte_buf.to-array
        (byte_buf.from-bytes
          (__tl_bytes-view windows-runtime 0 (array-length windows-runtime))))
      (io.panic "missing embedded Windows runtime"))
    (__tl_make-array u8 0)))

(defenum SourceToolCommandStatus
  (:must-use)
  (Ok)
  (Err String))

(clone_gen.gen-clone SourceToolCommandStatus)

;; A package build defers SIGINT/SIGTERM (or Windows console events) around
;; its native link. `Cancel` carries that scope's registration and query so
;; the host tool runs contained and is reaped when cancellation arrives.
(defenum SourceToolCancel
  (NoCancel)
  (Cancel i64 (-> i64 bool)))

(defenum SourceToolCancellableOutcome
  (:must-use)
  (ToolFinished process.ResultProcessOutput)
  (ToolInterrupted))

(define source-tool-cancel-poll-ms : i64
  20)
(define source-tool-interrupted-message : String
  "build: native link interrupted")

(defenum ResultSourceToolCommand
  (:must-use)
  (Ok process.ProcessCommand)
  (Err String))

(defenum ResultSourceToolString
  (:must-use)
  (Ok String)
  (Err String))

(clone_gen.gen-clone ResultSourceToolString)

(defenum ResultSourceToolTarget
  (:must-use)
  (Ok be_state.CompilerBackendTarget)
  (Err String))

(defenum ResultSourceToolBackendMode
  (:must-use)
  (Ok be_state.CompilerBackendMode)
  (Err String))

;; What a link takes beyond its object: every declared native input, and the
;; Windows manifest.
(defstruct SourceToolNativeLink
  (facts nlf.NativeLinkFacts)
  (win64-runtime bool)
  ;; Declared Windows application manifest policy (`Unset` means `Default`).
  ;; Manifest schema v1 has no event for it, so it is outside the canonical
  ;; bytes: a freshness key made from them (#7424) must add this field.
  (windows-manifest load.CompilerPkgWindowsManifest)
  ;; Who declared `windows-manifest`.
  (windows-manifest-origin nlf.NativeLinkOrigin)
  ;; Where `--link-explain` writes the link's explanation, or "".
  (explain-path String))

(define (clone-source-tool-link-inputs [inputs : (& SourceToolNativeLink)])
  (:cold) : SourceToolNativeLink
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (nlf.native-link-facts-extend! (&mut facts) (& inputs.facts) false "")
    (set! facts.root-package (string.copy (& inputs.facts.root-package)))
    (set! facts.root-path (string.copy (& inputs.facts.root-path)))
    (SourceToolNativeLink
      facts
      inputs.win64-runtime
      (load.clone-compiler-pkg-windows-manifest (& inputs.windows-manifest))
      (nlf.clone-native-link-origin (& inputs.windows-manifest-origin))
      (string.copy (& inputs.explain-path)))))

(define (source-tool-target-name [target : be_state.CompilerBackendTarget])
  (:cold) : String
  (be_state.compiler-backend-target-triple target))

(define (source-tool-default-target)
  (:cold) : be_state.CompilerBackendTarget
  (source-tool-backend-target (target_cfg.compiler-target-cfg-host)))

(define (source-tool-backend-target [target : target_cfg.CompilerTargetCfg])
  (:cold) : be_state.CompilerBackendTarget
  (match target
    [(Linux) (Linux)]
    [(Windows) (Windows)]))

(define (source-tool-backend-target-cfg
  [target : be_state.CompilerBackendTarget])
  (:cold) : target_cfg.CompilerTargetCfg
  (match target
    [(Linux) (target_cfg.CompilerTargetCfg.Linux)]
    [(Windows) (target_cfg.CompilerTargetCfg.Windows)]))

(define (source-tool-backend-mode [mode : cli_option.CliBackendMode])
  (:cold) : be_state.CompilerBackendMode
  (match mode
    [(Scalar) (Scalar)]
    [(Sse2) (Sse2)]
    [(Avx2) (Avx2)]
    [(Avx512) (Avx512)]))

(define (source-tool-parse-target [value : String])
  (:cold) : ResultSourceToolTarget
  (match (cli_option.cli-option-target value)
    [(Ok target) (Ok (source-tool-backend-target target))]
    [(Err message) (Err message)]))

(define (source-tool-args-append
  [args : process.ProcessStringList]
  [value : (& str)])
  (:cold) : process.ProcessStringList
  (process.args-append args (process.args-single (string.copy value))))

(define (source-tool-command6
  [executable : String]
  [a : String]
  [b : String]
  [c : String]
  [d : String]
  [e : String]
  [f : String])
  (:cold) : process.ProcessCommand
  (process.command
    executable
    (source-tool-args-append
      (source-tool-args-append
        (source-tool-args-append
          (source-tool-args-append
            (source-tool-args-append
              (source-tool-args-append (process.args-empty) (& a))
              (& b))
            (& c))
          (& d))
        (& e))
      (& f))))

(define (source-tool-git-executable)
  (:cold) : String
  (load.compiler-load-invocation-git))

(define (source-tool-git-rev-parse-command [root : String] [revision : String])
  (:cold) : process.ProcessCommand
  (source-tool-command6
    (source-tool-git-executable)
    "-c"
    "core.longpaths=true"
    "-C"
    root
    "rev-parse"
    revision))

(define (source-tool-args-from-argv
  [idx : i64]
  [count : i64]
  [args : process.ProcessStringList])
  (:cold) : process.ProcessStringList
  (if (>= idx count)
    args
    (source-tool-args-from-argv
      (+ idx 1)
      count
      (source-tool-args-append args (& (cli_option.cli-argv idx))))))

(define (source-tool-link-inputs-empty)
  (:cold) : SourceToolNativeLink
  (SourceToolNativeLink
    (nlf.native-link-facts-empty)
    false
    (load.compiler-pkg-windows-manifest-unset)
    (nlf.NativeLinkOrigin.Undeclared)
    ""))

;; The inputs `source-tool-check-link-inputs` admits, as the linker takes them.
(define (source-tool-link-rows [inputs : (& SourceToolNativeLink)])
  (:cold) : nlf.NativeLinkFacts
  (native_lower.link-rows (& inputs.facts)))

(define (source-tool-link-inputs-add
  [inputs : SourceToolNativeLink]
  [kind : nlf.NativeLinkKind]
  [value : (& str)]
  [origin : nlf.NativeLinkOrigin])
  (:cold) : SourceToolNativeLink
  (nlf.native-link-facts-add! (&mut inputs.facts) kind value origin)
  inputs)

(define (source-tool-windows-manifest-to-fact
  [mf : (& load.CompilerPkgWindowsManifest)]) : nlf.FactWindowsManifest
  (match (& mf.mode)
    [(Unset) (nlf.UnsetManifest)]
    [(Default) (nlf.DefaultManifest)]
    [(None) (nlf.NoManifest)]
    [(Structured)
      (nlf.StructuredManifest
        (match (& mf.execution-level)
          [(AsInvoker) (native_types.ManifestAsInvoker)]
          [(HighestAvailable) (native_types.ManifestHighestAvailable)]
          [(RequireAdministrator) (native_types.ManifestRequireAdministrator)])
        mf.active-code-page-utf8)]
    [(File)
      (nlf.FileManifest
        (string.copy (& mf.path))
        (native_types.UnspecifiedContent))]))

(define (source-tool-closed-executable? [inputs : (& SourceToolNativeLink)])
  (:cold) : bool
  (not
    (or
      (nlf.native-link-has? (& inputs.facts) (nlf.NativeLinkKind.Library))
      (nlf.native-link-has? (& inputs.facts) (nlf.NativeLinkKind.SearchPath))
      (nlf.native-link-has? (& inputs.facts) (nlf.NativeLinkKind.RawArg))
      (nlf.native-link-has? (& inputs.facts) (nlf.NativeLinkKind.Archive)))))

(define (source-tool-link-inputs-have-archives?
  [inputs : (& SourceToolNativeLink)])
  (:cold) : bool
  (nlf.native-link-has? (& inputs.facts) (nlf.NativeLinkKind.Archive)))

(define (source-tool-linux-crt-entry?
  [target : be_state.CompilerBackendTarget]
  [link-inputs : (& SourceToolNativeLink)])
  (:cold) : bool
  (match target
    [(Linux) (link_classify.linux-needs-c-runtime? (& link-inputs.facts))]
    [(Windows) false]))

(define (source-tool-link-inputs-with-hydrated-archives
  [inputs : SourceToolNativeLink])
  (:cold) : SourceToolNativeLink
  (let
    [hydrated (compiler_driver_core.compiler-driver-last-hydrated-archives)]
    [graph?
      (any? [row (& inputs.facts.rows)]
        (match (& row.origin)
          [(DependencyArchive _ _) true]
          [_ false]))]
    (for [i (iterator.range 0 (array-length hydrated))]
      (let
        [item (& (array-ref hydrated i))]
        [known? (>= (pa.find (& inputs.facts.archives) (& item.path)) 0)]
        (if (string.eq (& item.head) "")
          (unless
            (and
              (= (+ i 1) (array-length hydrated))
              (compiler_driver_core.compiler-driver-last-hydrated-stdlib?))
            (set! inputs.facts.archives.conflict (string.copy (& item.path))))
          (if (and graph? (not known?))
            (set! inputs.facts.archives.conflict (string.copy (& item.path)))
            (pa.add! (&mut inputs.facts.archives) (pa.clone-archive item))))
        (unless
          known?
          (nlf.native-link-facts-add!
            (&mut inputs.facts)
            (nlf.Archive)
            (& item.path)
            (nlf.Undeclared)))))
    inputs))

(define (source-tool-check-archives [inputs : (& SourceToolNativeLink)]) : SourceToolCommandStatus
  (let
    [archives (& inputs.facts.archives)]
    (unless
      (string.eq (& archives.conflict) "")
      (return
        (Err
          (str_cat.str-cat
            "build: superseded library generation "
            (string.copy (& archives.conflict))))))
    (for [row (& inputs.facts.rows)]
      (match (& row.origin)
        [(DependencyArchive _ _)
          (when
            (< (pa.find archives (& row.value)) 0)
            (return
              (Err
                (str_cat.str-cat
                  "build: missing selected archive "
                  (string.copy (& row.value))))))]
        [_ unit]))
    (for [item (& archives.items)]
      (when
        (not (string.eq (& item.head) ""))
        (unless
          (pg.verify-selected-archive? item)
          (return
            (Err
              (str_cat.str-cat
                "build: missing or superseded library generation "
                (string.copy (& item.path))))))))
    (Ok)))

;; `left`'s declarations, then `right`'s. The first set Windows manifest and
;; explain path win.
(define (source-tool-link-inputs-merge-with
  [left : (& SourceToolNativeLink)]
  [right : (& SourceToolNativeLink)])
  (:cold) : SourceToolNativeLink
  (let
    [out : SourceToolNativeLink (clone-source-tool-link-inputs left)]
    (nlf.native-link-facts-extend! (&mut out.facts) (& right.facts) false "")
    (unless
      (load.compiler-pkg-windows-manifest-set? (& out.windows-manifest))
      (set!
        out.windows-manifest
        (load.clone-compiler-pkg-windows-manifest (& right.windows-manifest)))
      (set!
        out.windows-manifest-origin
        (nlf.clone-native-link-origin (& right.windows-manifest-origin))))
    (when
      (string.eq (& out.explain-path) "")
      (set! out.explain-path (string.copy (& right.explain-path))))
    out))

;; `inputs` with every declaration in `scope`, within which equal raw arguments
;; link once.
(define (source-tool-link-inputs-scoped
  [inputs : (& SourceToolNativeLink)]
  [scope : (& str)])
  (:cold) : SourceToolNativeLink
  (let
    [out : SourceToolNativeLink (clone-source-tool-link-inputs inputs)]
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (nlf.native-link-facts-extend! (&mut facts) (& inputs.facts) true scope)
    (set! out.facts.rows facts.rows)
    out))

(define (source-tool-link-span [span : (& ast.AstSourceSpan)])
  (:cold) : native_types.SourceSpan
  (native_types.SourceSpan
    (cast span.start-line : u64)
    (cast span.start-col : u64)
    (cast span.end-line : u64)
    (cast span.end-col : u64)))

;; The file that holds declaration `index`. A package lowers its declarations
;; under the names its symbols use; their provenance keeps the file.
(define (source-tool-decl-file [paths : (& ast.AstDeclPathList)] [index : i64])
  (:cold) : String
  (let
    [id : i64 (ast.ast-decl-path-list-provenance-id paths index -1)]
    [file : String
      (if (ci.intern-renderable-id? id)
        (string.copy (& (ci.intern-str id)))
        "")]
    (if (load.compiler-load-synthetic-provenance-path? (& file))
      (ast.ast-decl-path-list-get paths index "")
      file)))

(define (source-tool-link-inputs-from-decls-for-package
  [package : (& str)]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)])
  (:cold) : SourceToolNativeLink
  (let
    [out : SourceToolNativeLink (source-tool-link-inputs-empty)]
    [module : i64 cbi.compiler-builtin-id-fix-empty]
    (for [index (iterator.range 0 (ast.ast-decl-list-len decls))]
      (match (ast.ast-decl-unwrapped-ref
        (ast.ast-decl-list-ref-borrowed decls index))
        [(Module next) (set! module next)]
        [(Extern _ _ _ metadata _)
          (match (& (deref metadata))
            [(Metadata _ _ items _ _)
              (for [item-index (iterator.range 0 items.len)]
                (let
                  [item (& (array-ref items.slots item-index))]
                  [path : String (source-tool-decl-file paths index)]
                  (set!
                    out
                    (source-tool-link-inputs-add
                      out
                      (match (& item.kind)
                        [(Lib) (nlf.NativeLinkKind.Library)]
                        [(Search) (nlf.NativeLinkKind.SearchPath)]
                        [(Arg) (nlf.NativeLinkKind.RawArg)])
                      (&
                        (match (& item.kind)
                          [(Search)
                            (source-tool-link-resolve-search-path
                              (& (load.compiler-load-dirname (& path)))
                              (string.copy (& item.text)))]
                          [_ (string.copy (& item.text))]))
                      (nlf.NativeLinkOrigin.Extern
                        ;; Copies: the declarations are freed before the link.
                        (string.copy package)
                        (string.copy
                          (&
                            (ast.ast-extern-metadata-symbol
                              (& (deref metadata)))))
                        (string.copy (& path))
                        (string.copy (& (ci.intern-str module)))
                        (source-tool-link-span (& item.span)))))))])]
        [_ unit]))
    out))

(define (source-tool-link-inputs-from-decls
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)])
  (:cold) : SourceToolNativeLink
  (source-tool-link-inputs-from-decls-for-package "" decls paths))

;: Resolve a declared search path against `dir`, the directory of the manifest
;: or source file that declares it. Relative paths are joined and normalized so
;: builds do not depend on the caller's working directory; absolute paths are
;: left as written.
(define (source-tool-link-resolve-search-path [dir : (& str)] [value : String])
  (:cold) : String
  (if (load.compiler-load-absolute-path? value)
    value
    (load.compiler-load-normalize-path
      (load.compiler-load-join-root-path dir value))))

;; Append every value of one `(link ...)` field; search paths anchor at the
;; declaring manifest.
(define (build-package-link-add-field
  [inputs : SourceToolNativeLink]
  [kind : nlf.NativeLinkKind]
  [manifest-dir : (& str)]
  [package : (& str)]
  [manifest-path : (& str)]
  [platform : nlf.NativeLinkPlatform]
  [vec : (& fs.FsStringVector)])
  (:cold) : SourceToolNativeLink
  (let
    [out : SourceToolNativeLink inputs]
    [anchored? : bool
      (match (& kind)
        [(or (SearchPath) (WindowsResource)) true]
        [_ false])]
    (for [index (iterator.range 0 (fs.string-vector-len vec))]
      (let
        [raw : String (fs.string-vector-get vec index "")]
        [value : String
          (if anchored?
            (source-tool-link-resolve-search-path manifest-dir raw)
            raw)]
        (set!
          out
          (source-tool-link-inputs-add
            out
            (nlf.clone-native-link-kind (& kind))
            (& value)
            (nlf.NativeLinkOrigin.Package
              (string.copy package)
              (string.copy manifest-path)
              (nlf.clone-native-link-platform (& platform))
              index)))))
    out))

(define (build-package-link-add-scope
  [inputs : SourceToolNativeLink]
  [manifest-dir : (& str)]
  [package : (& str)]
  [manifest-path : (& str)]
  [platform : nlf.NativeLinkPlatform]
  [set : (& load.CompilerPkgLinkSet)])
  (:cold) : SourceToolNativeLink
  (build-package-link-add-field
    (build-package-link-add-field
      (build-package-link-add-field
        inputs
        (nlf.NativeLinkKind.Library)
        manifest-dir
        package
        manifest-path
        (nlf.clone-native-link-platform (& platform))
        (& set.libraries))
      (nlf.NativeLinkKind.SearchPath)
      manifest-dir
      package
      manifest-path
      (nlf.clone-native-link-platform (& platform))
      (& set.search-paths))
    (nlf.NativeLinkKind.RawArg)
    manifest-dir
    package
    manifest-path
    platform
    (& set.args)))

(define (build-package-windows-manifest-summary
  [manifest : (& load.CompilerPkgWindowsManifest)]
  [resolved-path : (& str)])
  (:cold) : String
  (match (& manifest.mode)
    [(Unset) ""]
    [(None) "none"]
    [(Default) "default"]
    [(File) (str_cat.str-cat "file:" (string.copy resolved-path))]
    [(Structured)
      (str_cat.str-cat
        "structured:"
        (load.compiler-pkg-windows-execution-level-name
          (& manifest.execution-level))
        (if manifest.active-code-page-utf8
          ":utf-8"
          ":no-active-code-page"))]))

(define (build-package-link-set-windows-manifest
  [inputs : SourceToolNativeLink]
  [manifest-dir : (& str)]
  [package : (& str)]
  [manifest-path : (& str)]
  [manifest : (& load.CompilerPkgWindowsManifest)])
  (:cold) : SourceToolNativeLink
  (let
    [resolved : load.CompilerPkgWindowsManifest
      (load.clone-compiler-pkg-windows-manifest manifest)]
    (when
      (match (& resolved.mode)
        [(File) true]
        [_ false])
      (set!
        resolved.path
        (source-tool-link-resolve-search-path manifest-dir resolved.path)))
    (set! inputs.windows-manifest resolved)
    (set!
      inputs.facts.windows-manifest
      (source-tool-windows-manifest-to-fact (& inputs.windows-manifest)))
    (if (load.compiler-pkg-windows-manifest-set? (& inputs.windows-manifest))
      (let
        [origin : nlf.NativeLinkOrigin
          (nlf.NativeLinkOrigin.Package
            (string.copy package)
            (string.copy manifest-path)
            (nlf.NativeLinkPlatform.WindowsOnly)
            0)]
        [summary : String
          (build-package-windows-manifest-summary
            (& inputs.windows-manifest)
            (& inputs.windows-manifest.path))]
        (set!
          inputs.windows-manifest-origin
          (nlf.clone-native-link-origin (& origin)))
        (set!
          inputs.facts.windows-manifest-origin
          (nlf.clone-native-link-origin (& origin)))
        (source-tool-link-inputs-add
          inputs
          (nlf.NativeLinkKind.WindowsManifest)
          (& summary)
          origin))
      inputs)))

;: Convert a manifest `(link ...)` section into link inputs for `target`:
;: all-target inputs first, then the per-target (linux / windows) inputs.
;: `package` and `manifest-path` name the declaring manifest in reports.
(define (build-package-manifest-link-inputs
  [link : (& load.CompilerPkgLink)]
  [manifest-dir : (& str)]
  [package : (& str)]
  [manifest-path : (& str)]
  [target : be_state.CompilerBackendTarget])
  (:cold) : SourceToolNativeLink
  (let
    [inputs : SourceToolNativeLink
      (build-package-link-add-scope
        (source-tool-link-inputs-empty)
        manifest-dir
        package
        manifest-path
        (nlf.NativeLinkPlatform.AllTargets)
        (& link.all))]
    (match target
      [(Linux)
        (build-package-link-add-scope
          inputs
          manifest-dir
          package
          manifest-path
          (nlf.NativeLinkPlatform.LinuxOnly)
          (& link.linux))]
      [(Windows)
        (build-package-link-set-windows-manifest
          (build-package-link-add-field
            (build-package-link-add-scope
              inputs
              manifest-dir
              package
              manifest-path
              (nlf.NativeLinkPlatform.WindowsOnly)
              (& link.windows))
            (nlf.NativeLinkKind.WindowsResource)
            manifest-dir
            package
            manifest-path
            (nlf.NativeLinkPlatform.WindowsOnly)
            (& link.windows-resources))
          manifest-dir
          package
          manifest-path
          (& link.windows-manifest))])))

;; Options a package build accepts.
(define (build-package-cli-options)
  (:cold) : String
  (str_cat.str-cat
    "--cfg <name> --stdlib-root <dir> --max-errors <n> --comptime-fuel <n> --target <target> --opt-level <0|1|2|s> -Os
     --debug|-g|--backtrace -o <exe> --manifest-path <file> --backend-mode <mode> "
    (cli_option.cli-package-options)
    (tli_cli.tli-sysroot-cli-options)
    (string.copy (& cli_option.cli-toolchain-profile-spec))))

;; Native link options only source builds accept.
(define (build-link-cli-options)
  (:cold) : String
  (str_cat.str-cat
    "--link-lib <name> --link-search <dir> --link-arg <arg>"
    (string.copy (& cli_option.cli-toolchain-profile-spec))))

(define (build-link-option!
  [inputs : (&mut SourceToolNativeLink)]
  [args : (& cli_option.CliArgs)]) : bool
  (when
    (string.eq (& args.name) "--link-explain")
    ;; A build that stops before its link must not leave an old explanation.
    (set! inputs.explain-path (cli_option.cli-args-value args))
    (match (fs.try-remove-file-if-exists (& inputs.explain-path))
      [_ unit])
    (return true))
  (let
    [kind : nlf.NativeLinkKind
      (cond
        [(string.eq (& args.name) "--link-lib") (nlf.NativeLinkKind.Library)]
        [(string.eq (& args.name) "--link-search")
          (nlf.NativeLinkKind.SearchPath)]
        [(string.eq (& args.name) "--link-arg") (nlf.NativeLinkKind.RawArg)]
        [else (return false)])]
    [value : String (cli_option.cli-args-value args)]
    (nlf.native-link-facts-add!
      (&mut inputs.facts)
      kind
      (& value)
      (nlf.NativeLinkOrigin.Cli (string.copy (& args.name)) args.index))
    true))

;; The configured lint a source build publishes from its own check: the
;; observer installed on the production typecheck, and the report run once
;; that check ends. The report returns the rendered findings, as `Err` when
;; the policy denies them.
(defenum SourceToolLint
  (Disabled)
  (Observed
    compiler_check_core.CompilerCheckObserver
    i64
    (-> i64 bool ResultSourceToolString)))

(define (source-tool-report-lint [rendered : String])
  (:cold) : unit
  (when
    (> (string.string-length (& rendered)) 0)
    (events.report-error (& rendered))))

(defstruct SourceToolObservedLinks
  ;; Lowering may retire the arena it expands the program in.
  (home arena.Arena)
  (inputs SourceToolNativeLink)
  (expanded-test-paths cli_svec.Vec))

(define (source-tool-collect-expanded-test-paths
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)])
  (:cold) : cli_svec.Vec
  (let
    [out : cli_svec.Vec (cli_svec.new)]
    [count : i64 (ast.ast-decl-list-len decls)]
    (for [index (iterator.range 0 count)]
      (match (ast.ast-decl-unwrapped-ref
        (ast.ast-decl-list-ref-borrowed decls index))
        [(ast.AstDecl.Test _ _ _ _)
          (let
            [path : String (ast.ast-decl-path-list-get paths index "")]
            (when
              (> (string.string-length (& path)) 0)
              (cli_svec.push-ref! (&mut out) (string.copy (& path)))))]
        [_ unit]))
    out))

(define (source-tool-expanded-test-paths-match-source?
  [source : (& str)]
  [paths : (& cli_svec.Vec)])
  (:cold) : bool
  (let
    [count : i64 (cli_svec.len paths)]
    (when (<= count 0) (return false))
    (let
      [target : String (load.compiler-load-normalize-path source)]
      (for [index (iterator.range 0 count)]
        (let
          [path : String (cli_svec.get paths index "")]
          (when
            (or
              (string.eq (& path) source)
              (string.eq
                (& (load.compiler-load-normalize-path (& path)))
                (& target)))
            (return true)))))
    false))

(define (source-tool-observe-links
  [context : i64]
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)])
  (:cold) : unit
  (let
    [slot : (MutPtr SourceToolObservedLinks)
      (unsafe
        (int->ptr (cast context : u64) : (MutPtr SourceToolObservedLinks)))]
    (unsafe
      (in-arena
        (deref slot).home
        (set!
          (deref slot).inputs
          (source-tool-link-inputs-from-decls decls paths))
        (set!
          (deref slot).expanded-test-paths
          (source-tool-collect-expanded-test-paths decls paths))))))

;; Lower `source` and add the link rows of its expanded program, which holds
;; the externs its macros made, to `link-inputs`.
(define (source-tool-lower-source
  [state : (&mut compiler_driver_core.CompilerDriverState)]
  [source : (& str)]
  [target : be_state.CompilerBackendTarget]
  [stdlib-roots : cli_svec.Vec]
  [opt-level : i64]
  [mode : be_state.CompilerBackendMode]
  [user-cfgs : sym_i64_env.SymI64Env]
  [link-inputs : (&mut SourceToolNativeLink)]
  [observing : (& compiler_check_core.CompilerCheckObserverState)]
  [expanded-source-tests-out : (&mut bool)])
  (:cold) : compiler_driver_core.ResultCompilerDriverLowered
  (let
    [cfgs : sym_i64_env.SymI64Env
      (compiler_check_core.compiler-check-observer-cfgs
        observing
        (compiler_driver_core.compiler-driver-state-target-cfgs
          state
          target
          user-cfgs))]
    [observed : (__tl_dyn-array SourceToolObservedLinks)
      (__tl_make-array
        (SourceToolObservedLinks
          (arena.current)
          (source-tool-link-inputs-empty)
          (cli_svec.new)))]
    [_reset-tests : unit (set! (deref expanded-source-tests-out) false)]
    [lowered : compiler_driver_core.ResultCompilerDriverLowered
      (compiler_driver_core.compiler-driver-load-and-lower-escaping-with-state-and-retirement
        state
        source
        target
        stdlib-roots
        mode
        cfgs
        (>= opt-level 1)
        opt-level
        (compiler_lower.LowerPostExpand.Inspect
          (unsafe
            (cast (ptr->int (__tl_array-data observed)) : i64))
          source-tool-observe-links))]
    [_note-tests : unit
      (set!
        (deref expanded-source-tests-out)
        (match (& lowered)
          [(Ok _ _ _ _ _ _ _)
            (source-tool-expanded-test-paths-match-source?
              source
              (& (array-ref observed 0).expanded-test-paths))]
          [_ false]))]
    ;; A source compile links equal raw arguments once, wherever they were
    ;; declared.
    [inputs : SourceToolNativeLink
      (source-tool-link-inputs-scoped
        (&
          (source-tool-link-inputs-merge-with
            (& (array-ref observed 0).inputs)
            link-inputs))
        "")]
    (set! (deref link-inputs) inputs)
    lowered))

(define (source-tool-path-separator? [c : char])
  (:cold) : bool
  (or (= c '/') (= c '\\')))

(define (source-tool-fs-path-join [left : (& left str)] [right : String])
  (:cold) : String
  (fs.path-join left (& right)))

(define (source-tool-fs-basename [path : (& path str)])
  (:cold) : String
  (fs.basename path))

(define (source-tool-try-file-exists? [path : (& path str)])
  (:cold) : io.ResultIoBool
  (io.try-file-exists? path))

(define (source-tool-try-remove-file-if-exists [path : (& path str)])
  (:cold) : io.ResultIoUnit
  (fs.try-remove-file-if-exists path))

(define (source-tool-try-remove-dir-if-exists [path : (& path str)])
  (:cold) : io.ResultIoUnit
  (fs.try-remove-dir-if-exists path))

(define (source-tool-stderr-write [text : String])
  (:cold) : unit
  (if (events.machine?)
    (events.write-progress (& text))
    (io.stderr-write (byte_buf.str-as-bytes (& text)))))

(define (source-tool-replace-extension
  [input-path : (& input-path str)]
  [extension : String])
  (:cold) : String
  (let
    [n : i64 (string.string-length input-path)]
    [last-dot : i64 -1]
    [last-sep : i64 -1]
    (for [i (iterator.range 0 n)]
      (let
        [c : char (string.string-ref input-path i)]
        (if (= c '.')
          (set! last-dot i)
          (set! last-dot last-dot))
        (if (source-tool-path-separator? c)
          (set! last-sep i)
          (set! last-sep last-sep))))
    (if (> last-dot last-sep)
      (str_cat.str-cat (string.substring input-path 0 last-dot) extension)
      (str_cat.str-cat input-path extension))))

(define (source-tool-default-output
  [source : (& source str)]
  [target : be_state.CompilerBackendTarget])
  (:cold) : String
  (match target
    [(Linux) (source-tool-replace-extension source "")]
    [(Windows) (source-tool-replace-extension source ".exe")]))

(define (source-tool-object-extension [target : be_state.CompilerBackendTarget])
  (:cold) : String
  (match target
    [(Linux) "o"]
    [(Windows) "obj"]))

(define (source-tool-executable-extension
  [target : be_state.CompilerBackendTarget])
  (:cold) : String
  (match target
    [(Linux) ""]
    [(Windows) ".exe"]))

(define (source-tool-artifact-stem [source : (& source str)])
  (:cold) : String
  (source-tool-replace-extension (source-tool-fs-basename source) ""))

(define (source-tool-create-temp-dir [prefix : String])
  (:cold) : ResultSourceToolString
  (match (fs.try-create-temp-dir-in
    (& (load.compiler-load-invocation-temp-root))
    (& prefix))
    [(OkIoString path) (Ok path)]
    [(ErrIoString error) (Err (io.error-message error))]))

(define (source-tool-emit-assembly
  [source : String]
  [target : be_state.CompilerBackendTarget]
  [stdlib-roots : cli_svec.Vec]
  [opt-level : i64]
  [mode : be_state.CompilerBackendMode]
  [cfgs : sym_i64_env.SymI64Env]
  [lint : SourceToolLint]
  [strict : bool]
  [can-link-runtime? : bool]
  [link-inputs : (&mut SourceToolNativeLink)])
  (:cold) : mir_obj.ResultMirObjectEmit
  ;; One source-tool compile is one job: it owns a pooled driver state,
  ;; reports one compile-profile `total` row on every exit, and releases its
  ;; frontend/surface arenas before assembling and linking.
  (let
    [home : arena.Arena (arena.current)]
    [cfg-snapshot : cfg_core.CompilerCfgSnapshot
      (cfg_core.compiler-cfg-snapshot-from-env cfgs)]
    [scope : compiler_driver_core.CompilerDriverPackageRuntimeScope
      (compiler_driver_core.compiler-driver-package-runtime-scope-new home)]
    [_strict : unit (set! scope.state.sysroot-strict strict)]
    [_
      (set!
        scope.state.debug-stdlib
        (load.compiler-load-session-state-debug-info?
          (& scope.state.load-session)))]
    [ir-report? : bool
      (>
        (string.string-length
          (& (compiler_driver_core.compiler-driver-ir-report-path)))
        0)]
    [_verify : unit
      (when
        ir-report?
        (compiler_driver_core.compiler-driver-state-set-verify-ir!
          (& scope.state)
          true))]
    [previous-debug : opt.CompilerOptDebugScope
      (opt.compiler-opt-debug-enter!
        (compiler_driver_core.compiler-driver-state-entry-structural-session
          (& scope.state))
        false
        ""
        ir-report?)]
    [result : mir_obj.ResultMirObjectEmit
      (compiler_driver_core.compiler-driver-profile-total
        (compiler_driver_core.compiler-driver-state-profile (& scope.state))
        (source-tool-emit-assembly-for-job
          (&mut scope.state)
          source
          target
          stdlib-roots
          opt-level
          mode
          (cfg_core.compiler-cfg-snapshot-to-env (& cfg-snapshot))
          lint
          can-link-runtime?
          link-inputs))]
    (opt.compiler-opt-debug-leave! previous-debug)
    (when
      ir-report?
      (compiler_driver_core.compiler-driver-state-set-verify-ir!
        (& scope.state)
        false))
    (compiler_driver_core.compiler-driver-package-runtime-scope-release!
      (&mut scope))
    result))

(define (source-tool-emit-assembly-for-job
  [state : (&mut compiler_driver_core.CompilerDriverState)]
  [source : String]
  [target : be_state.CompilerBackendTarget]
  [stdlib-roots : cli_svec.Vec]
  [opt-level : i64]
  [mode : be_state.CompilerBackendMode]
  [cfgs : sym_i64_env.SymI64Env]
  [lint : SourceToolLint]
  [can-link-runtime? : bool]
  [link-inputs : (&mut SourceToolNativeLink)])
  (:cold) : mir_obj.ResultMirObjectEmit
  (let
    [backend-state (compiler_driver_core.compiler-driver-state-backend state)]
    [win64?
      (and
        can-link-runtime?
        (be_state.compiler-backend-target-coff? target)
        (cfg embedded-stdlib-tlci true false))]
    [telemetry-source : String
      (if (events.compiler-telemetry?)
        (string.copy (& source))
        "")]
    [observing : compiler_check_core.CompilerCheckObserverState
      (compiler_check_core.compiler-check-observer-begin!
        (compiler_driver_core.compiler-driver-state-typecheck state)
        (match (& lint)
          [(Observed observer _ _) observer]
          [(SourceToolLint.Disabled)
            compiler_check_core.CompilerCheckObserver.Unobserved]))]
    [expanded-source-tests : bool false]
    [lowered : compiler_driver_core.ResultCompilerDriverLowered
      (source-tool-lower-source
        state
        (& source)
        target
        stdlib-roots
        opt-level
        mode
        cfgs
        link-inputs
        (& observing)
        (&mut expanded-source-tests))]
    [_observed : unit
      (compiler_check_core.compiler-check-observer-finish! observing)]
    ;; The lint result of the production check: warnings are printed, and a
    ;; denied result stops the build before any assembly is emitted.
    [verdict : ResultSourceToolString
      (match lint
        [(Observed _ context report) (report context expanded-source-tests)]
        [(SourceToolLint.Disabled) (Ok "")])]
    [failed : bool
      (match (& lowered)
        [(Ok _ _ _ _ _ _ _) false]
        [_ true])]
    ;; Lint findings follow the check's diagnostics, as `typelisp check`
    ;; orders them.
    [report : ResultSourceToolString
      (match verdict
        [(Ok rendered)
          (if failed
            (Err rendered)
            (begin
              (source-tool-report-lint rendered)
              (Ok "")))]
        [(Err rendered) (Err rendered)])]
    (match report
      [(Ok _) unit]
      [(Err rendered)
        (match lowered
          [(Ok _ _ _ _ _ _ lower-state)
            (ast.ast-node-pool-reader-clear!)
            (compiler_driver_core.compiler-driver-release-lower-arenas-after-emit!
              lower-state)
            (compiler_driver_core.compiler-driver-restore-frontend-return-arena!)
            (return (Err rendered))]
          [(InvalidSysroot message) (return (Err message))]
          [(Err diag advisories)
            (compiler_driver_core.compiler-driver-print-advisories
              (& advisories))
            (compiler_driver_core.compiler-driver-restore-frontend-return-arena!)
            (return
              (Err
                (str_cat.str-cat
                  (compiler_driver_core.compiler-driver-emit-or-render-source-diagnostic
                    (deref diag))
                  rendered)))])])
    (unsafe
      (set!
        (deref (be_state.compiler-backend-state-ptr backend-state)).win64-runtime
        win64?))
    (match (compiler_driver_core.compiler-driver-emit-lowered-result
      (compiler_driver_core.CompilerDriverOutputRoute.MirObject)
      (& source)
      lowered
      target
      true
      mode
      opt-level
      true
      (source-tool-linux-crt-entry? target link-inputs)
      (source-tool-closed-executable? link-inputs))
      [(Emitted (MirObject unit-out) advisories)
        (set!
          link-inputs.win64-runtime
          (and
            win64?
            (unsafe
              (deref (be_state.compiler-backend-state-view backend-state)).runtime-member)))
        (compiler_driver_core.compiler-driver-print-advisories (& advisories))
        (events.compiler-cache-lookup!
          "prebuilt-stdlib"
          (& telemetry-source)
          (compiler_driver_core.compiler-driver-last-hydrated-stdlib?))
        (Ok unit-out)]
      [(Emitted (Err diag) advisories)
        (compiler_driver_core.compiler-driver-print-advisories (& advisories))
        (Err
          (compiler_driver_core.compiler-driver-emit-or-render-source-diagnostic
            (deref diag)))]
      [_ (io.panic "build: unexpected mir object emit result")])))

(define (source-tool-noexecstack-note)
  (:cold) : String
  "
    .section .note.GNU-stack,\"\",@progbits
")

(define (source-tool-augment-assembly-for-target
  [asm : String]
  [target : be_state.CompilerBackendTarget])
  (:cold) : String
  (let
    [haystack : String asm]
    [needle : String ".note.GNU-stack"]
    (if (be_facts.compiler-backend-target-linux? target)
      (if (string.contains (& haystack) (& needle))
        haystack
        (str_cat.str-cat haystack (source-tool-noexecstack-note)))
      haystack)))

(define (source-tool-write-file
  [path : (& path str)]
  [contents : (& contents str)]
  [context : String])
  (:cold) : SourceToolCommandStatus
  (match (io.try-write-file path (byte_buf.str-as-bytes contents))
    [(OkIoUnit) Ok]
    [(ErrIoUnit error)
      (Err (str_cat.str-cat context ": " (io.error-message error)))]))

(define (source-tool-forward-output [output : (& output process.ProcessOutput)])
  (:cold) : unit
  (cli_option.cli-tool-write-report (process.output-stdout output))
  (source-tool-stderr-write (process.output-stderr output)))

;; The library a linker reported missing in `line`, or "": GNU ld's
;; `cannot find -lNAME`, lld's `unable to find library -lNAME`, link.exe's
;; LNK1181 `cannot open input file 'NAME.lib'`, and lld-link's
;; `could not open 'NAME.lib'`.
(define (source-tool-missing-library-in-line [line : (& line str)])
  (:cold) : String
  (let
    [n : i64 (string.string-length line)]
    [gnu : i64
      (backend.compiler-backend-string-find-from line "cannot find -l" 0)]
    [lld : i64
      (backend.compiler-backend-string-find-from
        line
        "unable to find library -l"
        0)]
    [msvc : i64
      (backend.compiler-backend-string-find-from
        line
        "cannot open input file '"
        0)]
    [lld-link : i64
      (backend.compiler-backend-string-find-from line "could not open '" 0)]
    [start : i64
      (cond
        [(>= gnu 0) (+ gnu 14)]
        [(>= lld 0) (+ lld 25)]
        [(>= msvc 0) (+ msvc 24)]
        [(>= lld-link 0) (+ lld-link 16)]
        [else -1])]
    [end : i64 start]
    (if (< start 0)
      ""
      (begin
        (while (and
          (< end n)
          (not (= (string.string-ref line end) ':'))
          (not (= (string.string-ref line end) '\''))
          (not (= (string.string-ref line end) ' ')))
          (+= end 1))
        (let
          [name : String (string.substring line start (- end start))]
          (if (and
            (or (>= msvc 0) (>= lld-link 0))
            (< gnu 0)
            (< lld 0)
            (> (string.string-length name) 4)
            (string.is-string-prefix-at
              (& name)
              ".lib"
              (- (string.string-length name) 4)))
            (string.substring (& name) 0 (- (string.string-length name) 4))
            name))))))

;; POSIX-shell single quoting, so a search path prints unambiguously.
(define (source-tool-quote [value : (& value str)])
  (:cold) : String
  (let
    [n : i64 (string.string-length value)]
    [out : String "'"]
    (for [index (iterator.range 0 n)]
      (let
        [c : char (string.string-ref value index)]
        (set!
          out
          (if (= c '\'')
            (str_cat.str-cat out "'\\''")
            (str_cat.str-cat out (string.substring value index 1))))))
    (str_cat.str-cat out "'")))

;; For each library the linker reported missing, the declarations that
;; requested it and the search paths it was looked for in.
(define (source-tool-link-failure-notes
  [stderr : (& stderr str)]
  [inputs : (& inputs SourceToolNativeLink)])
  (:cold) : String
  (let
    [declared : nlf.NativeLinkFacts (nlf.native-link-declared (& inputs.facts))]
    [dirs : cli_svec.Vec (nlf.native-link-search-paths (& inputs.facts))]
    [n : i64 (string.string-length stderr)]
    [line-start : i64 0]
    [out : String ""]
    (while (< line-start n)
      (let
        [newline : i64 (string.index-of-byte stderr line-start 10)]
        [line-end : i64
          (if (< newline 0)
            n
            newline)]
        [line : String
          (string.substring stderr line-start (- line-end line-start))]
        [name : String (source-tool-missing-library-in-line (& line))]
        [named : bool false]
        (unless
          (= (string.string-length name) 0)
          (for [fact-index
            (iterator.range 0 (nlf.native-link-facts-len (& declared)))]
            (let
              [fact (nlf.native-link-facts-ref (& declared) fact-index)]
              (when
                (and
                  (nlf.native-link-kind? fact (& (nlf.NativeLinkKind.Library)))
                  (string.eq (& fact.value) (& name)))
                (set!
                  out
                  (str_cat.str-cat
                    out
                    "\nnote: native library `"
                    (& name)
                    "` is required by "
                    (nlf.native-link-declared-at fact)))
                (set! named true))))
          (if named
            (let
              [searched : String ""]
              (for [dir (& dirs)]
                (set!
                  searched
                  (str_cat.str-cat
                    searched
                    " "
                    (source-tool-quote (& (events.redacted-cache-path dir))))))
              (set!
                out
                (str_cat.str-cat
                  out
                  "\nnote: search paths:"
                  (if (= (string.string-length searched) 0)
                    " none besides the linker's defaults"
                    (str_cat.str-cat searched " and the linker's defaults")))))
            unit))
        (set! line-start (+ line-end 1))))
    out))

(define (source-tool-native-event!
  [target : be_state.CompilerBackendTarget]
  [tool : (& str)]
  [status : i64]) : unit
  (when
    (events.enabled?)
    (with-scratch
      (let
        [out : events.EventRecord (events.begin-record "native-tool")]
        (events.string-field (&mut out) "role" "linker")
        (events.string-field
          (&mut out)
          "target"
          (& (source-tool-target-name target)))
        (events.string-field (&mut out) "tool" tool)
        (events.field (&mut out) "exit_code")
        (events.append
          (&mut out)
          (if (< status 0)
            "null"
            (string.int->string status)))
        (events.finish-record! out)))))

(define (source-tool-link-plan!
  [target : be_state.CompilerBackendTarget]
  [facts : (& nlf.NativeLinkFacts)]
  [host-reason : (& str)]) : unit
  (when
    (events.enabled?)
    (with-scratch
      (let
        [out : events.EventRecord (events.begin-record "link-plan")]
        (events.string-field
          (&mut out)
          "target"
          (& (source-tool-target-name target)))
        (unless
          (string.eq host-reason "")
          (events.string-field (&mut out) "external_reason" host-reason))
        (events.field (&mut out) "inputs")
        (events.append (&mut out) "[")
        (let
          [declared : nlf.NativeLinkFacts (nlf.native-link-declared facts)]
          (for [index
            (iterator.range 0 (nlf.native-link-facts-len (& declared)))]
            (let
              [fact (nlf.native-link-facts-ref (& declared) index)]
              (when (> index 0) (events.append (&mut out) ","))
              (events.append (&mut out) "{\"kind\":")
              (events.json-quote
                (&mut out)
                (& (nlf.native-link-kind-name (& fact.kind))))
              (events.string-field
                (&mut out)
                "value"
                (& (nlf.native-link-shown-value fact)))
              (events.string-field
                (&mut out)
                "declared_by"
                (& (nlf.native-link-declared-by fact)))
              (events.append (&mut out) "}"))))
        (events.append (&mut out) "]")
        (events.finish-record! out)))))

;; Run the linker `command`; a failure names the declarations behind the
;; libraries it could not find (source-tool-link-failure-notes).
;; Poll the contained child between cancellation queries. A timeout moves the
;; live authority into the result, so each round owns exactly one child.
(define (source-tool-await-cancellable
  [child : (&mut process.ProcessChild)]
  [mask : i64]
  [cancelled? : (-> i64 bool)])
  (:cold) : SourceToolCancellableOutcome
  (match (process.wait-for child source-tool-cancel-poll-ms)
    [(ProcessWaitReady output) (ToolFinished (OkProcessOutput output))]
    [(ProcessWaitErr error) (ToolFinished (ErrProcessOutput error))]
    [(ProcessWaitTimeout running)
      (with
        ([pending running process.cleanup-process-child])
        (if (cancelled? mask)
          (match (process.terminate-and-wait (&mut pending))
            [(OkProcessOutput _) (ToolInterrupted)]
            [(ErrProcessOutput error) (ToolFinished (ErrProcessOutput error))])
          (source-tool-await-cancellable (&mut pending) mask cancelled?)))]))

;; Inside a cancel scope the tool runs in an owned process group or Job, so
;; reaping it also stops descendants such as `cc`'s linker. A host without
;; contained children keeps the uncancellable run.
(define (source-tool-run-output
  [command : process.ProcessCommand]
  [cancel : (& SourceToolCancel)])
  (:cold) : SourceToolCancellableOutcome
  (match cancel
    [(NoCancel) (ToolFinished (process.output command))]
    [(Cancel mask cancelled?)
      (match (process.start-contained
        (process.clone-process-command (& command)))
        [(OkProcessChild started)
          (with
            ([child started process.cleanup-process-child])
            (source-tool-await-cancellable (&mut child) mask cancelled?))]
        [(ErrProcessChild (ProcessUnsupported _))
          (ToolFinished (process.output command))]
        [(ErrProcessChild error) (ToolFinished (ErrProcessOutput error))])]))

(define (source-tool-link-diagnostic-scrubbable? [path : (& str)])
  (:cold) : bool
  (let
    [n : i64 (string.string-length path)]
    (cond
      [(= n 0) false]
      [(or (string.eq path ".") (string.eq path "/") (string.eq path "\\"))
        false]
      [(and
          (fs.path-drive-qualified? path)
          (or
            (= n 2)
            (and (= n 3) (fs.path-separator? (string.string-ref path 2)))))
        false]
      [else true])))

(define (source-tool-link-diagnostic-replace-path
  [text : String]
  [target : (& str)]
  [replacement : (& str)])
  (:cold) : String
  (let
    [slash : String (fs.path-normalize target)]
    (unless (source-tool-link-diagnostic-scrubbable? (& slash)) (return text))
    (when
      (and
        (source-tool-link-diagnostic-scrubbable? target)
        (not (string.eq target replacement)))
      (set!
        text
        (runtime_common.compiler-backend-runtime-replace-ref
          text
          target
          replacement)))
    (when
      (and
        (not (string.eq (& slash) target))
        (not (string.eq (& slash) replacement)))
      (set!
        text
        (runtime_common.compiler-backend-runtime-replace-ref
          text
          (& slash)
          replacement)))
    (let
      [backslash : String
        (runtime_common.compiler-backend-runtime-replace-ref
          (string.copy (& slash))
          "/"
          "\\")]
      (when
        (and
          (source-tool-link-diagnostic-scrubbable? (& backslash))
          (not (string.eq (& backslash) target))
          (not (string.eq (& backslash) (& slash)))
          (not (string.eq (& backslash) replacement)))
        (set!
          text
          (runtime_common.compiler-backend-runtime-replace-ref
            text
            (& backslash)
            replacement))))
    text))

(define (source-tool-link-diagnostic
  [text : String]
  [archives : (& pa.Selections)])
  (:cold) : String
  (when (string.eq (& text) "") (return text))
  (for [item (& archives.items)]
    (when
      (not (string.eq (& item.file) ""))
      (set!
        text
        (source-tool-link-diagnostic-replace-path
          text
          (& item.file)
          (& item.path)))
      (when
        (and
          (pa.under-path-dir? item)
          (not (string.contains (& item.file) ".tl-snap-")))
        (set!
          text
          (source-tool-link-diagnostic-replace-path
            text
            (& (pa.relative item))
            (& (fs.basename (& item.path))))))))
  (for [item (& archives.items)]
    (when
      (not (string.eq (& item.file) ""))
      (let
        [dir (fs.dirname (& item.file))]
        (when
          (string.contains (& dir) ".tl-snap-")
          (set!
            text
            (source-tool-link-diagnostic-replace-path
              text
              (& dir)
              (& (fs.dirname (& item.path)))))))))
  text)

(define (source-tool-snapshot-never-cancel) : bool
  false)

(defenum SourceToolArchiveSnapshot
  (:cleanup drop-source-tool-archive-snapshot)
  (NoArchiveSnapshot)
  (LiveArchiveSnapshot snap.ConsumerSnapshot (:owned)))

(defenum ResultSourceToolArchiveSnapshot
  (:must-use)
  (:cleanup drop-result-source-tool-archive-snapshot)
  (Ok SourceToolArchiveSnapshot (:owned) SourceToolNativeLink)
  (Err String))

(define (source-tool-close-archive-snapshot!
  [snapshot : SourceToolArchiveSnapshot]) : bool
  (match snapshot
    [(NoArchiveSnapshot) true]
    [(LiveArchiveSnapshot live)
      (let
        [cleanup : snap.SnapshotCleanupReport (snap.close-snapshot! live)]
        (snap.cleanup-ok? (& cleanup)))]))

;; Materialize ONE ordered `#7664` consumer snapshot containing all verified
;; package-generation dependency archives for an external linker invocation.
;; Returns a cloned `SourceToolNativeLink` whose archive file paths point at
;; the snapshot entries while leaving the caller's `link-inputs` untouched so
;; scratch snapshot paths never enter records, catalog keys, freshness
;; transcripts, diagnostics, or events.
(define (source-tool-materialize-archive-snapshot!
  [tools : (& native_tools.SourceToolBindings)]
  [target : be_state.CompilerBackendTarget]
  [obj-path : (& str)]
  [link-inputs : (& SourceToolNativeLink)])
  (:cold) : ResultSourceToolArchiveSnapshot
  (let
    [exec-inputs : SourceToolNativeLink
      (clone-source-tool-link-inputs link-inputs)]
    [rows : nlf.NativeLinkFacts (source-tool-link-rows link-inputs)]
    [max-slots : i64 exec-inputs.facts.archives.items.len]
    [ordered : (__tl_dyn-array i64) (__tl_make-array i64 max-slots)]
    [count : i64 0]
    (for [row (& rows.rows)]
      (when
        (nlf.native-link-kind? row (& (nlf.NativeLinkKind.Archive)))
        (let
          [slot : i64 (pa.find (& exec-inputs.facts.archives) (& row.value))]
          (when
            (and
              (>= slot 0)
              (not
                (string.eq
                  (&
                    (array-ref exec-inputs.facts.archives.items.slots slot).head)
                  "")))
            (let
              [seen? : bool false]
              (for [k (iterator.range 0 count)]
                (when (= (array-ref ordered k) slot) (set! seen? true)))
              (unless seen? (set! (array-ref ordered count) slot) (+= count 1)))))))
    (when
      (= count 0)
      (return
        (ResultSourceToolArchiveSnapshot.Ok (NoArchiveSnapshot) exec-inputs)))
    (let
      [abs-obj : String
        (native_tools.compiler-invocation-path obj-path (& tools.cwd))]
      [scratch-parent : String (fs.dirname (& abs-obj))]
      [cfg : snap.SnapshotConfig (snap.default-snapshot-config)]
      (match (snap.begin-snapshot-session
        (& scratch-parent)
        (& cfg)
        source-tool-snapshot-never-cancel)
        [(SnapshotSessionErr _)
          (ResultSourceToolArchiveSnapshot.Err
            "Error: failed to create external linker archive snapshot")]
        [(SnapshotSessionOk session0)
          (let
            [session : snap.SnapshotSession session0]
            [windows? : bool (be_facts.compiler-backend-target-windows? target)]
            (for [k (iterator.range 0 count)]
              (let
                [slot : i64 (array-ref ordered k)]
                [item
                  (& (array-ref exec-inputs.facts.archives.items.slots slot))]
                (match (pg.open-selected-archive-generation! item)
                  [(SelectedArchiveErr _)
                    (let
                      [_ : snap.SnapshotCleanupReport
                        (snap.abort-snapshot-session! session)]
                      (return
                        (ResultSourceToolArchiveSnapshot.Err
                          (str_cat.str-cat
                            "build: missing or superseded library generation "
                            (string.copy (& item.path))))))]
                  [(SelectedArchiveOk rgen0)
                    (let
                      [rgen : txn.VerifiedSupportGeneration rgen0]
                      [req : snap.SnapshotComponentRequest
                        (snap.SnapshotComponentRequest
                          (str_cat.str-cat
                            "dep-archive-"
                            (string.int->string k))
                          "archive"
                          (str_cat.str-cat
                            "a"
                            (string.int->string k)
                            (if windows?
                              ".lib"
                              ".a"))
                          (snap.ReadOnlyInput))]
                      [rep : snap.SnapshotReport
                        (snap.add-generation-component!
                          (&mut session)
                          (&mut rgen)
                          (& req)
                          source-tool-snapshot-never-cancel)]
                      [_closed : rooted.Outcome
                        (txn.close-verified-generation! rgen)]
                      (unless
                        (snap.report-ok? (& rep))
                        (let
                          [_ : snap.SnapshotCleanupReport
                            (snap.abort-snapshot-session! session)]
                          (return
                            (ResultSourceToolArchiveSnapshot.Err
                              (str_cat.str-cat
                                "build: failed to materialize selected archive "
                                (string.copy (& item.path))))))))])))
            (match (snap.finalize-snapshot!
              session
              source-tool-snapshot-never-cancel)
              [(SnapshotErr _)
                (ResultSourceToolArchiveSnapshot.Err
                  "Error: failed to finalize external linker archive snapshot")]
              [(SnapshotOkResult snapshot)
                (for [k (iterator.range 0 count)]
                  (let
                    [slot : i64 (array-ref ordered k)]
                    (set!
                      (array-ref exec-inputs.facts.archives.items.slots slot).file
                      (string.copy (snap.snapshot-path-at (& snapshot) k)))))
                (ResultSourceToolArchiveSnapshot.Ok
                  (LiveArchiveSnapshot snapshot)
                  exec-inputs)]))]))))

(define (source-tool-run-command-for
  [tools : (& native_tools.SourceToolBindings)]
  [target : be_state.CompilerBackendTarget]
  [command : process.ProcessCommand]
  [link-inputs : SourceToolNativeLink]
  [cancel : (& SourceToolCancel)])
  (:cold) : SourceToolCommandStatus
  (let
    [tool : String (process.command-executable command)]
    [_selected : unit
      (let
        [why : String (native_tools.selection-problem tools)]
        (unless (string.eq (& why) "") (return (Err why)))
        (when
          (and (native_tools.sealed? tools) (string.eq (& tool) ""))
          (return
            (Err
              (str_cat.str-cat
                (string.copy (& tools.origins.linker))
                ": the profile has no linker tool")))))]
    [command-to-run : process.ProcessCommand command]
    (when
      (and
        (be_facts.compiler-backend-target-windows? target)
        (> link-inputs.facts.archives.items.len 0))
      (let
        [buffer (byte_buf.from-array (__tl_make-array u8 rv.buffer-bytes))]
        (for [item (& link-inputs.facts.archives.items)]
          (when
            (not (string.eq (& item.file) ""))
            (unless
              (match (rv.acquire-beneath
                (&
                  (native_tools.compiler-invocation-path
                    (& (fs.dirname (& item.file)))
                    (& tools.cwd)))
                (& (fs.basename (& item.file)))
                (byte_buf.as-mut-bytes (&mut buffer))
                true
                item.size
                false)
                [(AcquiredFile observed)
                  (and
                    (= observed.size item.size)
                    (rv.digest-ok?
                      (& (native_lower.archive-content item))
                      (& observed)))]
                [_ false])
              (return
                (Err
                  (str_cat.str-cat
                    "build: missing or changed selected archive "
                    (string.copy (& item.path))))))))))
    (match (match (source-tool-run-output command-to-run cancel)
      [(ToolFinished result) result]
      [(ToolInterrupted)
        (source-tool-native-event! target (& tool) -1)
        (return (Err (string.copy (& source-tool-interrupted-message))))])
      [(OkProcessOutput output)
        (source-tool-native-event!
          target
          (& tool)
          (process.output-status output))
        (set!
          output.stdout
          (source-tool-link-diagnostic
            output.stdout
            (& link-inputs.facts.archives)))
        (set!
          output.stderr
          (source-tool-link-diagnostic
            output.stderr
            (& link-inputs.facts.archives)))
        (source-tool-forward-output output)
        (if (process.success? output)
          Ok
          (let
            [status : String
              (string.int->string (process.output-status output))]
            [notes : String
              (if (events.machine?)
                ""
                (let
                  [stderr : String (process.output-stderr output)]
                  (source-tool-link-failure-notes (& stderr) (& link-inputs))))]
            (Err
              (str_cat.str-cat
                (source-tool-host-link-error
                  (LinkHostFailed)
                  target
                  (str_cat.str-cat "'" tool "' exited with status " status))
                notes))))]
      [(ErrProcessOutput error)
        (source-tool-native-event! target (& tool) -1)
        (Err
          (source-tool-host-link-error
            (LinkHostUnavailable)
            target
            (str_cat.str-cat "'" tool "': " (process.error-message error))))])))

;; The host tool's name, status and error text stay in the note.
(define (source-tool-host-link-error
  [kind : cdiag.CompilerLinkKind]
  [target : be_state.CompilerBackendTarget]
  [detail : String])
  (:cold) : String
  (cdiag.compiler-diagnostic-link
    kind
    (&
      (str_cat.str-cat
        (match kind
          [(LinkHostUnavailable) "cannot start the host linker for target "]
          [_ "host linker failed for target "])
        (source-tool-target-name target)))
    (& detail)))

;; A pure linker failure as a coded diagnostic. Capacity and the other
;; invariant kinds keep their uncoded text: they are not fixable in the source.
(define (source-tool-static-link-error
  [linker : (& str)]
  [failure : (& link_graph.Failure)])
  (:cold) : String
  (match (& failure.kind)
    [(UndefinedSymbol)
      (cdiag.compiler-diagnostic-link
        (LinkUndefinedSymbol)
        (& failure.message)
        "")]
    [(DuplicateSymbol)
      (cdiag.compiler-diagnostic-link
        (LinkDuplicateSymbol)
        (& failure.message)
        "")]
    [(OutputWrite)
      (source-tool-output-write-error (string.copy (& failure.message)))]
    [_
      (str_cat.str-cat
        "Error: "
        (string.copy linker)
        ": "
        (string.copy (& failure.message)))]))

(define (source-tool-output-write-error [detail : String])
  (:cold) : String
  (cdiag.compiler-diagnostic-link
    (LinkOutputWrite)
    "cannot write the linked output"
    (& detail)))

(define (source-tool-command-for-target
  [_target : be_state.CompilerBackendTarget]
  [command : process.ProcessCommand])
  (:cold) : process.ProcessCommand
  command)

;; The linker arguments of `rows`, in their order: link.exe's, or the GNU
;; driver's as `typelisp metadata` reports them. A GNU link with archives is
;; one group; `link.exe` resolves a symbol from any library on its command line.
(define (source-tool-link-args
  [windows? : bool]
  [rows : (& nlf.NativeLinkFacts)])
  (:cold) : process.ProcessStringList
  (let
    [out : cli_svec.Vec (cli_svec.new)]
    [group? : bool
      (and
        (not windows?)
        (nlf.native-link-has? rows (nlf.NativeLinkKind.Archive)))]
    (when group? (cli_svec.push-ref! (&mut out) "-Wl,--start-group"))
    (for [row (& rows.rows)]
      (let
        [value : String (string.copy (& row.value))]
        (cli_svec.push-ref!
          (&mut out)
          (match (& row.kind)
            [(Library)
              (if windows?
                (str_cat.str-cat value ".lib")
                (str_cat.str-cat "-l" value))]
            [(SearchPath)
              (str_cat.str-cat
                (if windows?
                  "/LIBPATH:"
                  "-L")
                value)]
            [(Archive)
              (let
                [i (pa.find (& rows.archives) (& value))]
                (if (and windows? (>= i 0))
                  (string.copy (& (array-ref rows.archives.items.slots i).file))
                  value))]
            [_ value]))))
    (when group? (cli_svec.push-ref! (&mut out) "-Wl,--end-group"))
    (process.args-from-string-vec (& out))))

;; The freestanding host link is a validated external_link_plan (#7422) with
;; exact environment. With `verify?` its tool is sealed and its inputs
;; rechecked immediately before the spawn; without, the command is rendered
;; for a transcript only and nothing is read. A C-runtime link never reaches
;; here: it is the internal dynamic link (`build_native_dynamic_link`).
(define (source-tool-linux-link-command
  [tools : (& native_tools.SourceToolBindings)]
  [obj-path : String]
  [bin-path : String]
  [facts : (& nlf.NativeLinkFacts)]
  [verify? : bool])
  (:cold) : ResultSourceToolCommand
  (match (external_exec.freestanding-command
    (& (process.command-executable (& tools.linker)))
    (& (process.command-env (& tools.linker)))
    (& obj-path)
    facts
    (& bin-path)
    verify?
    (& (native_tools.pinned-linker tools)))
    [(external_exec.ExternalHostReady command) (Ok command)]
    [(external_exec.ExternalHostRejected why)
      (Err
        (str_cat.str-cat
          "Error: external link plan rejected: "
          (source-tool-link-diagnostic why (& facts.archives))))]))

;; Freestanding Win32: no CRT (no vcruntime140/ucrt/msvcrt) and only the
;; audited kernel32 plus ntdll system boundary.
;; The backend emits its own entry (_tl_start) plus kernel32-backed shims for the
;; CRT-ABI symbols the runtime/stdlib reference. Stdlib random seeding uses
;; kernel32 FFI only, so no advapi32; no COM (ole32/oleaut32) is needed either.
;; The import libraries the Windows runtime binding table names, in first-use
;; order (#8318): kernel32.lib, then ntdll.lib.
(define (source-tool-windows-link-libs)
  (:cold) : process.ProcessStringList
  (let
    [providers : (__tl_dyn-array String)
      (runtime_bindings.compiler-runtime-binding-providers "windows-x86_64")]
    [libs : process.ProcessStringList (process.args-empty)]
    [index : i64 (- (array-length providers) 1)]
    (while (>= index 0)
      (set!
        libs
        (process.args-cons (string.copy (& (array-ref providers index))) libs))
      (-= index 1))
    libs))

;; Keep the historical 256 MiB PE reserve used by the native-link scripts. The
;; freestanding entry now uses this stack only for bounded argv/fiber bootstrap;
;; `main`, including a self-hosted compiler, runs on the runtime-owned 1 GiB
;; fiber stack and no longer depends on this linker setting for correctness.
(define (source-tool-windows-stack-reserve-arg)
  (:cold) : String
  (str_cat.str-cat
    "/STACK:"
    (string.int->string runtime_bindings.windows-stack-reserve)))

;; A Windows debug image and its PDB share a directory and a stem.
(define (source-tool-pdb-path [bin-path : (& str)])
  (:cold) : String
  (source-tool-replace-extension (string.copy bin-path) ".pdb"))

;; The host linker takes the internal linker's default manifest as a compiled
;; `.res` file beside the object, so both routes embed the same RT_MANIFEST.
(define (source-tool-windows-manifest-path [obj-path : (& str)])
  (:cold) : String
  (str_cat.str-cat (string.copy obj-path) ".manifest.res"))

(define (source-tool-windows-runtime-path [obj-path : (& str)]) : String
  (str_cat.str-cat obj-path ".runtime.obj"))

(define (source-tool-windows-cwd-path [obj-path : (& str)]) : String
  (str_cat.str-cat obj-path ".link-cwd"))

(define (source-tool-remove-link-file [path : String]) : unit
  (if (string.eq (& path) "")
    0
    (fs.remove-file-status-owned path))
  unit)

(define (source-tool-remove-link-dir [path : String]) : unit
  (unless
    (string.eq (& path) "")
    (match (fs.try-remove-dir-if-exists (& path))
      [_ unit]))
  unit)

(define (source-tool-prepare-empty-dir [path : (& str)]) : SourceToolCommandStatus
  (match (fs.try-read-dir path)
    [(OkIoStringVector entries)
      (for [i (iterator.range 0 entries.items.len)]
        (let
          [child : String
            (fs.path-join path (& (array-ref entries.items.slots i)))]
          (source-tool-remove-link-file child)))
      (source-tool-remove-link-dir (string.copy path))]
    [(ErrIoStringVector _) unit])
  (match (fs.try-mkdir-if-missing path)
    [(OkIoUnit) (Ok)]
    [(ErrIoUnit error)
      (Err
        (str_cat.str-cat
          "failed to prepare private empty link working directory '"
          (string.copy path)
          "': "
          (io.error-message error)))]))

(define (source-tool-stage-pe-input
  [path : (& str)]
  [bytes : (__tl_dyn-array u8)]) : SourceToolCommandStatus
  (match (io.try-write-file path (__tl_bytes-view bytes 0 (array-length bytes)))
    [(OkIoUnit) (Ok)]
    [(ErrIoUnit error) (Err (io.error-message error))]))

;; Keep Windows external-linker archive arguments below MAX_PATH (260).
;; TypeLisp's own file I/O and revalidation use extended-length/relative
;; handles, whereas MSVC link.exe returns LNK1181 on overlong `.lib` paths.
(define source-tool-windows-archive-max-path : i64
  248)

(define (source-tool-windows-archive-path-too-long?
  [path : (& str)]
  [limit : i64]) : bool
  (and (> limit 0) (>= (string.string-length path) limit)))

(define (source-tool-remove-link-files [paths : (& cli_svec.Vec)]) : unit
  (for [i (iterator.range 0 (cli_svec.len paths))]
    (source-tool-remove-link-file (cli_svec.get paths i "")))
  unit)

(define (source-tool-windows-archive-ascii-letter? [c : char]) : bool
  (let
    [code : i64 (cast c : i64)]
    (or (and (>= code 65) (<= code 90)) (and (>= code 97) (<= code 122)))))

(define (source-tool-windows-drive-root-prefix? [path : (& str)] [end : i64]) : bool
  (or
    (and
      (= end 2)
      (source-tool-windows-archive-ascii-letter? (string.string-ref path 0))
      (string.char-eq (string.string-ref path 1) ':'))
    (and
      (= end 6)
      (string.char-eq (string.string-ref path 0) '\\')
      (string.char-eq (string.string-ref path 1) '\\')
      (or
        (string.char-eq (string.string-ref path 2) '?')
        (string.char-eq (string.string-ref path 2) '.'))
      (string.char-eq (string.string-ref path 3) '\\')
      (source-tool-windows-archive-ascii-letter? (string.string-ref path 4))
      (string.char-eq (string.string-ref path 5) ':'))))

;; Split an archive path into `(parent, leaf)` for `rooted.open-root` +
;; `rooted.open-reader`. Unlike `fs.dirname`, this preserves the trailing root
;; separator on `X:` and `\\?\X:` drive roots (so `GetFullPathNameW` opens the
;; drive root rather than drive-relative cwd or the raw volume device) and `/`
;; on POSIX roots.
(define (source-tool-windows-archive-parent-leaf [path : (& str)]) : (Tuple
    String
    String)
  (let
    [n : i64 (string.string-length path)]
    [last : i64 -1]
    [i : i64 0]
    (while (< i n)
      (when (fs.path-separator? (string.string-ref path i)) (set! last i))
      (+= i 1))
    (if (< last 0)
      (tuple "." (string.copy path))
      (let
        [leaf : String (string.substring path (+ last 1) (- n (+ last 1)))]
        [end : i64 last]
        (while (and
          (> end 0)
          (fs.path-separator? (string.string-ref path (- end 1))))
          (-= end 1))
        (let
          [parent : String
            (cond
              [(= end 0) (string.substring path 0 1)]
              [(source-tool-windows-drive-root-prefix? path end)
                (string.substring path 0 (+ end 1))]
              [else (string.substring path 0 end)])]
          (tuple parent leaf))))))

(define (source-tool-windows-stage-archive
  [src : (& str)]
  [dst : (& str)]
  [expected-size : i64]
  [expected-digest : (& str)]) : SourceToolCommandStatus
  (let
    [verify-digest? : bool (not (string.eq expected-digest ""))]
    [max-bytes : i64
      (if verify-digest?
        expected-size
        archive.max-archive-bytes)]
    (when
      (or (< max-bytes 0) (> max-bytes archive.max-archive-bytes))
      (return
        (Err
          (str_cat.str-cat
            "build: missing or changed selected archive "
            (string.copy src)))))
    (let
      [split : (Tuple String String)
        (source-tool-windows-archive-parent-leaf src)]
      (with
        ([dir
            (rooted.open-root (& (tuple-ref split 0)) rooted.never-cancelled)
            rooted.drop-directory])
        (unless
          (rooted.ok? (rooted.directory-status (& dir)).operation)
          (return
            (Err
              (str_cat.str-cat
                "build: cannot read archive '"
                (string.copy src)
                "' for Windows link staging"))))
        (with
          ([reader
              (rooted.open-reader
                (& dir)
                (& (tuple-ref split 1))
                rooted.continue-read)
              rooted.drop-reader])
          (match (rooted.reader-status (& reader)).operation
            [(rooted.Ok) unit]
            [(or (rooted.UnsafeResolution) (rooted.WrongKind))
              (return
                (Err
                  (str_cat.str-cat
                    "build: refusing to stage non-regular or linked archive '"
                    (string.copy src)
                    "' for Windows link staging")))]
            [_
              (return
                (Err
                  (str_cat.str-cat
                    "build: cannot read archive '"
                    (string.copy src)
                    "' for Windows link staging")))])
          (let
            [snap : rooted.ReaderSnapshot
              (rooted.reader-snapshot (& reader) rooted.continue-read)]
            (unless
              (rooted.snapshot-identified? (& snap))
              (return
                (Err
                  (str_cat.str-cat
                    "build: cannot read archive '"
                    (string.copy src)
                    "' for Windows link staging"))))
            (when
              (or
                (< snap.length 0)
                (if verify-digest?
                  (!= snap.length expected-size)
                  (> snap.length max-bytes)))
              (return
                (Err
                  (str_cat.str-cat
                    (if verify-digest?
                      "build: missing or changed selected archive "
                      "build: archive exceeds size limit for Windows link staging: ")
                    (string.copy src)))))
            (let
              [contents (byte_buf.from-array (__tl_make-array u8 snap.length))]
              [probe (byte_buf.from-array (__tl_make-array u8 1))]
              [state : sha256.Sha256State (sha256.new)]
              [pos : i64 0]
              (while (< pos snap.length)
                (let
                  [rem : i64 (- snap.length pos)]
                  [want : i64
                    (if (< rem 1048576)
                      rem
                      1048576)]
                  [dest-view
                    (byte_buf.bytes-mut-slice-view
                      (byte_buf.as-mut-bytes (&mut contents))
                      pos
                      want)]
                  (match (rooted.read-into!
                    (&mut reader)
                    dest-view
                    want
                    rooted.continue-read)
                    [(Err _)
                      (return
                        (Err
                          (str_cat.str-cat
                            "build: cannot read archive '"
                            (string.copy src)
                            "' for Windows link staging")))]
                    [(Ok n)
                      (when
                        (or (<= n 0) (> n want))
                        (return
                          (Err
                            (str_cat.str-cat
                              "build: missing or changed selected archive "
                              (string.copy src)))))
                      (when
                        verify-digest?
                        (match (sha256.update!
                          (&mut state)
                          (byte_buf.bytes-slice-view
                            (byte_buf.as-bytes (& contents))
                            pos
                            n))
                          [(sha256.Sha256UpdateOk) unit]
                          [_
                            (return
                              (Err
                                (str_cat.str-cat
                                  "build: cannot digest archive "
                                  (string.copy src))))]))
                      (+= pos n)])))
              (match (rooted.read-into!
                (&mut reader)
                (byte_buf.as-mut-bytes (&mut probe))
                1
                rooted.continue-read)
                [(Ok 0) unit]
                [_
                  (return
                    (Err
                      (str_cat.str-cat
                        "build: missing or changed selected archive "
                        (string.copy src))))])
              (when
                verify-digest?
                (match (sha256.finalize! (&mut state))
                  [(sha256.Sha256FinalizeOk hash)
                    (let
                      [actual : String (sha256.to-hex (& hash))]
                      (unless
                        (string.eq (& actual) expected-digest)
                        (return
                          (Err
                            (str_cat.str-cat
                              "build: missing or changed selected archive "
                              (string.copy src))))))]
                  [_
                    (return
                      (Err
                        (str_cat.str-cat
                          "build: cannot digest archive "
                          (string.copy src))))]))
              (unless
                (rooted.ok? (rooted.close-reader! (&mut reader)))
                (return
                  (Err
                    (str_cat.str-cat
                      "build: cannot read archive '"
                      (string.copy src)
                      "' for Windows link staging"))))
              (match (io.try-write-file dst (byte_buf.as-bytes (& contents)))
                [(OkIoUnit) (Ok)]
                [(ErrIoUnit error)
                  (source-tool-remove-link-file (string.copy dst))
                  (Err
                    (str_cat.str-cat
                      "build: cannot stage archive '"
                      (string.copy dst)
                      "': "
                      (io.error-message error)))]))))))))

(define (source-tool-windows-stage-long-archives!
  [tools : (& native_tools.SourceToolBindings)]
  [obj-path : (& str)]
  [plan-inputs : (&mut SourceToolNativeLink)]
  [staged-paths : (&mut cli_svec.Vec)]
  [limit : i64])
  (:cold) : SourceToolCommandStatus
  (when (<= limit 0) (return (Ok)))
  (for [i (iterator.range 0 (nlf.native-link-facts-len (& plan-inputs.facts)))]
    (when
      (nlf.native-link-kind?
        (& (array-ref plan-inputs.facts.rows.slots i))
        (& (nlf.NativeLinkKind.Archive)))
      (let
        [row-val : String
          (string.copy (& (array-ref plan-inputs.facts.rows.slots i).value))]
        [idx : i64 (pa.find (& plan-inputs.facts.archives) (& row-val))]
        [has-file? : bool
          (and
            (>= idx 0)
            (not
              (string.eq
                (& (array-ref plan-inputs.facts.archives.items.slots idx).file)
                "")))]
        [raw-path : String
          (if has-file?
            (string.copy
              (& (array-ref plan-inputs.facts.archives.items.slots idx).file))
            (string.copy (& row-val)))]
        [orig-path : String
          (native_tools.compiler-invocation-path (& raw-path) (& tools.cwd))]
        (when
          (source-tool-windows-archive-path-too-long? (& orig-path) limit)
          (let
            [staged : String
              (native_tools.compiler-invocation-path
                (&
                  (str_cat.str-cat
                    (string.copy obj-path)
                    ".a"
                    (string.int->string i)
                    ".lib"))
                (& tools.cwd))]
            (when
              (<
                (string.string-length (& staged))
                (string.string-length (& orig-path)))
              (let
                [expected-size : i64
                  (if (>= idx 0)
                    (array-ref plan-inputs.facts.archives.items.slots idx).size
                    0)]
                [expected-digest : String
                  (if (>= idx 0)
                    (string.copy
                      (&
                        (array-ref plan-inputs.facts.archives.items.slots idx).digest))
                    "")]
                (try
                  (source-tool-windows-stage-archive
                    (& orig-path)
                    (& staged)
                    expected-size
                    (& expected-digest)))
                (cli_svec.push-ref! staged-paths (string.copy (& staged)))
                (if (>= idx 0)
                  (set!
                    (array-ref plan-inputs.facts.archives.items.slots idx).file
                    staged)
                  (set! (array-ref plan-inputs.facts.rows.slots i).value staged)))))))))
  (Ok))

(define (source-tool-windows-linker-args
  [obj-path : String]
  [bin-path : String]
  [link-inputs : (& SourceToolNativeLink)]
  [rows : (& nlf.NativeLinkFacts)]
  [debug? : bool]
  [pdb-name : String])
  (:cold) : process.ProcessStringList
  (let
    [include-manifest?
      (match (& link-inputs.windows-manifest.mode)
        [(None) false]
        [_ true])]
    [manifest : String (source-tool-windows-manifest-path (& obj-path))]
    [tail : process.ProcessStringList
      (process.args-cons
        (str_cat.str-cat "/OUT:" bin-path)
        (process.args-cons
          "/SUBSYSTEM:CONSOLE"
          (process.args-cons
            (str_cat.str-cat
              "/ENTRY:"
              (string.copy (& runtime_bindings.windows-process-entry)))
            (process.args-cons
              "/NODEFAULTLIB"
              (process.args-cons
                "/DYNAMICBASE:NO"
                (process.args-cons
                  (source-tool-windows-stack-reserve-arg)
                  (process.args-append
                    (source-tool-link-args true rows)
                    (source-tool-windows-link-libs))))))))]
    [objects
      (if link-inputs.win64-runtime
        (process.args-cons (source-tool-windows-runtime-path (& obj-path)) tail)
        tail)]
    [args : process.ProcessStringList
      (process.args-cons
        obj-path
        (if include-manifest?
          (process.args-cons manifest objects)
          objects))]
    (process.args-cons
      "/NOLOGO"
      ;; The image timestamp and debug GUID derive from the inputs, so linking
      ;; the same objects again produces the same bytes.
      (process.args-cons
        "/Brepro"
        (process.args-cons
          "/OPT:REF"
          ;; The PDB is written beside the image under the image's stem; the
          ;; image names it by its published basename.
          (if debug?
            (process.args-cons
              "/DEBUG"
              (process.args-cons (str_cat.str-cat "/PDBALTPATH:" pdb-name) args))
            args))))))

(defstruct WindowsSealedLinkPlan
  (command process.ProcessCommand)
  (cwd String)
  (artifacts win_plan.WindowsArtifactInventory)
  (sealed? bool))

(defenum ResultWindowsSealedLinkPlan
  (Ok WindowsSealedLinkPlan)
  (Err String))

(define (source-tool-windows-empty-inventory [bin-path : (& str)]) : win_plan.WindowsArtifactInventory
  (win_plan.WindowsArtifactInventory (string.copy bin-path) "" "" true "" "" ""))

(define (source-tool-windows-lib-filename [name : (& str)]) : String
  (let
    [low : String (win_plan.ascii-lower name)]
    [len : i64 (string.string-length (& low))]
    (if (and (>= len 4) (string.is-string-prefix-at (& low) ".lib" (- len 4)))
      (string.copy name)
      (str_cat.str-cat (string.copy name) ".lib"))))

(define (source-tool-windows-lib-title-filename [name : (& str)]) : String
  (let
    [low : String (win_plan.ascii-lower name)]
    [len : i64 (string.string-length (& low))]
    (if (and (>= len 4) (string.is-string-prefix-at (& low) ".lib" (- len 4)))
      (str_cat.str-cat (string.substring name 0 (- len 4)) ".Lib")
      (str_cat.str-cat (string.copy name) ".Lib"))))

(define (source-tool-windows-file-exists? [path : (& str)]) : bool
  (match (io.try-file-exists? path)
    [(OkIoBool ok) ok]
    [(ErrIoBool _) false]))

(define (source-tool-windows-path-leaf [path : (& str)]) : String
  (let
    [len : i64 (string.string-length path)]
    [last : i64 -1]
    (for [i (iterator.range 0 len)]
      (let
        [c : char (string.string-ref path i)]
        (when (or (= c '/') (= c '\\')) (set! last i))))
    (if (< last 0)
      (string.copy path)
      (string.substring path (+ last 1) (- len (+ last 1))))))

(define (source-tool-windows-find-sealed-file
  [files : (& f (__tl_dyn-array native_types.ProfileFile))]
  [lib-name : (& str)]) : i64
  (let
    [want-low : String
      (win_plan.ascii-lower (& (source-tool-windows-lib-filename lib-name)))]
    (for [i (iterator.range 0 (array-length files))]
      (let
        [pf : (& f native_types.ProfileFile) (& (array-ref (deref files) i))]
        [leaf : String (source-tool-windows-path-leaf (& pf.path.relative))]
        [leaf-low : String (win_plan.ascii-lower (& leaf))]
        (when (string.eq (& leaf-low) (& want-low)) (return i))))
    -1))

(define (source-tool-windows-resolve-lib-in-roots
  [roots : (& r (__tl_dyn-array native_types.NativeRootBinding))]
  [count : i64]
  [name : (& str)]
  [mode : (& win_plan.WindowsPathMode)]) : (Tuple bool String String)
  (let
    [lower-name : String (source-tool-windows-lib-filename name)]
    [title-name : String (source-tool-windows-lib-title-filename name)]
    (for [i (iterator.range 0 count)]
      (let
        [root : (& r native_types.NativeRootBinding)
          (& (array-ref (deref roots) i))]
        [cand1 : String
          (win_plan.join-host-path (& root.host-path) (& lower-name) mode)]
        (when
          (source-tool-windows-file-exists? (& cand1))
          (return (tuple true (string.copy (& root.root-id)) lower-name)))
        (let
          [cand2 : String
            (win_plan.join-host-path (& root.host-path) (& title-name) mode)]
          (when
            (source-tool-windows-file-exists? (& cand2))
            (return (tuple true (string.copy (& root.root-id)) title-name)))))))
  (tuple false "" ""))

(define (source-tool-windows-sealed-link-plan
  [tools : (& native_tools.SourceToolBindings)]
  [sealed : (& s native_tools.SealedSelection)]
  [obj-path : (& str)]
  [bin-path : (& str)]
  [link-inputs : (& l SourceToolNativeLink)]
  [debug? : bool]
  [pdb-name : (& str)]
  [verify? : bool])
  (:cold) : ResultWindowsSealedLinkPlan
  (let
    [abs-obj : String
      (native_tools.compiler-invocation-path obj-path (& tools.cwd))]
    [abs-bin : String
      (native_tools.compiler-invocation-path bin-path (& tools.cwd))]
    [scratch : String
      (native_tools.compiler-invocation-path
        (& (fs.dirname (& abs-obj)))
        (& tools.cwd))]
    [cwd-path : String (source-tool-windows-cwd-path (& abs-obj))]
    [path-mode : win_plan.WindowsPathMode
      (cfg
        windows
        (win_plan.WindowsHostPaths)
        (if (win_plan.windows-absolute-path? (& scratch))
          (win_plan.WindowsHostPaths)
          (win_plan.PosixFakeToolHostPaths)))]
    [profile : native_types.NativeToolchainProfile
      (win_plan.freestanding-windows-profile
        (clone_gen.deep sealed.windows-linker-flavor)
        debug?)]
    [facts : nlf.NativeLinkFacts (source-tool-link-rows link-inputs)]
    [include-manifest? : bool
      (match (& link-inputs.windows-manifest.mode)
        [(None) false]
        [_ true])]
    [manifest-path : String (source-tool-windows-manifest-path (& abs-obj))]
    [runtime-path : String (source-tool-windows-runtime-path (& abs-obj))]
    [providers : (__tl_dyn-array String)
      (runtime_bindings.compiler-runtime-binding-providers "windows-x86_64")]
    [max-roots : i64
      (+
        1
        (array-length (& sealed.library-roots))
        (nlf.native-link-facts-len (& facts))
        facts.archives.items.len)]
    [root-bindings : (__tl_dyn-array native_types.NativeRootBinding)
      (__tl_make-array native_types.NativeRootBinding max-roots)]
    [root-count : i64 0]
    [search-bindings : (__tl_dyn-array native_types.NativeRootBinding)
      (__tl_make-array
        native_types.NativeRootBinding
        (+ 1 (nlf.native-link-facts-len (& facts))))]
    [search-count : i64 0]
    [ev : native_builder.NativeEventBuilder
      (native_builder.event-builder
        (+
          32
          (nlf.native-link-facts-len (& facts))
          (array-length (& providers))))]
    [origin : native_types.NativeLinkProvenance
      (native_types.CommandLineOrigin (cast 0 : u64))]
    [effective-pdb : String
      (if debug?
        (if (> (string.string-length pdb-name) 0)
          (string.copy pdb-name)
          (fs.basename (& (source-tool-pdb-path (& abs-bin)))))
        "")]
    ;; Root 0: work directory holding the primary object, runtime.obj and manifest.res.
    (set!
      (array-ref root-bindings 0)
      (native_types.NativeRootBinding "work" (string.copy (& scratch))))
    (set! root-count 1)
    ;; Profile library roots (e.g., vc-lib, ucrt-lib, um-lib).
    (for [i (iterator.range 0 (array-length (& sealed.library-roots)))]
      (let
        [r : (& s native_types.NativeRootBinding)
          (& (array-ref sealed.library-roots i))]
        (set!
          (array-ref root-bindings root-count)
          (native_types.NativeRootBinding
            (string.copy (& r.root-id))
            (string.copy (& r.host-path))))
        (set! root-count (+ root-count 1))))
    (native_builder.append!
      (&mut ev)
      (clone_gen.deep origin)
      (native_types.FileInput
        (native_types.NativePathRef
          "work"
          (fs.basename (& abs-obj))
          (native_types.ObjectFile)
          (native_types.UnspecifiedContent))))
    (when
      include-manifest?
      (native_builder.append!
        (&mut ev)
        (clone_gen.deep origin)
        (native_types.ResourceInput
          (native_types.NativePathRef
            "work"
            (fs.basename (& manifest-path))
            (native_types.ResourceFile)
            (native_types.UnspecifiedContent)))))
    (when
      link-inputs.win64-runtime
      (native_builder.append!
        (&mut ev)
        (clone_gen.deep origin)
        (native_types.FileInput
          (native_types.NativePathRef
            "work"
            (fs.basename (& runtime-path))
            (native_types.ObjectFile)
            (native_types.UnspecifiedContent)))))
    ;; Collect all declared SearchPath roots before resolving any Library rows
    ;; so CLI --link-search-dir entries appearing after extern/package/--link-lib
    ;; rows are visible to every library lookup.
    (for [i (iterator.range 0 (nlf.native-link-facts-len (& facts)))]
      (let
        [row : (& facts nlf.NativeLinkFact) (& (array-ref facts.rows.slots i))]
        (match (& row.kind)
          [(nlf.NativeLinkKind.SearchPath)
            (let
              [dir : String
                (native_tools.compiler-invocation-path
                  (& row.value)
                  (& tools.cwd))]
              [rid : String
                (str_cat.str-cat "search-" (string.int->string search-count))]
              (set!
                (array-ref root-bindings root-count)
                (native_types.NativeRootBinding
                  (string.copy (& rid))
                  (string.copy (& dir))))
              (set! root-count (+ root-count 1))
              (set!
                (array-ref search-bindings search-count)
                (native_types.NativeRootBinding rid dir))
              (set! search-count (+ search-count 1)))]
          [_ unit])))
    (for [i (iterator.range 0 (nlf.native-link-facts-len (& facts)))]
      (let
        [row : (& facts nlf.NativeLinkFact) (& (array-ref facts.rows.slots i))]
        (match (& row.kind)
          [(nlf.NativeLinkKind.SearchPath) unit]
          [(nlf.NativeLinkKind.RawArg)
            (return
              (Err
                (str_cat.str-cat
                  "Error: external link plan rejected: unsafe-argument: ExternalCompatibilityArg '"
                  (string.copy (& row.value))
                  "' is rejected fail-closed on Windows")))]
          [(nlf.NativeLinkKind.Archive)
            (let
              [idx : i64 (pa.find (& facts.archives) (& row.value))]
              [has-file? : bool
                (and
                  (>= idx 0)
                  (not
                    (string.eq
                      (& (array-ref facts.archives.items.slots idx).file)
                      "")))]
              [raw-path : String
                (if has-file?
                  (string.copy
                    (& (array-ref facts.archives.items.slots idx).file))
                  (string.copy (& row.value)))]
              [file-path : String
                (native_tools.compiler-invocation-path
                  (& raw-path)
                  (& tools.cwd))]
              [dir : String (fs.dirname (& file-path))]
              [rid : String (str_cat.str-cat "archive-" (string.int->string i))]
              (set!
                (array-ref root-bindings root-count)
                (native_types.NativeRootBinding (string.copy (& rid)) dir))
              (set! root-count (+ root-count 1))
              (native_builder.append!
                (&mut ev)
                (clone_gen.deep origin)
                (native_types.FileInput
                  (native_types.NativePathRef
                    rid
                    (fs.basename (& file-path))
                    (native_types.StaticArchiveFile)
                    (if (>= idx 0)
                      (native_lower.archive-content
                        (& (array-ref facts.archives.items.slots idx)))
                      (native_types.UnspecifiedContent))))))]
          [(nlf.NativeLinkKind.WindowsResource)
            (let
              [file-path : String
                (native_tools.compiler-invocation-path
                  (& row.value)
                  (& tools.cwd))]
              [dir : String (fs.dirname (& file-path))]
              [rid : String (str_cat.str-cat "res-" (string.int->string i))]
              (set!
                (array-ref root-bindings root-count)
                (native_types.NativeRootBinding (string.copy (& rid)) dir))
              (set! root-count (+ root-count 1))
              (native_builder.append!
                (&mut ev)
                (clone_gen.deep origin)
                (native_types.ResourceInput
                  (native_types.NativePathRef
                    rid
                    (fs.basename (& file-path))
                    (native_types.ResourceFile)
                    (native_types.UnspecifiedContent)))))]
          [(nlf.NativeLinkKind.WindowsManifest) unit]
          [(nlf.NativeLinkKind.Library)
            (let
              [found-search : (Tuple bool String String)
                (source-tool-windows-resolve-lib-in-roots
                  (& search-bindings)
                  search-count
                  (& row.value)
                  (& path-mode))]
              (if (tuple-ref found-search 0)
                (native_builder.append!
                  (&mut ev)
                  (clone_gen.deep origin)
                  (native_types.FileInput
                    (native_types.NativePathRef
                      (tuple-ref found-search 1)
                      (tuple-ref found-search 2)
                      (native_types.ImportLibraryFile)
                      (native_types.UnspecifiedContent))))
                (let
                  [sealed-idx : i64
                    (source-tool-windows-find-sealed-file
                      (& sealed.files)
                      (& row.value))]
                  (if (>= sealed-idx 0)
                    (native_builder.append!
                      (&mut ev)
                      (clone_gen.deep origin)
                      (native_types.FileInput
                        (clone_gen.deep
                          (array-ref sealed.files sealed-idx).path)))
                    (let
                      [found-root : (Tuple bool String String)
                        (source-tool-windows-resolve-lib-in-roots
                          (& sealed.library-roots)
                          (array-length (& sealed.library-roots))
                          (& row.value)
                          (& path-mode))]
                      (unless
                        (tuple-ref found-root 0)
                        (return
                          (Err
                            (str_cat.str-cat
                              "Error: external link plan rejected: library '"
                              (string.copy (& row.value))
                              "' not found beneath declared search roots or selected profile roots; ambient LIB is never searched"))))
                      (native_builder.append!
                        (&mut ev)
                        (clone_gen.deep origin)
                        (native_types.FileInput
                          (native_types.NativePathRef
                            (tuple-ref found-root 1)
                            (tuple-ref found-root 2)
                            (native_types.ImportLibraryFile)
                            (native_types.UnspecifiedContent)))))))))])))
    ;; Freestanding runtime import libraries (`kernel32.lib`, `ntdll.lib`) resolved
    ;; strictly from the sealed profile's files (matched by leaf basename) and bound library roots.
    (for [p (iterator.range 0 (array-length (& providers)))]
      (let
        [prov : String (string.copy (& (array-ref providers p)))]
        [prov-low : String (win_plan.ascii-lower (& prov))]
        [sealed-idx : i64
          (source-tool-windows-find-sealed-file (& sealed.files) (& prov))]
        (if (>= sealed-idx 0)
          (native_builder.append!
            (&mut ev)
            (clone_gen.deep origin)
            (native_types.FileInput
              (clone_gen.deep (array-ref sealed.files sealed-idx).path)))
          (let
            [found : (Tuple bool String String)
              (source-tool-windows-resolve-lib-in-roots
                (& sealed.library-roots)
                (array-length (& sealed.library-roots))
                (& prov)
                (& path-mode))]
            (if (tuple-ref found 0)
              (native_builder.append!
                (&mut ev)
                (clone_gen.deep origin)
                (native_types.FileInput
                  (native_types.NativePathRef
                    (tuple-ref found 1)
                    (tuple-ref found 2)
                    (native_types.ImportLibraryFile)
                    (native_types.UnspecifiedContent))))
              ;; `ntdll.lib` only backs the `abi-fixture` NtCreateFile binding;
              ;; minimal xwin profiles seal kernel32.lib without ntdll.lib.
              ;; Never pass a bare library name or search ambient LIB.
              (when
                (not (string.eq (& prov-low) "ntdll.lib"))
                (return
                  (Err
                    (str_cat.str-cat
                      "Error: external link plan rejected: required system import library '"
                      prov
                      "' not found beneath selected profile roots; ambient LIB is never searched")))))))))
    (let
      [limits (native_lower.lower-limits)]
      [out-kind : native_types.NativeOutputKind
        (native_types.FreestandingStaticExecutable)]
      (native_builder.append-controls-with-section-gc!
        (&mut ev)
        (& profile)
        (& out-kind)
        (native_types.CollectUnusedSections)
        (native_builder.ProfileSectionGcOrigin)
        (& limits))
      (when
        debug?
        (for [k (iterator.range 0 ev.count)]
          (match (& (array-ref ev.slots k).payload)
            [(native_types.Control (native_types.DebugControl _))
              (set!
                (array-ref ev.slots k).payload
                (native_types.Control
                  (native_types.DebugControl
                    (native_types.DebugPolicy
                      (native_types.CodeViewDebug)
                      (native_types.NoBuildId)
                      (native_types.LogicalPdb
                        (native_types.NativePathRef
                          "work"
                          (string.copy (& effective-pdb))
                          (native_types.DebugFile)
                          (native_types.UnspecifiedContent)))
                      true))))]
            [_ unit])))
      (let
        [logical-roots : (__tl_dyn-array native_types.LogicalRoot)
          (__tl_make-array native_types.LogicalRoot root-count)]
        [final-bindings : (__tl_dyn-array native_types.NativeRootBinding)
          (__tl_make-array native_types.NativeRootBinding root-count)]
        (for [i (iterator.range 0 root-count)]
          (set!
            (array-ref logical-roots i)
            (native_types.LogicalRoot
              (string.copy (& (array-ref root-bindings i).root-id))
              (native_types.UnspecifiedContent)))
          (set!
            (array-ref final-bindings i)
            (native_types.NativeRootBinding
              (string.copy (& (array-ref root-bindings i).root-id))
              (string.copy (& (array-ref root-bindings i).host-path)))))
        (let
          [built : native_builder.NativeBuildResult
            (native_builder.finish
              ev
              (& profile)
              (native_types.FreestandingStaticExecutable)
              "windows-external-link"
              logical-roots
              (native_types.HermeticInputs)
              (& limits))]
          [manifest : native_types.NativeLinkManifest
            (match built
              [(native_builder.BuiltManifest m) m]
              [(native_builder.BuildRejected why)
                (return
                  (Err
                    (str_cat.str-cat "Error: external link plan rejected: " why)))])]
          [semantic : native_types.NativeLinkSemanticInput
            (native_types.NativeLinkSemanticInput manifest profile)]
          [env-rows : (__tl_dyn-array external_plan.ExternalEnvRow)
            (__tl_make-array external_plan.ExternalEnvRow 2)]
          (set!
            (array-ref env-rows 0)
            (external_plan.ExternalEnvRow
              "TMP"
              (win_plan.normalize-host-path (& scratch) (& path-mode))))
          (set!
            (array-ref env-rows 1)
            (external_plan.ExternalEnvRow
              "TEMP"
              (win_plan.normalize-host-path (& scratch) (& path-mode))))
          (let
            [tool-binding : win_plan.WindowsToolBinding
              (win_plan.WindowsToolBinding
                (clone_gen.deep sealed.windows-linker-flavor)
                (process.command-executable (& tools.linker))
                (clone_gen.deep sealed.linker))]
            [request : win_plan.WindowsLinkRequest
              (win_plan.WindowsLinkRequest
                semantic
                final-bindings
                tool-binding
                env-rows
                (string.copy (& cwd-path))
                (string.copy (& abs-bin))
                (if debug?
                  (source-tool-pdb-path (& abs-bin))
                  "")
                ""
                path-mode)]
            (match (win_plan.render (& request))
              [(win_plan.WindowsRejected why)
                (Err
                  (str_cat.str-cat
                    "Error: external link plan rejected: "
                    (external_plan.rejection-text (& why))))]
              [(win_plan.WindowsPlanned step)
                (when
                  verify?
                  (match (external_exec.verify-windows (& step))
                    [(external_exec.ExternalStale why)
                      (return
                        (Err
                          (str_cat.str-cat
                            "Error: external link plan rejected: "
                            why)))]
                    [_ unit]))
                (Ok
                  (WindowsSealedLinkPlan
                    (external_exec.command-windows (& step))
                    (string.copy (& step.cwd))
                    (clone_gen.deep step.artifacts)
                    true))])))))))

(define (source-tool-windows-link-plan
  [tools : (& native_tools.SourceToolBindings)]
  [obj-path : String]
  [bin-path : String]
  [link-inputs : (& SourceToolNativeLink)]
  [debug? : bool]
  [pdb-name : String]
  [verify? : bool])
  (:cold) : ResultWindowsSealedLinkPlan
  (match (& tools.selection)
    [(ProfileSealed sealed)
      (source-tool-windows-sealed-link-plan
        tools
        sealed
        (& obj-path)
        (& bin-path)
        link-inputs
        debug?
        (& pdb-name)
        verify?)]
    [_
      (Err
        "Error: Windows external link requires a selected toolchain profile (run `typelisp toolchain discover-windows --store` or `typelisp toolchain import-windows --store`)")]))

(define (source-tool-windows-linker-command
  [tools : (& native_tools.SourceToolBindings)]
  [obj-path : String]
  [bin-path : String]
  [link-inputs : (& SourceToolNativeLink)]
  [debug? : bool]
  [pdb-name : String])
  (:cold) : ResultSourceToolCommand
  (match (source-tool-windows-link-plan
    tools
    obj-path
    bin-path
    link-inputs
    debug?
    pdb-name
    false)
    [(Ok plan) (Ok plan.command)]
    [(Err message) (Err message)]))

(define (source-tool-bind-command
  [binding : (& process.ProcessCommand)]
  [args : process.ProcessStringList]) : process.ProcessCommand
  (let
    [command : process.ProcessCommand
      (process.command (process.command-executable binding) args)]
    (if (process.command-env-exact? binding)
      (process.command-with-exact-env-list
        command
        (process.command-env binding))
      (process.command-with-env-list command (process.command-env binding)))))

(define (source-tool-clean-temp-step
  [first : SourceToolCommandStatus]
  [path : (& path str)]
  [removed : io.ResultIoUnit])
  (:cold) : SourceToolCommandStatus
  (match first
    [(Err message) (Err message)]
    [(Ok)
      (match removed
        [(OkIoUnit) (Ok)]
        [(ErrIoUnit error)
          (Err
            (str_cat.str-cat
              "failed to remove temporary path '"
              (string.copy path)
              "': "
              (io.error-message error)))])]))

;; Attempt every removal in order and keep the first failure.
(define (source-tool-clean-temp
  [temp-dir : String]
  [asm-path : String]
  [obj-path : String]
  [bin-path : String]
  [remove-bin : bool])
  (:cold) : SourceToolCommandStatus
  (let
    [status : SourceToolCommandStatus
      (source-tool-clean-temp-step
        (Ok)
        (& asm-path)
        (source-tool-try-remove-file-if-exists asm-path))]
    (set!
      status
      (source-tool-clean-temp-step
        status
        (& obj-path)
        (source-tool-try-remove-file-if-exists obj-path)))
    ;; A Windows debug link writes its PDB beside the image.
    (when
      remove-bin
      (let
        [pdb : String (source-tool-pdb-path (& bin-path))]
        (set!
          status
          (source-tool-clean-temp-step
            status
            (& pdb)
            (source-tool-try-remove-file-if-exists pdb)))
        (set!
          status
          (source-tool-clean-temp-step
            status
            (& bin-path)
            (source-tool-try-remove-file-if-exists bin-path)))))
    (source-tool-clean-temp-step
      status
      (& temp-dir)
      (source-tool-try-remove-dir-if-exists temp-dir))))

;; The exit status after temporary cleanup. A cleanup failure after success is
;; reported and fails the command; after a failure, the command's status wins.
(define (source-tool-temp-cleanup-status
  [status : i64]
  [cleanup : SourceToolCommandStatus])
  (:cold) : i64
  (match cleanup
    [(Ok) status]
    [(Err message)
      (if (= status 0)
        (begin
          (events.report-error message)
          1)
        ;; First error wins: the cleanup failure is secondary.
        status)]))

(define (source-tool-assemble-text
  [target : be_state.CompilerBackendTarget]
  [asm-path : (& asm-path str)]
  [obj-path : (& obj-path str)]
  [asm : (& asm str)]) : SourceToolCommandStatus
  (let
    [result : ResultSourceToolString
      (match target
        [(Linux)
          (match (linux_asm.assemble-linux-x64 asm)
            [(Ok object) (Ok object)]
            [(Err reason) (Err reason)])]
        [(Windows)
          (match (windows_asm.assemble-windows-x64 asm)
            [(Ok object) (Ok object)]
            [(Err reason) (Err reason)])])]
    (match result
      [(Err message)
        (Err
          (cdiag.compiler-diagnostic-render-tool-source
            (&
              (cdiag.compiler-diagnostic-object-assembly
                (string.copy asm-path)
                (source-tool-target-name target)
                message))))]
      [(Ok object)
        (source-tool-write-file
          obj-path
          (& object)
          (cdiag.compiler-diagnostic-tool-message
            (ToolWrite)
            (& (str_cat.str-cat "cannot write object " (string.copy obj-path)))))])))

(define (source-tool-assemble
  [target : be_state.CompilerBackendTarget]
  [asm-path : String]
  [obj-path : (& obj-path str)])
  (:cold) : SourceToolCommandStatus
  ;; Assembly input and serialized object belong to this write, including
  ;; when a caller links many programs in one compiler process.
  (with-scratch
    (match (io.try-read-file (& asm-path))
      [(ErrIoBytes error)
        (Err
          (str_cat.str-cat
            (cdiag.compiler-diagnostic-tool-message
              (ToolRead)
              "cannot read assembly ")
            asm-path
            ": "
            (io.error-message error)))]
      [(OkIoBytes contents)
        (let
          [bytes (byte_buf.as-bytes (& contents))]
          [asm : String
            (unsafe
              (string-from-bytes
                (byte_buf.bytes-data bytes)
                (byte_buf.bytes-length bytes)))]
          (source-tool-assemble-text target (& asm-path) obj-path (& asm)))])))

(define (source-tool-file-sha256-bytes [path : (& str)]) : (Tuple
    bool
    i64
    (Array u8 32))
  (match (io.try-read-file path)
    [(ErrIoBytes _) (tuple false 0 (make-array u8 32))]
    [(OkIoBytes contents)
      (let
        [view (byte_buf.as-bytes (& contents))]
        [size : i64 (byte_buf.bytes-length view)]
        (match (sha256.digest view)
          [(sha256.Sha256FinalizeOk hash)
            (tuple true size (sha256.digest-bytes (& hash)))]
          [_ (tuple false 0 (make-array u8 32))]))]))

(define (source-tool-admit-fact-digests! [facts : (&mut nlf.NativeLinkFacts)]) : unit
  (for [i (iterator.range 0 (nlf.native-link-facts-len facts))]
    (let
      [is-archive? : bool
        (nlf.native-link-kind?
          (& (array-ref facts.rows.slots i))
          (& (nlf.NativeLinkKind.Archive)))]
      (when
        is-archive?
        (let
          [val : String (string.copy (& (array-ref facts.rows.slots i).value))]
          (when
            (< (pa.find (& facts.archives) (& val)) 0)
            (let
              [hashed : (Tuple bool i64 (Array u8 32))
                (source-tool-file-sha256-bytes (& val))]
              (when
                (tuple-ref hashed 0)
                (let
                  [d : sha256.Sha256Digest
                    (sha256.Sha256Digest (tuple-ref hashed 2))]
                  (pa.add!
                    (&mut facts.archives)
                    (pa.content-only
                      val
                      (tuple-ref hashed 1)
                      (sha256.to-hex (& d))))))))))))
  (let
    [file-path : String
      (match (& facts.windows-manifest)
        [(nlf.FileManifest path content)
          (if (match content
            [(native_types.UnspecifiedContent) true]
            [_ false])
            (string.copy path)
            "")]
        [_ ""])]
    (unless
      (string.eq (& file-path) "")
      (let
        [hashed : (Tuple bool i64 (Array u8 32))
          (source-tool-file-sha256-bytes (& file-path))]
        (when
          (tuple-ref hashed 0)
          (set!
            facts.windows-manifest
            (nlf.FileManifest
              file-path
              (native_types.ExactContent
                (native_types.ContentIdentity
                  (cast 1 : u32)
                  (tuple-ref hashed 2))))))))))

;; Classify a complete executable link job exactly once before output creation.
(define (source-tool-classify-link
  [tools : (& native_tools.SourceToolBindings)]
  [target : be_state.CompilerBackendTarget]
  [inputs : (& SourceToolNativeLink)]
  [debug? : bool]
  [admit-digests? : bool])
  (:cold) : link_classify.ClassifiedLinkJob
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (nlf.native-link-facts-extend! (&mut facts) (& inputs.facts) false "")
    (set! facts.root-package (string.copy (& inputs.facts.root-package)))
    (set! facts.root-path (string.copy (& inputs.facts.root-path)))
    (when
      (match (& facts.windows-manifest)
        [(nlf.UnsetManifest) true]
        [_ false])
      (set!
        facts.windows-manifest
        (source-tool-windows-manifest-to-fact (& inputs.windows-manifest)))
      (set!
        facts.windows-manifest-origin
        (nlf.clone-native-link-origin (& inputs.windows-manifest-origin))))
    (when admit-digests? (source-tool-admit-fact-digests! (&mut facts)))
    (let
      [win-local? : bool true]
      [win-reason : String ""]
      (when
        (be_facts.compiler-backend-target-windows? target)
        (let
          [pe : SourceToolPeInputs
            (source-tool-pe-inputs (& (native_lower.link-rows (& facts))))]
          (set! win-local? (string.eq (& pe.reason) ""))
          (set! win-reason pe.reason)))
      (link_classify.classify-once
        tools
        target
        (& facts)
        debug?
        win-local?
        (& win-reason)
        admit-digests?))))

;; `<name>.lib` in the build's working directory, else `<dir>/<name>.lib` in
;; the first search directory that holds it, as link.exe resolves `name.lib`
;; before /LIBPATH; "" when none does.
(define (source-tool-pe-library-path [dirs : (& cli_svec.Vec)] [name : (& str)]) : String
  (let
    [file : String (str_cat.str-cat (string.copy name) ".lib")]
    (for [i (iterator.range -1 (cli_svec.len dirs))]
      (let
        [path : String
          (if (< i 0)
            (string.copy (& file))
            (fs.path-join (& (cli_svec.get dirs i "")) (& file)))]
        (match (fs.try-file-kind (& path))
          [(OkFsFileKind kind)
            (when (fs.file-kind-regular? kind) (return path))]
          [_ unit])))
    ""))

;; What the internal PE linker takes, whether a user's native library is among
;; the archives, and why the host linker links instead, or "".
(defstruct SourceToolPeInputs
  (archives process.ProcessStringList)
  (native bool)
  (resources process.ProcessStringList)
  (reason String))

;; When every native library is a COFF archive in a search directory, the
;; internal PE linker reads them and the package archives in link order.
;; Otherwise classification routes to a sealed external Windows profile (or
;; rejects fail-closed if none is selected). Once internal PE linking begins,
;; unsupported inputs fail closed with zero host fallback.
(define (source-tool-pe-inputs [rows : (& nlf.NativeLinkFacts)])
  (:cold) : SourceToolPeInputs
  (let
    [dirs : cli_svec.Vec (nlf.native-link-search-paths rows)]
    [archives : cli_svec.Vec (cli_svec.new)]
    [resources : cli_svec.Vec (cli_svec.new)]
    [reason : String ""]
    [host : String ""]
    (when
      (and
        (> (cli_svec.len (& dirs)) 0)
        (not (nlf.native-link-has? rows (nlf.NativeLinkKind.Library))))
      (set!
        reason
        (str_cat.str-cat
          "native search directory: "
          (events.redacted-cache-path (& (cli_svec.get (& dirs) 0 ""))))))
    (for [row (& rows.rows)]
      (let
        [value : String (string.copy (& row.value))]
        (set! host "")
        (match (& row.kind)
          [(Library)
            (let
              [path : String (source-tool-pe-library-path (& dirs) (& value))]
              (if (string.eq (& path) "")
                (set! host (str_cat.str-cat "native library: " value))
                (cli_svec.push-ref! (&mut archives) path)))]
          [(Archive) (cli_svec.push-ref! (&mut archives) value)]
          [(WindowsResource) (cli_svec.push-ref! (&mut resources) value)]
          [(RawArg)
            (set! host (str_cat.str-cat "native linker argument: " value))]
          [_ unit])
        (when (string.eq (& reason) "") (set! reason host))))
    (SourceToolPeInputs
      (process.args-from-string-vec (& archives))
      (nlf.native-link-has? rows (nlf.NativeLinkKind.Library))
      (process.args-from-string-vec (& resources))
      reason)))

;; Write the PDB, then its image, and compare both read-backs with the
;; linked bytes. A failure removes only the files this call created.
(define (source-tool-publish-pe-pair
  [bin-path : (& str)]
  [pdb-name : (& str)]
  [image : (& byte_buf.ByteBuf)]
  [pdb : (& byte_buf.ByteBuf)])
  (:cold) : SourceToolCommandStatus
  (let
    [pdb-path : String (source-tool-pdb-path bin-path)]
    (match (static_elf.publish (& pdb-path) (byte_buf.as-bytes pdb))
      [(Err why) (return (Err (source-tool-output-write-error why)))]
      [(Ok) unit])
    (match (static_elf.publish bin-path (byte_buf.as-bytes image))
      [(Err why)
        (fs.remove-file-status (& pdb-path))
        (return (Err (source-tool-output-write-error why)))]
      [(Ok) unit])
    (match (pe_pair.check-written bin-path (& pdb-path) pdb-name image pdb)
      [(Ok) (Ok)]
      [(Err why)
        (fs.remove-file-status bin-path)
        (fs.remove-file-status (& pdb-path))
        (Err (str_cat.str-cat "Error: static PE debug pair: " why))])))

;; `--link-explain`: the internal link's explanation, or why an external linker
;; links instead.
(define (source-tool-write-link-explanation!
  [inputs : (& SourceToolNativeLink)]
  [text : (& str)])
  (:cold) : SourceToolCommandStatus
  (if (string.eq (& inputs.explain-path) "")
    (Ok)
    (match (io.try-write-file
      (& inputs.explain-path)
      (byte_buf.str-as-bytes text))
      [(OkIoUnit) (Ok)]
      [(ErrIoUnit error) (Err (io.error-message error))])))

(define (source-tool-explaining? [inputs : (& SourceToolNativeLink)])
  (:cold) : bool
  (not (string.eq (& inputs.explain-path) "")))

;; The static link's result once its explanation is written; a write failure
;; is an output-write failure of the link.
(define (source-tool-explained-elf
  [inputs : (& SourceToolNativeLink)]
  [linked : static_elf.Explained])
  (:cold) : static_elf.LinkResult
  (match (source-tool-write-link-explanation! inputs (& linked.explanation))
    [(Ok) linked.result]
    [(Err why)
      (static_elf.Failed (link_graph.Failure (link_graph.OutputWrite) why))]))

(define (source-tool-explained-pe
  [inputs : (& SourceToolNativeLink)]
  [linked : static_pe.Explained])
  (:cold) : static_pe.ResultLink
  (match (source-tool-write-link-explanation! inputs (& linked.explanation))
    [(Ok) linked.result]
    [(Err why)
      (static_pe.ResultLink.Failed
        (link_graph.Failure (link_graph.OutputWrite) why))]))

(define (source-tool-explained-pe-debug
  [inputs : (& SourceToolNativeLink)]
  [linked : static_pe.ExplainedDebug])
  (:cold) : static_pe.ResultDebugLink
  (match (source-tool-write-link-explanation! inputs (& linked.explanation))
    [(Ok) linked.result]
    [(Err why)
      (static_pe.ResultDebugLink.Failed
        (link_graph.Failure (link_graph.OutputWrite) why))]))

(define (source-tool-explain-host-link!
  [inputs : (& SourceToolNativeLink)]
  [why : (& str)])
  (:cold) : SourceToolCommandStatus
  (match (source-tool-write-link-explanation!
    inputs
    (&
      (str_cat.str-cat
        "link explanation v1\ninternal linker not used: "
        (string.copy why)
        "\n")))
    [(Ok) (Ok)]
    [(Err why) (Err (source-tool-output-write-error why))]))

;; Refuse declarations no link can take, before one is planned.
(define (source-tool-check-link-inputs
  [target : be_state.CompilerBackendTarget]
  [inputs : (& SourceToolNativeLink)])
  (:cold) : SourceToolCommandStatus
  (let
    [why : String
      (native_lower.link-problem
        (& inputs.facts)
        (be_facts.compiler-backend-target-windows? target))]
    (if (string.eq (& why) "")
      (Ok)
      (Err why))))

;; A package prepares its dynamic inputs before checking freshness. Source
;; builds use the same preparation immediately before linking.
(defenum SourceToolDynamicLink
  (Other)
  (Prepared native_dynamic.Plan native_dynamic.ProfileUse))

(define (source-tool-prepare-dynamic-link!
  [tools : (& native_tools.SourceToolBindings)]
  [target : be_state.CompilerBackendTarget]
  [classified : (& link_classify.ClassifiedLinkJob)]
  [inputs : (& SourceToolNativeLink)]
  [debug? : bool]
  [dynamic : (&mut SourceToolDynamicLink)])
  (:cold) : SourceToolCommandStatus
  (unless
    (match (& classified.route)
      [(link_classify.InternalDynamicElf) true]
      [_ false])
    (return (Ok)))
  (let
    [why : String (native_tools.selection-problem tools)]
    (unless
      (string.eq (& why) "")
      (source-tool-link-plan! target (& inputs.facts) "")
      (return (source-tool-dynamic-link-failed target inputs why))))
  ;; Strictly load the already-selected sealed profile generation. Ordinary
  ;; builds never run ambient C-driver discovery or read ambient LIBRARY_PATH.
  (match (& tools.selection)
    [(ProfileSealed selected)
      (match (native_dynamic.selected-profile
        (& selected.source.store)
        (& selected.source.id)
        (& selected.source.generation))
        [(Err why)
          (source-tool-link-plan! target (& inputs.facts) "")
          (source-tool-dynamic-link-failed target inputs why)]
        [(Ok sealed profile)
          (match (native_dynamic.link-inputs
            (& sealed)
            debug?
            (& (source-tool-link-rows inputs))
            "")
            [(Ok plan)
              (set! (deref dynamic) (Prepared plan profile))
              (Ok)]
            [(Err why)
              (source-tool-link-plan! target (& inputs.facts) "")
              (source-tool-dynamic-link-failed target inputs why)])])]
    [_
      (source-tool-link-plan! target (& inputs.facts) "")
      (source-tool-dynamic-link-failed
        target
        inputs
        "dynamic ELF link requires a selected Linux toolchain profile")]))

(define (source-tool-dynamic-link!
  [target : be_state.CompilerBackendTarget]
  [obj-path : (& str)]
  [bin-path : (& str)]
  [inputs : (& SourceToolNativeLink)]
  [plan : (&mut native_dynamic.Plan)]
  [provenance : String])
  (:cold) : SourceToolCommandStatus
  (match (native_dynamic.link! plan obj-path bin-path)
    [(Ok)
      (source-tool-native-event! target "typelisp-dynamic-elf-v1" 0)
      (source-tool-write-link-explanation!
        inputs
        (&
          (str_cat.str-cat
            "link explanation v1\ndynamic ELF link under the C driver's sealed dyn-nonpie profile\n"
            provenance
            "\n")))]
    [(Err why) (source-tool-dynamic-link-failed target inputs why)]))

(define (source-tool-dynamic-link-failed
  [target : be_state.CompilerBackendTarget]
  [inputs : (& SourceToolNativeLink)]
  [why : String])
  (:cold) : SourceToolCommandStatus
  (source-tool-native-event! target "typelisp-dynamic-elf-v1" 1)
  (let
    [notes : String (source-tool-link-failure-notes (& why) inputs)]
    (Err (str_cat.str-cat "Error: dynamic ELF link: " why notes))))

(defenum ResultPeManifestRequest
  (:must-use)
  (Ok pe_manifest.Request)
  (Err String))

;; Resolve a package's declared Windows application manifest into a validated
;; PE manifest request. File manifests are read and checked immediately so
;; missing, unreadable, or invalid XML never falls through to a host linker.
(define (source-tool-resolve-windows-manifest
  [inputs : (& SourceToolNativeLink)])
  (:cold) : ResultPeManifestRequest
  (let
    [mf (& inputs.windows-manifest)]
    (match (& mf.mode)
      [(Unset) (Ok (pe_manifest.default))]
      [(Default) (Ok (pe_manifest.default))]
      [(None) (Ok (pe_manifest.none))]
      [(Structured)
        (let
          [level : pe_manifest.ExecutionLevel
            (match (& mf.execution-level)
              [(AsInvoker) (pe_manifest.ExecutionLevel.AsInvoker)]
              [(HighestAvailable) (pe_manifest.ExecutionLevel.HighestAvailable)]
              [(RequireAdministrator)
                (pe_manifest.ExecutionLevel.RequireAdministrator)])]
          (Ok
            (pe_manifest.structured
              level
              mf.active-code-page-utf8
              "structured manifest")))]
      [(File)
        (match (fs.try-file-metadata (& mf.path))
          [(ErrFsMetadata error)
            (return
              (Err
                (str_cat.str-cat
                  "Error: windows-manifest `"
                  (string.copy (& mf.path))
                  "`: "
                  (io.error-message error))))]
          [(OkFsMetadata meta)
            (when
              (and
                (fs.file-kind-regular? (fs.metadata-kind meta))
                (> (fs.metadata-size meta) pe_manifest.max-bytes))
              (return
                (Err
                  (str_cat.str-cat
                    "Error: windows-manifest `"
                    (string.copy (& mf.path))
                    "`: supplied manifest size out of range"))))])
        (match (io.try-read-file (& mf.path))
          [(ErrIoBytes error)
            (Err
              (str_cat.str-cat
                "Error: windows-manifest `"
                (string.copy (& mf.path))
                "`: "
                (io.error-message error)))]
          [(OkIoBytes contents)
            (if (> (byte_buf.len (& contents)) pe_manifest.max-bytes)
              (Err
                (str_cat.str-cat
                  "Error: windows-manifest `"
                  (string.copy (& mf.path))
                  "`: supplied manifest size out of range"))
              (let
                [request : pe_manifest.Request
                  (pe_manifest.supplied
                    (byte_buf.to-string contents)
                    (string.copy (& mf.path)))]
                [why : String (pe_manifest.fault (& request))]
                (if (string.eq (& why) "")
                  (Ok request)
                  (Err
                    (str_cat.str-cat
                      "Error: windows-manifest `"
                      (string.copy (& mf.path))
                      "`: "
                      why)))))])])))

(define (source-tool-link
  [tools : (& native_tools.SourceToolBindings)]
  [target : be_state.CompilerBackendTarget]
  [classified : (& link_classify.ClassifiedLinkJob)]
  [obj-path : String]
  [bin-path : String]
  [link-inputs : SourceToolNativeLink]
  [opt-level : i64]
  [debug? : bool]
  [pdb-name : String]
  [cancel : (& SourceToolCancel)]
  [dynamic : (&mut SourceToolDynamicLink)])
  (:cold) : SourceToolCommandStatus
  (match (& classified.route)
    [(link_classify.RejectedLink)
      (source-tool-link-plan! target (& link-inputs.facts) "")
      (Err (string.copy (& classified.reject-message)))]
    [(link_classify.InternalDynamicElf)
      (source-tool-link-plan! target (& link-inputs.facts) "")
      (match (replace! (deref dynamic) (Other))
        [(Prepared plan profile)
          (source-tool-dynamic-link!
            target
            (& obj-path)
            (& bin-path)
            (& link-inputs)
            (&mut plan)
            profile.provenance)]
        [(Other)
          (source-tool-dynamic-link-failed
            target
            (& link-inputs)
            "dynamic ELF link was not prepared before execution")])]
    [(link_classify.InternalStaticElf)
      (source-tool-link-plan! target (& link-inputs.facts) "")
      (let
        [rows : nlf.NativeLinkFacts (source-tool-link-rows (& link-inputs))]
        [archive-count : i64 0]
        (for [row (& rows.rows)]
          (when
            (nlf.native-link-kind? row (& (nlf.NativeLinkKind.Archive)))
            (+= archive-count 1)))
        (let
          [archives : (__tl_dyn-array String)
            (__tl_make-array String archive-count)]
          [idx : i64 0]
          (for [row (& rows.rows)]
            (when
              (nlf.native-link-kind? row (& (nlf.NativeLinkKind.Archive)))
              (set! (array-ref archives idx) (string.copy (& row.value)))
              (+= idx 1)))
          (let
            [live-stdlib-index : i64
              (if (and
                (= archive-count 1)
                (compiler_driver_core.compiler-driver-last-hydrated-stdlib?)
                (string.eq
                  (& (array-ref archives 0))
                  (&
                    (compiler_driver_core.compiler-driver-last-hydrated-archive-path))))
                0
                -1)]
            ;; Once internal execution begins, every failure (including
            ;; capacity) is an error: zero fallback to an external linker.
            (match (with-scratch
              (source-tool-explained-elf
                (& link-inputs)
                (static_elf.link-with-archives
                  (& link-inputs.facts.archives)
                  (& obj-path)
                  (& archives)
                  (& bin-path)
                  (static_elf.compiler-link-origins)
                  (if debug?
                    (static_elf.RequireDwarf)
                    (static_elf.Preserve))
                  (opt_level.opt-level-size? opt-level)
                  (source-tool-explaining? (& link-inputs))
                  live-stdlib-index)))
              [(Linked)
                (source-tool-native-event! target "typelisp-static-elf-v1" 0)
                (Ok)]
              [(Failed failure)
                (source-tool-native-event! target "typelisp-static-elf-v1" 1)
                (Err
                  (source-tool-static-link-error "static ELF link" (& failure)))]))))]
    [(link_classify.ExternalLinuxFreestanding)
      (source-tool-link-plan!
        target
        (& link-inputs.facts)
        "external link mode selected")
      (try
        (source-tool-explain-host-link!
          (& link-inputs)
          "external link mode selected"))
      (match (source-tool-materialize-archive-snapshot!
        tools
        target
        (& obj-path)
        (& link-inputs))
        [(Err why) (Err why)]
        [(Ok archive-snapshot exec-inputs)
          (match (source-tool-linux-link-command
            tools
            obj-path
            bin-path
            (& exec-inputs.facts)
            true)
            [(Err why)
              (let
                [_ : bool
                  (source-tool-close-archive-snapshot! archive-snapshot)]
                (Err why))]
            [(Ok command)
              (let
                [run-result : SourceToolCommandStatus
                  (source-tool-run-command-for
                    tools
                    target
                    command
                    exec-inputs
                    cancel)]
                [cleanup-ok? : bool
                  (source-tool-close-archive-snapshot! archive-snapshot)]
                (match run-result
                  [(Ok)
                    (if cleanup-ok?
                      (Ok)
                      (Err
                        "Error: failed to clean external linker archive snapshot"))]
                  [(Err message) (Err message)]))])])]
    [(link_classify.InternalStaticPe)
      (let
        [manifest-request : pe_manifest.Request
          (try (source-tool-resolve-windows-manifest (& link-inputs)))]
        [native : SourceToolPeInputs
          (source-tool-pe-inputs (& (source-tool-link-rows (& link-inputs))))]
        ;; Once internal execution begins, every failure is an error: zero
        ;; fallback to an external linker.
        [result : SourceToolCommandStatus
          (with-scratch
            (if debug?
              (match (source-tool-explained-pe-debug
                (& link-inputs)
                (static_pe.link-debug
                  (& link-inputs.facts.archives)
                  (& obj-path)
                  (& native.archives)
                  (& native.resources)
                  (& manifest-request)
                  native.native
                  (& (source-tool-fs-basename (& bin-path)))
                  (& pdb-name)
                  (source-tool-explaining? (& link-inputs))))
                [(Failed failure)
                  (Err
                    (source-tool-static-link-error "static PE link" (& failure)))]
                [(Linked pair)
                  (source-tool-publish-pe-pair
                    (& bin-path)
                    (& pdb-name)
                    (& pair.image.bytes)
                    (& pair.pdb))])
              (match (source-tool-explained-pe
                (& link-inputs)
                (static_pe.link
                  (& link-inputs.facts.archives)
                  (& obj-path)
                  (source-tool-windows-runtime link-inputs.win64-runtime)
                  (& native.archives)
                  (& native.resources)
                  (& manifest-request)
                  native.native
                  (source-tool-explaining? (& link-inputs))
                  (& (source-tool-fs-basename (& bin-path)))))
                [(Failed failure)
                  (Err
                    (source-tool-static-link-error "static PE link" (& failure)))]
                [(Linked image)
                  (match (static_elf.publish
                    (& bin-path)
                    (byte_buf.as-bytes (& image.bytes)))
                    [(Ok) (Ok)]
                    [(Err why) (Err (source-tool-output-write-error why))])])))]
        (source-tool-link-plan! target (& link-inputs.facts) "")
        (source-tool-native-event!
          target
          "typelisp-static-pe-v1"
          (match (& result)
            [(Ok) 0]
            [(Err _) 1]))
        result)]
    [(link_classify.ExternalWindowsSealed)
      (let
        [manifest-request : pe_manifest.Request
          (try (source-tool-resolve-windows-manifest (& link-inputs)))]
        [native : SourceToolPeInputs
          (source-tool-pe-inputs (& (source-tool-link-rows (& link-inputs))))]
        [reason : String
          (if (string.eq (& native.reason) "")
            "external link mode selected"
            (string.copy (& native.reason)))]
        (match (static_pe.validate-resource-inputs
          (& native.resources)
          (& manifest-request)
          false)
          [(Ok) unit]
          [(Err why)
            (return
              (Err
                (source-tool-static-link-error
                  "static PE link"
                  (& (link_graph.Failure (link_graph.Invariant) why)))))])
        (source-tool-link-plan! target (& link-inputs.facts) (& reason))
        (try (source-tool-explain-host-link! (& link-inputs) (& reason)))
        (let
          [include-manifest?
            (match (& manifest-request.mode)
              [(None) false]
              [_ true])]
          [runtime? link-inputs.win64-runtime]
          [manifest-path
            (if include-manifest?
              (source-tool-windows-manifest-path (& obj-path))
              "")]
          [runtime-path
            (if runtime?
              (source-tool-windows-runtime-path (& obj-path))
              "")]
          [cwd-path
            (source-tool-windows-cwd-path
              (&
                (native_tools.compiler-invocation-path
                  (& obj-path)
                  (& tools.cwd))))]
          (with
            ([manifest manifest-path source-tool-remove-link-file]
              [runtime runtime-path source-tool-remove-link-file]
              [link-cwd cwd-path source-tool-remove-link-dir])
            (when
              include-manifest?
              (try
                (source-tool-stage-pe-input
                  (& manifest)
                  (pe_manifest.res (& manifest-request) false))))
            (when
              runtime?
              (try
                (source-tool-stage-pe-input
                  (& runtime)
                  (source-tool-windows-runtime true))))
            (try (source-tool-prepare-empty-dir (& link-cwd)))
            (match (source-tool-materialize-archive-snapshot!
              tools
              target
              (& obj-path)
              (& link-inputs))
              [(Err why) (Err why)]
              [(Ok archive-snapshot plan-inputs)
                (let
                  [staged-paths : cli_svec.Vec (cli_svec.new)]
                  (match (source-tool-windows-stage-long-archives!
                    tools
                    (& obj-path)
                    (&mut plan-inputs)
                    (&mut staged-paths)
                    (cfg windows source-tool-windows-archive-max-path -1))
                    [(Err why)
                      (let
                        [_ : bool
                          (source-tool-close-archive-snapshot! archive-snapshot)]
                        (source-tool-remove-link-files (& staged-paths))
                        (return
                          (Err
                            (source-tool-link-diagnostic
                              why
                              (& plan-inputs.facts.archives)))))]
                    [(Ok) unit])
                  (let
                    [link-plan-result : ResultWindowsSealedLinkPlan
                      (source-tool-windows-link-plan
                        tools
                        obj-path
                        bin-path
                        (& plan-inputs)
                        debug?
                        pdb-name
                        true)]
                    (match link-plan-result
                      [(Err why)
                        (let
                          [_ : bool
                            (source-tool-close-archive-snapshot!
                              archive-snapshot)]
                          (source-tool-remove-link-files (& staged-paths))
                          (Err
                            (source-tool-link-diagnostic
                              why
                              (& plan-inputs.facts.archives))))]
                      [(Ok link-plan)
                        (let
                          [run-result : SourceToolCommandStatus
                            (source-tool-run-command-for
                              tools
                              target
                              link-plan.command
                              plan-inputs
                              cancel)]
                          [cleanup-ok? : bool
                            (source-tool-close-archive-snapshot!
                              archive-snapshot)]
                          (source-tool-remove-link-files (& staged-paths))
                          (match run-result
                            [(Ok)
                              (when
                                (and
                                  link-plan.sealed?
                                  link-plan.artifacts.ilk-disabled)
                                (source-tool-remove-link-file
                                  (source-tool-replace-extension
                                    (string.copy
                                      (& link-plan.artifacts.primary-out))
                                    ".ilk")))
                              (if cleanup-ok?
                                (Ok)
                                (Err
                                  "Error: failed to clean external linker archive snapshot"))]
                            [(Err message)
                              (when
                                link-plan.sealed?
                                (source-tool-remove-link-file
                                  (string.copy (& link-plan.artifacts.pdb-path)))
                                (source-tool-remove-link-file
                                  (string.copy
                                    (& link-plan.artifacts.implib-path)))
                                (source-tool-remove-link-file
                                  (string.copy (& link-plan.artifacts.exp-path))))
                              (Err
                                (str_cat.str-cat
                                  message
                                  "\nnote: Windows external linker selected for "
                                  reason))]))])))]))))]))

(define (source-tool-assemble-and-link
  [tools : (& native_tools.SourceToolBindings)]
  [target : be_state.CompilerBackendTarget]
  [classified : (& link_classify.ClassifiedLinkJob)]
  [asm-path : String]
  [obj-path : String]
  [bin-path : String]
  [link-inputs : SourceToolNativeLink]
  [opt-level : i64]
  [debug? : bool]
  [pdb-name : String]
  [cancel : (& SourceToolCancel)]
  [dynamic : (&mut SourceToolDynamicLink)])
  (:cold) : SourceToolCommandStatus
  (let
    [_ (try (source-tool-assemble target asm-path (& obj-path)))]
    (source-tool-link
      tools
      target
      classified
      obj-path
      bin-path
      link-inputs
      opt-level
      debug?
      pdb-name
      cancel
      dynamic)))

(define (source-tool-assemble-text-and-link
  [tools : (& native_tools.SourceToolBindings)]
  [target : be_state.CompilerBackendTarget]
  [asm-path : String]
  [obj-path : String]
  [bin-path : String]
  [object-unit : (& mir_obj.MirObjectUnit)]
  [link-inputs : SourceToolNativeLink]
  [opt-level : i64]
  [debug? : bool])
  (:cold) : SourceToolCommandStatus
  (let
    ;; The private link directory keeps the published image's basename.
    [pdb-name : String (fs.basename (& (source-tool-pdb-path (& bin-path))))]
    [_ (try (source-tool-check-archives (& link-inputs)))]
    ;; Classify the complete job exactly once before creating any output.
    [classified : link_classify.ClassifiedLinkJob
      (source-tool-classify-link tools target (& link-inputs) debug? false)]
    [_
      (when
        (match (& classified.route)
          [(link_classify.RejectedLink) true]
          [_ false])
        (source-tool-link-plan! target (& link-inputs.facts) "")
        (return (Err (string.copy (& classified.reject-message)))))]
    [dynamic : SourceToolDynamicLink (Other)]
    [_
      (try
        (source-tool-prepare-dynamic-link!
          tools
          target
          (& classified)
          (& link-inputs)
          debug?
          (&mut dynamic)))]
    [_
      (try
        (with-scratch
          (mir_print.emit-obj object-unit target (& asm-path) (& obj-path))))]
    (source-tool-link
      tools
      target
      (& classified)
      obj-path
      bin-path
      link-inputs
      opt-level
      debug?
      pdb-name
      (& (NoCancel))
      (&mut dynamic))))

(define (source-tool-archive-profile [target : be_state.CompilerBackendTarget]) : String
  (archive.profile-name target))

(define source-tool-archive-route : String
  "in-process-assembler-exports")

(define (source-tool-archive-member-name
  [asm-name : (& str)]
  [target : be_state.CompilerBackendTarget]) : String
  (let
    [n (string.string-length asm-name)]
    [stem
      (if (and (> n 2) (string.is-string-prefix-at asm-name ".s" (- n 2)))
        (string.substring asm-name 0 (- n 2))
        (string.copy asm-name))]
    (str_cat.str-cat
      stem
      (match target
        [(Linux) ".o"]
        [(Windows) ".obj"]))))

(define (source-tool-assemble-archive-member-text
  [target : be_state.CompilerBackendTarget]
  [name : String]
  [asm-path : (& str)]
  [asm : (& str)])
  (:cold) : archive_object.ResultMember
  (match (match target
    [(Linux) (linux_asm.assemble-linux-x64-object asm true)]
    [(Windows) (windows_asm.assemble-windows-x64-object asm true)])
    [(Ok object)
      (archive_object.member name target object archive.max-archive-bytes)]
    [(Err reason)
      (Err
        (cdiag.compiler-diagnostic-render-tool-source
          (&
            (cdiag.compiler-diagnostic-object-assembly
              (string.copy asm-path)
              (source-tool-target-name target)
              reason))))]))

(define (source-tool-assemble-archive-member-with-suffix
  [target : be_state.CompilerBackendTarget]
  [name : String]
  [asm-path : (& str)]
  [asm-suffix : (& str)])
  (:cold) : archive_object.ResultMember
  (with-scratch
    (match (io.try-read-file asm-path)
      [(ErrIoBytes error)
        (Err
          (str_cat.str-cat
            (cdiag.compiler-diagnostic-tool-message
              (ToolRead)
              "cannot read assembly ")
            (string.copy asm-path)
            ": "
            (io.error-message error)))]
      [(OkIoBytes contents)
        (source-tool-assemble-archive-member-text
          target
          name
          asm-path
          (& (str_cat.str-cat (byte_buf.to-string contents) asm-suffix)))])))

(define (source-tool-assemble-archive-member
  [target : be_state.CompilerBackendTarget]
  [name : String]
  [asm-path : (& str)])
  (:cold) : archive_object.ResultMember
  (source-tool-assemble-archive-member-with-suffix target name asm-path ""))

;; The members an archive's manifest lists, in its order.
(define (source-tool-lower-archive!
  [target : be_state.CompilerBackendTarget]
  [members : (&mut (__tl_dyn-array archive_object.Member))])
  (:cold) : SourceToolCommandStatus
  (let
    [count : i64 (array-length members)]
    [names : (__tl_dyn-array String) (__tl_make-array String count)]
    (for [i (iterator.range 0 count)]
      (set! (array-ref names i) (string.copy (& (array-ref members i).name))))
    (match (native_lower.lower
      (& (nlf.native-link-facts-empty))
      (native_profiles.freestanding-profile
        (match target
          [(Linux) (native_types.LinuxX86_64)]
          [(Windows) (native_types.WindowsX86_64)]))
      (native_types.StaticArchive)
      (& names))
      [(Err why) (Err (str_cat.str-cat "Error: cannot archive: " why))]
      [(Ok lowered)
        (for [i (iterator.range 0 count)]
          (match (& (array-ref lowered.input.manifest.events i).payload)
            [(native_types.FileInput path)
              (set! (array-ref members i).name (string.copy (& path.relative)))]
            [_ (return (Err "Error: native link manifest omits a member"))]))
        (Ok)])))

(define (source-tool-write-owned-archive
  [target : be_state.CompilerBackendTarget]
  [members : (__tl_dyn-array archive_object.Member)]
  [archive-path : (& str)])
  (:cold) : SourceToolCommandStatus
  (try (source-tool-lower-archive! target (&mut members)))
  (match (archive.encode members target (archive.default-limits))
    [(Err reason)
      (Err
        (str_cat.str-cat
          "Error: cannot render archive "
          (string.copy archive-path)
          ": "
          reason))]
    [(Ok bytes)
      (match (io.try-write-file archive-path (byte_buf.as-bytes (& bytes)))
        [(OkIoUnit) Ok]
        [(ErrIoUnit error)
          (Err
            (str_cat.str-cat
              "Error: cannot write archive "
              (string.copy archive-path)
              ": "
              (io.error-message error)))])]))

(define (source-tool-assemble-and-archive-staged
  [target : be_state.CompilerBackendTarget]
  [member-name : String]
  [asm-path : String]
  [obj-path : String]
  [archive-path : String])
  (:cold) : SourceToolCommandStatus
  (let
    [member
      (try
        (source-tool-assemble-archive-member target member-name (& asm-path)))]
    [members (__tl_make-array archive_object.Member 1)]
    (try
      (source-tool-write-file
        (& obj-path)
        (& member.object.bytes)
        "Error: cannot write staged archive object"))
    (set! (array-ref members 0) member)
    (source-tool-write-owned-archive target members (& archive-path))))

(define (source-tool-assemble-and-archive
  [target : be_state.CompilerBackendTarget]
  [member-name : String]
  [asm-path : String]
  [obj-path : String]
  [archive-path : String])
  (:cold) : SourceToolCommandStatus
  (with-scratch
    (source-tool-assemble-and-archive-staged
      target
      member-name
      asm-path
      obj-path
      archive-path)))

;; Encode one identity guard entry as "<name>:<16-hex-digest>".
(define (source-tool-identity-entry [name : (& str)] [sha256-hex : (& str)]) : String
  (str_cat.str-cat name ":" (string.substring sha256-hex 0 16)))

;; Injective escaping so distinct names ("my-pkg" vs "my_pkg") never collide.
(define (source-tool-identity-escape [name : (& str)]) : String
  (let
    [escaped ""]
    (for [idx (iterator.range 0 (string.string-length name))]
      (let
        [ch (string.string-ref name idx)]
        [safe?
          (and (be_state.compiler-backend-symbol-safe-char? ch) (!= ch '_'))]
        (set!
          escaped
          (str_cat.str-cat
            escaped
            (cond
              [safe? (string.substring name idx 1)]
              [else
                (str_cat.str-cat
                  "_"
                  (be_state.compiler-backend-hex-byte
                    (bit-and (cast ch : i64) 255)))])))))
    escaped))

;; Define one hidden (on ELF) global byte symbol for an identity guard.
(define (source-tool-identity-sym-def [windows? : bool] [sym : (& str)]) : String
  (let
    [vis (cond [windows? ""] [else (str_cat.str-cat ".hidden " sym "\n")])]
    (str_cat.str-cat vis ".globl " sym "\n" sym ":\n.byte 0\n")))

(defenum ResultSourceToolArchiveMembers
  (:must-use)
  (Ok cli_svec.Vec)
  (Err String))

(define (clone-result-source-tool-archive-members
  [value : (& ResultSourceToolArchiveMembers)]) : ResultSourceToolArchiveMembers
  (match value
    [(Ok names) (Ok (cli_svec.clone-vec names))]
    [(Err message) (Err (string.copy message))]))

(define (source-tool-assemble-module-archive-staged
  [target : be_state.CompilerBackendTarget]
  [asm-dir : (& dir str)]
  [asm-files : (& files (__tl_dyn-array String))]
  [empty-name : String]
  [archive-path : (& path str)]
  [identity-entries : (& cli_svec.Vec)])
  (:cold) : ResultSourceToolArchiveMembers
  (let
    [count (array-length asm-files)]
    [id-count (cond [(= count 0) 0] [else (cli_svec.len identity-entries)])]
    [member-count (cond [(= count 0) 1] [else (+ count id-count)])]
    (when
      (> member-count native_lower.max-members)
      (return (Err "Error: cannot archive: more than 65535 archive members")))
    (let
      [members (__tl_make-array archive_object.Member member-count)]
      [bytes-left archive.max-archive-bytes]
      [symbols-left archive_object.max-symbols]
      [names-left archive_object.max-name-bytes]
      [windows? (be_facts.compiler-backend-target-windows? target)]
      [digest-len : i64 16]
      [guard-sec
        (cond
          [windows? ".section .rdata,\"dr\"\n"]
          [else ".section .rodata.tl_pkg_id,\"a\",@progbits\n"])]
      [guard-tail
        (cond
          [windows? ""]
          [else "\n.section .note.GNU-stack,\"\",@progbits\n"])]
      [ref-head
        (cond
          [windows? "\n.section .drectve,\"yn\"\n.ascii \" /INCLUDE:"]
          [else
            "\n.section .rodata.tl_pkg_ref,\"a\",@progbits\n.balign 4\n.long "])]
      [ref-tail (cond [windows? " \"\n"] [else "-.\n"])]
      [pkg-ref-suffix ""]
      [stdlib-refs ""]
      ;; Entries are "<name>:<16-hex-digest>", stdlib modules then package last.
      (for [id-index (iterator.range 0 id-count)]
        (let
          [is-pkg? (= id-index (- id-count 1))]
          [entry-spec (cli_svec.get identity-entries id-index "")]
          [name-end (- (string.string-length (& entry-spec)) (+ digest-len 1))]
          [escaped
            (source-tool-identity-escape
              (& (string.substring (& entry-spec) 0 name-end)))]
          [digest (string.substring (& entry-spec) (+ name-end 1) digest-len)]
          [prefix (cond [is-pkg? "__tl_pkg_"] [else "__tl_stdlib_"])]
          [id-sym (str_cat.str-cat prefix "id_" (& escaped))]
          [build-sym
            (str_cat.str-cat prefix "build_" (& escaped) "_" (& digest))]
          [asm-name
            (str_cat.str-cat
              (cond [is-pkg? "zzz_package_id_"] [else "zzz_stdlib_id_"])
              (& escaped)
              ".s")]
          [guard-asm
            (str_cat.str-cat
              (& guard-sec)
              (source-tool-identity-sym-def windows? (& id-sym))
              (source-tool-identity-sym-def windows? (& build-sym))
              (cond [is-pkg? (string.copy (& stdlib-refs))] [else ""])
              (& guard-tail))]
          [ref-asm (str_cat.str-cat (& ref-head) (& build-sym) (& ref-tail))]
          (set!
            (array-ref members (+ count id-index))
            (try
              (source-tool-assemble-archive-member-text
                target
                (source-tool-archive-member-name (& asm-name) target)
                (& asm-name)
                (& guard-asm))))
          (cond
            [is-pkg? (set! pkg-ref-suffix ref-asm)]
            [else (set! stdlib-refs (str_cat.str-cat stdlib-refs ref-asm))])))
      (if (= count 0)
        (set!
          (array-ref members 0)
          (try
            (source-tool-assemble-archive-member-text
              target
              (source-tool-archive-member-name (& empty-name) target)
              (& empty-name)
              ".text\n")))
        (for [i (iterator.range 0 count)]
          (let
            [asm-name : (& files str) (& (array-ref asm-files i))]
            [path (fs.path-join asm-dir asm-name)]
            (set!
              (array-ref members i)
              (try
                (source-tool-assemble-archive-member-with-suffix
                  target
                  (source-tool-archive-member-name asm-name target)
                  (& path)
                  (& pkg-ref-suffix)))))))
      (let
        [names : cli_svec.Vec (cli_svec.with-capacity member-count)]
        (for [i (iterator.range 0 member-count)]
          (let
            [member (& (array-ref members i))]
            (-= bytes-left (string.string-length (& member.object.bytes)))
            (-= symbols-left member.object.exports.symbols.len)
            (-= names-left member.object.exports.name-bytes)
            (cli_svec.push-ref! (&mut names) (string.copy (& member.name)))))
        (when
          (or (< bytes-left 0) (< symbols-left 0) (< names-left 0))
          (return
            (Err
              "Error: combined archive objects exceed archive resource limits")))
        (try (source-tool-write-owned-archive target members archive-path))
        (Ok names)))))

(define (source-tool-assemble-module-archive
  [target : be_state.CompilerBackendTarget]
  [asm-dir : (& dir str)]
  [asm-files : (& files (__tl_dyn-array String))]
  [empty-name : String]
  [archive-path : (& path str)]
  [identity-entries : (& cli_svec.Vec)])
  (:cold) : ResultSourceToolArchiveMembers
  (with-scratch
    (source-tool-assemble-module-archive-staged
      target
      asm-dir
      asm-files
      empty-name
      archive-path
      identity-entries)))

;; --- One link route ----------------------------------------------------------
;;
;; What a link route compiles: a source file with its stdlib roots and cfg
;; environment, a program the caller already lowered (the test harness), or
;; assembly the caller already emitted (doctests).
(defenum SourceToolProgram
  (Source cli_svec.Vec sym_i64_env.SymI64Env SourceToolLint bool)
  (Lowered
    ir.CompilerIrProgram
    ir.CompilerSourceSpans
    compiler_lower.CompilerLowerState
    bool)
  (Assembly String))

;; The artifact paths of one program built in a temp dir.
(defstruct SourceToolTempFiles
  (dir String)
  (asm String)
  (obj String)
  (bin String))

;; One request to compile a program and link it into `files.bin`.
;; `write-context` prefixes a failed assembly write, as in "build: failed to
;; write assembly artifact".
(defstruct SourceToolLinkRequest
  (source String)
  (program SourceToolProgram)
  (target be_state.CompilerBackendTarget)
  (opt-level i64)
  (mode be_state.CompilerBackendMode)
  (debug-info bool)
  (link-inputs SourceToolNativeLink)
  (files SourceToolTempFiles)
  (write-context String))

;; How running a linked program ended.
(defenum SourceToolRunOutcome
  (:must-use)
  (LinkFailed String)
  (Ran process.ProcessOutput)
  (SpawnFailed process.ProcessError))

(define (source-tool-temp-files
  [dir : String]
  [source : (& source str)]
  [target : be_state.CompilerBackendTarget])
  (:cold) : SourceToolTempFiles
  (let
    [asm : String
      (source-tool-fs-path-join
        dir
        (str_cat.str-cat (source-tool-artifact-stem source) ".s"))]
    [obj : String
      (source-tool-fs-path-join
        dir
        (str_cat.str-cat
          (source-tool-artifact-stem source)
          "."
          (source-tool-object-extension target)))]
    [bin : String
      (source-tool-fs-path-join
        dir
        (str_cat.str-cat
          (source-tool-artifact-stem source)
          (source-tool-executable-extension target)))]
    (SourceToolTempFiles dir asm obj bin)))

(define (source-tool-clean-temp-files
  [files : SourceToolTempFiles]
  [remove-bin : bool])
  (:cold) : SourceToolCommandStatus
  (source-tool-clean-temp files.dir files.asm files.obj files.bin remove-bin))

;; Emit the final assembly for the target assembler.
(define (source-tool-emit-program-assembly
  [source : String]
  [program : SourceToolProgram]
  [target : be_state.CompilerBackendTarget]
  [opt-level : i64]
  [mode : be_state.CompilerBackendMode]
  [can-link-runtime? : bool]
  [link-inputs : (&mut SourceToolNativeLink)])
  (:cold) : mir_obj.ResultMirObjectEmit
  (match program
    [(Source stdlib-roots cfgs lint strict)
      (source-tool-emit-assembly
        source
        target
        stdlib-roots
        opt-level
        mode
        cfgs
        lint
        strict
        can-link-runtime?
        link-inputs)]
    [(Lowered lowered spans lower-state harness-entry?)
      (match (compiler_driver_core.compiler-driver-emit-lowered-fresh
        (compiler_driver_core.CompilerDriverOutputRoute.MirObject)
        source
        lowered
        spans
        target
        true
        mode
        opt-level
        lower-state
        harness-entry?
        (source-tool-linux-crt-entry? target link-inputs))
        [(Emitted (MirObject unit-out) advisories)
          (compiler_driver_core.compiler-driver-print-advisories (& advisories))
          (Ok unit-out)]
        [(Emitted (Err diag) advisories)
          (compiler_driver_core.compiler-driver-print-advisories (& advisories))
          (Err
            (compiler_driver_core.compiler-driver-emit-or-render-source-diagnostic
              (deref diag)))]
        [_ (io.panic "build: unexpected mir object emit result")])]
    [(Assembly asm) (Ok (mir_obj.from-legacy-target target asm))]))

;; Compile once and assemble the same text that is staged beside the object.
(define (source-tool-link-program-fields
  [source : String]
  [program : SourceToolProgram]
  [target : be_state.CompilerBackendTarget]
  [opt-level : i64]
  [mode : be_state.CompilerBackendMode]
  [debug-info : bool]
  [link-inputs : SourceToolNativeLink]
  [files : (& files SourceToolTempFiles)])
  (:cold) : SourceToolCommandStatus
  (let
    [tools : native_tools.SourceToolBindings
      (load.compiler-load-native-bindings
        (compiler_driver_core.compiler-driver-target-cfg-from-backend target))]
    [lower-owner : i64
      (match (& program)
        [(Lowered _ _ owner _) owner.address]
        [_ 0])]
    [link-inputs : SourceToolNativeLink link-inputs]
    [_ (set! link-inputs.facts.root-path (string.copy (& source)))]
    [result : SourceToolCommandStatus
      (match (source-tool-emit-program-assembly
        source
        program
        target
        opt-level
        mode
        (not debug-info)
        (&mut link-inputs))
        [(Err message) (Err message)]
        [(Ok object-unit)
          (source-tool-assemble-text-and-link
            (& tools)
            target
            (string.copy (& files.asm))
            (string.copy (& files.obj))
            (string.copy (& files.bin))
            (& object-unit)
            (source-tool-link-inputs-with-hydrated-archives link-inputs)
            opt-level
            debug-info)])]
    (unless
      (= lower-owner 0)
      (compiler_driver_core.compiler-driver-release-lower-arenas-after-emit!
        (compiler_lower.compiler-lower-state-from-address lower-owner)))
    result))

(define (source-tool-link-program [request : SourceToolLinkRequest])
  (:cold) : SourceToolCommandStatus
  (match request
    [(SourceToolLinkRequest
        source
        program
        target
        opt-level
        mode
        debug-info
        link-inputs
        files
        _write-context)
      (source-tool-link-program-fields
        source
        program
        target
        opt-level
        mode
        debug-info
        link-inputs
        (& files))]))

(define (source-tool-inherit-program [command : process.ProcessCommand])
  (:cold) : process.ResultProcessOutput
  (let
    [command : process.ProcessCommand
      (process.command-with-kill-on-parent-exit command)]
    (process.inherit
      (if (events.machine?)
        (process.command-with-stdout-to-stderr command)
        command))))

;; Link `request` and run the executable with `args` and the env overrides
;; `env`, streaming its output when `inherit` and capturing it otherwise. The
;; caller owns the temp files: it decides what to report and whether to keep
;; them.
(define (source-tool-link-and-run-fields
  [source : String]
  [program : SourceToolProgram]
  [target : be_state.CompilerBackendTarget]
  [opt-level : i64]
  [mode : be_state.CompilerBackendMode]
  [debug-info : bool]
  [link-inputs : SourceToolNativeLink]
  [files : (& files SourceToolTempFiles)]
  [args : process.ProcessStringList]
  [env : process.ProcessEnvList]
  [inherit : bool])
  (:cold) : SourceToolRunOutcome
  (let
    [bin-path : String (string.copy (& files.bin))]
    (match (source-tool-link-program-fields
      source
      program
      target
      opt-level
      mode
      debug-info
      link-inputs
      files)
      [(Err message) (LinkFailed message)]
      [(Ok)
        (let
          [command : process.ProcessCommand
            (source-tool-command-for-target
              target
              (process.command-with-env-list
                (process.command bin-path args)
                env))]
          (match (if inherit
            (source-tool-inherit-program command)
            (process.output command))
            [(OkProcessOutput output) (Ran output)]
            [(ErrProcessOutput error) (SpawnFailed error)]))])))

(define (source-tool-link-and-run
  [request : SourceToolLinkRequest]
  [args : process.ProcessStringList]
  [env : process.ProcessEnvList]
  [inherit : bool])
  (:cold) : SourceToolRunOutcome
  (match request
    [(SourceToolLinkRequest
        source
        program
        target
        opt-level
        mode
        debug-info
        link-inputs
        files
        _write-context)
      (source-tool-link-and-run-fields
        source
        program
        target
        opt-level
        mode
        debug-info
        link-inputs
        (& files)
        args
        env
        inherit)]))

;; Where `build` has the linker write its output. A failed GNU `ld` deletes the
;; file it was asked to write, so the linker never gets the destination itself
;; (#8192): it writes into a fresh directory beside the destination, on the
;; same filesystem, and only a successful link replaces the destination, by
;; `fs.try-atomic-replace`. A destination whose parent does not exist cannot
;; lose a file, so it is linked directly and the linker reports the parent.
(defenum SourceToolLinkDestination
  (Private String)
  (Direct)
  (Failed String))

(define (source-tool-link-destination [destination : (& destination str)])
  (:cold) : SourceToolLinkDestination
  (let
    [parent : String (fs.dirname destination)]
    [prefix : String ".typelisp-link"]
    (match (fs.try-create-temp-dir-in (& parent) (& prefix))
      [(OkIoString dir) (Private dir)]
      [(ErrIoString error)
        (match (source-tool-try-file-exists? (& parent))
          [(OkIoBool false) (Direct)]
          [_
            (Failed
              (str_cat.str-cat
                "build: failed to create a private link directory beside "
                (string.copy destination)
                ": "
                (io.error-message error)))])])))

;; Remove the private link directory and every file the tools wrote in it.
(define (source-tool-remove-private-link-dir [dir : (& dir str)])
  (:cold) : unit
  (match (fs.try-read-dir dir)
    [(OkIoStringVector entries)
      (for [index (iterator.range 0 (fs.string-vector-len (& entries)))]
        (let
          [name : String (fs.string-vector-get (& entries) index "")]
          (source-tool-try-remove-file-if-exists
            (& (fs.path-join dir (& name))))
          unit))]
    [(ErrIoStringVector _) unit])
  (source-tool-try-remove-dir-if-exists dir)
  unit)

;; Move a privately linked output onto its destination.
(define (source-tool-replace-linked
  [linked : (& linked str)]
  [destination : (& destination str)])
  (:cold) : SourceToolCommandStatus
  (match (fs.try-atomic-replace linked destination)
    [(OkIoUnit) (Ok)]
    [(ErrIoUnit error)
      (Err
        (source-tool-output-write-error
          (str_cat.str-cat
            "failed to replace "
            (string.copy destination)
            ": "
            (io.error-message error))))]))

;; The PDB replaces its destination before the image does. If the image
;; cannot follow, the previous PDB returns beside the previous image.
(define (source-tool-replace-linked-pair
  [linked : (& linked str)]
  [destination : (& destination str)])
  (:cold) : SourceToolCommandStatus
  (let
    [pdb : String (source-tool-pdb-path linked)]
    [pdb-destination : String (source-tool-pdb-path destination)]
    [previous : String (str_cat.str-cat (string.copy (& pdb)) ".previous")]
    [kept : bool
      (match (source-tool-try-file-exists? (& pdb-destination))
        [(OkIoBool false) false]
        [_
          (match (fs.try-rename (& pdb-destination) (& previous))
            [(OkIoUnit) true]
            [(ErrIoUnit error)
              (return
                (Err
                  (source-tool-output-write-error
                    (str_cat.str-cat
                      "failed to set aside "
                      pdb-destination
                      ": "
                      (io.error-message error)))))])])]
    (match (source-tool-replace-linked (& pdb) (& pdb-destination))
      [(Ok) unit]
      [(Err message)
        (when
          kept
          (let
            [_ : io.ResultIoUnit
              (fs.try-rename (& previous) (& pdb-destination))]
            unit))
        (return (Err message))])
    (match (source-tool-replace-linked linked destination)
      [(Ok) (Ok)]
      [(Err message)
        (if kept
          (fs.try-atomic-replace (& previous) (& pdb-destination))
          (fs.try-remove-file (& pdb-destination)))
        (Err message)])))

(define (source-tool-publish-linked-output
  [link-dir : (& link-dir SourceToolLinkDestination)]
  [linked : (& linked str)]
  [destination : (& destination str)]
  [pdb? : bool])
  (:cold) : SourceToolCommandStatus
  (match link-dir
    [(Private _)
      (if pdb?
        (source-tool-replace-linked-pair linked destination)
        (source-tool-replace-linked linked destination))]
    [_ (Ok)]))

(define (source-tool-build-source-in-temp
  [source : String]
  [output : String]
  [has-output : bool]
  [target : be_state.CompilerBackendTarget]
  [stdlib-roots : cli_svec.Vec]
  [cfg-names : cli_svec.Vec]
  [opt-level : i64]
  [mode : be_state.CompilerBackendMode]
  [link-inputs : SourceToolNativeLink]
  [lint : SourceToolLint]
  [temp-dir : String])
  (:cold) : i64
  (let
    [files : SourceToolTempFiles
      (source-tool-temp-files temp-dir source target)]
    ;; The executable goes beside the source (or to -o), not in the temp dir.
    [destination : String
      (if has-output
        output
        (source-tool-default-output source target))]
    [link-dir : SourceToolLinkDestination
      (source-tool-link-destination (& destination))]
    [debug? : bool (load.compiler-load-invocation-debug-info?)]
    [status : i64
      (match (& link-dir)
        [(Failed message)
          ;; An inaccessible source directory can also block creation of the
          ;; private link directory for the default output.
          (with-scratch
            (match (load.compiler-load-try-read-file-text (& source))
              [(OkIoString _) (events.report-error message)]
              [(ErrIoString _)
                (events.report-error
                  (compiler_driver_core.compiler-driver-emit-or-render-source-diagnostic
                    (deref
                      (load.compiler-load-source-read-diagnostic (& source)))))]))
          1]
        [_
          (set!
            files.bin
            (match (& link-dir)
              [(Private dir)
                (fs.path-join dir (& (fs.basename (& destination))))]
              [_ (string.copy destination)]))
          (match (source-tool-link-program-fields
            source
            (Source
              stdlib-roots
              (target_cfg.compiler-target-user-cfgs (& cfg-names))
              lint
              true)
            target
            opt-level
            mode
            debug?
            link-inputs
            (& files))
            [(Err message)
              (when
                (> (string.string-length (& message)) 0)
                (events.report-error message))
              1]
            [(Ok)
              (match (source-tool-publish-linked-output
                (& link-dir)
                (& files.bin)
                (& destination)
                (and debug? (be_facts.compiler-backend-target-windows? target)))
                [(Err message)
                  (events.report-error message)
                  1]
                [(Ok)
                  (events.artifact!
                    ""
                    (& (source-tool-target-name target))
                    ""
                    "executable"
                    (& destination)
                    true)
                  (when
                    (and
                      (events.enabled?)
                      debug?
                      (match target
                        [(Windows) true]
                        [_ false]))
                    (let
                      [pdb : String
                        (source-tool-replace-extension
                          (string.copy (& destination))
                          ".pdb")]
                      (when
                        (io.result-bool-value-or
                          (source-tool-try-file-exists? (& pdb))
                          false)
                        (events.artifact!
                          ""
                          "windows-x86_64"
                          ""
                          "debug-symbols"
                          (& pdb)
                          true))))
                  (unless
                    (user_config.user-config-quiet?)
                    (events.write-report
                      (& (str_cat.str-cat "Built " destination "\n"))))
                  0])])])]
    [cleanup : SourceToolCommandStatus
      (source-tool-clean-temp-files files false)]
    (match link-dir
      [(Private dir) (source-tool-remove-private-link-dir (& dir))]
      [_ unit])
    (source-tool-temp-cleanup-status status cleanup)))

(define (source-tool-build-source
  [source : String]
  [output : String]
  [has-output : bool]
  [target : be_state.CompilerBackendTarget]
  [stdlib-roots : cli_svec.Vec]
  [cfg-names : cli_svec.Vec]
  [opt-level : i64]
  [mode : be_state.CompilerBackendMode]
  [link-inputs : SourceToolNativeLink]
  [lint : SourceToolLint])
  (:cold) : i64
  (match (source-tool-create-temp-dir "typelisp-build")
    [(Ok temp-dir)
      (source-tool-build-source-in-temp
        source
        output
        has-output
        target
        stdlib-roots
        cfg-names
        opt-level
        mode
        link-inputs
        lint
        temp-dir)]
    [(Err message)
      (events.report-error
        (str_cat.str-cat "build: failed to create temp dir: " message))
      1]))

;: Run a user-facing executable while leaving child stdout/stderr connected to
;: the caller for live progress output.
(define (source-tool-run-executable-inherit
  [bin-path : String]
  [target : be_state.CompilerBackendTarget]
  [runtime-args : process.ProcessStringList])
  (:cold) : process.ResultProcessOutput
  (source-tool-inherit-program
    (source-tool-command-for-target
      target
      (process.command bin-path runtime-args))))

(define (source-tool-run-source-in-temp
  [source : String]
  [target : be_state.CompilerBackendTarget]
  [stdlib-roots : cli_svec.Vec]
  [cfg-names : cli_svec.Vec]
  [runtime-args : process.ProcessStringList]
  [opt-level : i64]
  [mode : be_state.CompilerBackendMode]
  [link-inputs : SourceToolNativeLink]
  [stream-output : bool]
  [lint : SourceToolLint]
  [temp-dir : String])
  (:cold) : i64
  (let
    [files : SourceToolTempFiles
      (source-tool-temp-files temp-dir source target)]
    [status : i64
      (match (source-tool-link-and-run-fields
        source
        (Source
          stdlib-roots
          (target_cfg.compiler-target-user-cfgs (& cfg-names))
          lint
          false)
        target
        opt-level
        mode
        (load.compiler-load-invocation-debug-info?)
        link-inputs
        (& files)
        runtime-args
        (process.env-empty)
        stream-output)
        [(LinkFailed message)
          (when
            (> (string.string-length (& message)) 0)
            (events.report-error message))
          1]
        [(Ran output)
          (let
            [status : i64 (process.output-status output)]
            (unless stream-output (source-tool-forward-output output))
            status)]
        [(SpawnFailed error)
          (events.report-error
            (str_cat.str-cat
              "Error: failed to run executable '"
              (& files.bin)
              "' for target "
              (source-tool-target-name target)
              ": "
              (process.error-message error)))
          1])]
    (source-tool-temp-cleanup-status
      status
      (source-tool-clean-temp-files files true))))

(define (source-tool-run-source
  [source : String]
  [target : be_state.CompilerBackendTarget]
  [stdlib-roots : cli_svec.Vec]
  [cfg-names : cli_svec.Vec]
  [runtime-args : process.ProcessStringList]
  [opt-level : i64]
  [mode : be_state.CompilerBackendMode]
  [link-inputs : SourceToolNativeLink]
  [stream-output : bool])
  (:cold) : i64
  (source-tool-run-source-linted
    source
    target
    stdlib-roots
    cfg-names
    runtime-args
    opt-level
    mode
    link-inputs
    stream-output
    SourceToolLint.Disabled))

;: Build and run `source`, publishing `lint` from its production check as
;: `source-tool-build-source` does.
(define (source-tool-run-source-linted
  [source : String]
  [target : be_state.CompilerBackendTarget]
  [stdlib-roots : cli_svec.Vec]
  [cfg-names : cli_svec.Vec]
  [runtime-args : process.ProcessStringList]
  [opt-level : i64]
  [mode : be_state.CompilerBackendMode]
  [link-inputs : SourceToolNativeLink]
  [stream-output : bool]
  [lint : SourceToolLint])
  (:cold) : i64
  (match (source-tool-create-temp-dir "typelisp-run")
    [(Ok temp-dir)
      (source-tool-run-source-in-temp
        source
        target
        stdlib-roots
        cfg-names
        runtime-args
        opt-level
        mode
        link-inputs
        stream-output
        lint
        temp-dir)]
    [(Err message)
      (events.report-error
        (str_cat.str-cat "run: failed to create temp dir: " message))
      1]))

(define (source-tool-worker-append-option
  [args : process.ProcessStringList]
  [flag : String]
  [value : String]) : process.ProcessStringList
  (source-tool-args-append (source-tool-args-append args (& flag)) (& value)))

(define (source-tool-worker-append-values
  [args : process.ProcessStringList]
  [roots : (& roots cli_svec.Vec)]
  [flag : String]) : process.ProcessStringList
  (let
    [n : i64 (cli_svec.len roots)]
    [out : process.ProcessStringList args]
    (for [i (iterator.range 0 n)]
      (set!
        out
        (source-tool-worker-append-option
          out
          (string.copy (& flag))
          (cli_svec.get roots i ""))))
    out))

(define (source-tool-worker-append-resolved-deps
  [args : process.ProcessStringList]
  [deps : (& load.CompilerPkgDepList)]
  [index : i64]) : process.ProcessStringList
  (if (>= index (load.compiler-pkg-dep-list-count deps))
    args
    (let
      [dep : load.CompilerPkgDep (load.compiler-pkg-dep-list-at deps index)]
      (source-tool-worker-append-resolved-deps
        (source-tool-args-append
          (source-tool-args-append
            (source-tool-args-append
              (source-tool-args-append
                (source-tool-args-append
                  (source-tool-args-append
                    (source-tool-args-append args "--resolved-dep")
                    (& dep.alias))
                  (& dep.path))
                (&
                  (package_dep_core.package-dep-context-name
                    (if dep.activation.test-only
                      (package_dep_core.PackageDepContext.TestContext)
                      (package_dep_core.PackageDepContext.NormalContext)))))
              (&
                (package_dep_core.package-dep-targets-name
                  (& dep.activation.targets))))
            (if dep.remote
              "1"
              "0"))
          (& dep.subdir))
        deps
        (+ index 1)))))

;: The active dependency view of a package for one context and requested
;: TypeLisp target, in manifest order. Inactive declarations are dropped
;: before any path, lock, cache, or artifact work.
(define (source-tool-package-deps-view
  [deps : (& load.CompilerPkgDeps)]
  [context : package_dep_core.PackageDepContext]
  [target : target_cfg.CompilerTargetCfg]) : load.CompilerPkgDeps
  (let
    [target-name : String (target_cfg.compiler-target-name target)]
    [out : load.CompilerPkgDepList (load.compiler-pkg-dep-list-empty)]
    (for [index
      (iterator.range 0 (load.compiler-pkg-dep-list-count (& deps.ordered)))]
      (let
        [dep : load.CompilerPkgDep
          (load.compiler-pkg-dep-list-at (& deps.ordered) index)]
        (when
          (package_dep_core.package-dep-active?
            (& dep.activation)
            (package_dep_core.clone-package-dep-context (& context))
            (& target-name))
          (set! out (load.compiler-pkg-dep-list-push (& out) dep)))))
    (load.compiler-pkg-deps-from-list out)))

(define (source-tool-worker-append-link-values
  [args : process.ProcessStringList]
  [scope : (& str)]
  [field : (& str)]
  [values : (& fs.FsStringVector)]) : process.ProcessStringList
  (let
    [out : process.ProcessStringList args]
    (for [index (iterator.range 0 (fs.string-vector-len values))]
      (set!
        out
        (source-tool-args-append
          (source-tool-args-append
            (source-tool-worker-append-option
              out
              "--package-link"
              (string.copy scope))
            field)
          (& (fs.string-vector-get values index "")))))
    out))

(define (source-tool-worker-append-link-set
  [args : process.ProcessStringList]
  [scope : (& str)]
  [set : (& load.CompilerPkgLinkSet)]) : process.ProcessStringList
  (source-tool-worker-append-link-values
    (source-tool-worker-append-link-values
      (source-tool-worker-append-link-values args scope "lib" (& set.libraries))
      scope
      "search"
      (& set.search-paths))
    scope
    "arg"
    (& set.args)))

(define (source-tool-worker-append-windows-manifest
  [args : process.ProcessStringList]
  [manifest : (& load.CompilerPkgWindowsManifest)]) : process.ProcessStringList
  (match (& manifest.mode)
    [(Unset) args]
    [(None)
      (source-tool-args-append
        (source-tool-args-append
          (source-tool-worker-append-option args "--package-link" "windows")
          "manifest")
        "none")]
    [(Default)
      (source-tool-args-append
        (source-tool-args-append
          (source-tool-worker-append-option args "--package-link" "windows")
          "manifest")
        "default")]
    [(File)
      (source-tool-args-append
        (source-tool-args-append
          (source-tool-worker-append-option args "--package-link" "windows")
          "manifest-file")
        (& manifest.path))]
    [(Structured)
      (source-tool-args-append
        (source-tool-args-append
          (source-tool-worker-append-option args "--package-link" "windows")
          "manifest-structured")
        (&
          (str_cat.str-cat
            (load.compiler-pkg-windows-execution-level-name
              (& manifest.execution-level))
            (if manifest.active-code-page-utf8
              ":utf-8"
              ":none"))))]))

(define (source-tool-worker-append-manifest
  [args : process.ProcessStringList]
  [manifest : (& load.CompilerPkgManifest)]) : process.ProcessStringList
  (let
    [metadata : process.ProcessStringList
      (source-tool-args-append
        (source-tool-args-append
          (source-tool-args-append
            (source-tool-args-append
              (source-tool-worker-append-option
                args
                "--package-metadata"
                (string.copy (& manifest.name)))
              (& manifest.version))
            (&
              (match manifest.kind
                [(CompilerPkgKindLib) "lib"]
                [(CompilerPkgKindBin) "bin"])))
          (& manifest.entry))
        (& manifest.source-digest))]
    (source-tool-worker-append-resolved-deps
      (source-tool-worker-append-windows-manifest
        (source-tool-worker-append-link-values
          (source-tool-worker-append-link-set
            (source-tool-worker-append-link-set
              (source-tool-worker-append-link-set
                (source-tool-worker-append-option
                  metadata
                  "--worker-entry-boundary"
                  (string.copy (& manifest.entry-boundary)))
                "all"
                (& manifest.link.all))
              "linux"
              (& manifest.link.linux))
            "windows"
            (& manifest.link.windows))
          "windows"
          "res"
          (& manifest.link.windows-resources))
        (& manifest.link.windows-manifest))
      (& manifest.deps.ordered)
      0)))

(define (source-tool-worker-append-config-origins
  [args : process.ProcessStringList]
  [config : (& load.ResolvedCompilerConfig)]) : process.ProcessStringList
  (let
    [out : process.ProcessStringList
      (source-tool-worker-append-option
        args
        "--worker-config-origins"
        (string.copy (& config.origins.manifest-directory)))]
    [scalars : (Array load.ResolvedCompilerOrigin 5)
      (array
        config.origins.target
        config.origins.backend-mode
        config.origins.opt-level
        config.origins.debug
        config.origins.profile)]
    (for [i (iterator.range 0 (array-length scalars))]
      (set!
        out
        (source-tool-args-append
          out
          (& (load.resolved-compiler-origin-reason (array-ref scalars i))))))
    (for [i
      (iterator.range 0 (worker_origins.len (& config.origins.stdlib-roots)))]
      (set!
        out
        (source-tool-worker-append-option
          out
          "--worker-root-origin"
          (load.resolved-compiler-origin-reason
            (& (array-ref config.origins.stdlib-roots.slots i))))))
    (for [i (iterator.range 0 (worker_origins.len (& config.origins.cfgs)))]
      (set!
        out
        (source-tool-worker-append-option
          out
          "--worker-cfg-origin"
          (load.resolved-compiler-origin-reason
            (& (array-ref config.origins.cfgs.slots i))))))
    (source-tool-worker-append-values
      out
      (& config.values.stdlib-roots)
      "--worker-logical-root")))

(define (source-tool-worker-append-source-inventory
  [args : process.ProcessStringList]
  [index : (& package_cache_core.PackageSourceIndex)]) : process.ProcessStringList
  (source-tool-args-append
    (source-tool-worker-append-option
      args
      "--worker-source-inventory"
      (string.copy (& index.root)))
    (& index.digest)))

(define (source-tool-worker-append-source-inventories
  [args : process.ProcessStringList]
  [sources : (& sources package_cache_core.PackageSourceInputs)]) : process.ProcessStringList
  (for [i (iterator.range 0 sources.indexes.len)]
    (set!
      args
      (source-tool-worker-append-source-inventory
        args
        (& (array-ref sources.indexes.slots i)))))
  args)

(define (source-tool-worker-append-invocation
  [args : process.ProcessStringList]
  [paths : (& paths cli_option.CompilerInvocationPaths)]) : process.ProcessStringList
  (let
    [values : (Array String 17)
      (array
        (string.copy (& paths.cwd))
        (string.copy (& paths.stdlib-fallback))
        (string.copy (& paths.executable))
        (string.copy (& paths.debug-path-remap))
        (string.copy (& paths.temp-root))
        (if paths.lazy-imports
          "1"
          "0")
        (if paths.unified-worker
          "1"
          "0")
        (string.copy (& paths.sysroot.image-path))
        (if paths.verify-dependency-tlci
          "1"
          "0")
        (if paths.force-dependency-source
          "1"
          "0")
        (string.copy (& paths.origins.temp-root))
        (string.copy (& paths.origins.lazy-imports))
        (string.copy (& paths.origins.image-path))
        (string.copy (& paths.origins.program))
        (string.copy (& paths.native-tools.git))
        (string.copy (& paths.embedded-stdlib-source-manifest))
        (pkg_policy.package-policy-name (& paths.package-policy)))]
    [out : process.ProcessStringList
      (source-tool-args-append args "--worker-invocation")]
    (for [index (iterator.range 0 (array-length values))]
      (set! out (source-tool-args-append out (& (array-ref values index)))))
    (when
      paths.force-stdlib-source
      (set! out (source-tool-args-append out "--graph-source-stdlib")))
    (set!
      out
      (source-tool-worker-append-option
        out
        "--max-errors"
        (string.int->string paths.max-errors)))
    (set!
      out
      (source-tool-worker-append-option
        out
        "--comptime-fuel"
        (string.int->string paths.comptime-fuel)))
    (set!
      out
      (source-tool-worker-append-option
        out
        "--worker-lock-controls"
        (string.copy (& paths.lock-controls.fault))))
    (set! out (source-tool-args-append out (& paths.lock-controls.pause)))
    (set!
      out
      (match (& paths.lock-controls.release-file)
        [(EnvNoString)
          (source-tool-args-append (source-tool-args-append out "0") "")]
        [(EnvSomeString path)
          (source-tool-args-append (source-tool-args-append out "1") (& path))]))
    (let
      [sysroot : cli_option.TliSysrootOptions
        (cli_option.tli-sysroot-options-clone (& paths.sysroot))]
      [environment-args : process.ProcessStringList
        (source-tool-worker-append-option
          out
          "--worker-sysroot-env"
          sysroot.environment-root)]
      [environment-args : process.ProcessStringList
        (source-tool-worker-append-option
          environment-args
          "--worker-stdlib-env"
          sysroot.environment-stdlib-root)]
      [args9 : process.ProcessStringList
        (if (> (string.string-length (& sysroot.explicit-root)) 0)
          (source-tool-worker-append-option
            environment-args
            "--sysroot"
            sysroot.explicit-root)
          environment-args)]
      [args10 : process.ProcessStringList
        (if sysroot.disabled
          (source-tool-args-append args9 "--no-prebuilt-stdlib")
          args9)]
      [args11 : process.ProcessStringList
        (source-tool-worker-append-values
          args10
          (& paths.stdlib-root-spellings)
          "--worker-stdlib-root-spelling")]
      (if paths.extra-tli-select-cfg
        args11
        (source-tool-worker-append-values
          args11
          (& paths.extra-tli-paths)
          "--worker-extra-tli")))))

(define (source-tool-worker-append-env
  [args : process.ProcessStringList]
  [role : (& str)]
  [rows : (& process.ProcessEnvList)]) : process.ProcessStringList
  ;; The receiver prepends each row. Reverse the wire order so native command
  ;; execution and the artifact transcript see the parent's order.
  (for [offset (iterator.range 0 (process.env-count rows))]
    (let
      [index : i64 (- (- (process.env-count rows) 1) offset)]
      (set!
        args
        (source-tool-args-append
          (source-tool-args-append
            (source-tool-worker-append-option
              args
              "--worker-tool-env"
              (string.copy role))
            (& (process.env-name-ref rows index)))
          (& (process.env-value-ref rows index))))))
  args)

(defenum ResultSourceToolBindings
  (:must-use)
  (Ok native_tools.SourceToolBindings)
  (Err String))

(define (source-tool-worker-add-env
  [tools : native_tools.SourceToolBindings]
  [role : (& str)]
  [name : String]
  [value : String]) : ResultSourceToolBindings
  (cond
    [(string.eq role "linker")
      (set! tools.linker (process.command-with-env tools.linker name value))]
    [(string.eq role "crt-linker")
      (set!
        tools.crt-linker
        (process.command-with-env tools.crt-linker name value))]
    [else (return (Err "build: invalid worker tool environment role"))])
  (Ok tools))

(define (source-tool-worker-append-tools
  [args : process.ProcessStringList]
  [tools : (& native_tools.SourceToolBindings)]) : process.ProcessStringList
  (set!
    args
    (source-tool-worker-append-option
      args
      "--worker-tools"
      (process.command-executable (& tools.linker))))
  (set!
    args
    (source-tool-args-append
      args
      (& (process.command-executable (& tools.crt-linker)))))
  (set! args (source-tool-args-append args (& tools.cwd)))
  (let
    [origins : (Array String 3)
      (array
        (string.copy (& tools.origins.assembler))
        (string.copy (& tools.origins.linker))
        (string.copy (& tools.origins.crt-linker)))]
    (for [i (iterator.range 0 (array-length origins))]
      (set! args (source-tool-args-append args (& (array-ref origins i))))))
  (set!
    args
    (source-tool-worker-append-option
      args
      "--worker-link-mode"
      (native_tools.link-mode-name (& tools.link-mode))))
  ;; The worker reloads and revalidates the same selected generation.
  (match (& tools.selection)
    [(ProfileSealed sealed)
      (set!
        args
        (source-tool-args-append
          (source-tool-args-append
            (source-tool-args-append
              (source-tool-worker-append-option
                args
                "--worker-toolchain-profile"
                (string.copy (& sealed.source.id)))
              (& sealed.source.origin))
            (& sealed.source.generation))
          (& sealed.source.store)))]
    [_ unit])
  (set!
    args
    (source-tool-worker-append-env
      args
      "linker"
      (& (process.command-env (& tools.linker)))))
  (set!
    args
    (source-tool-worker-append-env
      args
      "crt-linker"
      (& (process.command-env (& tools.crt-linker)))))
  args)

(define (source-tool-read-worker-manifest [size : (& str)]) : ResultSourceToolString
  (let
    [remaining : i64 (string.>int size)]
    [normalized : String (string.int->string remaining)]
    [bytes : byte_buf.ByteBuf (byte_buf.new)]
    (when
      (or (< remaining 0) (not (string.eq size (& normalized))))
      (return (Err "build: invalid worker manifest byte count")))
    (while (> remaining 0)
      (let
        [count : i64
          (if (< remaining 65536)
            remaining
            65536)]
        [chunk : byte_buf.ByteBuf (io.read-stdin-bytes count)]
        (when
          (!= chunk.len count)
          (return (Err "build: incomplete worker manifest payload")))
        (set! bytes (byte_buf.append-bytes bytes (byte_buf.as-bytes (& chunk))))
        (set! remaining (- remaining count))))
    (Ok (byte_buf.to-string bytes))))

(define (source-tool-worker-manifest-input-option!
  [inputs : (&mut load.CompilerPackageManifestInputs)]
  [args : (&mut cli_option.CliArgs)]) : bool
  (if (string.eq args.name "--worker-manifest-input")
    (let
      [path : String (cli_option.cli-args-value-at args 1)]
      [kind : String (cli_option.cli-args-value-at args 2)]
      [entry : String (cli_option.cli-args-value-at args 3)]
      [boundary : String (cli_option.cli-args-value-at args 4)]
      [source : String
        (match (source-tool-read-worker-manifest
          (& (cli_option.cli-args-value-at args 5)))
          [(Ok value) value]
          [(Err message)
            (cli_option.cli-args-fail! args message)
            (return true)])]
      ;; Kind inference probes the filesystem. The parent already acquired
      ;; both the kind and entry when it admitted these exact source bytes.
      (match (load.compiler-load-parse-manifest-diagnostic
        (string.copy (& path))
        (& source))
        [(Err diag)
          (cli_option.cli-args-fail!
            args
            (cdiag.compiler-diagnostic-render-source (deref diag) source))]
        [(Ok manifest)
          (cond
            [(string.eq kind "lib") (set! manifest.kind CompilerPkgKindLib)]
            [(string.eq kind "bin") (set! manifest.kind CompilerPkgKindBin)]
            [else
              (cli_option.cli-args-fail!
                args
                "build: invalid worker manifest input kind")])
          (set! manifest.entry entry)
          (set! manifest.entry-boundary boundary)
          (set! manifest.deps (load.compiler-pkg-deps-empty))
          (load.compiler-package-manifest-inputs-add!
            inputs
            (load.CompilerPackageManifestInput path (Admitted manifest)))])
      true)
    false))

(define (source-tool-worker-append-manifest-input
  [args : process.ProcessStringList]
  [path : (& str)]
  [manifest : (& load.CompilerPkgManifest)]) : process.ProcessStringList
  (source-tool-worker-append-resolved-deps
    (source-tool-args-append
      (source-tool-args-append
        (source-tool-args-append
          (source-tool-args-append
            (source-tool-args-append
              (source-tool-args-append args "--worker-manifest-input")
              path)
            (&
              (match manifest.kind
                [(CompilerPkgKindBin) "bin"]
                [(CompilerPkgKindLib) "lib"])))
          (& manifest.entry))
        (& manifest.entry-boundary))
      (& (string.int->string (string.string-length (& manifest.source-text)))))
    (& manifest.deps.ordered)
    0))

(defstruct SourceToolWorkerPayload
  (headers process.ProcessStringList)
  (bytes byte_buf.ByteBuf))

(defstruct SourceToolWorkerManifestFailure
  (alias String)
  (diagnostic (Box cdiag.CompilerDiagnostic))
  (rendered String))

(define (source-tool-report-worker-manifest-failure
  [failure : SourceToolWorkerManifestFailure])
  (:cold) : unit
  (if (events.machine?)
    (compiler_driver_core.compiler-driver-emit-diagnostic!
      (& (deref failure.diagnostic)))
    (io.print-error
      (source-tool-dependency-error
        (& failure.alias)
        (str_cat.str-cat "invalid package manifest: " failure.rendered)))))

(define (source-tool-report-package-diagnostic
  [diag : cdiag.CompilerDiagnostic])
  (:cold) : unit
  (if (events.machine?)
    (compiler_driver_core.compiler-driver-emit-diagnostic! (& diag))
    (io.print-error (load.compiler-load-render-package-diagnostic diag))))

;; For a command that does not fail with its sources' load errors.
(define (source-tool-validate-stdlib-roots [roots : (& cli_svec.Vec)]) : bool
  (match (load.compiler-load-session-state-admit-stdlib-roots!
    (& load.compiler-load-active-session-state)
    roots)
    [(Ok) true]
    [(Err diag)
      (compiler_driver_core.compiler-driver-report-source-diagnostic
        (deref diag))
      false]))

(define (source-tool-validate-package-target-cfg
  [path : (& str)]
  [values : (& load.ResolvedCompilerValues)]) : bool
  (match (load.compiler-resolved-target-cfg-conflict values)
    [(None) true]
    [(OpposingAlias alias target required-target)
      (source-tool-report-package-diagnostic
        (load.compiler-package-target-cfg-diagnostic
          path
          alias
          target
          required-target))
      false]))

(define (source-tool-report-package-source-failure
  [failure : package_source_core.PackageSourceFailure]
  [discovery-diagnostic? : bool])
  (:cold) : unit
  (if (events.machine?)
    (match failure
      [(ManifestFailure diag)
        (compiler_driver_core.compiler-driver-emit-diagnostic! (& (deref diag)))]
      [(DiscoveryFailure message)
        (if discovery-diagnostic?
          (cdiag.compiler-diagnostic-report-tool-error
            (ToolDiscovery)
            ""
            (str_cat.str-cat message "\n"))
          (events.report-error message))])
    (io.print-error
      (package_source_core.package-source-render-tool-failure failure))))

(defenum ResultSourceToolWorkerCommand
  (:must-use)
  (Ok process.ProcessCommand)
  (Err SourceToolWorkerManifestFailure))

(defenum ResultSourceToolWorkerPayload
  (:must-use)
  (Ok SourceToolWorkerPayload)
  (Err SourceToolWorkerManifestFailure))

(define (source-tool-dependency-error [alias : (& str)] [message : String]) : String
  (str_cat.str-cat "dependency `" (string.copy alias) "`: " message))

(define (source-tool-worker-append-input
  [payload : SourceToolWorkerPayload]
  [input : (& load.CompilerPackageManifestInput)]) : ResultSourceToolWorkerPayload
  (match (& input.value)
    [(Rejected alias diag rendered _)
      (Err
        (SourceToolWorkerManifestFailure
          (string.copy alias)
          (box (cdiag.clone-compiler-diagnostic diag))
          (string.copy rendered)))]
    [(Admitted manifest)
      (Ok
        (SourceToolWorkerPayload
          (source-tool-worker-append-manifest-input
            payload.headers
            (& input.path)
            manifest)
          (byte_buf.append-bytes
            payload.bytes
            (byte_buf.str-as-bytes (& manifest.source-text)))))]))

;; Keep only the subcommand, worker selector and header byte count on argv.
;; Manifest bytes follow the JSON header in the order declared by its options.
(define worker-preference-count : i64
  7)

(define (source-tool-frame-worker-command
  [command : process.ProcessCommand]
  [payload : byte_buf.ByteBuf]
  [machine? : bool]) : process.ProcessCommand
  (let
    [prefix : i64
      (if (string.eq (& (array-ref command.argv.slots 0)) "build")
        2
        1)]
    [count : i64 (array-length command.argv.slots)]
    [prefs : user_config.UserConfig (user_config.user-config-values)]
    [items : (__tl_dyn-array json.Json)
      (__tl_make-array json.Json (+ worker-preference-count (- count prefix)))]
    [argv : cli_svec.Vec (cli_svec.new)]
    (for [i (iterator.range 0 prefix)]
      (cli_svec.push-ref!
        (&mut argv)
        (string.copy (& (array-ref command.argv.slots i)))))
    (set! (array-ref items 0) (json.JsonString (string.int->string prefs.jobs)))
    (set! (array-ref items 1) (json.JsonString prefs.colour))
    (set! (array-ref items 2) (json.JsonString prefs.verbosity))
    (set! (array-ref items 3) (json.JsonString prefs.cache-dir))
    (set!
      (array-ref items 4)
      (json.JsonString
        (cond
          [(not machine?) "human"]
          [(events.compiler-telemetry?) "json-telemetry"]
          [else "json"])))
    (set! (array-ref items 5) (json.JsonString prefs.github-refs-origin))
    (set!
      (array-ref items 6)
      (json.JsonString
        (if prefs.git-loopback-http
          "true"
          "false")))
    (for [i (iterator.range prefix count)]
      (set!
        (array-ref items (+ worker-preference-count (- i prefix)))
        (json.JsonString (string.copy (& (array-ref command.argv.slots i))))))
    (let
      [header : String
        (json.stringify
          (json.JsonArray
            (box
              (json.JsonSeq items (+ worker-preference-count (- count prefix))))))]
      (cli_svec.push-ref!
        (&mut argv)
        (string.int->string (string.string-length (& header))))
      (process.command-with-stdin
        (process.command-with-argv-vec command (& argv))
        (str_cat.str-cat header (byte_buf.to-string payload))))))

(define (source-tool-read-worker-header!
  [args : (&mut cli_option.CliArgs)]
  [size : (& str)]) : unit
  (match (source-tool-read-worker-manifest size)
    [(Err message) (cli_option.cli-args-fail! args message)]
    [(Ok header)
      (match (json.parse (& header))
        [(OkJson (JsonArray boxed))
          (let
            [items : json.JsonSeq (deref boxed)]
            (when
              (< items.len worker-preference-count)
              (cli_option.cli-args-fail!
                args
                "build: missing worker preferences")
              (return unit))
            (for [i (iterator.range 0 items.len)]
              (match (& (array-ref items.slots i))
                [(JsonString value)
                  (cli_svec.push-ref! (&mut args.framed) (string.copy value))]
                [_
                  (cli_option.cli-args-fail!
                    args
                    "build: invalid worker option")
                  (return unit)]))
            (set! args.next worker-preference-count)
            (set! args.count items.len)
            (user_config.user-config-install!
              (user_config.UserConfig
                (string.>int (& (cli_svec.get (& args.framed) 0 "")))
                (cli_svec.get (& args.framed) 1 "")
                (cli_svec.get (& args.framed) 2 "")
                (cli_svec.get (& args.framed) 3 "")
                (cli_svec.get (& args.framed) 5 "")
                (string.eq (& (cli_svec.get (& args.framed) 6 "")) "true")))
            (let
              [format : String (cli_svec.get (& args.framed) 4 "")]
              (cond
                [(string.eq format "json-telemetry")
                  (events.enable-compiler-telemetry! true)]
                [(string.eq format "json") (events.enable! true)]
                [else unit])))]
        [_ (cli_option.cli-args-fail! args "build: invalid worker header")])]))

(define (source-tool-deps-have-alias?
  [deps : (& load.CompilerPkgDeps)]
  [alias : (& str)]) : bool
  (for [index
    (iterator.range 0 (load.compiler-pkg-dep-list-count (& deps.ordered)))]
    (let
      [dep : load.CompilerPkgDep
        (load.compiler-pkg-dep-list-at (& deps.ordered) index)]
      (when (string.eq dep.alias alias) (return true))))
  false)

;; Only manifests of the worker's active dependencies travel. A rejected input
;; for an inactive dependency, such as another target's missing directory, is
;; dropped instead of failing the worker.
(define (source-tool-command-with-manifest-inputs
  [command : process.ProcessCommand]
  [state : (& load.CompilerLoadSessionState)]
  [start : i64]
  [prefix-bytes : byte_buf.ByteBuf]
  [machine? : bool]
  [active : (& load.CompilerPkgDeps)]) : ResultSourceToolWorkerCommand
  (let
    [payload : SourceToolWorkerPayload
      (SourceToolWorkerPayload (process.args-empty) prefix-bytes)]
    (for [index
      (iterator.range
        start
        (load.compiler-load-session-state-manifest-count state))]
      (let
        [item : load.CompilerPackageManifestInput
          (load.compiler-load-session-state-manifest-clone state index)]
        (unless
          (match (& item.value)
            [(Rejected alias _ _ _)
              (not (source-tool-deps-have-alias? active alias))]
            [(Admitted _) false])
          (match (source-tool-worker-append-input payload (& item))
            [(Ok next) (set! payload next)]
            [(Err failure) (return (Err failure))]))))
    (Ok
      (source-tool-frame-worker-command
        (process.command-with-args command payload.headers)
        payload.bytes
        machine?))))

(defenum SourceToolDependencyWorkerFailure
  (ManifestFailure SourceToolWorkerManifestFailure)
  (Reported String)
  (InvocationFailure String))

(defenum ResultSourceToolDependencyWorker
  (:must-use)
  (Ok)
  (Err SourceToolDependencyWorkerFailure))

(define (source-tool-report-dependency-worker-failure
  [failure : SourceToolDependencyWorkerFailure]) : i64
  (match failure
    [(ManifestFailure manifest)
      (source-tool-report-worker-manifest-failure manifest)]
    [(Reported text) (events.report-error text)]
    [(InvocationFailure message)
      (events.report-error
        (cdiag.compiler-diagnostic-tool-message (ToolDiscovery) message))])
  1)

;; The active dependencies of a package, each at the directory that holds it.
(defenum ResultSourceToolPackageDeps
  (:must-use)
  (Ok load.CompilerPkgDeps)
  (Err SourceToolDependencyWorkerFailure))

;; What a package command needs of the builder: `fetched-deps` finds the
;; checkouts the dependency worker fetched, as `build` does. The builder imports
;; this module, so `main` hands it to each command.
(defstruct SourceToolPackageBuilder
  (fetched-deps
    (->
      cli_option.CompilerInvocationPaths
      String
      load.CompilerPkgManifest
      package_dep_core.PackageDepContext
      target_cfg.CompilerTargetCfg
      ResultSourceToolPackageDeps)))

;; Whether a package consumer needs its dependency worker: to build active
;; dependencies, or, under `--locked`, `--frozen`, or `--update-lock`, to check
;; or maintain the lock when the package declares a remote dependency or has a
;; lock. A local-only package without a lock starts no worker.
(define (source-tool-deps-worker-needed?
  [active-count : i64]
  [force-source : bool]
  [policy : (& pkg_policy.PackagePolicy)]
  [declares-remote : bool]
  [has-lock : bool]) : bool
  (or
    (and (> active-count 0) (not force-source))
    (and
      (pkg_policy.package-policy-lock-given? policy)
      (or declares-remote has-lock))))

(define (source-tool-declares-remote? [deps : (& load.CompilerPkgDepList)]) : bool
  (for [index (iterator.range 0 (load.compiler-pkg-dep-list-count deps))]
    (let
      [dep : load.CompilerPkgDep (load.compiler-pkg-dep-list-at deps index)]
      (when dep.remote (return true))))
  false)

;; Build the active dependencies of MANIFEST in the worker, and return them.
;; Inactive remote ones need no checkout, so they start no second resolution.
(define (source-tool-build-package-deps!
  [manifest-path : (& str)]
  [target : target_cfg.CompilerTargetCfg]
  [context : package_dep_core.PackageDepContext]
  [options : (& cli_option.CliCompileOptions)]
  [manifest : (& load.CompilerPkgManifest)]
  [builder : (& SourceToolPackageBuilder)])
  (:cold) : ResultSourceToolPackageDeps
  (match (source-tool-build-package-deps-only!
    manifest-path
    (target_cfg.clone-compiler-target-cfg (& target))
    (package_dep_core.clone-package-dep-context (& context))
    options
    manifest)
    [(Err failure) (Err failure)]
    [(Ok)
      (let
        [active : load.CompilerPkgDeps
          (source-tool-package-deps-view
            (& manifest.deps)
            (package_dep_core.clone-package-dep-context (& context))
            (target_cfg.clone-compiler-target-cfg (& target)))]
        (if (or
          (source-tool-declares-remote? (& active.ordered))
          (load.compiler-load-session-has-remote-dep?))
          (builder.fetched-deps
            (cli_option.clone-compiler-invocation-paths (& options.paths))
            (string.copy manifest-path)
            (load.clone-compiler-pkg-manifest manifest)
            context
            target)
          (Ok active)))]))

;; Enter the session of a package graph and settle its one stdlib: the root
;; manifest, first in MANIFESTS, adds its stdlib roots for every package. When
;; they override a bundled module, the whole graph reads the source stdlib, as
;; under `--no-prebuilt-stdlib`: prebuilt code never links with a source copy of
;; a module it was built from (#12393).
(define (source-tool-enter-package-session!
  [options : (&mut cli_option.CliCompileOptions)]
  [manifests : (__tl_dyn-array load.CompilerPackageManifestInput)])
  (:cold) : load.CompilerCommandSession
  (when
    (> (array-length manifests) 0)
    (match (& (array-ref manifests 0).value)
      [(Rejected _ _ _ _) unit]
      [(Admitted manifest)
        (let
          [target
            (load.compiler-pkg-graph-target (& manifest.settings) options)]
          (when
            (any? [input (& manifests)]
              (match (& input.value)
                [(Admitted m)
                  (or
                    (tli_cli.tli-stdlib-custom-cfg? (& m.settings.project.cfgs))
                    (match target
                      [(Linux)
                        (tli_cli.tli-stdlib-custom-cfg?
                          (& m.settings.linux.cfgs))]
                      [(Windows)
                        (tli_cli.tli-stdlib-custom-cfg?
                          (& m.settings.windows.cfgs))]))]
                [_ false]))
            (set! options.paths.force-stdlib-source true))
          (set!
            options.stdlib-roots
            (load.compiler-pkg-merge-stdlib-roots
              (& manifest.settings)
              (& (load.compiler-load-dirname (& (array-ref manifests 0).path)))
              (target_cfg.clone-compiler-target-cfg (& target))
              (& options.stdlib-roots)
              (& options.paths)))
          (for [i (iterator.range 1 (array-length manifests))]
            (let
              [it
                (load.clone-compiler-package-manifest-input
                  (& (array-ref manifests i)))]
              (match it.value
                [(Admitted m)
                  (set!
                    m.deps
                    (source-tool-package-deps-view
                      (& m.deps)
                      (package_dep_core.PackageDepContext.TestContext)
                      (target_cfg.clone-compiler-target-cfg (& target))))
                  (set!
                    (array-ref manifests i)
                    (load.CompilerPackageManifestInput it.path (Admitted m)))]
                [_ unit]))))]))
  (unless
    options.paths.sysroot.disabled
    (set!
      options.paths.sysroot.disabled
      (tli_cli.tli-sysroot-stdlib-roots-override-cached?
        (& options.stdlib-roots.slots)
        (cli_svec.len (& options.stdlib-roots))
        (& options.paths.sysroot.environment-stdlib-root))))
  (load.compiler-command-session-enter-with-manifests
    (& options.paths)
    manifests))

(define (source-tool-build-package-deps-only!
  [manifest-path : (& str)]
  [target : target_cfg.CompilerTargetCfg]
  [context : package_dep_core.PackageDepContext]
  [options : (& cli_option.CliCompileOptions)]
  [manifest : (& load.CompilerPkgManifest)])
  (:cold) : ResultSourceToolDependencyWorker
  (unless
    (source-tool-deps-worker-needed?
      (load.compiler-pkg-deps-count
        (&
          (source-tool-package-deps-view
            (& manifest.deps)
            (package_dep_core.clone-package-dep-context (& context))
            (target_cfg.clone-compiler-target-cfg (& target)))))
      options.paths.force-dependency-source
      (& options.paths.package-policy)
      (source-tool-declares-remote? (& manifest.deps.ordered))
      (match (& manifest.lock-input)
        [(Ok file) file.existed]
        [(Err _) true]))
    (return (Ok)))
  (let
    [exe : String (string.copy (& options.paths.sysroot.image-path))]
    [a0 : process.ProcessStringList
      (source-tool-args-append (process.args-empty) "build")]
    [a1 : process.ProcessStringList
      (source-tool-args-append
        (source-tool-args-append
          (source-tool-args-append a0 "--package-deps-worker")
          "--profile")
        (&
          (pkg_profile.package-profile-name
            (pkg_profile.clone-package-profile (& options.profile)))))]
    [a2 : process.ProcessStringList
      (source-tool-args-append
        (source-tool-args-append a1 "--manifest-path")
        manifest-path)]
    [a3 : process.ProcessStringList
      (source-tool-args-append
        (source-tool-args-append
          (source-tool-args-append
            (source-tool-args-append a2 "--target")
            (& (cli_option.cli-option-target-name target)))
          "--dependency-context")
        (& (package_dep_core.package-dep-context-name context)))]
    [tools : native_tools.SourceToolBindings
      (native_tools.bindings
        (& options.paths.native-tools)
        (target_cfg.clone-compiler-target-cfg (& target)))]
    [worker-paths : cli_option.CompilerInvocationPaths
      (cli_option.clone-compiler-invocation-paths (& options.paths))]
    [lock-file
      (match (package_edit.package-edit-clone-lock (& manifest.lock-input))
        [(Err message)
          (return
            (Err
              (Reported
                (cdiag.compiler-diagnostic-render-tool-source
                  (&
                    (cdiag.compiler-diagnostic-package-at-start
                      LockPublication
                      (string.copy manifest-path)
                      (string.copy message)))))))]
        [(Ok snapshot) snapshot])]
    ;; The worker header travels on stdin. Freeze the pair before dispatch,
    ;; alongside the already acquired manifest metadata and native inputs.
    [opts : process.ProcessStringList
      (source-tool-args-append
        (source-tool-args-append
          (source-tool-worker-append-option
            (source-tool-worker-append-manifest a3 manifest)
            "--worker-edit-input"
            (string.int->string (string.string-length (& manifest.source-text))))
          (&
            (if lock-file.existed
              "present"
              "absent")))
        (& (string.int->string (string.string-length (& lock-file.source)))))]
    ;; The subprocess runs the unified compiler image with a build subcommand.
    (set! worker-paths.executable (string.copy (& exe)))
    (set!
      worker-paths.origins.program
      (string.copy (& worker-paths.origins.image-path)))
    (set! worker-paths.unified-worker true)
    (set!
      opts
      (source-tool-worker-append-tools
        (source-tool-worker-append-invocation
          (source-tool-worker-append-source-inventories
            opts
            (& worker-paths.fetched-sources))
          (& worker-paths))
        (& tools)))
    (when
      options.has-opt-level
      (set!
        opts
        (source-tool-args-append
          (source-tool-args-append opts "--opt-level")
          (& (cli_option.cli-option-opt-level-name options.opt-level)))))
    (when
      options.has-backend-mode
      (set!
        opts
        (source-tool-args-append
          (source-tool-args-append opts "--backend-mode")
          (&
            (cli_option.cli-option-backend-mode-name
              (cli_option.clone-cli-backend-mode (& options.backend-mode)))))))
    (when
      options.has-debug
      (set! opts (source-tool-args-append opts "--debug")))
    (when
      (or options.has-debug options.paths.debug-info)
      (set! opts (source-tool-args-append opts "--graph-debug")))
    (let
      [a7 : process.ProcessStringList
        (source-tool-worker-append-values
          opts
          (& options.stdlib-roots)
          "--graph-stdlib-root")]
      [args : process.ProcessStringList
        (source-tool-worker-append-values a7 (& options.cfgs) "--graph-cfg")]
      [command
        (match (source-tool-command-with-manifest-inputs
          (process.command-with-cwd
            (process.command exe args)
            (string.copy (& options.paths.cwd)))
          (& (load.compiler-load-serial-test-session-state))
          1
          (byte_buf.append-bytes
            (byte_buf.append-bytes
              (byte_buf.new)
              (byte_buf.str-as-bytes (& manifest.source-text)))
            (byte_buf.str-as-bytes (& lock-file.source)))
          (events.machine?)
          (&
            (source-tool-package-deps-view
              (& manifest.deps)
              (package_dep_core.clone-package-dep-context (& context))
              (target_cfg.clone-compiler-target-cfg (& target)))))
          [(Ok command) command]
          [(Err failure) (return (Err (ManifestFailure failure)))])]
      (match (process.output command)
        [(ErrProcessOutput error)
          (Err
            (InvocationFailure
              (str_cat.str-cat
                "failed to build package dependencies: "
                (process.error-message error))))]
        [(OkProcessOutput output)
          (when
            (events.machine?)
            (events.relay! (& (process.output-stdout (& output))))
            (source-tool-stderr-write (process.output-stderr (& output)))
            (return
              (if (process.success? output)
                (Ok)
                (Err (InvocationFailure "failed to build package dependencies")))))
          (if (= (process.output-status output) 0)
            Ok
            (let
              [stderr-text : String (process.output-stderr output)]
              [stdout-text : String (process.output-stdout output)]
              (Err
                (cond
                  [(> (string.string-length (& stderr-text)) 0)
                    (Reported stderr-text)]
                  [(> (string.string-length (& stdout-text)) 0)
                    (Reported stdout-text)]
                  [else
                    (InvocationFailure "failed to build package dependencies")]))))]))))