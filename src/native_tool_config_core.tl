;; Native tool selections acquired before compiler or package work begins.
;; A target's tools come either from ambient lookup, run only when the
;; target's tools are first needed, or from one selected stored toolchain
;; profile (#7368): `--toolchain-profile <id>`, else the target's `toolchain
;; select` record. Ambient lookup reads CC, TYPELISP_* and PATH from the
;; environment snapshotted at capture; MSVC discovery (`msvc.find-tool`)
;; reads the live process environment. A selected profile is loaded at its
;; pinned generation and every file it seals revalidated by the process that
;; resolves it (`resolve!`) and by each package worker that runs a tool; a
;; worker that runs none leaves it unresolved, so its tools refuse to run.
;; The tools then run with an exact, empty environment and ambient lookup is
;; never reached for that target.
(import native_link_manifest_types as n)
(import external_link_plan as plan)
(import external_link_plan_windows as win_plan)
(import toolchain_profile_revalidate as rv)
(import toolchain_profile_store as store)
(import stdlib.clone as clone_gen)
(import stdlib.env)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.msvc)
(import stdlib.process)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.iterator)
(import compiler_target_cfg_core as target_cfg)

(defstruct CompilerHostSetting
  (value String)
  (origin String))

(define (compiler-invocation-path [path : (& str)] [cwd : (& str)]) : String
  (if (fs.path-absolute? path)
    (fs.path-normalize path)
    (fs.path-normalize (& (fs.path-join cwd path)))))

(define (source-tool-has-path-separator? [path : (& path str)]) : bool
  (let
    [n : i64 (string.string-length path)]
    [i : i64 0]
    [found : bool false]
    (while (and (< i n) (not found))
      (if (fs.path-separator? (string.string-ref path i))
        (set! found true)
        unit)
      (+= i 1))
    found))

(define (source-tool-path-command-exists? [candidate : (& candidate str)]) : bool
  (match (io.try-file-exists? candidate)
    [(OkIoBool exists) exists]
    [(ErrIoBool _) false]))

(define (source-tool-find-command-on-path
  [tool : (& str)]
  [paths : (& env.EnvStringList)]
  [cwd : (& str)]) : String
  (for [index (iterator.range 0 (env.string-list-count paths))]
    (let
      [dir : String
        (compiler-invocation-path (& (env.string-list-ref paths index)) cwd)]
      [candidate : String (fs.path-join (& dir) tool)]
      (when (source-tool-path-command-exists? (& candidate)) (return candidate))
      (when
        (fs.windows?)
        (let
          [executable : String (str_cat.str-cat candidate ".exe")]
          (when
            (source-tool-path-command-exists? (& executable))
            (return executable))))))
  (string.copy tool))

(defstruct SourceToolOrigins
  (assembler String)
  (linker String)
  (crt-linker String))

(clone_gen.gen-clone SourceToolOrigins)

;: The environment ambient lookup reads, snapshotted when the invocation
;: starts so a later change in this process is never seen.
(defstruct AmbientEnv
  (linux-cc String)
  (cc String)
  (windows-link String)
  (has-path bool)
  (path String)
  (inherited process.ProcessEnvList))

(clone_gen.gen-clone AmbientEnv)

(define (ambient-env) : AmbientEnv
  (let
    [path-value : env.EnvMaybeString (env.get "PATH")]
    [inherited : process.ProcessEnvList
      (source-tool-inherited-env (& path-value))]
    (AmbientEnv
      (env.var-value "TYPELISP_LINUX_CC")
      (env.var-value "CC")
      (env.var-value "TYPELISP_WINDOWS_LINK")
      (match path-value
        [(EnvSomeString _) true]
        [(EnvNoString) false])
      (match path-value
        [(EnvSomeString text) text]
        [(EnvNoString) (string.copy "")])
      inherited)))

(define (setting-of
  [value : (& str)]
  [name : String]
  [fallback : CompilerHostSetting]) : CompilerHostSetting
  (if (string.eq value "")
    fallback
    (CompilerHostSetting (string.copy value) name)))

;: Where a selected profile comes from: its stored id, the origin of the
;: selection (`--toolchain-profile` or `toolchain select`), the record
;: generation it pins ("" for the record stored now) and the store root.
(defstruct SelectionSource
  (id String)
  (origin String)
  (generation String)
  (store String))

(clone_gen.gen-clone SelectionSource)

;: A selection whose generation this process loaded and revalidated, at
;: `source.generation`, with the bound library roots, sealed profile files,
;: explicit profile-declared Windows linker flavor (never inferred from a
;: basename), and the linker row's identity, which the spawn checks the
;: linker's bytes against.
(defstruct SealedSelection
  (source SelectionSource)
  (library-roots (__tl_dyn-array n.NativeRootBinding))
  (files (__tl_dyn-array n.ProfileFile))
  (windows-linker-flavor win_plan.WindowsToolFlavor)
  (linker n.ExpectedContent))

(clone_gen.gen-clone SealedSelection)

(defenum ToolchainSelection
  (AmbientTools)
  (AmbientDeferred)
  (ProfilePending SelectionSource)
  (ProfileRejected SelectionSource String)
  (ProfileSealed SealedSelection))

(clone_gen.gen-clone ToolchainSelection)

(defstruct SourceToolBindings
  (linker process.ProcessCommand)
  (crt-linker process.ProcessCommand)
  (cwd String)
  (inherited-env process.ProcessEnvList)
  (origins SourceToolOrigins)
  (selection ToolchainSelection))

(clone_gen.gen-clone SourceToolBindings)

(define (source-tool-captured-command
  [tool : String]
  [cwd : (& str)]
  [path : (& env.EnvMaybeStringList)]) : process.ProcessCommand
  (let
    [resolved : String
      (if (source-tool-has-path-separator? tool)
        tool
        (match path
          [(EnvSomeStringList paths)
            (source-tool-find-command-on-path (& tool) paths cwd)]
          [(EnvNoStringList) (string.copy (& tool))]))]
    (process.command
      (if (source-tool-has-path-separator? resolved)
        (compiler-invocation-path (& resolved) cwd)
        resolved)
      (process.args-empty))))

(defstruct SourceToolSelection
  (command process.ProcessCommand)
  (origin String))

(define (source-tool-windows-binding
  [variable : String]
  [override : String]
  [msvc-tool : String]
  [fallback : String]
  [cwd : (& str)]
  [path : (& env.EnvMaybeStringList)]) : SourceToolSelection
  (if (not (string.eq override ""))
    (SourceToolSelection
      (source-tool-captured-command override cwd path)
      variable)
    (match (msvc.find-tool "x86_64-pc-windows-msvc" (& msvc-tool))
      [(OkMsvcTool tool)
        (SourceToolSelection
          (process.command-with-env-list
            (source-tool-captured-command (msvc.tool-executable tool) cwd path)
            (msvc.tool-process-env tool))
          "MSVC toolchain discovery")]
      [(ErrMsvcTool _)
        (SourceToolSelection
          (source-tool-captured-command fallback cwd path)
          "target default")])))

(define (inherited-names) : (Array String 8)
  (array
    "PATH"
    "LIB"
    "LIBPATH"
    "LIBRARY_PATH"
    "LD_LIBRARY_PATH"
    "COMPILER_PATH"
    "GCC_EXEC_PREFIX"
    "SDKROOT"))

(define (inherited-value [rows : (& process.ProcessEnvList)] [name : (& str)]) : env.EnvMaybeString
  (for [index (iterator.range 0 (process.env-count rows))]
    (when
      (process.env-name-same? (& (process.env-name-ref rows index)) name)
      (return (EnvSomeString (process.env-value-ref rows index)))))
  EnvNoString)

(define (source-tool-inherited-env [path : (& env.EnvMaybeString)]) : process.ProcessEnvList
  (let
    [names : (Array String 8) (inherited-names)]
    [out : process.ProcessEnvList (process.env-empty)]
    (for [offset (iterator.range 0 (- (array-length names) 1))]
      (let
        [index : i64 (- (- (array-length names) 1) offset)]
        [name : String (string.copy (& (array-ref names index)))]
        (match (env.get (& name))
          [(EnvSomeString value) (set! out (process.env-cons name value out))]
          [EnvNoString unit])))
    (match path
      [(EnvSomeString value) (process.env-cons "PATH" (string.copy value) out)]
      [EnvNoString out])))

(define (select-bindings
  [target : target_cfg.CompilerTargetCfg]
  [cwd : (& str)]
  [snapshot : (& AmbientEnv)]) : SourceToolBindings
  (let
    [path-list : env.EnvMaybeStringList
      (if snapshot.has-path
        (EnvSomeStringList (env.path-split (& snapshot.path)))
        (EnvNoStringList))]
    [inherited-env : process.ProcessEnvList
      (process.clone-process-env-list (& snapshot.inherited))]
    (match target
      [(Linux)
        (let
          [cc : CompilerHostSetting
            (setting-of
              (& snapshot.linux-cc)
              "TYPELISP_LINUX_CC"
              (setting-of
                (& snapshot.cc)
                "CC"
                (CompilerHostSetting "cc" "target default")))]
          (SourceToolBindings
            (source-tool-captured-command "ld" cwd (& path-list))
            (source-tool-captured-command cc.value cwd (& path-list))
            (string.copy cwd)
            inherited-env
            (SourceToolOrigins
              "in-process Linux assembler"
              "target default"
              cc.origin)
            (AmbientTools)))]
      [(Windows)
        (let
          [link : SourceToolSelection
            (source-tool-windows-binding
              "TYPELISP_WINDOWS_LINK"
              (string.copy (& snapshot.windows-link))
              "link.exe"
              "lld-link"
              cwd
              (& path-list))]
          (SourceToolBindings
            link.command
            (process.command "" (process.args-empty))
            (string.copy cwd)
            inherited-env
            (SourceToolOrigins
              "in-process Windows assembler"
              link.origin
              "unused on Windows")
            (AmbientTools)))])))

(defstruct InvocationNativeTools
  (linux SourceToolBindings)
  (windows SourceToolBindings)
  (git String)
  (cwd String)
  (ambient AmbientEnv))

(clone_gen.gen-clone InvocationNativeTools)

(define (empty-bindings) : SourceToolBindings
  (placeholder "" (AmbientTools)))

(define (empty) : InvocationNativeTools
  (InvocationNativeTools
    (empty-bindings)
    (empty-bindings)
    ""
    ""
    (AmbientEnv "" "" "" false "" (process.env-empty))))

;: Bindings that run no tool yet: deferred ambient lookup, a pending or
;: rejected selection. Every role's origin names the selection.
(define (placeholder [cwd : (& str)] [selection : ToolchainSelection]) : SourceToolBindings
  (let
    [origin : String
      (match (& selection)
        [(ProfilePending source) (selection-origin source)]
        [(ProfileRejected _ why) (string.copy why)]
        [_ (string.copy "")])]
    (SourceToolBindings
      (process.command "" (process.args-empty))
      (process.command "" (process.args-empty))
      (string.copy cwd)
      (process.env-empty)
      (SourceToolOrigins "" (string.copy (& origin)) (string.copy (& origin)))
      selection)))

(define (selection-origin [source : (& SelectionSource)]) : String
  (str_cat.str-cat
    "toolchain profile "
    (string.copy (& source.id))
    " ("
    (string.copy (& source.origin))
    ")"))

(define (target-name [linux? : bool]) : String
  (if linux?
    "Linux"
    "Windows"))

;: The target's `toolchain select` record in `dir` as a pending selection,
;: or deferred ambient lookup when there is none.
(define (recorded [dir : (& str)] [linux? : bool] [cwd : (& str)]) : SourceToolBindings
  (if (string.eq dir "")
    (placeholder cwd (AmbientDeferred))
    (match (store.read-selection dir linux?)
      [(NoSelection) (placeholder cwd (AmbientDeferred))]
      [(Selected id generation)
        (placeholder
          cwd
          (ProfilePending
            (SelectionSource id "toolchain select" generation (string.copy dir))))]
      [(SelectionBad why)
        (placeholder
          cwd
          (ProfileRejected
            (SelectionSource "" "toolchain select" "" (string.copy dir))
            (str_cat.str-cat
              "toolchain selection "
              (store.selection-path dir linux?)
              ": "
              why
              "; rerun toolchain select or toolchain select --clear")))])))

(define (capture [cwd : (& str)]) : InvocationNativeTools
  (let
    [dir : String (store.config-dir false)]
    [snapshot : AmbientEnv (ambient-env)]
    [path : env.EnvMaybeStringList
      (if snapshot.has-path
        (EnvSomeStringList (env.path-split (& snapshot.path)))
        (EnvNoStringList))]
    (InvocationNativeTools
      (recorded (& dir) true cwd)
      (recorded (& dir) false cwd)
      (process.command-executable
        (& (source-tool-captured-command "git" cwd (& path))))
      (string.copy cwd)
      snapshot)))

;: Select the stored profile `id` for this invocation (`--toolchain-profile`),
;: replacing any `toolchain select` record. Its target's tools come from it;
;: a build for the other target is refused.
(define (select-explicit! [tools : (&mut InvocationNativeTools)] [id : (& str)]) : unit
  (let
    [mode : store.IdMode (store.id-mode id)]
    [cwd : String (string.copy (& tools.cwd))]
    [flag : String (str_cat.str-cat "--toolchain-profile " (string.copy id))]
    (if (string.eq (& mode.mode) "")
      (let
        [why : String
          (str_cat.str-cat
            flag
            ": not a stored profile id (it must end in an import mode; see toolchain show)")]
        (set!
          tools.linux
          (placeholder
            (& cwd)
            (ProfileRejected (explicit-source id) (string.copy (& why)))))
        (set!
          tools.windows
          (placeholder (& cwd) (ProfileRejected (explicit-source id) why))))
      (let
        [chosen : SourceToolBindings
          (placeholder (& cwd) (ProfilePending (explicit-source id)))]
        [other : SourceToolBindings
          (placeholder
            (& cwd)
            (ProfileRejected
              (explicit-source id)
              (str_cat.str-cat
                flag
                " selects a "
                (target-name mode.linux?)
                " profile; this build targets "
                (target-name (not mode.linux?)))))]
        (if mode.linux?
          (begin
            (set! tools.linux chosen)
            (set! tools.windows other))
          (begin
            (set! tools.windows chosen)
            (set! tools.linux other)))))))

;: The selection `--toolchain-profile <id>` names.
(define (explicit-source [id : (& str)]) : SelectionSource
  (SelectionSource
    (string.copy id)
    "--toolchain-profile"
    ""
    (store.config-dir false)))

;: Whether `--toolchain-profile` set this slot's selection.
(define (explicit-slot? [slot : (& SourceToolBindings)]) : bool
  (match (& slot.selection)
    [(ProfilePending source)
      (string.eq (& source.origin) "--toolchain-profile")]
    [(ProfileRejected source _)
      (string.eq (& source.origin) "--toolchain-profile")]
    [_ false]))

;: The `config show` origin of a selected profile's tools: `cli` for
;: `--toolchain-profile`, `user` for a `toolchain select` record; "" when
;: the tools are ambient.
(define (selection-config-origin [slot : (& SourceToolBindings)]) : String
  (match (& slot.selection)
    [(ProfilePending source) (selection-kind (& source.origin))]
    [(ProfileSealed sealed) (selection-kind (& sealed.source.origin))]
    [(ProfileRejected _ _)
      (if (explicit-slot? slot)
        "cli"
        "user")]
    [_ (string.copy "")]))

(define (selection-kind [origin : (& str)]) : String
  (if (string.eq origin "--toolchain-profile")
    "cli"
    "user"))

;: Whether `--toolchain-profile` already selected a profile.
(define (explicit? [tools : (& InvocationNativeTools)]) : bool
  (or (explicit-slot? (& tools.linux)) (explicit-slot? (& tools.windows))))

(define (role-index [role : (& n.ProfileToolRole)]) : i64
  (match role
    [(n.AssemblerRole) 0]
    [(n.ArchiverRole) 1]
    [(n.LinkerRole) 2]
    [(n.DriverRole) 3]))

;: The sealed identity of the profile's tool of `role`, if it has one.
(define (tool-content [profile : (& p n.NativeToolchainProfile)] [role : i64]) : n.ExpectedContent
  (for [tool (& profile.tools)]
    (when
      (= (role-index (& tool.role)) role)
      (return
        (n.ExactContent
          (n.ContentIdentity tool.content.algorithm-version tool.content.sha256)))))
  (n.UnspecifiedContent))

;: The profile's tool of `role` with an exact, empty environment; an empty
;: executable when the profile has none.
(define (profile-tool
  [profile : (& p n.NativeToolchainProfile)]
  [roots : (& (__tl_dyn-array n.NativeRootBinding))]
  [role : i64]) : process.ProcessCommand
  (for [i (iterator.range 0 (array-length (& profile.tools)))]
    (let
      [tool : (& p n.ProfileTool) (& (array-ref profile.tools i))]
      (when
        (= (role-index (& tool.role)) role)
        (return
          (process.command-with-exact-env-list
            (process.command
              (store.bound-path roots (& tool.root-id) (& tool.relative))
              (process.args-empty))
            (process.env-empty))))))
  (process.command "" (process.args-empty)))

;: Load the selected generation and revalidate every file it seals:
;: bindings whose tools come from it, or a rejection naming the selection.
(define (seal [source : (& SelectionSource)] [linux? : bool] [cwd : (& str)]) : SourceToolBindings
  (let
    [origin : String (selection-origin source)]
    [mode : store.IdMode (store.id-mode (& source.id))]
    (match (if (or (string.eq (& mode.mode) "") (= mode.linux? linux?))
      (store.load-checked
        (& source.store)
        (& source.id)
        (& source.generation)
        true)
      (store.Stale
        (str_cat.str-cat
          "the record targets "
          (target-name mode.linux?)
          ", not "
          (target-name linux?))))
      [(Stale why)
        (placeholder
          cwd
          (ProfileRejected
            (clone-selection-source source)
            (str_cat.str-cat origin ": " why)))]
      [(Loaded stored)
        (let
          [bindings : rv.ToolchainRootBindings stored.bindings]
          [roots : (& bindings (__tl_dyn-array n.NativeRootBinding))
            (& bindings.roots)]
          [win-flavor : win_plan.WindowsToolFlavor
            (if linux?
              (win_plan.MsvcLink)
              (match (win_plan.profile-tool-flavor
                (& stored.profile)
                (& (win_plan.WindowsLinker)))
                [(win_plan.ProfileFlavorSelected flavor) flavor]
                [(win_plan.ProfileFlavorRejected why)
                  (return
                    (placeholder
                      cwd
                      (ProfileRejected
                        (clone-selection-source source)
                        (str_cat.str-cat
                          origin
                          ": "
                          (plan.rejection-text (& why))))))]))]
          (SourceToolBindings
            (profile-tool (& stored.profile) roots 2)
            (if linux?
              (profile-tool (& stored.profile) roots 3)
              (process.command "" (process.args-empty)))
            (string.copy cwd)
            (process.env-empty)
            (SourceToolOrigins
              (if linux?
                "in-process Linux assembler"
                "in-process Windows assembler")
              (string.copy (& origin))
              (if linux?
                (string.copy (& origin))
                "unused on Windows"))
            (ProfileSealed
              (SealedSelection
                (SelectionSource
                  (string.copy (& source.id))
                  (string.copy (& source.origin))
                  (string.copy (& stored.generation))
                  (string.copy (& source.store)))
                (if linux?
                  (__tl_make-array n.NativeRootBinding 0)
                  (library-root-bindings (& stored.profile) roots))
                (if linux?
                  (__tl_make-array n.ProfileFile 0)
                  (clone_gen.deep stored.profile.files))
                win-flavor
                (tool-content (& stored.profile) 2)))))])))

;: Bound logical roots referenced by the profile's library files, in profile
;: root order. Tool roots are excluded so tool directories are never searched
;: for libraries.
(define (library-root-bindings
  [profile : (& p n.NativeToolchainProfile)]
  [roots : (& (__tl_dyn-array n.NativeRootBinding))]) : (__tl_dyn-array
    n.NativeRootBinding)
  (let
    [count : i64 0]
    (for [i (iterator.range 0 (array-length (& profile.roots)))]
      (let
        [id : (& p str) (& (array-ref profile.roots i).id)]
        (when
          (and
            (any? [file (& profile.files)]
              (string.eq (& file.path.root-id) id))
            (not (string.eq (& (store.bound-path roots id "")) "")))
          (set! count (+ count 1)))))
    (let
      [out : (__tl_dyn-array n.NativeRootBinding)
        (__tl_make-array n.NativeRootBinding count)]
      [next : i64 0]
      (for [i (iterator.range 0 (array-length (& profile.roots)))]
        (let
          [id : (& p str) (& (array-ref profile.roots i).id)]
          (when
            (any? [file (& profile.files)]
              (string.eq (& file.path.root-id) id))
            (let
              [host-path : String (store.bound-path roots id "")]
              (unless
                (string.eq (& host-path) "")
                (set!
                  (array-ref out next)
                  (n.NativeRootBinding (string.copy id) host-path))
                (set! next (+ next 1)))))))
      out)))

(define (linux-target? [target : (& target_cfg.CompilerTargetCfg)]) : bool
  (match target
    [(Linux) true]
    [(Windows) false]))

;: `slot` with its deferred ambient lookup run; any other slot unchanged.
(define (settle
  [slot : SourceToolBindings]
  [target : target_cfg.CompilerTargetCfg]
  [snapshot : (& AmbientEnv)]) : SourceToolBindings
  (match (& slot.selection)
    [(AmbientDeferred) (select-bindings target (& slot.cwd) snapshot)]
    [_ slot]))

;: `slot` with a pending selection sealed and deferred lookup run.
(define (settle-sealed
  [slot : SourceToolBindings]
  [target : target_cfg.CompilerTargetCfg]
  [snapshot : (& AmbientEnv)]) : SourceToolBindings
  (match (& slot.selection)
    [(ProfilePending source)
      (seal source (linux-target? (& target)) (& slot.cwd))]
    [_ (settle slot target snapshot)]))

;: Seal the selected profile of `target` once, before its first tool or file
;: use in this process, or run its deferred ambient lookup once: the
;: rejection, or "" when the target's tools are ready.
(define (resolve!
  [tools : (&mut InvocationNativeTools)]
  [target : target_cfg.CompilerTargetCfg]) : String
  (let
    [linux? : bool (linux-target? (& target))]
    [slot : SourceToolBindings
      (clone-source-tool-bindings
        (if linux?
          (& tools.linux)
          (& tools.windows)))]
    (match (& slot.selection)
      [(ProfilePending _)
        (let
          [sealed : SourceToolBindings
            (settle-sealed slot target (& tools.ambient))]
          [why : String (selection-problem (& sealed))]
          (if linux?
            (set! tools.linux sealed)
            (set! tools.windows sealed))
          why)]
      ;; Look the ambient tools up once for the rest of the process.
      [(AmbientDeferred)
        (let
          [ambient-tools : SourceToolBindings
            (settle slot target (& tools.ambient))]
          (if linux?
            (set! tools.linux ambient-tools)
            (set! tools.windows ambient-tools))
          "")]
      [_ (selection-problem (& slot))])))

;: Install the selection `source` a package worker received for `target`:
;: the parent's generation. A worker that will run a tool (`seal?`) loads and
;: revalidates it in this process; any other keeps it pending, so it never
;: hashes the profile and any tool use is refused. The rejection, or "".
(define (select-worker!
  [tools : (&mut InvocationNativeTools)]
  [target : target_cfg.CompilerTargetCfg]
  [source : SelectionSource]
  [seal? : bool]) : String
  (let
    [cwd : String
      (match target
        [(Linux) (string.copy (& tools.linux.cwd))]
        [(Windows) (string.copy (& tools.windows.cwd))])]
    [pending : SourceToolBindings (placeholder (& cwd) (ProfilePending source))]
    (match target
      [(Linux) (set! tools.linux pending)]
      [(Windows) (set! tools.windows pending)])
    (if seal?
      (resolve! tools target)
      "")))

;: Why `tools` must run no tool: a rejected or unresolved selection; "".
(define (selection-problem [tools : (& SourceToolBindings)]) : String
  (match (& tools.selection)
    [(ProfileRejected _ why) (string.copy why)]
    [(ProfilePending source)
      (str_cat.str-cat (selection-origin source) ": not resolved before use")]
    [_ (string.copy "")]))

;: The row identity the linker of `tools` must still have at its spawn: a
;: selected profile's linker row, else none.
(define (pinned-linker [tools : (& SourceToolBindings)]) : n.ExpectedContent
  (match (& tools.selection)
    [(ProfileSealed sealed)
      (match (& sealed.linker)
        [(n.ExactContent identity)
          (n.ExactContent
            (n.ContentIdentity identity.algorithm-version identity.sha256))]
        [_ (n.UnspecifiedContent)])]
    [_ (n.UnspecifiedContent)]))

;: The selected sealed profile of `tools`, if any.
(define (sealed? [tools : (& SourceToolBindings)]) : bool
  (match (& tools.selection)
    [(ProfileSealed _) true]
    [_ false]))

;: The tools of `target`. A selection `resolve!` has not sealed stays
;: pending: its tools refuse to run.
(define (bindings
  [tools : (& InvocationNativeTools)]
  [target : target_cfg.CompilerTargetCfg]) : SourceToolBindings
  (settle (slot tools (& target)) target (& tools.ambient)))

;: `bindings`, sealing a pending selection for this use only: for a caller
;: that takes the tools once and hands them on (a package build, its
;: workers, `config show`).
(define (sealed-bindings
  [tools : (& InvocationNativeTools)]
  [target : target_cfg.CompilerTargetCfg]) : SourceToolBindings
  (settle-sealed (slot tools (& target)) target (& tools.ambient)))

(define (slot
  [tools : (& InvocationNativeTools)]
  [target : (& target_cfg.CompilerTargetCfg)]) : SourceToolBindings
  (match target
    [(Linux) (clone-source-tool-bindings (& tools.linux))]
    [(Windows) (clone-source-tool-bindings (& tools.windows))]))