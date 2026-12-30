;; One-shot native-link classification tests (#7424): exact single-call
;; classification, auto/internal/external capability contracts, zero ambient
;; env sensitivity, static archives staying freestanding, and stable
;; rejection categories before output creation.
(import compiler_backend_state as be_state)
(import external_link_plan_windows as win_plan)
(import native_link_classify as classify)
(import native_link_facts as nlf)
(import native_link_manifest_types as n)
(import native_tool_config_core as native_tools)
(import stdlib.env)
(import stdlib.process)
(import stdlib.string)
(import stdlib.test)

(define (sealed-tools
  [linux? : bool]
  [id : (& str)]
  [is-dynamic? : bool]
  [has-linker? : bool]
  [mode : native_tools.LinkMode]) : native_tools.SourceToolBindings
  (let
    [source : native_tools.SelectionSource
      (native_tools.SelectionSource
        (string.copy id)
        "--toolchain-profile"
        "gen1"
        "/store")]
    [linker-cmd : process.ProcessCommand
      (if has-linker?
        (process.command-with-exact-env-list
          (process.command "/tools/ld" (process.args-empty))
          (process.env-empty))
        (process.command "" (process.args-empty)))]
    (native_tools.SourceToolBindings
      linker-cmd
      (process.command "" (process.args-empty))
      "/work"
      (native_tools.SourceToolOrigins
        (if linux?
          "in-process Linux assembler"
          "in-process Windows assembler")
        (native_tools.selection-origin (& source))
        (if linux?
          (native_tools.selection-origin (& source))
          "unused on Windows"))
      (native_tools.ProfileSealed
        (native_tools.SealedSelection
          source
          (__tl_make-array n.NativeRootBinding 0)
          (__tl_make-array n.ProfileFile 0)
          (win_plan.LldLink)
          (n.UnspecifiedContent)
          is-dynamic?
          has-linker?))
      mode)))

(define (unsealed-tools [linux? : bool] [mode : native_tools.LinkMode]) : native_tools.SourceToolBindings
  (native_tools.placeholder
    linux?
    "/work"
    (native_tools.NoProfileSelected)
    mode))

(define (route-eq? [a : (& classify.LinkRoute)] [b : (& classify.LinkRoute)]) : bool
  (string.eq (& (classify.route-name a)) (& (classify.route-name b))))

(define (reject-eq?
  [a : (& classify.LinkRejectKind)]
  [b : (& classify.LinkRejectKind)]) : bool
  (string.eq
    (& (classify.reject-kind-name a))
    (& (classify.reject-kind-name b))))

(test
  classify-linux-freestanding-archives-never-switch-to-crt
  ;; Multiple static archives without Library/SearchPath/RawArg stay internal
  ;; freestanding ELF even with no toolchain profile selected.
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [tools : native_tools.SourceToolBindings
      (unsealed-tools true (native_tools.LinkModeAuto))]
    (nlf.native-link-facts-add!
      (&mut facts)
      (nlf.NativeLinkKind.Archive)
      "/co/dep1/libdep1.a"
      (nlf.NativeLinkOrigin.DependencyArchive "dep1" "/co/dep1/typelisp.pkg"))
    (nlf.native-link-facts-add!
      (&mut facts)
      (nlf.NativeLinkKind.Archive)
      "/co/dep2/libdep2.a"
      (nlf.NativeLinkOrigin.DependencyArchive "dep2" "/co/dep2/typelisp.pkg"))
    (let
      [job : classify.ClassifiedLinkJob
        (classify.classify-once
          (& tools)
          (be_state.Linux)
          (& facts)
          false
          true
          ""
          true)]
      (test.assert-i64-eq job.classify-count 1 "classifies exactly once")
      (test.assert-true
        (route-eq? (& job.route) (& (classify.InternalStaticElf)))
        "multi-archive freestanding classifies as InternalStaticElf")
      (test.assert-true
        (> (array-length (& job.manifest-bytes)) 0)
        "returns canonical round-tripped manifest bytes"))))

(test
  classify-linux-crt-requires-sealed-dyn-nonpie-profile
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (nlf.native-link-facts-add!
      (&mut facts)
      (nlf.NativeLinkKind.Library)
      "m"
      (nlf.NativeLinkOrigin.Cli "--link-lib" 1))
    ;; Unsealed: rejected with UnsealedInput even when ambient CC/TYPELISP_LINUX_CC are set.
    (let
      [saved-cc : env.EnvMaybeString (env.get "TYPELISP_LINUX_CC")]
      [_ (env.set! "TYPELISP_LINUX_CC" "/usr/bin/cc")]
      [tools : native_tools.SourceToolBindings
        (unsealed-tools true (native_tools.LinkModeAuto))]
      [job : classify.ClassifiedLinkJob
        (classify.classify-once
          (& tools)
          (be_state.Linux)
          (& facts)
          false
          true
          ""
          true)]
      (match saved-cc
        [(EnvSomeString v) (env.set! "TYPELISP_LINUX_CC" (& v))]
        [(EnvNoString) (env.unset! "TYPELISP_LINUX_CC")])
      (test.assert-i64-eq job.classify-count 1 "single classification")
      (test.assert-true
        (route-eq? (& job.route) (& (classify.RejectedLink)))
        "unsealed Linux C link rejected")
      (test.assert-true
        (reject-eq? (& job.reject-kind) (& (classify.UnsealedInput)))
        "stable UnsealedInput rejection"))
    ;; Wrong profile mode (non-dyn-nonpie): rejected with UnsupportedFormat.
    (let
      [tools : native_tools.SourceToolBindings
        (sealed-tools
          true
          "host-gcc.pie"
          false
          true
          (native_tools.LinkModeAuto))]
      [job : classify.ClassifiedLinkJob
        (classify.classify-once
          (& tools)
          (be_state.Linux)
          (& facts)
          false
          true
          ""
          true)]
      (test.assert-true
        (route-eq? (& job.route) (& (classify.RejectedLink)))
        "non-dyn profile rejected")
      (test.assert-true
        (reject-eq? (& job.reject-kind) (& (classify.UnsupportedFormat)))
        "stable UnsupportedFormat rejection"))
    ;; Sealed dyn-nonpie profile: classified once as InternalDynamicElf.
    (let
      [tools : native_tools.SourceToolBindings
        (sealed-tools
          true
          "host-gcc.dyn-nonpie"
          true
          true
          (native_tools.LinkModeAuto))]
      [job : classify.ClassifiedLinkJob
        (classify.classify-once
          (& tools)
          (be_state.Linux)
          (& facts)
          false
          true
          ""
          true)]
      (test.assert-i64-eq job.classify-count 1 "single classification")
      (test.assert-true
        (route-eq? (& job.route) (& (classify.InternalDynamicElf)))
        "sealed dyn-nonpie classifies as InternalDynamicElf"))))

(test
  classify-windows-modes-and-no-ambient-fallback
  (let
    [plain : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [raw : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [lib : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (nlf.native-link-facts-add!
      (&mut raw)
      (nlf.NativeLinkKind.RawArg)
      "-NOLOGO"
      (nlf.NativeLinkOrigin.Cli "--link-arg" 1))
    (nlf.native-link-facts-add!
      (&mut lib)
      (nlf.NativeLinkKind.Library)
      "user32"
      (nlf.NativeLinkOrigin.Cli "--link-lib" 1))
    ;; Plain freestanding Windows -> InternalStaticPe without any profile.
    (let
      [tools : native_tools.SourceToolBindings
        (unsealed-tools false (native_tools.LinkModeAuto))]
      [job : classify.ClassifiedLinkJob
        (classify.classify-once
          (& tools)
          (be_state.Windows)
          (& plain)
          false
          true
          ""
          true)]
      (test.assert-true
        (route-eq? (& job.route) (& (classify.InternalStaticPe)))
        "plain Windows classifies as InternalStaticPe"))
    ;; Unresolved SDK library with no profile -> UnsealedInput (never msvc.find-tool).
    (let
      [tools : native_tools.SourceToolBindings
        (unsealed-tools false (native_tools.LinkModeAuto))]
      [job : classify.ClassifiedLinkJob
        (classify.classify-once
          (& tools)
          (be_state.Windows)
          (& lib)
          false
          false
          "native library: user32"
          true)]
      (test.assert-true
        (route-eq? (& job.route) (& (classify.RejectedLink)))
        "unsealed Windows external rejected")
      (test.assert-true
        (reject-eq? (& job.reject-kind) (& (classify.UnsealedInput)))
        "stable UnsealedInput for missing Windows profile"))
    ;; Same unresolved SDK library in internal mode -> UnsupportedSemanticField.
    (let
      [tools : native_tools.SourceToolBindings
        (sealed-tools
          false
          "xwin.md.console"
          false
          true
          (native_tools.LinkModeInternal))]
      [job : classify.ClassifiedLinkJob
        (classify.classify-once
          (& tools)
          (be_state.Windows)
          (& lib)
          false
          false
          "native library: user32"
          true)]
      (test.assert-true
        (route-eq? (& job.route) (& (classify.RejectedLink)))
        "internal mode rejects SDK library")
      (test.assert-true
        (reject-eq? (& job.reject-kind) (& (classify.UnsupportedSemanticField)))
        "stable UnsupportedSemanticField for internal mode"))
    ;; Same unresolved SDK library in auto mode with sealed profile -> ExternalWindowsSealed.
    (let
      [tools : native_tools.SourceToolBindings
        (sealed-tools
          false
          "xwin.md.console"
          false
          true
          (native_tools.LinkModeAuto))]
      [job : classify.ClassifiedLinkJob
        (classify.classify-once
          (& tools)
          (be_state.Windows)
          (& lib)
          false
          false
          "native library: user32"
          true)]
      (test.assert-true
        (route-eq? (& job.route) (& (classify.ExternalWindowsSealed)))
        "sealed Windows profile selects ExternalWindowsSealed"))
    ;; RawArg on Windows in internal mode -> ExternalCompatibilityArg fail-closed.
    (let
      [tools : native_tools.SourceToolBindings
        (sealed-tools
          false
          "xwin.md.console"
          false
          true
          (native_tools.LinkModeInternal))]
      [job : classify.ClassifiedLinkJob
        (classify.classify-once
          (& tools)
          (be_state.Windows)
          (& raw)
          false
          false
          "native linker argument: -NOLOGO"
          true)]
      (test.assert-true
        (route-eq? (& job.route) (& (classify.RejectedLink)))
        "raw arg rejected in internal mode on Windows")
      (test.assert-true
        (reject-eq? (& job.reject-kind) (& (classify.ExternalCompatibilityArg)))
        "stable ExternalCompatibilityArg rejection in internal mode"))
    ;; RawArg on Windows in auto mode without profile -> UnsealedInput.
    (let
      [tools : native_tools.SourceToolBindings
        (unsealed-tools false (native_tools.LinkModeAuto))]
      [job : classify.ClassifiedLinkJob
        (classify.classify-once
          (& tools)
          (be_state.Windows)
          (& raw)
          false
          false
          "native linker argument: -NOLOGO"
          true)]
      (test.assert-true
        (route-eq? (& job.route) (& (classify.RejectedLink)))
        "raw arg rejected when unsealed on Windows")
      (test.assert-true
        (reject-eq? (& job.reject-kind) (& (classify.UnsealedInput)))
        "stable UnsealedInput rejection for unsealed raw arg"))
    ;; RawArg on Windows in auto mode with sealed profile -> ExternalWindowsSealed.
    (let
      [tools : native_tools.SourceToolBindings
        (sealed-tools
          false
          "xwin.md.console"
          false
          true
          (native_tools.LinkModeAuto))]
      [job : classify.ClassifiedLinkJob
        (classify.classify-once
          (& tools)
          (be_state.Windows)
          (& raw)
          false
          false
          "native linker argument: -NOLOGO"
          true)]
      (test.assert-true
        (route-eq? (& job.route) (& (classify.ExternalWindowsSealed)))
        "sealed Windows profile routes raw arg to ExternalWindowsSealed"))))

(test
  classify-external-mode-linux-requires-sealed-linker
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [unsealed : native_tools.SourceToolBindings
      (unsealed-tools true (native_tools.LinkModeExternal))]
    [sealed : native_tools.SourceToolBindings
      (sealed-tools
        true
        "host-gcc.static"
        false
        true
        (native_tools.LinkModeExternal))]
    [j1 : classify.ClassifiedLinkJob
      (classify.classify-once
        (& unsealed)
        (be_state.Linux)
        (& facts)
        false
        true
        ""
        true)]
    [j2 : classify.ClassifiedLinkJob
      (classify.classify-once
        (& sealed)
        (be_state.Linux)
        (& facts)
        false
        true
        ""
        true)]
    (test.assert-true
      (and
        (route-eq? (& j1.route) (& (classify.RejectedLink)))
        (reject-eq? (& j1.reject-kind) (& (classify.UnsealedInput))))
      "external mode without profile rejects unsealed")
    (test.assert-true
      (route-eq? (& j2.route) (& (classify.ExternalLinuxFreestanding)))
      "external mode with sealed linker selects ExternalLinuxFreestanding")))

(test
  classify-windows-resource-and-linux-debug-dep-archive
  (let
    [res-facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [dep-facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (nlf.native-link-facts-add!
      (&mut res-facts)
      (nlf.NativeLinkKind.WindowsResource)
      "app.res"
      (nlf.NativeLinkOrigin.Package
        "app"
        "typelisp.pkg"
        (nlf.NativeLinkPlatform.WindowsOnly)
        0))
    (nlf.native-link-facts-add!
      (&mut dep-facts)
      (nlf.NativeLinkKind.Archive)
      "libdep.a"
      (nlf.NativeLinkOrigin.DependencyArchive "dep" "dep/typelisp.pkg"))
    ;; Windows .res file classifies as InternalStaticPe without any profile.
    (let
      [tools : native_tools.SourceToolBindings
        (unsealed-tools false (native_tools.LinkModeAuto))]
      [job : classify.ClassifiedLinkJob
        (classify.classify-once
          (& tools)
          (be_state.Windows)
          (& res-facts)
          false
          true
          ""
          true)]
      (test.assert-true
        (route-eq? (& job.route) (& (classify.InternalStaticPe)))
        "Windows .res file routes to InternalStaticPe"))
    ;; Linux --debug + dependency archive routes to ExternalLinuxFreestanding
    ;; when sealed, rejects UnsupportedSemanticField in internal mode, and
    ;; rejects UnsealedInput without a profile.
    (let
      [sealed : native_tools.SourceToolBindings
        (sealed-tools
          true
          "host-ci.dyn-nonpie"
          true
          true
          (native_tools.LinkModeAuto))]
      [internal : native_tools.SourceToolBindings
        (sealed-tools
          true
          "host-ci.dyn-nonpie"
          true
          true
          (native_tools.LinkModeInternal))]
      [unsealed : native_tools.SourceToolBindings
        (unsealed-tools true (native_tools.LinkModeAuto))]
      [j-sealed : classify.ClassifiedLinkJob
        (classify.classify-once
          (& sealed)
          (be_state.Linux)
          (& dep-facts)
          true
          true
          ""
          true)]
      [j-internal : classify.ClassifiedLinkJob
        (classify.classify-once
          (& internal)
          (be_state.Linux)
          (& dep-facts)
          true
          true
          ""
          true)]
      [j-unsealed : classify.ClassifiedLinkJob
        (classify.classify-once
          (& unsealed)
          (be_state.Linux)
          (& dep-facts)
          true
          true
          ""
          true)]
      [j-nondebug : classify.ClassifiedLinkJob
        (classify.classify-once
          (& unsealed)
          (be_state.Linux)
          (& dep-facts)
          false
          true
          ""
          true)]
      (test.assert-true
        (route-eq? (& j-sealed.route) (& (classify.ExternalLinuxFreestanding)))
        "Linux debug dep archive with sealed profile routes to ExternalLinuxFreestanding")
      (test.assert-true
        (and
          (route-eq? (& j-internal.route) (& (classify.RejectedLink)))
          (reject-eq?
            (& j-internal.reject-kind)
            (& (classify.UnsupportedSemanticField))))
        "Linux debug dep archive rejects in internal mode")
      (test.assert-true
        (and
          (route-eq? (& j-unsealed.route) (& (classify.RejectedLink)))
          (reject-eq? (& j-unsealed.reject-kind) (& (classify.UnsealedInput))))
        "Linux debug dep archive rejects without profile")
      (test.assert-true
        (route-eq? (& j-nondebug.route) (& (classify.InternalStaticElf)))
        "Linux non-debug dep archive still routes to InternalStaticElf"))))