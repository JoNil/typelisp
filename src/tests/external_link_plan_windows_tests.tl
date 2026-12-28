;; Pure Windows external link/archive/assembler plan tests and cross-rendering
;; checks (#7423); nothing here executes a host tool or reads the environment.
(import native_link_lower as lower)
(import native_link_manifest_builder as builder)
(import native_link_manifest_profiles as profiles)
(import native_link_manifest_types as n)
(import toolchain_profile_windows_import_core as wi)
(import toolchain_profile_windows_import_types as wt)
(import external_link_plan as plan)
(import external_link_plan_windows as win)
(import stdlib.clone)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat)
(import stdlib.test)
(import stdlib.vector)
(import (vector.vector String) as svec)

(define (digest [seed : i64]) : n.ContentIdentity
  (let
    [bytes : (Array u8 32) (make-array u8 32)]
    (for [i (iterator.range 0 32)]
      (set! (array-ref bytes i) (cast (% (+ seed i) 256) : u8)))
    (n.ContentIdentity (cast 1 : u32) bytes)))

(define (sealed-tool
  [flavor : win.WindowsToolFlavor]
  [path : String]
  [seed : i64]) : win.WindowsToolBinding
  (win.WindowsToolBinding flavor path (n.ExactContent (digest seed))))

(define (reason-of [result : (& r win.WindowsPlanResult)]) : String
  (match result
    [(win.WindowsRejected why) (plan.reason-name (& why.reason))]
    [(win.WindowsPlanned _) "planned"]))

(define (expect-reason
  [result : win.WindowsPlanResult]
  [want : (& w str)]
  [message : String]) : unit
  (let
    [actual : String (reason-of (& result))]
    (test.assert-true
      (string.eq (& actual) want)
      (str_cat.str-cat message " (got " actual ")"))))

(define (argv-contains?
  [step : (& s win.WindowsExternalStep)]
  [needle : (& n str)]) : bool
  (any? [i (iterator.range 0 step.argv.len)]
    (string.eq (& (array-ref step.argv.slots i)) needle)))

(define (argv-index [step : (& s win.WindowsExternalStep)] [needle : (& n str)]) : i64
  (for [i (iterator.range 0 step.argv.len)]
    (when (string.eq (& (array-ref step.argv.slots i)) needle) (return i)))
  -1)

(define (freestanding-roots) : (__tl_dyn-array n.NativeRootBinding)
  (let
    [roots : (__tl_dyn-array n.NativeRootBinding)
      (__tl_make-array n.NativeRootBinding 2)]
    (set! (array-ref roots 0) (n.NativeRootBinding "work" "C:/build/work"))
    (set! (array-ref roots 1) (n.NativeRootBinding "sdk" "C:/sdk/um/x64"))
    roots))

(define (freestanding-logical-roots) : (__tl_dyn-array n.LogicalRoot)
  (let
    [roots : (__tl_dyn-array n.LogicalRoot) (__tl_make-array n.LogicalRoot 2)]
    (set! (array-ref roots 0) (n.LogicalRoot "work" (n.UnspecifiedContent)))
    (set! (array-ref roots 1) (n.LogicalRoot "sdk" (n.UnspecifiedContent)))
    roots))

(define (freestanding-env) : (__tl_dyn-array plan.ExternalEnvRow)
  (let
    [env : (__tl_dyn-array plan.ExternalEnvRow)
      (__tl_make-array plan.ExternalEnvRow 2)]
    (set! (array-ref env 0) (plan.ExternalEnvRow "TMP" "C:\\build\\scratch"))
    (set! (array-ref env 1) (plan.ExternalEnvRow "TEMP" "C:\\build\\scratch"))
    env))

(define (build-freestanding-request
  [flavor : win.WindowsToolFlavor]
  [tool-path : String]
  [debug? : bool]) : win.WindowsLinkRequest
  (let
    [profile : n.NativeToolchainProfile
      (win.freestanding-windows-profile (clone.deep flavor) debug?)]
    [ev : builder.NativeEventBuilder (builder.event-builder 64)]
    [origin : n.NativeLinkProvenance (n.CommandLineOrigin (cast 0 : u64))]
    [limits (lower.lower-limits)]
    [out-kind : n.NativeOutputKind (n.FreestandingStaticExecutable)]
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "work"
          "main.obj"
          (n.ObjectFile)
          (n.ExactContent (digest 10)))))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.ResourceInput
        (n.NativePathRef
          "work"
          "app.manifest.res"
          (n.ResourceFile)
          (n.ExactContent (digest 11)))))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "sdk"
          "kernel32.lib"
          (n.ImportLibraryFile)
          (n.ExactContent (digest 12)))))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "sdk"
          "ntdll.lib"
          (n.ImportLibraryFile)
          (n.ExactContent (digest 13)))))
    (builder.append-controls-with-section-gc!
      (&mut ev)
      (& profile)
      (& out-kind)
      (n.CollectUnusedSections)
      (builder.ProfileSectionGcOrigin)
      (& limits))
    (when
      debug?
      (for [k (iterator.range 0 ev.count)]
        (match (& (array-ref ev.slots k).payload)
          [(n.Control (n.DebugControl _))
            (set!
              (array-ref ev.slots k).payload
              (n.Control
                (n.DebugControl
                  (n.DebugPolicy
                    (n.CodeViewDebug)
                    (n.NoBuildId)
                    (n.LogicalPdb
                      (n.NativePathRef
                        "work"
                        "app.pdb"
                        (n.DebugFile)
                        (n.UnspecifiedContent)))
                    true))))]
          [_ unit])))
    (let
      [built : builder.NativeBuildResult
        (builder.finish
          ev
          (& profile)
          (n.FreestandingStaticExecutable)
          "win-app"
          (freestanding-logical-roots)
          (n.HermeticInputs)
          (& limits))]
      [manifest : n.NativeLinkManifest
        (match built
          [(builder.BuiltManifest m) m]
          [(builder.BuildRejected why)
            (test.assert-true false why)
            (stdlib.string.tl_oob_abort)])]
      (win.WindowsLinkRequest
        (n.NativeLinkSemanticInput manifest profile)
        (freestanding-roots)
        (sealed-tool flavor tool-path 1)
        (freestanding-env)
        "C:\\build\\empty-cwd"
        "C:\\build\\out\\app.exe"
        (if debug?
          "C:\\build\\out\\app.pdb"
          "")
        ""
        (win.WindowsHostPaths)))))

(define (imported-windows-profile
  [family : wt.WindowsToolFamily]
  [mode-index : i64]
  [output-index : i64]) : (Tuple
    n.NativeToolchainProfile
    (__tl_dyn-array n.NativeRootBinding))
  (let
    [llvm : bool
      (match family
        [(wt.FamilyLlvm) true]
        [_ false])]
    [stems : (Array String 12)
      (array
        "msvcrt"
        "msvcrtd"
        "libcmt"
        "libcmtd"
        "vcruntime"
        "vcruntimed"
        "libvcruntime"
        "libvcruntimed"
        "ucrt"
        "ucrtd"
        "libucrt"
        "libucrtd")]
    [roots : (__tl_dyn-array wt.WindowsImportRoot)
      (__tl_make-array wt.WindowsImportRoot 4)]
    [files : (__tl_dyn-array wt.WindowsImportFile)
      (__tl_make-array wt.WindowsImportFile 17)]
    [modes : (__tl_dyn-array wt.WindowsImportMode)
      (__tl_make-array wt.WindowsImportMode 4)]
    [bindings : (__tl_dyn-array n.NativeRootBinding)
      (__tl_make-array n.NativeRootBinding 4)]
    [obs : (__tl_dyn-array wt.WindowsFileObservation)
      (__tl_make-array wt.WindowsFileObservation 17)]
    [evidence : (__tl_dyn-array wt.WindowsDirectiveEvidence)
      (__tl_make-array wt.WindowsDirectiveEvidence 2)]
    (set! (array-ref roots 0) (wt.WindowsImportRoot "vc" (wt.VcLibRoot)))
    (set! (array-ref roots 1) (wt.WindowsImportRoot "ucrt" (wt.UcrtLibRoot)))
    (set! (array-ref roots 2) (wt.WindowsImportRoot "um" (wt.UmLibRoot)))
    (set! (array-ref roots 3) (wt.WindowsImportRoot "tools" (wt.ToolRoot)))
    (set!
      (array-ref bindings 0)
      (n.NativeRootBinding "vc" "C:\\vs\\vc\\lib\\x64"))
    (set!
      (array-ref bindings 1)
      (n.NativeRootBinding "ucrt" "C:\\sdk\\ucrt\\x64"))
    (set! (array-ref bindings 2) (n.NativeRootBinding "um" "C:\\sdk\\um\\x64"))
    (set!
      (array-ref bindings 3)
      (n.NativeRootBinding "tools" "C:\\vs\\bin\\x64"))
    (for [k (iterator.range 0 12)]
      (let
        [m : i64 (- k (* 4 (/ k 4)))]
        [g : i64 (/ k 4)]
        [mode : wt.WindowsCrtMode
          (cond
            [(= m 0) (wt.CrtMd)]
            [(= m 1) (wt.CrtMdd)]
            [(= m 2) (wt.CrtMt)]
            [else (wt.CrtMtd)])]
        [role : wt.WindowsFileRole
          (cond
            [(= g 0) (wt.CrtStartupLib mode)]
            [(= g 1) (wt.VcruntimeLib mode)]
            [else (wt.UcrtLib mode)])]
        [root : String
          (if (= g 2)
            "ucrt"
            "vc")]
        [rel : String
          (str_cat.str-cat (string.copy (& (array-ref stems k))) ".lib")]
        (set!
          (array-ref files k)
          (wt.WindowsImportFile
            (string.copy (& (array-ref stems k)))
            role
            (string.copy (& root))
            (string.copy (& rel))))
        (set!
          (array-ref obs k)
          (wt.WindowsFileObservation
            root
            rel
            true
            (cast 256 : u64)
            (digest (+ 20 k))))))
    (set!
      (array-ref files 12)
      (wt.WindowsImportFile "kernel32" (wt.Kernel32Lib) "um" "kernel32.lib"))
    (set!
      (array-ref obs 12)
      (wt.WindowsFileObservation
        "um"
        "kernel32.lib"
        true
        (cast 256 : u64)
        (digest 32)))
    (let
      [compiler-rel : String
        (if llvm
          "clang-cl.exe"
          "cl.exe")]
      [linker-rel : String
        (if llvm
          "lld-link.exe"
          "link.exe")]
      [archiver-rel : String
        (if llvm
          "llvm-ar.exe"
          "lib.exe")]
      [asm-rel : String
        (if llvm
          "clang.exe"
          "ml64.exe")]
      (set!
        (array-ref files 13)
        (wt.WindowsImportFile
          "compiler"
          (wt.CompilerTool)
          "tools"
          (string.copy (& compiler-rel))))
      (set!
        (array-ref obs 13)
        (wt.WindowsFileObservation
          "tools"
          compiler-rel
          true
          (cast 512 : u64)
          (digest 40)))
      (set!
        (array-ref files 14)
        (wt.WindowsImportFile
          "linker"
          (wt.LinkerTool)
          "tools"
          (string.copy (& linker-rel))))
      (set!
        (array-ref obs 14)
        (wt.WindowsFileObservation
          "tools"
          linker-rel
          true
          (cast 512 : u64)
          (digest 41)))
      (set!
        (array-ref files 15)
        (wt.WindowsImportFile
          "archiver"
          (wt.ArchiverTool)
          "tools"
          (string.copy (& archiver-rel))))
      (set!
        (array-ref obs 15)
        (wt.WindowsFileObservation
          "tools"
          archiver-rel
          true
          (cast 512 : u64)
          (digest 42)))
      (set!
        (array-ref files 16)
        (wt.WindowsImportFile
          "assembler"
          (wt.AssemblerTool)
          "tools"
          (string.copy (& asm-rel))))
      (set!
        (array-ref obs 16)
        (wt.WindowsFileObservation
          "tools"
          asm-rel
          true
          (cast 512 : u64)
          (digest 43))))
    (set!
      (array-ref modes 0)
      (wt.WindowsImportMode (wt.CrtMd) (wt.CrtSupported)))
    (set!
      (array-ref modes 1)
      (wt.WindowsImportMode
        (wt.CrtMdd)
        (wt.CrtUnsupported (n.RequiresSealedRuntime))))
    (set!
      (array-ref modes 2)
      (wt.WindowsImportMode (wt.CrtMt) (wt.CrtSupported)))
    (set!
      (array-ref modes 3)
      (wt.WindowsImportMode
        (wt.CrtMtd)
        (wt.CrtUnsupported (n.RequiresSealedRuntime))))
    (let
      [md-libs : (__tl_dyn-array String) (__tl_make-array String 2)]
      [md-mis : (__tl_dyn-array String) (__tl_make-array String 1)]
      [mt-libs : (__tl_dyn-array String) (__tl_make-array String 2)]
      [mt-mis : (__tl_dyn-array String) (__tl_make-array String 1)]
      (set! (array-ref md-libs 0) "MSVCRT")
      (set! (array-ref md-libs 1) "OLDNAMES")
      (set! (array-ref md-mis 0) "RuntimeLibrary=MD_DynamicRelease")
      (set! (array-ref mt-libs 0) "LIBCMT")
      (set! (array-ref mt-libs 1) "OLDNAMES")
      (set! (array-ref mt-mis 0) "RuntimeLibrary=MT_StaticRelease")
      (set!
        (array-ref evidence 0)
        (wt.WindowsDirectiveEvidence (wt.CrtMd) md-libs md-mis))
      (set!
        (array-ref evidence 1)
        (wt.WindowsDirectiveEvidence (wt.CrtMt) mt-libs mt-mis)))
    (let
      [req : wt.WindowsImportRequest
        (wt.WindowsImportRequest
          wt.windows-import-schema-version
          "vs2022"
          (cast 1 : u32)
          family
          "14.44.35207"
          "10.0.26100.0"
          "10.0.26100.0"
          roots
          files
          modes
          evidence
          (n.DebugPolicy (n.NoDebug) (n.NoBuildId) (n.NoPdb) true)
          (profiles.freestanding-hardening true))]
      [bound : wt.WindowsImportBinding (wt.WindowsImportBinding bindings obs)]
      (match (wi.import-request (& req) (& bound) true)
        [(wt.OkWindowsImport res)
          (match (&
            (array-ref res.profiles (+ (* mode-index 5) output-index)).status)
            [(wt.WindowsProfile profile _ _)
              (tuple (clone.deep (deref profile)) bound.roots)]
            [_
              (test.assert-true false "expected supported Windows profile")
              (stdlib.string.tl_oob_abort)])]
        [(wt.ErrWindowsImport err)
          (test.assert-true false err.detail)
          (stdlib.string.tl_oob_abort)]))))

(test
  windows-external-plan-freestanding-contract-and-defaults
  (let
    [req : win.WindowsLinkRequest
      (build-freestanding-request
        (win.MsvcLink)
        "C:\\vs\\bin\\x64\\custom-linker.exe"
        false)]
    (match (win.render (& req))
      [(win.WindowsRejected why)
        (test.assert-true false (plan.rejection-text (& why)))]
      [(win.WindowsPlanned step)
        (test.assert-true (argv-contains? (& step) "/NOLOGO") "pins /NOLOGO")
        (test.assert-true
          (argv-contains? (& step) "/MACHINE:X64")
          "pins /MACHINE:X64")
        (test.assert-true
          (argv-contains? (& step) "/INCREMENTAL:NO")
          "pins /INCREMENTAL:NO")
        (test.assert-true (argv-contains? (& step) "/Brepro") "pins /Brepro")
        (test.assert-true
          (argv-contains? (& step) "/NODEFAULTLIB")
          "pins /NODEFAULTLIB")
        (test.assert-true (argv-contains? (& step) "/OPT:REF") "pins /OPT:REF")
        (test.assert-true
          (argv-contains? (& step) "/ENTRY:_tl_start")
          "pins _tl_start")
        (test.assert-true
          (argv-contains? (& step) "/SUBSYSTEM:CONSOLE")
          "pins CONSOLE")
        (test.assert-true
          (argv-contains? (& step) "/DYNAMICBASE:NO")
          "pins /DYNAMICBASE:NO")
        (test.assert-true
          (argv-contains? (& step) "/STACK:268435456,4096")
          "pins 256 MiB stack")
        (test.assert-true
          (argv-contains? (& step) "/DEBUG:NONE")
          "pins /DEBUG:NONE when non-debug")
        (test.assert-true
          (argv-contains? (& step) "/OUT:C:\\build\\out\\app.exe")
          "exact private /OUT")
        (test.assert-true
          (argv-contains? (& step) "C:\\build\\work\\main.obj")
          "normalized absolute object")
        (test.assert-true
          (argv-contains? (& step) "C:\\sdk\\um\\x64\\kernel32.lib")
          "rooted kernel32.lib")
        (test.assert-true
          (argv-contains? (& step) "C:\\sdk\\um\\x64\\ntdll.lib")
          "rooted ntdll.lib")
        (test.assert-true
          (<
            (argv-index (& step) "C:\\build\\work\\main.obj")
            (argv-index (& step) "C:\\sdk\\um\\x64\\kernel32.lib"))
          "preserves ordered manifest input positions")
        (test.assert-true
          step.artifacts.ilk-disabled
          "inventory records ILK disabled")
        (test.assert-true
          (string.eq (& step.artifacts.primary-out) "C:\\build\\out\\app.exe")
          "inventory primary-out")
        (test.assert-true
          (string.eq
            (& step.artifacts.manifest-res-path)
            "C:\\build\\work\\app.manifest.res")
          "inventory manifest .res")
        (test.assert-true
          (string.eq (& step.artifacts.pdb-path) "")
          "no PDB on non-debug")])))

(test
  windows-external-plan-debug-pdb-altpath-and-inventory
  (let
    [req : win.WindowsLinkRequest
      (build-freestanding-request
        (win.LldLink)
        "C:\\llvm\\bin\\lld-link.exe"
        true)]
    (match (win.render (& req))
      [(win.WindowsRejected why)
        (test.assert-true false (plan.rejection-text (& why)))]
      [(win.WindowsPlanned step)
        (test.assert-true (argv-contains? (& step) "/DEBUG") "emits /DEBUG")
        (test.assert-true
          (argv-contains? (& step) "/PDB:C:\\build\\out\\app.pdb")
          "emits private /PDB")
        (test.assert-true
          (argv-contains? (& step) "/PDBALTPATH:app.pdb")
          "emits logical /PDBALTPATH without host scratch dir")
        (test.assert-true
          (string.eq (& step.artifacts.pdb-path) "C:\\build\\out\\app.pdb")
          "inventory pdb-path")
        (test.assert-true
          (string.eq (& step.artifacts.pdb-altpath) "app.pdb")
          "inventory pdb-altpath")])))

(test
  windows-external-plan-profile-driven-flavor-no-basename-inference
  ;; Profile says msvc-link, even though path is named lld-link.exe: flavor comes strictly from profile.
  (let
    [req-match : win.WindowsLinkRequest
      (build-freestanding-request
        (win.MsvcLink)
        "C:\\tools\\lld-link.exe"
        false)]
    (expect-reason
      (win.render (& req-match))
      "planned"
      "profile msvc-link accepts non-matching basename when flavor matches profile"))
  ;; Request claims LldLink while profile declares msvc-link -> ToolMismatch, never fallback.
  (let
    [req-mismatch : win.WindowsLinkRequest
      (build-freestanding-request
        (win.MsvcLink)
        "C:\\tools\\lld-link.exe"
        false)]
    (set! req-mismatch.tool.flavor (win.LldLink))
    (expect-reason
      (win.render (& req-mismatch))
      "tool-mismatch"
      "tool flavor disagreeing with profile is rejected"))
  ;; Profile with no Windows flavor contract -> UnsupportedProfile.
  (let
    [plain : n.NativeToolchainProfile
      (profiles.freestanding-profile (n.WindowsX86_64))]
    [ev : builder.NativeEventBuilder (builder.event-builder 32)]
    [origin : n.NativeLinkProvenance (n.CommandLineOrigin (cast 0 : u64))]
    [limits (lower.lower-limits)]
    [out-kind : n.NativeOutputKind (n.FreestandingStaticExecutable)]
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "work"
          "main.obj"
          (n.ObjectFile)
          (n.UnspecifiedContent))))
    (builder.append-controls-with-section-gc!
      (&mut ev)
      (& plain)
      (& out-kind)
      (n.CollectUnusedSections)
      (builder.ProfileSectionGcOrigin)
      (& limits))
    (match (builder.finish
      ev
      (& plain)
      (n.FreestandingStaticExecutable)
      "win-app"
      (freestanding-logical-roots)
      (n.HermeticInputs)
      (& limits))
      [(builder.BuiltManifest m)
        (expect-reason
          (win.render
            (&
              (win.WindowsLinkRequest
                (n.NativeLinkSemanticInput m plain)
                (freestanding-roots)
                (sealed-tool (win.MsvcLink) "C:\\tools\\link.exe" 1)
                (freestanding-env)
                "C:\\build\\empty-cwd"
                "C:\\build\\out\\app.exe"
                ""
                ""
                (win.WindowsHostPaths))))
          "unsupported-profile"
          "profile without closed flavor contract is rejected")]
      [(builder.BuildRejected why) (test.assert-true false why)])))

(test
  windows-external-plan-rejects-external-compatibility-args-fail-closed
  (let
    [args : (Array String 4)
      (array "/NOLOGO" "-NOLOGO" "@response.rsp" "/OUT:evil.exe")]
    (for [i (iterator.range 0 4)]
      (let
        [profile : n.NativeToolchainProfile
          (win.freestanding-windows-profile (win.MsvcLink) false)]
        [ev : builder.NativeEventBuilder (builder.event-builder 64)]
        [origin : n.NativeLinkProvenance (n.CommandLineOrigin (cast 0 : u64))]
        [limits (lower.lower-limits)]
        [out-kind : n.NativeOutputKind (n.FreestandingStaticExecutable)]
        (profiles.support! (&mut profile.capabilities) (n.ExternalArguments))
        (builder.append!
          (&mut ev)
          (clone.deep origin)
          (n.FileInput
            (n.NativePathRef
              "work"
              "main.obj"
              (n.ObjectFile)
              (n.UnspecifiedContent))))
        (builder.append!
          (&mut ev)
          (clone.deep origin)
          (n.ExternalArgument
            (n.ExternalCompatibilityArg (string.copy (& (array-ref args i))))))
        (builder.append-controls-with-section-gc!
          (&mut ev)
          (& profile)
          (& out-kind)
          (n.CollectUnusedSections)
          (builder.ProfileSectionGcOrigin)
          (& limits))
        (let
          [built
            (builder.finish
              ev
              (& profile)
              (n.FreestandingStaticExecutable)
              "win-app"
              (freestanding-logical-roots)
              (n.ExplicitExternalCompatibility)
              (& limits))]
          (match built
            [(builder.BuiltManifest m)
              (let
                [req : win.WindowsLinkRequest
                  (win.WindowsLinkRequest
                    (n.NativeLinkSemanticInput m profile)
                    (freestanding-roots)
                    (sealed-tool (win.MsvcLink) "C:\\tools\\link.exe" 1)
                    (freestanding-env)
                    "C:\\build\\empty-cwd"
                    "C:\\build\\out\\app.exe"
                    ""
                    ""
                    (win.WindowsHostPaths))]
                (expect-reason
                  (win.render (& req))
                  "unsafe-argument"
                  "every ExternalCompatibilityArg is rejected fail-closed on Windows"))]
            [(builder.BuildRejected why) (test.assert-true false why)]))))))

(test
  windows-external-plan-rejects-ambient-env-and-posix-switch-paths
  (let
    [bad-vars : (Array String 12)
      (array
        "PATH"
        "path"
        "LINK"
        "_LINK_"
        "LIB"
        "LIBPATH"
        "INCLUDE"
        "VS170COMNTOOLS"
        "VCToolsInstallDir"
        "WindowsSdkDir"
        "SDKROOT"
        "TYPELISP_WINDOWS_LINK")]
    (for [i (iterator.range 0 12)]
      (let
        [req : win.WindowsLinkRequest
          (build-freestanding-request
            (win.MsvcLink)
            "C:\\tools\\link.exe"
            false)]
        (set!
          (array-ref req.env 0)
          (plan.ExternalEnvRow
            (string.copy (& (array-ref bad-vars i)))
            "poison"))
        (expect-reason
          (win.render (& req))
          "ambient-environment"
          "ambient Windows env variable must be rejected"))))
  ;; Case-insensitive duplicate env rows rejected.
  (let
    [req-dup : win.WindowsLinkRequest
      (build-freestanding-request (win.MsvcLink) "C:\\tools\\link.exe" false)]
    (set! (array-ref req-dup.env 0) (plan.ExternalEnvRow "TMP" "C:\\build\\a"))
    (set! (array-ref req-dup.env 1) (plan.ExternalEnvRow "tmp" "C:\\build\\b"))
    (expect-reason
      (win.render (& req-dup))
      "ambient-environment"
      "case-insensitive duplicate env row rejected"))
  ;; Leading `/` path rejected on WindowsHostPaths (prevents `/` option-switch injection).
  (let
    [req-posix-out : win.WindowsLinkRequest
      (build-freestanding-request (win.MsvcLink) "C:\\tools\\link.exe" false)]
    (set! req-posix-out.output "/tmp/app.exe")
    (expect-reason
      (win.render (& req-posix-out))
      "invalid-output-path"
      "leading / output rejected on WindowsHostPaths"))
  (let
    [req-posix-root : win.WindowsLinkRequest
      (build-freestanding-request (win.MsvcLink) "C:\\tools\\link.exe" false)]
    (set! (array-ref req-posix-root.roots 0).host-path "/work")
    (expect-reason
      (win.render (& req-posix-root))
      "missing-root-binding"
      "leading / root rejected on WindowsHostPaths"))
  (let
    [req-rel-tool : win.WindowsLinkRequest
      (build-freestanding-request (win.MsvcLink) "link.exe" false)]
    (expect-reason
      (win.render (& req-rel-tool))
      "unsealed-tool"
      "bare tool name rejected; PATH is never searched")))

(test
  windows-external-plan-freestanding-12-symbol-allowlist
  (let
    [allowed-k32 : (Array String 11)
      (array
        "ConvertThreadToFiber"
        "CreateFiberEx"
        "ExitProcess"
        "GetCommandLineA"
        "GetStdHandle"
        "SetThreadStackGuarantee"
        "SetUnhandledExceptionFilter"
        "SwitchToFiber"
        "VirtualAlloc"
        "VirtualFree"
        "WriteFile")]
    (for [i (iterator.range 0 11)]
      (let
        [profile : n.NativeToolchainProfile
          (win.freestanding-windows-profile (win.MsvcLink) false)]
        [ev : builder.NativeEventBuilder (builder.event-builder 64)]
        [origin : n.NativeLinkProvenance (n.CommandLineOrigin (cast 0 : u64))]
        [limits (lower.lower-limits)]
        [out-kind : n.NativeOutputKind (n.FreestandingStaticExecutable)]
        (builder.append!
          (&mut ev)
          (clone.deep origin)
          (n.FileInput
            (n.NativePathRef
              "work"
              "main.obj"
              (n.ObjectFile)
              (n.UnspecifiedContent))))
        (builder.append!
          (&mut ev)
          (clone.deep origin)
          (n.SystemImportRequest
            (n.SystemImport
              (string.copy (& (array-ref allowed-k32 i)))
              "kernel32.dll")))
        (builder.append-controls-with-section-gc!
          (&mut ev)
          (& profile)
          (& out-kind)
          (n.CollectUnusedSections)
          (builder.ProfileSectionGcOrigin)
          (& limits))
        (match (builder.finish
          ev
          (& profile)
          (n.FreestandingStaticExecutable)
          "win-app"
          (freestanding-logical-roots)
          (n.HermeticInputs)
          (& limits))
          [(builder.BuiltManifest m)
            (expect-reason
              (win.render
                (&
                  (win.WindowsLinkRequest
                    (n.NativeLinkSemanticInput m profile)
                    (freestanding-roots)
                    (sealed-tool (win.MsvcLink) "C:\\tools\\link.exe" 1)
                    (freestanding-env)
                    "C:\\build\\empty-cwd"
                    "C:\\build\\out\\app.exe"
                    ""
                    ""
                    (win.WindowsHostPaths))))
              "planned"
              "allowlisted kernel32 symbol accepted")]
          [(builder.BuildRejected why) (test.assert-true false why)]))))
  ;; 12th symbol: ntdll!NtCreateFile accepted, while ntdll!NtClose rejected.
  (let
    [profile : n.NativeToolchainProfile
      (win.freestanding-windows-profile (win.MsvcLink) false)]
    [ev-ok : builder.NativeEventBuilder (builder.event-builder 64)]
    [ev-bad : builder.NativeEventBuilder (builder.event-builder 64)]
    [origin : n.NativeLinkProvenance (n.CommandLineOrigin (cast 0 : u64))]
    [limits (lower.lower-limits)]
    [out-kind : n.NativeOutputKind (n.FreestandingStaticExecutable)]
    (builder.append!
      (&mut ev-ok)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "work"
          "main.obj"
          (n.ObjectFile)
          (n.UnspecifiedContent))))
    (builder.append!
      (&mut ev-ok)
      (clone.deep origin)
      (n.SystemImportRequest (n.SystemImport "NtCreateFile" "ntdll.dll")))
    (builder.append-controls-with-section-gc!
      (&mut ev-ok)
      (& profile)
      (& out-kind)
      (n.CollectUnusedSections)
      (builder.ProfileSectionGcOrigin)
      (& limits))
    (match (builder.finish
      ev-ok
      (& profile)
      (n.FreestandingStaticExecutable)
      "win-app"
      (freestanding-logical-roots)
      (n.HermeticInputs)
      (& limits))
      [(builder.BuiltManifest m)
        (expect-reason
          (win.render
            (&
              (win.WindowsLinkRequest
                (n.NativeLinkSemanticInput m (clone.deep profile))
                (freestanding-roots)
                (sealed-tool (win.MsvcLink) "C:\\tools\\link.exe" 1)
                (freestanding-env)
                "C:\\build\\empty-cwd"
                "C:\\build\\out\\app.exe"
                ""
                ""
                (win.WindowsHostPaths))))
          "planned"
          "ntdll!NtCreateFile accepted")]
      [(builder.BuildRejected why) (test.assert-true false why)])
    (builder.append!
      (&mut ev-bad)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "work"
          "main.obj"
          (n.ObjectFile)
          (n.UnspecifiedContent))))
    (builder.append!
      (&mut ev-bad)
      (clone.deep origin)
      (n.SystemImportRequest (n.SystemImport "NtClose" "ntdll.dll")))
    (builder.append-controls-with-section-gc!
      (&mut ev-bad)
      (& profile)
      (& out-kind)
      (n.CollectUnusedSections)
      (builder.ProfileSectionGcOrigin)
      (& limits))
    (match (builder.finish
      ev-bad
      (& profile)
      (n.FreestandingStaticExecutable)
      "win-app"
      (freestanding-logical-roots)
      (n.HermeticInputs)
      (& limits))
      [(builder.BuiltManifest m)
        (expect-reason
          (win.render
            (&
              (win.WindowsLinkRequest
                (n.NativeLinkSemanticInput m profile)
                (freestanding-roots)
                (sealed-tool (win.MsvcLink) "C:\\tools\\link.exe" 1)
                (freestanding-env)
                "C:\\build\\empty-cwd"
                "C:\\build\\out\\app.exe"
                ""
                ""
                (win.WindowsHostPaths))))
          "unsupported-event"
          "arbitrary ntdll symbol rejected on freestanding")]
      [(builder.BuildRejected why) (test.assert-true false why)])))

(test
  windows-external-plan-sealed-c-md-mt-and-dll-profiles
  ;; /MD console executable from imported MSVC profile (tools sealed in profile.tools)
  (let
    [pair (imported-windows-profile (wt.FamilyMsvc) 0 0)]
    [profile : n.NativeToolchainProfile (tuple-ref pair 0)]
    [roots-base : (__tl_dyn-array n.NativeRootBinding) (tuple-ref pair 1)]
    [roots : (__tl_dyn-array n.NativeRootBinding)
      (__tl_make-array n.NativeRootBinding 5)]
    [lroots : (__tl_dyn-array n.LogicalRoot) (__tl_make-array n.LogicalRoot 1)]
    [ev : builder.NativeEventBuilder (builder.event-builder 64)]
    [origin : n.NativeLinkProvenance (n.CommandLineOrigin (cast 0 : u64))]
    [limits (lower.lower-limits)]
    [out-kind : n.NativeOutputKind (n.StaticExecutable)]
    (for [i (iterator.range 0 4)]
      (set! (array-ref roots i) (clone.deep (array-ref roots-base i))))
    (set! (array-ref roots 4) (n.NativeRootBinding "work" "C:\\work"))
    (set! (array-ref lroots 0) (n.LogicalRoot "work" (n.UnspecifiedContent)))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "work"
          "cmain.obj"
          (n.ObjectFile)
          (n.ExactContent (digest 60)))))
    (for [i (iterator.range 0 (array-length (& profile.inputs)))]
      (let
        [inp : (& profile n.ProfileInput) (& (array-ref profile.inputs i))]
        (for [f (iterator.range 0 (array-length (& profile.files)))]
          (when
            (string.eq (& (array-ref profile.files f).id) (& inp.file-id))
            (builder.append!
              (&mut ev)
              (clone.deep inp.provenance)
              (n.ProfileFileInput
                (clone.deep inp.position)
                (clone.deep (array-ref profile.files f).path)
                false))))))
    (builder.append-controls-with-section-gc!
      (&mut ev)
      (& profile)
      (& out-kind)
      (n.CollectUnusedSections)
      (builder.ProfileSectionGcOrigin)
      (& limits))
    (match (builder.finish
      ev
      (& profile)
      (n.StaticExecutable)
      "c-md-app"
      lroots
      (n.HermeticInputs)
      (& limits))
      [(builder.BuiltManifest m)
        (let
          [req : win.WindowsLinkRequest
            (win.WindowsLinkRequest
              (n.NativeLinkSemanticInput m profile)
              roots
              (sealed-tool (win.MsvcLink) "C:\\vs\\bin\\x64\\link.exe" 41)
              (freestanding-env)
              "C:\\work\\empty-cwd"
              "C:\\work\\capp.exe"
              ""
              ""
              (win.WindowsHostPaths))]
          (match (win.render (& req))
            [(win.WindowsRejected why)
              (test.assert-true false (plan.rejection-text (& why)))]
            [(win.WindowsPlanned step)
              (test.assert-true
                step.tool-rooted
                "profile.tools binds tool beneath root")
              (test.assert-true
                (argv-contains? (& step) "/ENTRY:mainCRTStartup")
                "/MD console entry")
              (test.assert-true
                (argv-contains? (& step) "/SUBSYSTEM:CONSOLE")
                "/MD console subsystem")
              (test.assert-true
                (argv-contains? (& step) "C:\\vs\\vc\\lib\\x64\\msvcrt.lib")
                "rooted msvcrt.lib")
              (test.assert-true
                (argv-contains? (& step) "C:\\vs\\vc\\lib\\x64\\vcruntime.lib")
                "rooted vcruntime.lib")
              (test.assert-true
                (argv-contains? (& step) "C:\\sdk\\ucrt\\x64\\ucrt.lib")
                "rooted ucrt.lib")
              (test.assert-true
                (argv-contains? (& step) "C:\\sdk\\um\\x64\\kernel32.lib")
                "rooted kernel32.lib")
              (test.assert-true
                step.drectve.allow-directives
                "sealed C profile with evidence admits CRT .drectve")]))]
      [(builder.BuildRejected why) (test.assert-true false why)]))
  ;; /MT DLL from imported LLVM profile (`lld-link`), with /DEF, /EXPORT, /IMPLIB, .exp inventory
  (let
    [pair (imported-windows-profile (wt.FamilyLlvm) 2 4)]
    [profile : n.NativeToolchainProfile (tuple-ref pair 0)]
    [roots-base : (__tl_dyn-array n.NativeRootBinding) (tuple-ref pair 1)]
    [roots : (__tl_dyn-array n.NativeRootBinding)
      (__tl_make-array n.NativeRootBinding 5)]
    [lroots : (__tl_dyn-array n.LogicalRoot) (__tl_make-array n.LogicalRoot 1)]
    [ev : builder.NativeEventBuilder (builder.event-builder 64)]
    [origin : n.NativeLinkProvenance (n.CommandLineOrigin (cast 0 : u64))]
    [limits (lower.lower-limits)]
    [out-kind : n.NativeOutputKind (n.PeDll)]
    (for [k (iterator.range 0 (array-length (& profile.capabilities)))]
      (match (& (array-ref profile.capabilities k).kind)
        [(or (n.Exports) (n.DefinitionFiles))
          (set!
            (array-ref profile.capabilities k).support
            (n.Supported (n.Implemented)))
          (set!
            (array-ref profile.capabilities k).helper-id
            "typelisp.msvc-runtime.v1")]
        [_ unit]))
    (for [i (iterator.range 0 4)]
      (set! (array-ref roots i) (clone.deep (array-ref roots-base i))))
    (set! (array-ref roots 4) (n.NativeRootBinding "work" "C:\\work"))
    (set! (array-ref lroots 0) (n.LogicalRoot "work" (n.UnspecifiedContent)))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "work"
          "dll.obj"
          (n.ObjectFile)
          (n.ExactContent (digest 61)))))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.DefinitionInput
        (n.NativePathRef
          "work"
          "api.def"
          (n.DefinitionFile)
          (n.ExactContent (digest 62)))))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.Export
        (n.NativeExport
          "api_add"
          "impl_add"
          (cast 1 : u32)
          false
          (n.ExportDefault))))
    (for [i (iterator.range 0 (array-length (& profile.inputs)))]
      (let
        [inp : (& profile n.ProfileInput) (& (array-ref profile.inputs i))]
        (for [f (iterator.range 0 (array-length (& profile.files)))]
          (when
            (string.eq (& (array-ref profile.files f).id) (& inp.file-id))
            (builder.append!
              (&mut ev)
              (clone.deep inp.provenance)
              (n.ProfileFileInput
                (clone.deep inp.position)
                (clone.deep (array-ref profile.files f).path)
                false))))))
    (builder.append-controls-with-section-gc!
      (&mut ev)
      (& profile)
      (& out-kind)
      (n.CollectUnusedSections)
      (builder.ProfileSectionGcOrigin)
      (& limits))
    (for [k (iterator.range 0 ev.count)]
      (match (& (array-ref ev.slots k).payload)
        [(n.Control (n.EntryControl _))
          (set!
            (array-ref ev.slots k).payload
            (n.Control (n.EntryControl (clone.deep profile.entry))))]
        [_ unit]))
    (match (builder.finish
      ev
      (& profile)
      (n.PeDll)
      "c-mt-dll"
      lroots
      (n.HermeticInputs)
      (& limits))
      [(builder.BuiltManifest m)
        (let
          [req : win.WindowsLinkRequest
            (win.WindowsLinkRequest
              (n.NativeLinkSemanticInput m profile)
              roots
              (sealed-tool (win.LldLink) "C:\\vs\\bin\\x64\\lld-link.exe" 41)
              (freestanding-env)
              "C:\\work\\empty-cwd"
              "C:\\work\\api.dll"
              ""
              "C:\\work\\api_implib.lib"
              (win.WindowsHostPaths))]
          (match (win.render (& req))
            [(win.WindowsRejected why)
              (test.assert-true false (plan.rejection-text (& why)))]
            [(win.WindowsPlanned step)
              (test.assert-true (argv-contains? (& step) "/DLL") "DLL flag")
              (test.assert-true
                (argv-contains? (& step) "/IMPLIB:C:\\work\\api_implib.lib")
                "explicit /IMPLIB")
              (test.assert-true
                (argv-contains? (& step) "/DEF:C:\\work\\api.def")
                "rooted /DEF")
              (test.assert-true
                (argv-contains? (& step) "/EXPORT:api_add=impl_add,@1")
                "typed /EXPORT")
              (test.assert-true
                (argv-contains? (& step) "/ENTRY:_DllMainCRTStartup")
                "DLL CRT entry")
              (test.assert-true
                (argv-contains? (& step) "C:\\vs\\vc\\lib\\x64\\libcmt.lib")
                "rooted libcmt.lib")
              (test.assert-true
                (string.eq
                  (& step.artifacts.implib-path)
                  "C:\\work\\api_implib.lib")
                "inventory implib")
              (test.assert-true
                (string.eq
                  (& step.artifacts.exp-path)
                  "C:\\work\\api_implib.exp")
                "inventory exp")]))]
      [(builder.BuildRejected why) (test.assert-true false why)])))

(test
  windows-external-plan-archivers-and-clang-gnu-assembler
  ;; MsvcLib static archive
  (let
    [profile : n.NativeToolchainProfile
      (win.freestanding-windows-profile (win.MsvcLib) false)]
    [ev : builder.NativeEventBuilder (builder.event-builder 32)]
    [origin : n.NativeLinkProvenance (n.CommandLineOrigin (cast 0 : u64))]
    [limits (lower.lower-limits)]
    [out-kind : n.NativeOutputKind (n.StaticArchive)]
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "work"
          "a.obj"
          (n.ObjectFile)
          (n.ExactContent (digest 70)))))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "work"
          "b.obj"
          (n.ObjectFile)
          (n.ExactContent (digest 71)))))
    (builder.append-controls-with-section-gc!
      (&mut ev)
      (& profile)
      (& out-kind)
      (n.KeepAllSections)
      (builder.ProfileSectionGcOrigin)
      (& limits))
    (match (builder.finish
      ev
      (& profile)
      (n.StaticArchive)
      "lib"
      (freestanding-logical-roots)
      (n.HermeticInputs)
      (& limits))
      [(builder.BuiltManifest m)
        (match (win.render
          (&
            (win.WindowsLinkRequest
              (n.NativeLinkSemanticInput m profile)
              (freestanding-roots)
              (sealed-tool (win.MsvcLib) "C:\\vs\\bin\\x64\\lib.exe" 5)
              (freestanding-env)
              "C:\\build\\empty-cwd"
              "C:\\build\\out\\pkg.lib"
              ""
              ""
              (win.WindowsHostPaths))))
          [(win.WindowsRejected why)
            (test.assert-true false (plan.rejection-text (& why)))]
          [(win.WindowsPlanned step)
            (test.assert-true
              (argv-contains? (& step) "/NOLOGO")
              "lib.exe /NOLOGO")
            (test.assert-true
              (argv-contains? (& step) "/MACHINE:X64")
              "lib.exe /MACHINE:X64")
            (test.assert-true
              (argv-contains? (& step) "/Brepro")
              "lib.exe /Brepro")
            (test.assert-true
              (argv-contains? (& step) "/OUT:C:\\build\\out\\pkg.lib")
              "lib.exe /OUT")
            (test.assert-true
              (argv-contains? (& step) "C:\\build\\work\\a.obj")
              "lib.exe member a.obj")
            (test.assert-true
              (argv-contains? (& step) "C:\\build\\work\\b.obj")
              "lib.exe member b.obj")])]
      [(builder.BuildRejected why) (test.assert-true false why)]))
  ;; LlvmAr static archive
  (let
    [profile : n.NativeToolchainProfile
      (win.freestanding-windows-profile (win.LlvmAr) false)]
    [ev : builder.NativeEventBuilder (builder.event-builder 32)]
    [origin : n.NativeLinkProvenance (n.CommandLineOrigin (cast 0 : u64))]
    [limits (lower.lower-limits)]
    [out-kind : n.NativeOutputKind (n.StaticArchive)]
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "work"
          "a.obj"
          (n.ObjectFile)
          (n.ExactContent (digest 70)))))
    (builder.append-controls-with-section-gc!
      (&mut ev)
      (& profile)
      (& out-kind)
      (n.KeepAllSections)
      (builder.ProfileSectionGcOrigin)
      (& limits))
    (match (builder.finish
      ev
      (& profile)
      (n.StaticArchive)
      "lib"
      (freestanding-logical-roots)
      (n.HermeticInputs)
      (& limits))
      [(builder.BuiltManifest m)
        (match (win.render
          (&
            (win.WindowsLinkRequest
              (n.NativeLinkSemanticInput m profile)
              (freestanding-roots)
              (sealed-tool (win.LlvmAr) "C:\\llvm\\bin\\llvm-ar.exe" 6)
              (freestanding-env)
              "C:\\build\\empty-cwd"
              "C:\\build\\out\\pkg.lib"
              ""
              ""
              (win.WindowsHostPaths))))
          [(win.WindowsRejected why)
            (test.assert-true false (plan.rejection-text (& why)))]
          [(win.WindowsPlanned step)
            (test.assert-true
              (argv-contains? (& step) "--format=coff")
              "llvm-ar COFF format")
            (test.assert-true
              (argv-contains? (& step) "rcsD")
              "llvm-ar deterministic rcsD")
            (test.assert-true
              (argv-contains? (& step) "C:\\build\\out\\pkg.lib")
              "llvm-ar output")
            (test.assert-true
              (argv-contains? (& step) "C:\\build\\work\\a.obj")
              "llvm-ar member")])]
      [(builder.BuildRejected why) (test.assert-true false why)]))
  ;; ClangGnuAsm assembler driver
  (let
    [profile : n.NativeToolchainProfile
      (win.freestanding-windows-profile (win.ClangGnuAsm) false)]
    [req : win.WindowsAssembleRequest
      (win.WindowsAssembleRequest
        profile
        (freestanding-roots)
        (sealed-tool (win.ClangGnuAsm) "C:\\llvm\\bin\\clang.exe" 7)
        (n.NativePathRef
          "work"
          "start.s"
          (n.RuntimeFile)
          (n.ExactContent (digest 72)))
        (freestanding-env)
        "C:\\build\\empty-cwd"
        "C:\\build\\out\\start.obj"
        (win.WindowsHostPaths))]
    (match (win.render-assemble (& req))
      [(win.WindowsRejected why)
        (test.assert-true false (plan.rejection-text (& why)))]
      [(win.WindowsPlanned step)
        (test.assert-true (argv-contains? (& step) "-x") "clang GNU asm -x")
        (test.assert-true
          (argv-contains? (& step) "assembler")
          "clang GNU asm language")
        (test.assert-true (argv-contains? (& step) "-c") "clang GNU asm -c")
        (test.assert-true
          (argv-contains? (& step) "--target=x86_64-pc-windows-msvc")
          "clang Windows triple")
        (test.assert-true
          (argv-contains? (& step) "C:\\build\\out\\start.obj")
          "clang output")
        (test.assert-true
          (argv-contains? (& step) "C:\\build\\work\\start.s")
          "clang input")])))

(test
  windows-external-plan-whole-archive-directives-hardening-and-import-lib
  (let
    [profile : n.NativeToolchainProfile
      (win.freestanding-windows-profile (win.LldLink) false)]
    [ev : builder.NativeEventBuilder (builder.event-builder 64)]
    [origin : n.NativeLinkProvenance (n.CommandLineOrigin (cast 0 : u64))]
    [limits (lower.lower-limits)]
    [out-kind : n.NativeOutputKind (n.FreestandingStaticExecutable)]
    (profiles.support! (&mut profile.capabilities) (n.Directives))
    (let
      [old-ids : i64 (array-length (& profile.runtime-identities))]
      [ids : (__tl_dyn-array String) (__tl_make-array String (+ old-ids 1))]
      (for [j (iterator.range 0 old-ids)]
        (set!
          (array-ref ids j)
          (string.copy (& (array-ref profile.runtime-identities j)))))
      (set!
        (array-ref ids old-ids)
        (string.copy (& n.windows-hardening-contract)))
      (set! profile.runtime-identities ids))
    (for [k (iterator.range 0 (array-length (& profile.hardening)))]
      (match (& (array-ref profile.hardening k).feature)
        [(or (n.NoExecute) (n.ControlFlowGuard) (n.Cet) (n.EhContinuation))
          (set! (array-ref profile.hardening k).requirement (n.Required))
          (set!
            (array-ref profile.hardening k).helper-id
            (string.copy (& n.windows-hardening-contract)))]
        [_ unit]))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "work"
          "main.obj"
          (n.ObjectFile)
          (n.ExactContent (digest 80)))))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.BeginWholeArchive (cast 1 : u64)))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "work"
          "whole.lib"
          (n.StaticArchiveFile)
          (n.ExactContent (digest 81)))))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.EndWholeArchive (cast 1 : u64)))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.Directive (n.IncludeDirective "kept_root")))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.Directive (n.AlternateNameDirective "alias_sym" "real_sym")))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.Directive (n.MergeSectionDirective ".rdata" ".text")))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.Directive
        (n.SectionAttributesDirective
          ".mysec"
          (n.NativeSectionAttributes true true false true false))))
    (builder.append-controls-with-section-gc!
      (&mut ev)
      (& profile)
      (& out-kind)
      (n.CollectUnusedSections)
      (builder.ProfileSectionGcOrigin)
      (& limits))
    (match (builder.finish
      ev
      (& profile)
      (n.FreestandingStaticExecutable)
      "win-dir"
      (freestanding-logical-roots)
      (n.HermeticInputs)
      (& limits))
      [(builder.BuiltManifest m)
        (match (win.render
          (&
            (win.WindowsLinkRequest
              (n.NativeLinkSemanticInput m profile)
              (freestanding-roots)
              (sealed-tool (win.LldLink) "C:\\llvm\\bin\\lld-link.exe" 8)
              (freestanding-env)
              "C:\\build\\empty-cwd"
              "C:\\build\\out\\dir.exe"
              ""
              ""
              (win.WindowsHostPaths))))
          [(win.WindowsRejected why)
            (test.assert-true false (plan.rejection-text (& why)))]
          [(win.WindowsPlanned step)
            (test.assert-true
              (argv-contains?
                (& step)
                "/WHOLEARCHIVE:C:\\build\\work\\whole.lib")
              "whole archive renders /WHOLEARCHIVE")
            (test.assert-true
              (argv-contains? (& step) "/INCLUDE:kept_root")
              "/INCLUDE directive")
            (test.assert-true
              (argv-contains? (& step) "/ALTERNATENAME:alias_sym=real_sym")
              "/ALTERNATENAME directive")
            (test.assert-true
              (argv-contains? (& step) "/MERGE:.rdata=.text")
              "/MERGE directive")
            (test.assert-true
              (argv-contains? (& step) "/SECTION:.mysec,RWS")
              "/SECTION directive")
            (test.assert-true
              (argv-contains? (& step) "/NXCOMPAT")
              "/NXCOMPAT hardening")
            (test.assert-true
              (argv-contains? (& step) "/GUARD:CF")
              "/GUARD:CF hardening")
            (test.assert-true
              (argv-contains? (& step) "/CETCOMPAT")
              "/CETCOMPAT hardening")
            (test.assert-true
              (argv-contains? (& step) "/GUARD:EHCONT")
              "/GUARD:EHCONT hardening")])]
      [(builder.BuildRejected why) (test.assert-true false why)]))
  ;; MicrosoftImportLibrary via MsvcLib (from imported MSVC profile) succeeds; LlvmAr rejects ToolMismatch.
  (let
    [pair (imported-windows-profile (wt.FamilyMsvc) 0 4)]
    [profile : n.NativeToolchainProfile (tuple-ref pair 0)]
    [roots-base : (__tl_dyn-array n.NativeRootBinding) (tuple-ref pair 1)]
    [roots : (__tl_dyn-array n.NativeRootBinding)
      (__tl_make-array n.NativeRootBinding 5)]
    [lroots : (__tl_dyn-array n.LogicalRoot) (__tl_make-array n.LogicalRoot 1)]
    [ev : builder.NativeEventBuilder (builder.event-builder 32)]
    [origin : n.NativeLinkProvenance (n.CommandLineOrigin (cast 0 : u64))]
    [limits (lower.lower-limits)]
    [out-kind : n.NativeOutputKind (n.MicrosoftImportLibrary)]
    [outputs : (__tl_dyn-array n.NativeOutputKind)
      (__tl_make-array n.NativeOutputKind 1)]
    (set! (array-ref outputs 0) (n.MicrosoftImportLibrary))
    (set! profile.outputs outputs)
    (for [k (iterator.range 0 (array-length (& profile.capabilities)))]
      (match (& (array-ref profile.capabilities k).kind)
        [(or (n.DefinitionFiles) (n.OutputImportLibrary))
          (set!
            (array-ref profile.capabilities k).support
            (n.Supported (n.Implemented)))
          (set!
            (array-ref profile.capabilities k).helper-id
            "typelisp.msvc-runtime.v1")]
        [_ unit]))
    (for [i (iterator.range 0 4)]
      (set! (array-ref roots i) (clone.deep (array-ref roots-base i))))
    (set! (array-ref roots 4) (n.NativeRootBinding "work" "C:\\build\\work"))
    (set! (array-ref lroots 0) (n.LogicalRoot "work" (n.UnspecifiedContent)))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.DefinitionInput
        (n.NativePathRef
          "work"
          "api.def"
          (n.DefinitionFile)
          (n.ExactContent (digest 82)))))
    (builder.append-controls-with-section-gc!
      (&mut ev)
      (& profile)
      (& out-kind)
      (n.KeepAllSections)
      (builder.ProfileSectionGcOrigin)
      (& limits))
    (match (builder.finish
      ev
      (& profile)
      (n.MicrosoftImportLibrary)
      "imp"
      lroots
      (n.HermeticInputs)
      (& limits))
      [(builder.BuiltManifest m)
        (match (win.render
          (&
            (win.WindowsLinkRequest
              (n.NativeLinkSemanticInput m profile)
              roots
              (sealed-tool (win.MsvcLib) "C:\\vs\\bin\\x64\\lib.exe" 42)
              (freestanding-env)
              "C:\\build\\empty-cwd"
              "C:\\build\\out\\api.lib"
              ""
              ""
              (win.WindowsHostPaths))))
          [(win.WindowsRejected why)
            (test.assert-true false (plan.rejection-text (& why)))]
          [(win.WindowsPlanned step)
            (test.assert-true
              (argv-contains? (& step) "/DEF:C:\\build\\work\\api.def")
              "lib.exe /DEF")
            (test.assert-true
              (argv-contains? (& step) "/OUT:C:\\build\\out\\api.lib")
              "lib.exe /OUT")
            (test.assert-true
              (string.eq
                (& step.artifacts.implib-path)
                "C:\\build\\out\\api.lib")
              "implib inventory")
            (test.assert-true
              (string.eq (& step.artifacts.exp-path) "C:\\build\\out\\api.exp")
              "exp inventory")])]
      [(builder.BuildRejected why) (test.assert-true false why)]))
  ;; StaticArchive on a sealed C /MD profile seeds CRT .drectve policy and keeps allow-nodefaultlib-all false.
  (let
    [pair (imported-windows-profile (wt.FamilyMsvc) 0 0)]
    [profile : n.NativeToolchainProfile (tuple-ref pair 0)]
    [roots-base : (__tl_dyn-array n.NativeRootBinding) (tuple-ref pair 1)]
    [roots : (__tl_dyn-array n.NativeRootBinding)
      (__tl_make-array n.NativeRootBinding 5)]
    [lroots : (__tl_dyn-array n.LogicalRoot) (__tl_make-array n.LogicalRoot 1)]
    [ev : builder.NativeEventBuilder (builder.event-builder 32)]
    [origin : n.NativeLinkProvenance (n.CommandLineOrigin (cast 0 : u64))]
    [limits (lower.lower-limits)]
    [out-kind : n.NativeOutputKind (n.StaticArchive)]
    [outputs : (__tl_dyn-array n.NativeOutputKind)
      (__tl_make-array n.NativeOutputKind 1)]
    (set! (array-ref outputs 0) (n.StaticArchive))
    (set! profile.outputs outputs)
    (for [k (iterator.range 0 (array-length (& profile.capabilities)))]
      (match (& (array-ref profile.capabilities k).kind)
        [(n.OutputArchive)
          (set!
            (array-ref profile.capabilities k).support
            (n.Supported (n.Implemented)))
          (set!
            (array-ref profile.capabilities k).helper-id
            "typelisp.msvc-runtime.v1")]
        [_ unit]))
    (for [i (iterator.range 0 4)]
      (set! (array-ref roots i) (clone.deep (array-ref roots-base i))))
    (set! (array-ref roots 4) (n.NativeRootBinding "work" "C:\\build\\work"))
    (set! (array-ref lroots 0) (n.LogicalRoot "work" (n.UnspecifiedContent)))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "work"
          "c_md.obj"
          (n.ObjectFile)
          (n.ExactContent (digest 83)))))
    (builder.append-controls-with-section-gc!
      (&mut ev)
      (& profile)
      (& out-kind)
      (n.KeepAllSections)
      (builder.ProfileSectionGcOrigin)
      (& limits))
    (match (builder.finish
      ev
      (& profile)
      (n.StaticArchive)
      "c-ar"
      lroots
      (n.HermeticInputs)
      (& limits))
      [(builder.BuiltManifest m)
        (match (win.render
          (&
            (win.WindowsLinkRequest
              (n.NativeLinkSemanticInput m profile)
              roots
              (sealed-tool (win.MsvcLib) "C:\\vs\\bin\\x64\\lib.exe" 42)
              (freestanding-env)
              "C:\\build\\empty-cwd"
              "C:\\build\\out\\c_md.lib"
              ""
              ""
              (win.WindowsHostPaths))))
          [(win.WindowsRejected why)
            (test.assert-true false (plan.rejection-text (& why)))]
          [(win.WindowsPlanned step)
            (test.assert-true
              step.drectve.allow-directives
              "StaticArchive on sealed C profile enables .drectve admission")
            (test.assert-true
              (not step.drectve.allow-nodefaultlib-all)
              "allow-nodefaultlib-all defaults to false")
            (test.assert-true
              (> step.drectve.admitted-default-libs.len 0)
              "StaticArchive seeds CRT defaultlibs")
            (test.assert-true
              (> step.drectve.admitted-mismatch-count 0)
              "StaticArchive seeds CRT /FAILIFMISMATCH")])]
      [(builder.BuildRejected why) (test.assert-true false why)])))