;; Fake-tool sealed execution and COFF `.drectve` preflight conformance for
;; Windows external link plans (#7423). Uses this compiled binary itself as a
;; real host executable fake tool (ELF on Linux, PE on Windows) so
;; `toolchain_profile_revalidate`'s `HostExecutable` check, exact child
;; environment (#7547), exact argv (#7565), private empty working directory,
;; and COFF `.drectve` preflight all run end-to-end on both Linux and Windows.
(import native_link_lower as lower)
(import native_link_manifest_builder as builder)
(import native_link_manifest_profiles as profiles)
(import native_link_manifest_types as n)
(import toolchain_profile_windows_import_core as wi)
(import toolchain_profile_windows_import_types as wt)
(import external_link_plan as plan)
(import external_link_plan_windows as win)
(import external_link_plan_exec as exec)
(import stdlib.byte_buf)
(import stdlib.clone)
(import stdlib.crypto_sha256 as sha)
(import stdlib.env)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.process)
(import stdlib.string)
(import stdlib.str_cat)

(define failures : i64
  0)

(define (check! [ok : bool] [message : String]) : unit
  (unless ok (io.eprintln "FAIL: {}" message) (set! failures (+ failures 1))))

(define (host-path-mode) : win.WindowsPathMode
  (cfg windows (win.WindowsHostPaths) (win.PosixFakeToolHostPaths)))

(define (join-path [dir : (& d str)] [leaf : (& l str)]) : String
  (let
    [mode : win.WindowsPathMode (host-path-mode)]
    (win.join-host-path dir leaf (& mode))))

(define (write-bytes! [path : (& p str)] [data : (& d (__tl_dyn-array u8))]) : unit
  (io.write-file path (__tl_bytes-view data 0 (array-length data))))

(define (write-text! [path : (& p str)] [text : String]) : unit
  (let
    [buf : byte_buf.ByteBuf (byte_buf.from-string text)]
    (io.write-file path (byte_buf.as-bytes (& buf)))))

(define (sha256-of [data : (& d (__tl_dyn-array u8))]) : n.ContentIdentity
  (let
    [state : sha.Sha256State (sha.new)]
    [out : (Array u8 32) (make-array u8 32)]
    (match (sha.update!
      (&mut state)
      (__tl_bytes-view data 0 (array-length data)))
      [(sha.Sha256UpdateOk)
        (match (sha.finalize! (&mut state))
          [(sha.Sha256FinalizeOk digest)
            (set! out (sha.digest-bytes (& digest)))]
          [_ unit])]
      [_ unit])
    (n.ContentIdentity (cast 1 : u32) out)))

(define (put-u16! [buf : (&mut b (__tl_dyn-array u8))] [at : i64] [val : i64]) : unit
  (set! (array-ref buf at) (cast (bit-and val 255) : u8))
  (set! (array-ref buf (+ at 1)) (cast (bit-and (shr val 8) 255) : u8)))

(define (put-u32! [buf : (&mut b (__tl_dyn-array u8))] [at : i64] [val : i64]) : unit
  (set! (array-ref buf at) (cast (bit-and val 255) : u8))
  (set! (array-ref buf (+ at 1)) (cast (bit-and (shr val 8) 255) : u8))
  (set! (array-ref buf (+ at 2)) (cast (bit-and (shr val 16) 255) : u8))
  (set! (array-ref buf (+ at 3)) (cast (bit-and (shr val 24) 255) : u8)))

(define (put-name8!
  [buf : (&mut b (__tl_dyn-array u8))]
  [at : i64]
  [name : (& s str)]) : unit
  (for [i (iterator.range 0 (string.string-length name))]
    (when
      (< i 8)
      (set! (array-ref buf (+ at i)) (cast (string.string-ref name i) : u8)))))

;; Build a valid AMD64 COFF object with `.text` and an optional `.drectve` section.
(define (make-coff-object [drectve : (& s str)]) : (__tl_dyn-array u8)
  (let
    [has-drectve : bool (> (string.string-length drectve) 0)]
    [nsec : i64
      (if has-drectve
        2
        1)]
    [text-off : i64 (+ 20 (* nsec 40))]
    [drectve-off : i64 (+ text-off 4)]
    [drectve-len : i64 (string.string-length drectve)]
    [total : i64
      (if has-drectve
        (+ drectve-off drectve-len)
        (+ text-off 4))]
    [buf : (__tl_dyn-array u8) (__tl_make-array u8 total)]
    ;; COFF FileHeader: Machine = 0x8664 (AMD64)
    (put-u16! (&mut buf) 0 0x8664)
    (put-u16! (&mut buf) 2 nsec)
    ;; Section 1: .text
    (put-name8! (&mut buf) 20 ".text")
    (put-u32! (&mut buf) (+ 20 16) 4)
    (put-u32! (&mut buf) (+ 20 20) text-off)
    (put-u32! (&mut buf) (+ 20 36) 0x60000020)
    (set! (array-ref buf text-off) (cast 0xc3 : u8))
    (when
      has-drectve
      ;; Section 2: .drectve (IMAGE_SCN_LNK_INFO | IMAGE_SCN_LNK_REMOVE = 0xA00)
      (put-name8! (&mut buf) 60 ".drectve")
      (put-u32! (&mut buf) (+ 60 16) drectve-len)
      (put-u32! (&mut buf) (+ 60 20) drectve-off)
      (put-u32! (&mut buf) (+ 60 36) 0x00000a00)
      (for [i (iterator.range 0 drectve-len)]
        (set!
          (array-ref buf (+ drectve-off i))
          (cast (string.string-ref drectve i) : u8))))
    buf))

(define (make-archive-bytes) : (__tl_dyn-array u8)
  (let
    [buf : byte_buf.ByteBuf (byte_buf.from-string "!<arch>\n")]
    (byte_buf.to-array buf)))

;; When launched as a sealed fake tool (`FAKE_TOOL_CAPTURE` set in exact child
;; env), record cwd, ambient leak check, marker, and exact argv[1..].
(define (run-fake-tool-mode [capture-path : (& p str)]) : i64
  (let
    [ambient : (Array String 10)
      (array
        "PATH"
        "LIB"
        "LIBPATH"
        "INCLUDE"
        "LINK"
        "_LINK_"
        "SDKROOT"
        "TYPELISP_WINDOWS_LINK"
        "VCToolsInstallDir"
        "WindowsSdkDir")]
    [leaked : String ""]
    [cwd : String (fs.current-dir)]
    [out : String (str_cat.str-cat "cwd=" cwd "\n")]
    (for [i (iterator.range 0 10)]
      (match (env.get (& (array-ref ambient i)))
        [(EnvSomeString _)
          (set!
            leaked
            (str_cat.str-cat leaked (string.copy (& (array-ref ambient i))) ","))]
        [(EnvNoString) unit]))
    (set!
      out
      (str_cat.str-cat
        out
        (if (= (string.string-length (& leaked)) 0)
          "ambient=clean\n"
          (str_cat.str-cat "ambient=LEAKED:" leaked "\n"))))
    (set!
      out
      (str_cat.str-cat out "marker=" (env.var-value "FAKE_TOOL_MARKER") "\n"))
    (for [i (iterator.range 1 (io.arg-count))]
      (set! out (str_cat.str-cat out "arg=" (io.arg i) "\n")))
    (write-text! capture-path out)
    0))

(define (self-executable) : String
  (let
    [arg0 : String (io.arg 0)]
    [abs : String
      (if (fs.path-absolute? (& arg0))
        (fs.path-normalize (& arg0))
        (fs.path-normalize (& (fs.path-join (& (fs.current-dir)) (& arg0)))))]
    [mode : win.WindowsPathMode (host-path-mode)]
    (win.normalize-host-path (& abs) (& mode))))

(define (capture-env [capture-path : (& c str)] [marker : (& m str)]) : (__tl_dyn-array
    plan.ExternalEnvRow)
  (let
    [rows : (__tl_dyn-array plan.ExternalEnvRow)
      (__tl_make-array plan.ExternalEnvRow 2)]
    (set!
      (array-ref rows 0)
      (plan.ExternalEnvRow "FAKE_TOOL_CAPTURE" (string.copy capture-path)))
    (set!
      (array-ref rows 1)
      (plan.ExternalEnvRow "FAKE_TOOL_MARKER" (string.copy marker)))
    rows))

(define (read-text [path : (& p str)]) : String
  (match (io.try-read-file path)
    [(OkIoBytes contents) (byte_buf.to-string contents)]
    [(ErrIoBytes _) ""]))

(define (file-exists? [path : (& p str)]) : bool
  (match (io.try-file-exists? path)
    [(OkIoBool ok) ok]
    [(ErrIoBool _) false]))

(define (reset-file! [path : (& p str)]) : unit
  (match (fs.try-remove-file-if-exists path)
    [_ unit]))

(define (make-executable! [_path : (& p str)]) : unit
  (cfg
    windows
    unit
    (let
      [chmod-bin : String
        (if (file-exists? "/bin/chmod")
          "/bin/chmod"
          "/usr/bin/chmod")]
      (match (process.output
        (process.command
          chmod-bin
          (process.args-cons "+x" (process.args-single (string.copy _path)))))
        [_ unit]))))

(define (cleanup-dir! [path : (& p str)]) : unit
  (match (fs.try-read-dir path)
    [(OkIoStringVector entries)
      (for [i (iterator.range 0 entries.items.len)]
        (let
          [child : String
            (join-path path (& (array-ref entries.items.slots i)))]
          (match (fs.try-read-dir (& child))
            [(OkIoStringVector _) (cleanup-dir! (& child))]
            [(ErrIoStringVector _) (reset-file! (& child))])))]
    [(ErrIoStringVector _) unit])
  (match (fs.try-remove-dir-if-exists path)
    [_ unit]))

(define (make-empty-dir! [path : (& p str)]) : unit
  (match (fs.try-read-dir path)
    [(OkIoStringVector entries)
      (for [i (iterator.range 0 entries.items.len)]
        (let
          [child : String
            (join-path path (& (array-ref entries.items.slots i)))]
          (reset-file! (& child))))]
    [(ErrIoStringVector _) unit])
  (match (fs.try-mkdir-if-missing path)
    [_ unit]))

(define (build-freestanding-step
  [flavor : win.WindowsToolFlavor]
  [tool : (& t win.WindowsToolBinding)]
  [work-dir : (& w str)]
  [sdk-dir : (& s str)]
  [cwd-dir : (& c str)]
  [out-path : (& o str)]
  [obj-name : (& n str)]
  [obj-digest : n.ContentIdentity]
  [k32-digest : n.ContentIdentity]
  [nt-digest : n.ContentIdentity]
  [include-sym : (& inc str)]
  [debug? : bool]
  [capture-path : (& cap str)]
  [marker : (& m str)]) : win.WindowsExternalStep
  (let
    [profile : n.NativeToolchainProfile
      (win.freestanding-windows-profile (clone.deep flavor) debug?)]
    [ev : builder.NativeEventBuilder (builder.event-builder 64)]
    [origin : n.NativeLinkProvenance (n.CommandLineOrigin (cast 0 : u64))]
    [limits (lower.lower-limits)]
    [out-kind : n.NativeOutputKind (n.FreestandingStaticExecutable)]
    [lroots : (__tl_dyn-array n.LogicalRoot) (__tl_make-array n.LogicalRoot 2)]
    [roots : (__tl_dyn-array n.NativeRootBinding)
      (__tl_make-array n.NativeRootBinding 2)]
    (when
      (> (string.string-length include-sym) 0)
      (profiles.support! (&mut profile.capabilities) (n.Directives)))
    (set! (array-ref lroots 0) (n.LogicalRoot "work" (n.UnspecifiedContent)))
    (set! (array-ref lroots 1) (n.LogicalRoot "sdk" (n.UnspecifiedContent)))
    (set!
      (array-ref roots 0)
      (n.NativeRootBinding "work" (string.copy work-dir)))
    (set! (array-ref roots 1) (n.NativeRootBinding "sdk" (string.copy sdk-dir)))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "work"
          (string.copy obj-name)
          (n.ObjectFile)
          (n.ExactContent obj-digest))))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "sdk"
          "kernel32.lib"
          (n.ImportLibraryFile)
          (n.ExactContent k32-digest))))
    (builder.append!
      (&mut ev)
      (clone.deep origin)
      (n.FileInput
        (n.NativePathRef
          "sdk"
          "ntdll.lib"
          (n.ImportLibraryFile)
          (n.ExactContent nt-digest))))
    (when
      (> (string.string-length include-sym) 0)
      (builder.append!
        (&mut ev)
        (clone.deep origin)
        (n.Directive (n.IncludeDirective (string.copy include-sym)))))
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
    (match (builder.finish
      ev
      (& profile)
      (n.FreestandingStaticExecutable)
      "win-conformance"
      lroots
      (n.HermeticInputs)
      (& limits))
      [(builder.BuiltManifest m)
        (let
          [req : win.WindowsLinkRequest
            (win.WindowsLinkRequest
              (n.NativeLinkSemanticInput m profile)
              roots
              (clone.deep (deref tool))
              (capture-env capture-path marker)
              (string.copy cwd-dir)
              (string.copy out-path)
              (if debug?
                (join-path work-dir "app.pdb")
                "")
              ""
              (host-path-mode))]
          (match (win.render (& req))
            [(win.WindowsPlanned step) step]
            [(win.WindowsRejected why)
              (check! false (plan.rejection-text (& why)))
              (stdlib.string.tl_oob_abort)]))]
      [(builder.BuildRejected why)
        (check! false why)
        (stdlib.string.tl_oob_abort)])))

(define (run-verified-step!
  [step : (& s win.WindowsExternalStep)]
  [capture-path : (& c str)]
  [label : (& l str)]) : String
  (reset-file! capture-path)
  (match (exec.verify-windows step)
    [(exec.ExternalStale why)
      (check!
        false
        (str_cat.str-cat (string.copy label) " verify failed: " why))
      ""]
    [(exec.ExternalVerified)
      (match (process.output (exec.command-windows step))
        [(OkProcessOutput output)
          (check!
            (process.success? (& output))
            (str_cat.str-cat (string.copy label) " fake tool failed"))
          (read-text capture-path)]
        [(ErrProcessOutput err)
          (check!
            false
            (str_cat.str-cat
              (string.copy label)
              " spawn failed: "
              (process.error-message err)))
          ""])]))

(define (expect-verify-stale!
  [step : (& s win.WindowsExternalStep)]
  [capture-path : (& c str)]
  [needle : (& n str)]
  [label : (& l str)]) : unit
  (reset-file! capture-path)
  (match (exec.verify-windows step)
    [(exec.ExternalVerified)
      (check!
        false
        (str_cat.str-cat (string.copy label) " unexpectedly verified"))]
    [(exec.ExternalStale why)
      (check!
        (string.contains (& why) needle)
        (str_cat.str-cat
          (string.copy label)
          " expected '"
          (string.copy needle)
          "' in: "
          why))
      (check!
        (not (file-exists? capture-path))
        (str_cat.str-cat (string.copy label) " must not spawn tool"))]))

(define (test-sealed-c-drectve
  [self-exe : (& e str)]
  [work-dir : (& w str)]
  [sdk-dir : (& s str)]
  [cwd-dir : (& c str)]
  [capture-path : (& cap str)]) : unit
  (let
    [arch : (__tl_dyn-array u8) (make-archive-bytes)]
    [arch-sha : n.ContentIdentity (sha256-of (& arch))]
    [self-bytes : (__tl_dyn-array u8)
      (match (io.try-read-file self-exe)
        [(OkIoBytes b) (byte_buf.to-array b)]
        [(ErrIoBytes _) (__tl_make-array u8 0)])]
    [self-sha : n.ContentIdentity (sha256-of (& self-bytes))]
    [self-size : u64 (cast (array-length (& self-bytes)) : u64)]
    [roots : (__tl_dyn-array wt.WindowsImportRoot)
      (__tl_make-array wt.WindowsImportRoot 4)]
    [files : (__tl_dyn-array wt.WindowsImportFile)
      (__tl_make-array wt.WindowsImportFile 9)]
    [modes : (__tl_dyn-array wt.WindowsImportMode)
      (__tl_make-array wt.WindowsImportMode 4)]
    [bindings : (__tl_dyn-array n.NativeRootBinding)
      (__tl_make-array n.NativeRootBinding 4)]
    [obs : (__tl_dyn-array wt.WindowsFileObservation)
      (__tl_make-array wt.WindowsFileObservation 9)]
    [evidence : (__tl_dyn-array wt.WindowsDirectiveEvidence)
      (__tl_make-array wt.WindowsDirectiveEvidence 1)]
    [md-libs : (__tl_dyn-array String) (__tl_make-array String 2)]
    [md-mis : (__tl_dyn-array String) (__tl_make-array String 1)]
    [tool-dir : String (join-path work-dir "tools")]
    [vc-dir : String (join-path work-dir "vc")]
    [ucrt-dir : String (join-path work-dir "ucrt")]
    (make-empty-dir! (& tool-dir))
    (make-empty-dir! (& vc-dir))
    (make-empty-dir! (& ucrt-dir))
    (write-bytes! (& (join-path (& vc-dir) "msvcrt.lib")) (& arch))
    (write-bytes! (& (join-path (& vc-dir) "vcruntime.lib")) (& arch))
    (write-bytes! (& (join-path (& vc-dir) "libcmt.lib")) (& arch))
    (write-bytes! (& (join-path (& vc-dir) "libvcruntime.lib")) (& arch))
    (write-bytes! (& (join-path (& ucrt-dir) "ucrt.lib")) (& arch))
    (write-bytes! (& (join-path (& ucrt-dir) "libucrt.lib")) (& arch))
    (write-bytes! (& (join-path (& tool-dir) "link.exe")) (& self-bytes))
    (make-executable! (& (join-path (& tool-dir) "link.exe")))
    (write-bytes! (& (join-path (& tool-dir) "lib.exe")) (& self-bytes))
    (make-executable! (& (join-path (& tool-dir) "lib.exe")))
    (set! (array-ref roots 0) (wt.WindowsImportRoot "vc" (wt.VcLibRoot)))
    (set! (array-ref roots 1) (wt.WindowsImportRoot "ucrt" (wt.UcrtLibRoot)))
    (set! (array-ref roots 2) (wt.WindowsImportRoot "um" (wt.UmLibRoot)))
    (set! (array-ref roots 3) (wt.WindowsImportRoot "tools" (wt.ToolRoot)))
    (set!
      (array-ref bindings 0)
      (n.NativeRootBinding "vc" (string.copy (& vc-dir))))
    (set!
      (array-ref bindings 1)
      (n.NativeRootBinding "ucrt" (string.copy (& ucrt-dir))))
    (set!
      (array-ref bindings 2)
      (n.NativeRootBinding "um" (string.copy sdk-dir)))
    (set!
      (array-ref bindings 3)
      (n.NativeRootBinding "tools" (string.copy (& tool-dir))))
    (set!
      (array-ref files 0)
      (wt.WindowsImportFile
        "msvcrt"
        (wt.CrtStartupLib (wt.CrtMd))
        "vc"
        "msvcrt.lib"))
    (set!
      (array-ref files 1)
      (wt.WindowsImportFile
        "vcruntime"
        (wt.VcruntimeLib (wt.CrtMd))
        "vc"
        "vcruntime.lib"))
    (set!
      (array-ref files 2)
      (wt.WindowsImportFile "ucrt" (wt.UcrtLib (wt.CrtMd)) "ucrt" "ucrt.lib"))
    (set!
      (array-ref files 3)
      (wt.WindowsImportFile
        "libcmt"
        (wt.CrtStartupLib (wt.CrtMt))
        "vc"
        "libcmt.lib"))
    (set!
      (array-ref files 4)
      (wt.WindowsImportFile
        "libvcruntime"
        (wt.VcruntimeLib (wt.CrtMt))
        "vc"
        "libvcruntime.lib"))
    (set!
      (array-ref files 5)
      (wt.WindowsImportFile
        "libucrt"
        (wt.UcrtLib (wt.CrtMt))
        "ucrt"
        "libucrt.lib"))
    (set!
      (array-ref files 6)
      (wt.WindowsImportFile "kernel32" (wt.Kernel32Lib) "um" "kernel32.lib"))
    (set!
      (array-ref files 7)
      (wt.WindowsImportFile "linker" (wt.LinkerTool) "tools" "link.exe"))
    (set!
      (array-ref files 8)
      (wt.WindowsImportFile "archiver" (wt.ArchiverTool) "tools" "lib.exe"))
    (for [i (iterator.range 0 7)]
      (set!
        (array-ref obs i)
        (wt.WindowsFileObservation
          (string.copy (& (array-ref files i).root-id))
          (string.copy (& (array-ref files i).relative))
          true
          (cast (array-length (& arch)) : u64)
          (clone.deep arch-sha))))
    (set!
      (array-ref obs 7)
      (wt.WindowsFileObservation
        "tools"
        "link.exe"
        true
        self-size
        (clone.deep self-sha)))
    (set!
      (array-ref obs 8)
      (wt.WindowsFileObservation
        "tools"
        "lib.exe"
        true
        self-size
        (clone.deep self-sha)))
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
    (set! (array-ref md-libs 0) "MSVCRT")
    (set! (array-ref md-libs 1) "OLDNAMES")
    (set! (array-ref md-mis 0) "RuntimeLibrary=MD_DynamicRelease")
    (set!
      (array-ref evidence 0)
      (wt.WindowsDirectiveEvidence (wt.CrtMd) md-libs md-mis))
    (let
      [req : wt.WindowsImportRequest
        (wt.WindowsImportRequest
          wt.windows-import-schema-version
          "fake-vs"
          (cast 1 : u32)
          (wt.FamilyMsvc)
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
        [(wt.ErrWindowsImport err) (check! false err.detail)]
        [(wt.OkWindowsImport res)
          (match (& (array-ref res.profiles 0).status)
            [(wt.WindowsProfile profile _ _)
              ;; Write one valid /MD COFF object and one mismatched /MT COFF object.
              (let
                [ok-obj : (__tl_dyn-array u8)
                  (make-coff-object
                    "/DEFAULTLIB:\"MSVCRT\" /FAILIFMISMATCH:\"RuntimeLibrary=MD_DynamicRelease\"")]
                [bad-obj : (__tl_dyn-array u8)
                  (make-coff-object
                    "/DEFAULTLIB:\"LIBCMT\" /FAILIFMISMATCH:\"RuntimeLibrary=MT_StaticRelease\"")]
                [ok-path : String (join-path work-dir "c_md_ok.obj")]
                [bad-path : String (join-path work-dir "c_md_bad.obj")]
                [all-roots : (__tl_dyn-array n.NativeRootBinding)
                  (__tl_make-array n.NativeRootBinding 5)]
                [lroots : (__tl_dyn-array n.LogicalRoot)
                  (__tl_make-array n.LogicalRoot 1)]
                [limits (lower.lower-limits)]
                [out-kind : n.NativeOutputKind (n.StaticExecutable)]
                [origin : n.NativeLinkProvenance
                  (n.CommandLineOrigin (cast 0 : u64))]
                (write-bytes! (& ok-path) (& ok-obj))
                (write-bytes! (& bad-path) (& bad-obj))
                (for [i (iterator.range 0 4)]
                  (set!
                    (array-ref all-roots i)
                    (clone.deep (array-ref bound.roots i))))
                (set!
                  (array-ref all-roots 4)
                  (n.NativeRootBinding "work" (string.copy work-dir)))
                (set!
                  (array-ref lroots 0)
                  (n.LogicalRoot "work" (n.UnspecifiedContent)))
                ;; Case A: /MD object matches /MD profile -> verify passes and runs fake link.exe
                (let
                  [ev : builder.NativeEventBuilder (builder.event-builder 64)]
                  (builder.append!
                    (&mut ev)
                    (clone.deep origin)
                    (n.FileInput
                      (n.NativePathRef
                        "work"
                        "c_md_ok.obj"
                        (n.ObjectFile)
                        (n.ExactContent (sha256-of (& ok-obj))))))
                  (for [i (iterator.range 0 (array-length (& profile.inputs)))]
                    (let
                      [inp : (& profile n.ProfileInput)
                        (& (array-ref profile.inputs i))]
                      (for [f
                        (iterator.range 0 (array-length (& profile.files)))]
                        (when
                          (string.eq
                            (& (array-ref profile.files f).id)
                            (& inp.file-id))
                          (builder.append!
                            (&mut ev)
                            (clone.deep inp.provenance)
                            (n.ProfileFileInput
                              (clone.deep inp.position)
                              (clone.deep (array-ref profile.files f).path)
                              false))))))
                  (builder.append-controls-with-section-gc!
                    (&mut ev)
                    profile
                    (& out-kind)
                    (n.CollectUnusedSections)
                    (builder.ProfileSectionGcOrigin)
                    (& limits))
                  (match (builder.finish
                    ev
                    profile
                    (n.StaticExecutable)
                    "c-md-ok"
                    (clone.deep lroots)
                    (n.HermeticInputs)
                    (& limits))
                    [(builder.BuiltManifest m)
                      (match (win.render
                        (&
                          (win.WindowsLinkRequest
                            (n.NativeLinkSemanticInput
                              m
                              (clone.deep (deref profile)))
                            (clone.deep all-roots)
                            (win.WindowsToolBinding
                              (win.MsvcLink)
                              (join-path (& tool-dir) "link.exe")
                              (n.ExactContent (clone.deep self-sha)))
                            (capture-env capture-path "c-md-ok")
                            (string.copy cwd-dir)
                            (join-path work-dir "c_md_ok.exe")
                            ""
                            ""
                            (host-path-mode))))
                        [(win.WindowsRejected why)
                          (check! false (plan.rejection-text (& why)))]
                        [(win.WindowsPlanned step)
                          (let
                            [cap : String
                              (run-verified-step!
                                (& step)
                                capture-path
                                "sealed C /MD valid .drectve")]
                            (check!
                              (string.contains (& cap) "ambient=clean")
                              "C /MD child env is clean")
                            (check!
                              (string.contains
                                (& cap)
                                "arg=/ENTRY:mainCRTStartup")
                              "C /MD entry"))])]
                    [(builder.BuildRejected why) (check! false why)]))
                ;; Case B: /MT object on /MD profile -> rejected by .drectve preflight before spawn
                (let
                  [ev : builder.NativeEventBuilder (builder.event-builder 64)]
                  (builder.append!
                    (&mut ev)
                    (clone.deep origin)
                    (n.FileInput
                      (n.NativePathRef
                        "work"
                        "c_md_bad.obj"
                        (n.ObjectFile)
                        (n.ExactContent (sha256-of (& bad-obj))))))
                  (for [i (iterator.range 0 (array-length (& profile.inputs)))]
                    (let
                      [inp : (& profile n.ProfileInput)
                        (& (array-ref profile.inputs i))]
                      (for [f
                        (iterator.range 0 (array-length (& profile.files)))]
                        (when
                          (string.eq
                            (& (array-ref profile.files f).id)
                            (& inp.file-id))
                          (builder.append!
                            (&mut ev)
                            (clone.deep inp.provenance)
                            (n.ProfileFileInput
                              (clone.deep inp.position)
                              (clone.deep (array-ref profile.files f).path)
                              false))))))
                  (builder.append-controls-with-section-gc!
                    (&mut ev)
                    profile
                    (& out-kind)
                    (n.CollectUnusedSections)
                    (builder.ProfileSectionGcOrigin)
                    (& limits))
                  (match (builder.finish
                    ev
                    profile
                    (n.StaticExecutable)
                    "c-md-bad"
                    (clone.deep lroots)
                    (n.HermeticInputs)
                    (& limits))
                    [(builder.BuiltManifest m)
                      (match (win.render
                        (&
                          (win.WindowsLinkRequest
                            (n.NativeLinkSemanticInput
                              m
                              (clone.deep (deref profile)))
                            (clone.deep all-roots)
                            (win.WindowsToolBinding
                              (win.MsvcLink)
                              (join-path (& tool-dir) "link.exe")
                              (n.ExactContent (clone.deep self-sha)))
                            (capture-env capture-path "c-md-bad")
                            (string.copy cwd-dir)
                            (join-path work-dir "c_md_bad.exe")
                            ""
                            ""
                            (host-path-mode))))
                        [(win.WindowsRejected why)
                          (check! false (plan.rejection-text (& why)))]
                        [(win.WindowsPlanned step)
                          (expect-verify-stale!
                            (& step)
                            capture-path
                            "LIBCMT"
                            "C /MD rejects /MT .drectve")])]
                    [(builder.BuildRejected why) (check! false why)]))
                ;; Case C: /MD object carrying /DEFAULTLIB + /FAILIFMISMATCH alongside
                ;; manifest ObjectDirectiveOrigin /EXPORT and /INCLUDE passes preflight,
                ;; while swapped ObjectDirectiveOrigin order is still rejected.
                (let
                  [mixed-obj : (__tl_dyn-array u8)
                    (make-coff-object
                      "/DEFAULTLIB:\"MSVCRT\" /FAILIFMISMATCH:\"RuntimeLibrary=MD_DynamicRelease\" /EXPORT:api_fn /INCLUDE:kept_sym")]
                  [mixed-sha : n.ContentIdentity (sha256-of (& mixed-obj))]
                  [mixed-ref : n.NativePathRef
                    (n.NativePathRef
                      "work"
                      "c_md_mixed.obj"
                      (n.ObjectFile)
                      (n.ExactContent (clone.deep mixed-sha)))]
                  [exp-profile : n.NativeToolchainProfile
                    (clone.deep (deref profile))]
                  (write-bytes!
                    (& (join-path work-dir "c_md_mixed.obj"))
                    (& mixed-obj))
                  (for [k
                    (iterator.range
                      0
                      (array-length (& exp-profile.capabilities)))]
                    (match (& (array-ref exp-profile.capabilities k).kind)
                      [(n.Exports)
                        (set!
                          (array-ref exp-profile.capabilities k).support
                          (n.Supported (n.Implemented)))
                        (set!
                          (array-ref exp-profile.capabilities k).helper-id
                          "typelisp.msvc-runtime.v1")]
                      [_ unit]))
                  ;; C1: aligned ObjectDirectiveOrigin order succeeds.
                  (let
                    [ev : builder.NativeEventBuilder (builder.event-builder 64)]
                    (builder.append!
                      (&mut ev)
                      (clone.deep origin)
                      (n.FileInput (clone.deep mixed-ref)))
                    (builder.append!
                      (&mut ev)
                      (n.ObjectDirectiveOrigin
                        (clone.deep mixed-ref)
                        (cast 0 : u64))
                      (n.Export
                        (n.NativeExport
                          "api_fn"
                          ""
                          (cast 0 : u32)
                          false
                          (n.ExportDefault))))
                    (builder.append!
                      (&mut ev)
                      (n.ObjectDirectiveOrigin
                        (clone.deep mixed-ref)
                        (cast 1 : u64))
                      (n.Directive (n.IncludeDirective "kept_sym")))
                    (for [i
                      (iterator.range 0 (array-length (& exp-profile.inputs)))]
                      (let
                        [inp : (& exp-profile n.ProfileInput)
                          (& (array-ref exp-profile.inputs i))]
                        (for [f
                          (iterator.range
                            0
                            (array-length (& exp-profile.files)))]
                          (when
                            (string.eq
                              (& (array-ref exp-profile.files f).id)
                              (& inp.file-id))
                            (builder.append!
                              (&mut ev)
                              (clone.deep inp.provenance)
                              (n.ProfileFileInput
                                (clone.deep inp.position)
                                (clone.deep
                                  (array-ref exp-profile.files f).path)
                                false))))))
                    (builder.append-controls-with-section-gc!
                      (&mut ev)
                      (& exp-profile)
                      (& out-kind)
                      (n.CollectUnusedSections)
                      (builder.ProfileSectionGcOrigin)
                      (& limits))
                    (match (builder.finish
                      ev
                      (& exp-profile)
                      (n.StaticExecutable)
                      "c-md-mixed"
                      (clone.deep lroots)
                      (n.HermeticInputs)
                      (& limits))
                      [(builder.BuiltManifest m)
                        (match (win.render
                          (&
                            (win.WindowsLinkRequest
                              (n.NativeLinkSemanticInput
                                m
                                (clone.deep exp-profile))
                              (clone.deep all-roots)
                              (win.WindowsToolBinding
                                (win.MsvcLink)
                                (join-path (& tool-dir) "link.exe")
                                (n.ExactContent (clone.deep self-sha)))
                              (capture-env capture-path "c-md-mixed")
                              (string.copy cwd-dir)
                              (join-path work-dir "c_md_mixed.exe")
                              ""
                              ""
                              (host-path-mode))))
                          [(win.WindowsRejected why)
                            (check! false (plan.rejection-text (& why)))]
                          [(win.WindowsPlanned step)
                            (let
                              [cap : String
                                (run-verified-step!
                                  (& step)
                                  capture-path
                                  "C /MD mixed CRT + ObjectDirectiveOrigin")]
                              (check!
                                (string.contains (& cap) "arg=/EXPORT:api_fn")
                                "C /MD mixed /EXPORT rendered")
                              (check!
                                (string.contains
                                  (& cap)
                                  "arg=/INCLUDE:kept_sym")
                                "C /MD mixed /INCLUDE rendered"))])]
                      [(builder.BuildRejected why) (check! false why)]))
                  ;; C2: swapped ObjectDirectiveOrigin order is rejected.
                  (let
                    [ev : builder.NativeEventBuilder (builder.event-builder 64)]
                    (builder.append!
                      (&mut ev)
                      (clone.deep origin)
                      (n.FileInput (clone.deep mixed-ref)))
                    (builder.append!
                      (&mut ev)
                      (n.ObjectDirectiveOrigin
                        (clone.deep mixed-ref)
                        (cast 0 : u64))
                      (n.Directive (n.IncludeDirective "kept_sym")))
                    (builder.append!
                      (&mut ev)
                      (n.ObjectDirectiveOrigin
                        (clone.deep mixed-ref)
                        (cast 1 : u64))
                      (n.Export
                        (n.NativeExport
                          "api_fn"
                          ""
                          (cast 0 : u32)
                          false
                          (n.ExportDefault))))
                    (for [i
                      (iterator.range 0 (array-length (& exp-profile.inputs)))]
                      (let
                        [inp : (& exp-profile n.ProfileInput)
                          (& (array-ref exp-profile.inputs i))]
                        (for [f
                          (iterator.range
                            0
                            (array-length (& exp-profile.files)))]
                          (when
                            (string.eq
                              (& (array-ref exp-profile.files f).id)
                              (& inp.file-id))
                            (builder.append!
                              (&mut ev)
                              (clone.deep inp.provenance)
                              (n.ProfileFileInput
                                (clone.deep inp.position)
                                (clone.deep
                                  (array-ref exp-profile.files f).path)
                                false))))))
                    (builder.append-controls-with-section-gc!
                      (&mut ev)
                      (& exp-profile)
                      (& out-kind)
                      (n.CollectUnusedSections)
                      (builder.ProfileSectionGcOrigin)
                      (& limits))
                    (match (builder.finish
                      ev
                      (& exp-profile)
                      (n.StaticExecutable)
                      "c-md-mixed-bad-order"
                      (clone.deep lroots)
                      (n.HermeticInputs)
                      (& limits))
                      [(builder.BuiltManifest m)
                        (match (win.render
                          (&
                            (win.WindowsLinkRequest
                              (n.NativeLinkSemanticInput
                                m
                                (clone.deep exp-profile))
                              (clone.deep all-roots)
                              (win.WindowsToolBinding
                                (win.MsvcLink)
                                (join-path (& tool-dir) "link.exe")
                                (n.ExactContent (clone.deep self-sha)))
                              (capture-env capture-path "c-md-mixed-order")
                              (string.copy cwd-dir)
                              (join-path work-dir "c_md_mixed_bad.exe")
                              ""
                              ""
                              (host-path-mode))))
                          [(win.WindowsRejected why)
                            (check! false (plan.rejection-text (& why)))]
                          [(win.WindowsPlanned step)
                            (expect-verify-stale!
                              (& step)
                              capture-path
                              "disagrees with canonical manifest"
                              "swapped ObjectDirectiveOrigin rejected")])]
                      [(builder.BuildRejected why) (check! false why)])))
                ;; Case D: unadmitted /NODEFAULTLIB:foo is rejected; explicit
                ;; SuppressDefaultLibrary("foo") admits it.
                (let
                  [nd-obj : (__tl_dyn-array u8)
                    (make-coff-object
                      "/DEFAULTLIB:\"MSVCRT\" /FAILIFMISMATCH:\"RuntimeLibrary=MD_DynamicRelease\" /NODEFAULTLIB:foo")]
                  [nd-sha : n.ContentIdentity (sha256-of (& nd-obj))]
                  [nd-ref : n.NativePathRef
                    (n.NativePathRef
                      "work"
                      "c_md_nodeflib.obj"
                      (n.ObjectFile)
                      (n.ExactContent (clone.deep nd-sha)))]
                  (write-bytes!
                    (& (join-path work-dir "c_md_nodeflib.obj"))
                    (& nd-obj))
                  ;; D1: unadmitted /NODEFAULTLIB:foo -> rejected before spawn.
                  (let
                    [ev : builder.NativeEventBuilder (builder.event-builder 64)]
                    (builder.append!
                      (&mut ev)
                      (clone.deep origin)
                      (n.FileInput (clone.deep nd-ref)))
                    (for [i
                      (iterator.range 0 (array-length (& profile.inputs)))]
                      (let
                        [inp : (& profile n.ProfileInput)
                          (& (array-ref profile.inputs i))]
                        (for [f
                          (iterator.range 0 (array-length (& profile.files)))]
                          (when
                            (string.eq
                              (& (array-ref profile.files f).id)
                              (& inp.file-id))
                            (builder.append!
                              (&mut ev)
                              (clone.deep inp.provenance)
                              (n.ProfileFileInput
                                (clone.deep inp.position)
                                (clone.deep (array-ref profile.files f).path)
                                false))))))
                    (builder.append-controls-with-section-gc!
                      (&mut ev)
                      profile
                      (& out-kind)
                      (n.CollectUnusedSections)
                      (builder.ProfileSectionGcOrigin)
                      (& limits))
                    (match (builder.finish
                      ev
                      profile
                      (n.StaticExecutable)
                      "c-md-nd-reject"
                      (clone.deep lroots)
                      (n.HermeticInputs)
                      (& limits))
                      [(builder.BuiltManifest m)
                        (match (win.render
                          (&
                            (win.WindowsLinkRequest
                              (n.NativeLinkSemanticInput
                                m
                                (clone.deep (deref profile)))
                              (clone.deep all-roots)
                              (win.WindowsToolBinding
                                (win.MsvcLink)
                                (join-path (& tool-dir) "link.exe")
                                (n.ExactContent (clone.deep self-sha)))
                              (capture-env capture-path "c-md-nd-reject")
                              (string.copy cwd-dir)
                              (join-path work-dir "c_md_nd_bad.exe")
                              ""
                              ""
                              (host-path-mode))))
                          [(win.WindowsRejected why)
                            (check! false (plan.rejection-text (& why)))]
                          [(win.WindowsPlanned step)
                            (expect-verify-stale!
                              (& step)
                              capture-path
                              "foo"
                              "unadmitted /NODEFAULTLIB:foo rejected")])]
                      [(builder.BuildRejected why) (check! false why)]))
                  ;; D2: explicitly admitted /NODEFAULTLIB:foo -> verified and spawned.
                  (let
                    [ev : builder.NativeEventBuilder (builder.event-builder 64)]
                    (builder.append!
                      (&mut ev)
                      (clone.deep origin)
                      (n.FileInput (clone.deep nd-ref)))
                    (builder.append!
                      (&mut ev)
                      (n.ObjectDirectiveOrigin
                        (clone.deep nd-ref)
                        (cast 0 : u64))
                      (n.DefaultLibrary (n.SuppressDefaultLibrary) "foo"))
                    (for [i
                      (iterator.range 0 (array-length (& profile.inputs)))]
                      (let
                        [inp : (& profile n.ProfileInput)
                          (& (array-ref profile.inputs i))]
                        (for [f
                          (iterator.range 0 (array-length (& profile.files)))]
                          (when
                            (string.eq
                              (& (array-ref profile.files f).id)
                              (& inp.file-id))
                            (builder.append!
                              (&mut ev)
                              (clone.deep inp.provenance)
                              (n.ProfileFileInput
                                (clone.deep inp.position)
                                (clone.deep (array-ref profile.files f).path)
                                false))))))
                    (builder.append-controls-with-section-gc!
                      (&mut ev)
                      profile
                      (& out-kind)
                      (n.CollectUnusedSections)
                      (builder.ProfileSectionGcOrigin)
                      (& limits))
                    (match (builder.finish
                      ev
                      profile
                      (n.StaticExecutable)
                      "c-md-nd-ok"
                      (clone.deep lroots)
                      (n.HermeticInputs)
                      (& limits))
                      [(builder.BuiltManifest m)
                        (match (win.render
                          (&
                            (win.WindowsLinkRequest
                              (n.NativeLinkSemanticInput
                                m
                                (clone.deep (deref profile)))
                              (clone.deep all-roots)
                              (win.WindowsToolBinding
                                (win.MsvcLink)
                                (join-path (& tool-dir) "link.exe")
                                (n.ExactContent (clone.deep self-sha)))
                              (capture-env capture-path "c-md-nd-ok")
                              (string.copy cwd-dir)
                              (join-path work-dir "c_md_nd_ok.exe")
                              ""
                              ""
                              (host-path-mode))))
                          [(win.WindowsRejected why)
                            (check! false (plan.rejection-text (& why)))]
                          [(win.WindowsPlanned step)
                            (let
                              [cap : String
                                (run-verified-step!
                                  (& step)
                                  capture-path
                                  "admitted /NODEFAULTLIB:foo")]
                              (check!
                                (string.contains
                                  (& cap)
                                  "arg=/NODEFAULTLIB:foo")
                                "admitted /NODEFAULTLIB:foo passed"))])]
                      [(builder.BuildRejected why) (check! false why)])))
                ;; Case E: StaticArchive (MsvcLib and LlvmAr) with sealed C /MD profile
                ;; accepts /DEFAULTLIB:"MSVCRT" + /FAILIFMISMATCH, and rejects unknown directives.
                (let
                  [ar-profile : n.NativeToolchainProfile
                    (clone.deep (deref profile))]
                  [ar-outputs : (__tl_dyn-array n.NativeOutputKind)
                    (__tl_make-array n.NativeOutputKind 1)]
                  [ar-kind : n.NativeOutputKind (n.StaticArchive)]
                  [bad-ar-obj : (__tl_dyn-array u8)
                    (make-coff-object "/DEFAULTLIB:\"MSVCRT\" /OUT:hijack.exe")]
                  (write-bytes!
                    (& (join-path work-dir "c_md_ar_bad.obj"))
                    (& bad-ar-obj))
                  (set! (array-ref ar-outputs 0) (n.StaticArchive))
                  (set! ar-profile.outputs ar-outputs)
                  (for [k
                    (iterator.range
                      0
                      (array-length (& ar-profile.capabilities)))]
                    (match (& (array-ref ar-profile.capabilities k).kind)
                      [(n.OutputArchive)
                        (set!
                          (array-ref ar-profile.capabilities k).support
                          (n.Supported (n.Implemented)))
                        (set!
                          (array-ref ar-profile.capabilities k).helper-id
                          "typelisp.msvc-runtime.v1")]
                      [_ unit]))
                  ;; E1: MsvcLib accepts valid /MD COFF object.
                  (let
                    [ev : builder.NativeEventBuilder (builder.event-builder 32)]
                    (builder.append!
                      (&mut ev)
                      (clone.deep origin)
                      (n.FileInput
                        (n.NativePathRef
                          "work"
                          "c_md_ok.obj"
                          (n.ObjectFile)
                          (n.ExactContent (sha256-of (& ok-obj))))))
                    (builder.append-controls-with-section-gc!
                      (&mut ev)
                      (& ar-profile)
                      (& ar-kind)
                      (n.KeepAllSections)
                      (builder.ProfileSectionGcOrigin)
                      (& limits))
                    (match (builder.finish
                      ev
                      (& ar-profile)
                      (n.StaticArchive)
                      "c-md-ar-ok"
                      (clone.deep lroots)
                      (n.HermeticInputs)
                      (& limits))
                      [(builder.BuiltManifest m)
                        (match (win.render
                          (&
                            (win.WindowsLinkRequest
                              (n.NativeLinkSemanticInput
                                m
                                (clone.deep ar-profile))
                              (clone.deep all-roots)
                              (win.WindowsToolBinding
                                (win.MsvcLib)
                                (join-path (& tool-dir) "lib.exe")
                                (n.ExactContent (clone.deep self-sha)))
                              (capture-env capture-path "c-md-ar-msvc")
                              (string.copy cwd-dir)
                              (join-path work-dir "c_md.lib")
                              ""
                              ""
                              (host-path-mode))))
                          [(win.WindowsRejected why)
                            (check! false (plan.rejection-text (& why)))]
                          [(win.WindowsPlanned step)
                            (let
                              [cap : String
                                (run-verified-step!
                                  (& step)
                                  capture-path
                                  "C /MD MsvcLib accepts /DEFAULTLIB + /FAILIFMISMATCH")]
                              (check!
                                (string.contains (& cap) "arg=/MACHINE:X64")
                                "C /MD MsvcLib /MACHINE:X64")
                              (check!
                                (string.contains (& cap) "arg=/Brepro")
                                "C /MD MsvcLib /Brepro"))])]
                      [(builder.BuildRejected why) (check! false why)]))
                  ;; E2: MsvcLib rejects COFF object carrying unknown directive.
                  (let
                    [ev : builder.NativeEventBuilder (builder.event-builder 32)]
                    (builder.append!
                      (&mut ev)
                      (clone.deep origin)
                      (n.FileInput
                        (n.NativePathRef
                          "work"
                          "c_md_ar_bad.obj"
                          (n.ObjectFile)
                          (n.ExactContent (sha256-of (& bad-ar-obj))))))
                    (builder.append-controls-with-section-gc!
                      (&mut ev)
                      (& ar-profile)
                      (& ar-kind)
                      (n.KeepAllSections)
                      (builder.ProfileSectionGcOrigin)
                      (& limits))
                    (match (builder.finish
                      ev
                      (& ar-profile)
                      (n.StaticArchive)
                      "c-md-ar-bad"
                      (clone.deep lroots)
                      (n.HermeticInputs)
                      (& limits))
                      [(builder.BuiltManifest m)
                        (match (win.render
                          (&
                            (win.WindowsLinkRequest
                              (n.NativeLinkSemanticInput
                                m
                                (clone.deep ar-profile))
                              (clone.deep all-roots)
                              (win.WindowsToolBinding
                                (win.MsvcLib)
                                (join-path (& tool-dir) "lib.exe")
                                (n.ExactContent (clone.deep self-sha)))
                              (capture-env capture-path "c-md-ar-bad")
                              (string.copy cwd-dir)
                              (join-path work-dir "c_md_bad.lib")
                              ""
                              ""
                              (host-path-mode))))
                          [(win.WindowsRejected why)
                            (check! false (plan.rejection-text (& why)))]
                          [(win.WindowsPlanned step)
                            (expect-verify-stale!
                              (& step)
                              capture-path
                              ".drectve"
                              "C /MD MsvcLib rejects unknown directive")])]
                      [(builder.BuildRejected why) (check! false why)]))
                  ;; E3: LlvmAr with sealed C /MD profile accepts valid /MD COFF object
                  ;; and rejects unknown directive.
                  (let
                    [llvm-ar-profile : n.NativeToolchainProfile
                      (clone.deep ar-profile)]
                    [llvm-ar-path : String
                      (join-path (& tool-dir) "llvm-ar.exe")]
                    (write-bytes! (& llvm-ar-path) (& self-bytes))
                    (make-executable! (& llvm-ar-path))
                    (for [k
                      (iterator.range
                        0
                        (array-length (& llvm-ar-profile.runtime-identities)))]
                      (when
                        (string.eq
                          (& (array-ref llvm-ar-profile.runtime-identities k))
                          (& n.windows-tool-msvc-lib-contract))
                        (set!
                          (array-ref llvm-ar-profile.runtime-identities k)
                          (string.copy (& n.windows-tool-llvm-ar-contract)))))
                    (for [k
                      (iterator.range
                        0
                        (array-length (& llvm-ar-profile.tools)))]
                      (match (& (array-ref llvm-ar-profile.tools k).role)
                        [(n.ArchiverRole)
                          (set!
                            (array-ref llvm-ar-profile.tools k).relative
                            "llvm-ar.exe")]
                        [_ unit]))
                    (let
                      [ev : builder.NativeEventBuilder
                        (builder.event-builder 32)]
                      (builder.append!
                        (&mut ev)
                        (clone.deep origin)
                        (n.FileInput
                          (n.NativePathRef
                            "work"
                            "c_md_ok.obj"
                            (n.ObjectFile)
                            (n.ExactContent (sha256-of (& ok-obj))))))
                      (builder.append-controls-with-section-gc!
                        (&mut ev)
                        (& llvm-ar-profile)
                        (& ar-kind)
                        (n.KeepAllSections)
                        (builder.ProfileSectionGcOrigin)
                        (& limits))
                      (match (builder.finish
                        ev
                        (& llvm-ar-profile)
                        (n.StaticArchive)
                        "c-md-llvmar-ok"
                        (clone.deep lroots)
                        (n.HermeticInputs)
                        (& limits))
                        [(builder.BuiltManifest m)
                          (match (win.render
                            (&
                              (win.WindowsLinkRequest
                                (n.NativeLinkSemanticInput
                                  m
                                  (clone.deep llvm-ar-profile))
                                (clone.deep all-roots)
                                (win.WindowsToolBinding
                                  (win.LlvmAr)
                                  (string.copy (& llvm-ar-path))
                                  (n.ExactContent (clone.deep self-sha)))
                                (capture-env capture-path "c-md-llvmar-ok")
                                (string.copy cwd-dir)
                                (join-path work-dir "c_md_llvm.lib")
                                ""
                                ""
                                (host-path-mode))))
                            [(win.WindowsRejected why)
                              (check! false (plan.rejection-text (& why)))]
                            [(win.WindowsPlanned step)
                              (let
                                [cap : String
                                  (run-verified-step!
                                    (& step)
                                    capture-path
                                    "C /MD LlvmAr accepts /DEFAULTLIB + /FAILIFMISMATCH")]
                                (check!
                                  (string.contains (& cap) "arg=--format=coff")
                                  "C /MD LlvmAr --format=coff")
                                (check!
                                  (string.contains (& cap) "arg=rcsD")
                                  "C /MD LlvmAr rcsD"))])]
                        [(builder.BuildRejected why) (check! false why)]))
                    (let
                      [ev : builder.NativeEventBuilder
                        (builder.event-builder 32)]
                      (builder.append!
                        (&mut ev)
                        (clone.deep origin)
                        (n.FileInput
                          (n.NativePathRef
                            "work"
                            "c_md_ar_bad.obj"
                            (n.ObjectFile)
                            (n.ExactContent (sha256-of (& bad-ar-obj))))))
                      (builder.append-controls-with-section-gc!
                        (&mut ev)
                        (& llvm-ar-profile)
                        (& ar-kind)
                        (n.KeepAllSections)
                        (builder.ProfileSectionGcOrigin)
                        (& limits))
                      (match (builder.finish
                        ev
                        (& llvm-ar-profile)
                        (n.StaticArchive)
                        "c-md-llvmar-bad"
                        lroots
                        (n.HermeticInputs)
                        (& limits))
                        [(builder.BuiltManifest m)
                          (match (win.render
                            (&
                              (win.WindowsLinkRequest
                                (n.NativeLinkSemanticInput m llvm-ar-profile)
                                all-roots
                                (win.WindowsToolBinding
                                  (win.LlvmAr)
                                  llvm-ar-path
                                  (n.ExactContent (clone.deep self-sha)))
                                (capture-env capture-path "c-md-llvmar-bad")
                                (string.copy cwd-dir)
                                (join-path work-dir "c_md_llvm_bad.lib")
                                ""
                                ""
                                (host-path-mode))))
                            [(win.WindowsRejected why)
                              (check! false (plan.rejection-text (& why)))]
                            [(win.WindowsPlanned step)
                              (expect-verify-stale!
                                (& step)
                                capture-path
                                ".drectve"
                                "C /MD LlvmAr rejects unknown directive")])]
                        [(builder.BuildRejected why) (check! false why)])))))
              unit]
            [_ (check! false "expected MD console profile")])]))))

(define (main) : i64
  (let
    [capture-env-val : String (env.var-value "FAKE_TOOL_CAPTURE")]
    (when
      (> (string.string-length (& capture-env-val)) 0)
      (return (run-fake-tool-mode (& capture-env-val)))))
  ;; Poison parent process environment to prove child receives ZERO ambient vars.
  (let
    [_p1 : bool (env.set! "LIB" "C:\\poison\\lib")]
    [_p2 : bool (env.set! "LINK" "/OUT:poison.exe")]
    [_p3 : bool (env.set! "_LINK_" "/FORCE")]
    [_p4 : bool (env.set! "INCLUDE" "C:\\poison\\include")]
    [_p5 : bool (env.set! "TYPELISP_WINDOWS_LINK" "C:\\poison\\link.exe")]
    [self-exe : String (self-executable)]
    [base : String
      (match (fs.try-create-temp-dir "win-ext-plan")
        [(OkIoString dir) dir]
        [(ErrIoString err)
          (check! false (io.error-message err))
          ""])]
    [mode : win.WindowsPathMode (host-path-mode)]
    [norm-base : String (win.normalize-host-path (& base) (& mode))]
    [work-dir : String (join-path (& norm-base) "work")]
    [sdk-dir : String (join-path (& norm-base) "sdk")]
    [cwd-dir : String (join-path (& norm-base) "empty-cwd")]
    [capture-path : String (join-path (& norm-base) "capture.out")]
    (make-empty-dir! (& work-dir))
    (make-empty-dir! (& sdk-dir))
    (make-empty-dir! (& cwd-dir))
    (let
      [clean-obj : (__tl_dyn-array u8) (make-coff-object "")]
      [inc-obj : (__tl_dyn-array u8) (make-coff-object "/INCLUDE:kept_sym")]
      [bad-deflib-obj : (__tl_dyn-array u8)
        (make-coff-object "/DEFAULTLIB:libcmt")]
      [bad-nodeflib-obj : (__tl_dyn-array u8)
        (make-coff-object "/NODEFAULTLIB:foo")]
      [bad-out-obj : (__tl_dyn-array u8) (make-coff-object "/OUT:hijack.exe")]
      [bad-rsp-obj : (__tl_dyn-array u8) (make-coff-object "@evil.rsp")]
      [bad-delay-obj : (__tl_dyn-array u8)
        (make-coff-object "/DELAYLOAD:evil.dll")]
      [arch : (__tl_dyn-array u8) (make-archive-bytes)]
      [k32-sha : n.ContentIdentity (sha256-of (& arch))]
      [nt-sha : n.ContentIdentity (sha256-of (& arch))]
      [clean-sha : n.ContentIdentity (sha256-of (& clean-obj))]
      [inc-sha : n.ContentIdentity (sha256-of (& inc-obj))]
      (write-bytes! (& (join-path (& work-dir) "main.obj")) (& clean-obj))
      (write-bytes! (& (join-path (& work-dir) "inc.obj")) (& inc-obj))
      (write-bytes!
        (& (join-path (& work-dir) "bad_deflib.obj"))
        (& bad-deflib-obj))
      (write-bytes!
        (& (join-path (& work-dir) "bad_nodeflib.obj"))
        (& bad-nodeflib-obj))
      (write-bytes! (& (join-path (& work-dir) "bad_out.obj")) (& bad-out-obj))
      (write-bytes! (& (join-path (& work-dir) "bad_rsp.obj")) (& bad-rsp-obj))
      (write-bytes!
        (& (join-path (& work-dir) "bad_delay.obj"))
        (& bad-delay-obj))
      (write-text! (& (join-path (& work-dir) "start.s")) ".text\nret\n")
      (write-bytes! (& (join-path (& sdk-dir) "kernel32.lib")) (& arch))
      (write-bytes! (& (join-path (& sdk-dir) "ntdll.lib")) (& arch))
      (let
        [msvc-link : win.WindowsToolBinding
          (match (exec.admit-windows-tool
            (win.MsvcLink)
            (& self-exe)
            (host-path-mode))
            [(exec.WindowsExternalAdmitted b) b]
            [(exec.WindowsExternalAdmitFailed why)
              (check! false why)
              (stdlib.string.tl_oob_abort)])]
        [lld-link : win.WindowsToolBinding
          (match (exec.admit-windows-tool
            (win.LldLink)
            (& self-exe)
            (host-path-mode))
            [(exec.WindowsExternalAdmitted b) b]
            [(exec.WindowsExternalAdmitFailed why)
              (check! false why)
              (stdlib.string.tl_oob_abort)])]
        [msvc-lib : win.WindowsToolBinding
          (match (exec.admit-windows-tool
            (win.MsvcLib)
            (& self-exe)
            (host-path-mode))
            [(exec.WindowsExternalAdmitted b) b]
            [(exec.WindowsExternalAdmitFailed why)
              (check! false why)
              (stdlib.string.tl_oob_abort)])]
        [llvm-ar : win.WindowsToolBinding
          (match (exec.admit-windows-tool
            (win.LlvmAr)
            (& self-exe)
            (host-path-mode))
            [(exec.WindowsExternalAdmitted b) b]
            [(exec.WindowsExternalAdmitFailed why)
              (check! false why)
              (stdlib.string.tl_oob_abort)])]
        [clang-asm : win.WindowsToolBinding
          (match (exec.admit-windows-tool
            (win.ClangGnuAsm)
            (& self-exe)
            (host-path-mode))
            [(exec.WindowsExternalAdmitted b) b]
            [(exec.WindowsExternalAdmitFailed why)
              (check! false why)
              (stdlib.string.tl_oob_abort)])]
        ;; 1. Freestanding MsvcLink runs cleanly with exact env, argv, and private empty cwd.
        (let
          [step : win.WindowsExternalStep
            (build-freestanding-step
              (win.MsvcLink)
              (& msvc-link)
              (& work-dir)
              (& sdk-dir)
              (& cwd-dir)
              (& (join-path (& work-dir) "app.exe"))
              "main.obj"
              (clone.deep clean-sha)
              (clone.deep k32-sha)
              (clone.deep nt-sha)
              ""
              false
              (& capture-path)
              "msvc-freestanding")]
          [cap : String
            (run-verified-step! (& step) (& capture-path) "msvc-freestanding")]
          (check!
            (string.contains (& cap) "ambient=clean")
            "no ambient env leaked to child")
          (check!
            (string.contains (& cap) "marker=msvc-freestanding")
            "explicit non-ambient env preserved")
          (check! (string.contains (& cap) "arg=/NOLOGO") "captured /NOLOGO")
          (check!
            (string.contains (& cap) "arg=/MACHINE:X64")
            "captured /MACHINE:X64")
          (check!
            (string.contains (& cap) "arg=/INCREMENTAL:NO")
            "captured /INCREMENTAL:NO")
          (check! (string.contains (& cap) "arg=/Brepro") "captured /Brepro")
          (check!
            (string.contains (& cap) "arg=/NODEFAULTLIB")
            "captured /NODEFAULTLIB")
          (check!
            (string.contains (& cap) "arg=/ENTRY:_tl_start")
            "captured /ENTRY:_tl_start")
          (check!
            (string.contains (& cap) "arg=/SUBSYSTEM:CONSOLE")
            "captured /SUBSYSTEM:CONSOLE")
          (check!
            (string.contains (& cap) "arg=/DYNAMICBASE:NO")
            "captured /DYNAMICBASE:NO")
          (check!
            (string.contains (& cap) "arg=/STACK:268435456,4096")
            "captured 256 MiB stack")
          (check!
            (not (string.contains (& cap) "arg=kernel32.lib\n"))
            "never passes bare kernel32.lib")
          ;; 2. Non-empty cwd rejected before spawn.
          (write-text! (& (join-path (& cwd-dir) "stray.tmp")) "x")
          (expect-verify-stale!
            (& step)
            (& capture-path)
            "not empty"
            "non-empty cwd rejected")
          (reset-file! (& (join-path (& cwd-dir) "stray.tmp"))))
        ;; 3. LldLink with CodeView debug + logical /PDBALTPATH.
        (let
          [step : win.WindowsExternalStep
            (build-freestanding-step
              (win.LldLink)
              (& lld-link)
              (& work-dir)
              (& sdk-dir)
              (& cwd-dir)
              (& (join-path (& work-dir) "dbg.exe"))
              "main.obj"
              (clone.deep clean-sha)
              (clone.deep k32-sha)
              (clone.deep nt-sha)
              ""
              true
              (& capture-path)
              "lld-debug")]
          [cap : String
            (run-verified-step! (& step) (& capture-path) "lld-debug")]
          (check!
            (string.contains (& cap) "ambient=clean")
            "lld-debug ambient clean")
          (check! (string.contains (& cap) "arg=/DEBUG") "lld-debug /DEBUG")
          (check!
            (string.contains (& cap) "arg=/PDBALTPATH:app.pdb")
            "lld-debug /PDBALTPATH"))
        ;; 4. .drectve preflight: unadmitted directives rejected before spawn; admitted /INCLUDE passes.
        (let
          [s-deflib
            (build-freestanding-step
              (win.MsvcLink)
              (& msvc-link)
              (& work-dir)
              (& sdk-dir)
              (& cwd-dir)
              (& (join-path (& work-dir) "x.exe"))
              "bad_deflib.obj"
              (sha256-of (& bad-deflib-obj))
              (clone.deep k32-sha)
              (clone.deep nt-sha)
              ""
              false
              (& capture-path)
              "bad")]
          [s-nodeflib
            (build-freestanding-step
              (win.MsvcLink)
              (& msvc-link)
              (& work-dir)
              (& sdk-dir)
              (& cwd-dir)
              (& (join-path (& work-dir) "x.exe"))
              "bad_nodeflib.obj"
              (sha256-of (& bad-nodeflib-obj))
              (clone.deep k32-sha)
              (clone.deep nt-sha)
              ""
              false
              (& capture-path)
              "bad")]
          [s-out
            (build-freestanding-step
              (win.MsvcLink)
              (& msvc-link)
              (& work-dir)
              (& sdk-dir)
              (& cwd-dir)
              (& (join-path (& work-dir) "x.exe"))
              "bad_out.obj"
              (sha256-of (& bad-out-obj))
              (clone.deep k32-sha)
              (clone.deep nt-sha)
              ""
              false
              (& capture-path)
              "bad")]
          [s-rsp
            (build-freestanding-step
              (win.MsvcLink)
              (& msvc-link)
              (& work-dir)
              (& sdk-dir)
              (& cwd-dir)
              (& (join-path (& work-dir) "x.exe"))
              "bad_rsp.obj"
              (sha256-of (& bad-rsp-obj))
              (clone.deep k32-sha)
              (clone.deep nt-sha)
              ""
              false
              (& capture-path)
              "bad")]
          [s-delay
            (build-freestanding-step
              (win.MsvcLink)
              (& msvc-link)
              (& work-dir)
              (& sdk-dir)
              (& cwd-dir)
              (& (join-path (& work-dir) "x.exe"))
              "bad_delay.obj"
              (sha256-of (& bad-delay-obj))
              (clone.deep k32-sha)
              (clone.deep nt-sha)
              ""
              false
              (& capture-path)
              "bad")]
          [s-inc-unadmitted
            (build-freestanding-step
              (win.MsvcLink)
              (& msvc-link)
              (& work-dir)
              (& sdk-dir)
              (& cwd-dir)
              (& (join-path (& work-dir) "x.exe"))
              "inc.obj"
              (clone.deep inc-sha)
              (clone.deep k32-sha)
              (clone.deep nt-sha)
              ""
              false
              (& capture-path)
              "bad")]
          [s-inc-ok
            (build-freestanding-step
              (win.MsvcLink)
              (& msvc-link)
              (& work-dir)
              (& sdk-dir)
              (& cwd-dir)
              (& (join-path (& work-dir) "x.exe"))
              "inc.obj"
              (clone.deep inc-sha)
              (clone.deep k32-sha)
              (clone.deep nt-sha)
              "kept_sym"
              false
              (& capture-path)
              "inc-ok")]
          (expect-verify-stale!
            (& s-deflib)
            (& capture-path)
            "libcmt"
            "rejects freestanding /DEFAULTLIB:libcmt")
          (expect-verify-stale!
            (& s-nodeflib)
            (& capture-path)
            "foo"
            "rejects unadmitted freestanding /NODEFAULTLIB:foo")
          (expect-verify-stale!
            (& s-out)
            (& capture-path)
            ".drectve"
            "rejects unknown /OUT in .drectve")
          (expect-verify-stale!
            (& s-rsp)
            (& capture-path)
            ".drectve"
            "rejects @response in .drectve")
          (expect-verify-stale!
            (& s-delay)
            (& capture-path)
            "DELAYLOAD"
            "rejects /DELAYLOAD in .drectve")
          (expect-verify-stale!
            (& s-inc-unadmitted)
            (& capture-path)
            "kept_sym"
            "rejects unadmitted /INCLUDE in .drectve")
          (let
            [cap : String
              (run-verified-step!
                (& s-inc-ok)
                (& capture-path)
                "admitted /INCLUDE")]
            (check!
              (string.contains (& cap) "arg=/INCLUDE:kept_sym")
              "admitted /INCLUDE passed preflight")))
        ;; 5. Sealed C /MD profile .drectve admission & mismatch rejection.
        (test-sealed-c-drectve
          (& self-exe)
          (& work-dir)
          (& sdk-dir)
          (& cwd-dir)
          (& capture-path))
        ;; 6. MsvcLib, LlvmAr, and ClangGnuAsm sealed execution.
        (let
          [lroots : (__tl_dyn-array n.LogicalRoot)
            (__tl_make-array n.LogicalRoot 1)]
          [roots : (__tl_dyn-array n.NativeRootBinding)
            (__tl_make-array n.NativeRootBinding 1)]
          [limits (lower.lower-limits)]
          [origin : n.NativeLinkProvenance (n.CommandLineOrigin (cast 0 : u64))]
          [out-kind : n.NativeOutputKind (n.StaticArchive)]
          (set!
            (array-ref lroots 0)
            (n.LogicalRoot "work" (n.UnspecifiedContent)))
          (set!
            (array-ref roots 0)
            (n.NativeRootBinding "work" (string.copy (& work-dir))))
          ;; MsvcLib
          (let
            [p-lib (win.freestanding-windows-profile (win.MsvcLib) false)]
            [ev (builder.event-builder 32)]
            (builder.append!
              (&mut ev)
              (clone.deep origin)
              (n.FileInput
                (n.NativePathRef
                  "work"
                  "main.obj"
                  (n.ObjectFile)
                  (n.ExactContent (clone.deep clean-sha)))))
            (builder.append-controls-with-section-gc!
              (&mut ev)
              (& p-lib)
              (& out-kind)
              (n.KeepAllSections)
              (builder.ProfileSectionGcOrigin)
              (& limits))
            (match (builder.finish
              ev
              (& p-lib)
              (n.StaticArchive)
              "ar"
              (clone.deep lroots)
              (n.HermeticInputs)
              (& limits))
              [(builder.BuiltManifest m)
                (match (win.render
                  (&
                    (win.WindowsLinkRequest
                      (n.NativeLinkSemanticInput m p-lib)
                      (clone.deep roots)
                      msvc-lib
                      (capture-env (& capture-path) "msvc-lib")
                      (string.copy (& cwd-dir))
                      (join-path (& work-dir) "a.lib")
                      ""
                      ""
                      (host-path-mode))))
                  [(win.WindowsPlanned step)
                    (let
                      [cap
                        (run-verified-step!
                          (& step)
                          (& capture-path)
                          "msvc-lib")]
                      (check!
                        (string.contains (& cap) "ambient=clean")
                        "msvc-lib ambient clean")
                      (check!
                        (string.contains (& cap) "arg=/MACHINE:X64")
                        "msvc-lib /MACHINE:X64")
                      (check!
                        (string.contains (& cap) "arg=/Brepro")
                        "msvc-lib /Brepro"))]
                  [(win.WindowsRejected why)
                    (check! false (plan.rejection-text (& why)))])]
              [(builder.BuildRejected why) (check! false why)]))
          ;; LlvmAr
          (let
            [p-ar (win.freestanding-windows-profile (win.LlvmAr) false)]
            [ev (builder.event-builder 32)]
            (builder.append!
              (&mut ev)
              (clone.deep origin)
              (n.FileInput
                (n.NativePathRef
                  "work"
                  "main.obj"
                  (n.ObjectFile)
                  (n.ExactContent (clone.deep clean-sha)))))
            (builder.append-controls-with-section-gc!
              (&mut ev)
              (& p-ar)
              (& out-kind)
              (n.KeepAllSections)
              (builder.ProfileSectionGcOrigin)
              (& limits))
            (match (builder.finish
              ev
              (& p-ar)
              (n.StaticArchive)
              "ar"
              lroots
              (n.HermeticInputs)
              (& limits))
              [(builder.BuiltManifest m)
                (match (win.render
                  (&
                    (win.WindowsLinkRequest
                      (n.NativeLinkSemanticInput m p-ar)
                      (clone.deep roots)
                      llvm-ar
                      (capture-env (& capture-path) "llvm-ar")
                      (string.copy (& cwd-dir))
                      (join-path (& work-dir) "b.lib")
                      ""
                      ""
                      (host-path-mode))))
                  [(win.WindowsPlanned step)
                    (let
                      [cap
                        (run-verified-step! (& step) (& capture-path) "llvm-ar")]
                      (check!
                        (string.contains (& cap) "ambient=clean")
                        "llvm-ar ambient clean")
                      (check!
                        (string.contains (& cap) "arg=--format=coff")
                        "llvm-ar --format=coff")
                      (check!
                        (string.contains (& cap) "arg=rcsD")
                        "llvm-ar rcsD"))]
                  [(win.WindowsRejected why)
                    (check! false (plan.rejection-text (& why)))])]
              [(builder.BuildRejected why) (check! false why)]))
          ;; ClangGnuAsm
          (let
            [p-asm (win.freestanding-windows-profile (win.ClangGnuAsm) false)]
            [src-bytes : (__tl_dyn-array u8)
              (byte_buf.to-array (byte_buf.from-string ".text\nret\n"))]
            (match (win.render-assemble
              (&
                (win.WindowsAssembleRequest
                  p-asm
                  roots
                  clang-asm
                  (n.NativePathRef
                    "work"
                    "start.s"
                    (n.RuntimeFile)
                    (n.ExactContent (sha256-of (& src-bytes))))
                  (capture-env (& capture-path) "clang-asm")
                  (string.copy (& cwd-dir))
                  (join-path (& work-dir) "start.obj")
                  (host-path-mode))))
              [(win.WindowsPlanned step)
                (let
                  [cap
                    (run-verified-step! (& step) (& capture-path) "clang-asm")]
                  (check!
                    (string.contains (& cap) "ambient=clean")
                    "clang-asm ambient clean")
                  (check!
                    (string.contains
                      (& cap)
                      "arg=--target=x86_64-pc-windows-msvc")
                    "clang-asm triple"))]
              [(win.WindowsRejected why)
                (check! false (plan.rejection-text (& why)))])))
        ;; 7. Mutated COFF input digest rejected before spawn.
        (let
          [step : win.WindowsExternalStep
            (build-freestanding-step
              (win.MsvcLink)
              (& msvc-link)
              (& work-dir)
              (& sdk-dir)
              (& cwd-dir)
              (& (join-path (& work-dir) "mut.exe"))
              "main.obj"
              (clone.deep clean-sha)
              (clone.deep k32-sha)
              (clone.deep nt-sha)
              ""
              false
              (& capture-path)
              "mutated")]
          [mutated : (__tl_dyn-array u8) (make-coff-object "")]
          (set!
            (array-ref mutated (- (array-length (& mutated)) 1))
            (cast 0x90 : u8))
          (write-bytes! (& (join-path (& work-dir) "main.obj")) (& mutated))
          (expect-verify-stale!
            (& step)
            (& capture-path)
            "wrong-digest"
            "mutated COFF object rejected"))))
    (cleanup-dir! (& norm-base))
    (if (= failures 0)
      42
      1)))