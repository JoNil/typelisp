;# Windows (MSVC / lld-link / lib.exe / llvm-ar / clang GNU-style asm)
;# external tool plans (#7423). A plan is rendered purely from a validated
;# NativeLinkManifest, resolved NativeToolchainProfile, explicit root and tool
;# bindings, exact environment rows, private empty working directory, and
;# caller-private output paths. This module never reads files, the environment,
;# PATH, LIB, INCLUDE, the registry, VS/SDK layouts, or the working directory,
;# and never spawns.
;#
;# Tool flavor is selected strictly from the profile's closed tool-flavor
;# contracts (`profile.runtime-identities`), never from an executable basename,
;# and never falls back to another flavor. Every `ExternalCompatibilityArg` is
;# rejected fail-closed. Every input path is resolved beneath its declared root
;# binding as an absolute path; bare library names and search paths are
;# forbidden. Byte-affecting linker defaults are pinned explicitly and every
;# primary and side artifact is inventoried in `WindowsArtifactInventory`.
(import native_link_manifest_types as n)
(import native_link_manifest_core as core)
(import native_link_manifest_profiles as profiles)
(import native_link_manifest_windows_imports as win_imports)
(import compiler_runtime_bindings as runtime_bindings)
(import external_link_plan as plan)
(import toolchain_profile_revalidate as rv)
(import stdlib.byte_buf)
(import stdlib.clone)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat)
(import stdlib.vector)
(import (vector.vector String) as svec)

(defenum WindowsToolRole
  (WindowsAssembler)
  (WindowsArchiver)
  (WindowsLinker))

;: Closed Windows external tool flavors (#7423). Never inferred from basename.
(defenum WindowsToolFlavor
  (ClangGnuAsm)
  (MsvcLink)
  (LldLink)
  (MsvcLib)
  (LlvmAr))

(clone.gen-clone WindowsToolFlavor)

;: Real Windows plans always use `WindowsHostPaths` (strict `C:\...` drive
;: paths; leading `/` is rejected as an option switch). `PosixFakeToolHostPaths`
;: is admitted only on non-Windows hosts for fake-tool execution tests and is
;: unconditionally rejected on Windows targets/hosts.
(defenum WindowsPathMode
  (WindowsHostPaths)
  (PosixFakeToolHostPaths))

(clone.gen-clone WindowsPathMode)

(defstruct WindowsToolBinding
  (flavor WindowsToolFlavor)
  (host-path String)
  (content n.ExpectedContent))

(clone.gen-clone WindowsToolBinding)

;: Typed primary and side-artifact inventory for one Windows external step.
(defstruct WindowsArtifactInventory
  (primary-out String)
  (pdb-path String)
  (pdb-altpath String)
  (ilk-disabled bool)
  (implib-path String)
  (exp-path String)
  (manifest-res-path String))

(clone.gen-clone WindowsArtifactInventory)

(defstruct WindowsDrectvePair
  (first String)
  (second String))

(clone.gen-clone WindowsDrectvePair)

;: Expected directive row recorded from a manifest event with
;: `ObjectDirectiveOrigin` provenance. `kind` matches:
;: 0=DefaultLib, 1=NoDefaultLibAll, 2=NoDefaultLib, 3=Include, 4=Export,
;: 5=AlternateName, 6=FailIfMismatch.
(defstruct WindowsExpectedObjectDirective
  (root-id String)
  (relative String)
  (kind i64)
  (first String)
  (second String))

(clone.gen-clone WindowsExpectedObjectDirective)

;: Canonical `.drectve` admission policy derived purely from the validated
;: manifest and profile. Enforced by `external_link_plan_exec` before spawn.
(defstruct WindowsDrectvePolicy
  (allow-directives bool)
  (allow-nodefaultlib-all bool)
  (admitted-default-libs svec.Vec)
  (admitted-nodefaultlibs svec.Vec)
  (admitted-includes svec.Vec)
  (admitted-exports svec.Vec)
  (admitted-alternatenames (__tl_dyn-array WindowsDrectvePair))
  (admitted-alternatename-count i64)
  (admitted-mismatches (__tl_dyn-array WindowsDrectvePair))
  (admitted-mismatch-count i64)
  (expected-object-directives (__tl_dyn-array WindowsExpectedObjectDirective))
  (expected-object-directive-count i64))

(defstruct WindowsLinkRequest
  (input n.NativeLinkSemanticInput)
  (roots (__tl_dyn-array n.NativeRootBinding))
  (tool WindowsToolBinding)
  (env (__tl_dyn-array plan.ExternalEnvRow))
  (cwd String)
  (output String)
  (pdb-output String)
  (implib-output String)
  (path-mode WindowsPathMode))

(defstruct WindowsAssembleRequest
  (profile n.NativeToolchainProfile)
  (roots (__tl_dyn-array n.NativeRootBinding))
  (tool WindowsToolBinding)
  (source n.NativePathRef)
  (env (__tl_dyn-array plan.ExternalEnvRow))
  (cwd String)
  (output String)
  (path-mode WindowsPathMode))

(defstruct WindowsExternalStep
  (role WindowsToolRole)
  (tool WindowsToolBinding)
  (argv svec.Vec)
  (env (__tl_dyn-array plan.ExternalEnvRow))
  (cwd String)
  (roots (__tl_dyn-array n.NativeRootBinding))
  (inputs (__tl_dyn-array rv.ToolchainFileSeal))
  (input-count i64)
  (artifacts WindowsArtifactInventory)
  (drectve WindowsDrectvePolicy)
  (path-mode WindowsPathMode)
  (tool-rooted bool))

(defenum WindowsPlanResult
  (WindowsPlanned WindowsExternalStep)
  (WindowsRejected plan.ExternalRejection))

(defenum ProfileFlavorResult
  (ProfileFlavorSelected WindowsToolFlavor)
  (ProfileFlavorRejected plan.ExternalRejection))

(define (flavor-name [flavor : (& f WindowsToolFlavor)]) : String
  (match flavor
    [(ClangGnuAsm) "clang-gnu-asm"]
    [(MsvcLink) "msvc-link"]
    [(LldLink) "lld-link"]
    [(MsvcLib) "msvc-lib"]
    [(LlvmAr) "llvm-ar"]))

(define (flavor-contract [flavor : (& f WindowsToolFlavor)]) : String
  (match flavor
    [(ClangGnuAsm) (string.copy (& n.windows-tool-clang-gnu-asm-contract))]
    [(MsvcLink) (string.copy (& n.windows-tool-msvc-link-contract))]
    [(LldLink) (string.copy (& n.windows-tool-lld-link-contract))]
    [(MsvcLib) (string.copy (& n.windows-tool-msvc-lib-contract))]
    [(LlvmAr) (string.copy (& n.windows-tool-llvm-ar-contract))]))

(define (same-flavor?
  [a : (& a WindowsToolFlavor)]
  [b : (& b WindowsToolFlavor)]) : bool
  (= (flavor-index a) (flavor-index b)))

(define (flavor-index [flavor : (& f WindowsToolFlavor)]) : i64
  (match flavor
    [(ClangGnuAsm) 0]
    [(MsvcLink) 1]
    [(LldLink) 2]
    [(MsvcLib) 3]
    [(LlvmAr) 4]))

(define (flavor-role?
  [flavor : (& f WindowsToolFlavor)]
  [role : (& r WindowsToolRole)]) : bool
  (match role
    [(WindowsAssembler)
      (match flavor
        [(ClangGnuAsm) true]
        [_ false])]
    [(WindowsArchiver)
      (match flavor
        [(or (MsvcLib) (LlvmAr)) true]
        [_ false])]
    [(WindowsLinker)
      (match flavor
        [(or (MsvcLink) (LldLink)) true]
        [_ false])]))

(define (profile-tool-role [role : (& r WindowsToolRole)]) : n.ProfileToolRole
  (match role
    [(WindowsAssembler) (n.AssemblerRole)]
    [(WindowsArchiver) (n.ArchiverRole)]
    [(WindowsLinker) (n.LinkerRole)]))

(define (profile-role-index [role : (& r n.ProfileToolRole)]) : i64
  (match role
    [(n.AssemblerRole) 0]
    [(n.ArchiverRole) 1]
    [(n.LinkerRole) 2]
    [(n.DriverRole) 3]))

;: Select the unique closed Windows tool flavor declared by `profile` for
;: `role`. Rejects missing or conflicting flavor contracts; never inspects any
;: executable basename.
(define (profile-tool-flavor
  [profile : (& p n.NativeToolchainProfile)]
  [role : (& r WindowsToolRole)]) : ProfileFlavorResult
  (let
    [found : bool false]
    [selected : WindowsToolFlavor (MsvcLink)]
    (for [i (iterator.range 0 (array-length (& profile.runtime-identities)))]
      (let
        [id : (& p str) (& (array-ref profile.runtime-identities i))]
        [matched : bool false]
        [candidate : WindowsToolFlavor (MsvcLink)]
        (match role
          [(WindowsAssembler)
            (when
              (string.eq id (& n.windows-tool-clang-gnu-asm-contract))
              (set! matched true)
              (set! candidate (ClangGnuAsm)))]
          [(WindowsArchiver)
            (cond
              [(string.eq id (& n.windows-tool-msvc-lib-contract))
                (set! matched true)
                (set! candidate (MsvcLib))]
              [(string.eq id (& n.windows-tool-llvm-ar-contract))
                (set! matched true)
                (set! candidate (LlvmAr))]
              [else unit])]
          [(WindowsLinker)
            (cond
              [(string.eq id (& n.windows-tool-msvc-link-contract))
                (set! matched true)
                (set! candidate (MsvcLink))]
              [(string.eq id (& n.windows-tool-lld-link-contract))
                (set! matched true)
                (set! candidate (LldLink))]
              [else unit])])
        (when
          matched
          (if found
            (return
              (ProfileFlavorRejected
                (plan.ExternalRejection
                  (plan.UnsupportedProfile)
                  -1
                  "profile declares conflicting Windows tool flavors for this role")))
            (begin
              (set! found true)
              (set! selected candidate))))))
    (if found
      (ProfileFlavorSelected selected)
      (ProfileFlavorRejected
        (plan.ExternalRejection
          (plan.UnsupportedProfile)
          -1
          "profile does not declare a sealed Windows tool flavor for this role")))))

;: Build a compiler-owned freestanding Windows profile carrying one explicit
;: closed tool flavor contract, preserving the freestanding contract (`_tl_start`,
;: console subsystem, 256 MiB stack, `/DYNAMICBASE:NO`, 12-symbol allowlist).
(define (freestanding-windows-profile
  [flavor : WindowsToolFlavor]
  [debug? : bool]) : n.NativeToolchainProfile
  (let
    [profile : n.NativeToolchainProfile
      (profiles.freestanding-profile (n.WindowsX86_64))]
    [old-len : i64 (array-length (& profile.runtime-identities))]
    [ids : (__tl_dyn-array String) (__tl_make-array String (+ old-len 1))]
    (set!
      profile.id
      (str_cat.str-cat
        "typelisp-freestanding-windows-x86_64-"
        (flavor-name (& flavor))
        "-v1"))
    (for [i (iterator.range 0 old-len)]
      (set!
        (array-ref ids i)
        (string.copy (& (array-ref profile.runtime-identities i)))))
    (set! (array-ref ids old-len) (flavor-contract (& flavor)))
    (set! profile.runtime-identities ids)
    (profiles.support! (&mut profile.capabilities) (n.ImportLibraryInputs))
    (profiles.support! (&mut profile.capabilities) (n.Resources))
    (when
      debug?
      (profiles.support! (&mut profile.capabilities) (n.CodeView))
      (set! profile.debug.form (n.CodeViewDebug)))
    profile))

(define (ascii-lower [text : (& s str)]) : String
  (let
    [out : byte_buf.ByteBuf (byte_buf.new)]
    (for [i (iterator.range 0 (string.string-length text))]
      (let
        [c : i64 (cast (string.string-ref text i) : i64)]
        (set!
          out
          (byte_buf.push
            out
            (cast
              (if (and (>= c 65) (<= c 90))
                (+ c 32)
                c)
              : u8)))))
    (byte_buf.to-string out)))

(define (has-byte? [text : (& s str)] [byte : char]) : bool
  (>= (string.index-of-byte text 0 (cast byte : u8)) 0))

(define (starts-with? [text : (& s str)] [prefix : (& p str)]) : bool
  (string.is-string-prefix-at text prefix 0))

(define (ascii-letter? [c : i64]) : bool
  (or (and (>= c 65) (<= c 90)) (and (>= c 97) (<= c 122))))

(define (has-traversal-segment? [path : (& p str)] [start : i64]) : bool
  (let
    [len : i64 (string.string-length path)]
    [seg-start : i64 start]
    (for [i (iterator.range start (+ len 1))]
      (let
        [sep : bool
          (if (= i len)
            true
            (let
              [c : char (string.string-ref path i)]
              (or (= c '/') (= c '\\'))))]
        (when
          sep
          (let
            [seg-len : i64 (- i seg-start)]
            (when
              (and
                (= seg-len 2)
                (= (string.string-ref path seg-start) '.')
                (= (string.string-ref path (+ seg-start 1)) '.'))
              (return true))
            (when
              (and (= seg-len 1) (= (string.string-ref path seg-start) '.'))
              (return true)))
          (set! seg-start (+ i 1)))))
    false))

(define (no-control-bytes? [text : (& s str)]) : bool
  (and
    (not (has-byte? text (cast 0 : char)))
    (not (has-byte? text '\n'))
    (not (has-byte? text '\r'))
    (not (has-byte? text '"'))))

;: Strict Windows drive-qualified absolute path (`C:\...` or `C:/...`).
;: Rejects leading `/`, `-`, `@` (which link.exe/lld-link treat as switches
;: or response files), UNC paths, relative paths, quotes, newlines and `..`.
(define (windows-absolute-path? [path : (& p str)]) : bool
  (and
    (>= (string.string-length path) 3)
    (ascii-letter? (cast (string.string-ref path 0) : i64))
    (= (string.string-ref path 1) ':')
    (or (= (string.string-ref path 2) '\\') (= (string.string-ref path 2) '/'))
    (no-control-bytes? path)
    (not (has-traversal-segment? path 3))))

;: POSIX absolute path for non-Windows fake-tool execution tests only.
(define (posix-fake-absolute-path? [path : (& p str)]) : bool
  (and
    (>= (string.string-length path) 2)
    (= (string.string-ref path 0) '/')
    (no-control-bytes? path)
    (not (has-traversal-segment? path 1))))

(define (check-path-mode [mode : (& m WindowsPathMode)]) : plan.ExternalCheck
  (match mode
    [(WindowsHostPaths) (plan.ExternalFine)]
    [(PosixFakeToolHostPaths)
      (cfg
        windows
        (plan.reject
          (plan.UnsafeArgument)
          -1
          "POSIX fake-tool path mode is forbidden on Windows hosts")
        (plan.ExternalFine))]))

(define (safe-host-path? [path : (& p str)] [mode : (& m WindowsPathMode)]) : bool
  (match mode
    [(WindowsHostPaths) (windows-absolute-path? path)]
    [(PosixFakeToolHostPaths)
      (cfg windows false (posix-fake-absolute-path? path))]))

(define (normalize-host-path [path : (& p str)] [mode : (& m WindowsPathMode)]) : String
  (match mode
    [(WindowsHostPaths)
      (let
        [out : byte_buf.ByteBuf (byte_buf.new)]
        [len : i64 (string.string-length path)]
        [prev-sep : bool false]
        (for [i (iterator.range 0 len)]
          (let
            [c : char (string.string-ref path i)]
            [is-sep : bool (or (= c '/') (= c '\\'))]
            (if is-sep
              (unless
                prev-sep
                (set! out (byte_buf.push out (cast '\\' : u8)))
                (set! prev-sep true))
              (begin
                (set! out (byte_buf.push out (cast c : u8)))
                (set! prev-sep false)))))
        (let
          [text : String (byte_buf.to-string out)]
          [nlen : i64 (string.string-length (& text))]
          (if (and (> nlen 3) (= (string.string-ref (& text) (- nlen 1)) '\\'))
            (string.substring (& text) 0 (- nlen 1))
            text)))]
    [(PosixFakeToolHostPaths)
      (let
        [len : i64 (string.string-length path)]
        (if (and (> len 1) (= (string.string-ref path (- len 1)) '/'))
          (string.substring path 0 (- len 1))
          (string.copy path)))]))

(define (join-host-path
  [root : (& r str)]
  [relative : (& rel str)]
  [mode : (& m WindowsPathMode)]) : String
  (let
    [base : String (normalize-host-path root mode)]
    [sep : String
      (match mode
        [(WindowsHostPaths) "\\"]
        [(PosixFakeToolHostPaths) "/"])]
    [rel-norm : String
      (match mode
        [(WindowsHostPaths)
          (let
            [out : byte_buf.ByteBuf (byte_buf.new)]
            (for [i (iterator.range 0 (string.string-length relative))]
              (let
                [c : char (string.string-ref relative i)]
                (set!
                  out
                  (byte_buf.push
                    out
                    (cast
                      (if (= c '/')
                        '\\'
                        c)
                      : u8)))))
            (byte_buf.to-string out))]
        [(PosixFakeToolHostPaths) (string.copy relative)])]
    [blen : i64 (string.string-length (& base))]
    [ends-sep : bool
      (and
        (> blen 0)
        (let
          [last : char (string.string-ref (& base) (- blen 1))]
          (or (= last '\\') (= last '/'))))]
    (if ends-sep
      (str_cat.str-cat base rel-norm)
      (str_cat.str-cat base sep rel-norm))))

;: Case-insensitive check for Windows ambient / toolchain / loader env vars.
(define (ambient-windows-env? [name : (& s str)]) : bool
  (let
    [low : String (ascii-lower name)]
    (or
      (string.eq (& low) "path")
      (string.eq (& low) "pathext")
      (string.eq (& low) "comspec")
      (string.eq (& low) "link")
      (string.eq (& low) "_link_")
      (string.eq (& low) "lib")
      (string.eq (& low) "libpath")
      (string.eq (& low) "include")
      (string.eq (& low) "cl")
      (string.eq (& low) "_cl_")
      (string.eq (& low) "ml")
      (string.eq (& low) "ml64")
      (string.eq (& low) "sdkroot")
      (string.eq (& low) "source_date_epoch")
      (string.eq (& low) "lang")
      (string.eq (& low) "language")
      (string.eq (& low) "library_path")
      (string.eq (& low) "compiler_path")
      (string.eq (& low) "cpath")
      (string.eq (& low) "tmpdir")
      (starts-with? (& low) "vs")
      (starts-with? (& low) "vscmd_")
      (starts-with? (& low) "vctools")
      (starts-with? (& low) "vcinstall")
      (starts-with? (& low) "visualstudio")
      (starts-with? (& low) "windowssdk")
      (starts-with? (& low) "ucrt")
      (starts-with? (& low) "universalcrtsdk")
      (starts-with? (& low) "netfxsdk")
      (starts-with? (& low) "external_include")
      (starts-with? (& low) "typelisp_")
      (starts-with? (& low) "llvm_")
      (starts-with? (& low) "clang_")
      (starts-with? (& low) "ccc_")
      (starts-with? (& low) "gcc_")
      (starts-with? (& low) "ld_")
      (starts-with? (& low) "lc_"))))

(define (check-env
  [rows : (& r (__tl_dyn-array plan.ExternalEnvRow))]
  [mode : (& m WindowsPathMode)]) : plan.ExternalCheck
  (for [i (iterator.range 0 (array-length rows))]
    (let
      [name : (& r str) (& (array-ref (deref rows) i).name)]
      [value : (& r str) (& (array-ref (deref rows) i).value)]
      [low : String (ascii-lower name)]
      (cond
        [(or
            (= (string.string-length name) 0)
            (has-byte? name '=')
            (has-byte? name (cast 0 : char))
            (has-byte? value (cast 0 : char)))
          (return
            (plan.reject
              (plan.AmbientEnvironment)
              -1
              "malformed environment row"))]
        [(ambient-windows-env? name)
          (return
            (plan.reject
              (plan.AmbientEnvironment)
              -1
              (str_cat.str-cat
                "environment row "
                (string.copy name)
                " is ambient Windows tool state")))]
        [(and
            (or (string.eq (& low) "tmp") (string.eq (& low) "temp"))
            (not (safe-host-path? value mode)))
          (return
            (plan.reject
              (plan.AmbientEnvironment)
              -1
              "TMP/TEMP must be an explicit private absolute directory"))]
        [else
          (for [j (iterator.range 0 i)]
            (when
              (string.eq (& low) (& (ascii-lower (& (array-ref rows j).name))))
              (return
                (plan.reject
                  (plan.AmbientEnvironment)
                  -1
                  "duplicate Windows environment row"))))])))
  (plan.ExternalFine))

(define (check-roots
  [roots : (& r (__tl_dyn-array n.NativeRootBinding))]
  [mode : (& m WindowsPathMode)]) : plan.ExternalCheck
  (for [i (iterator.range 0 (array-length roots))]
    (let
      [root : (& r n.NativeRootBinding) (& (array-ref (deref roots) i))]
      (when
        (not (safe-host-path? (& root.host-path) mode))
        (return
          (plan.reject
            (plan.MissingRootBinding)
            -1
            "root binding host path is not a safe absolute path")))
      (for [j (iterator.range 0 i)]
        (when
          (string.eq (& root.root-id) (& (array-ref roots j).root-id))
          (return
            (plan.reject (plan.MissingRootBinding) -1 "duplicate root binding"))))))
  (plan.ExternalFine))

(define (check-tool
  [tool : (& t WindowsToolBinding)]
  [role : (& r WindowsToolRole)]
  [profile : (& p n.NativeToolchainProfile)]
  [mode : (& m WindowsPathMode)]) : plan.ExternalCheck
  (when
    (not (flavor-role? (& tool.flavor) role))
    (return
      (plan.reject
        (plan.ToolMismatch)
        -1
        (str_cat.str-cat
          (flavor-name (& tool.flavor))
          " cannot serve this Windows tool role"))))
  (match (profile-tool-flavor profile role)
    [(ProfileFlavorRejected why) (return (plan.ExternalReject why))]
    [(ProfileFlavorSelected expected)
      (when
        (not (same-flavor? (& tool.flavor) (& expected)))
        (return
          (plan.reject
            (plan.ToolMismatch)
            -1
            (str_cat.str-cat
              "tool flavor "
              (flavor-name (& tool.flavor))
              " disagrees with profile flavor "
              (flavor-name (& expected))))))])
  (when
    (not (safe-host-path? (& tool.host-path) mode))
    (return
      (plan.reject
        (plan.UnsealedTool)
        -1
        "tool binding must be a safe absolute host path; PATH is never searched")))
  (match (& tool.content)
    [(n.ExactContent identity)
      (if (= identity.algorithm-version (cast 1 : u32))
        (plan.ExternalFine)
        (plan.reject
          (plan.UnsealedTool)
          -1
          "tool binding requires a v1 SHA-256 identity"))]
    [(n.UnspecifiedContent)
      (plan.reject
        (plan.UnsealedTool)
        -1
        (str_cat.str-cat
          "tool "
          (string.copy (& tool.host-path))
          " has no sealed content identity"))]))

(define (safe-token? [text : (& s str)]) : bool
  (and
    (> (string.string-length text) 0)
    (no-control-bytes? text)
    (not (starts-with? text "@"))
    (not (has-byte? text ' '))
    (not (has-byte? text '\t'))))

(define (safe-symbol? [text : (& s str)]) : bool
  (and
    (safe-token? text)
    (not (has-byte? text ','))
    (not (has-byte? text '='))
    (not (has-byte? text '/'))))

(define (safe-pdb-altpath? [text : (& s str)]) : bool
  (and
    (> (string.string-length text) 0)
    (no-control-bytes? text)
    (not (starts-with? text "@"))
    (not (starts-with? text "/"))
    (not (starts-with? text "\\"))
    (not (starts-with? text "-"))
    (not (has-byte? text ':'))
    (not (has-traversal-segment? text 0))))

(define (replace-extension [path : (& p str)] [ext : (& e str)]) : String
  (let
    [len : i64 (string.string-length path)]
    [dot : i64 -1]
    [i : i64 (- len 1)]
    (while (>= i 0)
      (let
        [c : char (string.string-ref path i)]
        (cond
          [(or (= c '/') (= c '\\')) (set! i -1)]
          [(= c '.')
            (set! dot i)
            (set! i -1)]
          [else (set! i (- i 1))])))
    (if (> dot 0)
      (str_cat.str-cat (string.substring path 0 dot) (string.copy ext))
      (str_cat.str-cat (string.copy path) (string.copy ext)))))

(define (hex-u64 [value : u64]) : String
  (let
    [digits : String "0123456789abcdef"]
    [buf : (Array u8 16) (make-array u8 16)]
    [v : u64 value]
    [n : i64 0]
    (when (= v (cast 0 : u64)) (return "0x0"))
    (while (> v (cast 0 : u64))
      (let
        [rem : i64 (cast (% v (cast 16 : u64)) : i64)]
        (set! (array-ref buf n) (cast (string.string-ref (& digits) rem) : u8))
        (set! n (+ n 1))
        (set! v (/ v (cast 16 : u64)))))
    (let
      [out : byte_buf.ByteBuf (byte_buf.from-string "0x")]
      [i : i64 (- n 1)]
      (while (>= i 0)
        (set! out (byte_buf.push out (array-ref buf i)))
        (set! i (- i 1)))
      (byte_buf.to-string out))))

(define (root-host
  [roots : (& roots (__tl_dyn-array n.NativeRootBinding))]
  [id : (& id str)]) : (Tuple bool String)
  (for [i (iterator.range 0 (array-length roots))]
    (when
      (string.eq id (& (array-ref roots i).root-id))
      (return (tuple true (string.copy (& (array-ref roots i).host-path))))))
  (tuple false ""))

(define (windows-shape-of [kind : (& k n.NativeFileKind)]) : rv.FileShape
  (match kind
    [(n.ObjectFile) (rv.CoffFile)]
    [(or (n.StaticArchiveFile) (n.ImportLibraryFile)) (rv.ArchiveFile)]
    [_ (rv.AnyFile)]))

(define (capability-supported?
  [profile : (& p n.NativeToolchainProfile)]
  [kind : n.CapabilityKind]) : bool
  (let
    [want : i64 (core.capability-index (& kind))]
    (for [i (iterator.range 0 (array-length (& profile.capabilities)))]
      (let
        [row : (& p n.CapabilityRow) (& (array-ref profile.capabilities i))]
        (when
          (= (core.capability-index (& row.kind)) want)
          (return
            (match (& row.support)
              [(n.Supported _) true]
              [_ false])))))
    false))

(define (empty-drectve-policy [allow-directives : bool] [capacity : i64]) : WindowsDrectvePolicy
  (let
    [cap : i64
      (if (< capacity 8)
        8
        capacity)]
    (WindowsDrectvePolicy
      allow-directives
      true
      (svec.new)
      (svec.new)
      (svec.new)
      (svec.new)
      (__tl_make-array WindowsDrectvePair cap)
      0
      (__tl_make-array WindowsDrectvePair 8)
      0
      (__tl_make-array WindowsExpectedObjectDirective cap)
      0)))

(define (add-drectve-mismatch!
  [policy : (&mut p WindowsDrectvePolicy)]
  [key : String]
  [value : String]) : unit
  (when
    (<
      policy.admitted-mismatch-count
      (array-length (& policy.admitted-mismatches)))
    (set!
      (array-ref policy.admitted-mismatches policy.admitted-mismatch-count)
      (WindowsDrectvePair key value))
    (set! policy.admitted-mismatch-count (+ policy.admitted-mismatch-count 1))))

(define (add-drectve-altname!
  [policy : (&mut p WindowsDrectvePolicy)]
  [from : String]
  [to : String]) : unit
  (when
    (<
      policy.admitted-alternatename-count
      (array-length (& policy.admitted-alternatenames)))
    (set!
      (array-ref
        policy.admitted-alternatenames
        policy.admitted-alternatename-count)
      (WindowsDrectvePair from to))
    (set!
      policy.admitted-alternatename-count
      (+ policy.admitted-alternatename-count 1))))

(define (add-expected-object-directive!
  [policy : (&mut p WindowsDrectvePolicy)]
  [provenance : (& pr n.NativeLinkProvenance)]
  [kind : i64]
  [first : String]
  [second : String]) : unit
  (match provenance
    [(n.ObjectDirectiveOrigin path _)
      (when
        (<
          policy.expected-object-directive-count
          (array-length (& policy.expected-object-directives)))
        (set!
          (array-ref
            policy.expected-object-directives
            policy.expected-object-directive-count)
          (WindowsExpectedObjectDirective
            (string.copy (& path.root-id))
            (string.copy (& path.relative))
            kind
            first
            second))
        (set!
          policy.expected-object-directive-count
          (+ policy.expected-object-directive-count 1)))]
    [_ unit]))

;; Populate CRT mode defaultlib and /FAILIFMISMATCH allowances from a sealed
;; C-runtime profile's explicit CrtStartup selection.
(define (seed-crt-drectve-policy!
  [policy : (&mut p WindowsDrectvePolicy)]
  [profile : (& pr n.NativeToolchainProfile)]) : unit
  (unless policy.allow-directives (return unit))
  (match (& profile.startup)
    [(n.CrtStartup id)
      (cond
        [(string.eq id "msvcrt")
          (svec.push-ref! (&mut policy.admitted-default-libs) "msvcrt")
          (svec.push-ref! (&mut policy.admitted-default-libs) "vcruntime")
          (svec.push-ref! (&mut policy.admitted-default-libs) "ucrt")
          (svec.push-ref! (&mut policy.admitted-default-libs) "oldnames")
          (add-drectve-mismatch! policy "RuntimeLibrary" "MD_DynamicRelease")
          (add-drectve-mismatch! policy "_ITERATOR_DEBUG_LEVEL" "0")]
        [(string.eq id "msvcrtd")
          (svec.push-ref! (&mut policy.admitted-default-libs) "msvcrtd")
          (svec.push-ref! (&mut policy.admitted-default-libs) "vcruntimed")
          (svec.push-ref! (&mut policy.admitted-default-libs) "ucrtd")
          (svec.push-ref! (&mut policy.admitted-default-libs) "oldnames")
          (add-drectve-mismatch! policy "RuntimeLibrary" "MDd_DynamicDebug")
          (add-drectve-mismatch! policy "_ITERATOR_DEBUG_LEVEL" "2")]
        [(string.eq id "libcmt")
          (svec.push-ref! (&mut policy.admitted-default-libs) "libcmt")
          (svec.push-ref! (&mut policy.admitted-default-libs) "libvcruntime")
          (svec.push-ref! (&mut policy.admitted-default-libs) "libucrt")
          (svec.push-ref! (&mut policy.admitted-default-libs) "oldnames")
          (add-drectve-mismatch! policy "RuntimeLibrary" "MT_StaticRelease")
          (add-drectve-mismatch! policy "_ITERATOR_DEBUG_LEVEL" "0")]
        [(string.eq id "libcmtd")
          (svec.push-ref! (&mut policy.admitted-default-libs) "libcmtd")
          (svec.push-ref! (&mut policy.admitted-default-libs) "libvcruntimed")
          (svec.push-ref! (&mut policy.admitted-default-libs) "libucrtd")
          (svec.push-ref! (&mut policy.admitted-default-libs) "oldnames")
          (add-drectve-mismatch! policy "RuntimeLibrary" "MTd_StaticDebug")
          (add-drectve-mismatch! policy "_ITERATOR_DEBUG_LEVEL" "2")]
        [else unit])]
    [_ unit]))

(define (copy-env [rows : (& r (__tl_dyn-array plan.ExternalEnvRow))]) : (__tl_dyn-array
    plan.ExternalEnvRow)
  (let
    [out : (__tl_dyn-array plan.ExternalEnvRow)
      (__tl_make-array plan.ExternalEnvRow (array-length rows))]
    (for [i (iterator.range 0 (array-length rows))]
      (set!
        (array-ref out i)
        (plan.ExternalEnvRow
          (string.copy (& (array-ref (deref rows) i).name))
          (string.copy (& (array-ref (deref rows) i).value)))))
    out))

(define (new-step
  [role : WindowsToolRole]
  [tool : (& t WindowsToolBinding)]
  [env : (& e (__tl_dyn-array plan.ExternalEnvRow))]
  [cwd : (& c str)]
  [roots : (& r (__tl_dyn-array n.NativeRootBinding))]
  [capacity : i64]
  [output : (& out str)]
  [ilk-disabled : bool]
  [allow-directives : bool]
  [mode : WindowsPathMode]) : WindowsExternalStep
  (WindowsExternalStep
    role
    (WindowsToolBinding
      (clone.deep tool.flavor)
      (normalize-host-path (& tool.host-path) (& mode))
      (clone.deep tool.content))
    (svec.new)
    (copy-env env)
    (normalize-host-path cwd (& mode))
    (rv.copy-roots roots)
    (__tl_make-array rv.ToolchainFileSeal (+ capacity 2))
    0
    (WindowsArtifactInventory
      (normalize-host-path output (& mode))
      ""
      ""
      ilk-disabled
      ""
      ""
      "")
    (empty-drectve-policy allow-directives (+ capacity 4))
    mode
    false))

(define (arg! [step : (&mut s WindowsExternalStep)] [text : (& t str)]) : unit
  (svec.push-ref! (&mut step.argv) (string.copy text)))

;: Resolve `path` beneath its declared root binding, record its pre-spawn
;: revalidation seal, and return the normalized absolute host path.
(defenum ResolvedPath
  (ResolvedHost String)
  (ResolveFailed plan.ExternalRejection))

(define (resolve-file!
  [step : (&mut s WindowsExternalStep)]
  [roots : (& r (__tl_dyn-array n.NativeRootBinding))]
  [path : (& p n.NativePathRef)]
  [ordinal : i64]) : ResolvedPath
  (let
    [bound : (Tuple bool String) (root-host roots (& path.root-id))]
    (when
      (not (tuple-ref bound 0))
      (return
        (ResolveFailed
          (plan.ExternalRejection
            (plan.MissingRootBinding)
            ordinal
            (str_cat.str-cat
              "root "
              (string.copy (& path.root-id))
              " has no binding")))))
    (let
      [host : String
        (join-host-path
          (& (tuple-ref bound 1))
          (& path.relative)
          (& step.path-mode))]
      (when
        (not (safe-host-path? (& host) (& step.path-mode)))
        (return
          (ResolveFailed
            (plan.ExternalRejection
              (plan.UnsafeArgument)
              ordinal
              "resolved input path is unsafe"))))
      (when
        (>= step.input-count (array-length step.inputs))
        (return
          (ResolveFailed
            (plan.ExternalRejection
              (plan.UnsupportedEvent)
              ordinal
              "input check capacity exceeded"))))
      (set!
        (array-ref step.inputs step.input-count)
        (rv.ToolchainFileSeal
          (string.copy (& path.root-id))
          (string.copy (& path.relative))
          (windows-shape-of (& path.kind))
          -1
          (clone.deep path.content)))
      (set! step.input-count (+ step.input-count 1))
      (ResolvedHost host))))

;; Bind the step's tool against `profile.tools` when the profile carries a row
;; for its role, verifying root binding, relative path and SHA-256 identity.
(define (profile-tool!
  [step : (&mut s WindowsExternalStep)]
  [profile : (& p n.NativeToolchainProfile)]) : plan.ExternalCheck
  (let
    [want-role : n.ProfileToolRole (profile-tool-role (& step.role))]
    [want-idx : i64 (profile-role-index (& want-role))]
    (for [i (iterator.range 0 (array-length (& profile.tools)))]
      (let
        [row : (& p n.ProfileTool) (& (array-ref profile.tools i))]
        (when
          (= (profile-role-index (& row.role)) want-idx)
          (let
            [bound : (Tuple bool String)
              (root-host (& step.roots) (& row.root-id))]
            (when
              (not (tuple-ref bound 0))
              (return
                (plan.reject
                  (plan.MissingRootBinding)
                  -1
                  (str_cat.str-cat
                    "profile tool root "
                    (string.copy (& row.root-id))
                    " has no binding"))))
            (let
              [expected : String
                (join-host-path
                  (& (tuple-ref bound 1))
                  (& row.relative)
                  (& step.path-mode))]
              [path-match : bool
                (match step.path-mode
                  [(WindowsHostPaths)
                    (string.eq
                      (& (ascii-lower (& step.tool.host-path)))
                      (& (ascii-lower (& expected))))]
                  [(PosixFakeToolHostPaths)
                    (string.eq (& step.tool.host-path) (& expected))])]
              [digest-match : bool
                (match (& step.tool.content)
                  [(n.ExactContent identity)
                    (and
                      (= identity.algorithm-version (cast 1 : u32))
                      (all? [k (iterator.range 0 32)]
                        (=
                          (array-ref identity.sha256 k)
                          (array-ref row.content.sha256 k))))]
                  [_ false])]
              (when
                (or (not path-match) (not digest-match))
                (return
                  (plan.reject
                    (plan.ToolMismatch)
                    -1
                    (str_cat.str-cat
                      "tool is not the profile's sealed "
                      (string.copy (& row.id)))))))
            (when
              (>= step.input-count (array-length step.inputs))
              (return
                (plan.reject
                  (plan.UnsupportedEvent)
                  -1
                  "input check capacity exceeded")))
            (set!
              (array-ref step.inputs step.input-count)
              (rv.ToolchainFileSeal
                (string.copy (& row.root-id))
                (string.copy (& row.relative))
                (rv.HostExecutable)
                (cast row.size : i64)
                (n.ExactContent (clone.deep row.content))))
            (set! step.input-count (+ step.input-count 1))
            (set! step.tool-rooted true)
            (return (plan.ExternalFine)))))))
  (plan.ExternalFine))

(define (render-export-spec [exp : (& e n.NativeExport)] [ordinal : i64]) : ResolvedPath
  (match exp.visibility
    [(n.ExportDefault) unit]
    [_
      (return
        (ResolveFailed
          (plan.ExternalRejection
            (plan.UnsupportedEvent)
            ordinal
            "ELF export visibility has no Windows PE export rendering")))])
  (when
    (not (safe-symbol? (& exp.name)))
    (return
      (ResolveFailed
        (plan.ExternalRejection
          (plan.UnsafeArgument)
          ordinal
          "unsafe export symbol name"))))
  (let
    [spec : String (string.copy (& exp.name))]
    (when
      (> (string.string-length (& exp.alias)) 0)
      (when
        (not (safe-symbol? (& exp.alias)))
        (return
          (ResolveFailed
            (plan.ExternalRejection
              (plan.UnsafeArgument)
              ordinal
              "unsafe export alias name"))))
      (set! spec (str_cat.str-cat spec "=" (string.copy (& exp.alias)))))
    (when
      (> exp.ordinal (cast 0 : u32))
      (set!
        spec
        (str_cat.str-cat
          spec
          ",@"
          (string.int->string (cast exp.ordinal : i64)))))
    (when exp.data (set! spec (str_cat.str-cat spec ",DATA")))
    (ResolvedHost spec)))

(define (section-attr-flags [attrs : (& a n.NativeSectionAttributes)]) : String
  (let
    [out : byte_buf.ByteBuf (byte_buf.new)]
    (when attrs.read (set! out (byte_buf.push out (cast 'R' : u8))))
    (when attrs.write (set! out (byte_buf.push out (cast 'W' : u8))))
    (when attrs.execute (set! out (byte_buf.push out (cast 'E' : u8))))
    (when attrs.shared (set! out (byte_buf.push out (cast 'S' : u8))))
    (when attrs.discardable (set! out (byte_buf.push out (cast 'D' : u8))))
    (byte_buf.to-string out)))

(define (emit-windows-image!
  [step : (&mut s WindowsExternalStep)]
  [image : (& w n.WindowsImagePolicy)]
  [freestanding : bool]
  [ordinal : i64]) : plan.ExternalCheck
  (match image.subsystem
    [(n.ConsoleSubsystem) (arg! step "/SUBSYSTEM:CONSOLE")]
    [(n.GuiSubsystem)
      (if freestanding
        (return
          (plan.reject
            (plan.UnsupportedProfile)
            ordinal
            "freestanding Windows contract requires CONSOLE subsystem"))
        (arg! step "/SUBSYSTEM:WINDOWS"))]
    [(n.NativeSubsystem)
      (if freestanding
        (return
          (plan.reject
            (plan.UnsupportedProfile)
            ordinal
            "freestanding Windows contract requires CONSOLE subsystem"))
        (arg! step "/SUBSYSTEM:NATIVE"))]
    [(n.NoWindowsSubsystem)
      (return
        (plan.reject
          (plan.UnsupportedEvent)
          ordinal
          "Windows PE output requires an explicit subsystem"))])
  (when
    (and
      freestanding
      (!=
        image.stack-reserve
        (cast runtime_bindings.windows-stack-reserve : u64)))
    (return
      (plan.reject
        (plan.UnsupportedProfile)
        ordinal
        "freestanding Windows contract requires 256 MiB stack reserve")))
  (when
    (> image.image-base (cast 0 : u64))
    (arg! step (& (str_cat.str-cat "/BASE:" (hex-u64 image.image-base)))))
  ;; Standard PE x64 alignments (4096 section / 512 file) are fixed defaults;
  ;; passing /ALIGN:4096 without /DRIVER triggers MSVC link.exe LNK4108.
  (when
    (and
      (> image.section-alignment (cast 0 : u64))
      (!= image.section-alignment (cast 4096 : u64)))
    (arg!
      step
      (&
        (str_cat.str-cat
          "/ALIGN:"
          (string.int->string (cast image.section-alignment : i64))))))
  (when
    (and
      (> image.file-alignment (cast 0 : u64))
      (!= image.file-alignment (cast 512 : u64)))
    (arg!
      step
      (&
        (str_cat.str-cat
          "/FILEALIGN:"
          (string.int->string (cast image.file-alignment : i64))))))
  (when
    (> image.stack-reserve (cast 0 : u64))
    (if (> image.stack-commit (cast 0 : u64))
      (arg!
        step
        (&
          (str_cat.str-cat
            "/STACK:"
            (string.int->string (cast image.stack-reserve : i64))
            ","
            (string.int->string (cast image.stack-commit : i64)))))
      (arg!
        step
        (&
          (str_cat.str-cat
            "/STACK:"
            (string.int->string (cast image.stack-reserve : i64)))))))
  (when
    (> image.heap-reserve (cast 0 : u64))
    (if (> image.heap-commit (cast 0 : u64))
      (arg!
        step
        (&
          (str_cat.str-cat
            "/HEAP:"
            (string.int->string (cast image.heap-reserve : i64))
            ","
            (string.int->string (cast image.heap-commit : i64)))))
      (arg!
        step
        (&
          (str_cat.str-cat
            "/HEAP:"
            (string.int->string (cast image.heap-reserve : i64)))))))
  (plan.ExternalFine))

(define (emit-debug!
  [step : (&mut s WindowsExternalStep)]
  [debug : (& d n.DebugPolicy)]
  [pdb-output : (& p str)]
  [ordinal : i64]) : plan.ExternalCheck
  (when
    (not debug.deterministic)
    (return
      (plan.reject
        (plan.UnsupportedEvent)
        ordinal
        "non-deterministic Windows links are not admitted")))
  (match (& debug.build-id)
    [(n.NoBuildId) unit]
    [_
      (return
        (plan.reject
          (plan.UnsupportedEvent)
          ordinal
          "ELF build-id policy is not supported on Windows PE"))])
  (match (& debug.form)
    [(n.DwarfDebug)
      (return
        (plan.reject
          (plan.UnsupportedEvent)
          ordinal
          "DWARF debug is not supported on Windows PE"))]
    [(n.NoDebug)
      (match (& debug.pdb)
        [(n.NoPdb)
          (arg! step "/DEBUG:NONE")
          (plan.ExternalFine)]
        [_
          (plan.reject
            (plan.UnsupportedEvent)
            ordinal
            "PDB output requires CodeView debug")])]
    [(n.CodeViewDebug)
      (match (& debug.pdb)
        [(n.NoPdb)
          (plan.reject
            (plan.UnsupportedEvent)
            ordinal
            "CodeView debug requires a typed logical PDB path")]
        [(n.LogicalPdb ref)
          (when
            (not (safe-pdb-altpath? (& ref.relative)))
            (return
              (plan.reject
                (plan.UnsafeArgument)
                ordinal
                "logical PDB altpath must be a relative non-switch name")))
          (let
            [private-pdb : String
              (if (> (string.string-length pdb-output) 0)
                (normalize-host-path pdb-output (& step.path-mode))
                (replace-extension (& step.artifacts.primary-out) ".pdb"))]
            (when
              (not (safe-host-path? (& private-pdb) (& step.path-mode)))
              (return
                (plan.reject
                  (plan.InvalidOutputPath)
                  ordinal
                  "private PDB output path is unsafe")))
            (set! step.artifacts.pdb-path (string.copy (& private-pdb)))
            (set! step.artifacts.pdb-altpath (string.copy (& ref.relative)))
            (arg! step "/DEBUG")
            (arg! step (& (str_cat.str-cat "/PDB:" private-pdb)))
            (arg!
              step
              (&
                (str_cat.str-cat "/PDBALTPATH:" (string.copy (& ref.relative)))))
            (plan.ExternalFine))])]))

(define (emit-hardening!
  [step : (&mut s WindowsExternalStep)]
  [row : (& r n.HardeningRow)]
  [freestanding : bool]
  [ordinal : i64]) : plan.ExternalCheck
  (let
    [required : bool
      (match row.requirement
        [(n.Required) true]
        [_ false])]
    [forbidden : bool
      (match row.requirement
        [(n.Forbidden) true]
        [_ false])]
    (match (& row.feature)
      [(n.AddressRandomization)
        (cond
          [required
            (if freestanding
              (return
                (plan.reject
                  (plan.UnsupportedProfile)
                  ordinal
                  "freestanding Windows contract requires /DYNAMICBASE:NO"))
              (begin
                (arg! step "/DYNAMICBASE")
                (arg! step "/HIGHENTROPYVA")))]
          [forbidden (arg! step "/DYNAMICBASE:NO")]
          [else
            (when
              freestanding
              (return
                (plan.reject
                  (plan.UnsupportedProfile)
                  ordinal
                  "freestanding Windows contract requires /DYNAMICBASE:NO")))])]
      [(n.NoExecute)
        (cond
          [required (arg! step "/NXCOMPAT")]
          [forbidden (arg! step "/NXCOMPAT:NO")]
          [else unit])]
      [(n.ControlFlowGuard)
        (cond
          [required (arg! step "/GUARD:CF")]
          [forbidden (arg! step "/GUARD:NO")]
          [else unit])]
      [(n.Cet) (when required (arg! step "/CETCOMPAT"))]
      [(n.EhContinuation) (when required (arg! step "/GUARD:EHCONT"))]
      [(or (n.Relro) (n.NonExecutableStack) (n.PositionIndependent)
           (n.StackProtector))
        (when
          required
          (return
            (plan.reject
              (plan.UnsupportedEvent)
              ordinal
              "hardening feature has no Windows PE linker control")))]))
  (plan.ExternalFine))

(define (check-common
  [input : (& i n.NativeLinkSemanticInput)]
  [roots : (& r (__tl_dyn-array n.NativeRootBinding))]
  [tool : (& t WindowsToolBinding)]
  [env : (& e (__tl_dyn-array plan.ExternalEnvRow))]
  [cwd : (& c str)]
  [output : (& out str)]
  [role : WindowsToolRole]
  [mode : (& m WindowsPathMode)]) : plan.ExternalCheck
  (match (check-path-mode mode)
    [(plan.ExternalReject why) (return (plan.ExternalReject why))]
    [_ unit])
  (when
    (not (safe-host-path? output mode))
    (return (plan.reject (plan.InvalidOutputPath) -1 "output path is unsafe")))
  (when
    (not (safe-host-path? cwd mode))
    (return
      (plan.reject
        (plan.InvalidOutputPath)
        -1
        "private working directory path must be a safe absolute path")))
  (match (plan.admit input)
    [(plan.ExternalReject why) (return (plan.ExternalReject why))]
    [_ unit])
  (match input.profile.target
    [(n.WindowsX86_64) unit]
    [_
      (return
        (plan.reject
          (plan.UnsupportedProfile)
          -1
          "profile target is not windows-x86_64"))])
  (match input.profile.abi
    [(n.WindowsAMD64) unit]
    [_
      (return
        (plan.reject
          (plan.UnsupportedProfile)
          -1
          "profile ABI is not Windows AMD64"))])
  (match (check-tool tool (& role) (& input.profile) mode)
    [(plan.ExternalReject why) (return (plan.ExternalReject why))]
    [_ unit])
  (match (check-env env mode)
    [(plan.ExternalReject why) (return (plan.ExternalReject why))]
    [_ unit])
  (check-roots roots mode))

(define (same-output?
  [a : (& a n.NativeOutputKind)]
  [b : (& b n.NativeOutputKind)]) : bool
  (= (output-index a) (output-index b)))

(define (output-index [output : (& o n.NativeOutputKind)]) : i64
  (match output
    [(n.Relocatable) 0]
    [(n.FreestandingStaticExecutable) 1]
    [(n.StaticExecutable) 2]
    [(n.StaticPieExecutable) 3]
    [(n.PieExecutable) 4]
    [(n.DynamicExecutable) 5]
    [(n.StaticArchive) 6]
    [(n.ElfSharedObject) 7]
    [(n.PeDll) 8]
    [(n.MicrosoftImportLibrary) 9]))

;: Render a deterministic Windows archiver plan (`MsvcLib` or `LlvmAr`) for a
;: `StaticArchive` (object members) or `MicrosoftImportLibrary` (`MsvcLib` + `.def`).
(define (render-archive [request : (& q WindowsLinkRequest)]) : WindowsPlanResult
  (let
    [manifest : (& q n.NativeLinkManifest) (& request.input.manifest)]
    [profile : (& q n.NativeToolchainProfile) (& request.input.profile)]
    (match (check-common
      (& request.input)
      (& request.roots)
      (& request.tool)
      (& request.env)
      (& request.cwd)
      (& request.output)
      (WindowsArchiver)
      (& request.path-mode))
      [(plan.ExternalReject why) (return (WindowsRejected why))]
      [_ unit])
    (let
      [is-import-lib : bool
        (match manifest.output
          [(n.StaticArchive) false]
          [(n.MicrosoftImportLibrary) true]
          [_
            (return
              (WindowsRejected
                (plan.ExternalRejection
                  (plan.UnsupportedOutput)
                  -1
                  "Windows archiver plans only build static archives or import libraries")))])]
      (when
        (and
          is-import-lib
          (match request.tool.flavor
            [(LlvmAr) true]
            [_ false]))
        (return
          (WindowsRejected
            (plan.ExternalRejection
              (plan.ToolMismatch)
              -1
              "llvm-ar cannot create a Microsoft import library from a DEF file"))))
      (let
        [step : WindowsExternalStep
          (new-step
            (WindowsArchiver)
            (& request.tool)
            (& request.env)
            (& request.cwd)
            (& request.roots)
            (array-length (& manifest.events))
            (& request.output)
            true
            false
            (clone.deep request.path-mode))]
        [def-seen : bool false]
        (match (profile-tool! (&mut step) profile)
          [(plan.ExternalReject why) (return (WindowsRejected why))]
          [_ unit])
        (match request.tool.flavor
          [(MsvcLib)
            (arg! (&mut step) "/NOLOGO")
            (arg! (&mut step) "/MACHINE:X64")
            (arg! (&mut step) "/Brepro")
            (arg!
              (&mut step)
              (&
                (str_cat.str-cat
                  "/OUT:"
                  (string.copy (& step.artifacts.primary-out)))))
            (when
              is-import-lib
              (set!
                step.artifacts.implib-path
                (string.copy (& step.artifacts.primary-out)))
              (set!
                step.artifacts.exp-path
                (replace-extension (& step.artifacts.primary-out) ".exp")))]
          [_
            ;; llvm-ar deterministic COFF archive
            (let
              [primary : String (string.copy (& step.artifacts.primary-out))]
              (arg! (&mut step) "--format=coff")
              (arg! (&mut step) "rcsD")
              (arg! (&mut step) (& primary)))])
        (for [i (iterator.range 0 (array-length (& manifest.events)))]
          (let
            [event : (& q n.NativeLinkEvent) (& (array-ref manifest.events i))]
            [ordinal : i64 (cast event.ordinal : i64)]
            [checked : plan.ExternalCheck
              (match (& event.payload)
                [(n.FileInput path)
                  (if is-import-lib
                    (plan.reject
                      (plan.UnsupportedEvent)
                      ordinal
                      "import library archive jobs take a DEF file, not object members")
                    (match path.kind
                      [(n.ObjectFile)
                        (match (resolve-file!
                          (&mut step)
                          (& request.roots)
                          path
                          ordinal)
                          [(ResolveFailed why) (plan.ExternalReject why)]
                          [(ResolvedHost host)
                            (arg! (&mut step) (& host))
                            (plan.ExternalFine)])]
                      [_
                        (plan.reject
                          (plan.UnsupportedEvent)
                          ordinal
                          "Windows static archive members must be COFF objects")]))]
                [(n.DefinitionInput path)
                  (if (not is-import-lib)
                    (plan.reject
                      (plan.UnsupportedEvent)
                      ordinal
                      "DEF input requires MicrosoftImportLibrary output")
                    (if def-seen
                      (plan.reject
                        (plan.UnsupportedEvent)
                        ordinal
                        "duplicate DEF input")
                      (match (resolve-file!
                        (&mut step)
                        (& request.roots)
                        path
                        ordinal)
                        [(ResolveFailed why) (plan.ExternalReject why)]
                        [(ResolvedHost host)
                          (set! def-seen true)
                          (arg! (&mut step) (& (str_cat.str-cat "/DEF:" host)))
                          (plan.ExternalFine)])))]
                [(n.ExternalArgument _)
                  (plan.reject
                    (plan.UnsafeArgument)
                    ordinal
                    "ExternalCompatibilityArg is rejected fail-closed on Windows")]
                [(n.Control control)
                  (match control
                    [(n.EntryControl (n.NoEntry)) (plan.ExternalFine)]
                    [(n.StartupControl (n.NoStartup)) (plan.ExternalFine)]
                    [(or (n.UnresolvedControl _)
                         (n.ExportsControl (n.ExplicitExports))
                         (n.SectionGcControl (n.KeepAllSections))
                         (n.DebugControl _)
                         (n.InterpreterControl (n.NoInterpreter))
                         (n.WindowsImageControl _) (n.HardeningControl _))
                      (plan.ExternalFine)]
                    [_
                      (plan.reject
                        (plan.UnsupportedEvent)
                        ordinal
                        "control cannot apply to a Windows archive")])]
                [_
                  (plan.reject
                    (plan.UnsupportedEvent)
                    ordinal
                    "event is not supported by Windows archiver plans")])]
            (match checked
              [(plan.ExternalReject why) (return (WindowsRejected why))]
              [_ unit])))
        (when
          (and is-import-lib (not def-seen))
          (return
            (WindowsRejected
              (plan.ExternalRejection
                (plan.UnsupportedEvent)
                -1
                "MicrosoftImportLibrary requires a DefinitionInput event"))))
        (WindowsPlanned step)))))

;: Render a deterministic Windows assembler plan (`ClangGnuAsm`).
(define (render-assemble [request : (& q WindowsAssembleRequest)]) : WindowsPlanResult
  (match (check-path-mode (& request.path-mode))
    [(plan.ExternalReject why) (return (WindowsRejected why))]
    [_ unit])
  (match request.profile.target
    [(n.WindowsX86_64) unit]
    [_
      (return
        (WindowsRejected
          (plan.ExternalRejection
            (plan.UnsupportedProfile)
            -1
            "assembler profile target is not windows-x86_64")))])
  (when
    (not (safe-host-path? (& request.output) (& request.path-mode)))
    (return
      (WindowsRejected
        (plan.ExternalRejection
          (plan.InvalidOutputPath)
          -1
          "assembler output path is unsafe"))))
  (when
    (not (safe-host-path? (& request.cwd) (& request.path-mode)))
    (return
      (WindowsRejected
        (plan.ExternalRejection
          (plan.InvalidOutputPath)
          -1
          "private working directory path must be a safe absolute path"))))
  (match (check-tool
    (& request.tool)
    (& (WindowsAssembler))
    (& request.profile)
    (& request.path-mode))
    [(plan.ExternalReject why) (return (WindowsRejected why))]
    [_ unit])
  (match (check-env (& request.env) (& request.path-mode))
    [(plan.ExternalReject why) (return (WindowsRejected why))]
    [_ unit])
  (match (check-roots (& request.roots) (& request.path-mode))
    [(plan.ExternalReject why) (return (WindowsRejected why))]
    [_ unit])
  (let
    [step : WindowsExternalStep
      (new-step
        (WindowsAssembler)
        (& request.tool)
        (& request.env)
        (& request.cwd)
        (& request.roots)
        1
        (& request.output)
        true
        false
        (clone.deep request.path-mode))]
    (match (profile-tool! (&mut step) (& request.profile))
      [(plan.ExternalReject why) (return (WindowsRejected why))]
      [_ unit])
    ;; clang GNU-style assembler driver for x86_64-pc-windows-msvc COFF output.
    (let
      [primary : String (string.copy (& step.artifacts.primary-out))]
      (arg! (&mut step) "-x")
      (arg! (&mut step) "assembler")
      (arg! (&mut step) "-c")
      (arg! (&mut step) "--target=x86_64-pc-windows-msvc")
      (arg! (&mut step) "-o")
      (arg! (&mut step) (& primary)))
    (match (resolve-file! (&mut step) (& request.roots) (& request.source) -1)
      [(ResolveFailed why) (WindowsRejected why)]
      [(ResolvedHost host)
        (arg! (&mut step) (& host))
        (WindowsPlanned step)])))

;: Render a deterministic Windows external link plan (`MsvcLink` or `LldLink`),
;: or dispatch `StaticArchive` / `MicrosoftImportLibrary` to `render-archive`
;: when invoked with an archiver flavor.
(define (render [request : (& q WindowsLinkRequest)]) : WindowsPlanResult
  (let
    [manifest : (& q n.NativeLinkManifest) (& request.input.manifest)]
    [profile : (& q n.NativeToolchainProfile) (& request.input.profile)]
    (match manifest.output
      [(or (n.StaticArchive) (n.MicrosoftImportLibrary))
        (return (render-archive request))]
      [_ unit])
    (match (check-common
      (& request.input)
      (& request.roots)
      (& request.tool)
      (& request.env)
      (& request.cwd)
      (& request.output)
      (WindowsLinker)
      (& request.path-mode))
      [(plan.ExternalReject why) (return (WindowsRejected why))]
      [_ unit])
    (let
      [freestanding : bool
        (match profile.runtime
          [(n.CompilerFreestanding) true]
          [(or (n.MsvcRuntime) (n.UcrtRuntime)) false]
          [_
            (return
              (WindowsRejected
                (plan.ExternalRejection
                  (plan.UnsupportedProfile)
                  -1
                  "Windows linker plans require CompilerFreestanding, MsvcRuntime or UcrtRuntime")))])]
      [is-dll : bool
        (match manifest.output
          [(n.FreestandingStaticExecutable)
            (when
              (not freestanding)
              (return
                (WindowsRejected
                  (plan.ExternalRejection
                    (plan.UnsupportedProfile)
                    -1
                    "freestanding executable requires CompilerFreestanding profile"))))
            false]
          [(n.StaticExecutable)
            (when
              freestanding
              (return
                (WindowsRejected
                  (plan.ExternalRejection
                    (plan.UnsupportedProfile)
                    -1
                    "C-runtime executable requires an explicit sealed MsvcRuntime/UcrtRuntime profile"))))
            false]
          [(n.PeDll)
            (when
              freestanding
              (return
                (WindowsRejected
                  (plan.ExternalRejection
                    (plan.UnsupportedProfile)
                    -1
                    "PE DLL requires an explicit sealed MsvcRuntime/UcrtRuntime profile"))))
            true]
          [_
            (return
              (WindowsRejected
                (plan.ExternalRejection
                  (plan.UnsupportedOutput)
                  -1
                  "unsupported Windows PE linker output kind")))])]
      (when
        (not freestanding)
        (when
          (or
            (!= (array-length (& profile.outputs)) 1)
            (not
              (same-output?
                (& (array-ref profile.outputs 0))
                (& manifest.output))))
          (return
            (WindowsRejected
              (plan.ExternalRejection
                (plan.UnsupportedProfile)
                -1
                "sealed Windows C profile must declare exactly the requested output kind")))))
      (let
        [allow-drectve : bool
          (and
            (not freestanding)
            (capability-supported? profile (n.Directives)))]
        [step : WindowsExternalStep
          (new-step
            (WindowsLinker)
            (& request.tool)
            (& request.env)
            (& request.cwd)
            (& request.roots)
            (array-length (& manifest.events))
            (& request.output)
            true
            allow-drectve
            (clone.deep request.path-mode))]
        [whole-archive-depth : i64 0]
        [saw-entry : bool false]
        [saw-image : bool false]
        [saw-debug : bool false]
        [saw-section-gc : bool false]
        [saw-aslr : bool false]
        [def-seen : bool false]
        [exports-seen : bool false]
        (when
          (not freestanding)
          (seed-crt-drectve-policy! (&mut step.drectve) profile))
        (match (profile-tool! (&mut step) profile)
          [(plan.ExternalReject why) (return (WindowsRejected why))]
          [_ unit])
        ;; Pin every byte-affecting linker default before ordered manifest events.
        (arg! (&mut step) "/NOLOGO")
        (arg! (&mut step) "/MACHINE:X64")
        (arg! (&mut step) "/INCREMENTAL:NO")
        (arg! (&mut step) "/Brepro")
        (arg! (&mut step) "/NODEFAULTLIB")
        (arg!
          (&mut step)
          (&
            (str_cat.str-cat
              "/OUT:"
              (string.copy (& step.artifacts.primary-out)))))
        (when
          is-dll
          (let
            [implib : String
              (if (> (string.string-length (& request.implib-output)) 0)
                (normalize-host-path
                  (& request.implib-output)
                  (& step.path-mode))
                (replace-extension (& step.artifacts.primary-out) ".lib"))]
            (when
              (not (safe-host-path? (& implib) (& step.path-mode)))
              (return
                (WindowsRejected
                  (plan.ExternalRejection
                    (plan.InvalidOutputPath)
                    -1
                    "private import library output path is unsafe"))))
            (set! step.artifacts.implib-path (string.copy (& implib)))
            (set! step.artifacts.exp-path (replace-extension (& implib) ".exp"))
            (arg! (&mut step) "/DLL")
            (arg! (&mut step) (& (str_cat.str-cat "/IMPLIB:" implib)))))
        ;; Render every manifest event at its own ordinal position.
        (for [i (iterator.range 0 (array-length (& manifest.events)))]
          (let
            [event : (& q n.NativeLinkEvent) (& (array-ref manifest.events i))]
            [ordinal : i64 (cast event.ordinal : i64)]
            [checked : plan.ExternalCheck
              (match (& event.payload)
                [(n.FileInput path)
                  (match path.kind
                    [(or (n.ObjectFile) (n.StaticArchiveFile)
                         (n.ImportLibraryFile))
                      (match (resolve-file!
                        (&mut step)
                        (& request.roots)
                        path
                        ordinal)
                        [(ResolveFailed why) (plan.ExternalReject why)]
                        [(ResolvedHost host)
                          (if (and
                            (> whole-archive-depth 0)
                            (match path.kind
                              [(n.StaticArchiveFile) true]
                              [_ false]))
                            (arg!
                              (&mut step)
                              (& (str_cat.str-cat "/WHOLEARCHIVE:" host)))
                            (arg! (&mut step) (& host)))
                          (plan.ExternalFine)])]
                    [_
                      (plan.reject
                        (plan.UnsupportedEvent)
                        ordinal
                        "file kind is not a Windows PE/COFF link input")])]
                [(n.ProfileFileInput _ path as-needed)
                  (cond
                    [freestanding
                      (plan.reject
                        (plan.UnsupportedProfile)
                        ordinal
                        "profile C-runtime inputs require a sealed MsvcRuntime/UcrtRuntime profile")]
                    [as-needed
                      (plan.reject
                        (plan.UnsupportedEvent)
                        ordinal
                        "as-needed profile inputs are not supported on Windows PE")]
                    [else
                      (match (resolve-file!
                        (&mut step)
                        (& request.roots)
                        path
                        ordinal)
                        [(ResolveFailed why) (plan.ExternalReject why)]
                        [(ResolvedHost host)
                          (arg! (&mut step) (& host))
                          (plan.ExternalFine)])])]
                [(n.DefinitionInput path)
                  (cond
                    [freestanding
                      (plan.reject
                        (plan.UnsupportedProfile)
                        ordinal
                        "DEF inputs require an explicit sealed Windows C profile")]
                    [def-seen
                      (plan.reject
                        (plan.UnsupportedEvent)
                        ordinal
                        "duplicate DEF input")]
                    [else
                      (match (resolve-file!
                        (&mut step)
                        (& request.roots)
                        path
                        ordinal)
                        [(ResolveFailed why) (plan.ExternalReject why)]
                        [(ResolvedHost host)
                          (set! def-seen true)
                          (when
                            (=
                              (string.string-length
                                (& step.artifacts.implib-path))
                              0)
                            (let
                              [implib : String
                                (if (>
                                  (string.string-length
                                    (& request.implib-output))
                                  0)
                                  (normalize-host-path
                                    (& request.implib-output)
                                    (& step.path-mode))
                                  (replace-extension
                                    (& step.artifacts.primary-out)
                                    ".lib"))]
                              (when
                                (not
                                  (safe-host-path?
                                    (& implib)
                                    (& step.path-mode)))
                                (return
                                  (WindowsRejected
                                    (plan.ExternalRejection
                                      (plan.InvalidOutputPath)
                                      ordinal
                                      "private import library output path is unsafe"))))
                              (set!
                                step.artifacts.implib-path
                                (string.copy (& implib)))
                              (set!
                                step.artifacts.exp-path
                                (replace-extension (& implib) ".exp"))
                              (arg!
                                (&mut step)
                                (& (str_cat.str-cat "/IMPLIB:" implib)))))
                          (arg! (&mut step) (& (str_cat.str-cat "/DEF:" host)))
                          (plan.ExternalFine)])])]
                [(n.ResourceInput path)
                  (match (resolve-file!
                    (&mut step)
                    (& request.roots)
                    path
                    ordinal)
                    [(ResolveFailed why) (plan.ExternalReject why)]
                    [(ResolvedHost host)
                      (when
                        (=
                          (string.string-length
                            (& step.artifacts.manifest-res-path))
                          0)
                        (set!
                          step.artifacts.manifest-res-path
                          (string.copy (& host))))
                      (arg! (&mut step) (& host))
                      (plan.ExternalFine)])]
                [(n.BeginWholeArchive _)
                  (set! whole-archive-depth (+ whole-archive-depth 1))
                  (plan.ExternalFine)]
                [(n.EndWholeArchive _)
                  (if (> whole-archive-depth 0)
                    (begin
                      (set! whole-archive-depth (- whole-archive-depth 1))
                      (plan.ExternalFine))
                    (plan.reject
                      (plan.UnsupportedScope)
                      ordinal
                      "unmatched EndWholeArchive"))]
                [(n.ForcedUndefined name)
                  (if (safe-symbol? name)
                    (begin
                      (svec.push-ref!
                        (&mut step.drectve.admitted-includes)
                        (string.copy name))
                      (arg!
                        (&mut step)
                        (& (str_cat.str-cat "/INCLUDE:" (string.copy name))))
                      (plan.ExternalFine))
                    (plan.reject
                      (plan.UnsafeArgument)
                      ordinal
                      "unsafe forced-undefined symbol"))]
                [(n.RetainedRoot kind name)
                  (match kind
                    [(n.RetainSymbol)
                      (if (safe-symbol? name)
                        (begin
                          (svec.push-ref!
                            (&mut step.drectve.admitted-includes)
                            (string.copy name))
                          (arg!
                            (&mut step)
                            (& (str_cat.str-cat "/INCLUDE:" (string.copy name))))
                          (plan.ExternalFine))
                        (plan.reject
                          (plan.UnsafeArgument)
                          ordinal
                          "unsafe retained symbol"))]
                    [(n.RetainSection)
                      (plan.reject
                        (plan.UnsupportedEvent)
                        ordinal
                        "section retention has no Windows linker flag")])]
                [(n.DefaultLibrary action name)
                  (match action
                    [(n.SuppressAllDefaultLibraries)
                      (add-expected-object-directive!
                        (&mut step.drectve)
                        (& event.provenance)
                        1
                        ""
                        "")
                      (plan.ExternalFine)]
                    [(n.SuppressDefaultLibrary)
                      (if (safe-token? name)
                        (begin
                          (svec.push-ref!
                            (&mut step.drectve.admitted-nodefaultlibs)
                            (string.copy name))
                          (add-expected-object-directive!
                            (&mut step.drectve)
                            (& event.provenance)
                            2
                            (string.copy name)
                            "")
                          (arg!
                            (&mut step)
                            (&
                              (str_cat.str-cat
                                "/NODEFAULTLIB:"
                                (string.copy name))))
                          (plan.ExternalFine))
                        (plan.reject
                          (plan.UnsafeArgument)
                          ordinal
                          "unsafe default library suppression name"))]
                    [(n.InsertDefaultLibrary)
                      (plan.reject
                        (plan.UnsupportedEvent)
                        ordinal
                        "bare default-library lookup is forbidden on the sealed Windows path; use a rooted FileInput or ProfileFileInput")])]
                [(n.Directive directive)
                  (match directive
                    [(n.IncludeDirective name)
                      (if (safe-symbol? name)
                        (begin
                          (svec.push-ref!
                            (&mut step.drectve.admitted-includes)
                            (string.copy name))
                          (add-expected-object-directive!
                            (&mut step.drectve)
                            (& event.provenance)
                            3
                            (string.copy name)
                            "")
                          (arg!
                            (&mut step)
                            (& (str_cat.str-cat "/INCLUDE:" (string.copy name))))
                          (plan.ExternalFine))
                        (plan.reject
                          (plan.UnsafeArgument)
                          ordinal
                          "unsafe /INCLUDE directive symbol"))]
                    [(n.AlternateNameDirective from to)
                      (if (and (safe-symbol? from) (safe-symbol? to))
                        (begin
                          (add-drectve-altname!
                            (&mut step.drectve)
                            (string.copy from)
                            (string.copy to))
                          (add-expected-object-directive!
                            (&mut step.drectve)
                            (& event.provenance)
                            5
                            (string.copy from)
                            (string.copy to))
                          (arg!
                            (&mut step)
                            (&
                              (str_cat.str-cat
                                "/ALTERNATENAME:"
                                (string.copy from)
                                "="
                                (string.copy to))))
                          (plan.ExternalFine))
                        (plan.reject
                          (plan.UnsafeArgument)
                          ordinal
                          "unsafe /ALTERNATENAME directive symbol"))]
                    [(n.MergeSectionDirective from to)
                      (if (and (safe-symbol? from) (safe-symbol? to))
                        (begin
                          (arg!
                            (&mut step)
                            (&
                              (str_cat.str-cat
                                "/MERGE:"
                                (string.copy from)
                                "="
                                (string.copy to))))
                          (plan.ExternalFine))
                        (plan.reject
                          (plan.UnsafeArgument)
                          ordinal
                          "unsafe /MERGE directive section"))]
                    [(n.SectionAttributesDirective name attrs)
                      (let
                        [flags : String (section-attr-flags attrs)]
                        (if (and
                          (safe-symbol? name)
                          (> (string.string-length (& flags)) 0))
                          (begin
                            (arg!
                              (&mut step)
                              (&
                                (str_cat.str-cat
                                  "/SECTION:"
                                  (string.copy name)
                                  ","
                                  flags)))
                            (plan.ExternalFine))
                          (plan.reject
                            (plan.UnsafeArgument)
                            ordinal
                            "unsafe /SECTION directive")))]
                    [(n.AliasDirective _ _)
                      (plan.reject
                        (plan.UnsupportedEvent)
                        ordinal
                        "AliasDirective has no Windows COFF flag; use AlternateNameDirective")])]
                [(n.Export exp)
                  (if freestanding
                    (plan.reject
                      (plan.UnsupportedProfile)
                      ordinal
                      "PE exports require an explicit sealed Windows C profile")
                    (match (render-export-spec exp ordinal)
                      [(ResolveFailed why) (plan.ExternalReject why)]
                      [(ResolvedHost spec)
                        (set! exports-seen true)
                        (svec.push-ref!
                          (&mut step.drectve.admitted-exports)
                          (string.copy (& spec)))
                        (add-expected-object-directive!
                          (&mut step.drectve)
                          (& event.provenance)
                          4
                          (string.copy (& spec))
                          "")
                        (arg! (&mut step) (& (str_cat.str-cat "/EXPORT:" spec)))
                        (plan.ExternalFine)]))]
                [(n.SystemImportRequest req)
                  (if freestanding
                    (if (win_imports.freestanding-core-import?
                      (& req.dll)
                      (& req.symbol))
                      (plan.ExternalFine)
                      (plan.reject
                        (plan.UnsupportedEvent)
                        ordinal
                        (str_cat.str-cat
                          "system import "
                          (string.copy (& req.dll))
                          "!"
                          (string.copy (& req.symbol))
                          " is outside the freestanding 12-symbol kernel32+ntdll allowlist")))
                    (plan.ExternalFine))]
                [(n.RuntimeRoot _) (plan.ExternalFine)]
                [(n.LibraryLookup _)
                  (plan.reject
                    (plan.UnsupportedEvent)
                    ordinal
                    "bare library names are forbidden on the sealed Windows path; pass an absolute rooted FileInput")]
                [(n.SearchRoot _)
                  (plan.reject
                    (plan.UnsupportedEvent)
                    ordinal
                    "library search directories are forbidden on the sealed Windows path; pass absolute rooted input paths")]
                [(n.ExternalArgument _)
                  (plan.reject
                    (plan.UnsafeArgument)
                    ordinal
                    "ExternalCompatibilityArg is rejected fail-closed on Windows")]
                [(or (n.BeginGroup _) (n.EndGroup _) (n.BeginPreference _ _)
                     (n.EndPreference _))
                  (plan.reject
                    (plan.UnsupportedScope)
                    ordinal
                    "ELF group/preference scopes are not supported on Windows PE")]
                [(n.VersionMapInput _)
                  (plan.reject
                    (plan.UnsupportedEvent)
                    ordinal
                    "ELF version maps are not supported on Windows PE")]
                [(n.Control control)
                  (match control
                    [(n.EntryControl policy)
                      (set! saw-entry true)
                      (match policy
                        [(n.NoEntry)
                          (if freestanding
                            (plan.reject
                              (plan.UnsupportedProfile)
                              ordinal
                              "freestanding Windows contract requires _tl_start entry")
                            (begin
                              (arg! (&mut step) "/NOENTRY")
                              (plan.ExternalFine)))]
                        [(or (n.CompilerEntry name) (n.RuntimeEntry name)
                             (n.NamedEntry name))
                          (cond
                            [(not (safe-symbol? name))
                              (plan.reject
                                (plan.UnsafeArgument)
                                ordinal
                                "unsafe entry symbol")]
                            [(and
                                freestanding
                                (not
                                  (string.eq
                                    name
                                    (& runtime_bindings.windows-process-entry))))
                              (plan.reject
                                (plan.UnsupportedProfile)
                                ordinal
                                "freestanding Windows contract requires _tl_start entry")]
                            [else
                              (arg!
                                (&mut step)
                                (&
                                  (str_cat.str-cat "/ENTRY:" (string.copy name))))
                              (plan.ExternalFine)])])]
                    [(n.StartupControl policy)
                      (match policy
                        [(n.CompilerStartup _)
                          (if freestanding
                            (plan.ExternalFine)
                            (plan.reject
                              (plan.UnsupportedProfile)
                              ordinal
                              "compiler startup cannot be used with a C-runtime profile"))]
                        [(or (n.CrtStartup _) (n.ProfileStartup))
                          (if freestanding
                            (plan.reject
                              (plan.UnsupportedProfile)
                              ordinal
                              "C startup requires an explicit sealed Windows C profile")
                            (plan.ExternalFine))]
                        [(n.NoStartup)
                          (if freestanding
                            (plan.reject
                              (plan.UnsupportedProfile)
                              ordinal
                              "freestanding Windows contract requires compiler startup")
                            (plan.ExternalFine))])]
                    [(n.UnresolvedControl policy)
                      (match policy
                        [(n.RejectUnresolved) (plan.ExternalFine)]
                        [_
                          (plan.reject
                            (plan.UnsupportedEvent)
                            ordinal
                            "Windows PE links require all symbols to resolve")])]
                    [(n.SectionGcControl policy)
                      (set! saw-section-gc true)
                      (match policy
                        [(n.CollectUnusedSections)
                          (arg! (&mut step) "/OPT:REF")
                          (plan.ExternalFine)]
                        [(n.KeepAllSections)
                          (arg! (&mut step) "/OPT:NOREF")
                          (plan.ExternalFine)])]
                    [(n.ExportsControl policy)
                      (match policy
                        [(n.ExplicitExports) (plan.ExternalFine)]
                        [_
                          (plan.reject
                            (plan.UnsupportedEvent)
                            ordinal
                            "Windows PE uses explicit exports (/EXPORT or /DEF)")])]
                    [(n.WindowsImageControl image)
                      (set! saw-image true)
                      (emit-windows-image!
                        (&mut step)
                        image
                        freestanding
                        ordinal)]
                    [(n.DebugControl debug)
                      (set! saw-debug true)
                      (emit-debug!
                        (&mut step)
                        debug
                        (& request.pdb-output)
                        ordinal)]
                    [(n.HardeningControl row)
                      (match row.feature
                        [(n.AddressRandomization) (set! saw-aslr true)]
                        [_ unit])
                      (emit-hardening! (&mut step) row freestanding ordinal)]
                    [(or (n.SonameControl _) (n.InterpreterControl _)
                         (n.RpathControl _) (n.RunpathControl _))
                      (plan.reject
                        (plan.UnsupportedEvent)
                        ordinal
                        "ELF-only control is not supported on Windows PE")])])]
            (match checked
              [(plan.ExternalReject why) (return (WindowsRejected why))]
              [_ unit])))
        ;; Emit pinned profile defaults for any control not explicitly overridden.
        (unless saw-section-gc (arg! (&mut step) "/OPT:REF"))
        (unless
          saw-entry
          (match (& profile.entry)
            [(or (n.CompilerEntry name) (n.RuntimeEntry name)
                 (n.NamedEntry name))
              (arg!
                (&mut step)
                (& (str_cat.str-cat "/ENTRY:" (string.copy name))))]
            [(n.NoEntry)
              (when
                freestanding
                (return
                  (WindowsRejected
                    (plan.ExternalRejection
                      (plan.UnsupportedProfile)
                      -1
                      "freestanding Windows contract requires _tl_start entry"))))
              (arg! (&mut step) "/NOENTRY")]))
        (unless
          saw-image
          (match (emit-windows-image!
            (&mut step)
            (& profile.windows)
            freestanding
            -1)
            [(plan.ExternalReject why) (return (WindowsRejected why))]
            [_ unit]))
        (unless
          saw-debug
          (match (emit-debug!
            (&mut step)
            (& profile.debug)
            (& request.pdb-output)
            -1)
            [(plan.ExternalReject why) (return (WindowsRejected why))]
            [_ unit]))
        (unless
          saw-aslr
          (for [i (iterator.range 0 (array-length (& profile.hardening)))]
            (let
              [row : (& q n.HardeningRow) (& (array-ref profile.hardening i))]
              (match row.feature
                [(n.AddressRandomization)
                  (match (emit-hardening! (&mut step) row freestanding -1)
                    [(plan.ExternalReject why) (return (WindowsRejected why))]
                    [_ unit])]
                [_ unit]))))
        ;; If exports were emitted on an executable without /DEF, record its
        ;; generated import library and .exp side artifacts too.
        (when
          (and
            exports-seen
            (= (string.string-length (& step.artifacts.implib-path)) 0))
          (let
            [implib : String
              (if (> (string.string-length (& request.implib-output)) 0)
                (normalize-host-path
                  (& request.implib-output)
                  (& step.path-mode))
                (replace-extension (& step.artifacts.primary-out) ".lib"))]
            (when
              (not (safe-host-path? (& implib) (& step.path-mode)))
              (return
                (WindowsRejected
                  (plan.ExternalRejection
                    (plan.InvalidOutputPath)
                    -1
                    "private import library output path is unsafe"))))
            (set! step.artifacts.implib-path (string.copy (& implib)))
            (set! step.artifacts.exp-path (replace-extension (& implib) ".exp"))
            (arg! (&mut step) (& (str_cat.str-cat "/IMPLIB:" implib)))))
        (WindowsPlanned step)))))