(import native_link_manifest_types as n)
(import native_link_manifest_profiles as profiles)
(import toolchain_profile_host as host)
(import toolchain_profile_probe as probe)
(import toolchain_profile_windows_import_types as t)
(import toolchain_profile_windows_vswhere as vswhere)
(import toolchain_profile_windows_discovery as discovery)
(import stdlib.clone)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat)
(import stdlib.test)
(import stdlib.vector)
(import (vector.vector String) as svec)

(define (packages [llvm : bool]) : String
  (str_cat.str-cat
    "\"packages\":[{\"id\":\"Microsoft.VisualStudio.Component.VC.Tools.x86.x64\",\"version\":\"17.14.36301\",\"type\":\"Component\"}"
    (if llvm
      ",{\"id\":\"Microsoft.VisualStudio.Component.VC.Llvm.Clang\",\"version\":\"17.14.36301\",\"type\":\"Component\"}"
      "")
    "]"))

(define (instance
  [id : String]
  [path : String]
  [product : String]
  [prerelease : String]
  [llvm : bool]) : String
  (str_cat.str-cat
    "{\"instanceId\":\""
    id
    "\",\"installationPath\":\""
    path
    "\",\"installationVersion\":\"17.14.36301.6\",\"productId\":\""
    product
    "\",\"isComplete\":true,\"isLaunchable\":true,\"isPrerelease\":"
    prerelease
    ",\"isRebootRequired\":false,\"displayName\":\"Visual Studio\","
    (packages llvm)
    "}"))

(define (community) : String
  (instance
    "a1b2c3d4"
    "C:\\\\Program Files\\\\Microsoft Visual Studio\\\\2022\\\\Community"
    "Microsoft.VisualStudio.Product.Community"
    "false"
    true))

(define (build-tools) : String
  (instance
    "0f9e8d7c"
    "C:\\\\BuildTools"
    "Microsoft.VisualStudio.Product.BuildTools"
    "false"
    false))

(define (preview) : String
  (instance
    "77777777"
    "D:\\\\VS\\\\Preview"
    "Microsoft.VisualStudio.Product.Enterprise"
    "true"
    false))

(define (with-packages [packages : String]) : String
  (str_cat.str-cat
    "{\"instanceId\":\"a1\",\"installationPath\":\"C:\\\\VS\",\"installationVersion\":\"17.1.2.3\",\"productId\":\"p\",\"isComplete\":true,\"isLaunchable\":true,\"isPrerelease\":false,\"packages\":["
    packages
    "]}"))

(define (parse [text : String] [llvm : bool] [prerelease : bool]) : vswhere.ResultVsInstances
  (vswhere.parse-instances
    (& text)
    (&
      (if llvm
        (t.FamilyLlvm)
        (t.FamilyMsvc)))
    prerelease))

(define (select
  [text : String]
  [llvm : bool]
  [prerelease : bool]
  [wanted : String]) : String
  (match (parse text llvm prerelease)
    [(ErrVsInstances message) message]
    [(OkVsInstances instances)
      (match (vswhere.select-instance (& instances) (& wanted))
        [(ErrVsInstance message) message]
        [(OkVsInstance chosen) (str_cat.str-cat "selected " chosen.id)])]))

(define (expect [actual : String] [expected : String]) : unit
  (test.assert-true
    (string.eq (& actual) (& expected))
    (str_cat.str-cat
      "expected `"
      (string.copy (& expected))
      "`, got `"
      actual
      "`")))

(define (rejects [text : String] [label : String]) : unit
  (test.assert-true
    (match (parse text false false)
      [(ErrVsInstances _) true]
      [_ false])
    label))

(test
  windows-vswhere-argv-is-fixed
  (let
    [argv : svec.Vec (vswhere.vswhere-argv (& (t.FamilyLlvm)) true)]
    [text : String ""]
    (for [i (iterator.range 0 (svec.len (& argv)))]
      (set! text (str_cat.str-cat text " " (svec.get (& argv) i ""))))
    (expect
      text
      " -products * -format json -utf8 -nologo -nocolor -include packages -requires Microsoft.VisualStudio.Component.VC.Tools.x86.x64 -requires Microsoft.VisualStudio.Component.VC.Llvm.Clang -prerelease")))

(test
  windows-vswhere-selects-exactly-one-instance
  (expect
    (select (str_cat.str-cat "[" (community) "]") false false "")
    "selected a1b2c3d4")
  (expect
    (select
      (str_cat.str-cat "[" (community) "," (build-tools) "]")
      false
      false
      "")
    "vswhere: several instances qualify; name one with --instance: 0f9e8d7c (C:\\BuildTools) a1b2c3d4 (C:\\Program Files\\Microsoft Visual Studio\\2022\\Community)")
  (expect
    (select
      (str_cat.str-cat "[" (build-tools) "," (community) "]")
      false
      false
      "c:\\buildtools")
    "selected 0f9e8d7c")
  (expect
    (select
      (str_cat.str-cat "[" (build-tools) "," (community) "]")
      true
      false
      "")
    "selected a1b2c3d4")
  (expect
    (select "[]" false false "")
    "vswhere: no complete, launchable instance has the required components")
  (expect
    (select (str_cat.str-cat "[" (preview) "]") false false "")
    "vswhere: no complete, launchable instance has the required components")
  (expect
    (select (str_cat.str-cat "[" (preview) "]") false true "")
    "selected 77777777")
  (expect
    (select (str_cat.str-cat "[" (community) "]") false false "deadbeef")
    "vswhere: the named instance is not an admitted candidate"))

(test
  windows-vswhere-accepts-repeated-package-ids
  (expect
    (select
      (str_cat.str-cat
        "["
        (with-packages
          "{\"id\":\"Microsoft.VisualStudio.Component.VC.Tools.x86.x64\",\"version\":\"17.14.36301\",\"chip\":\"x86\"},{\"id\":\"Microsoft.VisualStudio.Component.VC.Tools.x86.x64\",\"version\":\"17.14.36301\",\"chip\":\"x64\"},{\"id\":\"Microsoft.AspNetCore.SharedFramework.10.0.10.0.16\",\"version\":\"10.0.10\",\"chip\":\"x64\"},{\"id\":\"Microsoft.AspNetCore.SharedFramework.10.0.10.0.16\",\"version\":\"10.0.10\",\"chip\":\"x86\"}")
        "]")
      false
      false
      "")
    "selected a1"))

(test
  windows-vswhere-rejects-malformed-documents
  (rejects "{}" "not an array")
  (rejects "[" "truncated")
  (rejects
    (str_cat.str-cat "[" (community) "," (community) "]")
    "duplicate instance")
  (rejects
    (str_cat.str-cat
      "["
      (community)
      ","
      (instance
        "99999999"
        "c:\\\\program files\\\\microsoft visual studio\\\\2022\\\\community"
        "Microsoft.VisualStudio.Product.Community"
        "false"
        false)
      "]")
    "case-folded duplicate path")
  (rejects
    (str_cat.str-cat
      "["
      (instance "a1" "Program Files\\\\VS" "p" "false" false)
      "]")
    "relative path")
  (rejects
    (str_cat.str-cat
      "["
      (instance "a1" "C:\\\\VS\\\\..\\\\x" "p" "false" false)
      "]")
    "dot-dot component")
  (rejects "[{\"instanceId\":\"a1\",\"instanceId\":\"a2\"}]" "duplicate key")
  (rejects
    "[{\"instanceId\":\"a1\",\"installationPath\":\"C:\\\\VS\",\"installationVersion\":\"17.x\",\"productId\":\"p\",\"isComplete\":true,\"isLaunchable\":true,\"isPrerelease\":false,\"packages\":[]}]"
    "malformed version")
  (rejects
    "[{\"instanceId\":\"a1\",\"installationPath\":\"C:\\\\VS\",\"installationVersion\":\"17.1.2.3\",\"productId\":\"p\",\"isComplete\":\"yes\",\"isLaunchable\":true,\"isPrerelease\":false,\"packages\":[]}]"
    "mistyped state")
  (rejects
    "[{\"instanceId\":\"a1\",\"installationPath\":\"C:\\\\VS\",\"installationVersion\":\"17.1.2.3\",\"productId\":\"p\",\"isComplete\":true,\"isLaunchable\":true,\"isPrerelease\":false}]"
    "missing packages")
  (rejects
    (str_cat.str-cat "[" (with-packages "{\"id\":\"x\",\"id\":\"y\"}") "]")
    "package duplicate keys")
  (rejects
    (str_cat.str-cat "[" (with-packages "{\"id\":\"\"}") "]")
    "empty package id")
  (rejects
    (str_cat.str-cat "[" (with-packages "{\"id\":1}") "]")
    "non-string package id")
  (rejects (str_cat.str-cat "[" (with-packages "42") "]") "package not object")
  (rejects "[[[[[[[[1]]]]]]]]" "nesting cap"))

(test
  windows-default-toolset-version-is-strict
  (expect (discovery.default-version "14.44.35207\r\n") "14.44.35207")
  (expect (discovery.default-version "14.44.35207") "14.44.35207")
  (expect (discovery.default-version "14.44\n") "")
  (expect (discovery.default-version "14.44.35207 \n") "")
  (expect (discovery.default-version "14.44.35207\n\n") ""))

;; One AMD64 object: a 20-byte header, `count` section headers, then the
;; directive bytes shared by every `.drectve` header.
(define (object [directives : String] [count : i64] [name : String]) : (__tl_dyn-array
    u8)
  (let
    [size : i64 (string.string-length (& directives))]
    [raw : i64 (+ 20 (* 40 count))]
    [data : (__tl_dyn-array u8) (__tl_make-array u8 (+ raw size))]
    (set! (array-ref data 0) (cast 0x64 : u8))
    (set! (array-ref data 1) (cast 0x86 : u8))
    (set! (array-ref data 2) (cast count : u8))
    (for [s (iterator.range 0 count)]
      (let
        [h : i64 (+ 20 (* 40 s))]
        (for [k (iterator.range 0 (string.string-length (& name)))]
          (set!
            (array-ref data (+ h k))
            (cast (string.string-ref (& name) k) : u8)))
        (set! (array-ref data (+ h 16)) (cast (bit-and size 255) : u8))
        (set! (array-ref data (+ h 17)) (cast (shr size 8) : u8))
        (set! (array-ref data (+ h 20)) (cast (bit-and raw 255) : u8))
        (set! (array-ref data (+ h 21)) (cast (shr raw 8) : u8))
        (set! (array-ref data (+ h 37)) (cast 0x0a : u8))
        (set! (array-ref data (+ h 38)) (cast 0x10 : u8))))
    (for [k (iterator.range 0 size)]
      (set!
        (array-ref data (+ raw k))
        (cast (string.string-ref (& directives) k) : u8)))
    data))

(define (evidence [data : (__tl_dyn-array u8)]) : String
  (match (discovery.object-evidence 0 (& data))
    [(ErrEvidence message) message]
    [(OkEvidence row)
      (let
        [text : String "ok"]
        (for [i (iterator.range 0 (array-length (& row.default-libs)))]
          (set!
            text
            (str_cat.str-cat
              text
              " lib:"
              (string.copy (& (array-ref row.default-libs i))))))
        (for [i (iterator.range 0 (array-length (& row.mismatches)))]
          (set!
            text
            (str_cat.str-cat
              text
              " mismatch:"
              (string.copy (& (array-ref row.mismatches i))))))
        text)]))

(test
  windows-crt-probe-object-evidence
  (expect
    (evidence
      (object
        "   /DEFAULTLIB:\"MSVCRT\" /DEFAULTLIB:\"OLDNAMES\" "
        1
        ".drectve"))
    "ok lib:MSVCRT lib:OLDNAMES")
  (expect
    (evidence
      (object
        "/FAILIFMISMATCH:\"RuntimeLibrary=MD_DynamicRelease\" /DEFAULTLIB:msvcrt"
        1
        ".drectve"))
    "ok lib:msvcrt mismatch:RuntimeLibrary=MD_DynamicRelease")
  (expect
    (evidence (object "/DEFAULTLIB:MSVCRT" 1 ".text"))
    "probe object has no .drectve section")
  (expect
    (evidence (object "/DEFAULTLIB:MSVCRT" 2 ".drectve"))
    "probe object has more than one .drectve section")
  (test.assert-true
    (string.is-string-prefix-at
      (& (evidence (object "/DEFAULTLIB:MSVCRT /EXPORT:steal" 1 ".drectve")))
      "probe object carries an unexpected directive"
      0)
    "export directive rejected")
  (test.assert-true
    (not
      (string.is-string-prefix-at
        (& (evidence (object "@resp.rsp" 1 ".drectve")))
        "ok"
        0))
    "response file rejected")
  (let
    [whole : (__tl_dyn-array u8) (object "/DEFAULTLIB:MSVCRT" 1 ".drectve")]
    [cut : (__tl_dyn-array u8) (__tl_make-array u8 30)]
    (for [k (iterator.range 0 30)]
      (set! (array-ref cut k) (array-ref whole k)))
    (test.assert-true
      (not (string.is-string-prefix-at (& (evidence cut)) "ok" 0))
      "truncated object rejected")))

;; A one-mode (/MD) explicit layout under a fresh directory of target/exp:
;; the four libraries and an msvc compiler, each a small distinct file.
(define layout-files : (Array String 5)
  (array
    "vc/msvcrt.lib"
    "vc/vcruntime.lib"
    "ucrt/ucrt.lib"
    "um/kernel32.lib"
    "bin/cl.exe"))
(define layout-dirs : (Array String 4)
  (array "vc" "ucrt" "um" "bin"))

(define (must [ok : bool] [what : String]) : unit
  (when (not ok) (io.panic what)))

(define (fixture-root) : String
  (must
    (match (fs.try-mkdir-if-missing "target/exp")
      [(OkIoUnit) true]
      [(ErrIoUnit _) false])
    "mkdir target/exp")
  (let
    [root : String
      (match (fs.try-create-temp-dir-in "target/exp" "windows-probe-pin")
        [(OkIoString path) (fs.path-join (& (fs.current-dir)) (& path))]
        [(ErrIoString error) (io.panic (io.error-message error))])]
    (for [k (iterator.range 0 4)]
      (must
        (match (fs.try-mkdir
          (& (fs.path-join (& root) (& (array-ref layout-dirs k)))))
          [(OkIoUnit) true]
          [(ErrIoUnit _) false])
        "mkdir fixture"))
    (for [k (iterator.range 0 5)]
      (must
        (host.write-new
          (& (fs.path-join (& root) (& (array-ref layout-files k))))
          (& (array-ref layout-files k)))
        "write fixture"))
    root))

(define (remove-fixture [root : (& str)]) : unit
  (for [k (iterator.range 0 5)]
    (must
      (match (fs.try-remove-file-if-exists
        (& (fs.path-join root (& (array-ref layout-files k)))))
        [(OkIoUnit) true]
        [(ErrIoUnit _) false])
      "remove fixture file"))
  (for [k (iterator.range 0 4)]
    (must
      (match (fs.try-remove-dir
        (& (fs.path-join root (& (array-ref layout-dirs k)))))
        [(OkIoUnit) true]
        [(ErrIoUnit _) false])
      "remove fixture dir"))
  (must
    (match (fs.try-remove-dir root)
      [(OkIoUnit) true]
      [(ErrIoUnit _) false])
    "remove fixture root"))

(test
  toolchain-host-paths-split-and-join-at-host-separators
  (expect (host.parent "/lld-link") "/")
  (expect (host.parent "/opt/bin/lld-link") "/opt/bin")
  (expect (host.leaf "/opt/bin/lld-link") "lld-link")
  (expect (host.child "/" "tool") "/tool")
  (expect (host.child "/opt" "") "/opt")
  (cfg
    windows
    (begin
      (expect (host.child "C:\\bin" "cl.exe") "C:\\bin\\cl.exe")
      (expect (host.parent "C:\\cl.exe") "C:\\")
      (expect (host.parent "D:/link.exe") "D:/")
      (expect (host.parent "C:\\bin\\cl.exe") "C:\\bin")
      (expect (host.leaf "C:\\bin\\cl.exe") "cl.exe")
      (expect (host.child "C:\\" "link.exe") "C:\\link.exe")
      (expect (host.child "D:/" "lib.exe") "D:/lib.exe"))
    (begin
      ;; A backslash is an ordinary filename byte on this host.
      (expect (host.child "/opt" "tool") "/opt/tool")
      (expect (host.parent "/opt/tools\\lld-link") "/opt")
      (expect (host.leaf "/opt/tools\\lld-link") "tools\\lld-link")
      (expect (host.parent "/opt/tools\\/lld-link") "/opt/tools\\")
      (expect (host.child "/sdk\\" "kernel32.lib") "/sdk\\/kernel32.lib")
      (expect (host.child "/sdk" "\\name") "/sdk/\\name"))))

(define (import-with [root : (& str)] [probed : (& p probe.ImageFacts)]) : String
  (match (discovery.import-layout
    (&
      (discovery.WindowsLayout
        (t.FamilyMsvc)
        "14.44.35207"
        "10.0.26100.0"
        (fs.path-join root "vc")
        (fs.path-join root "ucrt")
        (fs.path-join root "um")
        (array (fs.path-join root "bin/cl.exe") "" "" "")))
    (& (array true false false false))
    (__tl_make-array t.WindowsDirectiveEvidence 0)
    probed
    "pin"
    false
    (clone.deep (profiles.freestanding-profile (n.WindowsX86_64)).hardening))
    [(ErrImport message) message]
    [(OkImport _) "imported"]))

(test
  windows-import-requires-the-probed-compiler
  (let
    [root : String (fixture-root)]
    [compiler : String (fs.path-join (& root) "bin/cl.exe")]
    [probed : probe.ImageFacts (probe.measure-file (& compiler) 1048576)]
    (must probed.ok "measure compiler")
    (expect (import-with (& root) (& (probe.image-failure ""))) "imported")
    (expect (import-with (& root) (& probed)) "imported")
    ;; The compiler is replaced after the probe released it.
    (must
      (match (fs.try-remove-file (& compiler))
        [(OkIoUnit) true]
        [(ErrIoUnit _) false])
      "remove compiler")
    (must (host.write-new (& compiler) "another compiler") "rewrite compiler")
    (expect
      (import-with (& root) (& probed))
      (str_cat.str-cat
        "compiler changed between the CRT probe and import: "
        compiler))
    (remove-fixture (& root))))

;; On Linux a library root may end in a literal backslash. Each child must be
;; measured beneath that root, never the sibling `root\leaf` beside it, which
;; is written here with a different size.
(cfg
  (not windows)
  (test
    windows-import-reads-backslash-roots-as-written
    (let
      [root : String (fixture-root)]
      [leaves : (Array String 4)
        (array
          "vc/msvcrt.lib"
          "vc/vcruntime.lib"
          "ucrt/ucrt.lib"
          "um/kernel32.lib")]
      [parents : (Array String 3) (array "vc" "ucrt" "um")]
      (for [k (iterator.range 0 3)]
        (must
          (match (fs.try-mkdir
            (&
              (str_cat.str-cat
                (string.copy (& root))
                "/"
                (string.copy (& (array-ref parents k)))
                "\\")))
            [(OkIoUnit) true]
            [(ErrIoUnit _) false])
          "mkdir backslash root"))
      (for [k (iterator.range 0 4)]
        (let
          [spec (& (array-ref leaves k))]
          [dir (host.parent spec)]
          [leaf (host.leaf spec)]
          [base
            (str_cat.str-cat
              (string.copy (& root))
              "/"
              (string.copy (& dir))
              "\\")]
          (must
            (host.write-new (& (host.child (& base) (& leaf))) "child")
            "write child")
          (must
            (host.write-new
              (&
                (str_cat.str-cat (string.copy (& base)) (string.copy (& leaf))))
              "sibling with other bytes")
            "write sibling")))
      (match (discovery.import-layout
        (&
          (discovery.WindowsLayout
            (t.FamilyMsvc)
            "14.44.35207"
            "10.0.26100.0"
            (str_cat.str-cat (string.copy (& root)) "/vc\\")
            (str_cat.str-cat (string.copy (& root)) "/ucrt\\")
            (str_cat.str-cat (string.copy (& root)) "/um\\")
            (array (fs.path-join (& root) "bin/cl.exe") "" "" "")))
        (& (array true false false false))
        (__tl_make-array t.WindowsDirectiveEvidence 0)
        (& (probe.image-failure ""))
        "pin"
        false
        (clone.deep (profiles.freestanding-profile (n.WindowsX86_64)).hardening))
        [(ErrImport message) (io.panic message)]
        [(OkImport imported)
          (let
            [libraries : i64 0]
            (for [observed (& imported.binding.observations)]
              (unless
                (string.eq (& observed.root-id) "tool-compiler")
                (+= libraries 1)
                (test.assert-true
                  (= observed.size (cast 5 : u64))
                  "the child beneath the root is measured")))
            (test.assert-true (= libraries 4) "four libraries measured"))])
      (for [k (iterator.range 0 4)]
        (let
          [spec (& (array-ref leaves k))]
          [base
            (str_cat.str-cat (string.copy (& root)) "/" (host.parent spec) "\\")]
          (must
            (and
              (io.result-unit-ok?
                (fs.try-remove-file
                  (& (host.child (& base) (& (host.leaf spec))))))
              (io.result-unit-ok?
                (fs.try-remove-file
                  (& (str_cat.str-cat (string.copy (& base)) (host.leaf spec))))))
            "remove backslash fixture files")))
      (for [k (iterator.range 0 3)]
        (must
          (io.result-unit-ok?
            (fs.try-remove-dir
              (&
                (str_cat.str-cat
                  (string.copy (& root))
                  "/"
                  (string.copy (& (array-ref parents k)))
                  "\\"))))
          "remove backslash root"))
      (remove-fixture (& root)))))

(define (kits-result [v64 : String] [v32 : String]) : String
  (match (discovery.resolve-kits-roots (& v64) (& v32))
    [(OkKitsRoot path) (str_cat.str-cat "ok:" path)]
    [(ErrKitsRoot message) (str_cat.str-cat "err:" message)]))

(test
  windows-kits-root-resolution-rejects-missing-and-conflicting-views
  (expect
    (kits-result "" "")
    "err:Windows Kits KitsRoot10 is not registered; pass --sdk-root <dir>")
  (expect
    (kits-result "C:\\Program Files (x86)\\Windows Kits\\10\\" "")
    "ok:C:\\Program Files (x86)\\Windows Kits\\10\\")
  (expect
    (kits-result "" "C:\\Program Files (x86)\\Windows Kits\\10\\")
    "ok:C:\\Program Files (x86)\\Windows Kits\\10\\")
  (expect
    (kits-result
      "C:\\Program Files (x86)\\Windows Kits\\10\\"
      "c:/program files (x86)/windows kits/10")
    "ok:C:\\Program Files (x86)\\Windows Kits\\10\\")
  (expect
    (kits-result "C:\\Kits\\10\\" "D:\\OtherKits\\10\\")
    "err:conflicting Windows Kits KitsRoot10 registry roots across 64-bit and 32-bit views; pass --sdk-root <dir>")
  (expect
    (kits-result "relative\\kits\\10" "")
    "err:Windows Kits 64-bit KitsRoot10 value is not a valid absolute path")
  (expect
    (kits-result "" "C:\\Kits\\..\\escape")
    "err:Windows Kits 32-bit KitsRoot10 value is not a valid absolute path"))

(test
  windows-import-reports-hashed-file-metrics
  (let
    [root : String (fixture-root)]
    (match (discovery.import-layout
      (&
        (discovery.WindowsLayout
          (t.FamilyMsvc)
          "14.44.35207"
          "10.0.26100.0"
          (fs.path-join (& root) "vc")
          (fs.path-join (& root) "ucrt")
          (fs.path-join (& root) "um")
          (array (fs.path-join (& root) "bin/cl.exe") "" "" "")))
      (& (array true false false false))
      (__tl_make-array t.WindowsDirectiveEvidence 0)
      (& (probe.image-failure ""))
      "metrics"
      false
      (clone.deep (profiles.freestanding-profile (n.WindowsX86_64)).hardening))
      [(ErrImport message) (io.panic message)]
      [(OkImport imported)
        (test.assert-true
          (= imported.files-hashed 10)
          "five pinned files are hashed before and after import")
        (test.assert-true
          (> imported.bytes-hashed (cast 0 : u64))
          "hashed byte count is positive")])
    (remove-fixture (& root))))

(define (vswhere-env-summary
  [program-data : String]
  [system-root : String]
  [require-program-data : bool]) : String
  (match (discovery.build-vswhere-env
    (& program-data)
    (& system-root)
    require-program-data)
    [(ErrVswhereEnv message) (str_cat.str-cat "err:" message)]
    [(OkVswhereEnv venv)
      (begin
        (test.assert-true
          (probe.extra-env-names-valid? (& venv.extra-env-names))
          "vswhere extra-env-names pass probe admission")
        (let
          [out : String "ok:"]
          (for [i (iterator.range 0 (svec.len (& venv.env-names)))]
            (let
              [name : String (svec.get (& venv.env-names) i "")]
              [val : String (svec.get (& venv.env-values) i "")]
              [extra : String (svec.get (& venv.extra-env-names) i "")]
              (test.assert-true
                (string.eq (& name) (& extra))
                "extra-env-names matches env-names")
              (test.assert-true
                (and
                  (not (string.eq (& name) "PATH"))
                  (and
                    (not (string.eq (& name) "LIB"))
                    (not (string.eq (& name) "INCLUDE"))))
                "vswhere never forwards PATH, LIB, or INCLUDE")
              (set! out (str_cat.str-cat out name "=" val ";"))))
          out))]))

(test
  windows-vswhere-env-forwards-only-program-data-and-system-root
  (expect
    (vswhere-env-summary "C:\\ProgramData" "C:\\Windows" true)
    "ok:ProgramData=C:\\ProgramData;SystemRoot=C:\\Windows;")
  (expect
    (vswhere-env-summary "C:\\ProgramData" "" true)
    "ok:ProgramData=C:\\ProgramData;")
  (expect
    (vswhere-env-summary "" "C:\\Windows" true)
    "err:vswhere requires non-empty ProgramData environment variable")
  (expect
    (vswhere-env-summary "" "" true)
    "err:vswhere requires non-empty ProgramData environment variable")
  (expect (vswhere-env-summary "" "" false) "ok:")
  (expect
    (vswhere-env-summary "" "C:\\Windows" false)
    "ok:SystemRoot=C:\\Windows;"))

(define (probe-env-summary [temp-dir : String] [system-root : String]) : String
  (let
    [penv : discovery.ProbeEnv
      (discovery.build-probe-env (& temp-dir) (& system-root))]
    (begin
      (test.assert-true
        (probe.extra-env-names-valid? (& penv.extra-env-names))
        "probe extra-env-names pass probe admission")
      (let
        [out : String "ok:"]
        (for [i (iterator.range 0 (svec.len (& penv.env-names)))]
          (let
            [name : String (svec.get (& penv.env-names) i "")]
            [val : String (svec.get (& penv.env-values) i "")]
            [extra : String (svec.get (& penv.extra-env-names) i "")]
            (test.assert-true
              (string.eq (& name) (& extra))
              "extra-env-names matches env-names")
            (test.assert-true
              (and
                (not (string.eq (& name) "PATH"))
                (and
                  (not (string.eq (& name) "INCLUDE"))
                  (and
                    (not (string.eq (& name) "LIB"))
                    (and
                      (not (string.eq (& name) "CL"))
                      (not (string.is-string-prefix-at (& name) "VS" 0))))))
              "probe env never forwards PATH, INCLUDE, LIB, CL, or VS*")
            (set! out (str_cat.str-cat out name "=" val ";"))))
        out))))

(test
  windows-probe-env-forwards-temp-and-system-root
  (expect
    (probe-env-summary "C:/scratch/typelisp-crt-probe-1/tmp" "C:\\Windows")
    "ok:TMP=C:\\scratch\\typelisp-crt-probe-1\\tmp;TEMP=C:\\scratch\\typelisp-crt-probe-1\\tmp;SystemRoot=C:\\Windows;")
  (expect
    (probe-env-summary "C:\\scratch\\tmp" "")
    "ok:TMP=C:\\scratch\\tmp;TEMP=C:\\scratch\\tmp;"))

(define (argv-summary [argv : (& svec.Vec)]) : String
  (let
    [out : String ""]
    (for [i (iterator.range 0 (svec.len argv))]
      (when (> i 0) (set! out (str_cat.str-cat out " ")))
      (set! out (str_cat.str-cat out (svec.get argv i ""))))
    out))

(test
  windows-crt-probe-argv-normalizes-paths
  (expect
    (argv-summary
      (&
        (discovery.probe-mode-argv
          0
          (& "C:/scratch/private/md.obj")
          (& "C:/scratch/private/probe.c"))))
    "/c /nologo /TC /MD /FoC:\\scratch\\private\\md.obj C:\\scratch\\private\\probe.c")
  (expect
    (argv-summary
      (&
        (discovery.probe-mode-argv
          3
          (& "C:\\scratch\\private\\mtd.obj")
          (& "C:\\scratch\\private\\probe.c"))))
    "/c /nologo /TC /MTd /FoC:\\scratch\\private\\mtd.obj C:\\scratch\\private\\probe.c"))