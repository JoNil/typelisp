;; build_run_core_tests.tl - White-box tests for source-tool builds: link
;; inputs and the Windows linker options.
(import stdlib.iterator)
(import compiler_backend_state as be_state)
(import stdlib.vector)
(import (vector.vector String) as cli_svec)
(import compiler_parse_core as parser)
(import compiler_ast_types as ast)
(import compiler_intern as ci)
(import stdlib.process)
(import stdlib.string)
(import stdlib.byte_buf)
(import stdlib.env)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.test)
(import build_run_core as build_run)
(import native_link_classify as link_classify)
(import native_tool_config_core as native_tools)
(import native_link_manifest_types as native_types)
(import external_link_plan_windows as win_plan)
(import native_link_facts as nlf)
(import native_link_lower as native_lower)
(import package_archive as pa)
(import stdlib.crypto_sha256 as sha256)
(import linker_pe_manifest as pe_manifest)
(import compiler_load as load)
(import sym_i64_env)
(import package_policy_core as pkg_policy)
(import compiler_backend_source_tests as source_tests)
(import compiler_backend_final_tests as final_tests)

(define (source-tool-string-list-eq?
  [left : process.ProcessStringList]
  [right : process.ProcessStringList]) : bool
  (let
    [n : i64 (process.args-count left)]
    [i : i64 0]
    [same : bool (= n (process.args-count right))]
    (while (and same (< i n))
      (if (string.eq (process.args-ref left i) (process.args-ref right i))
        unit
        (set! same false))
      (+= i 1))
    same))

(define (source-tool-string-list-contains?
  [items : (& items process.ProcessStringList)]
  [value : (& str)])
  (:cold) : bool
  (let
    [n : i64 (process.args-count items)]
    [i : i64 0]
    [found : bool false]
    (while (and (< i n) (not found))
      (if (string.eq (process.args-ref items i) value)
        (set! found true)
        unit)
      (+= i 1))
    found))

(define (source-tool-link-test-add
  [inputs : build_run.SourceToolNativeLink]
  [kind : nlf.NativeLinkKind]
  [value : (& str)]) : build_run.SourceToolNativeLink
  (build_run.source-tool-link-inputs-add
    inputs
    kind
    value
    (nlf.NativeLinkOrigin.Undeclared)))

(define (source-tool-link-test-linked
  [target : be_state.CompilerBackendTarget]
  [inputs : (& build_run.SourceToolNativeLink)]) : nlf.NativeLinkFacts
  (match (build_run.source-tool-check-link-inputs target inputs)
    [(Ok) (build_run.source-tool-link-rows inputs)]
    [(Err why) (io.panic why)]))

;; The values of `kind` a link takes, in link order.
(define (source-tool-link-test-values
  [target : be_state.CompilerBackendTarget]
  [inputs : (& build_run.SourceToolNativeLink)]
  [kind : nlf.NativeLinkKind]) : process.ProcessStringList
  (let
    [rows : nlf.NativeLinkFacts (source-tool-link-test-linked target inputs)]
    [out : cli_svec.Vec (cli_svec.new)]
    (for [row (& rows.rows)]
      (when
        (nlf.native-link-kind? row (& kind))
        (cli_svec.push-ref! (&mut out) (string.copy (& row.value)))))
    (process.args-from-string-vec (& out))))

(define (source-tool-link-inputs-eq?
  [left : build_run.SourceToolNativeLink]
  [right : build_run.SourceToolNativeLink]) : bool
  (and
    (source-tool-string-list-eq?
      (source-tool-link-test-values
        (Linux)
        (& left)
        (nlf.NativeLinkKind.Library))
      (source-tool-link-test-values
        (Linux)
        (& right)
        (nlf.NativeLinkKind.Library)))
    (source-tool-string-list-eq?
      (source-tool-link-test-values
        (Linux)
        (& left)
        (nlf.NativeLinkKind.SearchPath))
      (source-tool-link-test-values
        (Linux)
        (& right)
        (nlf.NativeLinkKind.SearchPath)))
    (source-tool-string-list-eq?
      (source-tool-link-test-values
        (Linux)
        (& left)
        (nlf.NativeLinkKind.RawArg))
      (source-tool-link-test-values
        (Linux)
        (& right)
        (nlf.NativeLinkKind.RawArg)))
    (source-tool-string-list-eq?
      (source-tool-link-test-values
        (Linux)
        (& left)
        (nlf.NativeLinkKind.Archive))
      (source-tool-link-test-values
        (Linux)
        (& right)
        (nlf.NativeLinkKind.Archive)))))

(define (source-tool-link-inputs-dedupe-smoke-ok?) : bool
  (let
    [metadata-inputs : build_run.SourceToolNativeLink
      (match (parser.parse-ast-source
        "(unsafe (extern (first) : i64 (:link-lib \"m\")))
         (unsafe (extern (second) : i64 (:link-lib \"m\") (:link-search \"native\") (:link-arg \"-Wl,a\")))
         (unsafe (extern (unannotated) : i64))")
        [(Ok (Program decls))
          (build_run.source-tool-link-inputs-from-decls
            (& (deref decls))
            (& (ast.ast-decl-path-list-new)))]
        [_ (return false)])]
    [explicit-inputs : build_run.SourceToolNativeLink
      (source-tool-link-test-add
        (source-tool-link-test-add
          (source-tool-link-test-add
            (source-tool-link-test-add
              (source-tool-link-test-add
                (source-tool-link-test-add
                  (build_run.source-tool-link-inputs-empty)
                  (nlf.NativeLinkKind.Library)
                  "m")
                (nlf.NativeLinkKind.Library)
                "z")
              (nlf.NativeLinkKind.SearchPath)
              "native")
            (nlf.NativeLinkKind.SearchPath)
            "cli")
          (nlf.NativeLinkKind.RawArg)
          "-Wl,a")
        (nlf.NativeLinkKind.RawArg)
        "-Wl,b")]
    [expected : build_run.SourceToolNativeLink
      (source-tool-link-test-add
        (source-tool-link-test-add
          (source-tool-link-test-add
            (source-tool-link-test-add
              (source-tool-link-test-add
                (source-tool-link-test-add
                  (build_run.source-tool-link-inputs-empty)
                  (nlf.NativeLinkKind.Library)
                  "m")
                (nlf.NativeLinkKind.Library)
                "z")
              (nlf.NativeLinkKind.SearchPath)
              "native")
            (nlf.NativeLinkKind.SearchPath)
            "cli")
          (nlf.NativeLinkKind.RawArg)
          "-Wl,a")
        (nlf.NativeLinkKind.RawArg)
        "-Wl,b")]
    (source-tool-link-inputs-eq?
      (build_run.source-tool-link-inputs-merge-with
        (& metadata-inputs)
        (& explicit-inputs))
      expected)))

(define (source-tool-windows-system-libs-smoke-ok?) : bool
  (let
    [libs : process.ProcessStringList (build_run.source-tool-windows-link-libs)]
    (and
      (= (process.args-count libs) 2)
      (string.eq (process.args-ref libs 0) "kernel32.lib")
      (string.eq (process.args-ref libs 1) "ntdll.lib"))))

(define (source-tool-windows-stack-reserve-smoke-ok?) : bool
  (let
    [linker-args
      (build_run.source-tool-windows-linker-args
        "input.obj"
        "output.exe"
        (& (build_run.source-tool-link-inputs-empty))
        (&
          (source-tool-link-test-linked
            (Windows)
            (& (build_run.source-tool-link-inputs-empty))))
        false
        "")]
    (source-tool-string-list-contains?
      linker-args
      (& (build_run.source-tool-windows-stack-reserve-arg)))))

(define (source-tool-windows-reproducible-linker-smoke-ok?) : bool
  (let
    [linker-args
      (build_run.source-tool-windows-linker-args
        "input.obj"
        "output.exe"
        (& (build_run.source-tool-link-inputs-empty))
        (&
          (source-tool-link-test-linked
            (Windows)
            (& (build_run.source-tool-link-inputs-empty))))
        false
        "")]
    (source-tool-string-list-contains? linker-args "/Brepro")))

(define (source-tool-windows-debug-linker-smoke-ok?) : bool
  (let
    [debug-args
      (build_run.source-tool-windows-linker-args
        "input.obj"
        "output.exe"
        (& (build_run.source-tool-link-inputs-empty))
        (&
          (source-tool-link-test-linked
            (Windows)
            (& (build_run.source-tool-link-inputs-empty))))
        true
        "app.pdb")]
    [release-args
      (build_run.source-tool-windows-linker-args
        "input.obj"
        "output.exe"
        (& (build_run.source-tool-link-inputs-empty))
        (&
          (source-tool-link-test-linked
            (Windows)
            (& (build_run.source-tool-link-inputs-empty))))
        false
        "")]
    (and
      (source-tool-string-list-contains? debug-args "/DEBUG")
      (source-tool-string-list-contains? debug-args "/PDBALTPATH:app.pdb")
      (not (source-tool-string-list-contains? release-args "/DEBUG")))))

(define (source-tool-linux-assembly-object-smoke-ok?) : bool
  (match (source_tests.assemble-source-for-target
    "(define answer : i64 40)
(define (inc [x : i64]) : i64 (+ x 1))
(define (main) : i64 (inc answer))"
    (Linux))
    [(Ok obj)
      (and
        (>= (final_tests.elf-section (& obj) ".text") 0)
        (string.contains (& obj) "_tl_start"))]
    [(Err _) false]))

(define (source-tool-windows-assembly-object-smoke-ok?) : bool
  (match (source_tests.assemble-source-for-target
    "(unsafe (extern (unused-direct [value : i64]) : i64
  (:symbol \"typelisp_unused_direct\")))
(unsafe (extern unused-data (:symbol \"typelisp_unused_data\") : i64))
(unsafe (extern unused-fnptr (:symbol \"typelisp_unused_fnptr\") : (CFunc non-null (-> i64 i64))))
(define (main) : i64 0)"
    (Windows))
    [(Ok obj)
      (and
        (final_tests.coff-defined-symbol-once? (& obj) "_tl_start")
        (not (string.contains (& obj) "typelisp_unused_direct"))
        (not (string.contains (& obj) "typelisp_unused_data"))
        (not (string.contains (& obj) "typelisp_unused_fnptr")))]
    [(Err _) false]))

(define (source-tool-windows-allocation-object-smoke-ok?) : bool
  (match (source_tests.assemble-source-for-target
    "(define (main) : i64
  (let [items : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (array-length items)))"
    (Windows))
    [(Ok obj) (final_tests.coff-defined-symbol-once? (& obj) "tl_alloc")]
    [(Err _) false]))

(define (source-tool-windows-extern-relocations-smoke-ok?) : bool
  (match (source_tests.assemble-source-for-target
    "(unsafe (extern (a) : i64 (:symbol \"GetStdHandle\")))
(unsafe (extern (b) : i64 (:symbol \"NtCreateFile\")))
(unsafe (extern (c) : i64 (:symbol \"GetCurrentProcessId\")))
(unsafe (extern (d) : i64 (:symbol \"NtOpenFile\")))
(define (main) : i64 (+ (unsafe (a)) (unsafe (b)) (unsafe (c)) (unsafe (d))))"
    (Windows))
    [(Ok obj)
      (and
        (final_tests.coff-text-relocation-to? (& obj) "GetStdHandle")
        (final_tests.coff-text-relocation-to? (& obj) "NtCreateFile")
        (final_tests.coff-text-relocation-to? (& obj) "GetCurrentProcessId")
        (final_tests.coff-text-relocation-to? (& obj) "NtOpenFile"))]
    [(Err _) false]))

(define (source-tool-test-list [items : cli_svec.Vec]) : process.ProcessStringList
  (let
    [out : process.ProcessStringList (process.args-empty)]
    (for [index (iterator.range 0 (cli_svec.len (& items)))]
      (set!
        out
        (process.args-append
          out
          (process.args-single (cli_svec.get (& items) index "")))))
    out))

(define (source-tool-test-strings2 [a : String] [b : String]) : process.ProcessStringList
  (process.args-cons a (process.args-single b)))

;; A dependency section: one library, search path, raw argument and two
;; archives, with the library declared by a package.
(define (source-tool-dependency-section-inputs) : build_run.SourceToolNativeLink
  (source-tool-link-test-add
    (source-tool-link-test-add
      (source-tool-link-test-add
        (source-tool-link-test-add
          (build_run.source-tool-link-inputs-add
            (build_run.source-tool-link-inputs-empty)
            (nlf.NativeLinkKind.Library)
            "m"
            (nlf.NativeLinkOrigin.Package
              "wa"
              "wa/typelisp.pkg"
              (nlf.NativeLinkPlatform.LinuxOnly)
              0))
          (nlf.NativeLinkKind.SearchPath)
          "native dir")
        (nlf.NativeLinkKind.RawArg)
        "-Wl,--as-needed")
      (nlf.NativeLinkKind.Archive)
      "wa.a")
    (nlf.NativeLinkKind.Archive)
    "wb.a"))

;; Every input stays where the manifest has it. Linux groups the inputs so
;; archives and libraries resolve in any order; without archives there is no
;; group.
(define (source-tool-link-dependency-rendering-smoke-ok?) : bool
  (let
    [inputs : build_run.SourceToolNativeLink
      (source-tool-dependency-section-inputs)]
    [linux : process.ProcessStringList
      (build_run.source-tool-link-args
        false
        (& (source-tool-link-test-linked (Linux) (& inputs))))]
    [windows : process.ProcessStringList
      (build_run.source-tool-link-args
        true
        (& (source-tool-link-test-linked (Windows) (& inputs))))]
    [no-archives : process.ProcessStringList
      (build_run.source-tool-link-args
        false
        (&
          (source-tool-link-test-linked
            (Linux)
            (&
              (source-tool-link-test-add
                (build_run.source-tool-link-inputs-empty)
                (nlf.NativeLinkKind.Library)
                "m")))))]
    [expected-linux : cli_svec.Vec (cli_svec.new)]
    [expected-windows : cli_svec.Vec (cli_svec.new)]
    (cli_svec.push-ref! (&mut expected-linux) "-Wl,--start-group")
    (cli_svec.push-ref! (&mut expected-linux) "-lm")
    (cli_svec.push-ref! (&mut expected-linux) "-Lnative dir")
    (cli_svec.push-ref! (&mut expected-linux) "-Wl,--as-needed")
    (cli_svec.push-ref! (&mut expected-linux) "wa.a")
    (cli_svec.push-ref! (&mut expected-linux) "wb.a")
    (cli_svec.push-ref! (&mut expected-linux) "-Wl,--end-group")
    (cli_svec.push-ref! (&mut expected-windows) "m.lib")
    (cli_svec.push-ref! (&mut expected-windows) "/LIBPATH:native dir")
    (cli_svec.push-ref! (&mut expected-windows) "-Wl,--as-needed")
    (cli_svec.push-ref! (&mut expected-windows) "wa.a")
    (cli_svec.push-ref! (&mut expected-windows) "wb.a")
    (and
      (source-tool-string-list-eq? linux (source-tool-test-list expected-linux))
      (source-tool-string-list-eq?
        windows
        (source-tool-test-list expected-windows))
      (source-tool-string-list-eq? no-archives (process.args-single "-lm")))))

;; Libraries, search paths and archives link once; raw arguments link once per
;; declaring scope, since another package's copy may be half of a positional
;; pair; every declaration is kept.
(define (source-tool-link-dependency-merge-smoke-ok?) : bool
  (let
    [left : build_run.SourceToolNativeLink
      (build_run.source-tool-link-inputs-scoped
        (& (source-tool-dependency-section-inputs))
        "wa/typelisp.pkg")]
    [right : build_run.SourceToolNativeLink
      (build_run.source-tool-link-inputs-scoped
        (& (source-tool-dependency-section-inputs))
        "wb/typelisp.pkg")]
    [kept : build_run.SourceToolNativeLink
      (build_run.source-tool-link-inputs-merge-with (& left) (& right))]
    [deduped : build_run.SourceToolNativeLink
      (build_run.source-tool-link-inputs-scoped (& kept) "")]
    (and
      (source-tool-string-list-eq?
        (source-tool-link-test-values
          (Linux)
          (& kept)
          (nlf.NativeLinkKind.Library))
        (process.args-single "m"))
      (source-tool-string-list-eq?
        (source-tool-link-test-values
          (Linux)
          (& kept)
          (nlf.NativeLinkKind.SearchPath))
        (process.args-single "native dir"))
      (source-tool-string-list-eq?
        (source-tool-link-test-values
          (Linux)
          (& kept)
          (nlf.NativeLinkKind.Archive))
        (source-tool-test-strings2 "wa.a" "wb.a"))
      (source-tool-string-list-eq?
        (source-tool-link-test-values
          (Linux)
          (& kept)
          (nlf.NativeLinkKind.RawArg))
        (source-tool-test-strings2 "-Wl,--as-needed" "-Wl,--as-needed"))
      (source-tool-string-list-eq?
        (source-tool-link-test-values
          (Linux)
          (& deduped)
          (nlf.NativeLinkKind.RawArg))
        (process.args-single "-Wl,--as-needed"))
      (=
        (nlf.native-link-facts-len
          (& (nlf.native-link-declared (& kept.facts))))
        2))))

;; A linker's missing-library report names the declarations that asked for it
;; and the quoted search paths; other failures get no notes.
(define (source-tool-link-failure-notes-smoke-ok?) : bool
  (let
    [inputs : build_run.SourceToolNativeLink
      (source-tool-link-test-add
        (source-tool-dependency-section-inputs)
        (nlf.NativeLinkKind.SearchPath)
        "it's")]
    [gnu : String "/usr/bin/ld: cannot find -lm: No such file or directory\n"]
    [lld : String "ld.lld: error: unable to find library -lm\n"]
    [msvc : String
      "LINK : fatal error LNK1181: cannot open input file 'm.lib'\n"]
    [lld-link : String
      "lld-link: error: could not open 'm.lib': No such file or directory\n"]
    [other : String "/usr/bin/ld: main.o: undefined reference to `f'\n"]
    [expected : String
      "\nnote: native library `m` is required by package `wa` (wa/typelisp.pkg) field `linux-libraries`\nnote: search paths: 'native dir' 'it'\\''s' and the linker's defaults"]
    (and
      (string.eq
        (build_run.source-tool-link-failure-notes (& gnu) (& inputs))
        (& expected))
      (string.eq
        (build_run.source-tool-link-failure-notes (& lld) (& inputs))
        (& expected))
      (string.eq
        (build_run.source-tool-link-failure-notes (& msvc) (& inputs))
        (& expected))
      (string.eq
        (build_run.source-tool-link-failure-notes (& lld-link) (& inputs))
        (& expected))
      (string.eq
        (build_run.source-tool-link-failure-notes (& other) (& inputs))
        "")
      (string.eq
        (build_run.source-tool-missing-library-in-line "cannot find -l")
        "")
      (string.eq
        (build_run.source-tool-missing-library-in-line
          "cannot open input file 'x.obj'")
        "x.obj"))))

(define (source-tool-link-dependency-section-smoke-ok?) : bool
  (and
    (source-tool-link-dependency-rendering-smoke-ok?)
    (source-tool-link-dependency-merge-smoke-ok?)
    (source-tool-link-failure-notes-smoke-ok?)))

(define (source-tool-archive-test-env-ok
  [result : io.ResultIoUnit]
  [context : (& context str)]) : unit
  (match result
    [(OkIoUnit) unit]
    [(ErrIoUnit error)
      (io.panic
        (str_cat.str-cat (string.copy context) ": " (io.error-message error)))]))

(define (source-tool-archive-test-write [path : (& path str)] [text : (& str)]) : unit
  (source-tool-archive-test-env-ok
    (io.try-write-file path (byte_buf.str-as-bytes text))
    "write owned archive fixture"))

(define (source-tool-archive-test-read [path : (& path str)]) : String
  (match (io.try-read-file path)
    [(OkIoBytes contents)
      (byte_buf.bytes-to-string (byte_buf.as-bytes (& contents)))]
    [(ErrIoBytes error) (io.panic (io.error-message error))]))

(define (source-tool-archive-test-package
  [target : be_state.CompilerBackendTarget]
  [member-name : (& str)]
  [asm-path : (& str)]
  [obj-path : (& str)]
  [archive-path : (& str)]) : String
  (match (build_run.source-tool-assemble-and-archive
    target
    (string.copy member-name)
    (string.copy asm-path)
    (string.copy obj-path)
    (string.copy archive-path))
    [(Ok) (source-tool-archive-test-read archive-path)]
    [(Err message) (io.panic message)]))

(define (source-tool-archive-test-module
  [target : be_state.CompilerBackendTarget]
  [asm-dir : (& str)]
  [asm-files : (& (__tl_dyn-array String))]
  [empty-name : (& str)]
  [archive-path : (& str)]) : cli_svec.Vec
  (match (build_run.source-tool-assemble-module-archive
    target
    asm-dir
    asm-files
    (string.copy empty-name)
    archive-path
    (& (cli_svec.new)))
    [(Ok names) names]
    [(Err message) (io.panic message)]))

;; The files do not exist, so nothing was read.
(test
  source-tool-archive-member-limit-precedes-assembly
  (let
    [files : (__tl_dyn-array String)
      (__tl_make-array String (+ native_lower.max-members 1))]
    (for [i (iterator.range 0 (array-length files))]
      (set! (array-ref files i) "missing.s"))
    (match (build_run.source-tool-assemble-module-archive
      Linux
      "missing"
      (& files)
      "empty.s"
      "missing.a"
      (& (cli_svec.new)))
      [(Ok _) (test.assert-true false "one member too many")]
      [(Err why)
        (test.assert-true
          (string.eq
            (& why)
            "Error: cannot archive: more than 65535 archive members")
          why)])))

;; Both targets assemble package and module archives in process with identical
;; bytes across spaced output paths and no external tool invocation.
(test
  source-tool-deterministic-owned-archives
  (let
    [root : String
      (match (fs.try-create-temp-dir "typelisp owned archive")
        [(OkIoString path) path]
        [(ErrIoString error) (io.panic (io.error-message error))])]
    (for [target-index (iterator.range 0 2)]
      (let
        [target : be_state.CompilerBackendTarget
          (if (= target-index 0)
            Linux
            Windows)]
        [dir : String
          (fs.path-join
            (& root)
            (if (= target-index 0)
              "linux archive dir"
              "windows archive dir"))]
        [extension : String
          (match target
            [(Linux) ".o"]
            [(Windows) ".obj"])]
        [member-name : String
          (str_cat.str-cat
            "000_owned_archive_member"
            (string.copy (& extension)))]
        [asm-path : String (fs.path-join (& dir) "owned member input.s")]
        [obj-path : String (fs.path-join (& dir) "owned member object.out")]
        [archive-one : String (fs.path-join (& dir) "first owned archive.a")]
        [archive-two : String (fs.path-join (& dir) "second owned archive.a")]
        [module-dir : String (fs.path-join (& dir) "module input dir")]
        [module-file-one : String (fs.path-join (& module-dir) "module_one.s")]
        [module-file-two : String (fs.path-join (& module-dir) "module_two.s")]
        [module-archive-one : String
          (fs.path-join (& dir) "first module archive.a")]
        [module-archive-two : String
          (fs.path-join (& dir) "second module archive.a")]
        [module-files : (__tl_dyn-array String) (__tl_make-array String 2)]
        (source-tool-archive-test-env-ok
          (fs.try-mkdir (& dir))
          "make target archive dir")
        (source-tool-archive-test-env-ok
          (fs.try-mkdir (& module-dir))
          "make module archive dir")
        (source-tool-archive-test-write
          (& asm-path)
          ".text\n.globl owned_archive_export\nowned_archive_export:\n  ret\n")
        (source-tool-archive-test-write
          (& module-file-one)
          ".text\n.globl module_one_export\nmodule_one_export:\n  ret\n")
        (source-tool-archive-test-write
          (& module-file-two)
          ".text\n.globl module_two_export\nmodule_two_export:\n  ret\n")
        (set! (array-ref module-files 0) (string.copy "module_one.s"))
        (set! (array-ref module-files 1) (string.copy "module_two.s"))
        (let
          [first-package : String
            (source-tool-archive-test-package
              target
              (& member-name)
              (& asm-path)
              (& obj-path)
              (& archive-one))]
          [second-package : String
            (source-tool-archive-test-package
              target
              (& member-name)
              (& asm-path)
              (& obj-path)
              (& archive-two))]
          [module-names : cli_svec.Vec
            (source-tool-archive-test-module
              target
              (& module-dir)
              (& module-files)
              "000_owned_empty.s"
              (& module-archive-one))]
          [_module-names-two : cli_svec.Vec
            (source-tool-archive-test-module
              target
              (& module-dir)
              (& module-files)
              "000_owned_empty.s"
              (& module-archive-two))]
          [first-module : String
            (source-tool-archive-test-read (& module-archive-one))]
          [second-module : String
            (source-tool-archive-test-read (& module-archive-two))]
          [profile : String (build_run.source-tool-archive-profile target)]
          (test.assert-true
            (string.is-string-prefix-at (& first-package) "!<arch>\n" 0)
            "owned package archive header")
          (test.assert-true
            (string.eq (& first-package) (& second-package))
            "owned package archive bytes are deterministic")
          (test.assert-true
            (string.contains (& first-package) (& member-name))
            "owned package archive member name")
          (test.assert-true
            (string.contains (& first-package) "owned_archive_export")
            "owned package archive export")
          (test.assert-true
            (string.eq
              (& profile)
              (match target
                [(Linux) "gnu-ar-v1"]
                [(Windows) "ms-coff-lib-v1"]))
            "owned package archive profile")
          (test.assert-true
            (= (cli_svec.len (& module-names)) 2)
            "owned module archive member count")
          (test.assert-true
            (string.eq
              (cli_svec.get (& module-names) 0 "")
              (str_cat.str-cat "module_one" (string.copy (& extension))))
            "first owned module member name")
          (test.assert-true
            (string.eq
              (cli_svec.get (& module-names) 1 "")
              (str_cat.str-cat "module_two" (string.copy (& extension))))
            "second owned module member name")
          (test.assert-true
            (string.is-string-prefix-at (& first-module) "!<arch>\n" 0)
            "owned module archive header")
          (test.assert-true
            (string.eq (& first-module) (& second-module))
            "owned module archive bytes are deterministic")
          (test.assert-true
            (and
              (string.contains (& first-module) "module_one_export")
              (string.contains (& first-module) "module_two_export"))
            "owned module archive exports")
          (source-tool-archive-test-env-ok
            (fs.try-remove-file-if-exists (& asm-path))
            "remove package asm fixture")
          (source-tool-archive-test-env-ok
            (fs.try-remove-file-if-exists (& obj-path))
            "remove package object fixture")
          (source-tool-archive-test-env-ok
            (fs.try-remove-file-if-exists (& archive-one))
            "remove first package archive")
          (source-tool-archive-test-env-ok
            (fs.try-remove-file-if-exists (& archive-two))
            "remove second package archive")
          (source-tool-archive-test-env-ok
            (fs.try-remove-file-if-exists (& module-file-one))
            "remove first module fixture")
          (source-tool-archive-test-env-ok
            (fs.try-remove-file-if-exists (& module-file-two))
            "remove second module fixture")
          (source-tool-archive-test-env-ok
            (fs.try-remove-file-if-exists (& module-archive-one))
            "remove first module archive")
          (source-tool-archive-test-env-ok
            (fs.try-remove-file-if-exists (& module-archive-two))
            "remove second module archive")
          (source-tool-archive-test-env-ok
            (fs.try-remove-dir-if-exists (& module-dir))
            "remove module archive dir")
          (source-tool-archive-test-env-ok
            (fs.try-remove-dir-if-exists (& dir))
            "remove target archive dir")
          unit)))
    (source-tool-archive-test-env-ok
      (fs.try-remove-dir-if-exists (& root))
      "remove archive root")))

;; An unknown Windows archiver override in spaced paths cannot affect owned
;; archive production, which never resolves or executes an archiver.
(test
  source-tool-windows-poisoned-archiver-independent
  (let
    [name : String "TYPELISP_WINDOWS_LIB"]
    [saved : env.EnvMaybeString (env.get (& name))]
    [root : String
      (match (fs.try-create-temp-dir "typelisp poisoned archive")
        [(OkIoString path) path]
        [(ErrIoString error) (io.panic (io.error-message error))])]
    [poison : String
      (str_cat.str-cat
        (string.copy (& root))
        "/missing tools/unknown archiver.exe")]
    [extension : String ".obj"]
    [member-name : String
      (str_cat.str-cat "000_owned_windows_member" extension)]
    [asm-path : String (fs.path-join (& root) "owned windows input.s")]
    [obj-path : String (fs.path-join (& root) "owned windows object.out")]
    [archive-one : String
      (fs.path-join (& root) "first owned windows archive.lib")]
    [archive-two : String
      (fs.path-join (& root) "second owned windows archive.lib")]
    (source-tool-archive-test-write
      (& asm-path)
      ".text\n.globl owned_windows_export\nowned_windows_export:\n  ret\n")
    (test.assert-true
      (env.unset! (& name))
      "unset Windows library override for clean archive")
    (let
      [clean : String
        (source-tool-archive-test-package
          Windows
          (& member-name)
          (& asm-path)
          (& obj-path)
          (& archive-one))]
      (test.assert-true
        (env.set! (& name) (& poison))
        "set poisoned Windows library override")
      (let
        [poisoned : String
          (source-tool-archive-test-package
            Windows
            (& member-name)
            (& asm-path)
            (& obj-path)
            (& archive-two))]
        (match saved
          [(EnvSomeString value)
            (test.assert-true
              (env.set! (& name) (& value))
              "restore Windows library override")]
          [(EnvNoString)
            (test.assert-true
              (env.unset! (& name))
              "remove Windows library override")])
        (test.assert-true
          (string.is-string-prefix-at (& clean) "!<arch>\n" 0)
          "clean Windows archive header")
        (test.assert-true
          (string.is-string-prefix-at (& poisoned) "!<arch>\n" 0)
          "poisoned Windows archive header")
        (test.assert-true
          (string.eq (& clean) (& poisoned))
          "Windows archive bytes ignore TYPELISP_WINDOWS_LIB")
        (test.assert-true
          (string.contains (& poisoned) (& member-name))
          "poisoned Windows archive member name")
        (test.assert-true
          (string.contains (& poisoned) "owned_windows_export")
          "poisoned Windows archive export")
        (source-tool-archive-test-env-ok
          (fs.try-remove-file-if-exists (& asm-path))
          "remove poisoned fixture")
        (source-tool-archive-test-env-ok
          (fs.try-remove-file-if-exists (& obj-path))
          "remove poisoned object")
        (source-tool-archive-test-env-ok
          (fs.try-remove-file-if-exists (& archive-one))
          "remove clean Windows archive")
        (source-tool-archive-test-env-ok
          (fs.try-remove-file-if-exists (& archive-two))
          "remove poisoned Windows archive")
        (source-tool-archive-test-env-ok
          (fs.try-remove-dir-if-exists (& root))
          "remove poisoned archive root")))))

(define (assert-archive-member-errors [target : be_state.CompilerBackendTarget]) : unit
  (match (build_run.source-tool-assemble-archive-member-text
    target
    "valid.o"
    "input.s"
    ".text\nfrobnicate\n")
    [(Err reason)
      (test.assert-true
        (and
          (string.contains (& reason) "error[E0730]")
          (string.contains (& reason) "input.s")
          (string.contains (& reason) "frobnicate"))
        reason)]
    [(Ok _) (test.assert-true false "encoder accepted an invalid instruction")])
  (match (build_run.source-tool-assemble-archive-member-text
    target
    "bad/name"
    "input.s"
    ".text\nret\n")
    [(Err reason)
      (test.assert-string-eq
        (& reason)
        "invalid archive member name or object size: bad/name"
        "archive validation should preserve its own error")]
    [(Ok _) (test.assert-true false "archive accepted an invalid member name")]))

(test
  archive-member-encoder-and-validation-errors
  (assert-archive-member-errors (Linux))
  (assert-archive-member-errors (Windows)))

(define (source-tool-cleanup-test-ok
  [result : io.ResultIoUnit]
  [what : (& str)]) : unit
  (match result
    [(OkIoUnit) unit]
    [(ErrIoUnit error)
      (test.assert-true
        false
        (str_cat.str-cat (string.copy what) ": " (io.error-message error)))]))

(define (source-tool-cleanup-test-run
  [root : (& str)]
  [asm : (& str)]
  [obj : (& str)]
  [bin : (& str)]) : build_run.SourceToolCommandStatus
  (build_run.source-tool-clean-temp-files
    (build_run.SourceToolTempFiles
      (string.copy root)
      (string.copy asm)
      (string.copy obj)
      (string.copy bin))
    true))

;; A non-empty directory at the assembly path makes the first removal fail.
;; Cleanup still removes the later files and returns that first failure. After
;; success the failure fails the command; after a failure the status stands.
(test
  source-tool-temp-cleanup-keeps-first-error
  (let
    [root : String
      (match (fs.try-create-temp-dir "typelisp source tool cleanup")
        [(OkIoString path) path]
        [(ErrIoString error) (io.panic (io.error-message error))])]
    [asm : String (fs.path-join (& root) "program.s")]
    [inner : String (fs.path-join (& asm) "inner")]
    [obj : String (fs.path-join (& root) "program.o")]
    [bin : String (fs.path-join (& root) "program")]
    (source-tool-cleanup-test-ok (fs.try-mkdir (& asm)) "mkdir assembly path")
    (source-tool-cleanup-test-ok
      (io.try-write-file (& inner) (byte_buf.str-as-bytes "x"))
      "write blocker")
    (source-tool-cleanup-test-ok
      (io.try-write-file (& obj) (byte_buf.str-as-bytes "x"))
      "write object")
    (source-tool-cleanup-test-ok
      (io.try-write-file (& bin) (byte_buf.str-as-bytes "x"))
      "write binary")
    (match (source-tool-cleanup-test-run (& root) (& asm) (& obj) (& bin))
      [(Ok) (test.assert-true false "cleanup ignored a failed removal")]
      [(Err message)
        (test.assert-true (string.contains (& message) (& asm)) message)])
    (test.assert-true
      (not (io.file-exists? (string.copy (& obj))))
      "cleanup stopped before removing the object")
    (test.assert-true
      (not (io.file-exists? (string.copy (& bin))))
      "cleanup stopped before removing the binary")
    (test.assert-true
      (=
        (build_run.source-tool-temp-cleanup-status
          0
          (source-tool-cleanup-test-run (& root) (& asm) (& obj) (& bin)))
        1)
      "cleanup failure after success did not fail the command")
    (test.assert-true
      (=
        (build_run.source-tool-temp-cleanup-status
          3
          (source-tool-cleanup-test-run (& root) (& asm) (& obj) (& bin)))
        3)
      "cleanup failure replaced the primary status")
    (source-tool-cleanup-test-ok
      (fs.try-remove-file-if-exists (& inner))
      "remove blocker")
    (source-tool-cleanup-test-ok
      (fs.try-remove-dir-if-exists (& asm))
      "remove assembly path")
    (source-tool-cleanup-test-ok
      (fs.try-remove-dir-if-exists (& root))
      "remove root")))

(define (build-run-test-policy [flag : (& str)]) : pkg_policy.PackagePolicy
  (let
    [policy : pkg_policy.PackagePolicy (pkg_policy.package-policy-default)]
    [_applied : String
      (if (string.eq flag "")
        ""
        (pkg_policy.package-policy-option! (&mut policy) flag))]
    policy))

(test
  build-run-deps-worker-needed-by-policy
  (let
    [default : pkg_policy.PackagePolicy (build-run-test-policy "")]
    [locked : pkg_policy.PackagePolicy (build-run-test-policy "--locked")]
    [frozen : pkg_policy.PackagePolicy (build-run-test-policy "--frozen")]
    [update : pkg_policy.PackagePolicy (build-run-test-policy "--update-lock")]
    (unless
      (and
        (build_run.source-tool-deps-worker-needed?
          1
          false
          (& default)
          true
          true)
        (not
          (build_run.source-tool-deps-worker-needed?
            1
            true
            (& default)
            true
            true))
        (not
          (build_run.source-tool-deps-worker-needed?
            0
            false
            (& default)
            true
            true))
        ;; A local-only package without a lock starts no worker, even frozen.
        (not
          (build_run.source-tool-deps-worker-needed?
            0
            false
            (& frozen)
            false
            false))
        (not
          (build_run.source-tool-deps-worker-needed?
            0
            false
            (& locked)
            false
            false))
        (build_run.source-tool-deps-worker-needed?
          0
          false
          (& locked)
          true
          false)
        (build_run.source-tool-deps-worker-needed?
          0
          false
          (& frozen)
          false
          true)
        (build_run.source-tool-deps-worker-needed? 0 true (& update) true false))
      (io.panic "dependency worker policy table changed"))))

(test
  source-tool-windows-resources-and-manifest-args
  (let
    [inputs : build_run.SourceToolNativeLink
      (source-tool-link-test-add
        (build_run.source-tool-link-inputs-empty)
        (nlf.NativeLinkKind.WindowsResource)
        "app.res")]
    [none-inputs : build_run.SourceToolNativeLink
      (build_run.clone-source-tool-link-inputs (& inputs))]
    (set!
      none-inputs.windows-manifest
      (load.compiler-pkg-windows-manifest-none))
    (let
      [default-args : process.ProcessStringList
        (build_run.source-tool-windows-linker-args
          "input.obj"
          "output.exe"
          (& inputs)
          (& (source-tool-link-test-linked (Windows) (& inputs)))
          false
          "")]
      [none-args : process.ProcessStringList
        (build_run.source-tool-windows-linker-args
          "input.obj"
          "output.exe"
          (& none-inputs)
          (& (source-tool-link-test-linked (Windows) (& none-inputs)))
          false
          "")]
      (unless
        (and
          (build_run.source-tool-closed-executable? (& inputs))
          (build_run.source-tool-closed-executable? (& none-inputs))
          (source-tool-string-list-contains? default-args "app.res")
          (source-tool-string-list-contains?
            default-args
            "input.obj.manifest.res")
          (source-tool-string-list-contains? none-args "app.res")
          (not
            (source-tool-string-list-contains?
              none-args
              "input.obj.manifest.res")))
        (io.panic "windows-resources / windows-manifest linker args mismatch")))))

(test
  source-tool-windows-manifest-structured-label-and-file-limit
  (let
    [structured-inputs : build_run.SourceToolNativeLink
      (build_run.source-tool-link-inputs-empty)]
    (set!
      structured-inputs.windows-manifest
      (load.compiler-pkg-windows-manifest-structured
        (load.CompilerPkgWindowsExecutionLevel.AsInvoker)
        true))
    (set!
      structured-inputs.windows-manifest-origin
      (nlf.NativeLinkOrigin.Package
        "app"
        "/path/to/typelisp.pkg"
        (nlf.NativeLinkPlatform.WindowsOnly)
        0))
    (match (build_run.source-tool-resolve-windows-manifest
      (& structured-inputs))
      [(Err why) (test.assert-true false why)]
      [(Ok request)
        (test.assert-string-eq
          (& request.origin)
          "structured manifest"
          "structured manifest uses path-free conflict label")])
    (let
      [root : String
        (match (fs.try-create-temp-dir "typelisp manifest size")
          [(OkIoString path) path]
          [(ErrIoString error) (io.panic (io.error-message error))])]
      [big-path : String (fs.path-join (& root) "big.manifest")]
      [big-bytes : byte_buf.ByteBuf
        (byte_buf.from-array (__tl_make-array u8 (+ pe_manifest.max-bytes 1)))]
      [file-inputs : build_run.SourceToolNativeLink
        (build_run.source-tool-link-inputs-empty)]
      (source-tool-cleanup-test-ok
        (io.try-write-file (& big-path) (byte_buf.as-bytes (& big-bytes)))
        "write oversized manifest")
      (set!
        file-inputs.windows-manifest
        (load.compiler-pkg-windows-manifest-file (string.copy (& big-path))))
      (match (build_run.source-tool-resolve-windows-manifest (& file-inputs))
        [(Ok _) (test.assert-true false "oversized manifest file accepted")]
        [(Err why)
          (test.assert-true
            (string.contains (& why) "supplied manifest size out of range")
            why)])
      (source-tool-cleanup-test-ok
        (fs.try-remove-file-if-exists (& big-path))
        "remove oversized manifest")
      (source-tool-cleanup-test-ok
        (fs.try-remove-dir-if-exists (& root))
        "remove manifest temp dir"))))

(define (source-tool-link-test-rows
  [inputs : (& build_run.SourceToolNativeLink)]) : String
  (let
    [declared : nlf.NativeLinkFacts (nlf.native-link-declared (& inputs.facts))]
    [out : String ""]
    (for [index (iterator.range 0 (nlf.native-link-facts-len (& declared)))]
      (let
        [fact (nlf.native-link-facts-ref (& declared) index)]
        (set!
          out
          (str_cat.str-cat
            out
            (nlf.native-link-kind-name (& fact.kind))
            " "
            (string.copy (& fact.value))
            " <- "
            (nlf.native-link-declared-by fact)
            "\n"))))
    out))

;; Every declaration is listed in producer order, repeats included, while the
;; linker sees each library, search path, argument and resource once.
(test
  source-tool-link-facts-keep-order-and-repeats
  (let
    [libraries : fs.FsStringVector (fs.string-vector-new)]
    [search-paths : fs.FsStringVector (fs.string-vector-new)]
    [args : fs.FsStringVector (fs.string-vector-new)]
    (fs.string-vector-push! (&mut libraries) "z")
    (fs.string-vector-push! (&mut libraries) "m")
    (fs.string-vector-push! (&mut libraries) "z")
    (fs.string-vector-push! (&mut search-paths) "vendor")
    (fs.string-vector-push! (&mut args) "-Wl,a")
    (fs.string-vector-push! (&mut args) "-Wl,a")
    (let
      [inputs : build_run.SourceToolNativeLink
        (build_run.build-package-link-add-scope
          (build_run.source-tool-link-inputs-empty)
          "dir/"
          "w"
          "dir/typelisp.pkg"
          (nlf.NativeLinkPlatform.LinuxOnly)
          (& (load.CompilerPkgLinkSet libraries search-paths args)))]
      [from : String " <- package `w` (dir/typelisp.pkg) field `linux-"]
      (test.assert-string-eq
        (& (source-tool-link-test-rows (& inputs)))
        (&
          (str_cat.str-cat
            "library z"
            (string.copy (& from))
            "libraries`\nlibrary m"
            (string.copy (& from))
            "libraries`\nlibrary z"
            (string.copy (& from))
            "libraries`\nsearch-path dir/vendor"
            (string.copy (& from))
            "search-paths`\narg -Wl,a"
            (string.copy (& from))
            "args`\narg -Wl,a"
            from
            "args`\n"))
        "declarations")
      (test.assert-true
        (and
          (source-tool-string-list-eq?
            (source-tool-link-test-values
              (Linux)
              (& inputs)
              (nlf.NativeLinkKind.Library))
            (source-tool-test-strings2 "z" "m"))
          (source-tool-string-list-eq?
            (source-tool-link-test-values
              (Linux)
              (& inputs)
              (nlf.NativeLinkKind.RawArg))
            (process.args-single "-Wl,a")))
        "linker views"))))

;; An equal raw argument stays once per declaring scope, and once altogether
;; after a source compile puts everything in one scope.
(test
  source-tool-link-facts-raw-argument-scope
  (let
    [root : build_run.SourceToolNativeLink
      (source-tool-link-test-add
        (source-tool-link-test-add
          (build_run.source-tool-link-inputs-empty)
          (nlf.NativeLinkKind.RawArg)
          "-x")
        (nlf.NativeLinkKind.RawArg)
        "-x")]
    [both : build_run.SourceToolNativeLink
      (build_run.source-tool-link-inputs-merge-with
        (& root)
        (& (build_run.source-tool-link-inputs-scoped (& root) "dep")))]
    (test.assert-true
      (and
        (source-tool-string-list-eq?
          (source-tool-link-test-values
            (Linux)
            (& both)
            (nlf.NativeLinkKind.RawArg))
          (source-tool-test-strings2 "-x" "-x"))
        (source-tool-string-list-eq?
          (source-tool-link-test-values
            (Linux)
            (& (build_run.source-tool-link-inputs-scoped (& both) ""))
            (nlf.NativeLinkKind.RawArg))
          (process.args-single "-x")))
      "raw argument scopes")))

;; Scope and value stay apart where their concatenations are equal.
(test
  source-tool-link-facts-raw-argument-scope-boundary
  (let
    [left : build_run.SourceToolNativeLink
      (source-tool-link-test-add
        (build_run.source-tool-link-inputs-empty)
        (nlf.NativeLinkKind.RawArg)
        "0b")]
    [right : build_run.SourceToolNativeLink
      (source-tool-link-test-add
        (build_run.source-tool-link-inputs-empty)
        (nlf.NativeLinkKind.RawArg)
        "b")]
    [both : build_run.SourceToolNativeLink
      (build_run.source-tool-link-inputs-merge-with
        (& (build_run.source-tool-link-inputs-scoped (& left) "a"))
        (& (build_run.source-tool-link-inputs-scoped (& right) "a0")))]
    (test.assert-true
      (source-tool-string-list-eq?
        (source-tool-link-test-values
          (Linux)
          (& both)
          (nlf.NativeLinkKind.RawArg))
        (source-tool-test-strings2 "0b" "b"))
      "raw argument scope boundary")))

;; An error about an `extern` row names its place; reports name its file.
(test
  source-tool-link-extern-rows-keep-their-place
  (let
    [paths : ast.AstDeclPathList (ast.ast-decl-path-list-new)]
    (ast.ast-decl-path-list-push-with-owner-id
      (&mut paths)
      "a.tl"
      (ci.intern "a.tl"))
    (match (parser.parse-ast-source
      "(unsafe (extern (first) : i64
  (:link-search \"native\")
  (:link-lib \"m\")))")
      [(Ok (Program decls))
        (let
          [inputs : build_run.SourceToolNativeLink
            (build_run.source-tool-link-inputs-from-decls
              (& (deref decls))
              (& paths))]
          (test.assert-string-eq
            (& (source-tool-link-test-rows (& inputs)))
            "search-path native <- extern `first` (a.tl)\nlibrary m <- extern `first` (a.tl)\n"
            "declared by")
          (test.assert-string-eq
            (&
              (build_run.source-tool-link-failure-notes
                "/usr/bin/ld: cannot find -lm: No such file or directory\n"
                (& inputs)))
            "\nnote: native library `m` is required by extern `first` (a.tl:3:3)\nnote: search paths: 'native' and the linker's defaults"
            "failure note"))]
      [_ (test.assert-true false "extern source")])))

;; A relative `:link-search` starts at the file that declares it; an absolute
;; one, a library name and a raw argument stay as written.
(test
  source-tool-link-extern-search-starts-at-its-file
  (for [case (iterator.range 0 5)]
    (let
      [file : String
        (match case
          [0 "main.tl"]
          [1 "src/main.tl"]
          [2 "../app/src/main.tl"]
          [3 "/co/app/src/main.tl"]
          [_ "C:/co/app/src/main.tl"])]
      [dir : String
        (match case
          [0 ""]
          [1 "src/"]
          [2 "../app/src/"]
          [3 "/co/app/src/"]
          [_ "C:/co/app/src/"])]
      [up : String
        (match case
          [0 "../up"]
          [1 "up"]
          [2 "../app/up"]
          [3 "/co/app/up"]
          [_ "C:/co/app/up"])]
      [paths : ast.AstDeclPathList (ast.ast-decl-path-list-new)]
      (for [_ (iterator.range 0 2)]
        (ast.ast-decl-path-list-push-with-owner-id
          (&mut paths)
          (string.copy (& file))
          (ci.intern (string.copy (& file)))))
      (match (parser.parse-ast-source
        "(module dep.lib)
(unsafe (extern (f) : i64 (:link-lib \"m\") (:link-search \"./native/lib\")
  (:link-search \"../up\") (:link-search \"/abs/./x\") (:link-arg \"./x.o\")))")
        [(Ok (Program decls))
          (let
            [inputs : build_run.SourceToolNativeLink
              (build_run.source-tool-link-inputs-from-decls
                (& (deref decls))
                (& paths))]
            [first (nlf.native-link-facts-ref (& inputs.facts) 0)]
            [by : String (str_cat.str-cat " <- extern `f` (" (& file) ")\n")]
            (test.assert-string-eq
              (& (source-tool-link-test-rows (& inputs)))
              (&
                (str_cat.str-cat
                  (str_cat.str-cat "library m" (& by))
                  (str_cat.str-cat "search-path " (& dir) "native/lib" (& by))
                  (str_cat.str-cat "search-path " (& up) (& by))
                  (str_cat.str-cat "search-path /abs/./x" (& by))
                  (str_cat.str-cat "arg ./x.o" (& by))))
              "resolved rows")
            (match (& first.origin)
              [(Extern _ _ _ module _)
                (test.assert-string-eq module "dep.lib" "module")]
              [_ (test.assert-true false "extern origin")]))]
        [_ (test.assert-true false "extern source")]))))

;; The rows of a program start at their own files and carry their own modules,
;; also the entry file's rows on both sides of its imports.
(test
  source-tool-link-extern-rows-of-a-program
  (for [dir (array "target" "target/extern-rows" "target/extern-rows/lib")]
    (source-tool-cleanup-test-ok (fs.try-mkdir-if-missing dir) dir))
  (for [name (array "one" "two")]
    (let
      [path : String (str_cat.str-cat "target/extern-rows/lib/" (& name) ".tl")]
      [text : String
        (str_cat.str-cat
          "(unsafe (extern (raw) : i64 (:symbol \""
          (& name)
          "\") (:link-search \"native\")))
(define (get) : i64 (unsafe (raw)))")]
      (source-tool-cleanup-test-ok
        (io.try-write-file (& path) (byte_buf.str-as-bytes (& text)))
        name)))
  (for [module (array "" "app")]
    (let
      [entry : String "target/extern-rows/main.tl"]
      [text : String
        (str_cat.str-cat
          (if (string.eq module "")
            ""
            "(module app)\n")
          "(unsafe (extern (first) : i64 (:link-search \"native\")))
(import lib.one as one)
(import lib.two as two)
(unsafe (extern (last) : i64 (:link-search \"../native\")))
(define (main) : i64
  (+ (+ (one.get) (two.get)) (unsafe (+ (first) (last)))))")]
      (source-tool-cleanup-test-ok
        (io.try-write-file (& entry) (byte_buf.str-as-bytes (& text)))
        "entry")
      (match (load.compiler-load-file-with-paths-and-roots
        (& entry)
        (sym_i64_env.sym-i64-empty)
        (& (cli_svec.new)))
        [(Ok decls paths _ _)
          (let
            [inputs : build_run.SourceToolNativeLink
              (build_run.source-tool-link-inputs-from-decls (& decls) (& paths))]
            [out : String ""]
            (for [fact (& inputs.facts.rows)]
              (match (& fact.origin)
                [(Extern _ symbol path name _)
                  (set!
                    out
                    (str_cat.str-cat
                      (str_cat.str-cat out symbol " " (& fact.value))
                      (str_cat.str-cat " " path " [" name "]\n")))]
                [_ (test.assert-true false "extern origin")]))
            (test.assert-string-eq
              (& out)
              (&
                (str_cat.str-cat
                  (str_cat.str-cat
                    "first target/extern-rows/native target/extern-rows/main.tl ["
                    (& module)
                    "]\n")
                  "one target/extern-rows/lib/native target/extern-rows/lib/one.tl [lib.one]
two target/extern-rows/lib/native target/extern-rows/lib/two.tl [lib.two]
"
                  (str_cat.str-cat
                    "last target/native target/extern-rows/main.tl ["
                    (& module)
                    "]\n")))
              "rows"))]
        [(Err _) (test.assert-true false "load")]))))

;; A package lowers its declarations under the names its symbols use, and their
;; provenance keeps the file. A synthetic provenance names none.
(test
  source-tool-link-extern-file-is-its-provenance
  (for [synthetic? (iterator.range 0 2)]
    (let
      [paths : ast.AstDeclPathList (ast.ast-decl-path-list-new)]
      (ast.ast-decl-path-list-push-with-owner-and-provenance-id
        (&mut paths)
        "app/src/main.tl"
        (ci.intern "app/src/main.tl")
        (ci.intern
          (if (= synthetic? 1)
            "<generated>"
            "/work/app/src/main.tl")))
      (match (parser.parse-ast-source
        "(unsafe (extern (f) : i64 (:link-search \"native\")))")
        [(Ok (Program decls))
          (test.assert-string-eq
            (&
              (source-tool-link-test-rows
                (&
                  (build_run.source-tool-link-inputs-from-decls
                    (& (deref decls))
                    (& paths)))))
            (if (= synthetic? 1)
              "search-path app/src/native <- extern `f` (app/src/main.tl)\n"
              "search-path /work/app/src/native <- extern `f` (/work/app/src/main.tl)\n")
            "declaring file")]
        [_ (test.assert-true false "extern source")]))))

;; A hydrated archive links but is nobody's declaration.
(test
  source-tool-link-facts-hydrated-archive-is-unlisted
  (let
    [inputs : build_run.SourceToolNativeLink
      (source-tool-link-test-add
        (build_run.source-tool-link-inputs-empty)
        (nlf.NativeLinkKind.Archive)
        "libstdlib.a")]
    [linked : nlf.NativeLinkFacts
      (source-tool-link-test-linked (Linux) (& inputs))]
    (test.assert-true
      (and
        (build_run.source-tool-link-inputs-have-archives? (& inputs))
        (source-tool-string-list-eq?
          (source-tool-link-test-values
            (Linux)
            (& inputs)
            (nlf.NativeLinkKind.Archive))
          (process.args-single "libstdlib.a"))
        (=
          (nlf.native-link-facts-len
            (& (nlf.native-link-declared (& inputs.facts))))
          0)
        (string.eq
          (&
            (nlf.native-link-declared-by
              (nlf.native-link-facts-ref (& linked) 0)))
          ""))
      "hydrated archive")))

;; A repeat of `--as-needed` links only where it switches the state, and a
;; library or shared object linked as needed links again where it is not, as
;; with GNU ld.
(test
  source-tool-link-rows-keep-as-needed-switches
  (let
    [inputs : build_run.SourceToolNativeLink
      (build_run.source-tool-link-inputs-empty)]
    [out : String ""]
    (for [value
      (array
        "m"
        "-Wl,--as-needed"
        "m"
        "-Wl,--as-needed"
        "z"
        "-Wl,--no-as-needed"
        "z"
        "z"
        "-Wl,--as-needed"
        "z"
        "a.o"
        "./b.so"
        "-Wl,--no-as-needed"
        "a.o"
        "./b.so"
        "./b.so")]
      (set!
        inputs
        (source-tool-link-test-add
          inputs
          (if (= (string.string-length value) 1)
            (nlf.NativeLinkKind.Library)
            (nlf.NativeLinkKind.RawArg))
          value)))
    (let
      [linked : nlf.NativeLinkFacts
        (source-tool-link-test-linked (Linux) (& inputs))]
      (for [row (& linked.rows)]
        (set! out (str_cat.str-cat out (& row.value) " "))))
    (test.assert-string-eq
      (& out)
      "m -Wl,--as-needed z -Wl,--no-as-needed z -Wl,--as-needed a.o ./b.so -Wl,--no-as-needed ./b.so "
      "linked rows")))

;; Raw library arguments (`-l`, `-Wl,-l`, `--library`, `-pthread`) linked under
;; `--as-needed` stay when repeated after `--no-as-needed`, while non-library
;; raw arguments stay deduplicated.
(test
  source-tool-link-rows-keep-raw-library-args-across-as-needed
  (let
    [inputs : build_run.SourceToolNativeLink
      (build_run.source-tool-link-inputs-empty)]
    [out : String ""]
    (for [value
      (array
        "-L/tmp/lib"
        "-Wl,--as-needed"
        "-lfoo"
        "-lfoo"
        "-Wl,-lbar"
        "-Wl,-l,baz"
        "-Wl,--library=qux"
        "-Wl,--library,quux"
        "-pthread"
        "-Wl,-rpath,-lnotlib"
        "-Wl,--no-as-needed"
        "-L/tmp/lib"
        "-Wl,-rpath,-lnotlib"
        "-lfoo"
        "-lfoo"
        "-Wl,-lbar"
        "-Wl,-l,baz"
        "-Wl,--library=qux"
        "-Wl,--library,quux"
        "-pthread"
        "-pthread")]
      (set!
        inputs
        (source-tool-link-test-add inputs (nlf.NativeLinkKind.RawArg) value)))
    (let
      [linked : nlf.NativeLinkFacts
        (source-tool-link-test-linked (Linux) (& inputs))]
      (for [row (& linked.rows)]
        (set! out (str_cat.str-cat out (& row.value) " "))))
    (test.assert-string-eq
      (& out)
      "-L/tmp/lib -Wl,--as-needed -lfoo -Wl,-lbar -Wl,-l,baz -Wl,--library=qux -Wl,--library,quux -pthread -Wl,-rpath,-lnotlib -Wl,--no-as-needed -lfoo -Wl,-lbar -Wl,-l,baz -Wl,--library=qux -Wl,--library,quux -pthread "
      "raw library args repeated across --as-needed/--no-as-needed")))

;; Repeating a library (`(Library)` or raw `-l` / `-Wl,-l` / `--library` /
;; `-pthread`) across `-Bstatic` and `-Bdynamic` (including comma-separated
;; `-Wl,...` lists) keeps both lookups while still deduplicating repeats in the
;; same mode.
(test
  source-tool-link-rows-keep-libraries-across-bstatic-bdynamic
  (let
    [inputs : build_run.SourceToolNativeLink
      (build_run.source-tool-link-inputs-empty)]
    [out : String ""]
    (for [value
      (array
        "-Wl,-Bstatic"
        "p"
        "p"
        "-lpick"
        "-lpick"
        "-Wl,-lpick"
        "-Wl,-l,pick"
        "-Wl,--library=pick"
        "-Wl,--library,pick"
        "-pthread"
        "a.o"
        "./b.so"
        "-Wl,-z,relro,-Bdynamic"
        "p"
        "p"
        "-lpick"
        "-lpick"
        "-Wl,-lpick"
        "-Wl,-l,pick"
        "-Wl,--library=pick"
        "-Wl,--library,pick"
        "-pthread"
        "a.o"
        "./b.so"
        "-Wl,-z,now,-Bstatic,--as-needed"
        "-lmix"
        "-Wl,-Bdynamic"
        "-lmix"
        "-Wl,--no-as-needed"
        "-lmix"
        "-lmix")]
      (set!
        inputs
        (source-tool-link-test-add
          inputs
          (if (= (string.string-length value) 1)
            (nlf.NativeLinkKind.Library)
            (nlf.NativeLinkKind.RawArg))
          value)))
    (let
      [linked : nlf.NativeLinkFacts
        (source-tool-link-test-linked (Linux) (& inputs))]
      (for [row (& linked.rows)]
        (set! out (str_cat.str-cat out (& row.value) " "))))
    (test.assert-string-eq
      (& out)
      "-Wl,-Bstatic p -lpick -Wl,-lpick -Wl,-l,pick -Wl,--library=pick -Wl,--library,pick -pthread a.o ./b.so -Wl,-z,relro,-Bdynamic p -lpick -Wl,-lpick -Wl,-l,pick -Wl,--library=pick -Wl,--library,pick -pthread -Wl,-z,now,-Bstatic,--as-needed -lmix -Wl,-Bdynamic -lmix -Wl,--no-as-needed -lmix "
      "libraries repeated across -Bstatic/-Bdynamic")))

(test
  source-tool-windows-sealed-link-plan-wiring
  (let
    [tmp : String
      (match (fs.try-create-temp-dir "win-sealed-plan")
        [(OkIoString d) d]
        [(ErrIoString _) ""])]
    [um-dir : String (fs.path-join (& tmp) "um")]
    [work-dir : String (fs.path-join (& tmp) "work")]
    [arch : (__tl_dyn-array u8)
      (byte_buf.to-array (byte_buf.from-string "!<arch>\n"))]
    [sha : (Array u8 32) (make-array u8 32)]
    [lib-roots : (__tl_dyn-array native_types.NativeRootBinding)
      (__tl_make-array native_types.NativeRootBinding 1)]
    [pfiles : (__tl_dyn-array native_types.ProfileFile)
      (__tl_make-array native_types.ProfileFile 1)]
    (match (fs.try-mkdir-if-missing (& um-dir))
      [_ unit])
    (match (fs.try-mkdir-if-missing (& work-dir))
      [_ unit])
    (io.write-file
      (& (fs.path-join (& um-dir) "kernel32.lib"))
      (__tl_bytes-view (& arch) 0 (array-length (& arch))))
    (io.write-file
      (& (fs.path-join (& um-dir) "ntdll.lib"))
      (__tl_bytes-view (& arch) 0 (array-length (& arch))))
    (io.write-file
      (& (fs.path-join (& um-dir) "user32.lib"))
      (__tl_bytes-view (& arch) 0 (array-length (& arch))))
    (set!
      (array-ref lib-roots 0)
      (native_types.NativeRootBinding "um-lib" (string.copy (& um-dir))))
    (set!
      (array-ref pfiles 0)
      (native_types.ProfileFile
        "kernel32"
        (native_types.NativePathRef
          "um-lib"
          "kernel32.lib"
          (native_types.ImportLibraryFile)
          (native_types.ExactContent
            (native_types.ContentIdentity (cast 1 : u32) sha)))))
    (let
      [tools : native_tools.SourceToolBindings
        (native_tools.SourceToolBindings
          (process.command-with-exact-env-list
            (process.command
              (fs.path-join (& tmp) "link.exe")
              (process.args-empty))
            (process.env-empty))
          (process.command "" (process.args-empty))
          (string.copy (& work-dir))
          (native_tools.SourceToolOrigins "" "toolchain profile test" "unused")
          (native_tools.ProfileSealed
            (native_tools.SealedSelection
              (native_tools.SelectionSource
                "test.md.console"
                "--toolchain-profile"
                "gen1"
                "")
              lib-roots
              pfiles
              (win_plan.MsvcLink)
              (native_types.ExactContent
                (native_types.ContentIdentity (cast 1 : u32) sha))
              false
              true))
          (native_tools.LinkModeAuto))]
      [inputs-ok : build_run.SourceToolNativeLink
        (source-tool-link-test-add
          (build_run.source-tool-link-inputs-empty)
          (nlf.NativeLinkKind.Library)
          "user32")]
      [inputs-raw : build_run.SourceToolNativeLink
        (source-tool-link-test-add
          (build_run.source-tool-link-inputs-empty)
          (nlf.NativeLinkKind.RawArg)
          "/NOLOGO")]
      [obj : String (fs.path-join (& work-dir) "app.obj")]
      [bin : String (fs.path-join (& work-dir) "app.exe")]
      (match (build_run.source-tool-windows-link-plan
        (& tools)
        (string.copy (& obj))
        (string.copy (& bin))
        (& inputs-ok)
        true
        "app.pdb"
        false)
        [(Ok plan)
          (let
            [argv : process.ProcessStringList
              (process.command-argv (& plan.command))]
            (test.assert-true plan.sealed? "plan is marked sealed")
            (test.assert-true
              plan.artifacts.ilk-disabled
              "ILK disabled in inventory")
            (test.assert-true
              (string.eq (& plan.artifacts.pdb-altpath) "app.pdb")
              "logical PDB altpath")
            (test.assert-true
              (process.command-env-exact? (& plan.command))
              "exact child env")
            (test.assert-true
              (source-tool-string-list-contains? argv "/INCREMENTAL:NO")
              "pins /INCREMENTAL:NO")
            (test.assert-true
              (source-tool-string-list-contains? argv "/PDBALTPATH:app.pdb")
              "pins /PDBALTPATH")
            (test.assert-true
              (not (source-tool-string-list-contains? argv "user32.lib"))
              "never passes bare user32.lib")
            (test.assert-true
              (not (source-tool-string-list-contains? argv "kernel32.lib"))
              "never passes bare kernel32.lib"))]
        [(Err why) (test.assert-true false why)])
      (match (build_run.source-tool-windows-link-plan
        (& tools)
        obj
        bin
        (& inputs-raw)
        false
        ""
        false)
        [(Ok _)
          (test.assert-true
            false
            "raw --link-arg must fail closed on sealed Windows path")]
        [(Err why)
          (test.assert-true
            (string.contains (& why) "unsafe-argument")
            (str_cat.str-cat "expected unsafe-argument rejection, got: " why))]))
    (match (fs.try-remove-file-if-exists
      (& (fs.path-join (& um-dir) "kernel32.lib")))
      [_ unit])
    (match (fs.try-remove-file-if-exists
      (& (fs.path-join (& um-dir) "ntdll.lib")))
      [_ unit])
    (match (fs.try-remove-file-if-exists
      (& (fs.path-join (& um-dir) "user32.lib")))
      [_ unit])
    (match (fs.try-remove-dir-if-exists (& um-dir))
      [_ unit])
    (match (fs.try-remove-dir-if-exists (& work-dir))
      [_ unit])
    (match (fs.try-remove-dir-if-exists (& tmp))
      [_ unit])))

(test
  source-tool-windows-sealed-link-plan-later-search-and-nested-sealed-lib
  (let
    [tmp : String
      (match (fs.try-create-temp-dir "win-sealed-nested")
        [(OkIoString d) d]
        [(ErrIoString _) ""])]
    [sdk-dir : String (fs.path-join (& tmp) "sdk")]
    [um-dir : String (fs.path-join (& sdk-dir) "um")]
    [um-x64-dir : String (fs.path-join (& um-dir) "x64")]
    [extra-dir : String (fs.path-join (& tmp) "extra")]
    [work-dir : String (fs.path-join (& tmp) "work")]
    [arch : (__tl_dyn-array u8)
      (byte_buf.to-array (byte_buf.from-string "!<arch>\n"))]
    [sha : (Array u8 32) (make-array u8 32)]
    [lib-roots : (__tl_dyn-array native_types.NativeRootBinding)
      (__tl_make-array native_types.NativeRootBinding 1)]
    [pfiles : (__tl_dyn-array native_types.ProfileFile)
      (__tl_make-array native_types.ProfileFile 2)]
    (match (fs.try-mkdir-if-missing (& sdk-dir))
      [_ unit])
    (match (fs.try-mkdir-if-missing (& um-dir))
      [_ unit])
    (match (fs.try-mkdir-if-missing (& um-x64-dir))
      [_ unit])
    (match (fs.try-mkdir-if-missing (& extra-dir))
      [_ unit])
    (match (fs.try-mkdir-if-missing (& work-dir))
      [_ unit])
    ;; Nested profile libraries only exist under sdk/um/x64, never flat at sdk/.
    (io.write-file
      (& (fs.path-join (& um-x64-dir) "kernel32.lib"))
      (__tl_bytes-view (& arch) 0 (array-length (& arch))))
    (io.write-file
      (& (fs.path-join (& um-x64-dir) "user32.lib"))
      (__tl_bytes-view (& arch) 0 (array-length (& arch))))
    ;; Library resolved via a SearchPath row added AFTER Library rows.
    (io.write-file
      (& (fs.path-join (& extra-dir) "extralib.lib"))
      (__tl_bytes-view (& arch) 0 (array-length (& arch))))
    (set!
      (array-ref lib-roots 0)
      (native_types.NativeRootBinding "sdk-lib" (string.copy (& sdk-dir))))
    (set!
      (array-ref pfiles 0)
      (native_types.ProfileFile
        "kernel32"
        (native_types.NativePathRef
          "sdk-lib"
          "um/x64/kernel32.lib"
          (native_types.ImportLibraryFile)
          (native_types.ExactContent
            (native_types.ContentIdentity (cast 1 : u32) sha)))))
    (set!
      (array-ref pfiles 1)
      (native_types.ProfileFile
        "user32"
        (native_types.NativePathRef
          "sdk-lib"
          "um/x64/user32.lib"
          (native_types.ImportLibraryFile)
          (native_types.ExactContent
            (native_types.ContentIdentity (cast 1 : u32) sha)))))
    (let
      [tools : native_tools.SourceToolBindings
        (native_tools.SourceToolBindings
          (process.command-with-exact-env-list
            (process.command
              (fs.path-join (& tmp) "link.exe")
              (process.args-empty))
            (process.env-empty))
          (process.command "" (process.args-empty))
          (string.copy (& work-dir))
          (native_tools.SourceToolOrigins "" "toolchain profile test" "unused")
          (native_tools.ProfileSealed
            (native_tools.SealedSelection
              (native_tools.SelectionSource
                "test.nested.console"
                "--toolchain-profile"
                "gen1"
                "")
              lib-roots
              pfiles
              (win_plan.MsvcLink)
              (native_types.ExactContent
                (native_types.ContentIdentity (cast 1 : u32) sha))
              false
              true))
          (native_tools.LinkModeAuto))]
      [inputs : build_run.SourceToolNativeLink
        (source-tool-link-test-add
          (source-tool-link-test-add
            (source-tool-link-test-add
              (build_run.source-tool-link-inputs-empty)
              (nlf.NativeLinkKind.Library)
              "extralib")
            (nlf.NativeLinkKind.Library)
            "user32")
          (nlf.NativeLinkKind.SearchPath)
          (& extra-dir))]
      [obj : String (fs.path-join (& work-dir) "app.obj")]
      [bin : String (fs.path-join (& work-dir) "app.exe")]
      [path-mode : win_plan.WindowsPathMode
        (cfg
          windows
          (win_plan.WindowsHostPaths)
          (if (win_plan.windows-absolute-path? (& work-dir))
            (win_plan.WindowsHostPaths)
            (win_plan.PosixFakeToolHostPaths)))]
      [expected-extra : String
        (win_plan.join-host-path (& extra-dir) "extralib.lib" (& path-mode))]
      [expected-k32 : String
        (win_plan.join-host-path
          (& sdk-dir)
          "um/x64/kernel32.lib"
          (& path-mode))]
      [expected-u32 : String
        (win_plan.join-host-path (& sdk-dir) "um/x64/user32.lib" (& path-mode))]
      (match (build_run.source-tool-windows-link-plan
        (& tools)
        obj
        bin
        (& inputs)
        false
        ""
        false)
        [(Ok plan)
          (let
            [argv : process.ProcessStringList
              (process.command-argv (& plan.command))]
            (test.assert-true
              (source-tool-string-list-contains? argv (& expected-extra))
              "resolves Library via later SearchPath row")
            (test.assert-true
              (source-tool-string-list-contains? argv (& expected-k32))
              "matches nested sealed profile kernel32.lib by leaf basename")
            (test.assert-true
              (source-tool-string-list-contains? argv (& expected-u32))
              "matches nested sealed profile user32.lib by leaf basename")
            (test.assert-true
              (not (source-tool-string-list-contains? argv "extralib.lib"))
              "never passes bare extralib.lib")
            (test.assert-true
              (not (source-tool-string-list-contains? argv "kernel32.lib"))
              "never passes bare kernel32.lib"))]
        [(Err why) (test.assert-true false why)]))
    (match (fs.try-remove-file-if-exists
      (& (fs.path-join (& um-x64-dir) "kernel32.lib")))
      [_ unit])
    (match (fs.try-remove-file-if-exists
      (& (fs.path-join (& um-x64-dir) "user32.lib")))
      [_ unit])
    (match (fs.try-remove-file-if-exists
      (& (fs.path-join (& extra-dir) "extralib.lib")))
      [_ unit])
    (match (fs.try-remove-dir-if-exists (& um-x64-dir))
      [_ unit])
    (match (fs.try-remove-dir-if-exists (& um-dir))
      [_ unit])
    (match (fs.try-remove-dir-if-exists (& sdk-dir))
      [_ unit])
    (match (fs.try-remove-dir-if-exists (& extra-dir))
      [_ unit])
    (match (fs.try-remove-dir-if-exists (& work-dir))
      [_ unit])
    (match (fs.try-remove-dir-if-exists (& tmp))
      [_ unit])))

(test
  source-tool-windows-stage-long-archive
  (let
    [tmp : String
      (match (fs.try-create-temp-dir "win-long-arch")
        [(OkIoString d) d]
        [(ErrIoString _) ""])]
    [um-dir : String (fs.path-join (& tmp) "um")]
    [work-dir : String (fs.path-join (& tmp) "w")]
    [deep-dir : String
      (fs.path-join (& tmp) "deep-archive-subdir-for-windows-staging-test")]
    [deep-lib : String (fs.path-join (& deep-dir) "r.lib")]
    [view-lib : String (fs.path-join (& tmp) "dep.lib")]
    [arch : (__tl_dyn-array u8)
      (byte_buf.to-array (byte_buf.from-string "!<arch>\n"))]
    [arch-digest : String
      (match (sha256.digest
        (__tl_bytes-view (& arch) 0 (array-length (& arch))))
        [(sha256.Sha256FinalizeOk h) (sha256.to-hex (& h))]
        [_ ""])]
    [sha : (Array u8 32) (make-array u8 32)]
    [lib-roots : (__tl_dyn-array native_types.NativeRootBinding)
      (__tl_make-array native_types.NativeRootBinding 1)]
    [pfiles : (__tl_dyn-array native_types.ProfileFile)
      (__tl_make-array native_types.ProfileFile 1)]
    (match (fs.try-mkdir-if-missing (& um-dir))
      [_ unit])
    (match (fs.try-mkdir-if-missing (& work-dir))
      [_ unit])
    (match (fs.try-mkdir-if-missing (& deep-dir))
      [_ unit])
    (io.write-file
      (& (fs.path-join (& um-dir) "kernel32.lib"))
      (__tl_bytes-view (& arch) 0 (array-length (& arch))))
    (io.write-file
      (& deep-lib)
      (__tl_bytes-view (& arch) 0 (array-length (& arch))))
    (set!
      (array-ref lib-roots 0)
      (native_types.NativeRootBinding "um-lib" (string.copy (& um-dir))))
    (set!
      (array-ref pfiles 0)
      (native_types.ProfileFile
        "kernel32"
        (native_types.NativePathRef
          "um-lib"
          "kernel32.lib"
          (native_types.ImportLibraryFile)
          (native_types.ExactContent
            (native_types.ContentIdentity (cast 1 : u32) sha)))))
    (let
      [tools : native_tools.SourceToolBindings
        (native_tools.SourceToolBindings
          (process.command-with-exact-env-list
            (process.command
              (fs.path-join (& tmp) "link.exe")
              (process.args-empty))
            (process.env-empty))
          (process.command "" (process.args-empty))
          (string.copy (& work-dir))
          (native_tools.SourceToolOrigins "" "toolchain profile test" "unused")
          (native_tools.ProfileSealed
            (native_tools.SealedSelection
              (native_tools.SelectionSource
                "test.long.console"
                "--toolchain-profile"
                "gen1"
                "")
              lib-roots
              pfiles
              (win_plan.MsvcLink)
              (native_types.ExactContent
                (native_types.ContentIdentity (cast 1 : u32) sha))
              false
              true))
          (native_tools.LinkModeAuto))]
      [inputs : build_run.SourceToolNativeLink
        (source-tool-link-test-add
          (build_run.source-tool-link-inputs-empty)
          (nlf.NativeLinkKind.Archive)
          (& view-lib))]
      [obj : String (fs.path-join (& work-dir) "o.obj")]
      [bin : String (fs.path-join (& work-dir) "r.exe")]
      [staged-paths : cli_svec.Vec (cli_svec.new)]
      [bad-paths : cli_svec.Vec (cli_svec.new)]
      [bad-inputs : build_run.SourceToolNativeLink
        (build_run.clone-source-tool-link-inputs (& inputs))]
      [oversized-paths : cli_svec.Vec (cli_svec.new)]
      [oversized-inputs : build_run.SourceToolNativeLink
        (build_run.clone-source-tool-link-inputs (& inputs))]
      [path-mode : win_plan.WindowsPathMode
        (cfg
          windows
          (win_plan.WindowsHostPaths)
          (if (win_plan.windows-absolute-path? (& work-dir))
            (win_plan.WindowsHostPaths)
            (win_plan.PosixFakeToolHostPaths)))]
      [expected-staged : String
        (native_tools.compiler-invocation-path
          (& (str_cat.str-cat (string.copy (& obj)) ".a0.lib"))
          (& tools.cwd))]
      [expected-staged-arg : String
        (win_plan.normalize-host-path (& expected-staged) (& path-mode))]
      (pa.add!
        (&mut inputs.facts.archives)
        (pa.Archive
          (string.copy (& view-lib))
          "h"
          "i"
          (string.copy (& deep-lib))
          (array-length (& arch))
          (string.copy (& arch-digest))))
      (pa.add!
        (&mut bad-inputs.facts.archives)
        (pa.Archive
          (string.copy (& view-lib))
          "h"
          "i"
          (string.copy (& deep-lib))
          (array-length (& arch))
          "0000000000000000000000000000000000000000000000000000000000000000"))
      (pa.add!
        (&mut oversized-inputs.facts.archives)
        (pa.Archive
          (string.copy (& view-lib))
          "h"
          "i"
          (string.copy (& deep-lib))
          (- (array-length (& arch)) 1)
          (string.copy (& arch-digest))))
      (test.assert-true
        (not
          (build_run.source-tool-windows-archive-path-too-long? (& deep-lib) 0))
        "non-positive limit disables staging")
      (test.assert-true
        (build_run.source-tool-windows-archive-path-too-long?
          (& deep-lib)
          (string.string-length (& deep-lib)))
        "limit triggers at exact path length")
      (match (build_run.source-tool-windows-stage-long-archives!
        (& tools)
        (& obj)
        (&mut bad-inputs)
        (&mut bad-paths)
        (string.string-length (& deep-lib)))
        [(Ok) (test.assert-true false "digest mismatch must reject staging")]
        [(Err why)
          (test.assert-true
            (string.contains (& why) "missing or changed selected archive")
            why)])
      (build_run.source-tool-remove-link-files (& bad-paths))
      (test.assert-true
        (= (cli_svec.len (& bad-paths)) 0)
        "digest mismatch records no staged path")
      (test.assert-true
        (not (io.file-exists? (string.copy (& expected-staged))))
        "digest mismatch leaks no staged archive")
      (match (build_run.source-tool-windows-stage-long-archives!
        (& tools)
        (& obj)
        (&mut oversized-inputs)
        (&mut oversized-paths)
        (string.string-length (& deep-lib)))
        [(Ok) (test.assert-true false "oversized archive must reject staging")]
        [(Err why)
          (test.assert-true
            (string.contains (& why) "missing or changed selected archive")
            why)])
      (test.assert-true
        (= (cli_svec.len (& oversized-paths)) 0)
        "oversized archive records no staged path")
      (test.assert-true
        (not (io.file-exists? (string.copy (& expected-staged))))
        "oversized archive leaks no staged archive")
      (cfg
        (not windows)
        (begin
          (let
            [link-lib : String (fs.path-join (& deep-dir) "s.lib")]
            [link-inputs : build_run.SourceToolNativeLink
              (build_run.clone-source-tool-link-inputs (& inputs))]
            [link-paths : cli_svec.Vec (cli_svec.new)]
            [target-c (io.c-string (& deep-lib))]
            [link-c (io.c-string (& link-lib))]
            [sym-status : i64
              (unsafe
                (syscall
                  88
                  (cast (ptr->int (io.array-const-ptr target-c)) : i64)
                  (cast (ptr->int (io.array-const-ptr link-c)) : i64)))]
            (test.assert-true (= sym-status 0) "creates archive symlink")
            (set!
              (array-ref link-inputs.facts.archives.items.slots 0).file
              (string.copy (& link-lib)))
            (match (build_run.source-tool-windows-stage-long-archives!
              (& tools)
              (& obj)
              (&mut link-inputs)
              (&mut link-paths)
              (string.string-length (& link-lib)))
              [(Ok)
                (test.assert-true false "symlink archive must reject staging")]
              [(Err why)
                (test.assert-true
                  (string.contains (& why) "non-regular or linked archive")
                  why)])
            (test.assert-true
              (= (cli_svec.len (& link-paths)) 0)
              "symlink archive records no staged path")
            (test.assert-true
              (not (io.file-exists? (string.copy (& expected-staged))))
              "symlink archive leaks no staged archive")
            (match (fs.try-remove-file-if-exists (& link-lib))
              [_ unit]))
          (let
            [deep-c (io.c-string (& deep-lib))]
            [chmod-ro : i64
              (unsafe
                (syscall
                  90
                  (cast (ptr->int (io.array-const-ptr deep-c)) : i64)
                  292))]
            [ro-inputs : build_run.SourceToolNativeLink
              (build_run.clone-source-tool-link-inputs (& inputs))]
            [ro-paths : cli_svec.Vec (cli_svec.new)]
            (test.assert-true
              (= chmod-ro 0)
              "chmod 0444 marks archive read-only")
            (match (build_run.source-tool-windows-stage-long-archives!
              (& tools)
              (& obj)
              (&mut ro-inputs)
              (&mut ro-paths)
              (string.string-length (& deep-lib)))
              [(Err why) (test.assert-true false why)]
              [(Ok)
                (test.assert-true
                  (= (cli_svec.len (& ro-paths)) 1)
                  "read-only archive stages cleanly")])
            (build_run.source-tool-remove-link-files (& ro-paths))
            (let
              [chmod-sticky : i64
                (unsafe
                  (syscall
                    90
                    (cast (ptr->int (io.array-const-ptr deep-c)) : i64)
                    804))]
              [sticky-inputs : build_run.SourceToolNativeLink
                (build_run.clone-source-tool-link-inputs (& inputs))]
              [sticky-paths : cli_svec.Vec (cli_svec.new)]
              (test.assert-true
                (= chmod-sticky 0)
                "chmod 01444 sets read-only + sticky bit")
              (match (build_run.source-tool-windows-stage-long-archives!
                (& tools)
                (& obj)
                (&mut sticky-inputs)
                (&mut sticky-paths)
                (string.string-length (& deep-lib)))
                [(Err why) (test.assert-true false why)]
                [(Ok)
                  (test.assert-true
                    (= (cli_svec.len (& sticky-paths)) 1)
                    "read-only sticky archive stages via snapshot-identified?")])
              (build_run.source-tool-remove-link-files (& sticky-paths)))
            (let
              [chmod-rw : i64
                (unsafe
                  (syscall
                    90
                    (cast (ptr->int (io.array-const-ptr deep-c)) : i64)
                    420))]
              (test.assert-true (= chmod-rw 0) "restores archive mode")))))
      (match (build_run.source-tool-windows-stage-long-archives!
        (& tools)
        (& obj)
        (&mut inputs)
        (&mut staged-paths)
        (string.string-length (& deep-lib)))
        [(Err why) (test.assert-true false why)]
        [(Ok)
          (test.assert-true
            (= (cli_svec.len (& staged-paths)) 1)
            "records one staged archive path")
          (test.assert-true
            (string.eq
              (& (cli_svec.get (& staged-paths) 0 ""))
              (& expected-staged))
            "stages beside obj-path with short name")
          (match (build_run.source-tool-windows-link-plan
            (& tools)
            obj
            bin
            (& inputs)
            false
            ""
            false)
            [(Err why) (test.assert-true false why)]
            [(Ok plan)
              (let
                [argv : process.ProcessStringList
                  (process.command-argv (& plan.command))]
                (test.assert-true
                  (source-tool-string-list-contains?
                    argv
                    (& expected-staged-arg))
                  "passes staged archive path to linker")
                (test.assert-true
                  (not (source-tool-string-list-contains? argv (& deep-lib)))
                  "does not pass overlong archive path to linker"))])])
      (build_run.source-tool-remove-link-files (& staged-paths))
      (test.assert-true
        (not (io.file-exists? expected-staged))
        "cleanup removes staged archive"))
    (match (fs.try-remove-file-if-exists (& deep-lib))
      [_ unit])
    (match (fs.try-remove-file-if-exists
      (& (fs.path-join (& um-dir) "kernel32.lib")))
      [_ unit])
    (match (fs.try-remove-dir-if-exists (& deep-dir))
      [_ unit])
    (match (fs.try-remove-dir-if-exists (& um-dir))
      [_ unit])
    (match (fs.try-remove-dir-if-exists (& work-dir))
      [_ unit])
    (match (fs.try-remove-dir-if-exists (& tmp))
      [_ unit])))

(define (assert-windows-archive-parent-leaf
  [input : (& str)]
  [want-parent : (& str)]
  [want-leaf : (& str)]
  [label : (& str)]) : unit
  (let
    [got : (Tuple String String)
      (build_run.source-tool-windows-archive-parent-leaf input)]
    (test.assert-true
      (string.eq (& (tuple-ref got 0)) want-parent)
      (str_cat.str-cat (string.copy label) ": parent"))
    (test.assert-true
      (string.eq (& (tuple-ref got 1)) want-leaf)
      (str_cat.str-cat (string.copy label) ": leaf"))))

(test
  source-tool-windows-archive-parent-leaf
  (assert-windows-archive-parent-leaf
    "C:/very_long_archive_name.lib"
    "C:/"
    "very_long_archive_name.lib"
    "drive root forward slash")
  (assert-windows-archive-parent-leaf
    "C:\\very_long_archive_name.lib"
    "C:\\"
    "very_long_archive_name.lib"
    "drive root backslash")
  (assert-windows-archive-parent-leaf
    "\\\\?\\C:\\very_long_archive_name.lib"
    "\\\\?\\C:\\"
    "very_long_archive_name.lib"
    "extended drive root")
  (assert-windows-archive-parent-leaf
    "c:///very_long_archive_name.lib"
    "c:/"
    "very_long_archive_name.lib"
    "drive root repeated separators")
  (assert-windows-archive-parent-leaf
    "C:\\dir\\sub\\libfoo.lib"
    "C:\\dir\\sub"
    "libfoo.lib"
    "nested windows backslash path")
  (assert-windows-archive-parent-leaf
    "C:/dir/sub/libfoo.lib"
    "C:/dir/sub"
    "libfoo.lib"
    "nested windows forward slash path")
  (assert-windows-archive-parent-leaf
    "\\\\?\\C:\\dir\\sub\\libfoo.lib"
    "\\\\?\\C:\\dir\\sub"
    "libfoo.lib"
    "nested extended path")
  (assert-windows-archive-parent-leaf
    "/very_long_archive_name.lib"
    "/"
    "very_long_archive_name.lib"
    "posix root")
  (assert-windows-archive-parent-leaf
    "///very_long_archive_name.lib"
    "/"
    "very_long_archive_name.lib"
    "posix root repeated separators")
  (assert-windows-archive-parent-leaf
    "/tmp/nested/libfoo.lib"
    "/tmp/nested"
    "libfoo.lib"
    "nested posix path")
  (assert-windows-archive-parent-leaf
    "libfoo.lib"
    "."
    "libfoo.lib"
    "bare filename"))

(define (classify-bytes-eq?
  [a : (& (__tl_dyn-array u8))]
  [b : (& (__tl_dyn-array u8))]) : bool
  (let
    [n : i64 (array-length a)]
    (when (!= n (array-length b)) (return false))
    (for [i (iterator.range 0 n)]
      (when (!= (array-ref a i) (array-ref b i)) (return false)))
    true))

(test
  source-tool-classify-link-admit-digests-true-reflects-archive-edits
  (let
    [tmp : String
      (match (fs.try-create-temp-dir "classify-digests")
        [(OkIoString d) d]
        [(ErrIoString _) ""])]
    ;; Normalize to '/' so the Linux target path split sees the leaf name on Windows hosts.
    [arch-path : String
      (fs.path-normalize (& (fs.path-join (& tmp) "libsample.a")))]
    [v1 : (__tl_dyn-array u8)
      (byte_buf.to-array
        (byte_buf.from-string "!<arch>\nversion-one-payload\n"))]
    [v2 : (__tl_dyn-array u8)
      (byte_buf.to-array
        (byte_buf.from-string "!<arch>\nversion-two-payload\n"))]
    [linux-tools : native_tools.SourceToolBindings
      (native_tools.placeholder
        true
        (& tmp)
        (native_tools.NoProfileSelected)
        (native_tools.LinkModeAuto))]
    [win-tools : native_tools.SourceToolBindings
      (native_tools.placeholder
        false
        (& tmp)
        (native_tools.NoProfileSelected)
        (native_tools.LinkModeAuto))]
    [inputs : build_run.SourceToolNativeLink
      (source-tool-link-test-add
        (build_run.source-tool-link-inputs-empty)
        (nlf.NativeLinkKind.Archive)
        (& arch-path))]
    (io.write-file
      (& arch-path)
      (__tl_bytes-view (& v1) 0 (array-length (& v1))))
    (let
      [lin-a1 : link_classify.ClassifiedLinkJob
        (build_run.source-tool-classify-link
          (& linux-tools)
          (be_state.Linux)
          (& inputs)
          false
          true)]
      [lin-a2 : link_classify.ClassifiedLinkJob
        (build_run.source-tool-classify-link
          (& linux-tools)
          (be_state.Linux)
          (& inputs)
          false
          true)]
      [win-a : link_classify.ClassifiedLinkJob
        (build_run.source-tool-classify-link
          (& win-tools)
          (be_state.Windows)
          (& inputs)
          false
          true)]
      (io.write-file
        (& arch-path)
        (__tl_bytes-view (& v2) 0 (array-length (& v2))))
      (let
        [lin-b : link_classify.ClassifiedLinkJob
          (build_run.source-tool-classify-link
            (& linux-tools)
            (be_state.Linux)
            (& inputs)
            false
            true)]
        [win-b : link_classify.ClassifiedLinkJob
          (build_run.source-tool-classify-link
            (& win-tools)
            (be_state.Windows)
            (& inputs)
            false
            true)]
        (test.assert-i64-eq lin-a1.classify-count 1 "linux v1 classifies once")
        (test.assert-true
          (string.eq
            (& (link_classify.route-name (& lin-a1.route)))
            "typelisp-static-elf-v1")
          "linux archive classifies as InternalStaticElf")
        (test.assert-true
          (> (array-length (& lin-a1.manifest-bytes)) 0)
          "admit-digests? = true emits canonical Linux manifest bytes")
        (test.assert-true
          (classify-bytes-eq?
            (& lin-a1.manifest-bytes)
            (& lin-a2.manifest-bytes))
          "unchanged archive yields identical Linux manifest bytes")
        (test.assert-true
          (not
            (classify-bytes-eq?
              (& lin-a1.manifest-bytes)
              (& lin-b.manifest-bytes)))
          "archive byte edit changes Linux manifest bytes when admit-digests? = true")
        (test.assert-true
          (string.eq
            (& (link_classify.route-name (& win-a.route)))
            "typelisp-static-pe-v1")
          "windows archive classifies as InternalStaticPe")
        (test.assert-true
          (> (array-length (& win-a.manifest-bytes)) 0)
          "admit-digests? = true emits canonical Windows manifest bytes")
        (test.assert-true
          (not
            (classify-bytes-eq?
              (& win-a.manifest-bytes)
              (& win-b.manifest-bytes)))
          "archive byte edit changes Windows manifest bytes when admit-digests? = true")))
    (match (fs.try-remove-file-if-exists (& arch-path))
      [_ unit])
    (match (fs.try-remove-dir-if-exists (& tmp))
      [_ unit])))

(test
  source-tool-classify-link-admit-digests-false-preserves-route-without-hashing
  (let
    [tmp : String
      (match (fs.try-create-temp-dir "classify-fast")
        [(OkIoString d) d]
        [(ErrIoString _) ""])]
    ;; Normalize to '/' so the Linux target path split sees the leaf name on Windows hosts.
    [uncached-path : String
      (fs.path-normalize (& (fs.path-join (& tmp) "nonexistent-uncached.a")))]
    [win-norm-path : String
      (fs.path-normalize "C:\\Users\\example\\nonexistent-uncached.a")]
    [linux-tools : native_tools.SourceToolBindings
      (native_tools.placeholder
        true
        (& tmp)
        (native_tools.NoProfileSelected)
        (native_tools.LinkModeAuto))]
    [win-tools : native_tools.SourceToolBindings
      (native_tools.placeholder
        false
        (& tmp)
        (native_tools.NoProfileSelected)
        (native_tools.LinkModeAuto))]
    [win-internal : native_tools.SourceToolBindings
      (native_tools.placeholder
        false
        (& tmp)
        (native_tools.NoProfileSelected)
        (native_tools.LinkModeInternal))]
    [arch-inputs : build_run.SourceToolNativeLink
      (source-tool-link-test-add
        (build_run.source-tool-link-inputs-empty)
        (nlf.NativeLinkKind.Archive)
        (& uncached-path))]
    [win-norm-inputs : build_run.SourceToolNativeLink
      (source-tool-link-test-add
        (build_run.source-tool-link-inputs-empty)
        (nlf.NativeLinkKind.Archive)
        (& win-norm-path))]
    [crt-inputs : build_run.SourceToolNativeLink
      (source-tool-link-test-add
        (build_run.source-tool-link-inputs-empty)
        (nlf.NativeLinkKind.Library)
        "c")]
    [raw-inputs : build_run.SourceToolNativeLink
      (source-tool-link-test-add
        (build_run.source-tool-link-inputs-empty)
        (nlf.NativeLinkKind.RawArg)
        "-NOLOGO")]
    [lin-fast : link_classify.ClassifiedLinkJob
      (build_run.source-tool-classify-link
        (& linux-tools)
        (be_state.Linux)
        (& arch-inputs)
        false
        false)]
    [lin-win-norm : link_classify.ClassifiedLinkJob
      (build_run.source-tool-classify-link
        (& linux-tools)
        (be_state.Linux)
        (& win-norm-inputs)
        false
        false)]
    [win-fast : link_classify.ClassifiedLinkJob
      (build_run.source-tool-classify-link
        (& win-tools)
        (be_state.Windows)
        (& arch-inputs)
        false
        false)]
    [crt-fast : link_classify.ClassifiedLinkJob
      (build_run.source-tool-classify-link
        (& linux-tools)
        (be_state.Linux)
        (& crt-inputs)
        false
        false)]
    [crt-full : link_classify.ClassifiedLinkJob
      (build_run.source-tool-classify-link
        (& linux-tools)
        (be_state.Linux)
        (& crt-inputs)
        false
        true)]
    [raw-fast : link_classify.ClassifiedLinkJob
      (build_run.source-tool-classify-link
        (& win-internal)
        (be_state.Windows)
        (& raw-inputs)
        false
        false)]
    [raw-full : link_classify.ClassifiedLinkJob
      (build_run.source-tool-classify-link
        (& win-internal)
        (be_state.Windows)
        (& raw-inputs)
        false
        true)]
    (test.assert-i64-eq
      lin-fast.classify-count
      1
      "linux fast path classifies once")
    (test.assert-true
      (string.eq
        (& (link_classify.route-name (& lin-fast.route)))
        "typelisp-static-elf-v1")
      "linux fast path preserves InternalStaticElf")
    (test.assert-true
      (string.eq
        (& (link_classify.route-name (& lin-win-norm.route)))
        "typelisp-static-elf-v1")
      "normalized Windows-style archive path classifies as InternalStaticElf for Linux target")
    (test.assert-i64-eq
      (array-length (& lin-fast.manifest-bytes))
      0
      "linux fast path skips canonical manifest bytes")
    (test.assert-i64-eq
      arch-inputs.facts.archives.items.len
      0
      "fast path leaves uncached archives unhashed")
    (test.assert-true
      (string.eq
        (& (link_classify.route-name (& win-fast.route)))
        "typelisp-static-pe-v1")
      "windows fast path preserves InternalStaticPe")
    (test.assert-i64-eq
      (array-length (& win-fast.manifest-bytes))
      0
      "windows fast path skips canonical manifest bytes")
    (test.assert-true
      (and
        (string.eq
          (& (link_classify.route-name (& crt-fast.route)))
          (& (link_classify.route-name (& crt-full.route))))
        (string.eq
          (& (link_classify.reject-kind-name (& crt-fast.reject-kind)))
          (& (link_classify.reject-kind-name (& crt-full.reject-kind)))))
      "linux CRT rejection matches between admit-digests? false and true")
    (test.assert-true
      (and
        (string.eq
          (& (link_classify.route-name (& raw-fast.route)))
          (& (link_classify.route-name (& raw-full.route))))
        (string.eq
          (& (link_classify.reject-kind-name (& raw-fast.reject-kind)))
          (& (link_classify.reject-kind-name (& raw-full.reject-kind)))))
      "windows raw-arg rejection matches between admit-digests? false and true")
    (match (fs.try-remove-dir-if-exists (& tmp))
      [_ unit])))

(test
  source-tool-link-diagnostic-scrubs-snapshot-paths
  (let
    [archives (pa.empty)]
    [item
      (pa.Archive
        "/repo/dep/target/dev/deps/libdep.a"
        "head"
        "iface"
        "/repo/app/target/dev/.generations/.tl-stage-1/.tl-snap-deadbeef/a0.a"
        64
        "0000000000000000000000000000000000000000000000000000000000000000")]
    (pa.add! (&mut archives) item)
    (let
      [msg
        (build_run.source-tool-link-diagnostic
          "ld: /repo/app/target/dev/.generations/.tl-stage-1/.tl-snap-deadbeef/a0.a: undefined reference; dir /repo/app/target/dev/.generations/.tl-stage-1/.tl-snap-deadbeef"
          (& archives))]
      (test.assert-false
        (string.contains (& msg) ".tl-snap-")
        "diagnostic must not leak snapshot scratch path")
      (test.assert-true
        (string.contains (& msg) "/repo/dep/target/dev/deps/libdep.a")
        "diagnostic replaces snapshot file with logical archive path"))))

(test
  source-tool-link-diagnostic-scrubs-windows-snapshot-separator-variants
  (let
    [archives (pa.empty)]
    [item0
      (pa.Archive
        "C:/repo/dep/target/dev/deps/dep.lib"
        "head0"
        "iface0"
        "C:/repo/app/target/dev/.generations/.tl-stage-1\\.tl-snap-deadbeef\\a0.lib"
        64
        "0000000000000000000000000000000000000000000000000000000000000000")]
    [item1
      (pa.Archive
        "C:/repo/dep2/target/dev/deps/dep2.lib"
        "head1"
        "iface1"
        "C:/repo/app/target/dev/.generations/.tl-stage-1\\.tl-snap-deadbeef\\a1.lib"
        64
        "1111111111111111111111111111111111111111111111111111111111111111")]
    [root-item
      (pa.Archive
        "C:/repo/root/dep.lib"
        "head2"
        "iface2"
        "C:/"
        64
        "2222222222222222222222222222222222222222222222222222222222222222")]
    (pa.add! (&mut archives) item0)
    (pa.add! (&mut archives) item1)
    (pa.add! (&mut archives) root-item)
    (let
      [msg
        (build_run.source-tool-link-diagnostic
          "mixed-file=C:/repo/app/target/dev/.generations/.tl-stage-1\\.tl-snap-deadbeef\\a0.lib; slash-file=C:/repo/app/target/dev/.generations/.tl-stage-1/.tl-snap-deadbeef/a0.lib; backslash-file=C:\\repo\\app\\target\\dev\\.generations\\.tl-stage-1\\.tl-snap-deadbeef\\a1.lib; mixed-dir=C:/repo/app/target/dev/.generations/.tl-stage-1\\.tl-snap-deadbeef; slash-dir=C:/repo/app/target/dev/.generations/.tl-stage-1/.tl-snap-deadbeef; backslash-dir=C:\\repo\\app\\target\\dev\\.generations\\.tl-stage-1\\.tl-snap-deadbeef; keep=C:/ok"
          (& archives))]
      (test.assert-false
        (string.contains (& msg) ".tl-snap-")
        "Windows diagnostic must not leak snapshot scratch path in any separator form")
      (test.assert-false
        (string.contains (& msg) "a0.lib")
        "Windows diagnostic must replace snapshot archive basename a0.lib")
      (test.assert-false
        (string.contains (& msg) "a1.lib")
        "Windows diagnostic must replace snapshot archive basename a1.lib")
      (test.assert-true
        (string.eq
          (& msg)
          "mixed-file=C:/repo/dep/target/dev/deps/dep.lib; slash-file=C:/repo/dep/target/dev/deps/dep.lib; backslash-file=C:/repo/dep2/target/dev/deps/dep2.lib; mixed-dir=C:/repo/dep/target/dev/deps; slash-dir=C:/repo/dep/target/dev/deps; backslash-dir=C:/repo/dep/target/dev/deps; keep=C:/ok")
        "Windows diagnostic scrubs mixed, slash, and backslash file and directory snapshot paths without corrupting root paths"))))