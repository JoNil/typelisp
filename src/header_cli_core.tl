;; header_cli_core.tl - Self-hosted `header` command: render the C header of a
;; source file's C exports (#7397).
;;
;; Main-free, like `expand_cli_core.tl`. The command loads and typechecks the
;; file, builds the validated `compiler_ffi_abi` table for every
;; `(:c-export "...")` function in the entry file, and prints
;; `ffi_header_core`'s rendering (or, with `--emit-abi`, the table's canonical
;; serialization) to stdout or atomically to `--out`.
;; An export with a raw-pointer result is admitted only when an unoptimized
;; lowering of the same source proves the pointer post-return safe (#7690).
;; It never assembles, archives, links, runs a preprocessor or needs a C
;; compiler.
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.string)
(import stdlib.byte_buf)
(import stdlib.vector)
(import (vector.vector String) as header_svec)
(import sym_i64_env)
(import cli_option_core as cli_option)
(import compiler_target_cfg_core as target_cfg)
(import compiler_driver_core)
(import compiler_load as cload)
(import compiler_ast_types as ast)
(import compiler_intern as ci)
(import compiler_diagnostic as cdiag)
(import compiler_parse_core as parse_core)
(import compiler_check_core as check_core)
(import compiler_typecheck_api as tc_api)
(import compiler_typecheck_core as tc)
(import compiler_abi)
(import compiler_ffi_abi as abi)
(import compiler_ffi_abi_return_provenance as provenance)
(import compiler_lower as lower)
(import compiler_pointer_proof_input as proof)
(import ffi_header_core as header)

(defstruct HeaderConfig
  (input-path String)
  (out-path String)
  (emit-abi bool)
  (options cload.ResolvedCompilerConfig)
  (paths cli_option.CompilerInvocationPaths))

(defenum ResultHeaderConfig
  (:must-use)
  (Ok HeaderConfig)
  (Err String))

(define (header-target-abi [target : (& target_cfg.CompilerTargetCfg)]) : compiler_abi.CompilerRegTargetAbi
  (match target
    [(Linux) compiler_abi.CompilerRegTargetAbi.Linux]
    [(Windows) compiler_abi.CompilerRegTargetAbi.Windows]))

;; The entry module's name: its `(module NAME)` declaration, else the file
;; name without directory and `.tl`.
(define (header-module-name
  [decls : (& ast.AstDeclList)]
  [paths : (& ast.AstDeclPathList)]
  [path : (& str)]) : String
  (let
    [n : i64 (ast.ast-decl-list-len decls)]
    [i : i64 0]
    (while (< i n)
      (when
        (string.eq (& (ast.ast-decl-path-list-get paths i "")) path)
        (match (ast.ast-decl-list-ref-borrowed decls i)
          [(Module name)
            (let
              [text : String (ci.intern-syntax-name-text-or name "")]
              ;; The table outlives this interner, even across proof lowering.
              (when
                (> (string.string-length (& text)) 0)
                (return (string.copy (& text)))))]
          [_ unit]))
      (+= i 1))
    (let
      [len : i64 (string.string-length path)]
      [start : i64 len]
      (while (and
        (> start 0)
        (!= (string.char-at path (- start 1)) '/')
        (!= (string.char-at path (- start 1)) '\\'))
        (set! start (- start 1)))
      (let
        [stem-len : i64
          (if (and
            (>= (- len start) 3)
            (string.eq (& (string.substring path (- len 3) 3)) ".tl"))
            (- (- len start) 3)
            (- len start))]
        (string.substring path start stem-len)))))

;; Each expansion needs fresh generated names, but cached declarations still
;; refer to the names below the load session's floor.
(define (header-reset-for-expansion!) : unit
  (when (cload.compiler-load-active-session-live?) (return unit))
  (check_core.compiler-check-reset-pools!)
  (check_core.compiler-check-reset-interns!)
  (tc.compiler-typecheck-reset-file-state!))

(define (header-live-session-error [entry : String] [path : (& str)]) : abi.ResultFfiAbiTable
  (Err
    (cdiag.compiler-diagnostic-list-single
      (cdiag.compiler-diagnostic-at-start
        (string.copy path)
        (str_cat.str-cat
          entry
          ": standalone resetting compiler entry cannot run inside an active compiler load session")))))

;; Admit TABLE only when every raw-pointer result is post-return safe, proven
;; from the evidence of an unoptimized lowering of SOURCE (#7690).
(define (header-check-return-provenance
  [input-path : String]
  [input-source : String]
  [input-roots : header_svec.Vec]
  [input-cfgs : header_svec.Vec]
  [target : compiler_abi.CompilerRegTargetAbi]
  [table : abi.FfiAbiTable])
  (:cold) : abi.ResultFfiAbiTable
  (when
    (cload.compiler-load-active-session-live?)
    (return
      (header-live-session-error
        "header-check-return-provenance"
        (& input-path))))
  (if (not (provenance.ffi-abi-table-has-pointer-result? (& table)))
    (Ok table)
    (let
      ;; Direct proof callers can also pass strings from the retiring pool.
      [path : String (string.copy (& input-path))]
      [source : String (string.copy (& input-source))]
      [stdlib-roots : header_svec.Vec (header-copy-strings (& input-roots))]
      [cfg-names : header_svec.Vec (header-copy-strings (& input-cfgs))]
      ;; Standalone lowering would reset the interner beneath the cached prelude.
      [_reset : unit (header-reset-for-expansion!)]
      [input : proof.PointerProofInput (proof.pointer-proof-input-new)]
      [request : lower.CompilerLowerRequest
        (lower.compiler-lower-request
          (match target
            [(Linux) lower.CompilerLowerMode.LinuxScalar]
            [(Windows) lower.CompilerLowerMode.WindowsScalar]))]
      (set! request.in-session true)
      (set! request.pointer-proof (Requested input))
      (set! request.stdlib-roots stdlib-roots)
      (set! request.cfg-names cfg-names)
      (let
        [lowered : lower.ResultCompilerLower
          (lower.lower-compiler-source-with-request path source (& request))]
        ;; The lowering's arenas, released on every path once the verdicts
        ;; and diagnostics no longer need them.
        [owner-address : i64
          (match (& lowered)
            [(Ok _ _ owner) owner.address]
            [(Err _) 0])]
        [diagnostics : cdiag.CompilerDiagnosticList
          (match (lower.lower-compiler-pointer-proof-result (& request) lowered)
            [(Err error)
              (let
                ;; The cause may name strings of the evidence arena, which is
                ;; released below.
                [cause : cdiag.CompilerDiagnostic
                  (cdiag.compiler-diagnostic-copy (deref error))]
                [found : cdiag.CompilerDiagnosticList
                  (provenance.ffi-abi-table-unproven-return-provenance
                    (& table)
                    (cdiag.compiler-diagnostic-message (& cause)))]
                (cdiag.compiler-diagnostic-list-push! (&mut found) cause)
                found)]
            [(Ok program _ _ _)
              (provenance.ffi-abi-table-check-return-provenance
                (& table)
                (& program)
                input)])]
        (when
          (!= owner-address 0)
          (compiler_driver_core.compiler-driver-release-lower-arenas-after-emit!
            (lower.compiler-lower-state-from-address owner-address)))
        (proof.pointer-proof-input-release! input)
        (if (> (cdiag.compiler-diagnostic-list-count diagnostics) 0)
          (Err diagnostics)
          (Ok table))))))

;; A vector clone copies the slots, but their strings may be interned.
(define (header-copy-strings [values : (& header_svec.Vec)]) : header_svec.Vec
  (let
    [out : header_svec.Vec (header_svec.with-capacity (header_svec.len values))]
    (for [value (header_svec.view values)]
      (header_svec.push-ref! (&mut out) (string.copy value)))
    out))

;; Load and typecheck SOURCE as the entry file PATH, then build the validated
;; C export table for all `(:c-export ...)` declarations in PATH. The flow is
;; `compiler-expand-source-at`'s. CFG-NAMES are the original user cfg names;
;; resets retire interned cfg keys, so CFGS is built from them after reset.
(define (header-table-from-source
  [input-path : String]
  [input-source : String]
  [input-roots : header_svec.Vec]
  [input-cfgs : header_svec.Vec]
  [target : target_cfg.CompilerTargetCfg])
  (:cold) : abi.ResultFfiAbiTable
  (when
    (cload.compiler-load-active-session-live?)
    (return
      (header-live-session-error "header-table-from-source" (& input-path))))
  (let
    ;; Preserve input bytes before retiring the previous expansion's names.
    [path : String (string.copy (& input-path))]
    [source : String (string.copy (& input-source))]
    [stdlib-roots : header_svec.Vec (header-copy-strings (& input-roots))]
    [cfg-names : header_svec.Vec (header-copy-strings (& input-cfgs))]
    [target-abi : compiler_abi.CompilerRegTargetAbi
      (header-target-abi (& target))]
    [cfgs : sym_i64_env.SymI64Env
      (begin
        (header-reset-for-expansion!)
        (target_cfg.compiler-target-cfgs-with-names
          target
          (header_svec.clone-vec (& cfg-names))))]
    (match (cload.compiler-load-core-macro-prelude-with-roots-cfg
      (sym_i64_env.sym-i64-empty)
      (& stdlib-roots)
      cfgs)
      [(Err diag) (Err (cdiag.compiler-diagnostic-list-single (deref diag)))]
      [(Ok prelude-decls prelude-paths prelude-modules prelude-seen)
        (match (cload.compiler-load-parse-root
          (& path)
          (& source)
          cfgs
          parse_core.parse-recovery-unlimited)
          [(Fatal diagnostics) (Err (deref diagnostics))]
          [(Parsed program diagnostics)
            (if (> (cdiag.compiler-diagnostic-list-count (deref diagnostics)) 0)
              (Err (deref diagnostics))
              (match (cload.compiler-load-program-with-paths-and-roots-expect-cfg
                (& path)
                program
                prelude-seen
                (& stdlib-roots)
                No
                cfgs
                (cload.compiler-load-parse-identity
                  (& path)
                  (&
                    (cload.compiler-load-entry-file-module-id-for-text
                      (& path)
                      (& source)))
                  No))
                [(Err diag)
                  (Err (cdiag.compiler-diagnostic-list-single (deref diag)))]
                [(Ok entry-decls entry-paths entry-modules _)
                  (let
                    [decls : ast.AstDeclList
                      (cload.compiler-load-decl-list-append
                        (& prelude-decls)
                        entry-decls)]
                    [paths : ast.AstDeclPathList
                      (cload.compiler-load-decl-path-list-append
                        (&
                          (ast.ast-decl-path-list-with-modules
                            prelude-paths
                            prelude-modules))
                        (&
                          (ast.ast-decl-path-list-with-modules
                            entry-paths
                            entry-modules)))]
                    [module : String
                      (header-module-name (& decls) (& paths) (& path))]
                    (match (tc_api.typecheck-compiler-program-with-paths-checked-cache
                      (ast.ast-program decls)
                      paths
                      (header_svec.clone-vec (& stdlib-roots))
                      (& (cload.compiler-load-dirname (& path)))
                      cfgs
                      "typecheck-prefix-header")
                      [(Ok _ ctx _ checked-paths)
                        (match (abi.ffi-abi-table-from-checked
                          ctx
                          (& checked-paths)
                          (& path)
                          (& source)
                          module
                          target-abi)
                          [(Ok table)
                            (header-check-return-provenance
                              path
                              source
                              stdlib-roots
                              cfg-names
                              target-abi
                              table)]
                          [(Err diagnostics) (Err diagnostics)])]
                      [(Partial diagnostics ctx _ checked-paths)
                        (if (abi.ffi-abi-diagnostics-all-c-export?
                          (& (deref diagnostics)))
                          (match (abi.ffi-abi-table-from-checked
                            ctx
                            (& checked-paths)
                            (& path)
                            (& source)
                            module
                            target-abi)
                            [(Err refined) (Err refined)]
                            [(Ok _) (Err (deref diagnostics))])
                          (Err (deref diagnostics)))]
                      [(Err diagnostics) (Err (deref diagnostics))]))]))])])))

(define (header-args [start : i64] [count : i64]) : cli_option.CliArgs
  (cli_option.cli-args
    "header"
    "--out <file> --emit-abi --stdlib-root <dir> --cfg <name> --target <target> --backend-mode <mode> --opt-level <0|1|2|s> -Os --debug|-g|--backtrace"
    start
    count))

(define (header-config-from [args : (&mut cli_option.CliArgs)])
  (:cold) : ResultHeaderConfig
  (let
    [input-path : String ""]
    [has-input : bool false]
    [out-path : String ""]
    [has-out : bool false]
    [emit-abi : bool false]
    [options : cli_option.CliCompileOptions (cli_option.cli-compile-options)]
    (while (cli_option.cli-args-next! args)
      (cond
        [(cli_option.cli-compile-option! (&mut options) args) unit]
        [(string.eq args.name "--out")
          (if has-out
            (cli_option.cli-args-fail!
              args
              "header: --out was provided more than once")
            (begin
              (set! out-path (cli_option.cli-args-value args))
              (set! has-out true)))]
        [(string.eq args.name "--emit-abi") (set! emit-abi true)]
        [(cli_option.cli-flag? args.arg)
          (cli_option.cli-args-fail-arg! args "header: unknown flag ")]
        [has-input
          (cli_option.cli-args-fail-arg! args "header: unexpected argument ")]
        [else
          (set! input-path (string.copy (& args.arg)))
          (set! has-input true)]))
    (cli_option.cli-option-validate-target-cfg! args (& options) true)
    (cond
      [args.failed (Err (string.copy (& args.error)))]
      [(not has-input) (Err "header: expected a source file")]
      [else
        (Ok
          (HeaderConfig
            input-path
            out-path
            emit-abi
            (cload.compiler-resolve-source-config (& options))
            options.paths))])))

(define (header-report-diagnostics [diagnostics : cdiag.CompilerDiagnosticList])
  (:cold) : unit
  (let
    [count : i64 (cdiag.compiler-diagnostic-list-count diagnostics)]
    [index : i64 0]
    [sources : cdiag.CompilerDiagnosticSources
      (compiler_driver_core.compiler-driver-diagnostic-sources-new)]
    (while (< index count)
      (io.print-error
        (compiler_driver_core.compiler-driver-render-source-diagnostic-from
          (&mut sources)
          (cdiag.compiler-diagnostic-list-get diagnostics index)))
      (set! index (+ index 1)))))

;; The text the command prints for TABLE.
(define (header-output [table : (& abi.FfiAbiTable)] [emit-abi : bool]) : String
  (if emit-abi
    (abi.ffi-abi-table-serialize table)
    (header.ffi-header-render table)))

;; Write TEXT to a sibling staging file and atomically replace PATH.
(define (header-write-atomic [path : (& str)] [text : (& str)])
  (:cold) : i64
  (let
    [staged : String
      (str_cat.str-cat
        (string.copy path)
        "."
        (string.int->string (fs.process-id))
        ".partial")]
    (match (io.try-write-file (& staged) (byte_buf.str-as-bytes text))
      [(ErrIoUnit error)
        (match (fs.try-remove-file (& staged))
          [(OkIoUnit) unit]
          [(ErrIoUnit _) unit])
        (io.print-error
          (str_cat.str-cat
            "header: cannot write '"
            (string.copy path)
            "': "
            (io.error-message error)
            "\n"))
        1]
      [(OkIoUnit)
        (match (fs.try-atomic-replace (& staged) path)
          [(OkIoUnit) 0]
          [(ErrIoUnit error)
            (match (fs.try-remove-file (& staged))
              [(OkIoUnit) unit]
              [(ErrIoUnit _) unit])
            (io.print-error
              (str_cat.str-cat
                "header: cannot replace '"
                (string.copy path)
                "': "
                (io.error-message error)
                "\n"))
            1])])))

(define (header-run [config : HeaderConfig])
  (:cold) : i64
  (match (io.try-read-file (& config.input-path))
    [(ErrIoBytes error)
      (io.print-error
        (str_cat.str-cat
          "header: cannot read '"
          config.input-path
          "': "
          (io.error-message error)
          "\n"))
      1]
    [(OkIoBytes contents)
      (let
        [out-path : String (string.copy (& config.out-path))]
        (match (header-table-from-source
          config.input-path
          (byte_buf.to-string contents)
          config.options.stdlib-bindings
          config.options.values.cfgs
          config.options.values.target)
          [(Err diagnostics)
            (header-report-diagnostics diagnostics)
            1]
          [(Ok table)
            (let
              [text : String (header-output (& table) config.emit-abi)]
              (if (string.eq (& out-path) "")
                (begin
                  (io.print-format "{}" text)
                  0)
                (header-write-atomic (& out-path) (& text))))]))]))

;; A command installs a fresh loader but shares the AST and intern pools.
;; Check the displaced owner before its live flag and cache floors are hidden.
(define (header-run-args [args : (&mut cli_option.CliArgs)])
  (:cold) : i64
  (when
    (or
      (cload.compiler-load-active-session-live?)
      (cload.compiler-load-session-cache-enabled?))
    (io.print-error
      "header: cannot replace an active or cached compiler load session\n")
    (return 1))
  (match (header-config-from args)
    [(Ok config)
      (cload.compiler-command-session-finish
        (cload.compiler-command-session-enter (& config.paths))
        (header-run config))]
    [(Err message)
      (io.print-error (str_cat.str-cat message "\n"))
      1]))

(define (header-run-from [start : i64] [count : i64])
  (:cold) : i64
  (header-run-args (&mut (header-args start count))))