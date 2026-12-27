(import stdlib.byte_buf)
(import cli_event_core as events)
(import compiler_driver_core)
(import build_run_core)
(import package_dep_core)

;; lint_driver_core.tl - Driver logic for the selfhost `typelisp lint` tool:
;; load a TypeLisp source, run the lint_core rules over its program, and
;; render each finding through the shared source diagnostic renderer. Kept
;; main-less so both the CLI dispatcher (`main.tl`) and the runnable smoke
;; (`lint_driver_smoke.tl`) can import it. Warn-only by default; callers can pass
;; `--check` after the input path to exit non-zero when findings remain, or
;; `--format flat` for the stable `path:line:col: message` machine format. The
;; deprecated string.concat rule and staged migration rules are opt-in.
(import stdlib.iterator)
(import compiler_owned_view as owned_view)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.arena)
(import stdlib.vector)
(import stdlib.hashmap)
(import stdlib.sort)
(import (vector.vector String) as lint_svec)
(import (hashmap.hashmap String i64) as lint_str_i64_map)
(import (sort.vec String) as lint_ssort)
(import compiler_check_core)
(import compiler_semantic_lint_facts as semantic)
(import compiler_ast_types as ast)
(import compiler_builtin_ids as cbi)
(import compiler_cfg_core as cfg_core)
(import compiler_target_cfg_core as target_cfg)
(import compiler_load)
(import compiler_diagnostic as cdiag)
(import compiler_typecheck_core as tc)
(import compiler_intern as ci)
(import compiler_parse_core as parser)
(import read as reader)
(import token)
(import (vector.vector ast.AstSourceSpan core) as lint_spans)
(import cli_option_core as cli_option)
(import lint_core)
(import lint_result_core as lint_result)
(import lint_fix_plan_core as planner)
(import compiler_source_overlay as source_overlay)
(import format_rules)
(import format_cli_core)
(import rewrite_tx_core as rewrite_tx)
(import rewrite_tx_publish)
(import (vector.vector rewrite_tx.Candidate core) as lint_cvec)
(import unified_diff_core as unified_diff)
(import compiler_ctfe as ctfe)
(import lint_manual_result)
(import lint_match_coverage)
(import lint_reborrow)
(import lint_string_escape)
(import lint_config_core as lint_config)
(import config_cli_core as config_cli)
(import lint_baseline_cli as baseline)
(import lint_policy_core as lint_policy)
(import package_source_core)
(import stdlib.string)
(import source_text_core as source_text)
(import sym_i64_env)
(import tli_cli_core as tli_cli)
(import test_cli_core as tltest)

;; `--fix` publishes the fixed sources, `--fix-dry-run` only prints their diff.
(defenum SelfhostLintFixMode
  (FixOff)
  (FixWrite)
  (FixDryRun))

;; The fix mode and whether `MaybeIncorrect` fixes are admitted besides
;; `MachineApplicable` ones.
(defstruct SelfhostLintFix
  (mode SelfhostLintFixMode)
  (maybe-incorrect bool))

;; Parsed lint CLI config: input paths, stdlib roots, whether `--check`
;; enforcing mode was requested (exit non-zero when findings are present),
;; whether staged migration rules are enabled, and the fix mode.
(defenum SelfhostLintConfig
  (File
    lint_svec.Vec
    cli_option.CliCompileOptions
    lint_config.LintCompatibility
    bool
    SelfhostLintFix)
  (Package
    String
    bool
    cli_option.CliCompileOptions
    lint_config.LintCompatibility
    bool
    SelfhostLintFix))

(defenum ResultSelfhostLintConfig
  (:must-use)
  (Ok SelfhostLintConfig baseline.Options)
  (Err String))

(defstruct SelfhostLintInvocation
  (target target_cfg.CompilerTargetCfg)
  (cfgs lint_svec.Vec)
  (debug bool)
  (flat-output bool)
  (baseline i64)
  (policy lint_policy.LintPolicyResolution))

(define (selfhost-lint-default-invocation [flat-output : bool]) : SelfhostLintInvocation
  (SelfhostLintInvocation
    (target_cfg.compiler-target-cfg-host)
    (lint_svec.new)
    false
    flat-output
    0
    (lint_policy.lint-policy-legacy-resolution
      false
      false
      false
      false
      false
      false)))

;: Translate the staged lint switches into the shared typed policy without
;: changing the legacy `--check` enforcement or renderer behavior.
(define (selfhost-lint-compatibility-policy
  [deprecated-string-concat : bool]
  [redundant-function-name : bool]
  [redundant-begin : bool]
  [prefer-dotted-field : bool]
  [name-case : bool]) : lint_policy.LintPolicyResolution
  (lint_policy.lint-policy-legacy-resolution
    deprecated-string-concat
    redundant-function-name
    redundant-begin
    false
    prefer-dotted-field
    name-case))

(define (selfhost-lint-language-cfgs [invocation : (& SelfhostLintInvocation)]) : sym_i64_env.SymI64Env
  (compiler_load.compiler-pkg-graph-cfgs
    (target_cfg.clone-compiler-target-cfg (& invocation.target))
    (& invocation.cfgs)
    invocation.debug))

;; Parse the `lint` config from arguments starting at `start`.
(define (lint-cli-options)
  (:cold) : String
  (str_cat.str-cat
    "--generate-baseline <file> --baseline <file> --baseline-root <dir> --baseline-package <name> --baseline-generated <source> --baseline-ratchet <report|stale> --check --fix --fix-dry-run --fix-include-maybe-incorrect --deprecated-string-concat --redundant-function-name
     --redundant-begin --manual-result-propagation
     --prefer-dotted-field --name-case --format <rich|flat> --cfg <name>
     --target <target> --debug|-g|--backtrace --backend-mode <mode> --opt-level <0|1|2|s> -Os --stdlib-root <dir> --max-errors <n> --comptime-fuel <n> --extra-tli <file> --manifest-path <file>"
    (cli_option.cli-package-options)))

(define (selfhost-lint-config-from [start : i64] [count : i64])
  (:cold) : ResultSelfhostLintConfig
  (let
    [options : cli_option.CliCompileOptions (cli_option.cli-compile-options)]
    [args : cli_option.CliArgs
      (cli_option.cli-args "selfhost-lint" (lint-cli-options) start count)]
    [baseline-options (baseline.options)]
    [input-paths : lint_svec.Vec (lint_svec.new)]
    [manifest-path : String ""]
    [has-manifest : bool false]
    [flags (lint_config.lint-compatibility)]
    [flat-output : bool false]
    [fix : SelfhostLintFix (SelfhostLintFix FixOff false)]
    [fix-modes : i64 0]
    (while (cli_option.cli-args-next! (&mut args))
      (cond
        [(cli_option.cli-package-option! (&mut options) (&mut args)) unit]
        [(cli_option.cli-compile-option! (&mut options) (&mut args)) unit]
        [(tli_cli.tli-extra-tli-option!
            (&mut options.paths)
            (&mut args)
            "selfhost-lint")
          (set! options.paths.extra-tli-select-cfg true)]
        [(baseline.option! (&mut baseline-options) (&mut args)) unit]
        [(lint_config.compatibility-option! (&mut flags) (& args.name)) unit]
        [(string.eq args.name "--prefer-dotted-field") unit]
        [(or
          (string.eq args.name "--fix")
          (string.eq args.name "--fix-dry-run"))
          (+= fix-modes 1)
          (set!
            fix.mode
            (if (string.eq args.name "--fix")
              FixWrite
              FixDryRun))]
        [(string.eq args.name "--fix-include-maybe-incorrect")
          (if fix.maybe-incorrect
            (cli_option.cli-args-fail!
              (&mut args)
              "selfhost-lint: duplicate --fix-include-maybe-incorrect")
            (set! fix.maybe-incorrect true))]
        [(string.eq args.name "--format")
          (let
            [format : String (cli_option.cli-args-value (& args))]
            (cond
              [(string.eq format "flat") (set! flat-output true)]
              [(string.eq format "rich") (set! flat-output false)]
              [else
                (cli_option.cli-args-fail!
                  (&mut args)
                  (str_cat.str-cat
                    "selfhost-lint: unsupported --format "
                    format
                    " (expected rich or flat)"))]))]
        [(string.eq args.name "--manifest-path")
          (if has-manifest
            (cli_option.cli-args-fail!
              (&mut args)
              "selfhost-lint: duplicate --manifest-path")
            (begin
              (set! manifest-path (cli_option.cli-args-value (& args)))
              (set! has-manifest true)))]
        [(cli_option.cli-flag? args.arg)
          (cli_option.cli-args-fail-arg!
            (&mut args)
            "selfhost-lint: unknown flag ")]
        [else
          (lint_svec.push-ref! (&mut input-paths) (string.copy (& args.arg)))]))
    (when
      (not (lint_svec.is-empty? (& input-paths)))
      (cli_option.cli-option-validate-target-cfg! (&mut args) (& options) false))
    (compiler_driver_core.compiler-driver-use-error-limit!
      options.paths.max-errors)
    (compiler_driver_core.compiler-driver-use-comptime-fuel!
      options.paths.comptime-fuel)
    (baseline.validate-override! (& baseline-options) (&mut args))
    (set! flags.baseline (baseline.override (& baseline-options)))
    (cond
      [(and (not args.failed) (> fix-modes 1))
        (cli_option.cli-args-fail!
          (&mut args)
          "selfhost-lint: use one of --fix and --fix-dry-run, once")]
      [(and (not args.failed) fix.maybe-incorrect (= fix-modes 0))
        (cli_option.cli-args-fail!
          (&mut args)
          "selfhost-lint: --fix-include-maybe-incorrect requires --fix or --fix-dry-run")]
      [else unit])
    (cond
      [args.failed (Err args.error)]
      [(lint_svec.is-empty? (& input-paths))
        (Ok
          (Package manifest-path has-manifest options flags flat-output fix)
          baseline-options)]
      [(cli_option.cli-package-mode-options? (& options))
        (Err (string.copy (& cli_option.cli-package-mode-error)))]
      [has-manifest
        (Err "selfhost-lint: cannot combine input paths with --manifest-path")]
      [else
        (Ok (File input-paths options flags flat-output fix) baseline-options)])))

;; Rich diagnostics are the human-facing default. `--format flat` preserves the
;; historical line-oriented form for scripts and editors that parse it. `source`
;; is the file's text, line-indexed once for all of its findings (#7895).
;; Severity comes from the composed result's policy decision.
(define (selfhost-lint-report-finding
  [path : (& str)]
  [source : (& cdiag.CompilerDiagnosticSource)]
  [item : (& lint_policy.LintPolicyResolvedFinding)]
  [classification : (& str)]
  [invocation : (& SelfhostLintInvocation)]) : unit
  (let
    [diag (lint_result.lint-result-diagnostic path item)]
    (cond
      [(events.machine?)
        (cdiag.compiler-diagnostic-emit-lint-indexed!
          (& diag)
          source
          classification)]
      [invocation.flat-output
        (cli_option.cli-tool-write-report
          (str_cat.str-cat (cdiag.compiler-diagnostic-render (& diag)) "\n"))]
      [else
        (cli_option.cli-tool-write-report
          (cdiag.compiler-diagnostic-render-indexed-source (& diag) source))])))

;; Print every composed finding; returns the number printed. Ordinary findings
;; are stored in discovery order and render backward, newest first, to keep the
;; established output order; package dead-code renders forward. `recorded`
;; flags each item's baseline debt, or is empty without a baseline.
(define (selfhost-lint-report-result
  [path : (& str)]
  [source : (& cdiag.CompilerDiagnosticSource)]
  [result : (& lint_result.LintResult)]
  [recorded : (& (__tl_dyn-array bool))]
  [backward : bool]
  [invocation : (& SelfhostLintInvocation)]) : i64
  (for [i (iterator.range 0 result.len)]
    (let
      [index
        (if backward
          (- (- result.len 1) i)
          i)]
      (selfhost-lint-report-finding
        path
        source
        (& (array-ref result.items index))
        (& (baseline.classification recorded index))
        invocation)))
  result.len)

;: Note the sites of `result` in its baseline file, the only one in `files`,
;: and flag which items are recorded debt; `baseline.attach!` then records
;: them. Without a baseline `files` is empty and so are the flags.
(define (selfhost-lint-baseline-flags!
  [invocation : (& SelfhostLintInvocation)]
  [files : (&mut (__tl_dyn-array baseline.File))]
  [result : (& lint_result.LintResult)]) : (__tl_dyn-array bool)
  (if (= (array-length (deref files)) 0)
    (__tl_make-array bool 0)
    (begin
      (baseline.note-sites! (&mut (array-ref (deref files) 0)) result)
      (baseline.recorded-flags
        invocation.baseline
        (& (array-ref (deref files) 0))
        result))))

(define (selfhost-lint-form-delim? [source : (& source str)] [idx : i64]) : bool
  (let
    [source-len : i64 (string.string-length source)]
    (if (>= idx source-len)
      true
      (let
        [c : char (string.string-ref source idx)]
        (or (source_text.source-text-space? c) (= c ')'))))))

(define (selfhost-lint-indexed-line-start
  [source : (& source cdiag.CompilerDiagnosticSource)]
  [line : i64]) : i64
  (if (and (>= line 1) (<= line source.lines))
    (array-ref source.line-starts (- line 1))
    (string.string-length (& source.text))))

(define (selfhost-lint-skip-ws-comments
  [source : (& source str)]
  [idx : i64]
  [n : i64]) : i64
  (let
    [j : i64 idx]
    [done : bool false]
    (while (and (< j n) (not done))
      (let
        [c : char (string.string-ref source j)]
        (cond
          [(source_text.source-text-space? c) (+= j 1)]
          [(= c ';') (set! j (source_text.source-text-skip-line source j n))]
          [else (set! done true)])))
    j))

(define (selfhost-lint-source-form-delim? [c : char]) : bool
  (or
    (source_text.source-text-space? c)
    (= c '(')
    (= c ')')
    (= c '[')
    (= c ']')
    (= c ';')))

(define (selfhost-lint-skip-atom
  [source : (& source str)]
  [idx : i64]
  [n : i64]) : i64
  (let
    [j : i64 idx]
    (while (and
      (< j n)
      (not (selfhost-lint-source-form-delim? (string.string-ref source j))))
      (+= j 1))
    j))

(define (selfhost-lint-skip-source-group
  [source : (& source str)]
  [idx : i64]
  [n : i64]) : i64
  (let
    [j : i64 (+ idx 1)]
    [depth : i64 1]
    [done : bool false]
    (while (and (< j n) (not done))
      (let
        [c : char (string.string-ref source j)]
        (cond
          [(= c ';') (set! j (source_text.source-text-skip-line source j n))]
          [(= c '"') (set! j (source_text.source-text-skip-string source j n))]
          [(= c '\'')
            (set! j (source_text.source-text-skip-char-literal source j n))]
          [(or (= c '(') (= c '['))
            (+= depth 1)
            (+= j 1)]
          [(or (= c ')') (= c ']'))
            (-= depth 1)
            (+= j 1)
            (if (<= depth 0)
              (set! done true)
              unit)]
          [else (+= j 1)])))
    j))

(define (selfhost-lint-skip-source-form
  [source : (& source str)]
  [idx : i64]
  [n : i64]) : i64
  (let
    [j : i64 (selfhost-lint-skip-ws-comments source idx n)]
    (if (>= j n)
      j
      (let
        [c : char (string.string-ref source j)]
        (cond
          [(or (= c '(') (= c '['))
            (selfhost-lint-skip-source-group source j n)]
          [(= c '"') (source_text.source-text-skip-string source j n)]
          [(= c '\'') (source_text.source-text-skip-char-literal source j n)]
          [else (selfhost-lint-skip-atom source j n)])))))

(define (selfhost-lint-begin-source-form-count
  [source : (& source str)]
  [start : i64]) : i64
  (let
    [n : i64 (string.string-length source)]
    [needle : String "(begin"]
    [needle-len : i64 (string.string-length needle)]
    (if (and
      (string.is-string-prefix-at source needle start)
      (selfhost-lint-form-delim? source (+ start needle-len)))
      (let
        [idx : i64 (+ start needle-len)]
        [count : i64 0]
        [done : bool false]
        (while (and (< idx n) (not done))
          (set! idx (selfhost-lint-skip-ws-comments source idx n))
          (if (>= idx n)
            (set! done true)
            (let
              [c : char (string.string-ref source idx)]
              (if (or (= c ')') (= c ']'))
                (set! done true)
                (begin
                  (+= count 1)
                  (set! idx (selfhost-lint-skip-source-form source idx n)))))))
        count)
      1)))

;; Look for a lint-allow directive between line-start and the next newline.
(define (selfhost-lint-line-allows?
  [source : (& source str)]
  [line-start : i64]
  [rule-id : String]) : bool
  (let
    [needle : String (str_cat.str-cat "lint-allow: " rule-id)]
    [line-end : i64 (source_text.line-end source line-start)]
    [found : bool false]
    [idx : i64 line-start]
    (while (and (< idx line-end) (not found))
      (if (string.is-string-prefix-at source needle idx)
        (set! found true)
        (+= idx 1)))
    found))

;; A finding is suppressed when the line immediately above its flagged form
;; carries `;; lint-allow: <its-rule-id>`. Findings on line 1 have no line above
;; and cannot be suppressed this way.
(define (selfhost-lint-suppressed?
  [source : (& source str)]
  [finding : lint_core.LintFinding]) : bool
  (let
    [span : ast.AstSourceSpan finding.span]
    [line : i64 (ast.ast-source-span-start-line span)]
    [rule-id : String finding.rule-id]
    (if (<= line 1)
      false
      (selfhost-lint-line-allows?
        source
        (source_text.source-text-offset-at-byte-position source (- line 2) 0)
        rule-id))))

;: One `lint-allow` flag per finding, read from the line above each finding
;: through the file's line index; the lint result decides what a flag drops.
(define (selfhost-lint-allow-flags
  [source : (& source cdiag.CompilerDiagnosticSource)]
  [findings : (& lint_core.LintFindings)]) : (__tl_dyn-array bool)
  (let
    [flags (__tl_make-array bool findings.len)]
    (for [i (iterator.range 0 findings.len)]
      (let
        [line : i64 (cast (array-ref findings.slots i).span.start-line : i64)]
        (set!
          (array-ref flags i)
          (and
            (> line 1)
            (selfhost-lint-line-allows?
              (& source.text)
              (selfhost-lint-indexed-line-start source (- line 1))
              (string.copy (& (array-ref findings.slots i).rule-id)))))))
    flags))

(define (selfhost-lint-form-origin?
  [source : (& source str)]
  [start : i64]
  [prefix : (& prefix str)]) : bool
  (and
    (string.is-string-prefix-at source prefix start)
    (selfhost-lint-form-delim? source (+ start (string.string-length prefix)))))

(define (selfhost-lint-path-suffix-at?
  [path : (& path str)]
  [suffix : String]
  [base : i64]) : bool
  (for [index (iterator.range 0 (string.string-length suffix))]
    (let
      [left : char (string.string-ref path (+ base index))]
      [right : char (string.string-ref suffix index)]
      (unless
        (or
          (= left right)
          (and
            (or (= left '/') (= left '\\'))
            (or (= right '/') (= right '\\'))))
        (return false))))
  true)

(define (selfhost-lint-path-suffix? [path : (& path str)] [suffix : String]) : bool
  (let
    [path-len : i64 (string.string-length path)]
    [suffix-len : i64 (string.string-length suffix)]
    [base : i64 (- path-len suffix-len)]
    (and
      (>= base 0)
      (or
        (= base 0)
        (let
          [separator : char (string.string-ref path (- base 1))]
          (or (= separator '/') (= separator '\\'))))
      (selfhost-lint-path-suffix-at? path suffix base))))

;; Audited raw-arena module allowlist. It holds the line established by #6253;
;; #6620 owns classification/migration of the residual entries and should only
;; shrink this exact module set. Deliberate runtime-protocol fixtures stay
;; explicit so a new test or source module cannot silently inherit permission.
(define (selfhost-lint-raw-arena-op-allowlisted? [path : (& path str)]) : bool
  (or
    (selfhost-lint-path-suffix? path "src/compile_cli_core.tl")
    (selfhost-lint-path-suffix? path "src/compiler_ast_types.tl")
    (selfhost-lint-path-suffix? path "src/compiler_backend_tests.tl")
    (selfhost-lint-path-suffix? path "src/compiler_backend.tl")
    ;; The advisory sink owns a lazily allocated payload arena and destroys it
    ;; at the explicit per-job reset boundary.
    (selfhost-lint-path-suffix? path "src/compiler_diagnostic.tl")
    (selfhost-lint-path-suffix? path "src/compiler_driver_core.tl")
    (selfhost-lint-path-suffix? path "src/compiler_driver_smoke_tests.tl")
    (selfhost-lint-path-suffix? path "src/compiler_intern.tl")
    (selfhost-lint-path-suffix? path "src/compiler_ir_types.tl")
    (selfhost-lint-path-suffix? path "src/compiler_load.tl")
    (selfhost-lint-path-suffix? path "src/compiler_lower_tests.tl")
    (selfhost-lint-path-suffix? path "src/compiler_lower.tl")
    (selfhost-lint-path-suffix? path "src/compiler_optimize_tests.tl")
    (selfhost-lint-path-suffix? path "src/compiler_optimize.tl")
    (selfhost-lint-path-suffix? path "src/compiler_semantic_index.tl")
    (selfhost-lint-path-suffix? path "src/compiler_symbols.tl")
    (selfhost-lint-path-suffix? path "src/compiler_typecheck_core.tl")
    (selfhost-lint-path-suffix? path "src/lex.tl")
    (selfhost-lint-path-suffix? path "src/lint_driver_core.tl")
    (selfhost-lint-path-suffix? path "src/lsp_frame_core.tl")
    (selfhost-lint-path-suffix? path "src/read.tl")
    (selfhost-lint-path-suffix? path "src/test_cli_core.tl")
    (selfhost-lint-path-suffix? path "src/tests/compiler_ast_types_smoke.tl")
    (selfhost-lint-path-suffix? path "src/tests/compiler_ir_types_smoke.tl")
    (selfhost-lint-path-suffix?
      path
      "src/tests/compiler_typecheck_core_tests.tl")
    (selfhost-lint-path-suffix?
      path
      "src/tests/compiler_typecheck_list_storage_unit.tl")
    (selfhost-lint-path-suffix? path "src/tlci_loader.tl")
    (selfhost-lint-path-suffix? path "stdlib/arena.tl")
    (selfhost-lint-path-suffix? path "stdlib/tests/arena_atomic_api.tl")
    (selfhost-lint-path-suffix? path "tests/integration/arena_escape_stress.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/arena_growth_stable_handle.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/arena_lazy_singleton_raw_addr_escape.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/arena_poison_clone_survives.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/arena_poison_stale_array_trap.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/arena_pool_context_escape.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/arena_rewind_make_array_zero.tl")
    (selfhost-lint-path-suffix? path "tests/integration/atomic_thread_spawn.tl")
    (selfhost-lint-path-suffix? path "tests/integration/clone_deep_copy.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/clone_dynarray_scalar_bulk.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/compiler_arena_debug.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/make_array_default_reads_zero.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/mem_fill8_runtime_contract.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/region_reset_discard.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/region_reset_invalid_trap.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/region_reset_overflow_retains.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/region_reset_preserve.tl")
    (selfhost-lint-path-suffix? path "tests/integration/region_reset_zero.tl")
    (selfhost-lint-path-suffix? path "tests/integration/sym_i64_env.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/with_escape_clone_out.tl")
    (selfhost-lint-path-suffix?
      path
      "tests/integration/zii_zero_representation.tl")
    (selfhost-lint-path-suffix?
      path
      "tools/embedded-stdlib-tlci/prelude_surface_producer.tl")))

(define (selfhost-lint-forbidden?
  [policy : (& lint_policy.LintPolicyResolution)]
  [rule : (& str)]) : bool
  (match (lint_policy.lint-policy-rule-level (& policy.decisions) rule)
    [(Forbid) true]
    [_ false]))

(define (selfhost-lint-filter-derived-origins
  [path : (& path str)]
  [source : (& source str)]
  [items : lint_core.LintFindings]) : lint_core.LintFindings
  (if (= items.len 0)
    items
    (let
      [raw-allow
        (and
          (selfhost-lint-findings-have-rule-from?
            (& items)
            (lint_core.lint-rule-raw-arena-op-id))
          (selfhost-lint-raw-arena-op-allowlisted? path))]
      [indexed (cdiag.compiler-diagnostic-source-index (string.copy source))]
      [out (lint_core.lint-findings-empty)]
      (for [i (iterator.range 0 items.len)]
        (let
          [f (lint_core.lint-findings-ref (& items) i)]
          [ln (ast.ast-source-span-start-line f.span)]
          [col (ast.ast-source-span-start-col f.span)]
          [st (+ (selfhost-lint-indexed-line-start (& indexed) ln) (- col 1))]
          (unless
            (or
              (and
                (> ln 0)
                (> col 0)
                (or
                  (selfhost-lint-form-origin? (& indexed.text) st "(cond")
                  (selfhost-lint-form-origin? (& indexed.text) st "(when")
                  (selfhost-lint-form-origin? (& indexed.text) st "(unless")))
              (and
                (string.eq (& f.rule-id) (lint_core.lint-rule-single-begin-id))
                (>
                  (selfhost-lint-begin-source-form-count (& indexed.text) st)
                  1))
              (and
                raw-allow
                (string.eq (& f.rule-id) (lint_core.lint-rule-raw-arena-op-id))))
            (set! out (lint_core.lint-findings-add f out)))))
      out)))

(define (selfhost-lint-findings-have-rule-from?
  [items : (& lint_core.LintFindings)]
  [rule-id : String]) : bool
  (for [index (iterator.range 0 items.len)]
    (when
      (string.eq (lint_core.lint-findings-ref items index).rule-id rule-id)
      (return true)))
  false)

;; `(import m.item)` parses like the dotted module path `m.item`; the loader
;; tells them apart by resolving it. Selected items are rewritten to the
;; loader's classification, so the unused-import rule counts their bare uses.
;; An import the loader cannot resolve keeps its parsed form.
(defenum SelfhostLintMaybeImport
  (No)
  (Some ast.AstDecl))

(define (selfhost-lint-selected-item-import
  [importer-path : (& str)]
  [import-root : (& str)]
  [stdlib-roots : (& lint_svec.Vec)]
  [decl : ast.AstDecl]) : ast.AstDecl
  (match decl
    [(Import decl-meta (Spec (Module) import-path expected alias span))
      (match (compiler_load.compiler-load-resolve-import-spec-with-roots-classified
        (string.copy importer-path)
        (string.copy import-root)
        (Module)
        (string.copy import-path)
        expected
        alias
        stdlib-roots)
        [(Ok resolved)
          (match resolved.kind
            [(ModuleItem _)
              (Import
                decl-meta
                (Spec
                  resolved.kind
                  import-path
                  resolved.expected-module
                  resolved.alias
                  span))]
            [_
              (Import decl-meta (Spec (Module) import-path expected alias span))])]
        [_ (Import decl-meta (Spec (Module) import-path expected alias span))])]
    [_ decl]))

(define (selfhost-lint-program-with-selected-items
  [path : (& path str)]
  [stdlib-roots : (& lint_svec.Vec)]
  [program : (& ast.AstProgram)]) : ast.AstProgram
  (match program
    [(Program decls)
      (let
        [importer-path : String (string.copy path)]
        [import-root : String (compiler_load.compiler-load-dirname path)]
        [n : i64 (ast.ast-decl-list-len decls)]
        [out : ast.AstDeclList (ast.ast-decl-list-with-capacity n)]
        (for [index (iterator.range 0 n)]
          (ast.ast-decl-list-push
            (&mut out)
            (selfhost-lint-selected-item-import
              (& importer-path)
              (& import-root)
              stdlib-roots
              (ast.ast-decl-list-ref decls index))))
        (ast.ast-program out))]))

(define (selfhost-lint-inactive-child
  [form : reader.SpannedSexpr]
  [size : i64]
  [cfgs : sym_i64_env.SymI64Env]) : i64
  (when
    (or (= size 3) (= size 4))
    (match (reader.spanned-sexpr-view form)
      [(List (slice (Sym head _) pred & _) _)
        (when
          (and
            (=
              (ci.intern-syntax-id-value head)
              (cbi.compiler-builtin-ctfe "cfg"))
            (not
              (and (= size 4) (parser.compiler-cfg-predicate-union? cfgs pred))))
          (match (parser.compiler-cfg-eval cfgs pred)
            [(Ok enabled)
              (return
                (if enabled
                  3
                  2))]
            [_ unit]))]
      [_ unit]))
  -1)

(define (selfhost-lint-inactive-branches!
  [form : reader.SpannedSexpr]
  [cfgs : sym_i64_env.SymI64Env]
  [inactive : (&mut lint_spans.Vec)]) : unit
  (match form
    [(or (List start size _) (BracketList start size _))
      (let
        [hidden (selfhost-lint-inactive-child form size cfgs)]
        (for [i (iterator.range 0 size)]
          (let
            [child (reader.sp-node-get (+ start i))]
            (if (= i hidden)
              (lint_spans.push-ref!
                inactive
                (parser.ast-source-span-from-source-span
                  (reader.spanned-sexpr-span child)))
              (selfhost-lint-inactive-branches! child cfgs inactive)))))]
    [_ unit]))

(define (selfhost-lint-token-rule? [rule : (& str)]) : bool
  (or
    (string.eq rule "redundant-begin")
    (string.eq rule "deprecated-string-concat")))

(define (selfhost-lint-inactive-span?
  [inactive : (& lint_spans.Vec)]
  [span : ast.AstSourceSpan]) : bool
  ;; Traversal emits disjoint branches in source order. Only the last branch
  ;; starting at or before this finding can contain it.
  (let
    [lo : i64 0]
    [hi inactive.len]
    (while (< lo hi)
      (let
        [mid (+ lo (/ (- hi lo) 2))]
        (if (semantic.compiler-semantic-fact-span-before?
          span
          (array-ref inactive.slots mid))
          (set! hi mid)
          (set! lo (+ mid 1)))))
    (and
      (> lo 0)
      (semantic.compiler-semantic-fact-span-contains?
        (array-ref inactive.slots (- lo 1))
        span))))

;; AST rules already see the selected program. The two token scans retain
;; physical source coordinates for edits, including text discarded by cfg.
(define (selfhost-lint-active-findings
  [source : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [items : lint_core.LintFindings]) : lint_core.LintFindings
  (unless (and (> items.len 0) (string.contains source "cfg")) (return items))
  (let
    [token-finding false]
    (for [i (iterator.range 0 items.len)]
      (when
        (selfhost-lint-token-rule? (& (array-ref items.slots i).rule-id))
        (set! token-finding true)
        (break)))
    (unless token-finding (return items)))
  (let
    [inactive (lint_spans.new)]
    [dispatch (parser.parse-ast-program-dispatch-with-cfg cfgs)]
    (match (parser.compiler-parse-spanned-result-with-cfg source cfgs)
      [(Ok toks)
        (let
          [cur : (__tl_dyn-array i64) (__tl_make-array i64 1)]
          (set! (array-ref cur 0) 0)
          (while (!= (reader.peek-spanned-tag (& toks) (& cur)) (token.tag-end))
            (let
              [mark (reader.sp-node-pool-len)]
              (match (reader.form-spanned-result (& toks) (&mut cur))
                [(Ok form)
                  (selfhost-lint-inactive-branches!
                    form
                    dispatch
                    (&mut inactive))]
                [(Err _)
                  (reader.sp-node-pool-truncate! mark)
                  (break)])
              (reader.sp-node-pool-truncate! mark))))]
      [_ unit])
    (when (= inactive.len 0) (return items))
    (let
      [active (lint_core.lint-findings-empty)]
      (for [i (iterator.range 0 items.len)]
        (let
          [finding (lint_core.lint-findings-ref items i)]
          (unless
            (and
              (selfhost-lint-token-rule? (& finding.rule-id))
              (selfhost-lint-inactive-span? (& inactive) finding.span))
            (set! active (lint_core.lint-findings-add finding active)))))
      active)))

(define (selfhost-lint-program-findings-with-policy
  [path : (& path str)]
  [source : String]
  [parsed : (& ast.AstProgram)]
  [stdlib-roots : (& lint_svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]
  [policy : (& lint_policy.LintPolicyResolution)]) : lint_core.LintFindings
  (match (selfhost-lint-program-with-selected-items path stdlib-roots parsed)
    [(Program decls-box)
      (let
        [decls : ast.AstDeclList (deref decls-box)]
        [deprecated-enabled
          (lint_policy.lint-policy-rule-enabled?
            policy
            "deprecated-string-concat")]
        [redundant-enabled
          (lint_policy.lint-policy-rule-enabled?
            policy
            "redundant-function-name")]
        [redundant-begin-enabled
          (lint_policy.lint-policy-rule-enabled? policy "redundant-begin")]
        [string-escape-enabled
          (lint_policy.lint-policy-rule-enabled? policy "unknown-string-escape")]
        [name-case-enabled
          (or
            (lint_policy.lint-policy-rule-enabled? policy "global-name-case")
            (lint_policy.lint-policy-rule-enabled? policy "function-name-case")
            (lint_policy.lint-policy-rule-enabled? policy "local-name-case")
            (lint_policy.lint-policy-rule-enabled? policy "type-name-case"))]
        [boolean-enabled
          (lint_policy.lint-policy-rule-enabled?
            policy
            "noncanonical-boolean-expression")]
        [identical-if-enabled
          (lint_policy.lint-policy-rule-enabled? policy "identical-if-branches")]
        [base : lint_core.LintFindings
          (lint_core.lint-program-with-source-options
            (& source)
            (& decls)
            (lint_core.lint-default-ladder-threshold)
            deprecated-enabled
            name-case-enabled)]
        [with-if-forms : lint_core.LintFindings
          (if (or boolean-enabled identical-if-enabled)
            (lint_core.lint-boolean-if-forms-in-decls
              (& source)
              (& decls)
              (&
                (lint_core.LintBooleanIfOptions
                  boolean-enabled
                  identical-if-enabled
                  selfhost-lint-if-branches-equal?))
              base)
            base)]
        [with-redundant : lint_core.LintFindings
          (if redundant-enabled
            (lint_core.lint-redundant-function-names-in-program
              (& source)
              (ast.ast-program decls)
              with-if-forms)
            with-if-forms)]
        [with-begin : lint_core.LintFindings
          (if redundant-begin-enabled
            (lint_core.lint-redundant-begin-scan (& source) with-redundant)
            with-redundant)]
        [with-escapes : lint_core.LintFindings
          (if string-escape-enabled
            (lint_string_escape.lint-string-escape-scan (& source) with-begin)
            with-begin)]
        [active
          (if (or deprecated-enabled redundant-begin-enabled)
            (selfhost-lint-active-findings (& source) cfgs with-escapes)
            with-escapes)]
        (selfhost-lint-filter-derived-origins path source active))]))

;: Structural equality of two `if` branches for `identical-if-branches`:
;: spans are ignored; names, literals, types and shape must match.
(define (selfhost-lint-if-branches-equal? [then-id : i64] [else-id : i64]) : bool
  (ctfe.ctfe-expr-eq
    (& (ast.ast-node-get then-id))
    (& (ast.ast-node-get else-id))))

(define (selfhost-lint-findings-append
  [left : lint_core.LintFindings]
  [right : lint_core.LintFindings]) : lint_core.LintFindings
  (for [i (iterator.range 0 right.len)]
    (set!
      left
      (lint_core.lint-findings-add
        (lint_core.lint-findings-ref (& right) i)
        left)))
  left)

(defstruct SelfhostLintUnsafeSurfaceName
  (name String)
  (requires-unsafe bool))

;; Append-only and read front to back: contiguous slots with a doubling push.
(defstruct SelfhostLintUnsafeSurfaceNames
  (slots (__tl_dyn-array SelfhostLintUnsafeSurfaceName))
  (len i64))

(define (selfhost-lint-unsafe-surface-names-empty) : SelfhostLintUnsafeSurfaceNames
  (SelfhostLintUnsafeSurfaceNames
    (__tl_make-array SelfhostLintUnsafeSurfaceName 0)
    0))

(define (selfhost-lint-unsafe-surface-names-add
  [fact : SelfhostLintUnsafeSurfaceName]
  [names : SelfhostLintUnsafeSurfaceNames]) : SelfhostLintUnsafeSurfaceNames
  (__tl_array-push! names.slots fact)
  (SelfhostLintUnsafeSurfaceNames names.slots (+ names.len 1)))

(defstruct SelfhostLintUnsafeSurfaceCacheEntry
  (path String)
  (valid bool)
  (names SelfhostLintUnsafeSurfaceNames))

(defstruct SelfhostLintUnsafeSurfaceCache
  (slots (__tl_dyn-array SelfhostLintUnsafeSurfaceCacheEntry))
  (len i64))

(defenum SelfhostLintUnsafeSurfaceLookup
  (Miss)
  (Hit bool SelfhostLintUnsafeSurfaceNames))

(define (selfhost-lint-unsafe-surface-cache-empty) : SelfhostLintUnsafeSurfaceCache
  (SelfhostLintUnsafeSurfaceCache
    (__tl_make-array SelfhostLintUnsafeSurfaceCacheEntry 8)
    0))

(define selfhost-lint-unsafe-surface-cache : SelfhostLintUnsafeSurfaceCache
  (selfhost-lint-unsafe-surface-cache-empty))

(define (selfhost-lint-unsafe-surface-cache-entry [index : i64]) : SelfhostLintUnsafeSurfaceCacheEntry
  (unsafe
    (ptr-read
      (ptr-offset
        (__tl_array-data
          (__tl-project-field selfhost-lint-unsafe-surface-cache slots))
        index))))

;; The cache arena is the explicit batch's outer arena. Entries copy only path,
;; declaration/module names and safety bits out of each file scratch; no AST nodes,
;; signatures, or pool-backed lists survive their owner arena.
(define selfhost-lint-unsafe-surface-cache-arena : i64
  0)
(define selfhost-lint-unsafe-surface-parse-count : i64
  0)
(define selfhost-lint-file-surface-parse : bool
  false)
(define selfhost-lint-unsafe-surface-hit-count : i64
  0)
(define selfhost-lint-unused-unsafe-fallback-file-count : i64
  0)
(define selfhost-lint-unused-unsafe-surface-required-count : i64
  0)
(define selfhost-lint-unused-unsafe-surface-unused-count : i64
  0)
(define selfhost-lint-unused-unsafe-surface-unknown-count : i64
  0)

;; Status-bearing file/package callers consume this before their scratch arena
;; is reset; findings-only source callers keep their existing API.
(define selfhost-lint-typed-error : String
  "")

;; The first diagnostic of the file's failed check, or "". Lint reports a file
;; that does not check without its semantic findings; `--fix` refuses it.
(define selfhost-lint-check-error : String
  "")

;; Set when baseline mode tolerated a typecheck failure as check mode does: the
;; file's syntax findings still match the baseline, its semantic ones are absent.
(define selfhost-lint-semantic-skipped : bool
  false)

(define (selfhost-lint-unsafe-surface-cache-reset!) : unit
  (set!
    selfhost-lint-unsafe-surface-cache
    (selfhost-lint-unsafe-surface-cache-empty))
  (set! selfhost-lint-unsafe-surface-cache-arena (arena.tl_arena_current))
  (set! selfhost-lint-unsafe-surface-parse-count 0)
  (set! selfhost-lint-unsafe-surface-hit-count 0)
  (set! selfhost-lint-unused-unsafe-fallback-file-count 0)
  (set! selfhost-lint-unused-unsafe-surface-required-count 0)
  (set! selfhost-lint-unused-unsafe-surface-unused-count 0)
  (set! selfhost-lint-unused-unsafe-surface-unknown-count 0))

(define (selfhost-lint-unsafe-surface-cache-release!) : unit
  (set!
    selfhost-lint-unsafe-surface-cache
    (selfhost-lint-unsafe-surface-cache-empty))
  (set! selfhost-lint-unsafe-surface-cache-arena 0))

(define (selfhost-lint-unsafe-surface-cache-ensure!) : unit
  (if (= selfhost-lint-unsafe-surface-cache-arena 0)
    (selfhost-lint-unsafe-surface-cache-reset!)
    unit))

;; Paths are stored at most once (only the miss path stores), so a front-to-back
;; scan finds the one entry for a path.
(define (selfhost-lint-unsafe-surface-cache-lookup [path : (& str)]) : SelfhostLintUnsafeSurfaceLookup
  (let
    [n : i64 (__tl-project-field selfhost-lint-unsafe-surface-cache len)]
    [index : i64 0]
    (while (and
      (< index n)
      (not
        (string.eq
          (__tl-project-field
            (selfhost-lint-unsafe-surface-cache-entry index)
            path)
          path)))
      (+= index 1))
    (if (< index n)
      (let
        [entry : SelfhostLintUnsafeSurfaceCacheEntry
          (selfhost-lint-unsafe-surface-cache-entry index)]
        (Hit entry.valid entry.names))
      (Miss))))

(define (selfhost-lint-unsafe-surface-value-kind?
  [kind : compiler_load.CompilerLoadSurfaceDeclKind]) : bool
  (match kind
    [(or (CompilerLoadSurfaceFunction) (CompilerLoadSurfaceExtern)
         (CompilerLoadSurfaceStruct) (CompilerLoadSurfaceEnum)
         (CompilerLoadSurfaceDispatch))
      true]
    [_ false]))

(define (selfhost-lint-unsafe-surface-struct?
  [kind : compiler_load.CompilerLoadSurfaceDeclKind]) : bool
  (match kind
    [(CompilerLoadSurfaceStruct) true]
    [_ false]))

(define (selfhost-lint-unsafe-surface-copy-decls
  [decls : compiler_load.CompilerLoadSurfaceDeclList]
  [root-module : i64]
  [out : SelfhostLintUnsafeSurfaceNames]) : SelfhostLintUnsafeSurfaceNames
  (let
    [result : SelfhostLintUnsafeSurfaceNames out]
    (for [index
      (iterator.range
        0
        (compiler_load.compiler-load-surface-decl-list-count decls))]
      (let
        [decl : compiler_load.CompilerLoadSurfaceDecl
          (compiler_load.compiler-load-surface-decl-list-at decls index)]
        (if (and
          (= decl.module root-module)
          (not decl.has-generated-meta)
          (selfhost-lint-unsafe-surface-value-kind? decl.kind))
          (set!
            result
            (selfhost-lint-unsafe-surface-names-add
              (SelfhostLintUnsafeSurfaceName
                (string.copy (ci.intern-str decl.name))
                decl.was-unsafe)
              result))
          unit)))
    result))

(define (selfhost-lint-unsafe-surface-cache-push!
  [entry : SelfhostLintUnsafeSurfaceCacheEntry]) : unit
  (let
    [n : i64 (__tl-project-field selfhost-lint-unsafe-surface-cache len)]
    (if (<
      n
      (array-length
        (__tl-project-field selfhost-lint-unsafe-surface-cache slots)))
      unit
      (let
        [bigger : (__tl_dyn-array SelfhostLintUnsafeSurfaceCacheEntry)
          (__tl_make-array SelfhostLintUnsafeSurfaceCacheEntry (* n 2))]
        (for [index (iterator.range 0 n)]
          (set!
            (array-ref bigger index)
            (selfhost-lint-unsafe-surface-cache-entry index)))
        (__tl-project-set-field selfhost-lint-unsafe-surface-cache slots bigger)))
    (set!
      (array-ref
        (__tl-project-field selfhost-lint-unsafe-surface-cache slots)
        n)
      entry)
    (__tl-project-set-field selfhost-lint-unsafe-surface-cache len (+ n 1))))

(define (selfhost-lint-unsafe-surface-cache-store-summary!
  [path : (& path str)]
  [summary : compiler_load.CompilerLoadSurfaceSummary]) : unit
  (in-arena
    (unsafe
      (arena.from-raw-handle selfhost-lint-unsafe-surface-cache-arena))
    (selfhost-lint-unsafe-surface-cache-push!
      (SelfhostLintUnsafeSurfaceCacheEntry
        (string.copy path)
        true
        (selfhost-lint-unsafe-surface-copy-decls
          summary.decls
          summary.declaration-module-id
          (selfhost-lint-unsafe-surface-names-empty))))))

(define (selfhost-lint-unsafe-surface-cache-store-invalid!
  [path : (& path str)]) : unit
  (in-arena
    (unsafe
      (arena.from-raw-handle selfhost-lint-unsafe-surface-cache-arena))
    (selfhost-lint-unsafe-surface-cache-push!
      (SelfhostLintUnsafeSurfaceCacheEntry
        (string.copy path)
        false
        (selfhost-lint-unsafe-surface-names-empty)))))

(define (selfhost-lint-unsafe-surface-cache-load!
  [path : (& str)]
  [cfgs : sym_i64_env.SymI64Env]) : SelfhostLintUnsafeSurfaceLookup
  (let
    [normalized : String (compiler_load.compiler-load-normalize-path path)]
    (match (selfhost-lint-unsafe-surface-cache-lookup normalized)
      [(Hit valid names)
        (+= selfhost-lint-unsafe-surface-hit-count 1)
        (Hit valid names)]
      [(Miss)
        (+= selfhost-lint-unsafe-surface-parse-count 1)
        ;; A linted file owns the session pools until its reset, so an
        ;; import's surface parse may share them. Pure source helpers leave
        ;; their imports Unknown and use the check.
        (if (and
          selfhost-lint-file-surface-parse
          (io.file-exists? (string.copy (& normalized))))
          (match (parser.parse-ast-source-diagnostic-with-cfg
            (string.copy (& normalized))
            (& (cli_option.cli-tool-read-source (& normalized)))
            cfgs)
            [(Ok program)
              (match (compiler_load.compiler-load-surface-summary-build
                (& normalized)
                0
                ""
                (& program)
                0
                true)
                [(Ok summary)
                  (selfhost-lint-unsafe-surface-cache-store-summary!
                    normalized
                    summary)]
                [(Err _)
                  (selfhost-lint-unsafe-surface-cache-store-invalid! normalized)])]
            [(Err _)
              (selfhost-lint-unsafe-surface-cache-store-invalid! normalized)])
          (selfhost-lint-unsafe-surface-cache-store-invalid! normalized))
        (selfhost-lint-unsafe-surface-cache-lookup normalized)])))

(define (selfhost-lint-unsafe-surface-import-alias
  [import-edge : (& import-edge compiler_load.CompilerLoadSurfaceImport)]) : String
  ;; The alias text stays owned by the import edge; return a copy.
  (match import-edge.alias
    [(CompilerLoadSurfaceSomeString alias) (string.copy (& alias))]
    [(CompilerLoadSurfaceNoString)
      (match import-edge.default-alias
        [(CompilerLoadSurfaceSomeString alias) (string.copy (& alias))]
        [(CompilerLoadSurfaceNoString) ""])]))

(define (selfhost-lint-unsafe-surface-add-names!
  [alias : String]
  [names : SelfhostLintUnsafeSurfaceNames]) : unit
  (let
    [n : i64 names.len]
    (for [index (iterator.range 0 n)]
      (let
        [fact : (& names SelfhostLintUnsafeSurfaceName)
          (& (array-ref names.slots index))]
        (lint_core.lint-unused-unsafe-classifier-add-exact-name!
          (str_cat.str-cat (& alias) "." (& fact.name))
          fact.requires-unsafe)
        (lint_core.lint-unused-unsafe-classifier-add-exact-name!
          (str_cat.str-cat (& alias) "/" (& fact.name))
          fact.requires-unsafe)))))

(define (selfhost-lint-unsafe-surface-add-local-decls!
  [decls : compiler_load.CompilerLoadSurfaceDeclList]
  [root-module : i64]) : unit
  (for [index
    (iterator.range
      0
      (compiler_load.compiler-load-surface-decl-list-count decls))]
    (let
      [decl : compiler_load.CompilerLoadSurfaceDecl
        (compiler_load.compiler-load-surface-decl-list-at decls index)]
      (if (and
        (= decl.module root-module)
        (not decl.has-generated-meta)
        (selfhost-lint-unsafe-surface-value-kind? decl.kind)
        ;; A moduleless entry has no canonical nominal identity in this
        ;; surface summary. Leave its constructors Unknown for typed
        ;; fallback rather than assert that they are safe.
        (or
          decl.was-unsafe
          (not (selfhost-lint-unsafe-surface-struct? decl.kind))
          (!= root-module 0)))
        (lint_core.lint-unused-unsafe-classifier-add-exact-name!
          (string.copy (ci.intern-str decl.name))
          decl.was-unsafe)
        unit)
      ;; A top-level declaration can shadow an import alias. Only qualified
      ;; references consult this root blocker, so unqualified local facts
      ;; remain usable.
      (if (not decl.has-generated-meta)
        (lint_core.lint-unused-unsafe-classifier-add-unknown-root!
          (string.copy (ci.intern-str decl.name)))
        unit))))

(define (selfhost-lint-unsafe-surface-resolve-import
  [path : (& str)]
  [stdlib-roots : (& lint_svec.Vec)]
  [import-edge : (& compiler_load.CompilerLoadSurfaceImport)]) : compiler_load.ResultPkgResolve
  (match import-edge.kind
    [(CompilerLoadSurfaceImportModule)
      (compiler_load.compiler-load-resolve-module-import-with-roots
        path
        (compiler_load.compiler-load-dirname path)
        (& import-edge.import-path)
        stdlib-roots)]
    [_ (Err "lint: macro import surface is not static")]))

(define (selfhost-lint-unsafe-surface-prepare-imports!
  [path : (& str)]
  [stdlib-roots : (& lint_svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]
  [imports : compiler_load.CompilerLoadSurfaceImportList]) : unit
  (for [index
    (iterator.range
      0
      (compiler_load.compiler-load-surface-import-list-count imports))]
    (let
      [import-edge : compiler_load.CompilerLoadSurfaceImport
        (compiler_load.compiler-load-surface-import-list-at imports index)]
      [alias : String (selfhost-lint-unsafe-surface-import-alias import-edge)]
      (if (string.eq alias "")
        unit
        (match (selfhost-lint-unsafe-surface-resolve-import
          path
          stdlib-roots
          (& import-edge))
          [(or (Err _) (ManifestError _)) unit]
          [(Ok resolved)
            (match (selfhost-lint-unsafe-surface-cache-load! resolved cfgs)
              [(Miss) unit]
              [(Hit valid names)
                (if valid
                  (selfhost-lint-unsafe-surface-add-names! alias names)
                  unit)])])))))

(define (selfhost-lint-unsafe-surface-prepare!
  [path : (& str)]
  [program : (& ast.AstProgram)]
  [stdlib-roots : (& lint_svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]) : unit
  (selfhost-lint-unsafe-surface-cache-ensure!)
  (lint_core.lint-unused-unsafe-classifier-reset!)
  (match (compiler_load.compiler-load-surface-summary-build
    path
    0
    ""
    program
    0
    false)
    [(Err _) unit]
    [(Ok summary)
      (selfhost-lint-unsafe-surface-add-local-decls!
        summary.decls
        summary.declaration-module-id)
      (selfhost-lint-unsafe-surface-prepare-imports!
        path
        stdlib-roots
        cfgs
        summary.imports)])
  (lint_core.lint-unused-unsafe-classifier-enable!))

(define (selfhost-lint-unused-unsafe-findings-from
  [state : tc.TcUnusedUnsafeState]
  [path : (& path str)]
  [start : i64]
  [out : lint_core.LintFindings]) : lint_core.LintFindings
  (for [i (iterator.range start (tc.tc-unused-unsafe-block-count state))]
    (when
      (and
        (not (tc.tc-unused-unsafe-block-used? state i))
        (string.eq (tc.tc-unused-unsafe-block-path state i) path))
      (set!
        out
        (lint_core.lint-findings-add
          (lint_core.lint-unused-unsafe-finding
            (tc.tc-unused-unsafe-block-span state i))
          out))))
  out)

(defenum SelfhostLintCheckContext
  (FileContext)
  ;; The manifest directory, the normal and the test-validation dependency
  ;; views, the package options, and whether the source is production source
  ;; (reachable from the manifest entry without `test`), whose load errors
  ;; fail lint as they fail `check`.
  (PackageContext
    String
    compiler_load.CompilerPkgDeps
    compiler_load.CompilerPkgDeps
    cli_option.CliCompileOptions
    bool))

;: The dependency view of a check: test-only dependencies are active only
;: while `cfgs` enables `test`, as for inline tests in `check`.
(define (selfhost-lint-context-deps
  [normal-deps : (& compiler_load.CompilerPkgDeps)]
  [test-deps : (& compiler_load.CompilerPkgDeps)]
  [cfgs : sym_i64_env.SymI64Env]) : compiler_load.CompilerPkgDeps
  (if (parser.compiler-cfg-enabled? cfgs (ci.intern "test"))
    (compiler_load.clone-compiler-pkg-deps test-deps)
    (compiler_load.clone-compiler-pkg-deps normal-deps)))

(defstruct SelfhostLintMustUseFinding
  (rule-id String)
  (message String)
  (concrete-type String)
  (path String)
  (span ast.AstSourceSpan)
  (provenance semantic.CompilerSemanticFactProvenance)
  (help semantic.CompilerSemanticMustUse))

(defenum SelfhostLintMaybeMustUseFinding
  (Missing)
  (Found SelfhostLintMustUseFinding))

(define (selfhost-lint-must-use-finding
  [fact : (& semantic.CompilerSemanticExpressionFact)]) : SelfhostLintMaybeMustUseFinding
  (if (and
    (= fact.expression fact.report-expression)
    (semantic.compiler-semantic-fact-editable? fact)
    (match (& fact.value-use)
      [(Discarded) true]
      [_ false])
    (match (& fact.must-use)
      [(Unmarked) false]
      [_ true]))
    (Found
      (SelfhostLintMustUseFinding
        (lint_core.lint-rule-unused-must-use-value-id)
        (str_cat.str-cat
          "unused must-use value of type "
          (string.copy (& fact.must-use-type)))
        (string.copy (& fact.must-use-type))
        (string.copy (& fact.path))
        (ast.AstSourceSpan
          fact.span.start-line
          fact.span.start-col
          fact.span.end-line
          fact.span.end-col)
        (semantic.clone-compiler-semantic-fact-provenance (& fact.provenance))
        (match (& fact.must-use)
          [(Unmarked) Unmarked]
          [(Marked) Marked]
          [(Result) Result]
          [(Propagate) Propagate])))
    Missing))

(define (selfhost-lint-must-use-to-finding
  [finding : SelfhostLintMustUseFinding]) : lint_core.LintFinding
  (lint_core.lint-finding-new
    ""
    finding.message
    finding.rule-id
    0
    finding.span
    (lint_core.LintFixUnavailable
      "must-use-handling"
      (match finding.help
        [(or (Unmarked) (Marked))
          (lint_core.lint-rule-unused-must-use-value-suggestion)]
        [(Result) "match the result or bind it to an underscore-prefixed name"]
        [(Propagate)
          "propagate the failure with try, match the result, or bind it to an underscore-prefixed name"]))))

(defstruct SelfhostLintMustUseBatch
  (owner arena.Arena)
  (path String)
  (findings lint_core.LintFindings)
  (baseline-file i64)
  (propagation lint_manual_result.ManualResultScan)
  (coverage lint_match_coverage.CoverageScan)
  (reborrow lint_reborrow.ReborrowScan)
  ;; Its unused-unsafe findings come from the check's unsafe tracking: the
  ;; syntax classifier could not decide some of its blocks. They follow its
  ;; first `syntax-count` findings, as in lint's own result.
  (track-unsafe bool)
  (syntax-count i64))

;: The index of the batch of `path` among the `count` at `first`, trying
;: `hint` first, or -1.
(define (selfhost-lint-batch-index
  [first : (Ptr SelfhostLintMustUseBatch)]
  [count : i64]
  [path : (& str)]
  [hint : i64]) : i64
  (when
    (and (>= hint 0) (selfhost-lint-batch-path? first hint path))
    (return hint))
  (for [index (iterator.range 0 count)]
    (when (selfhost-lint-batch-path? first index path) (return index)))
  -1)

(define (selfhost-lint-batch-path?
  [first : (Ptr SelfhostLintMustUseBatch)]
  [index : i64]
  [path : (& str)]) : bool
  (let
    [batch : SelfhostLintMustUseBatch
      (unsafe
        (ptr-read (ptr-offset first index)))]
    (string.eq (& batch.path) path)))

;: Collect every batch named by the address and count at `address` from one
;: check's facts: one pass assigns each must-use fact to its source's batch.
(define (selfhost-lint-collect-must-use!
  [address : i64]
  [facts : (& facts semantic.CompilerSemanticFacts)]) : unit
  (let
    [cell : (Ptr i64)
      (unsafe
        (int->ptr (cast address : u64) : (Ptr i64)))]
    [first : (Ptr SelfhostLintMustUseBatch)
      (unsafe
        (int->ptr (cast (ptr-read cell) : u64) : (Ptr SelfhostLintMustUseBatch)))]
    [count : i64
      (unsafe
        (ptr-read (ptr-offset cell 1)))]
    [expressions : i64
      (semantic.compiler-semantic-facts-expression-count facts)]
    ;; Per expression fact, 1 + the batch its must-use finding belongs to, or 0.
    [owners : (__tl_dyn-array i64) (__tl_make-array i64 expressions)]
    ;; Per batch, how many findings it owns.
    [owned : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    [hint : i64 -1]
    [baselines : bool false]
    (for [index (iterator.range 0 expressions)]
      (match (semantic.compiler-semantic-facts-expression-at facts index)
        [(semantic.CompilerSemanticFactLookup.Found fact)
          (match (selfhost-lint-must-use-finding (& fact))
            [(Found finding)
              (set!
                hint
                (selfhost-lint-batch-index first count (& finding.path) hint))
              (set! (array-ref owners index) (+ hint 1))
              (when (>= hint 0) (+= (array-ref owned hint) 1))]
            [(Missing) unit])]
        [(semantic.CompilerSemanticFactLookup.Missing) unit]))
    (for [index (iterator.range 0 count)]
      (when
        (!=
          (unsafe
            (ptr-read (ptr-offset first index))).baseline-file
          0)
        (set! baselines true)))
    (let
      ;; Resolutions are keyed by checked expression, so one map serves every
      ;; source.
      [resolutions (baseline.resolutions facts "" baselines)]
      (for [index (iterator.range 0 count)]
        (let
          [batch : (MutPtr SelfhostLintMustUseBatch)
            (unsafe
              (ptr-cast
                (ptr-offset first index)
                : (MutPtr SelfhostLintMustUseBatch)))]
          [state : SelfhostLintMustUseBatch
            (unsafe
              (ptr-read (ptr-cast batch : (Ptr SelfhostLintMustUseBatch))))]
          [owner : arena.Arena
            (unsafe
              (arena.from-raw-handle (arena.raw-handle state.owner)))]
          [owned? : bool (> (array-ref owned index) 0)]
          ;; Binding candidates read the source's text; only a source with a
          ;; finding to key needs them.
          [candidates
            (baseline.binding-candidates
              (if owned?
                state.baseline-file
                0)
              facts
              (& state.path))]
          [findings : lint_core.LintFindings state.findings]
          (in-arena
            owner
            (when
              owned?
              (for [fact-index (iterator.range 0 expressions)]
                (when
                  (= (array-ref owners fact-index) (+ index 1))
                  (match (semantic.compiler-semantic-facts-expression-at
                    facts
                    fact-index)
                    [(semantic.CompilerSemanticFactLookup.Found fact)
                      (match (selfhost-lint-must-use-finding (& fact))
                        [(Found finding)
                          (when
                            (!= state.baseline-file 0)
                            (baseline.record-semantic!
                              state.baseline-file
                              facts
                              (& fact)
                              (& resolutions)
                              (& candidates)))
                          (set!
                            findings
                            (lint_core.lint-findings-add
                              (selfhost-lint-must-use-to-finding finding)
                              findings))]
                        [(Missing) unit])]
                    [(semantic.CompilerSemanticFactLookup.Missing) unit]))))
            (when
              state.propagation.enabled
              (set!
                findings
                (lint_manual_result.manual-result-collect
                  facts
                  (& state.path)
                  (& state.propagation)
                  findings)))
            (when
              state.coverage.enabled
              (set!
                findings
                (lint_match_coverage.coverage-collect
                  facts
                  (& state.path)
                  (& state.coverage)
                  findings)))
            (when
              state.reborrow.enabled
              (set!
                findings
                (lint_reborrow.reborrow-collect
                  facts
                  (& state.path)
                  (& state.reborrow)
                  findings))))
          (unsafe
            (set! (deref batch).findings findings)))))))

(define (selfhost-lint-package-check-graph
  [cfgs : sym_i64_env.SymI64Env]
  [options : (& cli_option.CliCompileOptions)]) : compiler_check_core.CompilerCheckPackageGraph
  (compiler_check_core.compiler-check-package-graph
    (compiler_load.compiler-pkg-graph-cfgs
      (compiler_check_core.compiler-check-target-from-cfgs cfgs)
      (& options.cfgs)
      options.debug)
    (lint_svec.clone-vec (& options.stdlib-roots))))

;; The one check of a linted source. A `Parsed` entry is lint's own
;; pre-expansion parse, already in the session pools.
(define (selfhost-lint-check-entry
  [path : (& str)]
  [entry : compiler_check_core.CompilerCheckEntry]
  [stdlib-roots : (& lint_svec.Vec)]
  [context : (& SelfhostLintCheckContext)]
  [cfgs : sym_i64_env.SymI64Env]
  [job-state : tc.TcJobState]) : compiler_check_core.ResultCompilerCheck
  (match context
    [(FileContext)
      (compiler_check_core.compiler-check-source-prepared
        (string.copy path)
        entry
        (lint_svec.clone-vec stdlib-roots)
        cfgs
        job-state
        (compiler_check_core.compiler-check-error-limit job-state)
        compiler_check_core.CompilerCheckPreparation.Unchanged)]
    [(PackageContext manifest-dir normal-deps test-deps graph-options _)
      (compiler_check_core.compiler-check-package-source-prepared
        (string.copy path)
        entry
        (lint_svec.clone-vec stdlib-roots)
        (string.copy manifest-dir)
        (selfhost-lint-context-deps normal-deps test-deps cfgs)
        cfgs
        (& (selfhost-lint-package-check-graph cfgs graph-options))
        job-state
        (compiler_check_core.compiler-check-error-limit job-state)
        compiler_check_core.CompilerCheckPreparation.Unchanged)]))

;; Must-use findings of a check another surface runs (`check`, LSP), collected
;; with lint's own recorder and conversion, one batch per collected source.
;; Findings land in the arena that is current when the collector is made.
(defstruct SelfhostLintMustUseCollector
  (batch (__tl_dyn-array SelfhostLintMustUseBatch))
  ;; The address and count of `batch`, which the check's consumer reads.
  (batches (__tl_dyn-array i64))
  ;; Each collected source's text.
  (texts lint_svec.Vec)
  ;; The prepared lint baseline run and each source's file in it, or 0.
  (baseline i64)
  (file (__tl_dyn-array baseline.File))
  ;; The unused-unsafe tracker of the observed check while it tracks the
  ;; collected sources, or 0.
  (unsafe
    i64)
  ;; While test-phase checks add to it, each batch's finding count before
  ;; them; empty otherwise.
  (floor (__tl_dyn-array i64)))

(define (selfhost-lint-must-use-batch-empty [path : String]) : SelfhostLintMustUseBatch
  (SelfhostLintMustUseBatch
    (arena.current)
    path
    (lint_core.lint-findings-empty)
    0
    (lint_manual_result.manual-result-scan-disabled)
    (lint_match_coverage.coverage-scan-disabled)
    (lint_reborrow.reborrow-scan-disabled)
    false
    0))

(define (selfhost-lint-must-use-collector [path : (& str)]) : SelfhostLintMustUseCollector
  (selfhost-lint-must-use-baseline-collector path 0 ""))

;: A collector whose findings `run`, a prepared lint baseline or 0, keys from
;: the whole-file facts of the check of `source`.
(define (selfhost-lint-must-use-baseline-collector
  [path : (& str)]
  [run : i64]
  [source : (& str)]) : SelfhostLintMustUseCollector
  (selfhost-lint-sources-collector
    (__tl_make-array
      (SelfhostLintCollectedSource
        (string.copy path)
        (string.copy source)
        (selfhost-lint-syntax-none)))
    run))

;; One source a collector collects: its path, its text and its syntax lint,
;; whose findings the collected ones follow and whose scans the check reads.
(defstruct SelfhostLintCollectedSource
  (path String)
  (text String)
  (syntax SelfhostLintSyntax))

;: A collector of every source in `sources`, whose findings `run`, a prepared
;: lint baseline or 0, keys from the whole-file facts of their one check.
(define (selfhost-lint-sources-collector
  [sources : (__tl_dyn-array SelfhostLintCollectedSource)]
  [run : i64]) : SelfhostLintMustUseCollector
  (let
    [count : i64 (array-length sources)]
    ;; Each batch keys its baseline debt into its file here, so `file` is
    ;; complete before any batch takes its address.
    [file : (__tl_dyn-array baseline.File) (__tl_make-array baseline.File 0)]
    [_files : unit
      (when
        (!= run 0)
        (for [index (iterator.range 0 count)]
          (__tl_array-push!
            file
            (baseline.file
              run
              (& (array-ref sources index).path)
              (& (array-ref sources index).text)))))]
    [batch : (__tl_dyn-array SelfhostLintMustUseBatch)
      (__tl_make-array SelfhostLintMustUseBatch 0)]
    [texts : lint_svec.Vec (lint_svec.new)]
    (for [index (iterator.range 0 count)]
      (lint_svec.push-ref!
        (&mut texts)
        (string.copy (& (array-ref sources index).text)))
      (let
        [source : SelfhostLintCollectedSource
          (replace!
            (array-ref sources index)
            (SelfhostLintCollectedSource "" "" (selfhost-lint-syntax-none)))]
        [syntax : SelfhostLintSyntax source.syntax]
        [syntax-count : i64 syntax.findings.len]
        (__tl_array-push!
          batch
          (SelfhostLintMustUseBatch
            (arena.current)
            (string.copy (& source.path))
            syntax.findings
            (if (= run 0)
              0
              (unsafe
                (cast
                  (ptr->int (ptr-offset (__tl_array-data file) index))
                  : i64)))
            syntax.propagation
            syntax.coverage
            syntax.reborrow
            (> syntax.unknown-unsafe 0)
            syntax-count))))
    (let
      [batches : (__tl_dyn-array i64) (selfhost-lint-batches (& batch))]
      (SelfhostLintMustUseCollector
        batch
        batches
        texts
        run
        file
        0
        (__tl_make-array i64 0)))))

;: The consumer context of the check that collects `batch`: its address and
;: count.
(define (selfhost-lint-batches
  [batch : (& (__tl_dyn-array SelfhostLintMustUseBatch))]) : (__tl_dyn-array
    i64)
  (__tl_make-array
    (unsafe
      (cast (ptr->int (__tl_array-data (deref batch))) : i64))
    (array-length (deref batch))))

;: The observation to pass to the check whose discards `collector` collects.
;: The check's facts live in the arena whose raw handle is `facts-arena`; the
;: caller owns it and retires it after the check.
(define (selfhost-lint-must-use-observation
  [collector : (& SelfhostLintMustUseCollector)]
  [facts-arena : i64]) : compiler_check_core.CompilerCheckObservation
  (selfhost-lint-must-use-observation-of collector facts-arena ""))

;: The observation of a check whose facts count only for the collected source
;: `only`, or for every collected source when `only` is empty: a source's
;: test-phase check reports on that source alone, as lint's does.
(define (selfhost-lint-must-use-observation-of
  [collector : (& SelfhostLintMustUseCollector)]
  [facts-arena : i64]
  [only : (& str)]) : compiler_check_core.CompilerCheckObservation
  (let
    [count : i64 (array-length collector.batch)]
    [sources : (__tl_dyn-array semantic.CompilerSemanticFactSource)
      (__tl_make-array semantic.CompilerSemanticFactSource 0)]
    (for [index (iterator.range 0 count)]
      (when
        (or
          (string.eq only "")
          (string.eq only (& (array-ref collector.batch index).path)))
        (__tl_array-push!
          sources
          (semantic.CompilerSemanticFactSource
            (string.copy (& (array-ref collector.batch index).path))
            (lint_manual_result.manual-result-ranges
              (& (array-ref collector.batch index).propagation))
            (lint_match_coverage.coverage-positions
              (& (array-ref collector.batch index).coverage))
            (lint_reborrow.reborrow-positions
              (& (array-ref collector.batch index).reborrow))
            (baseline.generated?
              (array-ref collector.batch index).baseline-file)))))
    (semantic.compiler-semantic-check-observation
      (& sources)
      (unsafe
        (arena.from-raw-handle facts-arena))
      (= collector.baseline 0)
      (unsafe
        (cast (ptr->int (__tl_array-data collector.batches)) : i64))
      selfhost-lint-collect-must-use!)))

;: Begin collecting test-phase checks: their findings follow each batch's
;: current ones.
(define (selfhost-lint-collector-begin-test-phase!
  [collector : (&mut SelfhostLintMustUseCollector)]) : unit
  (let
    [count : i64 (array-length collector.batch)]
    [floor : (__tl_dyn-array i64) (__tl_make-array i64 count)]
    (for [index (iterator.range 0 count)]
      (set!
        (array-ref floor index)
        (array-ref collector.batch index).findings.len))
    (set! collector.floor floor)))

;: End the test phase `selfhost-lint-collector-begin-test-phase!` began: as
;: lint composes a source's production and test-phase checks, a test-phase
;: finding with the rule and span of an earlier one drops out.
(define (selfhost-lint-collector-finish-test-phase!
  [collector : (&mut SelfhostLintMustUseCollector)]) : unit
  (when (= (array-length collector.floor) 0) (return unit))
  (for [index (iterator.range 0 (array-length collector.batch))]
    (let
      [floor : i64 (array-ref collector.floor index)]
      [findings : lint_core.LintFindings
        (replace!
          (array-ref collector.batch index).findings
          (lint_core.lint-findings-empty))]
      [out : lint_core.LintFindings (lint_core.lint-findings-empty)]
      (for [at (iterator.range 0 findings.len)]
        (let
          [finding : lint_core.LintFinding
            (lint_core.lint-findings-ref (& findings) at)]
          (unless
            (and
              (>= at floor)
              (selfhost-lint-findings-contain? (& out) floor (& finding)))
            (set! out (lint_core.lint-findings-add finding out)))))
      (set! (array-ref collector.batch index).findings out)))
  (set! collector.floor (__tl_make-array i64 0)))

;: Whether `collector` collects the source at `path`, or any source when
;: `path` is empty.
(define (selfhost-lint-collector-collects?
  [collector : (& SelfhostLintMustUseCollector)]
  [path : (& str)]) : bool
  (for [index (iterator.range 0 (array-length collector.batch))]
    (when
      (or
        (string.eq path "")
        (string.eq path (& (array-ref collector.batch index).path)))
      (return true)))
  false)

;: The number of sources `collector` collects.
(define (selfhost-lint-collector-count
  [collector : (& SelfhostLintMustUseCollector)]) : i64
  (array-length collector.batch))

;: Record on `state`, the tracker of the check `collector` observes, the
;: unsafe blocks of every collected source whose blocks the syntax classifier
;: could not decide.
(define (selfhost-lint-collector-track-unsafe!
  [collector : (&mut SelfhostLintMustUseCollector)]
  [state : tc.TcUnusedUnsafeState]) : unit
  (for [index (iterator.range 0 (array-length collector.batch))]
    (when
      (array-ref collector.batch index).track-unsafe
      (let
        [path : String (string.copy (& (array-ref collector.batch index).path))]
        (if (= collector.unsafe 0)
          (begin
            (tc.tc-unused-unsafe-tracking-reset! state path)
            (set! collector.unsafe state.address))
          (tc.tc-unused-unsafe-track-path! state path))))))

;: End the tracking `selfhost-lint-collector-track-unsafe!` began: after a
;: successful check, each tracked source's unused unsafe blocks join its
;: findings, as `typelisp lint` reports them.
(define (selfhost-lint-collector-finish-unsafe!
  [collector : (&mut SelfhostLintMustUseCollector)]
  [checked? : bool]) : unit
  (when (= collector.unsafe 0) (return unit))
  (let
    [state : tc.TcUnusedUnsafeState (tc.TcUnusedUnsafeState collector.unsafe)]
    (set! collector.unsafe 0)
    (when
      checked?
      (for [index (iterator.range 0 (array-length collector.batch))]
        (when
          (array-ref collector.batch index).track-unsafe
          (let
            [findings : lint_core.LintFindings
              (replace!
                (array-ref collector.batch index).findings
                (lint_core.lint-findings-empty))]
            [syntax-count : i64 (array-ref collector.batch index).syntax-count]
            [out : lint_core.LintFindings (lint_core.lint-findings-empty)]
            (for [at (iterator.range 0 syntax-count)]
              (set!
                out
                (lint_core.lint-findings-add
                  (lint_core.lint-findings-ref (& findings) at)
                  out)))
            (set!
              out
              (selfhost-lint-unused-unsafe-findings-from
                state
                (& (array-ref collector.batch index).path)
                0
                out))
            (for [at (iterator.range syntax-count findings.len)]
              (set!
                out
                (lint_core.lint-findings-add
                  (lint_core.lint-findings-ref (& findings) at)
                  out)))
            (set! (array-ref collector.batch index).findings out)))))
    (tc.tc-unused-unsafe-tracking-clear! state)))

;: The findings collected for source `index` of `text`, filtered as lint
;: filters its own.
(define (selfhost-lint-must-use-collector-take!
  [collector : (&mut SelfhostLintMustUseCollector)]
  [index : i64]
  [text : (& str)]) : lint_core.LintFindings
  (let
    [batch : SelfhostLintMustUseBatch
      (replace!
        (array-ref collector.batch index)
        (selfhost-lint-must-use-batch-empty ""))]
    (selfhost-lint-filter-derived-origins (& batch.path) text batch.findings)))

;: The path and text of collected source `index`.
(define (selfhost-lint-collector-path
  [collector : (& SelfhostLintMustUseCollector)]
  [index : i64]) : String
  (string.copy (& (array-ref collector.batch index).path)))

(define (selfhost-lint-collector-text
  [collector : (& SelfhostLintMustUseCollector)]
  [index : i64]) : String
  (lint_svec.get (& collector.texts) index ""))

;: The findings collected for source `index`, followed by a surface's `own`
;: findings of the same check (LSP's tracked unused-unsafe blocks), composed
;: as lint composes one source: with a baseline, recorded debt drops out
;: first.
(define (selfhost-lint-collector-source-result
  [collector : (&mut SelfhostLintMustUseCollector)]
  [index : i64]
  [own : lint_core.LintFindings]
  [policy : (& lint_policy.LintPolicyResolution)]) : lint_result.LintResult
  (let
    [text : String (selfhost-lint-collector-text collector index)]
    [findings : lint_core.LintFindings
      (selfhost-lint-findings-append
        (selfhost-lint-must-use-collector-take! collector index (& text))
        own)]
    (selfhost-lint-baseline-result
      collector.baseline
      (&mut collector.file)
      index
      (& text)
      findings
      policy)))

;: The collected findings composed as lint composes them: with a baseline,
;: recorded debt drops out before the result is composed.
(define (selfhost-lint-must-use-collector-result
  [collector : SelfhostLintMustUseCollector]
  [policy : (& lint_policy.LintPolicyResolution)]) : lint_result.LintResult
  (selfhost-lint-collector-result
    collector
    (lint_core.lint-findings-empty)
    policy))

;: The findings a one-source `collector` collected (with its seeded syntax
;: findings) and a surface's `own` findings of the same check, composed once
;: as lint composes one source.
(define (selfhost-lint-collector-result
  [collector : SelfhostLintMustUseCollector]
  [own : lint_core.LintFindings]
  [policy : (& lint_policy.LintPolicyResolution)]) : lint_result.LintResult
  (let
    [owned : SelfhostLintMustUseCollector collector]
    (selfhost-lint-collector-source-result (&mut owned) 0 own policy)))

;: `findings` of the source `text` composed once under `policy`; under the
;: baseline `run` (or 0), the debt its file `index` records drops out first.
(define (selfhost-lint-baseline-result
  [run : i64]
  [file : (&mut (__tl_dyn-array baseline.File))]
  [index : i64]
  [text : (& str)]
  [findings : lint_core.LintFindings]
  [policy : (& lint_policy.LintPolicyResolution)]) : lint_result.LintResult
  (let
    [result : lint_result.LintResult
      (selfhost-lint-compose-source text findings policy)]
    (if (= run 0)
      result
      (selfhost-lint-compose-source
        text
        (baseline.unrecorded
          run
          (&mut (array-ref (deref file) index))
          (& result))
        policy))))

;: The unused blocks of `path` that another surface's check tracked on `job`,
;: filtered as lint filters them, when the check `typed?` (a failed check
;: proves nothing, so it yields none). Tracking ends.
(define (selfhost-lint-unused-unsafe-tracked!
  [job : tc.TcJobState]
  [path : (& path str)]
  [source : (& str)]
  [typed? : bool]) : lint_core.LintFindings
  (let
    [state : tc.TcUnusedUnsafeState (tc.tc-job-state-unused-unsafe job)]
    [findings : lint_core.LintFindings
      (if typed?
        (selfhost-lint-filter-derived-origins
          path
          source
          (selfhost-lint-unused-unsafe-findings-from
            state
            path
            0
            (lint_core.lint-findings-empty)))
        (lint_core.lint-findings-empty))]
    (tc.tc-unused-unsafe-tracking-clear! state)
    findings))

;: Compose `findings` of the source `text` once under `policy`, honoring its
;: `lint-allow` comments; every surface publishes this one result.
(define (selfhost-lint-compose-source
  [text : (& str)]
  [findings : lint_core.LintFindings]
  [policy : (& lint_policy.LintPolicyResolution)]) : lint_result.LintResult
  ;; `lint-allow` comments are read only for a finding, so a clean file
  ;; skips indexing its source.
  (lint_result.lint-result-compose
    (& findings)
    (&
      (if (= findings.len 0)
        (__tl_make-array bool 0)
        (selfhost-lint-allow-flags
          (& (cdiag.compiler-diagnostic-source-index (string.copy text)))
          (& findings))))
    policy))

;: Report a composed result for another command in lint's order: emitted as
;: machine events, otherwise rendered against the source and returned. Under
;: a `baselined` result recorded debt has dropped out, so every finding is new.
(define (selfhost-lint-render-result
  [path : (& str)]
  [text : (& str)]
  [result : (& lint_result.LintResult)]
  [baselined : bool]) : String
  (when (= result.len 0) (return ""))
  (let
    [source : cdiag.CompilerDiagnosticSource
      (cdiag.compiler-diagnostic-source-index (string.copy text))]
    [out : String ""]
    (for [i (iterator.range 0 result.len)]
      (let
        [diag
          (lint_result.lint-result-diagnostic
            path
            (& (array-ref result.items (- (- result.len 1) i))))]
        (if (events.machine?)
          (cdiag.compiler-diagnostic-emit-lint-indexed!
            (& diag)
            (& source)
            (if baselined
              "new"
              ""))
          (set!
            out
            (str_cat.str-cat
              out
              (cdiag.compiler-diagnostic-render-indexed-source
                (& diag)
                (& source)))))))
    out))

(define (selfhost-lint-has-must-use-finding?
  [findings : (& lint_core.LintFindings)]) : bool
  (for [i (iterator.range 0 findings.len)]
    (when
      (string.eq
        (& (array-ref findings.slots i).rule-id)
        (lint_core.lint-rule-unused-must-use-value-id))
      (return true)))
  false)

;; Run the source's one check and copy its findings out before the checked
;; job retires. Must-use facts reach `selfhost-lint-collect-must-use!` while
;; they are live; the unused-unsafe blocks are read before retirement. For a
;; `Parsed` entry of an observed check, `cfgs` carries lint's parse state.
;: `identities?` records whole-file semantic facts so an active baseline can
;: key unused-must-use-value findings; otherwise only must-use facts are kept.
(define (selfhost-lint-typed-findings-for-baseline
  [path : (& str)]
  [source : (& str)]
  [entry : compiler_check_core.CompilerCheckEntry]
  [stdlib-roots : (& lint_svec.Vec)]
  [context : (& SelfhostLintCheckContext)]
  [cfgs : sym_i64_env.SymI64Env]
  [track-unsafe? : bool]
  [track-must-use? : bool]
  [baseline-file : i64]
  [identities? : bool]
  [propagation : lint_manual_result.ManualResultScan]
  [coverage : lint_match_coverage.CoverageScan]
  [reborrow : lint_reborrow.ReborrowScan]) : lint_core.LintFindings
  (let
    [job-state : tc.TcJobState (tc.tc-job-state-new)]
    [_limit : unit
      (compiler_driver_core.compiler-driver-inherit-error-limit!
        job-state
        (tc.tc-serial-job-state))]
    [_fuel : unit
      (compiler_driver_core.compiler-driver-inherit-comptime-fuel!
        job-state
        (tc.tc-serial-job-state))]
    [propagation-ranges : (__tl_dyn-array i64)
      (lint_manual_result.manual-result-ranges (& propagation))]
    [coverage-positions : (__tl_dyn-array i64)
      (lint_match_coverage.coverage-positions (& coverage))]
    [reborrow-positions : (__tl_dyn-array i64)
      (lint_reborrow.reborrow-positions (& reborrow))]
    [unused-unsafe : tc.TcUnusedUnsafeState
      (tc.tc-job-state-unused-unsafe job-state)]
    (set! selfhost-lint-typed-error "")
    (set! selfhost-lint-semantic-skipped false)
    (when
      track-unsafe?
      (tc.tc-unused-unsafe-tracking-reset! unused-unsafe (string.copy path)))
    (let
      [batch : (__tl_dyn-array SelfhostLintMustUseBatch)
        (__tl_make-array
          (SelfhostLintMustUseBatch
            (arena.current)
            (string.copy path)
            (lint_core.lint-findings-empty)
            (if identities?
              baseline-file
              0)
            propagation
            coverage
            reborrow
            false
            0))]
      ;; The address and count of `batch`, which the check's consumer reads.
      [batches : (__tl_dyn-array i64) (selfhost-lint-batches (& batch))]
      [checked : compiler_check_core.ResultCompilerCheck
        (if track-must-use?
          (let
            [preparation : compiler_check_core.CompilerCheckPreparation
              (if (parser.compiler-cfg-enabled? cfgs (ci.intern "test"))
                (compiler_check_core.CompilerCheckPreparation.Prepare
                  tltest.tltest-prepare-check-program)
                compiler_check_core.CompilerCheckPreparation.Unchanged)]
            [owner : arena.Arena (arena.make)]
            [result : compiler_check_core.ResultCompilerCheck
              (semantic.compiler-check-semantic-request
                (semantic.CompilerSemanticCheckRequest
                  (match context
                    [(FileContext)
                      (compiler_check_core.CompilerSemanticCheckInput.PreparedSource
                        (string.copy path)
                        entry
                        preparation)]
                    [(PackageContext
                        manifest-dir
                        normal-deps
                        test-deps
                        graph-options
                        _)
                      (compiler_check_core.CompilerSemanticCheckInput.PreparedPackageSource
                        (string.copy path)
                        entry
                        (string.copy manifest-dir)
                        (selfhost-lint-context-deps normal-deps test-deps cfgs)
                        (selfhost-lint-package-check-graph cfgs graph-options)
                        preparation)])
                  (lint_svec.clone-vec stdlib-roots)
                  cfgs
                  job-state
                  (unsafe
                    (arena.from-raw-handle (arena.raw-handle owner)))
                  (baseline.generated? baseline-file)
                  (not identities?)
                  propagation-ranges
                  coverage-positions
                  reborrow-positions
                  (unsafe
                    (cast (ptr->int (__tl_array-data batches)) : i64))
                  selfhost-lint-collect-must-use!))]
            (arena.destroy-safe! owner)
            result)
          (selfhost-lint-check-entry
            path
            entry
            stdlib-roots
            context
            cfgs
            job-state))]
      [must-use : lint_core.LintFindings
        (selfhost-lint-filter-derived-origins
          (string.copy path)
          (string.copy source)
          (replace! (array-ref batch 0) (selfhost-lint-must-use-batch-empty "")).findings)]
      [findings : lint_core.LintFindings
        (match checked
          [(Ok _ _)
            (let
              [unused-findings : lint_core.LintFindings
                (selfhost-lint-unused-unsafe-findings-from
                  unused-unsafe
                  path
                  0
                  (lint_core.lint-findings-empty))]
              [findings : lint_core.LintFindings
                (selfhost-lint-filter-derived-origins
                  path
                  (string.copy source)
                  unused-findings)]
              (selfhost-lint-findings-append findings must-use))]
          [(Err diag _)
            (let
              [tli-error : String
                (let
                  [error : String
                    (selfhost-lint-extra-tli-error (& (deref diag)))]
                  (if (string.eq (& error) "")
                    (selfhost-lint-load-error context cfgs (& (deref diag)))
                    error))]
              (when
                (and
                  (string.eq (& tli-error) "")
                  (not track-unsafe?)
                  (!= baseline-file 0))
                (set! selfhost-lint-semantic-skipped true))
              (set!
                selfhost-lint-check-error
                (cdiag.compiler-diagnostic-render-tool-source
                  (& (cdiag.compiler-diagnostic-list-first (deref diag)))))
              (set!
                selfhost-lint-typed-error
                (if (and (string.eq (& tli-error) "") track-unsafe?)
                  (let
                    [first (cdiag.compiler-diagnostic-list-first (deref diag))]
                    (cdiag.compiler-diagnostic-render-tool-source (& first)))
                  tli-error))
              (when
                (and
                  (events.machine?)
                  (not (string.eq selfhost-lint-typed-error "")))
                (compiler_driver_core.compiler-driver-emit-checked-diagnostics!
                  (& (deref diag))
                  (tc.tc-job-state-error-budget job-state)))
              must-use)])]
      (tc.tc-unused-unsafe-tracking-clear! unused-unsafe)
      (tc.tc-job-state-retire-owned-storage! job-state)
      findings)))

;: A package production check that cannot load the source reports its first
;: load diagnostic, as `check` reports an entry import that does not resolve
;: in the normal dependency view.
(define (selfhost-lint-load-error
  [context : (& SelfhostLintCheckContext)]
  [cfgs : sym_i64_env.SymI64Env]
  [diagnostics : (& cdiag.CompilerDiagnosticList)]) : String
  (match context
    [(FileContext) (return "")]
    [(PackageContext _ _ _ _ production-source?)
      (unless production-source? (return ""))])
  (when (parser.compiler-cfg-enabled? cfgs (ci.intern "test")) (return ""))
  (for [index
    (iterator.range 0 (cdiag.compiler-diagnostic-list-count diagnostics))]
    (let
      [diag : cdiag.CompilerDiagnostic
        (cdiag.compiler-diagnostic-list-get diagnostics index)]
      (when
        (string.is-string-prefix-at
          (& (cdiag.compiler-diagnostic-code-or-empty (& diag)))
          "E03"
          0)
        (return (cdiag.compiler-diagnostic-render-tool-source (& diag))))))
  "")

(define (selfhost-lint-extra-tli-error
  [diagnostics : (& cdiag.CompilerDiagnosticList)]) : String
  (when
    (compiler_load.compiler-load-invocation-extra-tli-candidates?)
    (for [index
      (iterator.range 0 (cdiag.compiler-diagnostic-list-count diagnostics))]
      (let
        [diag : cdiag.CompilerDiagnostic
          (cdiag.compiler-diagnostic-list-get diagnostics index)]
        [message (& diag.message)]
        (when
          (or
            (string.is-string-prefix-at
              message
              (& compiler_load.compiler-load-tli-hydration-error-prefix)
              0)
            (string.is-string-prefix-at message "typecheck: prebuilt macro " 0)
            (string.is-string-prefix-at message "extra tli: " 0))
          (return (cdiag.compiler-diagnostic-render-tool-source (& diag)))))))
  "")

(define (selfhost-lint-findings-without-unused-unsafe
  [items : lint_core.LintFindings]) : lint_core.LintFindings
  (let
    [out (lint_core.lint-findings-empty)]
    (for [i (iterator.range 0 items.len)]
      (let
        [f (lint_core.lint-findings-ref (& items) i)]
        (unless
          (string.eq f.rule-id (lint_core.lint-rule-unused-unsafe-id))
          (set! out (lint_core.lint-findings-add f out)))))
    out))

;; A file with `test` declarations is typed as its tests are built, with
;; `test` enabled.
(define (selfhost-lint-program-has-tests?
  [program : (& program ast.AstProgram)]) : bool
  (match program
    [(Program decls-box)
      (let
        [decls : (& program ast.AstDeclList) (& (deref decls-box))]
        (for [index (iterator.range 0 (ast.ast-decl-list-len decls))]
          (match (ast.ast-decl-list-ref-borrowed decls index)
            [(Test _ _ _ _) (return true)]
            [_ unit]))
        false)]))

;; `selfhost-lint-source-cfg-test-shift` bits: enabling `test` changes some cfg
;; predicate; it drops a branch the production parse selects.
(define selfhost-lint-cfg-shift-changed : i64
  1)
(define selfhost-lint-cfg-shift-production-only : i64
  2)

;: The shift bits of one `(cfg pred then [else])` form, or 0 for any other form.
(define (selfhost-lint-cfg-form-shift
  [form : reader.SpannedSexpr]
  [size : i64]
  [production : sym_i64_env.SymI64Env]
  [tested : sym_i64_env.SymI64Env]) : i64
  (when
    (or (= size 3) (= size 4))
    (match (reader.spanned-sexpr-view form)
      [(List (slice (Sym head _) pred & _) _)
        (when
          (and
            (=
              (ci.intern-syntax-id-value head)
              (cbi.compiler-builtin-ctfe "cfg"))
            (not
              (and
                (= size 4)
                (parser.compiler-cfg-predicate-union? production pred))))
          (match (parser.compiler-cfg-eval production pred)
            [(Ok before)
              (match (parser.compiler-cfg-eval tested pred)
                [(Ok after)
                  (return
                    (cond
                      [(= before after) 0]
                      ;; The production branch is the `then` (true before) or,
                      ;; with an `else`, either branch.
                      [(or before (= size 4))
                        (bit-or
                          selfhost-lint-cfg-shift-changed
                          selfhost-lint-cfg-shift-production-only)]
                      [else selfhost-lint-cfg-shift-changed]))]
                [_ unit])]
            [_ unit]))]
      [_ unit]))
  0)

(define (selfhost-lint-cfg-test-shift
  [form : reader.SpannedSexpr]
  [production : sym_i64_env.SymI64Env]
  [tested : sym_i64_env.SymI64Env]) : i64
  (match form
    [(or (List start size _) (BracketList start size _))
      (let
        [shift : i64 (selfhost-lint-cfg-form-shift form size production tested)]
        (for [i (iterator.range 0 size)]
          (set!
            shift
            (bit-or
              shift
              (selfhost-lint-cfg-test-shift
                (reader.sp-node-get (+ start i))
                production
                tested))))
        shift)]
    [_ 0]))

;: How enabling `test` on top of `cfgs` changes what `source` parses to, as
;: the parser evaluates its cfg predicates. A source that does not read is
;: treated as changed both ways.
(define (selfhost-lint-source-cfg-test-shift
  [source : (& str)]
  [cfgs : sym_i64_env.SymI64Env]
  [typed-cfgs : sym_i64_env.SymI64Env]) : i64
  (unless (string.contains source "cfg") (return 0))
  (let
    [production (parser.parse-ast-program-dispatch-with-cfg cfgs)]
    [tested (parser.parse-ast-program-dispatch-with-cfg typed-cfgs)]
    [shift : i64 0]
    (match (parser.compiler-parse-spanned-result-with-cfg source cfgs)
      [(Ok toks)
        (let
          [cur : (__tl_dyn-array i64) (__tl_make-array i64 1)]
          (set! (array-ref cur 0) 0)
          (while (!= (reader.peek-spanned-tag (& toks) (& cur)) (token.tag-end))
            (let
              [mark (reader.sp-node-pool-len)]
              (match (reader.form-spanned-result (& toks) (&mut cur))
                [(Ok form)
                  (set!
                    shift
                    (bit-or
                      shift
                      (selfhost-lint-cfg-test-shift form production tested)))]
                [(Err _)
                  (reader.sp-node-pool-truncate! mark)
                  (set!
                    shift
                    (bit-or
                      selfhost-lint-cfg-shift-changed
                      selfhost-lint-cfg-shift-production-only))
                  (break)])
              (reader.sp-node-pool-truncate! mark))))]
      [_
        (set!
          shift
          (bit-or
            selfhost-lint-cfg-shift-changed
            selfhost-lint-cfg-shift-production-only))])
    shift))

;: Whether the package has a test-only dependency active for this target, so
;: its normal view resolves fewer imports than the test view.
(define (selfhost-lint-context-test-only-deps?
  [context : (& SelfhostLintCheckContext)]) : bool
  (match context
    [(FileContext) false]
    [(PackageContext _ normal-deps test-deps _ _)
      (<
        (compiler_load.compiler-pkg-deps-count normal-deps)
        (compiler_load.compiler-pkg-deps-count test-deps))]))

;; The checked semantic collectors observe the check; their parse must carry
;; the observed request's parse state.
(define (selfhost-lint-observed?
  [policy : (& lint_policy.LintPolicyResolution)]) : bool
  (or
    (lint_policy.lint-policy-rule-enabled? policy "unused-must-use-value")
    (lint_policy.lint-policy-rule-enabled? policy "manual-result-propagation")
    (lint_policy.lint-policy-rule-enabled? policy "covered-match-arm")
    (lint_policy.lint-policy-rule-enabled? policy "redundant-reborrow")))

;; Sources whose one check reparsed the text (`test` cfg selection can change
;; a parse made with the lint cfgs); every other check reuses lint's parse.
(define selfhost-lint-check-reparse-count : i64
  0)
(define selfhost-lint-parse-count : i64
  0)
(define selfhost-lint-check-count : i64
  0)

;: The findings of one phase's check of `source` under `cfgs`. An active
;: baseline with a must-use finding to key gets whole-file facts from a second
;: check of the text under `phase-cfgs`; its interns restart from the session
;: floor.
(define (selfhost-lint-phase-findings
  [path : (& str)]
  [source : (& str)]
  [entry : compiler_check_core.CompilerCheckEntry]
  [stdlib-roots : (& lint_svec.Vec)]
  [context : (& SelfhostLintCheckContext)]
  [cfgs : sym_i64_env.SymI64Env]
  [phase-cfgs : sym_i64_env.SymI64Env]
  [track-unsafe? : bool]
  [track-must-use? : bool]
  [baseline-file : i64]
  [propagation : lint_manual_result.ManualResultScan]
  [coverage : lint_match_coverage.CoverageScan]
  [reborrow : lint_reborrow.ReborrowScan]) : lint_core.LintFindings
  (+= selfhost-lint-check-count 1)
  (let
    [findings : lint_core.LintFindings
      (selfhost-lint-typed-findings-for-baseline
        path
        source
        entry
        stdlib-roots
        context
        cfgs
        track-unsafe?
        track-must-use?
        baseline-file
        false
        propagation
        coverage
        reborrow)]
    (when
      (and
        (!= baseline-file 0)
        (selfhost-lint-has-must-use-finding? (& findings)))
      (let
        [cfg-snapshot : cfg_core.CompilerCfgSnapshot
          (cfg_core.compiler-cfg-snapshot-from-env phase-cfgs)]
        [verified-stdlib-roots : lint_svec.Vec
          (compiler_load.compiler-load-session-stdlib-roots-snapshot)]
        (compiler_check_core.compiler-check-reset-interns!)
        (cbi.compiler-builtin-initialize-for-parse!)
        (compiler_load.compiler-load-session-restore-stdlib-roots!
          (& verified-stdlib-roots))
        (+= selfhost-lint-check-count 1)
        (let
          [_identities : lint_core.LintFindings
            (selfhost-lint-typed-findings-for-baseline
              path
              source
              (compiler_check_core.CompilerCheckEntry.Text (string.copy source))
              stdlib-roots
              context
              (cfg_core.compiler-cfg-snapshot-to-env (& cfg-snapshot))
              false
              true
              baseline-file
              true
              (lint_manual_result.manual-result-scan-disabled)
              (lint_match_coverage.coverage-scan-disabled)
              (lint_reborrow.reborrow-scan-disabled))]
          unit)))
    findings))

;: `production` followed by the new findings of the test-phase check: the
;: text parsed with `test` enabled, prepared as its tests are built, with
;: imports in the test-validation view. The production check tracks no
;: unsafe, so its only error is a load or extra-tli one, which stays the
;: reported error; otherwise the test phase decides, as when it ran alone. A
;: production check skipped under a baseline stays reported as skipped.
(define (selfhost-lint-with-test-phase
  [production : lint_core.LintFindings]
  [path : (& str)]
  [source : (& str)]
  [stdlib-roots : (& lint_svec.Vec)]
  [context : (& SelfhostLintCheckContext)]
  [cfgs : sym_i64_env.SymI64Env]
  [track-unsafe? : bool]
  [track-must-use? : bool]
  [baseline-file : i64]
  [propagation : lint_manual_result.ManualResultScan]
  [coverage : lint_match_coverage.CoverageScan]
  [reborrow : lint_reborrow.ReborrowScan]) : lint_core.LintFindings
  (let
    [production-error : String (string.copy (& selfhost-lint-typed-error))]
    [production-skipped : bool selfhost-lint-semantic-skipped]
    [tested : lint_core.LintFindings
      (begin
        (+= selfhost-lint-check-reparse-count 1)
        (selfhost-lint-phase-findings
          path
          source
          (compiler_check_core.CompilerCheckEntry.Text (string.copy source))
          stdlib-roots
          context
          cfgs
          cfgs
          track-unsafe?
          track-must-use?
          baseline-file
          propagation
          coverage
          reborrow))]
    (unless
      (string.eq (& production-error) "")
      (set! selfhost-lint-typed-error production-error))
    ;; A baseline never silently drops a production check that failed.
    (when production-skipped (set! selfhost-lint-semantic-skipped true))
    (selfhost-lint-findings-append-new production tested)))

;: Whether one of the first `count` findings of `items` has the rule and span
;: of `finding`.
(define (selfhost-lint-findings-contain?
  [items : (& items lint_core.LintFindings)]
  [count : i64]
  [finding : (& lint_core.LintFinding)]) : bool
  (for [index (iterator.range 0 count)]
    (let
      [item (& (array-ref items.slots index))]
      (when
        (and
          (string.eq (& item.rule-id) (& finding.rule-id))
          (= item.span.start-line finding.span.start-line)
          (= item.span.start-col finding.span.start-col)
          (= item.span.end-line finding.span.end-line)
          (= item.span.end-col finding.span.end-col))
        (return true))))
  false)

;: `first` followed by the findings of `second` that `first` does not report.
;: Both are one source's findings, so a rule and span name one site; repeats
;: within `second` are its own and stay.
(define (selfhost-lint-findings-append-new
  [first : lint_core.LintFindings]
  [second : lint_core.LintFindings]) : lint_core.LintFindings
  (let
    [first-count : i64 first.len]
    [out : lint_core.LintFindings first]
    (for [index (iterator.range 0 second.len)]
      (let
        [finding : lint_core.LintFinding
          (lint_core.lint-findings-ref (& second) index)]
        (unless
          (selfhost-lint-findings-contain? (& out) first-count (& finding))
          (set! out (lint_core.lint-findings-add finding out)))))
    out))

;; The syntax findings of one parse and the scans of the semantic rules
;; the policy enables, read before a check mutates that parse. The
;; `unused-unsafe` blocks the syntax classifier cannot decide (`unknown-unsafe`)
;; are left to a check that tracks them.
(defstruct SelfhostLintSyntax
  (findings lint_core.LintFindings)
  (unknown-unsafe i64)
  (propagation lint_manual_result.ManualResultScan)
  (coverage lint_match_coverage.CoverageScan)
  (reborrow lint_reborrow.ReborrowScan))

;: No syntax findings and no scans.
(define (selfhost-lint-syntax-none) : SelfhostLintSyntax
  (SelfhostLintSyntax
    (lint_core.lint-findings-empty)
    0
    (lint_manual_result.manual-result-scan-disabled)
    (lint_match_coverage.coverage-scan-disabled)
    (lint_reborrow.reborrow-scan-disabled)))

(define (selfhost-lint-program-syntax
  [path : (& str)]
  [source : (& str)]
  [program : (& ast.AstProgram)]
  [stdlib-roots : (& lint_svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]
  [policy : (& lint_policy.LintPolicyResolution)]) : SelfhostLintSyntax
  (if (lint_policy.lint-policy-rule-enabled? policy "unused-unsafe")
    (selfhost-lint-unsafe-surface-prepare! path program stdlib-roots cfgs)
    (lint_core.lint-unused-unsafe-classifier-reset!))
  (let
    ;; Each scan is empty and allocation-free when its rule is off.
    [propagation : lint_manual_result.ManualResultScan
      (if (lint_policy.lint-policy-rule-enabled?
        policy
        "manual-result-propagation")
        (lint_manual_result.manual-result-scan-program source program)
        (lint_manual_result.manual-result-scan-disabled))]
    [coverage : lint_match_coverage.CoverageScan
      (if (lint_policy.lint-policy-rule-enabled? policy "covered-match-arm")
        (lint_match_coverage.coverage-scan-program program)
        (lint_match_coverage.coverage-scan-disabled))]
    [reborrow : lint_reborrow.ReborrowScan
      (if (lint_policy.lint-policy-rule-enabled? policy "redundant-reborrow")
        (lint_reborrow.reborrow-scan-program source program)
        (lint_reborrow.reborrow-scan-disabled))]
    [ordinary : lint_core.LintFindings
      (selfhost-lint-program-findings-with-policy
        path
        (string.copy source)
        program
        stdlib-roots
        cfgs
        policy)]
    [unknown-count : i64
      (lint_core.lint-unused-unsafe-classifier-unknown-count)]
    (+=
      selfhost-lint-unused-unsafe-surface-required-count
      (lint_core.lint-unused-unsafe-classifier-required-count))
    (+=
      selfhost-lint-unused-unsafe-surface-unused-count
      (lint_core.lint-unused-unsafe-classifier-unused-count))
    (+= selfhost-lint-unused-unsafe-surface-unknown-count unknown-count)
    (when
      (> unknown-count 0)
      (+= selfhost-lint-unused-unsafe-fallback-file-count 1))
    (SelfhostLintSyntax
      (if (> unknown-count 0)
        (selfhost-lint-findings-without-unused-unsafe ordinary)
        ordinary)
      unknown-count
      propagation
      coverage
      reborrow)))

;; Syntax findings come from lint's one pre-expansion parse; the checked
;; findings from one production check that loads that same parse, plus one
;; test-phase check when the source has inline tests.
(define (selfhost-lint-program-and-typed-findings-for-baseline
  [path : (& str)]
  [source : String]
  [program : ast.AstProgram]
  [stdlib-roots : (& lint_svec.Vec)]
  [context : (& SelfhostLintCheckContext)]
  [cfgs : sym_i64_env.SymI64Env]
  [parse-state : (& parser.CompilerParseState)]
  [policy : (& lint_policy.LintPolicyResolution)]
  [baseline-file : i64]) : lint_core.LintFindings
  (set! selfhost-lint-typed-error "")
  (set! selfhost-lint-semantic-skipped false)
  (let
    [syntax : SelfhostLintSyntax
      (selfhost-lint-program-syntax
        path
        (& source)
        (& program)
        stdlib-roots
        cfgs
        policy)]
    [unknown-count : i64 syntax.unknown-unsafe]
    [propagation : lint_manual_result.ManualResultScan syntax.propagation]
    [coverage : lint_match_coverage.CoverageScan syntax.coverage]
    [reborrow : lint_reborrow.ReborrowScan syntax.reborrow]
    [tests? : bool (selfhost-lint-program-has-tests? (& program))]
    [typed-cfgs : sym_i64_env.SymI64Env
      (if tests?
        (parser.compiler-cfg-enable cfgs "test")
        cfgs)]
    [observed? : bool (selfhost-lint-observed? policy)]
    [typed
      : lint_core.LintFindings
      ;; Validate every baseline input before publication, including policies
      ;; which disable both semantic collectors.
      (if (or observed? (> unknown-count 0) (!= baseline-file 0))
        (let
          [production-cfgs : sym_i64_env.SymI64Env
            (if observed?
              (parser.compiler-parse-state-cfgs parse-state cfgs)
              cfgs)]
          ;; Only production source gets a production check beside its tests;
          ;; a package source only test material reaches is test material.
          [production-source? : bool
            (match context
              [(FileContext) true]
              [(PackageContext _ _ _ _ production-source?) production-source?])]
          [cfg-shift : i64
            (if tests?
              (selfhost-lint-source-cfg-test-shift (& source) cfgs typed-cfgs)
              0)]
          (cond
            ;; The production check, as `check` checks the entry: lint's own
            ;; parse without `test`, in the normal dependency view.
            [(not tests?)
              (selfhost-lint-phase-findings
                path
                (& source)
                (compiler_check_core.CompilerCheckEntry.Parsed program)
                stdlib-roots
                context
                production-cfgs
                cfgs
                (> unknown-count 0)
                observed?
                baseline-file
                propagation
                coverage
                reborrow)]
            ;; The test phase sees every declaration but code that `test`
            ;; deselects; without any and with one dependency view, or for test
            ;; material, it is the only check.
            [(not
                (and
                  production-source?
                  (or
                    (selfhost-lint-context-test-only-deps? context)
                    (!=
                      (bit-and
                        cfg-shift
                        selfhost-lint-cfg-shift-production-only)
                      0))))
              (let
                ;; When enabling `test` changes a cfg predicate, that check
                ;; parses the text with its own cfgs.
                [reparse? : bool
                  (!= (bit-and cfg-shift selfhost-lint-cfg-shift-changed) 0)]
                (when reparse? (+= selfhost-lint-check-reparse-count 1))
                (selfhost-lint-phase-findings
                  path
                  (& source)
                  (if reparse?
                    (compiler_check_core.CompilerCheckEntry.Text
                      (string.copy (& source)))
                    (compiler_check_core.CompilerCheckEntry.Parsed program))
                  stdlib-roots
                  context
                  (if (and observed? (not reparse?))
                    (parser.compiler-parse-state-cfgs parse-state typed-cfgs)
                    typed-cfgs)
                  typed-cfgs
                  (> unknown-count 0)
                  observed?
                  baseline-file
                  propagation
                  coverage
                  reborrow))]
            ;; `test`-deselected code or a production import the test view
            ;; would hide: the production check, then the test phase. The source-position
            ;; collectors and unused-unsafe run in the test phase, as before.
            [else
              (selfhost-lint-with-test-phase
                (selfhost-lint-phase-findings
                  path
                  (& source)
                  (compiler_check_core.CompilerCheckEntry.Parsed program)
                  stdlib-roots
                  context
                  production-cfgs
                  cfgs
                  false
                  observed?
                  baseline-file
                  (lint_manual_result.manual-result-scan-disabled)
                  (lint_match_coverage.coverage-scan-disabled)
                  (lint_reborrow.reborrow-scan-disabled))
                path
                (& source)
                stdlib-roots
                context
                typed-cfgs
                (> unknown-count 0)
                observed?
                baseline-file
                propagation
                coverage
                reborrow)]))
        (lint_core.lint-findings-empty))]
    (lint_core.lint-unused-unsafe-classifier-disable!)
    (selfhost-lint-findings-append syntax.findings typed)))

(defenum SelfhostLintSourceFindings
  (:must-use)
  (Ok lint_core.LintFindings)
  (Err (Box cdiag.CompilerDiagnostic)))

;; Parse `source` once into the reset session pools, with the parse state an
;; observed check reuses, and lint it. Only owned findings leave: the caller
;; retires the pools, interns and caches after rendering.
(define (selfhost-lint-source-findings
  [path : (& str)]
  [source : String]
  [stdlib-roots : (& lint_svec.Vec)]
  [context : (& SelfhostLintCheckContext)]
  [cfgs : sym_i64_env.SymI64Env]
  [policy : (& lint_policy.LintPolicyResolution)]
  [baseline-file : i64]) : SelfhostLintSourceFindings
  (let
    [parse-state : parser.CompilerParseState (parser.compiler-parse-state-new)]
    [surface-parse : bool selfhost-lint-file-surface-parse]
    (compiler_check_core.compiler-check-reset-pools!)
    (+= selfhost-lint-parse-count 1)
    (set! selfhost-lint-file-surface-parse true)
    (let
      [result : SelfhostLintSourceFindings
        (match (parser.parse-ast-source-diagnostic-with-cfg
          (string.copy path)
          (& source)
          (if (selfhost-lint-observed? policy)
            (parser.compiler-parse-state-cfgs (& parse-state) cfgs)
            cfgs))
          [(Ok program)
            (Ok
              (selfhost-lint-program-and-typed-findings-for-baseline
                path
                source
                program
                stdlib-roots
                context
                cfgs
                (& parse-state)
                policy
                baseline-file))]
          [(Err diag) (Err diag)])]
      (parser.compiler-parse-origin-reset!
        (parser.compiler-parse-array-data-addr parse-state.semantic-origins))
      (set! selfhost-lint-file-surface-parse surface-parse)
      result)))

;: Seed a one-source `collector` with the syntax findings of its source, and
;: collect the semantic rules `syntax` scanned that source for.
(define (selfhost-lint-collector-add-syntax!
  [collector : (&mut SelfhostLintMustUseCollector)]
  [syntax : SelfhostLintSyntax]) : unit
  (set! (array-ref collector.batch 0).syntax-count syntax.findings.len)
  (set! (array-ref collector.batch 0).findings syntax.findings)
  (set! (array-ref collector.batch 0).propagation syntax.propagation)
  (set! (array-ref collector.batch 0).coverage syntax.coverage)
  (set! (array-ref collector.batch 0).reborrow syntax.reborrow))

;: Whether `collector` collects a scanned semantic rule, so its check is
;: observed even when must-use is off.
(define (selfhost-lint-collector-scanning?
  [collector : (& SelfhostLintMustUseCollector)]) : bool
  (or
    (array-ref collector.batch 0).propagation.enabled
    (array-ref collector.batch 0).coverage.enabled
    (array-ref collector.batch 0).reborrow.enabled))

;: The syntax lint of `source` from a parse-only pass into the reset session
;: pools, for a source `check` lints beside its check. A source that does not
;: parse has none; `unused-unsafe` blocks the classifier cannot decide stay
;: unreported.
(define (selfhost-lint-source-syntax
  [path : (& str)]
  [source : (& str)]
  [stdlib-roots : (& lint_svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]
  [policy : (& lint_policy.LintPolicyResolution)]) : SelfhostLintSyntax
  (selfhost-lint-unsafe-surface-cache-reset!)
  (compiler_check_core.compiler-check-reset-pools!)
  (+= selfhost-lint-parse-count 1)
  (let
    [syntax : SelfhostLintSyntax
      (match (parser.parse-ast-source-diagnostic-with-cfg
        (string.copy path)
        source
        cfgs)
        [(Ok program)
          (selfhost-lint-program-syntax
            path
            source
            (& program)
            stdlib-roots
            cfgs
            policy)]
        [(Err _) (selfhost-lint-syntax-none)])]
    (lint_core.lint-unused-unsafe-classifier-disable!)
    (selfhost-lint-unsafe-surface-cache-release!)
    syntax))

(define (selfhost-lint-source-with-roots-and-all-options-with-cfg
  [path : (& str)]
  [source : String]
  [stdlib-roots : (& lint_svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]
  [deprecated-string-concat : bool]
  [redundant-function-name : bool]
  [redundant-begin : bool]
  [prefer-dotted-field : bool]
  [name-case : bool]) : lint_core.LintFindings
  (selfhost-lint-source-with-roots-and-cfg-and-policy
    path
    source
    stdlib-roots
    cfgs
    (&
      (selfhost-lint-compatibility-policy
        deprecated-string-concat
        redundant-function-name
        redundant-begin
        prefer-dotted-field
        name-case))))

;: Source-mode lint collection under a resolved policy: only the collectors
;: `policy` enables run, and `unused-unsafe` is gated as `typelisp lint` gates it.
(define (selfhost-lint-source-with-roots-and-cfg-and-policy
  [path : (& str)]
  [source : String]
  [stdlib-roots : (& lint_svec.Vec)]
  [cfgs : sym_i64_env.SymI64Env]
  [policy : (& lint_policy.LintPolicyResolution)]) : lint_core.LintFindings
  ;; LSP/source-mode callers commonly run in a destroyable request arena.
  ;; Never let a prior request's compact cache survive into the next one;
  ;; explicit file/package batches reset once in their outer batch arena.
  (set! selfhost-lint-typed-error "")
  (set! selfhost-lint-semantic-skipped false)
  (selfhost-lint-unsafe-surface-cache-reset!)
  (lint_core.lint-unused-unsafe-classifier-reset!)
  ;; The parse lands in the reset session pools that its check then loads.
  (compiler_check_core.compiler-check-reset-pools!)
  (let
    [findings : lint_core.LintFindings
      (match (parser.parse-ast-source-diagnostic-with-cfg
        (string.copy path)
        (& source)
        cfgs)
        [(Ok program)
          (let
            [ordinary : lint_core.LintFindings
              (selfhost-lint-program-findings-with-policy
                path
                (string.copy (& source))
                (& program)
                stdlib-roots
                cfgs
                policy)]
            (if (lint_policy.lint-policy-rule-enabled? policy "unused-unsafe")
              (if (lint_core.lint-program-has-unused-unsafe-candidate?
                (& program))
                (begin
                  (+= selfhost-lint-unused-unsafe-fallback-file-count 1)
                  (selfhost-lint-findings-append
                    ordinary
                    (selfhost-lint-typed-findings-for-baseline
                      path
                      (& source)
                      (compiler_check_core.CompilerCheckEntry.Parsed program)
                      stdlib-roots
                      (& (FileContext))
                      cfgs
                      true
                      false
                      0
                      false
                      (lint_manual_result.manual-result-scan-disabled)
                      (lint_match_coverage.coverage-scan-disabled)
                      (lint_reborrow.reborrow-scan-disabled))))
                ordinary)
              ordinary))]
        [(Err _) (lint_core.lint-findings-empty)])]
    ;; Preserve diagnostic counters, but leave no cache pointer into the
    ;; caller's request arena after returning its findings.
    (selfhost-lint-unsafe-surface-cache-release!)
    findings))

;; Package-level dead-code linting records top-level declarations as graph nodes.
;; Library packages expose every top-level declaration as API roots. Binary
;; packages report declarations unreachable from entry/test/generated roots.
(defstruct SelfhostLintDeadDecl
  (path String)
  (name String)
  (key String)
  (span ast.AstSourceSpan)
  (refs lint_svec.Vec)
  (root bool)
  (reportable bool))

(defstruct SelfhostLintDeadDecls
  (slots (__tl_dyn-array SelfhostLintDeadDecl))
  (len i64)
  (indexed bool)
  (by-key lint_str_i64_map.Map)
  (by-name lint_str_i64_map.Map)
  (by-path lint_str_i64_map.Map)
  (next-same-name (__tl_dyn-array i64))
  (next-same-path (__tl_dyn-array i64)))

(define (selfhost-lint-str-map-get-or
  [map : (& lint_str_i64_map.Map)]
  [key : (& str)]
  [fallback : i64]) : i64
  (lint_str_i64_map.lookup-value-or
    (lint_str_i64_map.get-borrowed map key)
    fallback))

(define (selfhost-lint-dead-decls-from-slots
  [slots : (__tl_dyn-array SelfhostLintDeadDecl)]
  [len : i64]) : SelfhostLintDeadDecls
  (SelfhostLintDeadDecls
    slots
    len
    false
    (lint_str_i64_map.with-capacity 1)
    (lint_str_i64_map.with-capacity 1)
    (lint_str_i64_map.with-capacity 1)
    (__tl_make-array i64 0)
    (__tl_make-array i64 0)))

(define (selfhost-lint-dead-decls-index [items : SelfhostLintDeadDecls]) : SelfhostLintDeadDecls
  (when items.indexed (return items))
  (let
    [n items.len]
    [cap
      (if (< n 8)
        8
        (* n 2))]
    [bk (lint_str_i64_map.with-capacity cap)]
    [bn (lint_str_i64_map.with-capacity cap)]
    [bp (lint_str_i64_map.with-capacity 32)]
    [nn (__tl_make-array i64 n)]
    [np (__tl_make-array i64 n)]
    [i : i64 n]
    (while (> i 0)
      (-= i 1)
      (let
        [d (& (array-ref items.slots i))]
        (set!
          (array-ref nn i)
          (selfhost-lint-str-map-get-or (& bn) (& d.name) -1))
        (set!
          (array-ref np i)
          (selfhost-lint-str-map-get-or (& bp) (& d.path) -1))
        (lint_str_i64_map.insert-ref! (&mut bk) (string.copy (& d.key)) i)
        (lint_str_i64_map.insert-ref! (&mut bn) (string.copy (& d.name)) i)
        (lint_str_i64_map.insert-ref! (&mut bp) (string.copy (& d.path)) i)))
    (SelfhostLintDeadDecls items.slots n true bk bn bp nn np)))

(define (clone-selfhost-lint-dead-decl [value : (& value SelfhostLintDeadDecl)]) : SelfhostLintDeadDecl
  (SelfhostLintDeadDecl
    (string.copy (& value.path))
    (string.copy (& value.name))
    (string.copy (& value.key))
    (ast.AstSourceSpan
      value.span.start-line
      value.span.start-col
      value.span.end-line
      value.span.end-col)
    (lint_svec.clone-vec (& value.refs))
    value.root
    value.reportable))

(define (clone-selfhost-lint-dead-decls
  [value : (& value SelfhostLintDeadDecls)]) : SelfhostLintDeadDecls
  (let
    [count : i64 value.len]
    [dst : (__tl_dyn-array SelfhostLintDeadDecl)
      (__tl_make-array SelfhostLintDeadDecl count)]
    (for [index (iterator.range 0 count)]
      (set!
        (array-ref dst index)
        (clone-selfhost-lint-dead-decl (& (array-ref value.slots index)))))
    (let
      [out : SelfhostLintDeadDecls
        (selfhost-lint-dead-decls-from-slots dst count)]
      (if value.indexed
        (selfhost-lint-dead-decls-index out)
        out))))

(defstruct SelfhostLintDeadSourceSet
  (sources lint_svec.Vec)
  (root-sources lint_svec.Vec)
  (reportable-sources lint_svec.Vec)
  (explicit-roots lint_svec.Vec))

(defenum ResultSelfhostLintSource
  (:must-use)
  (Ok String)
  (Err (Box cdiag.CompilerDiagnostic)))

(define (selfhost-lint-read-source [path : (& str)]) : ResultSelfhostLintSource
  (match (io.try-read-file path)
    [(OkIoBytes contents) (Ok (byte_buf.to-string contents))]
    [(ErrIoBytes error)
      (unless (events.machine?) (cli_option.cli-tool-panic-read error))
      (Err
        (box
          (cdiag.compiler-diagnostic-tool
            (ToolRead)
            (cdiag.compiler-diagnostic-simple
              (string.copy path)
              0
              0
              (io.error-message error)))))]))

(define (selfhost-lint-report-source-error
  [diag : (& cdiag.CompilerDiagnostic)]) : i64
  (if (events.machine?)
    (compiler_driver_core.compiler-driver-emit-diagnostic! diag)
    (io.print-error (cdiag.compiler-diagnostic-render-tool-source diag)))
  (match (cdiag.compiler-diagnostic-code diag)
    [(CompilerDiagnosticSomeString code)
      (if (string.eq code (cdiag.compiler-diagnostic-tool-code (ToolRead)).code)
        134
        1)]
    [(CompilerDiagnosticNoString) 1]))

(defenum ResultSelfhostLintDeadSourceList
  (:must-use)
  (Ok lint_svec.Vec)
  (Err (Box cdiag.CompilerDiagnostic)))

(defstruct SelfhostLintFileScan
  (eligible bool)
  (mod-name String)
  (targets lint_svec.Vec))

(defenum ResultSelfhostLintDeadImportList
  (:must-use)
  (Ok lint_svec.Vec)
  (Err (Box cdiag.CompilerDiagnostic)))

(defenum ResultSelfhostLintFileScan
  (:must-use)
  (Ok SelfhostLintFileScan)
  (Err (Box cdiag.CompilerDiagnostic)))

(define (clone-result-selfhost-lint-file-scan
  [value : (& value ResultSelfhostLintFileScan)]) : ResultSelfhostLintFileScan
  (match value
    [(Ok s)
      (Ok
        (SelfhostLintFileScan
          s.eligible
          (string.copy (& s.mod-name))
          (lint_svec.clone-vec (& s.targets))))]
    [(Err diag) (Err (box (cdiag.clone-compiler-diagnostic (& (deref diag)))))]))

(defenum ResultSelfhostLintDeadSources
  (:must-use)
  (Ok SelfhostLintDeadSourceSet)
  (Err (Box cdiag.CompilerDiagnostic)))

(defstruct SelfhostLintDeadScan
  (forbid bool)
  (decls SelfhostLintDeadDecls)
  (roots lint_svec.Vec))

(define (clone-selfhost-lint-dead-scan [value : (& value SelfhostLintDeadScan)]) : SelfhostLintDeadScan
  (SelfhostLintDeadScan
    value.forbid
    (clone-selfhost-lint-dead-decls (& value.decls))
    (lint_svec.clone-vec (& value.roots))))

(define selfhost-lint-dead-import-aliases : sym_i64_env.SymI64Env
  (sym_i64_env.sym-i64-empty))

(define (selfhost-lint-package-dead-cfgs
  [invocation : (& SelfhostLintInvocation)]) : sym_i64_env.SymI64Env
  (parser.compiler-cfg-union
    (parser.compiler-cfg-union
      (parser.compiler-cfg-enable
        (parser.compiler-cfg-enable
          (parser.compiler-cfg-enable
            (selfhost-lint-language-cfgs invocation)
            "test")
          "embedded-stdlib-tlci")
        "compiler-build-identity")
      "compile-profile")
    "compile-profile-summary"))

(define (selfhost-lint-dead-decls-count
  [items : (& items SelfhostLintDeadDecls)]) : i64
  items.len)

(define (selfhost-lint-dead-decls-with-capacity [capacity : i64]) : SelfhostLintDeadDecls
  (selfhost-lint-dead-decls-from-slots
    (__tl_make-array
      SelfhostLintDeadDecl
      (if (< capacity 1)
        1
        capacity))
    0))

(define (selfhost-lint-dead-decls-empty) : SelfhostLintDeadDecls
  (selfhost-lint-dead-decls-with-capacity 8))

(define (selfhost-lint-dead-decls-add
  [decl : SelfhostLintDeadDecl]
  [items : SelfhostLintDeadDecls]) : SelfhostLintDeadDecls
  (let
    [cap (array-length items.slots)]
    (when
      (>= items.len cap)
      (let
        [big
          (__tl_make-array
            SelfhostLintDeadDecl
            (if (< cap 1)
              1
              (* cap 2)))]
        (for [i (iterator.range 0 items.len)]
          (set!
            (array-ref big i)
            (owned_view.compiler-owned-element-view items.slots i)))
        (set! items.slots big)))
    (set! (array-ref items.slots items.len) decl)
    (set! items.len (+ items.len 1))
    (set! items.indexed false)
    items))

(define (selfhost-lint-dead-decls-ref
  [items : (& items SelfhostLintDeadDecls)]
  [index : i64]) : SelfhostLintDeadDecl
  (owned_view.compiler-owned-element-view items.slots index))

(define (selfhost-lint-dead-root-add [roots : lint_svec.Vec] [name : String]) : lint_svec.Vec
  (unless
    (lint_svec.contains? (& roots) (& name))
    (lint_svec.push-ref! (&mut roots) name))
  roots)

(define (selfhost-lint-dead-scan-empty [forb : bool]) : SelfhostLintDeadScan
  (SelfhostLintDeadScan forb (selfhost-lint-dead-decls-empty) (lint_svec.new)))

(define (selfhost-lint-dead-scan-add-decl
  [scan : SelfhostLintDeadScan]
  [decl : SelfhostLintDeadDecl]) : SelfhostLintDeadScan
  (set! scan.decls (selfhost-lint-dead-decls-add decl scan.decls))
  scan)

(define (selfhost-lint-dead-scan-add-root
  [scan : SelfhostLintDeadScan]
  [name : String]) : SelfhostLintDeadScan
  (set! scan.roots (selfhost-lint-dead-root-add scan.roots name))
  scan)

(define (selfhost-lint-dead-scan-add-roots
  [scan : SelfhostLintDeadScan]
  [roots : lint_svec.Vec]) : SelfhostLintDeadScan
  (for [i (iterator.range 0 (lint_svec.len (& roots)))]
    (set!
      scan
      (selfhost-lint-dead-scan-add-root scan (lint_svec.get (& roots) i ""))))
  scan)

(define (selfhost-lint-dead-module-key [module : (& str)] [name : (& str)]) : String
  (if (= (string.string-length module) 0)
    (string.copy name)
    (str_cat.str-cat module "/" name)))

(define (selfhost-lint-dead-default-module-from-path [path : (& str)]) : String
  (parser.parse-ast-dotted-import-default-alias
    (& (compiler_load.compiler-load-canonical-module-id-from-path path))))

(define (selfhost-lint-dead-tag-part
  [s : (& str)]
  [prefix : (& str)]
  [second? : bool]) : String
  (let
    [start (string.string-length prefix)]
    [sep (string.index-of-byte s start (cast '\n' : u8))]
    [n (string.string-length s)]
    (cond
      [(< sep start) ""]
      [(not second?) (string.substring s start (- sep start))]
      [(>= (+ sep 1) n) ""]
      [else (string.substring s (+ sep 1) (- n (+ sep 1)))])))

(define (selfhost-lint-dead-qualified-ref [key : String] [fallback : String]) : String
  (str_cat.str-cat "\nselfhost-lint-dead-qualified-ref\n" key "\n" fallback))

(define (selfhost-lint-dead-qualified-ref? [ref : (& ref str)]) : bool
  (string.is-string-prefix-at ref "\nselfhost-lint-dead-qualified-ref\n" 0))

(define (selfhost-lint-dead-qualified-ref-key [ref : (& ref str)]) : String
  (selfhost-lint-dead-tag-part ref "\nselfhost-lint-dead-qualified-ref\n" false))

(define (selfhost-lint-dead-qualified-ref-fallback [ref : (& ref str)]) : String
  (selfhost-lint-dead-tag-part ref "\nselfhost-lint-dead-qualified-ref\n" true))

(define (selfhost-lint-dead-source-root [path : (& path str)] [name : String]) : String
  (str_cat.str-cat
    "\nselfhost-lint-dead-source-root\n"
    (compiler_load.compiler-load-normalize-path path)
    "\n"
    name))

(define (selfhost-lint-dead-source-root? [root : (& root str)]) : bool
  (string.is-string-prefix-at root "\nselfhost-lint-dead-source-root\n" 0))

(define (selfhost-lint-dead-source-root-path [root : (& root str)]) : String
  (selfhost-lint-dead-tag-part root "\nselfhost-lint-dead-source-root\n" false))

(define (selfhost-lint-dead-source-root-name [root : (& root str)]) : String
  (selfhost-lint-dead-tag-part root "\nselfhost-lint-dead-source-root\n" true))

(define (selfhost-lint-dead-local-ref [module : (& str)] [ref : String]) : String
  (if (or
    (selfhost-lint-dead-qualified-ref? ref)
    (= (string.string-length module) 0))
    ref
    (selfhost-lint-dead-qualified-ref
      (selfhost-lint-dead-module-key module (& ref))
      ref)))

(define (selfhost-lint-dead-localize-refs
  [module : (& str)]
  [refs : lint_svec.Vec]) : lint_svec.Vec
  (when (= (string.string-length module) 0) (return refs))
  (let
    [out (lint_svec.new)]
    (for [i (iterator.range 0 (lint_svec.len (& refs)))]
      (set!
        out
        (selfhost-lint-dead-root-add
          out
          (selfhost-lint-dead-local-ref module (lint_svec.get (& refs) i "")))))
    out))

(define (selfhost-lint-dead-ref-add-raw [refs : lint_svec.Vec] [name : String]) : lint_svec.Vec
  (selfhost-lint-dead-root-add refs name))

(define (selfhost-lint-dead-last-dot [name : (& name str)]) : i64
  (let
    [last : i64 -1]
    (for [i (iterator.range 0 (string.string-length name))]
      (when (= (string.string-ref name i) '.') (set! last i)))
    last))

(define (selfhost-lint-dead-ref-add [refs : lint_svec.Vec] [name : String]) : lint_svec.Vec
  (let
    [last-dot : i64 (selfhost-lint-dead-last-dot name)]
    [name-len : i64 (string.string-length name)]
    (if (and (>= last-dot 0) (< (+ last-dot 1) name-len))
      (let
        [member-start : i64 (+ last-dot 1)]
        [member : String
          (string.substring name member-start (- name-len member-start))]
        [import-aliases : sym_i64_env.SymI64Env
          selfhost-lint-dead-import-aliases]
        [target : i64
          (sym_i64_env.sym-i64-lookup-id-or
            import-aliases
            (ci.intern-source-slice name 0 last-dot)
            -1)]
        [module : String
          (if (< target 0)
            (string.substring name 0 last-dot)
            (ci.intern-str target))]
        (selfhost-lint-dead-ref-add-raw
          refs
          (selfhost-lint-dead-qualified-ref
            (selfhost-lint-dead-module-key (& module) (& member))
            member)))
      (selfhost-lint-dead-ref-add-raw refs name))))

(define (selfhost-lint-dead-expr-span [expr-id : i64]) : ast.AstSourceSpan
  (if (< (ast.ast-expr-span-wrapper-inner expr-id) 0)
    (lint_core.lint-no-span)
    (match (ast.ast-expr-view-span expr-id)
      [(Some span) span]
      [(No) (lint_core.lint-no-span)])))

(defstruct SelfhostLintDeadSourceIndex
  (indexed cdiag.CompilerDiagnosticSource)
  (fn-spans lint_str_i64_map.Map)
  (val-spans lint_str_i64_map.Map))

(define (selfhost-lint-dead-source-index-record!
  [map : (&mut lint_str_i64_map.Map)]
  [source : (& str)]
  [start : i64]
  [n : i64]
  [packed : i64]) : unit
  (let
    [end : i64 start]
    (while (and (< end n) (not (selfhost-lint-form-delim? source end)))
      (+= end 1))
    (when
      (> end start)
      (let
        [name : String (string.substring source start (- end start))]
        (unless
          (lint_str_i64_map.contains-borrowed? map (& name))
          (lint_str_i64_map.insert-ref! map name packed))))))

(define (selfhost-lint-dead-source-index-build [source : String]) : SelfhostLintDeadSourceIndex
  (let
    [n : i64 (string.string-length (& source))]
    [fn-spans : lint_str_i64_map.Map (lint_str_i64_map.with-capacity 32)]
    [val-spans : lint_str_i64_map.Map (lint_str_i64_map.with-capacity 32)]
    [line : i64 1]
    [col : i64 1]
    (for [i (iterator.range 0 n)]
      (let
        [c : char (string.string-ref (& source) i)]
        (when
          (= c '(')
          (let
            [packed : i64 (+ (* line 1073741824) col)]
            (cond
              [(string.is-string-prefix-at (& source) "(define (" i)
                (selfhost-lint-dead-source-index-record!
                  (&mut fn-spans)
                  (& source)
                  (+ i 9)
                  n
                  packed)]
              [(and
                  (string.is-string-prefix-at (& source) "(define " i)
                  (< (+ i 8) n)
                  (!= (string.string-ref (& source) (+ i 8)) '('))
                (selfhost-lint-dead-source-index-record!
                  (&mut val-spans)
                  (& source)
                  (+ i 8)
                  n
                  packed)]
              [else unit])))
        (if (source_text.source-text-line-break-end? (& source) i n)
          (begin
            (+= line 1)
            (set! col 1))
          (+= col (source_text.source-text-column-units c false)))))
    (SelfhostLintDeadSourceIndex
      (cdiag.compiler-diagnostic-source-index source)
      fn-spans
      val-spans)))

(define (selfhost-lint-dead-decl-span
  [src-index : (& SelfhostLintDeadSourceIndex)]
  [name : (& str)]
  [body-span : ast.AstSourceSpan]) : ast.AstSourceSpan
  (let
    [fn-hit : i64 (selfhost-lint-str-map-get-or (& src-index.fn-spans) name 0)]
    [packed : i64
      (if (> fn-hit 0)
        fn-hit
        (selfhost-lint-str-map-get-or (& src-index.val-spans) name 0))]
    (if (> packed 0)
      (let
        [line : i64 (/ packed 1073741824)]
        [col : i64 (- packed (* line 1073741824))]
        (ast.ast-source-span line col line (+ col 1)))
      body-span)))

(define (selfhost-lint-dead-names-refs [names : lint_core.LintNames]) : lint_svec.Vec
  (let
    [refs (lint_svec.new)]
    (for [i (iterator.range 0 names.len)]
      (set!
        refs
        (selfhost-lint-dead-ref-add
          refs
          (ci.intern-str (array-ref names.ids i)))))
    refs))

(define (selfhost-lint-dead-decl-refs [decl : (& ast.AstDecl)]) : lint_svec.Vec
  (selfhost-lint-dead-names-refs
    (lint_core.lint-decl-names decl (lint_core.lint-names-empty true))))

(define (selfhost-lint-dead-add-visible-node
  [scan : SelfhostLintDeadScan]
  [path : (& str)]
  [module : (& str)]
  [src-index : (& SelfhostLintDeadSourceIndex)]
  [name : String]
  [span : ast.AstSourceSpan]
  [refs : lint_svec.Vec]
  [root : bool]
  [reportable : bool]) : SelfhostLintDeadScan
  (let
    [with-node
      (selfhost-lint-dead-scan-add-decl
        scan
        (SelfhostLintDeadDecl
          (string.copy path)
          (string.copy (& name))
          (selfhost-lint-dead-module-key module (& name))
          span
          (selfhost-lint-dead-localize-refs module refs)
          false
          reportable))]
    [line (ast.ast-source-span-start-line span)]
    (cond
      [root (selfhost-lint-dead-scan-add-root with-node name)]
      [(and
          (not with-node.forbid)
          (> line 1)
          (selfhost-lint-line-allows?
            (& src-index.indexed.text)
            (selfhost-lint-indexed-line-start (& src-index.indexed) (- line 1))
            (lint_core.lint-rule-dead-code-id)))
        (selfhost-lint-dead-scan-add-root
          with-node
          (selfhost-lint-dead-source-root path name))]
      [else with-node])))

(define (selfhost-lint-dead-scan-decl
  [scan : SelfhostLintDeadScan]
  [path : (& str)]
  [module : (& str)]
  [si : (& SelfhostLintDeadSourceIndex)]
  [decl : (& ast.AstDecl)]
  [vroot : bool]
  [req : bool]) : SelfhostLintDeadScan
  (let
    [rep (and req (not (ast.ast-decl-comptime-only? decl)))]
    [gen
      (lint_core.lint-generated-meta-names
        (ast.ast-decl-generated-meta-ref decl)
        (lint_core.lint-names-empty true))]
    [res
      (match decl
        [(ModuleBody n body)
          (selfhost-lint-dead-scan-decls
            scan
            path
            (ci.intern-str n)
            si
            vroot
            rep
            (& (deref body)))]
        [(or (Module _) (IncludeStr _ _) (IncludeStrComptime _ _)
             (IncludeStrLzss _ _) (IncludeBin _ _))
          scan]
        [(or (Def _ n _ b) (DefFn _ n _ _ b _))
          (let
            [t (ci.intern-str n)]
            (selfhost-lint-dead-add-visible-node
              scan
              path
              module
              si
              (string.copy (& t))
              (selfhost-lint-dead-decl-span
                si
                (& t)
                (selfhost-lint-dead-expr-span b))
              (selfhost-lint-dead-decl-refs decl)
              vroot
              rep))]
        [(DefMacro _ n _ _ b)
          (selfhost-lint-dead-add-visible-node
            scan
            path
            module
            si
            (ci.intern-str n)
            (selfhost-lint-dead-expr-span b)
            (selfhost-lint-dead-decl-refs decl)
            vroot
            rep)]
        [(or (Extern _ n _ _ _) (DefEnum _ n _ _) (DefEnumLifetimes _ n _ _ _)
             (DefStruct _ n _ _ _) (DefStructLifetimes _ n _ _ _ _)
             (DefDispatch _ n _))
          (selfhost-lint-dead-add-visible-node
            scan
            path
            module
            si
            (ci.intern-str n)
            (lint_core.lint-no-span)
            (selfhost-lint-dead-decl-refs decl)
            vroot
            rep)]
        [(or (Import _ _) (Test _ _ _ _))
          (selfhost-lint-dead-scan-add-roots
            scan
            (selfhost-lint-dead-decl-refs decl))]
        [(Unsafe inner)
          (selfhost-lint-dead-scan-decl scan path module si inner vroot rep)])]
    (selfhost-lint-dead-scan-add-roots res (selfhost-lint-dead-names-refs gen))))

(define (selfhost-lint-dead-scan-decls
  [out : SelfhostLintDeadScan]
  [path : (& str)]
  [module : (& str)]
  [si : (& SelfhostLintDeadSourceIndex)]
  [vroot : bool]
  [rep : bool]
  [decls : (& decls ast.AstDeclList)]) : SelfhostLintDeadScan
  (let
    [cur (string.copy module)]
    (for [i (iterator.range 0 (ast.ast-decl-list-len decls))]
      (let
        [d (ast.ast-decl-list-ref-borrowed decls i)]
        (match d
          [(Module n) (set! cur (ci.intern-str n))]
          [(ModuleBody n body)
            (set!
              out
              (selfhost-lint-dead-scan-decls
                out
                path
                (ci.intern-str n)
                si
                vroot
                rep
                body))]
          [_
            (set!
              out
              (selfhost-lint-dead-scan-decl out path (& cur) si d vroot rep))])))
    out))

(define (selfhost-lint-dead-import-aliases-from-decls
  [decls : (& ast.AstDeclList)]
  [aliases : sym_i64_env.SymI64Env]) : sym_i64_env.SymI64Env
  (let
    [count : i64 (ast.ast-decl-list-len decls)]
    [out : sym_i64_env.SymI64Env aliases]
    (for [index (iterator.range 0 count)]
      (match (ast.ast-decl-list-ref-borrowed decls index)
        [(Import _ (Spec (Module) _ (Some target) (Some alias) _))
          (set!
            out
            (sym_i64_env.sym-i64-bind-id
              out
              alias
              (parser.parse-ast-dotted-import-default-alias-id target)))]
        [(ModuleBody _ body-box)
          (set! out (selfhost-lint-dead-import-aliases-from-decls body-box out))]
        [_ unit]))
    out))

(define (selfhost-lint-dead-scan-source-with-cfgs
  [scan : SelfhostLintDeadScan]
  [path : (& str)]
  [source : String]
  [visible-root : bool]
  [reportable : bool]
  [cfgs : sym_i64_env.SymI64Env]) : SelfhostLintDeadScan
  (match (parser.parse-ast-source-diagnostic-with-cfg
    (string.copy path)
    (& source)
    cfgs)
    [(Ok program)
      (match program
        [(Program decls-box)
          (let
            [decls : ast.AstDeclList (deref decls-box)]
            [src-index : SelfhostLintDeadSourceIndex
              (selfhost-lint-dead-source-index-build source)]
            (set!
              selfhost-lint-dead-import-aliases
              (selfhost-lint-dead-import-aliases-from-decls
                (& decls)
                (sym_i64_env.sym-i64-empty)))
            (selfhost-lint-dead-scan-decls
              scan
              path
              (selfhost-lint-dead-default-module-from-path path)
              (& src-index)
              visible-root
              reportable
              (& decls)))])]
    [(Err _) scan]))

(define (selfhost-lint-dead-scan-source
  [scan : SelfhostLintDeadScan]
  [path : (& str)]
  [source : String]
  [visible-root : bool]
  [reportable : bool]
  [invocation : (& SelfhostLintInvocation)]) : SelfhostLintDeadScan
  ;; Branch-union cfgs preserve both supported sides of an expression in one
  ;; AST, so large compiler sources are parsed once while reachability still
  ;; observes summary and detailed compile-profile references.
  (selfhost-lint-dead-scan-source-with-cfgs
    scan
    path
    source
    visible-root
    reportable
    (selfhost-lint-package-dead-cfgs invocation)))

(defenum ResultSelfhostLintDeadScan
  (:must-use)
  (Ok SelfhostLintDeadScan)
  (Err (Box cdiag.CompilerDiagnostic)))

(define (clone-result-selfhost-lint-dead-scan
  [value : (& ResultSelfhostLintDeadScan)]) : ResultSelfhostLintDeadScan
  (match value
    [(Ok scan) (Ok (clone-selfhost-lint-dead-scan scan))]
    [(Err diag) (Err (box (cdiag.clone-compiler-diagnostic (& (deref diag)))))]))

(defenum ResultSelfhostLintDeadDecls
  (:must-use)
  (Ok SelfhostLintDeadDecls)
  (Err (Box cdiag.CompilerDiagnostic)))

(define (selfhost-lint-dead-scan-file-in-scratch
  [scan : SelfhostLintDeadScan]
  [path : (& str)]
  [vroot : bool]
  [rep : bool]
  [inv : (& SelfhostLintInvocation)]) : ResultSelfhostLintDeadScan
  (let
    [home (arena.current)]
    [pools (selfhost-lint-file-pools-begin! true)]
    [ss
      (with-scratch
        (let
          [r : ResultSelfhostLintDeadScan
            (match (selfhost-lint-read-source path)
              [(Err d) (Err d)]
              [(Ok src)
                (Ok
                  (unsafe
                    (selfhost-lint-dead-scan-source
                      (selfhost-lint-dead-scan-empty
                        (selfhost-lint-forbidden? (& inv.policy) "dead-code"))
                      path
                      src
                      vroot
                      rep
                      inv)))])]
          (in-arena
            home
            (unsafe
              (selfhost-lint-reset-file-state!)))
          r))]
    (selfhost-lint-file-pools-end! home pools true)
    (match ss
      [(Err d) (Err d)]
      [(Ok s)
        (for [i (iterator.range 0 s.decls.len)]
          (set!
            scan
            (selfhost-lint-dead-scan-add-decl
              scan
              (selfhost-lint-dead-decls-ref (& s.decls) i))))
        (Ok (selfhost-lint-dead-scan-add-roots scan s.roots))])))

(define (selfhost-lint-dead-decls-index-of
  [items : (& SelfhostLintDeadDecls)]
  [name : String]) : i64
  (selfhost-lint-str-map-get-or (& items.by-name) (& name) -1))

(define (selfhost-lint-dead-decls-index-of-key
  [items : (& SelfhostLintDeadDecls)]
  [key : String]) : i64
  (selfhost-lint-str-map-get-or (& items.by-key) (& key) -1))

(define (selfhost-lint-dead-mark-push!
  [items : (&mut items SelfhostLintDeadDecls)]
  [wl : (&mut (__tl_dyn-array i64))]
  [idx : i64]) : unit
  (when
    (and (>= idx 0) (not (array-ref items.slots idx).root))
    (let
      [pos (array-ref (deref wl) items.len)]
      (set! (array-ref items.slots idx).root true)
      (set! (array-ref (deref wl) pos) idx)
      (set! (array-ref (deref wl) items.len) (+ pos 1)))))

(define (selfhost-lint-dead-mark-ref!
  [items : (&mut items SelfhostLintDeadDecls)]
  [wl : (&mut (__tl_dyn-array i64))]
  [ref : (& str)]) : unit
  (let
    [t
      (if (selfhost-lint-dead-qualified-ref? ref)
        (let
          [bk
            (selfhost-lint-str-map-get-or
              (& items.by-key)
              (& (selfhost-lint-dead-qualified-ref-key ref))
              -1)]
          (if (< bk 0)
            (selfhost-lint-str-map-get-or
              (& items.by-name)
              (& (selfhost-lint-dead-qualified-ref-fallback ref))
              -1)
            bk))
        (selfhost-lint-str-map-get-or (& items.by-name) ref -1))]
    (selfhost-lint-dead-mark-push! items wl t)))

(define (selfhost-lint-dead-mark-name-all!
  [items : (&mut items SelfhostLintDeadDecls)]
  [wl : (&mut (__tl_dyn-array i64))]
  [pf : (& str)]
  [fp? : bool]
  [name : (& str)]) : unit
  (let
    [c (selfhost-lint-str-map-get-or (& items.by-name) name -1)]
    (while (>= c 0)
      (when
        (or (not fp?) (string.eq (& (array-ref items.slots c).path) pf))
        (selfhost-lint-dead-mark-push! items wl c))
      (set! c (array-ref items.next-same-name c)))))

(define (selfhost-lint-dead-mark-roots-from
  [items : SelfhostLintDeadDecls]
  [roots : lint_svec.Vec]
  [index : i64]) : SelfhostLintDeadDecls
  (let
    [idx (selfhost-lint-dead-decls-index items)]
    [wl (__tl_make-array i64 (+ idx.len 1))]
    [h : i64 0]
    (for [ri (iterator.range index (lint_svec.len (& roots)))]
      (let
        [nm (lint_svec.get (& roots) ri "")]
        (cond
          [(selfhost-lint-dead-source-root? (& nm))
            (selfhost-lint-dead-mark-name-all!
              (&mut idx)
              (&mut wl)
              (& (selfhost-lint-dead-source-root-path (& nm)))
              true
              (& (selfhost-lint-dead-source-root-name (& nm))))]
          [(selfhost-lint-dead-qualified-ref? (& nm))
            (selfhost-lint-dead-mark-ref! (&mut idx) (&mut wl) (& nm))]
          [else
            (selfhost-lint-dead-mark-name-all!
              (&mut idx)
              (&mut wl)
              ""
              false
              (& nm))])))
    (while (< h (array-ref wl idx.len))
      (let
        [di (array-ref wl h)]
        (+= h 1)
        (for [ri
          (iterator.range 0 (lint_svec.len (& (array-ref idx.slots di).refs)))]
          (selfhost-lint-dead-mark-ref!
            (&mut idx)
            (&mut wl)
            (& (lint_svec.get (& (array-ref idx.slots di).refs) ri ""))))))
    idx))

(define (selfhost-lint-package-dead-visible-root?
  [kind : (& compiler_load.CompilerPkgKind)]) : bool
  (match kind
    [(CompilerPkgKindBin) false]
    [(CompilerPkgKindLib) true]))

(define (selfhost-lint-package-dead-reportable?
  [kind : (& compiler_load.CompilerPkgKind)]) : bool
  (match kind
    [(CompilerPkgKindBin) true]
    [(CompilerPkgKindLib) false]))

(define (selfhost-lint-package-dead-add-kind-roots
  [scan : SelfhostLintDeadScan]
  [kind : (& compiler_load.CompilerPkgKind)]) : SelfhostLintDeadScan
  (match kind
    [(CompilerPkgKindBin) (selfhost-lint-dead-scan-add-root scan "main")]
    [(CompilerPkgKindLib) scan]))

(define (selfhost-lint-package-kind-entry?
  [kind : (& compiler_load.CompilerPkgKind)]) : bool
  (match kind
    [(CompilerPkgKindBin) true]
    [(CompilerPkgKindLib) false]))

(define (selfhost-lint-package-entry-path
  [source-set : (& package_source_core.PackageSourceSet)]) : String
  (compiler_load.compiler-load-normalize-path
    (compiler_load.compiler-load-join-root-path
      (string.copy (& source-set.manifest-dir))
      (string.copy (& source-set.manifest.entry)))))

;; Package sources commonly live below `src/`, while package test roots under
;; `src/tests/` import them by module name. Make the entry directory available
;; to the per-file lint loader without classifying it as stdlib-owned source.
;: The import roots of a package whose entry is `entry-path`: the stdlib
;: roots and the entry's directory (or `manifest-dir`).
(define (selfhost-lint-package-import-roots
  [entry-path : (& str)]
  [manifest-dir : (& str)]
  [stdlib-roots : (& lint_svec.Vec)]) : lint_svec.Vec
  (let
    [entry-dir : String (compiler_load.compiler-load-dirname entry-path)]
    [source-root : String
      (compiler_load.compiler-load-normalize-path
        (if (= (string.string-length entry-dir) 0)
          (string.copy manifest-dir)
          entry-dir))]
    [roots : lint_svec.Vec (lint_svec.clone-vec stdlib-roots)]
    (unless
      (or
        (= (string.string-length source-root) 0)
        (lint_svec.contains? stdlib-roots (& source-root)))
      (lint_svec.push-ref! (&mut roots) source-root))
    roots))

(define (selfhost-lint-package-source-list-contains?
  [sources : (& sources lint_svec.Vec)]
  [path : (& path str)]) : bool
  (let
    [want (compiler_load.compiler-load-normalize-path path)]
    (for [i (iterator.range 0 (lint_svec.len sources))]
      (when
        (string.eq
          (compiler_load.compiler-load-normalize-path
            (lint_svec.get sources i ""))
          (& want))
        (return true)))
    false))

(define (selfhost-lint-package-stdlib-source?
  [path : (& path str)]
  [stdlib-roots : (& lint_svec.Vec)]) : bool
  (let
    [normalized : String (compiler_load.compiler-load-normalize-path path)]
    [stdlib-path : String
      (if (compiler_load.compiler-load-stdlib-import? normalized)
        normalized
        (compiler_load.compiler-load-stdlib-owned-path-from-roots
          normalized
          stdlib-roots))]
    (compiler_load.compiler-load-stdlib-import? stdlib-path)))

(define (selfhost-lint-package-dead-source-path?
  [path : (& path str)]
  [sources : (& sources lint_svec.Vec)]
  [stdlib-roots : (& lint_svec.Vec)]) : bool
  (and
    (> (string.string-length path) 0)
    (selfhost-lint-package-source-list-contains? sources path)
    (not (selfhost-lint-package-stdlib-source? path stdlib-roots))))

(define (selfhost-lint-normalized-path-set-add!
  [paths-set : (&mut lint_str_i64_map.Map)]
  [paths : (& lint_svec.Vec)]) : unit
  (for [index (iterator.range 0 (lint_svec.len paths))]
    (lint_str_i64_map.insert-ref!
      paths-set
      (compiler_load.compiler-load-normalize-path
        (lint_svec.get paths index ""))
      1)))

(define (selfhost-lint-package-dead-graph-source-path?
  [path : (& str)]
  [graph-sources : (& lint_str_i64_map.Map)]
  [stdlib-roots : (& lint_svec.Vec)]) : bool
  (and
    (> (string.string-length path) 0)
    (lint_str_i64_map.contains-borrowed?
      graph-sources
      (& (compiler_load.compiler-load-normalize-path path)))
    (not (selfhost-lint-package-stdlib-source? path stdlib-roots))))

(define (selfhost-lint-dead-manifest-field [line : (& line str)] [target : i64]) : String
  (let
    [n (string.string-length line)]
    [field : i64 0]
    [start : i64 0]
    (for [i (iterator.range 0 (+ n 1))]
      (when
        (or (= i n) (= (string.string-ref line i) '|'))
        (when
          (= field target)
          (let
            [end
              (if (and (> i start) (= (string.string-ref line (- i 1)) '\r'))
                (- i 1)
                i)]
            (return (string.substring line start (- end start)))))
        (+= field 1)
        (set! start (+ i 1))))
    ""))

(define (selfhost-lint-dead-manifest-roots-into
  [source : (& str)]
  [manifest-dir : (& str)]
  [roots : lint_svec.Vec]) : lint_svec.Vec
  (let
    [n (string.string-length source)]
    [idx : i64 0]
    [case-path ""]
    (while (< idx n)
      (let
        [end (source_text.line-end source idx)]
        [line (string.substring source idx (- end idx))]
        [kind (selfhost-lint-dead-manifest-field (& line) 0)]
        (cond
          [(string.eq kind "case")
            (let
              [rel (selfhost-lint-dead-manifest-field (& line) 2)]
              (set!
                case-path
                (if (= (string.string-length rel) 0)
                  ""
                  (compiler_load.compiler-load-normalize-path
                    (compiler_load.compiler-load-join-root-path
                      (string.copy manifest-dir)
                      rel)))))]
          [(string.eq kind "lint-root")
            (let
              [name (selfhost-lint-dead-manifest-field (& line) 1)]
              (when
                (and
                  (> (string.string-length case-path) 0)
                  (> (string.string-length name) 0))
                (set!
                  roots
                  (selfhost-lint-dead-root-add
                    roots
                    (selfhost-lint-dead-source-root (& case-path) name)))))]
          [(string.eq kind "end") (set! case-path "")]
          [else unit])
        (set!
          idx
          (if (< end n)
            (+ end 1)
            end))))
    roots))

(define (selfhost-lint-dead-manifest-roots
  [source : String]
  [manifest-dir : (& str)]) : lint_svec.Vec
  (selfhost-lint-dead-manifest-roots-into
    (& source)
    manifest-dir
    (lint_svec.new)))

(define (selfhost-lint-package-dead-compile-manifest-roots
  [ss : (& package_source_core.PackageSourceSet)]) : lint_svec.Vec
  (let
    [dir
      (compiler_load.compiler-load-join-root-path
        (string.copy (& ss.manifest-dir))
        "src/compile_manifest.d")]
    [roots (lint_svec.new)]
    (match (fs.try-read-dir (& dir))
      [(ErrIoStringVector _) roots]
      [(OkIoStringVector es)
        (for [i (iterator.range 0 (fs.string-vector-len (& es)))]
          (let
            [e (fs.string-vector-get (& es) i "")]
            (when
              (and
                (string.eq (fs.extension (& e)) "manifest")
                (not (string.eq e ".manifest")))
              (let
                [p
                  (compiler_load.compiler-load-join-root-path
                    (string.copy (& dir))
                    e)]
                (match (fs.try-file-kind-no-follow (& p))
                  [(OkFsFileKind k)
                    (when
                      (fs.file-kind-regular? k)
                      (set!
                        roots
                        (selfhost-lint-dead-manifest-roots-into
                          (& (cli_option.cli-tool-read-source (& p)))
                          (& ss.manifest-dir)
                          roots)))]
                  [_ unit])))))
        roots])))

(define (selfhost-lint-package-dead-repository-test-roots
  [source-set : (& package_source_core.PackageSourceSet)]) : lint_svec.Vec
  (match (package_source_core.package-source-scan-optional-dir
    "lint"
    (string.copy (& source-set.manifest-dir))
    "src/tests"
    (lint_svec.new))
    [(Ok sources) sources]
    [(Err _) (lint_svec.new)]))

(define (selfhost-lint-package-dead-import-paths-from-decls
  [decls : (& ast.AstDeclList)]
  [scan : (& ast.AstDeclList)]
  [ip : (& str)]
  [iroot : (& str)]
  [mdir : (& str)]
  [deps : (& compiler_load.CompilerPkgDeps)]
  [gs : (& lint_str_i64_map.Map)]
  [roots : (& lint_svec.Vec)]
  [pools : ast.AstNodePoolContext]
  [pkg? : bool]
  [ex-std? : bool]
  [out : lint_svec.Vec]
  [cfgs : sym_i64_env.SymI64Env]) : ResultSelfhostLintDeadImportList
  (for [i (iterator.range 0 (ast.ast-decl-list-len decls))]
    (match (ast.ast-decl-list-ref-borrowed decls i)
      [(Import _ (Spec kind path exp alias _))
        (unless
          (compiler_load.compiler-load-macro-import-kind? kind)
          (match (if pkg?
            (compiler_load.compiler-load-resolve-package-import-spec
              (string.copy ip)
              kind
              (string.copy path)
              exp
              roots
              (string.copy mdir)
              deps)
            (compiler_load.compiler-load-resolve-import-spec-with-roots
              (string.copy ip)
              (string.copy iroot)
              kind
              (string.copy path)
              exp
              roots))
            [(ManifestError diag) (return (Err diag))]
            [(Err msg)
              (return
                (Err
                  (box
                    (cdiag.compiler-diagnostic-tool
                      (LintAnalysis)
                      (cdiag.compiler-diagnostic-at-start (string.copy ip) msg)))))]
            [(Ok res)
              (let
                [rid (compiler_load.compiler-load-source-path-id res)]
                [cand
                  (and
                    (not
                      (and
                        pkg?
                        (compiler_load.compiler-load-package-import-externs?
                          kind
                          path
                          exp
                          deps)))
                    (compiler_load.compiler-load-lazy-import-preload-candidate?
                      ip
                      kind
                      alias))]
                [dem
                  (compiler_load.compiler-load-lazy-import-preload-demand
                    cand
                    alias
                    scan
                    pools)]
                [need (and cand (not (or dem.qualified dem.unknown)))]
                [_
                  (when
                    need
                    (compiler_load.compiler-load-lazy-import-preload-summary-with-pools
                      (& res)
                      rid
                      roots
                      exp
                      mdir
                      cfgs
                      pools))]
                [skip
                  (and
                    need
                    (compiler_load.compiler-load-lazy-import-skip?
                      ip
                      kind
                      (& res)
                      rid
                      exp
                      alias
                      scan
                      pools
                      dem
                      roots))]
                [in-g
                  (if ex-std?
                    (selfhost-lint-package-dead-graph-source-path?
                      (& res)
                      gs
                      roots)
                    (and
                      (> (string.string-length (& res)) 0)
                      (lint_str_i64_map.contains-borrowed?
                        gs
                        (& (compiler_load.compiler-load-normalize-path (& res))))))]
                (when
                  (and (not skip) in-g)
                  (set!
                    out
                    (selfhost-lint-dead-root-add
                      out
                      (compiler_load.compiler-load-normalize-path res)))))]))]
      [(ModuleBody _ body)
        (set!
          out
          (try
            (selfhost-lint-package-dead-import-paths-from-decls
              body
              scan
              ip
              iroot
              mdir
              deps
              gs
              roots
              pools
              pkg?
              ex-std?
              out
              cfgs)))]
      [_ unit]))
  (Ok out))

(define (selfhost-lint-scan-file-imports-in-scratch
  [rp : (& str)]
  [pp : (& str)]
  [iroot : (& str)]
  [mdir : (& str)]
  [deps : (& compiler_load.CompilerPkgDeps)]
  [gs : (& lint_str_i64_map.Map)]
  [roots : (& lint_svec.Vec)]
  [pkg? : bool]
  [ex-std? : bool]
  [cfgs : (& cfg_core.CompilerCfgSnapshot)]) : ResultSelfhostLintFileScan
  (selfhost-lint-reset-file-state!)
  (let
    [home (arena.current)]
    [pools (selfhost-lint-file-pools-begin! true)]
    [res
      (with-scratch
        (let
          [ce (cfg_core.compiler-cfg-snapshot-to-env cfgs)]
          [sr : ResultSelfhostLintFileScan
            (match (selfhost-lint-read-source rp)
              [(Err d) (Err d)]
              [(Ok src)
                (match (unsafe
                  (parser.parse-ast-source-diagnostic-with-cfg
                    (string.copy pp)
                    (& src)
                    ce))
                  [(Err d) (Err d)]
                  [(Ok prog)
                    (let
                      [t? (selfhost-lint-program-has-tests? (& prog))]
                      [decls
                        (match prog
                          [(Program b) (deref b)])]
                      [mc : i64 0]
                      [mid : i64 -1]
                      (for [d
                        (iterator.range 0 (ast.ast-decl-list-len (& decls)))]
                        (match (ast.ast-decl-list-ref-borrowed (& decls) d)
                          [(or (Module n) (ModuleBody n _))
                            (+= mc 1)
                            (set! mid n)]
                          [_ unit]))
                      (let
                        [mn
                          (if (= mc 0)
                            (compiler_load.compiler-load-canonical-module-id-from-path
                              pp)
                            (ci.intern-str mid))]
                        [sd
                          (compiler_load.compiler-load-importer-scan-decls
                            (& decls))]
                        (match (unsafe
                          (selfhost-lint-package-dead-import-paths-from-decls
                            (& decls)
                            (& sd)
                            pp
                            iroot
                            mdir
                            deps
                            gs
                            roots
                            pools
                            pkg?
                            ex-std?
                            (lint_svec.new)
                            ce))
                          [(Err d) (Err d)]
                          [(Ok t)
                            (Ok
                              (SelfhostLintFileScan
                                (and (not t?) (<= mc 1))
                                mn
                                t))])))])])]
          (in-arena
            home
            (unsafe
              (selfhost-lint-reset-file-state!)))
          sr))]
    (selfhost-lint-file-pools-end! home pools true)
    res))

(define (selfhost-lint-package-dead-enqueue!
  [pkg? : bool]
  [root : (& str)]
  [p : (& str)]
  [out : (&mut lint_svec.Vec)]
  [seen : (&mut lint_str_i64_map.Map)]
  [vis : (&mut lint_str_i64_map.Map)]
  [q : (&mut lint_svec.Vec)]) : unit
  (let
    [k
      (str_cat.str-cat
        (if pkg?
          "1\n"
          "0\n")
        root
        "\n"
        p)]
    (unless
      (lint_str_i64_map.contains-borrowed? seen p)
      (lint_str_i64_map.insert-ref! seen (string.copy p) 1)
      (lint_svec.push-ref! out (string.copy p)))
    (unless
      (lint_str_i64_map.contains-borrowed? vis (& k))
      (lint_str_i64_map.insert-ref! vis k 1)
      (lint_svec.push-ref! q (string.copy p)))))

(define (selfhost-lint-package-dead-closure-into!
  [ep : (& str)]
  [ss : (& package_source_core.PackageSourceSet)]
  [gs : (& lint_str_i64_map.Map)]
  [roots : (& lint_svec.Vec)]
  [pkg? : bool]
  [cfgs : (& cfg_core.CompilerCfgSnapshot)]
  [vis : (&mut lint_str_i64_map.Map)]
  [seen : (&mut lint_str_i64_map.Map)]
  [out : lint_svec.Vec]) : ResultSelfhostLintDeadSourceList
  (let
    [q (lint_svec.new)]
    [root (compiler_load.compiler-load-dirname ep)]
    [i : i64 0]
    (when
      (selfhost-lint-package-dead-graph-source-path? ep gs roots)
      (selfhost-lint-package-dead-enqueue!
        pkg?
        (& root)
        (& (compiler_load.compiler-load-normalize-path ep))
        (&mut out)
        seen
        vis
        (&mut q)))
    (while (< i (lint_svec.len (& q)))
      (let
        [cur (lint_svec.get (& q) i "")]
        [imp
          (try
            (selfhost-lint-scan-file-imports-in-scratch
              (& cur)
              (& cur)
              (& root)
              (& ss.manifest-dir)
              (& ss.manifest.deps)
              gs
              roots
              pkg?
              true
              cfgs)).targets]
        (for [j (iterator.range 0 (lint_svec.len (& imp)))]
          (selfhost-lint-package-dead-enqueue!
            pkg?
            (& root)
            (& (lint_svec.get (& imp) j ""))
            (&mut out)
            seen
            vis
            (&mut q))))
      (+= i 1))
    (Ok out)))

(define (selfhost-lint-package-dead-sources
  [ss : (& package_source_core.PackageSourceSet)]
  [roots : (& lint_svec.Vec)]
  [inv : (& SelfhostLintInvocation)]) : ResultSelfhostLintDeadSources
  (let
    [ep (selfhost-lint-package-entry-path ss)]
    [proots
      (selfhost-lint-package-import-roots (& ep) (& ss.manifest-dir) roots)]
    [eroots (selfhost-lint-package-dead-compile-manifest-roots ss)]
    (unless
      (selfhost-lint-package-kind-entry? (& ss.manifest.kind))
      (return
        (Ok
          (SelfhostLintDeadSourceSet
            (lint_svec.clone-vec (& ss.sources))
            (lint_svec.new)
            (lint_svec.clone-vec (& ss.sources))
            eroots))))
    (let
      [rsrcs (selfhost-lint-package-dead-repository-test-roots ss)]
      [gset (lint_str_i64_map.with-capacity 64)]
      [cfgs
        (cfg_core.compiler-cfg-snapshot-from-env
          (selfhost-lint-package-dead-cfgs inv))]
      [vis (lint_str_i64_map.with-capacity 64)]
      [seen (lint_str_i64_map.with-capacity 64)]
      (selfhost-lint-normalized-path-set-add! (&mut gset) (& ss.sources))
      (selfhost-lint-normalized-path-set-add! (&mut gset) (& rsrcs))
      (let
        [gs
          (try
            (selfhost-lint-package-dead-closure-into!
              (& ep)
              ss
              (& gset)
              (& proots)
              true
              (& cfgs)
              (&mut vis)
              (&mut seen)
              (lint_svec.new)))]
        (for [i (iterator.range 0 (lint_svec.len (& rsrcs)))]
          (set!
            gs
            (try
              (selfhost-lint-package-dead-closure-into!
                (& (lint_svec.get (& rsrcs) i ""))
                ss
                (& gset)
                (& proots)
                false
                (& cfgs)
                (&mut vis)
                (&mut seen)
                gs))))
        (lint_ssort.sort! (&mut gs))
        (Ok
          (SelfhostLintDeadSourceSet
            gs
            rsrcs
            (lint_svec.clone-vec (& ss.sources))
            eroots))))))

(define (selfhost-lint-package-dead-code
  [ss : SelfhostLintDeadSourceSet]
  [roots : (& lint_svec.Vec)]
  [kind : (& compiler_load.CompilerPkgKind)]
  [inv : (& SelfhostLintInvocation)]) : ResultSelfhostLintDeadDecls
  (let
    [vroot (selfhost-lint-package-dead-visible-root? kind)]
    [rep (selfhost-lint-package-dead-reportable? kind)]
    [scan
      (selfhost-lint-dead-scan-empty
        (selfhost-lint-forbidden? (& inv.policy) "dead-code"))]
    (for [i (iterator.range 0 (lint_svec.len (& ss.sources)))]
      (let
        [p (lint_svec.get (& ss.sources) i "")]
        (set!
          scan
          (try
            (selfhost-lint-dead-scan-file-in-scratch
              scan
              (& p)
              vroot
              (and
                rep
                (selfhost-lint-package-dead-source-path?
                  (& p)
                  (& ss.reportable-sources)
                  roots))
              inv)))))
    (let
      [done
        (selfhost-lint-dead-scan-add-roots
          (selfhost-lint-package-dead-add-kind-roots scan kind)
          ss.explicit-roots)]
      (Ok (selfhost-lint-dead-mark-roots-from done.decls done.roots 0)))))

(define (selfhost-lint-package-dead-print-for-source
  [p : (& str)]
  [idx : (& cdiag.CompilerDiagnosticSource)]
  [items : (& SelfhostLintDeadDecls)]
  [inv : (& SelfhostLintInvocation)]
  [files : (&mut (__tl_dyn-array baseline.File))]) : lint_result.LintResult
  (let
    [dead (lint_core.lint-findings-empty)]
    [cur : i64 (selfhost-lint-str-map-get-or (& items.by-path) p -1)]
    (while (>= cur 0)
      (let
        [d (selfhost-lint-dead-decls-ref items cur)]
        (when
          (and d.reportable (not d.root))
          (set!
            dead
            (lint_core.lint-findings-add
              (lint_core.lint-dead-code-finding d.name d.span)
              dead))))
      (set! cur (array-ref items.next-same-path cur)))
    (let
      [res
        (lint_result.lint-result-compose
          (& dead)
          (& (selfhost-lint-allow-flags idx (& dead)))
          (& inv.policy))]
      (selfhost-lint-report-result
        p
        idx
        (& res)
        (& (selfhost-lint-baseline-flags! inv files (& res)))
        false
        inv)
      (when
        (!= inv.baseline 0)
        (baseline.attach! inv.baseline (&mut (array-ref files 0)) (& res)))
      res)))

;; Lint a file on disk: print its findings + a summary; return 0 (warn-only), or
;; 1 when the file could not be loaded.
;; Exit code for the file driver after a successful lint: `--check` enforcing
;; mode exits 1 when any finding remains; warn-only mode (the default) and a
;; clean file both exit 0. Parse/load failures exit 1 independently of this.
(define (selfhost-lint-enforce-exit [enforcing : bool] [finding-count : i64]) : i64
  (if (and enforcing (> finding-count 0))
    1
    0))

(define (selfhost-lint-reset-file-state!) : unit
  (set! selfhost-lint-typed-error "")
  (set! selfhost-lint-check-error "")
  (set! selfhost-lint-semantic-skipped false)
  (set! selfhost-lint-dead-import-aliases (sym_i64_env.sym-i64-empty))
  (lint_core.lint-unused-unsafe-classifier-reset!)
  (tc.tc-prefix-snapshot-cache-clear!)
  (compiler_load.compiler-load-tli-release!)
  (compiler_load.compiler-load-module-views-set!
    (& (compiler_load.compiler-load-serial-test-session-state))
    (compiler_load.compiler-load-module-views-new
      (__tl_make-array compiler_load.CompilerLoadParseLog 0)
      (sym_i64_env.sym-i64-empty)
      (__tl_make-array String 0)))
  (compiler_load.compiler-load-dotted-path-cache-reset!)
  (compiler_check_core.compiler-check-reset-pools!)
  (parser.compiler-parse-standalone-origin-reset!)
  (compiler_check_core.compiler-check-reset-interns!)
  (cbi.compiler-builtin-reset!)
  (ctfe.ctfe-builtin-reset!)
  (tc.compiler-typecheck-reset-file-state!)
  (tc.tc-entry-hidden-names-release!)
  (tc.tc-bare-variant-index-release!)
  (tc.tc-program-enum-index-reset!))

(define (selfhost-lint-reset-intern-arena!) : unit
  (unless
    (compiler_load.compiler-load-session-cache-enabled?)
    (ci.intern-persistent-arena-reset!)))

(define selfhost-lint-expr-pool-initial-capacity : i64
  1)
(define selfhost-lint-type-pool-initial-capacity : i64
  1)

(define (selfhost-lint-file-pools-begin! [compat? : bool]) : ast.AstNodePoolContext
  (let
    [pool-arena : i64 (ast.ast-node-pool-arena-make)]
    [pools : ast.AstNodePoolContext
      (in-arena
        (unsafe
          (arena.from-raw-handle pool-arena))
        (ast.ast-node-pool-context-new-with-capacities-in-arena
          selfhost-lint-expr-pool-initial-capacity
          selfhost-lint-type-pool-initial-capacity
          pool-arena))]
    (unsafe
      (if compat?
        (ast.ast-node-pool-compat-context-use! pools)
        (ast.ast-node-pool-context-install! pools)))
    pools))

(define (selfhost-lint-file-pools-end!
  [home : arena.Arena]
  [pools : ast.AstNodePoolContext]
  [compat? : bool]) : unit
  (ast.ast-node-pool-context-reset-to! pools 0 0)
  (if compat?
    (ast.ast-node-pool-compat-context-clear!)
    (begin
      (compiler_driver_core.compiler-driver-state-detach-active-pools-if-owned!
        pools)
      (ast.ast-node-pool-active-context-clear!)))
  (ast.ast-node-pool-context-destroy-storage! pools)
  (unsafe
    (arena.set! home)
    (arena.tl_arena_destroy (ast.ast-node-pool-context-base-arena pools)))
  (selfhost-lint-reset-intern-arena!))

(define (selfhost-lint-run-file-in-scratch
  [input-path : String]
  [stdlib-roots : lint_svec.Vec]
  [enforcing : bool]
  [invocation : (& SelfhostLintInvocation)]) : i64
  (let
    [empty-dead : SelfhostLintDeadDecls (selfhost-lint-dead-decls-empty)]
    (selfhost-lint-run-file-core-in-scratch
      (& input-path)
      (& stdlib-roots)
      (& (FileContext))
      enforcing
      false
      (& empty-dead)
      invocation)))

;; Without an explicit batch reset, the unsafe-surface cache was ensured into
;; the current file scratch. Release it before with-scratch reclaims the arena,
;; and rebuild global state in the enclosing owner `home` while the old
;; scratch-backed nodes are still mapped.
(define (selfhost-lint-file-scratch-finish! [home : arena.Arena]) : unit
  (if (arena.eq?
    (unsafe
      (arena.from-raw-handle selfhost-lint-unsafe-surface-cache-arena))
    (arena.current))
    (selfhost-lint-unsafe-surface-cache-release!)
    unit)
  (in-arena
    home
    (unsafe
      ;; unsafe: resets the global lint caches; they keep no allocation of this arena
      (selfhost-lint-reset-file-state!))))

(define (selfhost-lint-run-file-core-in-scratch
  [ip : (& str)]
  [roots : (& lint_svec.Vec)]
  [ctx : (& SelfhostLintCheckContext)]
  [enf : bool]
  [dead? : bool]
  [dead : (& SelfhostLintDeadDecls)]
  [inv : (& SelfhostLintInvocation)]) : i64
  (let
    [home (arena.current)]
    [pools (selfhost-lint-file-pools-begin! false)]
    [st
      (with-scratch
        (let
          [r
            (unsafe
              (selfhost-lint-file-core ip roots ctx enf dead? dead inv))]
          (unsafe
            (selfhost-lint-file-scratch-finish! home))
          r))]
    (selfhost-lint-file-pools-end! home pools false)
    st))

(define (selfhost-lint-report-findings
  [ip : (& str)]
  [src : String]
  [findings : (& lint_core.LintFindings)]
  [files : (&mut (__tl_dyn-array baseline.File))]
  [enf : bool]
  [dead? : bool]
  [dead-decls : (& SelfhostLintDeadDecls)]
  [inv : (& SelfhostLintInvocation)]) : i64
  (let
    [idx (cdiag.compiler-diagnostic-source-index src)]
    [res
      (lint_result.lint-result-compose
        findings
        (& (selfhost-lint-allow-flags (& idx) findings))
        (& inv.policy))]
    [rec (selfhost-lint-baseline-flags! inv files (& res))]
    (when
      (!= inv.baseline 0)
      (baseline.attach! inv.baseline (&mut (array-ref files 0)) (& res)))
    (if (not (string.eq selfhost-lint-typed-error ""))
      (begin
        (cdiag.compiler-diagnostic-report-tool-error
          (LintAnalysis)
          ip
          (str_cat.str-cat-scoped selfhost-lint-typed-error "\n"))
        1)
      (let
        [cnt (selfhost-lint-report-result ip (& idx) (& res) (& rec) true inv)]
        [deny (and (= inv.baseline 0) res.denied)]
        (when
          dead?
          (let
            [d
              (selfhost-lint-package-dead-print-for-source
                ip
                (& idx)
                dead-decls
                inv
                files)]
            (+= cnt d.len)
            (when (and (= inv.baseline 0) d.denied) (set! deny true))))
        (cli_option.cli-tool-write-report
          (str_cat.str-cat "lint: " (string.int->string cnt) " finding(s)\n"))
        (selfhost-lint-enforce-exit (or enf deny) cnt)))))

(define (selfhost-lint-file-core
  [ip : (& str)]
  [roots : (& lint_svec.Vec)]
  [ctx : (& SelfhostLintCheckContext)]
  [enf : bool]
  [dead? : bool]
  [dead-decls : (& SelfhostLintDeadDecls)]
  [inv : (& SelfhostLintInvocation)]) : i64
  (let
    [src
      (match (selfhost-lint-read-source ip)
        [(Ok c) c]
        [(Err d) (return (selfhost-lint-report-source-error (& (deref d))))])]
    [files (baseline.file-storage inv.baseline ip (& src))]
    [file
      (if (= inv.baseline 0)
        0
        (unsafe
          (cast (ptr->int (__tl_array-data files)) : i64)))]
    (match (selfhost-lint-source-findings
      ip
      (string.copy (& src))
      roots
      ctx
      (selfhost-lint-language-cfgs inv)
      (& inv.policy)
      file)
      [(Ok f)
        (when
          (and (!= file 0) selfhost-lint-semantic-skipped)
          (baseline.semantic-skipped! inv.baseline ip))
        (selfhost-lint-report-findings
          ip
          src
          (& f)
          (&mut files)
          enf
          dead?
          dead-decls
          inv)]
      [(Err d)
        (if (events.machine?)
          (compiler_driver_core.compiler-driver-emit-diagnostic! (deref d))
          (io.print-error
            (cdiag.compiler-diagnostic-render-tool-source (deref d))))
        1])))

(defstruct SelfhostLintBatchOut
  (ok bool)
  (present (__tl_dyn-array bool))
  (findings (__tl_dyn-array lint_core.LintFindings)))

(define (selfhost-lint-clone-findings [src : (& lint_core.LintFindings)]) : lint_core.LintFindings
  (let
    [dst (lint_core.lint-findings-with-capacity src.len)]
    (for [f (iterator.range 0 src.len)]
      (lint_core.lint-findings-push!
        (&mut dst)
        (lint_core.clone-lint-finding (& (array-ref src.slots f)))))
    dst))

(define (clone-selfhost-lint-batch-out [v : (& SelfhostLintBatchOut)]) : SelfhostLintBatchOut
  (let
    [n (array-length v.present)]
    [p (__tl_make-array bool n)]
    [f (__tl_make-array lint_core.LintFindings n)]
    (for [i (iterator.range 0 n)]
      (set! (array-ref p i) (array-ref v.present i))
      (when
        (array-ref p i)
        (set!
          (array-ref f i)
          (selfhost-lint-clone-findings (& (array-ref v.findings i))))))
    (SelfhostLintBatchOut v.ok p f)))

(define (selfhost-lint-batch-note-paths!
  [paths : (& ast.AstDeclPathList)]
  [out : (&mut lint_str_i64_map.Map)]) : unit
  (let
    [st (compiler_load.compiler-load-serial-test-session-state)]
    [last ""]
    (for [i (iterator.range 0 (ast.ast-decl-path-list-len paths))]
      (let
        [p (ast.ast-decl-path-list-get paths i "")]
        [pid (ast.ast-decl-path-list-provenance-id paths i -1)]
        (when
          (and
            (not (string.eq (& p) (& last)))
            (compiler_load.compiler-load-module-source-on-disk? (& st) (& p))
            (or
              (< pid 0)
              (compiler_load.compiler-load-module-source-on-disk?
                (& st)
                (& (ci.intern-str pid)))))
          (lint_str_i64_map.insert-ref! out (string.copy (& p)) 1)
          (set! last p))))))

(define (selfhost-lint-batch-run-check
  [home : arena.Arena]
  [rp : (& str)]
  [roots : (& lint_svec.Vec)]
  [ctx : (& SelfhostLintCheckContext)]
  [cfgs : sym_i64_env.SymI64Env]
  [job : tc.TcJobState]
  [lp : (&mut lint_str_i64_map.Map)]) : bool
  (match ctx
    [(FileContext)
      (compiler_check_core.compiler-check-package-begin! job)
      (let
        [ok false]
        (match (tli_cli.tli-open-catalog-for-session!
          (& (compiler_load.compiler-load-serial-test-session-state))
          rp
          (compiler_check_core.compiler-check-target-from-cfgs cfgs)
          roots
          cfgs
          1
          false
          false)
          [(Ok)
            (match (compiler_load.compiler-load-core-macro-prelude-with-roots-cfg
              (sym_i64_env.sym-i64-empty)
              roots
              cfgs)
              [(Ok pd pp pm ps)
                (let
                  [ld : compiler_load.ResultCompilerLoadWithPaths
                    (match (compiler_load.compiler-load-file-with-paths-and-roots-expect-cfg
                      rp
                      ps
                      roots
                      No
                      cfgs)
                      [(Err d) (Err d)]
                      [(Ok ed ep em es)
                        (Ok
                          (compiler_load.compiler-load-decl-list-append
                            (& pd)
                            (& ed))
                          (compiler_load.compiler-load-decl-path-list-append
                            (& pp)
                            (& ep))
                          (compiler_load.compiler-load-decl-module-list-append
                            (& pm)
                            (& em))
                          es)])]
                  (match (compiler_check_core.compiler-check-package-loaded
                    rp
                    ld
                    (lint_svec.clone-vec roots)
                    cfgs
                    job)
                    [(Ok _ op _)
                      (selfhost-lint-batch-note-paths! (& op) lp)
                      (set! ok true)]
                    [_ unit]))]
              [_ unit])]
          [_ unit])
        (in-arena home (compiler_load.compiler-load-tli-release!))
        ok)]
    [(PackageContext mdir nd td opts _)
      (let
        [g (selfhost-lint-package-check-graph cfgs opts)]
        (match (compiler_check_core.compiler-check-package-entry-file-with-roots-and-cfg
          rp
          (lint_svec.clone-vec roots)
          (string.copy mdir)
          (selfhost-lint-context-deps nd td cfgs)
          false
          cfgs
          (cfg_core.compiler-cfg-snapshot-to-env (& g.cfgs))
          (& g.roots)
          job)
          [(Ok _ op _)
            (selfhost-lint-batch-note-paths! (& op) lp)
            true]
          [_ false]))]))

(define (selfhost-lint-batch-check-in
  [home : arena.Arena]
  [ba : arena.Arena]
  [ridx : i64]
  [batch : (& (__tl_dyn-array i64))]
  [paths : (& lint_svec.Vec)]
  [norms : (& (__tl_dyn-array String))]
  [roots : (& lint_svec.Vec)]
  [ctx : (& SelfhostLintCheckContext)]
  [inv : (& SelfhostLintInvocation)]) : SelfhostLintBatchOut
  (let
    [blen (array-length (deref batch))]
    [srcs (__tl_make-array SelfhostLintCollectedSource 0)]
    [pres (__tl_make-array bool blen)]
    [found (__tl_make-array lint_core.LintFindings blen)]
    [prev selfhost-lint-file-surface-parse]
    [any-u false]
    [seed-ok true]
    [ok false]
    (set! selfhost-lint-file-surface-parse true)
    (for [k (iterator.range 0 blen)]
      (let
        [idx (array-ref (deref batch) k)]
        [ip (lint_svec.get paths idx "")]
        [np (string.copy (& (array-ref (deref norms) idx)))]
        [fa (arena.make)]
        [sp (selfhost-lint-file-pools-begin! false)]
        (unsafe
          (arena.set! fa)
          (let
            [fc (selfhost-lint-language-cfgs inv)]
            (match (selfhost-lint-read-source (& ip))
              [(Err _) (set! seed-ok false)]
              [(Ok txt)
                (compiler_check_core.compiler-check-reset-pools!)
                (+= selfhost-lint-parse-count 1)
                (match (parser.parse-ast-source-diagnostic-with-cfg
                  (string.copy (& np))
                  (& txt)
                  fc)
                  [(Err _) (set! seed-ok false)]
                  [(Ok prog)
                    (let
                      [syn
                        (selfhost-lint-program-syntax
                          (& np)
                          (& txt)
                          (& prog)
                          roots
                          fc
                          (& inv.policy))]
                      (lint_core.lint-unused-unsafe-classifier-disable!)
                      (when (> syn.unknown-unsafe 0) (set! any-u true))
                      (arena.set! ba)
                      (__tl_array-push!
                        srcs
                        (SelfhostLintCollectedSource
                          np
                          ""
                          (SelfhostLintSyntax
                            (selfhost-lint-clone-findings (& syn.findings))
                            syn.unknown-unsafe
                            (lint_manual_result.manual-result-scan-disabled)
                            (lint_match_coverage.clone-coverage-scan
                              (& syn.coverage))
                            (lint_reborrow.clone-reborrow-scan (& syn.reborrow))))))])]))
          (selfhost-lint-file-scratch-finish! home)
          (selfhost-lint-file-pools-end! ba sp false)
          (arena.destroy-safe! fa))
        (unless seed-ok (break))))
    (set! selfhost-lint-file-surface-parse prev)
    (unless seed-ok (return (SelfhostLintBatchOut false pres found)))
    (let
      [cfgs (selfhost-lint-language-cfgs inv)]
      [col (selfhost-lint-sources-collector srcs 0)]
      [lp (lint_str_i64_map.with-capacity 32)]
      [obs? (selfhost-lint-observed? (& inv.policy))]
      (if (not (or obs? (!= inv.baseline 0) any-u))
        (begin
          (set! ok true)
          (for [k (iterator.range 0 blen)]
            (lint_str_i64_map.insert-ref!
              (&mut lp)
              (string.copy
                (& (array-ref (deref norms) (array-ref (deref batch) k))))
              1)))
        (let
          [rp (string.copy (& (array-ref (deref norms) ridx)))]
          [cp (selfhost-lint-file-pools-begin! false)]
          [job (tc.tc-job-state-new)]
          [fa (arena.make)]
          (compiler_driver_core.compiler-driver-inherit-error-limit!
            job
            (tc.tc-serial-job-state))
          (compiler_driver_core.compiler-driver-inherit-comptime-fuel!
            job
            (tc.tc-serial-job-state))
          (let
            [obs
              (compiler_check_core.compiler-check-observer-begin!
                job
                (if obs?
                  (compiler_check_core.CompilerCheckObserver.Observed
                    (selfhost-lint-must-use-observation
                      (& col)
                      (arena.raw-handle fa)))
                  compiler_check_core.CompilerCheckObserver.Unobserved))]
            [ocfgs
              (compiler_check_core.compiler-check-observer-cfgs (& obs) cfgs)]
            (+= selfhost-lint-check-count 1)
            (selfhost-lint-collector-track-unsafe!
              (&mut col)
              (tc.tc-job-state-unused-unsafe job))
            (set!
              ok
              (selfhost-lint-batch-run-check
                home
                (& rp)
                roots
                ctx
                ocfgs
                job
                (&mut lp)))
            (if ok
              (compiler_check_core.compiler-check-observer-finish! obs)
              (compiler_check_core.compiler-check-observer-abandon! obs))
            (selfhost-lint-collector-finish-unsafe! (&mut col) ok)
            (arena.destroy-safe! fa)
            (tc.tc-job-state-retire-owned-storage! job)
            (selfhost-lint-file-pools-end! ba cp false))))
      (when
        ok
        (for [k (iterator.range 0 blen)]
          (let
            [idx (array-ref (deref batch) k)]
            (when
              (lint_str_i64_map.contains-borrowed?
                (& lp)
                (& (array-ref (deref norms) idx)))
              (let
                [txt
                  (if (> (array-ref col.batch k).findings.len 0)
                    (match (selfhost-lint-read-source
                      (& (lint_svec.get paths idx "")))
                      [(Ok s) s]
                      [(Err _) ""])
                    "")]
                [taken
                  (selfhost-lint-must-use-collector-take! (&mut col) k (& txt))]
                (unless
                  (and
                    (!= inv.baseline 0)
                    (selfhost-lint-has-must-use-finding? (& taken)))
                  (set! (array-ref found k) taken)
                  (set! (array-ref pres k) true)))))))
      (SelfhostLintBatchOut ok pres found))))

(defstruct SelfhostLintBatchDag
  (edges (__tl_dyn-array (__tl_dyn-array i64)))
  (indeg (__tl_dyn-array i64))
  (peeled (__tl_dyn-array bool)))

(define (selfhost-lint-batch-peel! [d : (&mut SelfhostLintBatchDag)] [u : i64]) : unit
  (unless
    (array-ref d.peeled u)
    (set! (array-ref d.peeled u) true)
    (for [e (iterator.range 0 (array-length (array-ref d.edges u)))]
      (let
        [v (array-ref (array-ref d.edges u) e)]
        (set! (array-ref d.indeg v) (- (array-ref d.indeg v) 1))))))

(define (selfhost-lint-batch-plan!
  [home : arena.Arena]
  [paths : (& lint_svec.Vec)]
  [roots : (& lint_svec.Vec)]
  [ctx : (& SelfhostLintCheckContext)]
  [prod-src : (& lint_svec.Vec)]
  [pref : (& str)]
  [inv : (& SelfhostLintInvocation)]
  [cached : (&mut (__tl_dyn-array lint_core.LintFindings))]
  [covered : (&mut (__tl_dyn-array bool))]) : unit
  (let
    [n (lint_svec.len paths)]
    [pkg?
      (match ctx
        [(FileContext) false]
        [_ true])]
    [norm (__tl_make-array String n)]
    [dirs (__tl_make-array String n)]
    [prod (__tl_make-array bool n)]
    [elig (__tl_make-array bool n)]
    [mods (__tl_make-array String n)]
    [dag
      (SelfhostLintBatchDag
        (__tl_make-array (__tl_dyn-array i64) n)
        (__tl_make-array i64 n)
        (__tl_make-array bool n))]
    [p2i (lint_str_i64_map.with-capacity (* n 2))]
    [mc (lint_str_i64_map.with-capacity (* n 2))]
    [cs
      (cfg_core.compiler-cfg-snapshot-from-env
        (selfhost-lint-language-cfgs inv))]
    [edep (compiler_load.compiler-pkg-deps-empty)]
    [kq (__tl_make-array i64 0)]
    [vis (__tl_make-array i64 n)]
    [stamp : i64 0]
    [fails : i64 0]
    (for [i (iterator.range 0 n)]
      (let
        [np
          (compiler_load.compiler-load-normalize-path
            (lint_svec.get paths i ""))]
        [prev (selfhost-lint-str-map-get-or (& p2i) (& np) -1)]
        (set! (array-ref dirs i) (compiler_load.compiler-load-dirname (& np)))
        (set!
          (array-ref prod i)
          (or (not pkg?) (lint_svec.contains? prod-src (& np))))
        (set!
          (array-ref mods i)
          (compiler_load.compiler-load-canonical-module-id-from-path (& np)))
        (set! (array-ref dag.edges i) (__tl_make-array i64 0))
        (if (>= prev 0)
          (begin
            (set! (array-ref elig prev) false)
            (set! (array-ref elig i) false))
          (begin
            (lint_str_i64_map.insert-ref! (&mut p2i) (string.copy (& np)) i)
            (set! (array-ref elig i) true)))
        (set! (array-ref norm i) np)))
    (for [i (iterator.range 0 n)]
      (when
        (array-ref elig i)
        (let
          [ip (lint_svec.get paths i "")]
          [np (& (array-ref norm i))]
          [dr (& (array-ref dirs i))]
          (match (match ctx
            [(FileContext)
              (selfhost-lint-scan-file-imports-in-scratch
                (& ip)
                np
                dr
                dr
                (& edep)
                (& p2i)
                roots
                false
                false
                (& cs))]
            [(PackageContext m nd td _ _)
              (selfhost-lint-scan-file-imports-in-scratch
                (& ip)
                np
                dr
                m
                (if (array-ref prod i)
                  (& nd)
                  (& td))
                (& p2i)
                roots
                true
                false
                (& cs))])
            [(Err _) (set! (array-ref elig i) false)]
            [(Ok m)
              (let
                [row (__tl_make-array i64 0)]
                [se false]
                (set! (array-ref mods i) m.mod-name)
                (for [t (iterator.range 0 (lint_svec.len (& m.targets)))]
                  (let
                    [j
                      (selfhost-lint-str-map-get-or
                        (& p2i)
                        (& (lint_svec.get (& m.targets) t ""))
                        -1)]
                    (if (= j i)
                      (set! se true)
                      (when (>= j 0) (__tl_array-push! row j)))))
                (set! (array-ref dag.edges i) row)
                (set! (array-ref elig i) (and m.eligible (not se))))]))))
    (for [i (iterator.range 0 n)]
      (let
        [mn (& (array-ref mods i))]
        (lint_str_i64_map.insert-ref!
          (&mut mc)
          (string.copy mn)
          (+ (selfhost-lint-str-map-get-or (& mc) mn 0) 1)))
      (for [e (iterator.range 0 (array-length (array-ref dag.edges i)))]
        (+= (array-ref dag.indeg (array-ref (array-ref dag.edges i) e)) 1)))
    (for [i (iterator.range 0 n)]
      (when (= (array-ref dag.indeg i) 0) (__tl_array-push! kq i)))
    (let
      [qh : i64 0]
      (while (< qh (array-length kq))
        (let
          [u (array-ref kq qh)]
          (+= qh 1)
          (for [e (iterator.range 0 (array-length (array-ref dag.edges u)))]
            (let
              [v (array-ref (array-ref dag.edges u) e)]
              (-= (array-ref dag.indeg v) 1)
              (when (= (array-ref dag.indeg v) 0) (__tl_array-push! kq v)))))))
    (for [i (iterator.range 0 n)]
      (when
        (or
          (> (array-ref dag.indeg i) 0)
          (> (selfhost-lint-str-map-get-or (& mc) (& (array-ref mods i)) 0) 1))
        (set! (array-ref elig i) false))
      (set! (array-ref dag.indeg i) 0)
      (set! (array-ref dag.peeled i) (not (array-ref elig i))))
    (for [u (iterator.range 0 n)]
      (let
        [keep (__tl_make-array i64 0)]
        (when
          (array-ref elig u)
          (for [e (iterator.range 0 (array-length (array-ref dag.edges u)))]
            (let
              [v (array-ref (array-ref dag.edges u) e)]
              (when
                (and
                  (array-ref elig v)
                  (if pkg?
                    (= (array-ref prod u) (array-ref prod v))
                    (string.eq (& (array-ref dirs u)) (& (array-ref dirs v)))))
                (__tl_array-push! keep v)
                (+= (array-ref dag.indeg v) 1)))))
        (set! (array-ref dag.edges u) keep)))
    (let
      [pidx
        (if (> (string.string-length pref) 0)
          (selfhost-lint-str-map-get-or (& p2i) pref -1)
          -1)]
      (while (< fails 4)
        (let
          [root : i64 -1]
          [best : i64 -1]
          (for [i (iterator.range 0 n)]
            (when
              (and (not (array-ref dag.peeled i)) (= (array-ref dag.indeg i) 0))
              (let
                [sc
                  (+
                    (array-length (array-ref dag.edges i))
                    (if (= i pidx)
                      1000000
                      0))]
                (when (> sc best) (set! root i) (set! best sc)))))
          (when (< root 0) (break))
          (+= stamp 1)
          (let
            [q (__tl_make-array i64 0)]
            [batch (__tl_make-array i64 0)]
            [qh : i64 0]
            [bytes : i64 0]
            [trunc false]
            (__tl_array-push! q root)
            (set! (array-ref vis root) stamp)
            (while (< qh (array-length q))
              (let
                [u (array-ref q qh)]
                (+= qh 1)
                (unless
                  (array-ref (deref covered) u)
                  (let
                    [sz (fs.file-size (& (array-ref norm u)))]
                    [add
                      (if (< sz 0)
                        0
                        sz)]
                    (if (and
                      (> (array-length batch) 0)
                      (> (+ bytes add) 3145728))
                      (set! trunc true)
                      (begin
                        (__tl_array-push! batch u)
                        (+= bytes add)))))
                (for [e
                  (iterator.range 0 (array-length (array-ref dag.edges u)))]
                  (let
                    [v (array-ref (array-ref dag.edges u) e)]
                    (when
                      (!= (array-ref vis v) stamp)
                      (set! (array-ref vis v) stamp)
                      (__tl_array-push! q v))))))
            (if (< (array-length batch) 2)
              (selfhost-lint-batch-peel! (&mut dag) root)
              (let
                [rctx
                  (selfhost-lint-package-source-context
                    ctx
                    (& (array-ref norm root))
                    prod-src)]
                [out
                  (with-scratch
                    (let
                      [r
                        (unsafe
                          (selfhost-lint-batch-check-in
                            home
                            (arena.current)
                            root
                            (& batch)
                            paths
                            (& norm)
                            roots
                            (& rctx)
                            inv))]
                      (unsafe
                        (selfhost-lint-file-scratch-finish! home))
                      r))]
                (selfhost-lint-reset-intern-arena!)
                (if (not out.ok)
                  (begin
                    (+= fails 1)
                    (selfhost-lint-batch-peel! (&mut dag) root))
                  (let
                    [newly : i64 0]
                    (set! fails 0)
                    (for [k (iterator.range 0 (array-length batch))]
                      (when
                        (array-ref out.present k)
                        (let
                          [u (array-ref batch k)]
                          (set!
                            (array-ref (deref cached) u)
                            (replace!
                              (array-ref out.findings k)
                              (lint_core.lint-findings-empty)))
                          (set! (array-ref (deref covered) u) true)
                          (+= newly 1)
                          (when
                            (or (!= u root) (not trunc))
                            (selfhost-lint-batch-peel! (&mut dag) u)))))
                    (when
                      (or (not trunc) (= newly 0))
                      (selfhost-lint-batch-peel! (&mut dag) root))))))))))))

(define (selfhost-lint-batch-files
  [paths : (& paths lint_svec.Vec)]
  [roots : (& lint_svec.Vec)]
  [ctx : (& SelfhostLintCheckContext)]
  [prod : (& lint_svec.Vec)]
  [dead? : bool]
  [dead : (& SelfhostLintDeadDecls)]
  [pref : (& str)]
  [enf : bool]
  [hdrs : bool]
  [st : i64]
  [inv : (& SelfhostLintInvocation)]) : i64
  (selfhost-lint-unsafe-surface-cache-reset!)
  (tli_cli.tli-batch-cache-begin!)
  (let
    [n (lint_svec.len paths)]
    [home (arena.current)]
    [cov (__tl_make-array bool n)]
    [cache (__tl_make-array lint_core.LintFindings n)]
    [skip?
      (or
        (and
          (!= inv.baseline 0)
          (>
            (unsafe
              (ptr-read
                (int->ptr (cast inv.baseline : u64) : (Ptr baseline.Run)))).config.generated.len
            0))
        (compiler_load.compiler-load-invocation-extra-tli-candidates?)
        (lint_policy.lint-policy-rule-enabled?
          (& inv.policy)
          "manual-result-propagation"))]
    [sem?
      (or
        (selfhost-lint-observed? (& inv.policy))
        (lint_policy.lint-policy-rule-enabled? (& inv.policy) "unused-unsafe")
        (!= inv.baseline 0))]
    (when
      (and (> n 1) sem? (not skip?))
      (selfhost-lint-batch-plan!
        home
        paths
        roots
        ctx
        prod
        pref
        inv
        (&mut cache)
        (&mut cov)))
    (for [i (iterator.range 0 n)]
      (let
        [ip (lint_svec.get paths i "")]
        (when
          hdrs
          (cli_option.cli-tool-write-report
            (str_cat.str-cat "--- " (string.copy (& ip)) "\n")))
        (let
          [fs
            (if (array-ref cov i)
              (with-scratch
                (match (selfhost-lint-read-source (& ip))
                  [(Err d) (selfhost-lint-report-source-error (& (deref d)))]
                  [(Ok src)
                    (let
                      [files
                        (baseline.file-storage inv.baseline (& ip) (& src))]
                      (set! selfhost-lint-typed-error "")
                      (selfhost-lint-report-findings
                        (& ip)
                        src
                        (& (array-ref cache i))
                        (&mut files)
                        enf
                        dead?
                        dead
                        inv))]))
              (selfhost-lint-run-file-core-in-scratch
                (& ip)
                roots
                (& (selfhost-lint-package-source-context ctx (& ip) prod))
                enf
                dead?
                dead
                inv))]
          (when (= st 0) (set! st fs)))))
    (tli_cli.tli-batch-cache-end!)
    st))

(define (selfhost-lint-files
  [input-paths : (& input-paths lint_svec.Vec)]
  [stdlib-roots : lint_svec.Vec]
  [enforcing : bool]
  [print-headers : bool]
  [status : i64]
  [invocation : (& SelfhostLintInvocation)]) : i64
  (unless
    (build_run_core.source-tool-validate-stdlib-roots (& stdlib-roots))
    (return 1))
  (selfhost-lint-batch-files
    input-paths
    (& stdlib-roots)
    (& (FileContext))
    (& (lint_svec.new))
    false
    (& (selfhost-lint-dead-decls-empty))
    ""
    enforcing
    print-headers
    status
    invocation))

;: The package sources reachable from the manifest entry without `test`, the
;: sources `check` loads with the entry, as normalized paths. A closure that cannot be read keeps
;: the entry alone, whose production check then reports the failure.
(define (selfhost-lint-package-production-sources
  [source-set : (& package_source_core.PackageSourceSet)]
  [package-roots : (& lint_svec.Vec)]
  [invocation : (& SelfhostLintInvocation)]) : lint_svec.Vec
  (let
    [entry-path : String (selfhost-lint-package-entry-path source-set)]
    [graph-set : lint_str_i64_map.Map (lint_str_i64_map.with-capacity 32)]
    [_add-sources : unit
      (selfhost-lint-normalized-path-set-add!
        (&mut graph-set)
        (& source-set.sources))]
    [cfgs : cfg_core.CompilerCfgSnapshot
      (cfg_core.compiler-cfg-snapshot-from-env
        (selfhost-lint-language-cfgs invocation))]
    [visited : lint_str_i64_map.Map (lint_str_i64_map.with-capacity 32)]
    [seen : lint_str_i64_map.Map (lint_str_i64_map.with-capacity 32)]
    (match (selfhost-lint-package-dead-closure-into!
      (& entry-path)
      source-set
      (& graph-set)
      package-roots
      true
      (& cfgs)
      (&mut visited)
      (&mut seen)
      (lint_svec.new))
      [(Ok sources)
        (let
          [sorted : lint_svec.Vec sources]
          (lint_ssort.sort! (&mut sorted))
          sorted)]
      [(Err _)
        (let
          [entry-only : lint_svec.Vec (lint_svec.new)]
          (lint_svec.push-ref! (&mut entry-only) entry-path)
          entry-only)])))

;: The sources a configured `check` or `build` lints in its package: lint's
;: production sources, the entry's import closure over the package's
;: discovered sources found parse-only, or the entry alone when discovery
;: fails.
(define (selfhost-lint-package-closure
  [manifest-path : (& str)]
  [manifest-dir : (& str)]
  [manifest : (& compiler_load.CompilerPkgManifest)]
  [roots : (& lint_svec.Vec)]
  [values : (& compiler_load.ResolvedCompilerValues)]) : lint_svec.Vec
  (match (package_source_core.package-source-scan-manifest-for
    "check"
    manifest-path
    manifest-dir
    (& manifest.entry))
    [(Ok sources)
      (let
        [invocation : SelfhostLintInvocation
          (selfhost-lint-default-invocation false)]
        (set!
          invocation.target
          (target_cfg.clone-compiler-target-cfg (& values.target)))
        (set! invocation.cfgs (lint_svec.clone-vec (& values.cfgs)))
        (set! invocation.debug values.debug)
        (selfhost-lint-package-production-sources
          (&
            (package_source_core.PackageSourceSet
              (string.copy manifest-path)
              (string.copy manifest-dir)
              (compiler_load.clone-compiler-pkg-manifest manifest)
              sources))
          roots
          (& invocation)))]
    [(Err _)
      (let
        [entry-only : lint_svec.Vec (lint_svec.new)]
        (lint_svec.push-ref!
          (&mut entry-only)
          (compiler_load.compiler-load-normalize-path
            (compiler_load.compiler-load-join-root-path
              (string.copy manifest-dir)
              (string.copy (& manifest.entry)))))
        entry-only)]))

;: The check context of one package source: a production source checks in the
;: normal view and fails lint on a load error; any other source is test
;: material and keeps the test view.
(define (selfhost-lint-package-source-context
  [context : (& SelfhostLintCheckContext)]
  [path : (& str)]
  [production-sources : (& lint_svec.Vec)]) : SelfhostLintCheckContext
  (match context
    [(FileContext) (FileContext)]
    [(PackageContext manifest-dir normal-deps test-deps options _)
      (if (lint_svec.contains?
        production-sources
        (& (compiler_load.compiler-load-normalize-path path)))
        (PackageContext
          (string.copy manifest-dir)
          (compiler_load.clone-compiler-pkg-deps normal-deps)
          (compiler_load.clone-compiler-pkg-deps test-deps)
          (cli_option.clone-cli-compile-options options)
          true)
        (PackageContext
          (string.copy manifest-dir)
          (compiler_load.clone-compiler-pkg-deps test-deps)
          (compiler_load.clone-compiler-pkg-deps test-deps)
          (cli_option.clone-cli-compile-options options)
          false))]))

(define (selfhost-lint-package-files
  [input-paths : (& input-paths lint_svec.Vec)]
  [stdlib-roots : lint_svec.Vec]
  [context : (& SelfhostLintCheckContext)]
  [production-sources : (& lint_svec.Vec)]
  [enforcing : bool]
  [dead-decls : SelfhostLintDeadDecls]
  [print-headers : bool]
  [status : i64]
  [invocation : (& SelfhostLintInvocation)]) : i64
  (selfhost-lint-batch-files
    input-paths
    (& stdlib-roots)
    context
    production-sources
    true
    (& dead-decls)
    ""
    enforcing
    print-headers
    status
    invocation))

(defenum LintBaselineStart
  (Ready i64)
  (Failed i64))

(define (selfhost-lint-start-baseline
  [resolved : (& lint_config.ResolvedLintConfig)]
  [options : baseline.Options]
  [cwd : (& str)]
  [root : (& str)]
  [storage : (&mut (__tl_dyn-array baseline.Run))])
  (:cold) : LintBaselineStart
  (when
    (config_cli.config-report-lint-errors false resolved)
    (return
      (Failed
        (if (> resolved.errors.len 0)
          2
          1))))
  (match resolved.baseline.mode
    [(Disabled)
      (when
        (or
          (> options.generated.len 0)
          (not (string.eq (& options.root) ""))
          (not (string.eq (& options.package) "")))
        (return
          (Failed
            (baseline.error-status
              "baseline options require --baseline or --generate-baseline"))))
      (Ready 0)]
    [_
      (match (baseline.prepare options resolved cwd root)
        [(Err reason) (Failed (baseline.error-status (& reason)))]
        [(Ok run)
          (set! (array-ref storage 0) run)
          (Ready
            (unsafe
              (cast (ptr->int (__tl_array-data (deref storage))) : i64)))])]))

(define (selfhost-lint-package
  [manifest-path : String]
  [has-manifest : bool]
  [cli-options : cli_option.CliCompileOptions]
  [flags : lint_config.LintCompatibility]
  [flat-output : bool]
  [fix : SelfhostLintFix]
  [baseline-options : baseline.Options]
  [builder : build_run_core.SourceToolPackageBuilder]) : i64
  (match (package_source_core.package-source-discover-diagnostic-for
    "lint"
    manifest-path
    has-manifest)
    [(Err failure)
      (build_run_core.source-tool-report-package-source-failure failure true)
      1]
    [(Ok source-set)
      (compiler_load.compiler-command-session-finish
        (build_run_core.source-tool-enter-package-session!
          (&mut cli-options)
          (compiler_load.compiler-package-acquire-local-manifests
            (& source-set.manifest-path)
            (& source-set.manifest)))
        (selfhost-lint-package-sources
          source-set
          cli-options
          flags
          flat-output
          fix
          baseline-options
          builder))]))

(define (selfhost-lint-package-sources
  [source-set : package_source_core.PackageSourceSet]
  [cli-options : cli_option.CliCompileOptions]
  [flags : lint_config.LintCompatibility]
  [flat-output : bool]
  [fix : SelfhostLintFix]
  [baseline-options : baseline.Options]
  [builder : build_run_core.SourceToolPackageBuilder])
  (:cold) : i64
  (let
    [compiler : compiler_load.ResolvedCompilerConfig
      (compiler_load.compiler-pkg-resolve-root-config
        (& source-set.manifest.settings)
        (& source-set.manifest-dir)
        (& cli-options))]
    [resolved
      (lint_config.resolve-lint-config
        (& source-set.manifest.settings)
        compiler
        (if (string.eq (& baseline-options.package) "")
          (string.copy (& source-set.manifest.name))
          (string.copy (& baseline-options.package)))
        (string.copy (& source-set.manifest-path))
        ""
        (& cli-options.paths.cwd)
        (& cli-options.paths.debug-path-remap)
        true
        (& flags))]
    [storage (__tl_make-array baseline.Run 1)]
    [address
      (match (selfhost-lint-start-baseline
        (& resolved)
        baseline-options
        (& cli-options.paths.cwd)
        (& source-set.manifest-dir)
        (&mut storage))
        [(Ready value) value]
        [(Failed status) (return status)])]
    [options : compiler_load.ResolvedCompilerValues resolved.compiler.values]
    [invocation : SelfhostLintInvocation
      (SelfhostLintInvocation
        (target_cfg.clone-compiler-target-cfg (& options.target))
        (lint_svec.clone-vec (& options.cfgs))
        options.debug
        flat-output
        address
        resolved.policy)]
    (unless
      (and
        (build_run_core.source-tool-validate-package-target-cfg
          (& source-set.manifest-path)
          (& options))
        (build_run_core.source-tool-validate-stdlib-roots
          (& resolved.compiler.stdlib-bindings)))
      (return 1))
    (match (build_run_core.source-tool-build-package-deps!
      (& source-set.manifest-path)
      (target_cfg.clone-compiler-target-cfg (& options.target))
      (package_dep_core.PackageDepContext.TestContext)
      (& cli-options)
      (& source-set.manifest)
      (& builder))
      [(Ok deps) (set! source-set.manifest.deps deps)]
      [(Err failure)
        (return
          (build_run_core.source-tool-report-dependency-worker-failure failure))])
    (compiler_load.compiler-load-session-set-package-profile!
      (compiler_load.compiler-load-serial-test-session-state)
      options.profile)
    (let
      ;; Production checks resolve package imports in the normal view; inline
      ;; tests and the dead-code scan, which models `cfg test` and repository
      ;; test roots, in the test-validation view.
      [normal-deps : compiler_load.CompilerPkgDeps
        (build_run_core.source-tool-package-deps-view
          (& source-set.manifest.deps)
          (package_dep_core.PackageDepContext.NormalContext)
          (target_cfg.clone-compiler-target-cfg (& options.target)))]
      [stdlib-roots : lint_svec.Vec resolved.compiler.stdlib-bindings]
      [package-roots : lint_svec.Vec
        (selfhost-lint-package-import-roots
          (& (selfhost-lint-package-entry-path (& source-set)))
          (& source-set.manifest-dir)
          (& stdlib-roots))]
      [package? : bool
        (>
          (compiler_load.compiler-pkg-dep-list-count
            (& source-set.manifest.deps.ordered))
          0)]
      ;; The production sources: they check in the normal view, and their
      ;; load errors fail lint.
      [production-sources : lint_svec.Vec
        (if package?
          (selfhost-lint-package-production-sources
            (& source-set)
            (& package-roots)
            (& invocation))
          (lint_svec.new))]
      ;; Package imports resolve against the package's import roots, each
      ;; source in its own dependency view; a fix changes no file under a
      ;; stdlib root.
      [scope : SelfhostLintFixScope
        (SelfhostLintFixScope
          package-roots
          (lint_svec.clone-vec (& stdlib-roots))
          (if package?
            (PackageContext
              (string.copy (& source-set.manifest-dir))
              normal-deps
              (compiler_load.clone-compiler-pkg-deps
                (& source-set.manifest.deps))
              (cli_option.clone-cli-compile-options (& cli-options))
              false)
            (FileContext))
          production-sources)]
      [sources : lint_svec.Vec (lint_svec.clone-vec (& source-set.sources))]
      ;; The package's own sources are the only files a fix may change; a
      ;; published or empty fix then lints the package as usual.
      [_fixed : unit
        (match fix.mode
          [(FixOff) unit]
          [_
            (match (selfhost-lint-fix-run
              (& sources)
              (& scope)
              (& fix)
              (& (selfhost-lint-fix-cwd (& cli-options.paths.cwd)))
              (& invocation)
              rewrite_tx.no-faults)
              [(FixFailed) (return 1)]
              [(FixWouldChange) (return 1)]
              [_ (when (selfhost-lint-fix-dry-run? (& fix)) (return 0))])])]
      [dead-decls : SelfhostLintDeadDecls
        (if (lint_policy.lint-policy-rule-enabled?
          (& invocation.policy)
          "dead-code")
          (match (selfhost-lint-package-dead-sources
            (& source-set)
            (& stdlib-roots)
            (& invocation))
            [(Ok dead-sources)
              (match (selfhost-lint-package-dead-code
                dead-sources
                (& scope.roots)
                (& source-set.manifest.kind)
                (& invocation))
                [(Ok decls) decls]
                [(Err diag)
                  (return (selfhost-lint-report-source-error (& (deref diag))))])]
            [(Err diag)
              (return (selfhost-lint-report-source-error (& (deref diag))))])
          (selfhost-lint-dead-decls-empty))]
      [status
        (selfhost-lint-batch-files
          (& sources)
          (& scope.roots)
          (& scope.context)
          (& scope.production-sources)
          true
          (& dead-decls)
          (& (selfhost-lint-package-entry-path (& source-set)))
          resolved.legacy-check
          (> (lint_svec.len (& sources)) 1)
          0
          (& invocation))]
      (if (= address 0)
        status
        (baseline.finish (&mut (array-ref storage 0)) status)))))

;; `lint --fix` and `lint --fix-dry-run` over explicit files or a package's
;; sources (#7280): lint each selected file once, plan every offered fix as one batch, apply the plan and
;; the canonical formatter in memory, recheck the whole candidate generation
;; through one source overlay, then print its diff (dry run) or publish it.
;; No file is written unless every step accepts the complete batch.
;; One selected file of a fix batch: its bytes, the fix candidates of its
;; enabled findings, the rule of every enabled finding that offers a fix, and
;; the rule of every finding that resolved to deny or forbid. A nonzero
;; `status` means the file did not parse or typecheck, which was already
;; reported.
(defstruct SelfhostLintFixFile
  (status i64)
  (source String)
  (candidates planner.LintFixCandidateSeq)
  (fixable lint_svec.Vec)
  (denied lint_svec.Vec))

(define (clone-selfhost-lint-fix-file [file : (& SelfhostLintFixFile)]) : SelfhostLintFixFile
  (SelfhostLintFixFile
    file.status
    (string.copy (& file.source))
    (planner.clone-lint-fix-candidate-seq (& file.candidates))
    (lint_svec.clone-vec (& file.fixable))
    (lint_svec.clone-vec (& file.denied))))

;; The linted selected files of a fix batch, in selection order.
(defstruct SelfhostLintFixFiles
  (slots (__tl_dyn-array SelfhostLintFixFile))
  (len i64))

(define (selfhost-lint-fix-file-failed [source : String]) : SelfhostLintFixFile
  (SelfhostLintFixFile
    1
    source
    (planner.LintFixCandidateSeq (__tl_make-array planner.LintFixCandidate 0) 0)
    (lint_svec.new)
    (lint_svec.new)))

;; Where a fix batch is linted: the roots its imports resolve against, the
;; roots no fix may change a file under, the check context, and the package's
;; production sources, which pick each source's dependency view.
(defstruct SelfhostLintFixScope
  (roots lint_svec.Vec)
  (read-only lint_svec.Vec)
  (context SelfhostLintCheckContext)
  (production-sources lint_svec.Vec))

;; Explicit files resolve imports against, and may not change, `stdlib-roots`.
(define (selfhost-lint-fix-file-scope [stdlib-roots : lint_svec.Vec]) : SelfhostLintFixScope
  (SelfhostLintFixScope
    (lint_svec.clone-vec (& stdlib-roots))
    stdlib-roots
    (FileContext)
    (lint_svec.new)))

;; How a fix run ended. Every failure was reported when it happened.
(defenum SelfhostLintFixOutcome
  (FixNoChange)
  (FixWouldChange)
  (FixCommitted)
  (FixFailed))

;; The destinations a publishable plan changes, with their exact original and
;; formatted candidate bytes, in selection order.
(defstruct SelfhostLintFixChanges
  (paths lint_svec.Vec)
  (originals lint_svec.Vec)
  (candidates lint_svec.Vec)
  (failed bool))

(defenum SelfhostLintFixFormatted
  (Ok String)
  (Err String))

(define (clone-selfhost-lint-fix-formatted
  [value : (& SelfhostLintFixFormatted)]) : SelfhostLintFixFormatted
  (match value
    [(Ok text) (Ok (string.copy text))]
    [(Err message) (Err (string.copy message))]))

(define (selfhost-lint-fix-error [path : (& str)] [message : (& str)]) : unit
  (cdiag.compiler-diagnostic-report-tool-error
    (LintAnalysis)
    path
    (if (= (string.string-length path) 0)
      (str_cat.str-cat "lint: fix: " message "\n")
      (str_cat.str-cat "lint: fix: " path ": " message "\n"))))

;; Overlay paths are canonical, so the overlay's working directory must be too.
(define (selfhost-lint-fix-cwd [cwd : (& str)]) : String
  (if (fs.path-absolute? cwd)
    (fs.path-normalize cwd)
    (fs.path-normalize (& (fs.current-dir)))))

;; Stable id of a finding's fix candidate: its rule, file and start position.
(define (selfhost-lint-fix-candidate-id
  [path : (& str)]
  [item : (& lint_policy.LintPolicyResolvedFinding)]) : String
  (str_cat.str-cat
    (string.copy (& item.finding.rule-id))
    "@"
    (string.copy path)
    ":"
    (string.int->string (cast item.finding.span.start-line : i64))
    ":"
    (string.int->string (cast item.finding.span.start-col : i64))))

;; The rule of a candidate id built by `selfhost-lint-fix-candidate-id`.
(define (selfhost-lint-fix-id-rule [id : (& str)]) : String
  (let
    [end : i64 (string.index-of-byte id 0 (cast '@' : u8))]
    (string.copy
      (string.substring-view
        id
        0
        (if (< end 0)
          (string.string-length id)
          end)))))

(define (selfhost-lint-fix-identities [snapshot : planner.LintFixSnapshot]) : planner.LintFixSourceIdentitySeq
  (let
    [slots : (__tl_dyn-array planner.LintFixSourceIdentity)
      (__tl_make-array planner.LintFixSourceIdentity 1)]
    (set! (array-ref slots 0) (planner.source-identity snapshot))
    (planner.LintFixSourceIdentitySeq slots 1)))

;; Lint `source` as the selected file `path`, keeping only what a fix batch
;; needs. Runs inside the caller's file scratch.
(define (selfhost-lint-fix-file-result
  [path : (& str)]
  [source : String]
  [scope : (& SelfhostLintFixScope)]
  [invocation : (& SelfhostLintInvocation)]) : SelfhostLintFixFile
  (match (selfhost-lint-source-findings
    path
    (string.copy (& source))
    (& scope.roots)
    (&
      (selfhost-lint-package-source-context
        (& scope.context)
        path
        (& scope.production-sources)))
    (selfhost-lint-language-cfgs invocation)
    (& invocation.policy)
    0)
    [(Ok findings)
      (if (and
        (string.eq selfhost-lint-typed-error "")
        (string.eq selfhost-lint-check-error ""))
        (let
          [indexed : cdiag.CompilerDiagnosticSource
            (cdiag.compiler-diagnostic-source-index (string.copy (& source)))]
          [result : lint_result.LintResult
            (lint_result.lint-result-compose
              (& findings)
              (& (selfhost-lint-allow-flags (& indexed) (& findings)))
              (& invocation.policy))]
          [snapshot : planner.LintFixSnapshot
            (planner.snapshot
              (string.copy path)
              (string.copy (& source))
              1
              true)]
          [slots : (__tl_dyn-array planner.LintFixCandidate)
            (__tl_make-array planner.LintFixCandidate result.len)]
          [count : i64 0]
          [fixable : lint_svec.Vec (lint_svec.new)]
          [denied : lint_svec.Vec (lint_svec.new)]
          (for [index (iterator.range 0 result.len)]
            (when
              (>=
                (lint_result.lint-result-level-rank
                  (& (array-ref result.items index)))
                2)
              (lint_svec.push-ref!
                (&mut denied)
                (string.copy (& (array-ref result.items index).finding.rule-id))))
            (match (& (array-ref result.items index).finding.fix)
              [(LintFixAvailable _)
                (lint_svec.push-ref!
                  (&mut fixable)
                  (string.copy
                    (& (array-ref result.items index).finding.rule-id)))
                (set!
                  (array-ref slots count)
                  (planner.LintFixCandidate
                    (selfhost-lint-fix-candidate-id
                      path
                      (& (array-ref result.items index)))
                    (lint_result.lint-result-diagnostic
                      path
                      (& (array-ref result.items index)))
                    (selfhost-lint-fix-identities
                      (planner.clone-lint-fix-snapshot (& snapshot)))))
                (+= count 1)]
              [(LintFixUnavailable _ _) unit]))
          (SelfhostLintFixFile
            0
            source
            (planner.LintFixCandidateSeq slots count)
            fixable
            denied))
        (begin
          (if (string.eq selfhost-lint-typed-error "")
            (io.print-error
              (str_cat.str-cat-scoped selfhost-lint-check-error "\n"))
            (cdiag.compiler-diagnostic-report-tool-error
              (LintAnalysis)
              path
              (str_cat.str-cat-scoped selfhost-lint-typed-error "\n")))
          (selfhost-lint-fix-file-failed source)))]
    [(Err diag)
      (selfhost-lint-report-source-error (& (deref diag)))
      (selfhost-lint-fix-file-failed source)]))

(define (selfhost-lint-fix-file-in-scratch
  [path : (& str)]
  [source : String]
  [scope : (& SelfhostLintFixScope)]
  [invocation : (& SelfhostLintInvocation)]) : SelfhostLintFixFile
  (let
    [home : arena.Arena (arena.current)]
    [pools : ast.AstNodePoolContext (selfhost-lint-file-pools-begin! false)]
    [file : SelfhostLintFixFile
      (with-scratch
        (let
          [result : SelfhostLintFixFile
            (unsafe
              ;; unsafe: global lint findings are reset before this arena ends
              (selfhost-lint-fix-file-result path source scope invocation))]
          (unsafe
            ;; unsafe: releases and resets global lint caches; they keep no allocation of this arena
            (selfhost-lint-file-scratch-finish! home))
          result))]
    (selfhost-lint-file-pools-end! home pools false)
    file))

;; Lint every selected file, `sources` holding the bytes each is linted as.
(define (selfhost-lint-fix-lint-files
  [paths : (& lint_svec.Vec)]
  [sources : (& lint_svec.Vec)]
  [scope : (& SelfhostLintFixScope)]
  [invocation : (& SelfhostLintInvocation)]) : SelfhostLintFixFiles
  (selfhost-lint-unsafe-surface-cache-reset!)
  (tli_cli.tli-batch-cache-begin!)
  (let
    [count : i64 (lint_svec.len paths)]
    [files : (__tl_dyn-array SelfhostLintFixFile)
      (__tl_make-array SelfhostLintFixFile count)]
    (for [index (iterator.range 0 count)]
      (set!
        (array-ref files index)
        (selfhost-lint-fix-file-in-scratch
          (& (lint_svec.get paths index ""))
          (lint_svec.get sources index "")
          scope
          invocation)))
    (tli_cli.tli-batch-cache-end!)
    (SelfhostLintFixFiles files count)))

;; Plan every candidate of every selected file as one batch.
(define (selfhost-lint-fix-plan
  [paths : (& lint_svec.Vec)]
  [files : (& SelfhostLintFixFiles)]
  [policy : planner.LintFixPolicy]) : planner.LintFixPlan
  (let
    [count : i64 (lint_svec.len paths)]
    [snapshots : (__tl_dyn-array planner.LintFixSnapshot)
      (__tl_make-array planner.LintFixSnapshot count)]
    [total : i64 0]
    (for [index (iterator.range 0 count)]
      (set!
        (array-ref snapshots index)
        (planner.snapshot
          (lint_svec.get paths index "")
          (string.copy (& (array-ref files.slots index).source))
          1
          true))
      (+= total (array-ref files.slots index).candidates.len))
    (let
      [candidates : (__tl_dyn-array planner.LintFixCandidate)
        (__tl_make-array planner.LintFixCandidate total)]
      [next : i64 0]
      (for [index (iterator.range 0 count)]
        (for [at
          (iterator.range 0 (array-ref files.slots index).candidates.len)]
          (set!
            (array-ref candidates next)
            (planner.clone-lint-fix-candidate
              (& (array-ref (array-ref files.slots index).candidates.slots at))))
          (+= next 1)))
      (planner.plan
        (planner.LintFixSnapshotSeq snapshots count)
        (planner.LintFixCandidateSeq candidates total)
        policy))))

(define (selfhost-lint-fix-kind-name [kind : (& planner.LintFixOutcomeKind)]) : String
  (match kind
    [(Planned) "planned"]
    [(Skipped) "skipped"]
    [(Stale) "stale"]
    [(Invalid) "invalid"]
    [(Conflicting) "conflicting"]))

(define (selfhost-lint-fix-reason-name [reason : (& planner.LintFixReason)]) : String
  (match reason
    [(None) "none"]
    [(ApplicabilityExcluded) "applicability-excluded"]
    [(MissingIdentity) "missing-identity"]
    [(MissingSnapshot) "missing-snapshot"]
    [(StaleVersion) "stale-version"]
    [(StaleSource) "stale-source"]
    [(SyntheticSource) "synthetic-source"]
    [(InvalidFix) "invalid-fix"]
    [(InvalidCoordinate) "invalid-coordinate"]
    [(InvalidUtf8Boundary) "invalid-utf8-boundary"]
    [(DuplicateCandidate) "duplicate-candidate"]
    [(DuplicateEdit) "duplicate-edit"]
    [(OverlappingEdit) "overlapping-edit"]
    [(OverlapWithheld) "overlap-withheld"]))

;; Report every fix the plan did not schedule, with its stable reason.
(define (selfhost-lint-fix-report-outcomes
  [outcomes : (& planner.LintFixOutcomeSeq)]) : unit
  (for [index (iterator.range 0 outcomes.len)]
    (selfhost-lint-fix-report-outcome (& (array-ref outcomes.slots index)))))

(define (selfhost-lint-fix-report-outcome
  [outcome : (& planner.LintFixOutcome)]) : unit
  (match outcome.kind
    [(Planned) unit]
    [_
      (io.print-error
        (str_cat.str-cat
          "lint: fix "
          (string.copy (& outcome.id))
          ": "
          (selfhost-lint-fix-kind-name (& outcome.kind))
          " ("
          (selfhost-lint-fix-reason-name (& outcome.reason))
          ")\n"))]))

;; Format one fixed source with the canonical formatter and require a
;; formatting fixed point. The scratch drops the formatter's tokens and CST.
(define (selfhost-lint-fix-format [path : (& str)] [text : String]) : SelfhostLintFixFormatted
  (with-scratch
    ;; The indirect-call union reaches optimizer globals only in some linked
    ;; programs, and the formatter stores nothing into globals.
    ;; lint-allow: unused-unsafe
    (unsafe
      (match (format_rules.format-rules-render-source-width-result text 80)
        [(Ok formatted)
          (match (format_rules.format-rules-render-source-width-result
            (string.copy (& formatted))
            80)
            [(Ok again)
              (if (string.eq again formatted)
                (Ok formatted)
                (Err
                  (str_cat.str-cat
                    "lint: fix: "
                    path
                    ": the formatted source is not a formatting fixed point")))]
            [(Err err)
              (Err
                (format_cli_core.fmt-source-error-message
                  (string.copy path)
                  err))])]
        [(Err err)
          (Err
            (format_cli_core.fmt-source-error-message (string.copy path) err))]))))

;; Apply the publishable `plan` in memory and format every changed file. A
;; file whose formatted bytes equal its original is not a change.
(define (selfhost-lint-fix-changes
  [paths : (& lint_svec.Vec)]
  [files : (& SelfhostLintFixFiles)]
  [plan : planner.LintFixPlan]) : SelfhostLintFixChanges
  (let
    [applied : planner.LintFixSnapshotSeq (planner.apply plan)]
    [changes : SelfhostLintFixChanges
      (SelfhostLintFixChanges
        (lint_svec.new)
        (lint_svec.new)
        (lint_svec.new)
        false)]
    (for [index (iterator.range 0 applied.len)]
      (let
        [path : String (lint_svec.get paths index "")]
        [original : String
          (string.copy (& (array-ref files.slots index).source))]
        [text : String (string.copy (& (array-ref applied.slots index).source))]
        (unless
          (string.eq text original)
          (match (selfhost-lint-fix-format (& path) text)
            [(Ok formatted)
              (unless
                (string.eq formatted original)
                (lint_svec.push-ref! (&mut changes.paths) path)
                (lint_svec.push-ref! (&mut changes.originals) original)
                (lint_svec.push-ref! (&mut changes.candidates) formatted))]
            [(Err message)
              (io.print-error (str_cat.str-cat message "\n"))
              (set! changes.failed true)]))))
    changes))

(define (selfhost-lint-fix-overlay-failed
  [failure : (& source_overlay.CompilerSourceOverlayError)]) : bool
  (selfhost-lint-fix-error
    (& failure.path)
    (str_cat.str-cat
      "cannot recheck the fixed sources: "
      (string.copy (& failure.message))))
  false)

;; Length of the parent of canonical `path`; a filesystem root is its own
;; parent.
(define (selfhost-lint-fix-parent-length [path : (& str)]) : i64
  (let
    [at : i64 (- (string.string-length path) 1)]
    (while (and (>= at 0) (!= (string.string-ref path at) '/'))
      (-= at 1))
    (cond
      [(< at 0) (string.string-length path)]
      [(or (= at 0) (and (= at 2) (= (string.string-ref path 1) ':'))) (+ at 1)]
      [else at])))

;; The deepest directory holding every canonical path in `paths`.
(define (selfhost-lint-fix-overlay-root [paths : (& lint_svec.Vec)]) : String
  (let
    [root : String (lint_svec.get paths 0 "")]
    [done : bool false]
    (while (not done)
      (let
        [parent : String
          (string.copy
            (string.substring-view
              (& root)
              0
              (selfhost-lint-fix-parent-length (& root))))]
        [holds : bool true]
        (for [path-at (iterator.range 0 (lint_svec.len paths))]
          (let
            [path : String (lint_svec.get paths path-at "")]
            (unless
              (source_overlay.compiler-source-path-under? (& parent) (& path))
              (set! holds false))))
        (set! done (or holds (string.eq parent root)))
        (set! root parent)))
    root))

(define (selfhost-lint-fix-rule-count
  [rules : (& lint_svec.Vec)]
  [rule : (& str)]) : i64
  (let
    [count : i64 0]
    (for [each-at (iterator.range 0 (lint_svec.len rules))]
      (let
        [each : String (lint_svec.get rules each-at "")]
        (when (string.eq (& each) rule) (+= count 1))))
    count))

;; Whether `outcome` is a planned fix of the selected file `path` whose
;; candidate id names `rule`, or any rule when `rule` is empty.
(define (selfhost-lint-fix-planned?
  [outcome : (& planner.LintFixOutcome)]
  [path : (& str)]
  [rule : (& str)]) : bool
  (and
    (match outcome.kind
      [(Planned) true]
      [_ false])
    (string.eq (& outcome.path) path)
    (or
      (= (string.string-length rule) 0)
      (string.eq (selfhost-lint-fix-id-rule (& outcome.id)) rule))))

;; How many planned fixes of `path` name `rule`.
(define (selfhost-lint-fix-planned-count
  [outcomes : (& planner.LintFixOutcomeSeq)]
  [path : (& str)]
  [rule : (& str)]) : i64
  (let
    [count : i64 0]
    (for [index (iterator.range 0 outcomes.len)]
      (when
        (selfhost-lint-fix-planned?
          (& (array-ref outcomes.slots index))
          path
          rule)
        (+= count 1)))
    count))

;; No deny or forbid finding was added to `path`: per rule, the recheck
;; reports at most as many as before minus the planned fixes of that rule, so
;; a fix cannot trade the finding it removes for a new one.
(define (selfhost-lint-fix-no-denied-added?
  [path : (& str)]
  [before : (& SelfhostLintFixFile)]
  [after : (& SelfhostLintFixFile)]
  [outcomes : (& planner.LintFixOutcomeSeq)]) : bool
  (for [index (iterator.range 0 (lint_svec.len (& after.denied)))]
    (let
      [rule : String (lint_svec.get (& after.denied) index "")]
      (when
        (>
          (selfhost-lint-fix-rule-count (& after.denied) (& rule))
          (-
            (selfhost-lint-fix-rule-count (& before.denied) (& rule))
            (selfhost-lint-fix-planned-count outcomes path (& rule))))
        (return false))))
  true)

;; Every planned fix of `path` removed its finding: per rule, the recheck
;; offers at most as many fixes as before minus those applied.
(define (selfhost-lint-fix-targets-gone?
  [path : (& str)]
  [before : (& SelfhostLintFixFile)]
  [after : (& SelfhostLintFixFile)]
  [outcomes : (& planner.LintFixOutcomeSeq)]) : bool
  (let
    [gone : bool true]
    (for [index (iterator.range 0 outcomes.len)]
      (when
        (selfhost-lint-fix-planned?
          (& (array-ref outcomes.slots index))
          path
          "")
        (let
          [rule : String
            (selfhost-lint-fix-id-rule (& (array-ref outcomes.slots index).id))]
          [offered : i64
            (selfhost-lint-fix-rule-count (& before.fixable) (& rule))]
          [applied : i64
            (selfhost-lint-fix-planned-count outcomes path (& rule))]
          ;; A fix whose rule offered none before targets no finding.
          (when
            (and
              (> offered 0)
              (>
                (selfhost-lint-fix-rule-count (& after.fixable) (& rule))
                (- offered applied)))
            (set! gone false)))))
    gone))

;; Whether the ledger shows the recheck read canonical `path` from the overlay.
(define (selfhost-lint-fix-read-overlay?
  [ledger : (& source_overlay.CompilerSourceLedger)]
  [path : (& str)]) : bool
  (for [index
    (iterator.range 0 (source_overlay.compiler-source-ledger-count ledger))]
    (let
      [entry : source_overlay.CompilerSourceLedgerEntry
        (source_overlay.compiler-source-ledger-get ledger index)]
      (when
        (and
          (match entry.class
            [(Overlay) true]
            [_ false])
          (source_overlay.compiler-source-path-eq? (& entry.path) path))
        (return true))))
  false)

;; Why the recheck of `path` rejects the fixes, or "" when it accepts them.
(define (selfhost-lint-fix-file-problem
  [path : (& str)]
  [before : (& SelfhostLintFixFile)]
  [after : (& SelfhostLintFixFile)]
  [outcomes : (& planner.LintFixOutcomeSeq)]) : String
  (cond
    [(!= after.status 0) "the fixed source does not check"]
    [(not (selfhost-lint-fix-no-denied-added? path before after outcomes))
      "the fixes add a deny or forbid finding"]
    [(not (selfhost-lint-fix-targets-gone? path before after outcomes))
      "a fixed finding is still reported"]
    [else ""]))

;; The recheck's verdict on the candidate generation.
(define (selfhost-lint-fix-recheck-verdict
  [paths : (& lint_svec.Vec)]
  [before : (& SelfhostLintFixFiles)]
  [after : (& SelfhostLintFixFiles)]
  [outcomes : (& planner.LintFixOutcomeSeq)]
  [canonical : (& lint_svec.Vec)]
  [ledger : (& source_overlay.CompilerSourceLedger)]) : bool
  (let
    [ok : bool true]
    (for [index (iterator.range 0 (lint_svec.len paths))]
      (let
        [path : String (lint_svec.get paths index "")]
        [problem : String
          (selfhost-lint-fix-file-problem
            (& path)
            (& (array-ref before.slots index))
            (& (array-ref after.slots index))
            outcomes)]
        (unless
          (string.eq problem "")
          (selfhost-lint-fix-error (& path) (& problem))
          (set! ok false))))
    (if (source_overlay.compiler-source-ledger-failed? ledger)
      (selfhost-lint-fix-overlay-failed
        (& (source_overlay.compiler-source-ledger-failure ledger)))
      (begin
        ;; The recheck lints every changed file, so a candidate it did not
        ;; read from the overlay means its canonical path differs from the
        ;; one the loader resolved; the recheck then proves nothing about it.
        (for [path-at (iterator.range 0 (lint_svec.len canonical))]
          (let
            [path : String (lint_svec.get canonical path-at "")]
            (unless
              (selfhost-lint-fix-read-overlay? ledger (& path))
              (selfhost-lint-fix-error
                (& path)
                "the recheck resolved the fixed source under another path")
              (set! ok false))))
        (let
          [stale : lint_svec.Vec
            (source_overlay.compiler-source-ledger-stale-paths ledger)]
          (for [path-at (iterator.range 0 (lint_svec.len (& stale)))]
            (let
              [path : String (lint_svec.get (& stale) path-at "")]
              (selfhost-lint-fix-error
                (& path)
                "the source changed on disk during the fix")
              (set! ok false))))
        ok))))

;; Lint every selected file again with `overlay` answering the changed files,
;; so an import between two changed files sees both candidates.
(define (selfhost-lint-fix-recheck-overlay
  [paths : (& lint_svec.Vec)]
  [before : (& SelfhostLintFixFiles)]
  [outcomes : (& planner.LintFixOutcomeSeq)]
  [canonical : (& lint_svec.Vec)]
  [overlay : source_overlay.CompilerSourceOverlay]
  [scope : (& SelfhostLintFixScope)]
  [invocation : (& SelfhostLintInvocation)]) : bool
  (let
    [state : compiler_load.CompilerLoadSessionState
      (compiler_load.compiler-load-serial-test-session-state)]
    [_install : unit
      (compiler_load.compiler-load-session-state-source-provider-install!
        (&mut state)
        overlay)]
    [sources : lint_svec.Vec (lint_svec.new)]
    (for [path-at (iterator.range 0 (lint_svec.len paths))]
      (let
        [path : String (lint_svec.get paths path-at "")]
        (lint_svec.push-ref!
          (&mut sources)
          (compiler_load.compiler-load-session-read-source-text (& path)))))
    (let
      [after : SelfhostLintFixFiles
        (selfhost-lint-fix-lint-files paths (& sources) scope invocation)]
      [ledger : source_overlay.CompilerSourceLedger
        (compiler_load.compiler-load-session-state-source-provider-finish!
          (&mut state))]
      (selfhost-lint-fix-recheck-verdict
        paths
        before
        (& after)
        outcomes
        canonical
        (& ledger)))))

;; Recheck the candidate generation as one overlay: every selected file still
;; parses and typechecks, no deny or forbid finding is added, every applied
;; fix's finding is gone, the recheck read every candidate, and no disk input
;; changed since the recheck read it.
(define (selfhost-lint-fix-recheck
  [paths : (& lint_svec.Vec)]
  [before : (& SelfhostLintFixFiles)]
  [outcomes : (& planner.LintFixOutcomeSeq)]
  [changes : (& SelfhostLintFixChanges)]
  [scope : (& SelfhostLintFixScope)]
  [cwd : (& str)]
  [invocation : (& SelfhostLintInvocation)]) : bool
  (let
    [canonical : lint_svec.Vec (lint_svec.new)]
    [inputs (source_overlay.compiler-source-overlay-inputs)]
    (for [index (iterator.range 0 (lint_svec.len (& changes.paths)))]
      (let
        [path : String
          (source_overlay.compiler-source-canonical-path
            cwd
            (& (lint_svec.get (& changes.paths) index "")))]
        [base : source_overlay.CompilerSourceOverlayBase
          (match (source_overlay.compiler-source-content-identity
            (& path)
            (& (lint_svec.get (& changes.originals) index "")))
            [(Ok content) (Expect content)]
            [(Err failure)
              (return (selfhost-lint-fix-overlay-failed (& failure)))])]
        (lint_svec.push-ref! (&mut canonical) (string.copy (& path)))
        (source_overlay.compiler-source-overlay-inputs-push!
          (&mut inputs)
          path
          (lint_svec.get (& changes.candidates) index "")
          base)))
    (match (source_overlay.compiler-source-overlay-admit
      1
      (selfhost-lint-fix-overlay-root (& canonical))
      (string.copy cwd)
      inputs
      (source_overlay.compiler-source-overlay-default-limits))
      [(Err failure) (selfhost-lint-fix-overlay-failed (& failure))]
      [(Ok overlay)
        (match (compiler_check_core.compiler-check-overlay-editable
          (& overlay)
          (& scope.read-only))
          [(Err failure) (selfhost-lint-fix-overlay-failed (& failure))]
          [(Ok)
            (selfhost-lint-fix-recheck-overlay
              paths
              before
              outcomes
              (& canonical)
              overlay
              scope
              invocation)])])))

(define (selfhost-lint-fix-diff-sink [chunk : (& bytes)]) : i64
  (io.stdout-write chunk)
  0)

;; Print the unified diff of every change.
(define (selfhost-lint-fix-print-diffs [changes : (& SelfhostLintFixChanges)]) : unit
  (for [index (iterator.range 0 (lint_svec.len (& changes.paths)))]
    (match (unified_diff.render
      (& (lint_svec.get (& changes.paths) index ""))
      (& (lint_svec.get (& changes.originals) index ""))
      (& (lint_svec.get (& changes.candidates) index ""))
      (unified_diff.unbounded)
      selfhost-lint-fix-diff-sink).outcome
      [(Complete) unit]
      [_ (io.panic "lint: unbounded stdout diff stopped early\n")])))

(define (selfhost-lint-fix-dry-run? [fix : (& SelfhostLintFix)]) : bool
  (match fix.mode
    [(FixDryRun) true]
    [_ false]))

;; Plan, apply, format and recheck the fixes of the linted selected `files`,
;; then print the diff (dry run) or publish the changed files.
(define (selfhost-lint-fix-batch
  [paths : (& lint_svec.Vec)]
  [files : (& SelfhostLintFixFiles)]
  [fix : (& SelfhostLintFix)]
  [scope : (& SelfhostLintFixScope)]
  [cwd : (& str)]
  [invocation : (& SelfhostLintInvocation)]
  [fault : (-> i64 i64 rewrite_tx.Fault)]) : SelfhostLintFixOutcome
  (for [index (iterator.range 0 (lint_svec.len paths))]
    (when
      (!= (array-ref files.slots index).status 0)
      (selfhost-lint-fix-error
        ""
        "a selected file does not check; no file changed")
      (return FixFailed)))
  (let
    [plan : planner.LintFixPlan
      (selfhost-lint-fix-plan
        paths
        files
        (planner.LintFixPolicy fix.maybe-incorrect false false))]
    [outcomes : planner.LintFixOutcomeSeq
      (planner.clone-lint-fix-outcome-seq (& plan.outcomes))]
    (selfhost-lint-fix-report-outcomes (& outcomes))
    (unless
      plan.publishable
      (selfhost-lint-fix-error
        ""
        "stale, invalid or conflicting fixes; no file changed")
      (return FixFailed))
    (let
      [changes : SelfhostLintFixChanges
        (selfhost-lint-fix-changes paths files plan)]
      [count : i64 (lint_svec.len (& changes.paths))]
      (cond
        [changes.failed
          (selfhost-lint-fix-error
            ""
            "a fixed source does not format; no file changed")
          FixFailed]
        [(= count 0)
          (cli_option.cli-tool-write-report "lint: fix: no changes\n")
          FixNoChange]
        [(not
          (selfhost-lint-fix-recheck
            paths
            files
            (& outcomes)
            (& changes)
            scope
            cwd
            invocation))
          (selfhost-lint-fix-error
            ""
            "the recheck rejected the fixes; no file changed")
          FixFailed]
        [(selfhost-lint-fix-dry-run? fix)
          (unless (selfhost-lint-fix-preflight? (& changes)) (return FixFailed))
          (unless (events.machine?) (selfhost-lint-fix-print-diffs (& changes)))
          (cli_option.cli-tool-write-report
            (str_cat.str-cat
              "lint: fix: would change "
              (string.int->string count)
              " file(s)\n"))
          FixWouldChange]
        [else (selfhost-lint-fix-publish (& changes) fault)]))))

;; The changed files as rewrite candidates with their exact original bytes.
(define (selfhost-lint-fix-candidates [changes : (& SelfhostLintFixChanges)]) : lint_cvec.Vec
  (let
    [candidates : lint_cvec.Vec (lint_cvec.new)]
    (for [index (iterator.range 0 (lint_svec.len (& changes.paths)))]
      (lint_cvec.push-ref!
        (&mut candidates)
        (rewrite_tx.Candidate
          (lint_svec.get (& changes.paths) index "")
          (lint_svec.get (& changes.originals) index "")
          (lint_svec.get (& changes.candidates) index ""))))
    candidates))

;; Whether the changed files could be published as one rewrite transaction,
;; observed without writing anything.
(define (selfhost-lint-fix-preflight? [changes : (& SelfhostLintFixChanges)]) : bool
  (let
    [candidates : lint_cvec.Vec (selfhost-lint-fix-candidates changes)]
    (match (rewrite_tx_publish.rooted (&mut candidates))
      [(Err path)
        (format_cli_core.fmt-report
          true
          (str_cat.str-cat
            "lint: cannot rewrite "
            (& path)
            ": unsupported path"))
        false]
      [(Ok parts)
        (let
          [outcome : rewrite_tx.Outcome
            (match (rewrite_tx.plan (& candidates))
              [(Err why) why]
              [(Ok checked)
                (rewrite_tx_publish.preflight
                  (& parts.root)
                  (& checked)
                  (& candidates))])]
          (match (& outcome)
            [(Ready) true]
            [_
              (format_cli_core.fmt-report
                true
                (rewrite_tx_publish.message "lint" (& parts.root) (& outcome)))
              false]))])))

;; Publish every changed file through one rewrite transaction, as `fmt` does:
;; a crash or failure leaves either all old or all new contents, and a file
;; edited since it was read is reported as stale with nothing written. `fault`
;; injects rewrite failures for tests.
(define (selfhost-lint-fix-publish
  [changes : (& SelfhostLintFixChanges)]
  [fault : (-> i64 i64 rewrite_tx.Fault)]) : SelfhostLintFixOutcome
  (let
    [candidates : lint_cvec.Vec (selfhost-lint-fix-candidates changes)]
    (if (match (rewrite_tx_publish.publish
      "lint"
      (&mut candidates)
      fault
      format_cli_core.fmt-report)
      [(Committed) true]
      [(Unchanged) true]
      [_ false])
      (begin
        (cli_option.cli-tool-write-report
          (str_cat.str-cat
            "lint: fix: changed "
            (string.int->string (lint_svec.len (& changes.paths)))
            " file(s)\n"))
        FixCommitted)
      FixFailed)))

;; Each selected path once, in first-selection order.
(define (selfhost-lint-fix-unique-paths [paths : (& lint_svec.Vec)]) : lint_svec.Vec
  (let
    [unique : lint_svec.Vec (lint_svec.new)]
    (for [path-at (iterator.range 0 (lint_svec.len paths))]
      (let
        [path : String (lint_svec.get paths path-at "")]
        (unless
          (selfhost-lint-package-source-list-contains? (& unique) (& path))
          (lint_svec.push-ref! (&mut unique) (string.copy (& path))))))
    unique))

;; Read and lint the selected files, then run the fix batch over them.
(define (selfhost-lint-fix-run
  [input-paths : (& lint_svec.Vec)]
  [scope : (& SelfhostLintFixScope)]
  [fix : (& SelfhostLintFix)]
  [cwd : (& str)]
  [invocation : (& SelfhostLintInvocation)]
  [fault : (-> i64 i64 rewrite_tx.Fault)]) : SelfhostLintFixOutcome
  (let
    [paths : lint_svec.Vec (selfhost-lint-fix-unique-paths input-paths)]
    [sources : lint_svec.Vec (lint_svec.new)]
    ;; Finish a rewrite an earlier fix left interrupted before reading
    ;; anything, whichever of its files still change now.
    (unless
      (selfhost-lint-fix-dry-run? fix)
      (match (rewrite_tx_publish.recover-inputs
        "lint"
        (& paths)
        format_cli_core.fmt-report)
        [(Unchanged) unit]
        [(Recovered) unit]
        [_ (return FixFailed)]))
    (for [path-at (iterator.range 0 (lint_svec.len (& paths)))]
      (let
        [path : String (lint_svec.get (& paths) path-at "")]
        (match (selfhost-lint-read-source (& path))
          [(Ok text) (lint_svec.push-ref! (&mut sources) text)]
          [(Err diag)
            (selfhost-lint-report-source-error (& (deref diag)))
            (return FixFailed)])))
    (selfhost-lint-fix-batch
      (& paths)
      (& (selfhost-lint-fix-lint-files (& paths) (& sources) scope invocation))
      fix
      scope
      cwd
      invocation
      fault)))

;; Run the `lint` command over arguments starting at `start`. The staged
;; manual-result-propagation inventory summary goes to stderr only when that
;; rule ran.
(define (selfhost-lint-run-from
  [start : i64]
  [count : i64]
  [builder : build_run_core.SourceToolPackageBuilder]) : i64
  (let
    [status : i64 (selfhost-lint-run-config-from start count builder)]
    (lint_manual_result.manual-result-finish-summary!)
    status))

(define (selfhost-lint-run-config-from
  [start : i64]
  [count : i64]
  [builder : build_run_core.SourceToolPackageBuilder])
  (:cold) : i64
  (match (selfhost-lint-config-from start count)
    [(Ok config baseline-options)
      (match config
        [(File input-paths options flags flat-output fix)
          (let
            [compiler : compiler_load.ResolvedCompilerConfig
              (compiler_load.compiler-resolve-source-config (& options))]
            [resolved
              (lint_config.resolve-lint-config
                (& (compiler_load.compiler-pkg-settings-empty))
                compiler
                (if (string.eq (& baseline-options.package) "")
                  "sources"
                  (string.copy (& baseline-options.package)))
                ""
                (if (= input-paths.len 1)
                  (lint_svec.get (& input-paths) 0 "")
                  "")
                (& options.paths.cwd)
                (& options.paths.debug-path-remap)
                true
                (& flags))]
            [storage (__tl_make-array baseline.Run 1)]
            [address
              (match (selfhost-lint-start-baseline
                (& resolved)
                baseline-options
                (& options.paths.cwd)
                "."
                (&mut storage))
                [(Ready value) value]
                [(Failed status) (return status)])]
            [values : compiler_load.ResolvedCompilerValues
              resolved.compiler.values]
            [invocation : SelfhostLintInvocation
              (SelfhostLintInvocation
                values.target
                values.cfgs
                values.debug
                flat-output
                address
                resolved.policy)]
            (compiler_load.compiler-command-session-finish
              (compiler_load.compiler-command-session-enter (& options.paths))
              (match (match fix.mode
                [(FixOff) FixNoChange]
                [_
                  (selfhost-lint-fix-run
                    (& input-paths)
                    (&
                      (selfhost-lint-fix-file-scope
                        (lint_svec.clone-vec
                          (& resolved.compiler.stdlib-bindings))))
                    (& fix)
                    (& (selfhost-lint-fix-cwd (& options.paths.cwd)))
                    (& invocation)
                    rewrite_tx.no-faults)])
                ;; A dry run that would change a file exits 1, like `fmt
                ;; --check`. A failed fix and any dry run end without linting,
                ;; so they never write or judge a baseline; a published or
                ;; empty fix lints the files as usual.
                [(FixFailed) 1]
                [(FixWouldChange) 1]
                [_
                  (if (selfhost-lint-fix-dry-run? (& fix))
                    0
                    (let
                      [status
                        (selfhost-lint-files
                          input-paths
                          resolved.compiler.stdlib-bindings
                          resolved.legacy-check
                          (> (lint_svec.len (& input-paths)) 1)
                          0
                          (& invocation))]
                      (if (= address 0)
                        status
                        (baseline.finish (&mut (array-ref storage 0)) status))))])))]
        [(Package manifest-path has-manifest options flags flat-output fix)
          (selfhost-lint-package
            manifest-path
            has-manifest
            options
            flags
            flat-output
            fix
            baseline-options
            builder)])]
    [(Err message)
      (if (events.machine?)
        (events.report-error (& message))
        (cdiag.compiler-diagnostic-report-tool-error
          (ToolUsage)
          ""
          (str_cat.str-cat message "\n")))
      2]))