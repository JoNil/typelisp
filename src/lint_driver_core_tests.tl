;; lint_driver_core_tests.tl - Lint driver self-test fixtures and entries
;; split from production lint_driver_core.tl.
;;
;; Main-less companion imported by src/tests/lint_driver_smoke.tl: it holds
;; the selfhost-lint-*-source fixture getters, the fixture-decls builders, the
;; finding helpers, and the six lint driver self-test entries. The production
;; module keeps the lint driver itself.
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import lint_driver_core as lint_driver)
(import lint_core)
(import lint_core_tests)
(import stdlib.io)
(import stdlib.byte_buf)
(import stdlib.string)
(import stdlib.vector)
(import stdlib.hashmap)
(import (vector.vector String) as lint_svec)
(import (hashmap.hashmap String i64) as lint_str_i64_map)
(import cli_option_core as cli_option)
(import compiler_allocation_profile as allocation_profile)
(import compiler_ast_types as ast)
(import compiler_build_identity as build_id)
(import compiler_intern as ci)
(import compiler_load)
(import compiler_parse_core as parser)
(import compiler_target_cfg_core as target_cfg)
(import compiler_tli_codec as tli_codec)
(import compiler_tli_hydrate as tli_hydrate)
(import compiler_tli_types as tli)
(import lint_manual_result)
(import lint_policy_core as lint_policy)
(import package_source_core)
(import sym_i64_env)
(import tli_cli_core as tli_cli)

(define (selfhost-lint-write-text [path : (& path str)] [contents : String]) : unit
  (io.write-file path (byte_buf.str-as-bytes (& contents))))

;; ---- self-test (driven by lint_driver_smoke.tl) ----
;; A five-deep value-dispatch if-ladder. The nested-if-ladder rule is active, so
;; this emits one finding at the ladder head.
(define (selfhost-lint-ladder-source) : String
  "(define (classify [x : i64]) : i64
  (if (= x 0)
    10
    (if (= x 1)
      20
      (if (= x 2)
        30
        (if (= x 3)
          40
          (if (= x 4)
            50
            0))))))")

;; Same ladder, but with a `;; lint-allow: nested-if-ladder` directive that
;; suppresses the ladder finding via its stable rule id.
(define (selfhost-lint-suppressed-ladder-source) : String
  "(define (classify [x : i64]) : i64
  ;; lint-allow: nested-if-ladder
  (if (= x 0)
    10
    (if (= x 1)
      20
      (if (= x 2)
        30
        0))))")

;; A directive for a different rule id does not suppress the ladder finding, so
;; this still emits one.
(define (selfhost-lint-wrong-allow-ladder-source) : String
  "(define (classify [x : i64]) : i64
  ;; lint-allow: other-rule
  (if (= x 0)
    10
    (if (= x 1)
      20
      (if (= x 2)
        30
        0))))")

(define (selfhost-lint-redundant-divergence-padding-source) : String
  "(define (main [flag : bool]) : i64
  (begin
    (begin
      (io.panic \"stop\")
      ;; lint-allow: unreachable-code
      0)
    (unsafe
      (io.error \"stop\")
      ;; lint-allow: unreachable-code
      1)
    (with-arena scratch
      (io.panic \"stop\")
      ;; lint-allow: unreachable-code
      2)
    (if flag
      (begin
        (io.panic \"stop\")
        ;; lint-allow: unreachable-code
        3)
      4)))")

;; A clean source with no nested-`if` ladder - zero findings.
(define (selfhost-lint-clean-source) : String
  "(define (inc [x : i64]) : i64 (+ x 1))")

(define (selfhost-lint-package-dead-source-a) : String
  "(define (main) : i64 (pkg.public-api 1))
(define (public-api [x : i64]) : i64 (helper x))
(define (helper [x : i64]) : i64 (cross-file-helper x))
(define (default-visible-helper) : i64 1)
;; lint-allow: dead-code
(define (suppressed-visible-helper) : i64 2)")

(define (selfhost-lint-package-dead-source-b) : String
  (str_cat.str-cat
    "(define (cross-file-helper [x : i64]) : i64 (+ x 1))
(define (test-only-helper) : i64 3)
"
    "(cfg test (te"
    "st \"test-only\" (test-only-helper)))"))

(define (selfhost-lint-package-dead-entry-source) : String
  "(define (main) : i64 42)
(define (test-reached-helper) : i64 7)
(define (unused-entry-helper) : i64 9)")

(define (selfhost-lint-package-dead-manifest-root-source) : String
  "(define (manifest-entry) : i64 (manifest-helper))
(define (manifest-helper) : i64 7)
(define (manifest-unused) : i64 9)")

(define (selfhost-lint-package-dead-manifest-root-manifest) : String
  "case|lint-root-fixture|src/manifest_api.tl|assembly|skip|direct
lint-root|manifest-entry
contains|_tl_manifest_entry:
end
")

(define (selfhost-lint-package-dead-explicit-root-source) : String
  "(define (retained-api-with-extra) : i64 1)
;; lint-allow: dead-code
(define (retained-api) : i64 (retained-helper))
(define (retained-helper) : i64 7)
(define (explicit-unused) : i64 9)")

(define (selfhost-lint-package-dead-cfg-source) : String
  "(define (main) : i64
  (+ (cfg embedded-stdlib-tlci (embedded-helper) 1)
     (cfg compile-profile
       (profile-mode-helper)
       (ordinary-mode-helper))))
(cfg embedded-stdlib-tlci
  (define (embedded-helper) : i64 1))
(cfg embedded-stdlib-tlci
  (define (embedded-unused) : i64 2))
(cfg compile-profile
  (define (profile-helper) : i64 1))
(cfg compile-profile-summary
  (define (profile-summary-helper) : i64 1))
(cfg compile-profile
  (define (profile-mode-helper) : i64
    (cfg compile-profile-summary
      (profile-summary-helper)
      (profile-helper))))
(cfg compile-profile
  (define (profile-unused) : i64 2))
(cfg lint-fixture-experimental
  (define (experimental-helper) : i64 9))
(define (ordinary-mode-helper) : i64 1)
(define (ordinary-unused) : i64 0)")

(define (selfhost-lint-package-dead-platform-cfg-source) : String
  "(define (main) : i64
  (cfg compile-profile (profile-clock) 42))
(cfg compile-profile
  (define profile-clock-storage : i64 0))
(cfg compile-profile
  (define (profile-clock) : i64
    (cfg windows 0 profile-clock-storage)))")

(define (selfhost-lint-package-dead-qualified-left-source) : String
  "(module left)
(define (helper) : i64 1)")

(define (selfhost-lint-package-dead-qualified-right-source) : String
  "(module right)
(define (live) : i64 (helper))
(define (helper) : i64 2)")

(define (selfhost-lint-package-dead-moduleless-left-source) : String
  "(define (live) : i64 (helper))
(define (helper) : i64 1)
(define (unused) : i64 11)")

(define (selfhost-lint-package-dead-moduleless-right-source) : String
  "(define (live) : i64 (helper))
(define (helper) : i64 2)
(define (unused) : i64 12)")

;; Number of findings reported for `source` (after derived-form-origin +
;; suppression filtering), via the public source-lint path.
(define (selfhost-lint-source-finding-count [source : String]) : i64
  (lint_core.lint-findings-count
    (selfhost-lint-source-with-roots
      "lint_driver_self_test.tl"
      source
      (lint_svec.new))))

(define (selfhost-lint-findings-rule-count-from
  [findings : (& findings lint_core.LintFindings)]
  [rule-id : (& rule-id str)]
  [count : i64]) : i64
  (for [index (iterator.range 0 findings.len)]
    (let
      [finding : (& findings lint_core.LintFinding)
        (& (array-ref findings.slots index))]
      (set!
        count
        (if (string.eq (& finding.rule-id) rule-id)
          (+ count 1)
          count))))
  count)

(define (selfhost-lint-findings-rule-count
  [findings : (& findings lint_core.LintFindings)]
  [rule-id : (& rule-id str)]) : i64
  (selfhost-lint-findings-rule-count-from findings rule-id 0))

(define (selfhost-lint-source-rule-count
  [source : (& source str)]
  [rule-id : (& rule-id str)]) : i64
  (let
    [arg
      (selfhost-lint-source-with-roots
        "lint_driver_self_test.tl"
        source
        (lint_svec.new))]
    (selfhost-lint-findings-rule-count arg rule-id)))

(define (selfhost-lint-source-unused-import-count [source : (& source str)]) : i64
  (selfhost-lint-source-rule-count
    source
    (lint_core.lint-rule-unused-import-id)))

(define (selfhost-lint-unused-import-finding-ok?
  [findings : (& findings lint_core.LintFindings)]) : bool
  (if (= findings.len 0)
    false
    (let
      [finding : (& findings lint_core.LintFinding)
        (& (array-ref findings.slots 0))]
      (and
        (= findings.len 1)
        (> (cast finding.span.start-line : i64) 0)
        (string.eq (& finding.rule-id) (lint_core.lint-rule-unused-import-id))))))

(define (selfhost-lint-unused-imports-self-test) : i64
  (let
    [unused : lint_core.LintFindings
      (selfhost-lint-source-with-roots
        "lint_driver_self_test.tl"
        "(import pkg.data)
(define (main) : i64 42)"
        (lint_svec.new))]
    [unused-explicit-alias : lint_core.LintFindings
      (selfhost-lint-source-with-roots
        "lint_driver_self_test.tl"
        "(import pkg.data as d)
(define (main) : i64 42)"
        (lint_svec.new))]
    (cond
      [(not (selfhost-lint-unused-import-finding-ok? unused)) 30]
      [(not (selfhost-lint-unused-import-finding-ok? unused-explicit-alias)) 31]
      [(!=
          (selfhost-lint-source-finding-count
            "(import pkg.data)
(define (main) : i64 (data.value))")
          0)
        32]
      [(!=
          (selfhost-lint-source-finding-count
            "(import pkg.data)
(define (main) : i64 (pkg.data.value))")
          0)
        33]
      [(!=
          (selfhost-lint-source-finding-count
            "(import pkg.data as d)
(define (main) : i64 (d.value))")
          0)
        34]
      [(!=
          (selfhost-lint-source-finding-count
            "(import pkg.data as _data)
(define (main) : i64 42)")
          0)
        35]
      [(!=
          (selfhost-lint-source-finding-count
            "(import pkg.data)
(define (keep [item : data.Item]) : data.Item item)")
          0)
        37]
      [(!=
          (selfhost-lint-source-finding-count
            "(import pkg.data)
(define (read [x : data.Maybe]) : i64
  (match x
    [(data.Maybe.Some y) y]
    [_ 0]))")
          0)
        38]
      [(!=
          (selfhost-lint-source-finding-count
            "(import pkg.macros)
(pkg.macros.emit i64)")
          0)
        40]
      [(!=
          (selfhost-lint-source-finding-count
            ";; lint-allow: unused-import
(import pkg.data)
(define (main) : i64 42)")
          0)
        41]
      [(!=
          (selfhost-lint-source-finding-count
            "(import stdlib.core_macros as core)
(define (check [flag : bool]) : bool (core/and flag true))")
          0)
        43]
      [(!=
          (selfhost-lint-source-unused-import-count
            "(import stdlib.string)
(define (main) : i64
  (begin
    (string-length \"abc\")
    (string-ref \"abc\" 0)
    (char-at \"abc\" 0)
    (eq \"a\" \"b\")
    (string-eq \"a\" \"b\")
    (string=? \"a\" \"b\")
    (string-append \"a\" \"b\")
    (string-concat \"a\" \"b\")
    42))")
          0)
        44]
      [(!=
          (selfhost-lint-source-unused-import-count
            "(import stdlib.string as s)
(define (main) : i64 (string-length \"abc\"))")
          0)
        45]
      [(!=
          (selfhost-lint-source-unused-import-count
            "(import stdlib.string)
(define (string-length [text : String]) : i64 1)
(define (main) : i64 (string-length \"abc\"))")
          1)
        46]
      [(!=
          (selfhost-lint-source-unused-import-count
            "(import stdlib.string)
(define (main [string-length : (-> String i64)]) : i64
  (string-length \"abc\"))")
          1)
        47]
      [(!=
          (selfhost-lint-source-unused-import-count
            "(import stdlib.string)
(define (main) : i64
  (let
    [string-length : (-> String i64)
      (lambda ([text : String]) : i64 1)]
    (string-length \"abc\")))")
          1)
        48]
      [(!=
          (selfhost-lint-source-unused-import-count
            "(import stdlib.string)
(define (main) : i64
  ((lambda ([string-length : (-> String i64)]) : i64
    (string-length \"abc\"))
   (lambda ([text : String]) : i64 1)))")
          1)
        49]
      [(!=
          (selfhost-lint-source-unused-import-count
            "(import stdlib.string)
(define (main) : String (trim \" abc \"))")
          1)
        50]
      [(!=
          (selfhost-lint-source-unused-import-count
            "(import stdlib.string)
(define (main) : i64 (string->int \"42\"))")
          1)
        51]
      [(!=
          (selfhost-lint-source-unused-import-count
            "(module first)
(import stdlib.string)
(define (main) : i64 (string-length \"abc\"))
(module second)
(define (string-length) : i64 42)")
          0)
        52]
      [(!=
          (selfhost-lint-source-unused-import-count
            "(module first)
(import stdlib.string)
(define (main) : i64 42)
(module second)
(define (other) : i64 (string-length \"abc\"))")
          1)
        53]
      [(not
          (and
            (lint_core.lint-stdlib-string-module-name?
              "C:/repo/stdlib/string.tl")
            (lint_core.lint-stdlib-string-module-name?
              "C:\\repo\\stdlib\\string.tl")
            (not
              (lint_core.lint-stdlib-string-module-name?
                "C:/repo/other/string.tl"))))
        54]
      [else 42])))

;; Unused-import findings for selected-item and wildcard imports (#7971).
;; `(import m.item)` parses like a dotted module path; the driver resolves it,
;; so these sources select real stdlib items. A selected item is used by its
;; bare alias; a module alias is not. A wildcard cannot be attributed from the
;; importing file, so it is never reported.
(define (selfhost-lint-import-form-ok?
  [source : String]
  [unused : i64]
  [redundant : i64]) : bool
  (and
    (= (selfhost-lint-source-unused-import-count (& source)) unused)
    (=
      (selfhost-lint-source-rule-count
        source
        (lint_core.lint-rule-redundant-import-alias-id))
      redundant)))

(define (selfhost-lint-unused-item-message-ok?
  [source : String]
  [expected : String]) : bool
  (match (lint_core_tests.lint-findings-get
    (selfhost-lint-source-with-roots
      "lint_driver_self_test.tl"
      source
      (lint_svec.new))
    0)
    [(Some finding) (string.eq finding.message expected)]
    [(No) false]))

(define (selfhost-lint-import-forms-self-test) : i64
  (cond
    [(not
        (selfhost-lint-import-form-ok?
          "(import stdlib.profile.now-ms)\n(define (main) : i64 (now-ms))"
          0
          0))
      100]
    [(not
        (selfhost-lint-import-form-ok?
          "(import stdlib.profile.now-ms as clock)\n(define (main) : i64 (clock))"
          0
          0))
      101]
    [(not
        (selfhost-lint-import-form-ok?
          "(import stdlib.byte_buf.ByteBuf)\n(define (size [b : ByteBuf]) : i64 0)"
          0
          0))
      102]
    [(not
        (selfhost-lint-import-form-ok?
          "(import stdlib.profile.now-ms)\n(define (main) : i64 42)"
          1
          0))
      103]
    [(not
        (selfhost-lint-import-form-ok?
          "(import stdlib.profile.now-ms as clock)\n(define (main) : i64 (let [now-ms : i64 1] now-ms))"
          1
          0))
      104]
    [(not
        (selfhost-lint-import-form-ok?
          "(import stdlib.string.substring)\n(define (main) : i64 (string-length \"abc\"))"
          1
          0))
      105]
    [(not
        (selfhost-lint-import-form-ok?
          "(import stdlib.profile.now-ms as now-ms)\n(define (main) : i64 (now-ms))"
          0
          1))
      106]
    [(not
        (selfhost-lint-import-form-ok?
          "(import stdlib.profile.*)\n(define (main) : i64 (now-ms))"
          0
          0))
      107]
    [(not
        (selfhost-lint-import-form-ok?
          "(import stdlib.profile.*)\n(define (main) : i64 42)"
          0
          0))
      108]
    [(not
        (selfhost-lint-import-form-ok?
          "(import stdlib.profile)\n(define (main) : i64 (profile.now-ms))"
          0
          0))
      109]
    [(not
        (selfhost-lint-import-form-ok?
          "(import stdlib.profile)\n(define (main) : i64 (let [profile : i64 1] profile))"
          1
          0))
      110]
    [(not
        (selfhost-lint-unused-item-message-ok?
          "(import stdlib.profile.now-ms)\n(define (main) : i64 42)"
          "unused import: item now-ms from stdlib.profile is never referenced"))
      111]
    [(not
        (selfhost-lint-unused-item-message-ok?
          "(import stdlib.profile.now-ms as clock)\n(define (main) : i64 42)"
          "unused import: item now-ms as clock from stdlib.profile is never referenced"))
      112]
    [(not
        (selfhost-lint-unused-item-message-ok?
          "(import stdlib.profile as prof)\n(define (main) : i64 42)"
          "unused import: module alias prof from stdlib.profile is never referenced"))
      113]
    [else 42]))

(define (selfhost-lint-package-dead-code-fixture-decls
  [source-a : (& source-a str)]
  [source-b : (& source-b str)]
  [kind : (& compiler_load.CompilerPkgKind)]) : lint_driver.SelfhostLintDeadDecls
  (let
    [visible-root : bool
      (lint_driver.selfhost-lint-package-dead-visible-root? kind)]
    [reportable : bool
      (lint_driver.selfhost-lint-package-dead-reportable? kind)]
    [scan-a : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        (lint_driver.SelfhostLintDeadScan
          false
          (lint_driver.selfhost-lint-dead-decls-empty)
          (lint_svec.new))
        "pkg/a.tl"
        (string.copy source-a)
        visible-root
        reportable
        (& (lint_driver.selfhost-lint-default-invocation true)))]
    [scan-b : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        scan-a
        "pkg/b.tl"
        (string.copy source-b)
        visible-root
        reportable
        (& (lint_driver.selfhost-lint-default-invocation true)))]
    [scan : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-package-dead-add-kind-roots scan-b kind)]
    (lint_driver.selfhost-lint-dead-mark-roots-from scan.decls scan.roots 0)))

(define (selfhost-lint-package-dead-code-test-root-fixture-decls) : lint_driver.SelfhostLintDeadDecls
  (let
    [entry-source : String (selfhost-lint-package-dead-entry-source)]
    [test-source : String "(define (main) : i64 (test-reached-helper))"]
    [scan-entry : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        (lint_driver.SelfhostLintDeadScan
          false
          (lint_driver.selfhost-lint-dead-decls-empty)
          (lint_svec.new))
        "pkg/src/main.tl"
        entry-source
        false
        true
        (& (lint_driver.selfhost-lint-default-invocation true)))]
    [scan-test : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        scan-entry
        "pkg/src/tests/entry_smoke.tl"
        test-source
        false
        false
        (& (lint_driver.selfhost-lint-default-invocation true)))]
    [scan : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-package-dead-add-kind-roots
        scan-test
        (& compiler_load.CompilerPkgKind.CompilerPkgKindBin))]
    (lint_driver.selfhost-lint-dead-mark-roots-from scan.decls scan.roots 0)))

(define (selfhost-lint-package-dead-code-manifest-root-fixture-decls) : lint_driver.SelfhostLintDeadDecls
  (let
    [manifest-dir : String "pkg"]
    [path : String
      (compiler_load.compiler-load-normalize-path
        (compiler_load.compiler-load-join-root-path
          (& manifest-dir)
          "src/manifest_api.tl"))]
    [source : String (selfhost-lint-package-dead-manifest-root-source)]
    [roots : lint_svec.Vec
      (lint_driver.selfhost-lint-dead-manifest-roots
        (selfhost-lint-package-dead-manifest-root-manifest)
        manifest-dir)]
    [scan-source : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        (lint_driver.SelfhostLintDeadScan
          false
          (lint_driver.selfhost-lint-dead-decls-empty)
          (lint_svec.new))
        path
        source
        false
        true
        (& (lint_driver.selfhost-lint-default-invocation true)))]
    [scan : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-add-roots scan-source roots)]
    (lint_driver.selfhost-lint-dead-mark-roots-from scan.decls scan.roots 0)))

(define (selfhost-lint-package-dead-code-explicit-root-fixture-decls) : lint_driver.SelfhostLintDeadDecls
  (let
    [source : String (selfhost-lint-package-dead-explicit-root-source)]
    [scan-source : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        (lint_driver.SelfhostLintDeadScan
          false
          (lint_driver.selfhost-lint-dead-decls-empty)
          (lint_svec.new))
        "pkg/explicit_api.tl"
        source
        false
        true
        (& (lint_driver.selfhost-lint-default-invocation true)))]
    [scan : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-package-dead-add-kind-roots
        scan-source
        (& compiler_load.CompilerPkgKind.CompilerPkgKindBin))]
    (lint_driver.selfhost-lint-dead-mark-roots-from scan.decls scan.roots 0)))

(define (selfhost-lint-package-dead-code-cfg-fixture-decls) : lint_driver.SelfhostLintDeadDecls
  (let
    [source : String (selfhost-lint-package-dead-cfg-source)]
    [scan-source : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        (lint_driver.SelfhostLintDeadScan
          false
          (lint_driver.selfhost-lint-dead-decls-empty)
          (lint_svec.new))
        "pkg/cfg.tl"
        source
        false
        true
        (& (lint_driver.selfhost-lint-default-invocation true)))]
    [scan : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-package-dead-add-kind-roots
        scan-source
        (& compiler_load.CompilerPkgKind.CompilerPkgKindBin))]
    (lint_driver.selfhost-lint-dead-mark-roots-from scan.decls scan.roots 0)))

(define (selfhost-lint-package-dead-code-platform-cfg-fixture-decls
  [target : target_cfg.CompilerTargetCfg]) : lint_driver.SelfhostLintDeadDecls
  (let
    [source : String (selfhost-lint-package-dead-platform-cfg-source)]
    [cfgs : sym_i64_env.SymI64Env
      (parser.compiler-cfg-union
        (target_cfg.compiler-target-cfgs target (parser.compiler-cfg-empty))
        "compile-profile")]
    [scan-source : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source-with-cfgs
        (lint_driver.SelfhostLintDeadScan
          false
          (lint_driver.selfhost-lint-dead-decls-empty)
          (lint_svec.new))
        "pkg/platform_cfg.tl"
        source
        false
        true
        cfgs)]
    [scan : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-package-dead-add-kind-roots
        scan-source
        (& compiler_load.CompilerPkgKind.CompilerPkgKindBin))]
    (lint_driver.selfhost-lint-dead-mark-roots-from scan.decls scan.roots 0)))

(define (selfhost-lint-package-dead-qualified-import-fixture-decls) : lint_driver.SelfhostLintDeadDecls
  (let
    [left-source : String (selfhost-lint-package-dead-qualified-left-source)]
    [right-source : String (selfhost-lint-package-dead-qualified-right-source)]
    [main-source : String
      "(module main)
(import left)
(import right)
(define (main) : i64 (right.live))"]
    [scan-left : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        (lint_driver.SelfhostLintDeadScan
          false
          (lint_driver.selfhost-lint-dead-decls-empty)
          (lint_svec.new))
        "pkg/left.tl"
        left-source
        false
        true
        (& (lint_driver.selfhost-lint-default-invocation true)))]
    [scan-right : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        scan-left
        "pkg/right.tl"
        right-source
        false
        true
        (& (lint_driver.selfhost-lint-default-invocation true)))]
    [scan-main : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        scan-right
        "pkg/main.tl"
        main-source
        false
        true
        (& (lint_driver.selfhost-lint-default-invocation true)))]
    [scan : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-package-dead-add-kind-roots
        scan-main
        (& compiler_load.CompilerPkgKind.CompilerPkgKindBin))]
    (lint_driver.selfhost-lint-dead-mark-roots-from scan.decls scan.roots 0)))

(define (selfhost-lint-package-dead-moduleless-import-fixture-decls) : lint_driver.SelfhostLintDeadDecls
  (let
    [left-source : String (selfhost-lint-package-dead-moduleless-left-source)]
    [right-source : String (selfhost-lint-package-dead-moduleless-right-source)]
    [main-source : String
      "(import pkg.left as first)
(import pkg.right as second)
(define (main) : i64 (+ (first.live) (second.live)))"]
    [scan-left : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        (lint_driver.SelfhostLintDeadScan
          false
          (lint_driver.selfhost-lint-dead-decls-empty)
          (lint_svec.new))
        "pkg/left.tl"
        left-source
        false
        true
        (& (lint_driver.selfhost-lint-default-invocation true)))]
    [scan-right : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        scan-left
        "pkg/right.tl"
        right-source
        false
        true
        (& (lint_driver.selfhost-lint-default-invocation true)))]
    [scan-main : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        scan-right
        "pkg/main.tl"
        main-source
        false
        true
        (& (lint_driver.selfhost-lint-default-invocation true)))]
    [scan : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-package-dead-add-kind-roots
        scan-main
        (& compiler_load.CompilerPkgKind.CompilerPkgKindBin))]
    (lint_driver.selfhost-lint-dead-mark-roots-from scan.decls scan.roots 0)))

(define (selfhost-lint-dead-index-semantics-fixture-ok?) : bool
  (let
    [inv : lint_driver.SelfhostLintInvocation
      (lint_driver.selfhost-lint-default-invocation true)]
    [src-a : String
      "(module dup_a)
(define (shared) : i64 1)
(define (root-dup) : i64 2)
(define (scoped-dup) : i64 3)
(define (dead-a) : i64 4)"]
    [src-b : String
      "(module dup_b)
(define (shared) : i64 10)
(define (root-dup) : i64 20)
(define (scoped-dup) : i64 30)"]
    [src-entry : String "(module entry)
(define (main) : i64 (shared))"]
    [scan0 : lint_driver.SelfhostLintDeadScan
      (lint_driver.SelfhostLintDeadScan
        false
        (lint_driver.selfhost-lint-dead-decls-empty)
        (lint_svec.new))]
    [scan1 : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        scan0
        "pkg/dup_a.tl"
        (string.copy (& src-a))
        false
        true
        (& inv))]
    [scan2 : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        scan1
        "pkg/dup_b.tl"
        (string.copy (& src-b))
        false
        true
        (& inv))]
    [scan2b : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-source
        scan2
        "pkg/entry.tl"
        (string.copy (& src-entry))
        false
        true
        (& inv))]
    [scan3 : lint_driver.SelfhostLintDeadScan
      (lint_driver.selfhost-lint-dead-scan-add-root
        (lint_driver.selfhost-lint-dead-scan-add-root
          (lint_driver.selfhost-lint-package-dead-add-kind-roots
            scan2b
            (& compiler_load.CompilerPkgKind.CompilerPkgKindBin))
          "root-dup")
        (lint_driver.selfhost-lint-dead-source-root "pkg/dup_b.tl" "scoped-dup"))]
    [decls : lint_driver.SelfhostLintDeadDecls
      (lint_driver.selfhost-lint-dead-mark-roots-from scan3.decls scan3.roots 0)]
    [first-shared : i64
      (lint_driver.selfhost-lint-dead-decls-index-of (& decls) "shared")]
    [key-b-shared : i64
      (lint_driver.selfhost-lint-dead-decls-index-of-key
        (& decls)
        "dup_b/shared")]
    [key-a-root : i64
      (lint_driver.selfhost-lint-dead-decls-index-of-key
        (& decls)
        "dup_a/root-dup")]
    [key-b-root : i64
      (lint_driver.selfhost-lint-dead-decls-index-of-key
        (& decls)
        "dup_b/root-dup")]
    [key-a-scoped : i64
      (lint_driver.selfhost-lint-dead-decls-index-of-key
        (& decls)
        "dup_a/scoped-dup")]
    [key-b-scoped : i64
      (lint_driver.selfhost-lint-dead-decls-index-of-key
        (& decls)
        "dup_b/scoped-dup")]
    ;; Unqualified `shared` marks only the first match (dup_a); `root-dup` marks
    ;; all matches (both files); source-root `scoped-dup` marks only dup_b.
    (and
      decls.indexed
      (= first-shared 0)
      (> key-b-shared first-shared)
      (__tl-project-field
        (lint_driver.selfhost-lint-dead-decls-ref (& decls) first-shared)
        root)
      (not
        (__tl-project-field
          (lint_driver.selfhost-lint-dead-decls-ref (& decls) key-b-shared)
          root))
      (__tl-project-field
        (lint_driver.selfhost-lint-dead-decls-ref (& decls) key-a-root)
        root)
      (__tl-project-field
        (lint_driver.selfhost-lint-dead-decls-ref (& decls) key-b-root)
        root)
      (not
        (__tl-project-field
          (lint_driver.selfhost-lint-dead-decls-ref (& decls) key-a-scoped)
          root))
      (__tl-project-field
        (lint_driver.selfhost-lint-dead-decls-ref (& decls) key-b-scoped)
        root)
      (=
        (selfhost-lint-package-dead-count-for-source
          "pkg/dup_a.tl"
          src-a
          (& decls))
        2)
      (=
        (selfhost-lint-package-dead-count-for-source
          "pkg/dup_b.tl"
          src-b
          (& decls))
        1))))

(define (selfhost-lint-package-dead-import-closure-fixture-ok?) : bool
  ;; Seed persistent intern arena bump bytes before the dead-code scan; checking
  ;; bump-byte reclamation instead of raw arena handle inequality avoids OS
  ;; VirtualAlloc/mmap ABA address reuse across multiple resets.
  (for [_ (iterator.range 0 1024)]
    (ci.intern-persistent-copy
      "lint_dead_closure_arena_probe_0123456789abcdef0123456789abcdef"))
  (let
    [bump-before : i64
      (allocation_profile.compiler-allocation-profile-arena-bump-bytes
        (ci.intern-persistent-arena-handle))]
    [root : String "target/lint_dead_root_import_closure"]
    [src-dir : String
      (compiler_load.compiler-load-join-root-path (& root) "src")]
    [test-dir : String
      (compiler_load.compiler-load-join-root-path (& src-dir) "tests")]
    [manifest-path : String
      (compiler_load.compiler-load-join-root-path (& root) "typelisp.pkg")]
    [main-path : String
      (compiler_load.compiler-load-join-root-path (& src-dir) "main.tl")]
    [core-path : String
      (compiler_load.compiler-load-join-root-path (& src-dir) "core.tl")]
    [test-path : String
      (compiler_load.compiler-load-join-root-path
        (& test-dir)
        "imported_smoke.tl")]
    [second-test-path : String
      (compiler_load.compiler-load-join-root-path
        (& test-dir)
        "second_imported_smoke.tl")]
    (compiler_load.compiler-load-test-mkdir (& root))
    (compiler_load.compiler-load-test-mkdir (& src-dir))
    (compiler_load.compiler-load-test-mkdir (& test-dir))
    (selfhost-lint-write-text
      manifest-path
      "(package
  (name \"lint-dead-root-import-closure\")
  (version \"1\")
  (kind \"bin\"))")
    (selfhost-lint-write-text
      main-path
      "(import core)
(define (main) : i64
  (core.core-entry))")
    (selfhost-lint-write-text
      core-path
      "(define (core-entry) : i64 7)
(define (core-test-helper) : i64 42)
(define (core-second-test-helper) : i64 43)
(define (core-unused) : i64 13)")
    (selfhost-lint-write-text
      test-path
      "(import core)
(define (main) : i64
  (core.core-test-helper))")
    (selfhost-lint-write-text
      second-test-path
      "(import core)
(define (main) : i64
  (core.core-second-test-helper))")
    (match (package_source_core.package-source-discover-for
      "lint"
      manifest-path
      true)
      [(Err _) false]
      [(Ok source-set)
        (match (lint_driver.selfhost-lint-package-dead-sources
          (& source-set)
          (& (lint_svec.new))
          (& (lint_driver.selfhost-lint-default-invocation true)))
          [(Err _) false]
          [(Ok dead-source-set)
            (let
              [source-count : i64 (lint_svec.len (& dead-source-set.sources))]
              [roots : lint_svec.Vec
                (lint_driver.selfhost-lint-package-import-roots
                  (&
                    (lint_driver.selfhost-lint-package-entry-path
                      (& source-set)))
                  (& source-set.manifest-dir)
                  (& (lint_svec.new)))]
              [dead-decls : lint_driver.SelfhostLintDeadDecls
                (match (lint_driver.selfhost-lint-package-dead-code
                  dead-source-set
                  (& roots)
                  (& source-set.manifest.kind)
                  (& (lint_driver.selfhost-lint-default-invocation true)))
                  [(Ok decls) decls]
                  [(Err _) (return false)])]
              [bump-after : i64
                (allocation_profile.compiler-allocation-profile-arena-bump-bytes
                  (ci.intern-persistent-arena-handle))]
              [core-count : i64
                (selfhost-lint-package-dead-count-for-source
                  (compiler_load.compiler-load-normalize-path core-path)
                  (byte_buf.to-string (io.read-file core-path))
                  dead-decls)]
              (and
                (lint_svec.contains?
                  (& roots)
                  (compiler_load.compiler-load-normalize-path src-dir))
                (< bump-after bump-before)
                (= source-count 4)
                (= core-count 1)))])])))

(define (selfhost-lint-package-dead-code-self-test) : i64
  (let
    [source-a : String (selfhost-lint-package-dead-source-a)]
    [source-b : String (selfhost-lint-package-dead-source-b)]
    [cfg-source : String (selfhost-lint-package-dead-cfg-source)]
    [bin-decls : lint_driver.SelfhostLintDeadDecls
      (selfhost-lint-package-dead-code-fixture-decls
        (& source-a)
        (& source-b)
        (& compiler_load.CompilerPkgKind.CompilerPkgKindBin))]
    [lib-decls : lint_driver.SelfhostLintDeadDecls
      (selfhost-lint-package-dead-code-fixture-decls
        (& source-a)
        (& source-b)
        (& compiler_load.CompilerPkgKind.CompilerPkgKindLib))]
    [bin-count-a : i64
      (selfhost-lint-package-dead-count-for-source
        "pkg/a.tl"
        (& source-a)
        bin-decls)]
    [bin-count-b : i64
      (selfhost-lint-package-dead-count-for-source
        "pkg/b.tl"
        (& source-b)
        bin-decls)]
    [lib-count-a : i64
      (selfhost-lint-package-dead-count-for-source
        "pkg/a.tl"
        source-a
        lib-decls)]
    [lib-count-b : i64
      (selfhost-lint-package-dead-count-for-source
        "pkg/b.tl"
        source-b
        lib-decls)]
    [test-root-decls : lint_driver.SelfhostLintDeadDecls
      (selfhost-lint-package-dead-code-test-root-fixture-decls)]
    [test-root-count : i64
      (selfhost-lint-package-dead-count-for-source
        "pkg/src/main.tl"
        (selfhost-lint-package-dead-entry-source)
        test-root-decls)]
    [manifest-root-source : String
      (selfhost-lint-package-dead-manifest-root-source)]
    [manifest-root-decls : lint_driver.SelfhostLintDeadDecls
      (selfhost-lint-package-dead-code-manifest-root-fixture-decls)]
    [manifest-root-count : i64
      (selfhost-lint-package-dead-count-for-source
        (compiler_load.compiler-load-normalize-path
          (compiler_load.compiler-load-join-root-path
            "pkg"
            "src/manifest_api.tl"))
        manifest-root-source
        manifest-root-decls)]
    [explicit-root-source : String
      (selfhost-lint-package-dead-explicit-root-source)]
    [explicit-root-decls : lint_driver.SelfhostLintDeadDecls
      (selfhost-lint-package-dead-code-explicit-root-fixture-decls)]
    [explicit-root-count : i64
      (selfhost-lint-package-dead-count-for-source
        "pkg/explicit_api.tl"
        explicit-root-source
        explicit-root-decls)]
    [cfg-bin-decls : lint_driver.SelfhostLintDeadDecls
      (selfhost-lint-package-dead-code-cfg-fixture-decls)]
    [cfg-bin-count : i64
      (selfhost-lint-package-dead-count-for-source
        "pkg/cfg.tl"
        cfg-source
        cfg-bin-decls)]
    [ordinary-mode-index : i64
      (lint_driver.selfhost-lint-dead-decls-index-of
        (& cfg-bin-decls)
        "ordinary-mode-helper")]
    [platform-cfg-source : String
      (selfhost-lint-package-dead-platform-cfg-source)]
    [platform-linux-decls : lint_driver.SelfhostLintDeadDecls
      (selfhost-lint-package-dead-code-platform-cfg-fixture-decls Linux)]
    [platform-windows-decls : lint_driver.SelfhostLintDeadDecls
      (selfhost-lint-package-dead-code-platform-cfg-fixture-decls Windows)]
    [platform-linux-count : i64
      (selfhost-lint-package-dead-count-for-source
        "pkg/platform_cfg.tl"
        (& platform-cfg-source)
        platform-linux-decls)]
    [platform-windows-count : i64
      (selfhost-lint-package-dead-count-for-source
        "pkg/platform_cfg.tl"
        platform-cfg-source
        platform-windows-decls)]
    [platform-windows-storage-index : i64
      (lint_driver.selfhost-lint-dead-decls-index-of
        (& platform-windows-decls)
        "profile-clock-storage")]
    [qualified-import-decls : lint_driver.SelfhostLintDeadDecls
      (selfhost-lint-package-dead-qualified-import-fixture-decls)]
    [qualified-left-count : i64
      (selfhost-lint-package-dead-count-for-source
        "pkg/left.tl"
        (selfhost-lint-package-dead-qualified-left-source)
        qualified-import-decls)]
    [qualified-right-count : i64
      (selfhost-lint-package-dead-count-for-source
        "pkg/right.tl"
        (selfhost-lint-package-dead-qualified-right-source)
        qualified-import-decls)]
    [moduleless-import-decls : lint_driver.SelfhostLintDeadDecls
      (selfhost-lint-package-dead-moduleless-import-fixture-decls)]
    [moduleless-left-count : i64
      (selfhost-lint-package-dead-count-for-source
        "pkg/left.tl"
        (selfhost-lint-package-dead-moduleless-left-source)
        moduleless-import-decls)]
    [moduleless-right-count : i64
      (selfhost-lint-package-dead-count-for-source
        "pkg/right.tl"
        (selfhost-lint-package-dead-moduleless-right-source)
        moduleless-import-decls)]
    [finding : lint_core.LintFinding
      (lint_core.lint-dead-code-finding "unused" (lint_core.lint-no-span))]
    [finding-message : String finding.message]
    [dead-suggestion : String (lint_core.lint-rule-dead-code-suggestion)]
    [private-needle : String "private"]
    [export-needle : String "export"]
    (cond
      [(!= bin-count-a 1) 50]
      [(!= bin-count-b 0) 51]
      [(!= lib-count-a 0) 52]
      [(!= lib-count-b 0) 53]
      [(!= test-root-count 1) 57]
      [(!= manifest-root-count 1) 62]
      ;; The explicit API and its dependency stay live. The prefix-colliding
      ;; declaration and the unrelated sibling remain dead.
      [(!= explicit-root-count 2) 63]
      ;; Supported embedded-TLCI and profile cfgs reach their live helpers and
      ;; retain one dead declaration each. The ordinary compile-profile
      ;; fallback also stays live. The inactive experimental cfg stays absent;
      ;; the unrelated ordinary bin-local declaration is still dead.
      [(!= cfg-bin-count 3) 61]
      [(or
          (< ordinary-mode-index 0)
          (not
            (__tl-project-field
              (lint_driver.selfhost-lint-dead-decls-ref
                cfg-bin-decls
                ordinary-mode-index)
              root)))
        66]
      ;; Target cfgs remain exact inside the supported compile-profile union.
      ;; Linux retains the profile clock's storage edge; Windows selects the
      ;; zero-valued clock arm and reports that profile-only storage as dead.
      [(!= platform-linux-count 0) 67]
      [(or
          (!= platform-windows-count 1)
          (< platform-windows-storage-index 0)
          (__tl-project-field
            (lint_driver.selfhost-lint-dead-decls-ref
              platform-windows-decls
              platform-windows-storage-index)
            root))
        68]
      [(not (selfhost-lint-package-dead-import-closure-fixture-ok?)) 58]
      [(not (selfhost-lint-dead-index-semantics-fixture-ok?)) 69]
      [(!= qualified-left-count 1) 59]
      [(!= qualified-right-count 0) 60]
      ;; Moduleless dotted imports use their path-derived default aliases.
      ;; Duplicate declaration/helper names in both imported modules remain
      ;; distinct, while each unrelated sibling remains dead.
      [(!= moduleless-left-count 1) 64]
      [(!= moduleless-right-count 1) 65]
      [(not
          (string.eq
            (lint_core.lint-rule-message (lint_core.lint-rule-dead-code-id))
            (lint_core.lint-rule-dead-code-message)))
        54]
      [(string.contains (& finding-message) (& private-needle)) 55]
      [(string.contains (& dead-suggestion) (& export-needle)) 56]
      [else 42])))

(define (selfhost-lint-unused-assignment-self-test) : i64
  (let
    [rule : String (lint_core.lint-rule-unused-assignment-id)]
    (cond
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : i64
  (let
    [x : i64 1]
    (begin
      (set! x 2)
      x)))"
            (& rule))
          1)
        50]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : i64
  (let
    [x : i64 0]
    (begin
      (set! x (+ x 1))
      (set! x 2)
      x)))"
            (& rule))
          1)
        51]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : i64
  (let
    [x : i64 1]
    (begin
      (set! x (+ x 1))
      x)))"
            (& rule))
          0)
        52]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main [flag : bool]) : i64
  (let
    [x : i64 1]
    (begin
      (if flag
        (set! x 2)
        unit)
      (set! x 3)
      x)))"
            (& rule))
          0)
        53]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : i64
  (let
    [_x : i64 1]
    (begin
      (set! _x 2)
      _x)))"
            (& rule))
          0)
        54]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : i64
  (let
    ;; lint-allow: unused-assignment
    [x : i64 1]
    (begin
      (set! x 2)
      x)))"
            (& rule))
          0)
        55]
      [(not
          (string.eq
            (lint_core.lint-rule-message rule)
            (lint_core.lint-rule-unused-assignment-message)))
        56]
      [else 42])))

(define (selfhost-lint-single-element-array-cell-self-test) : i64
  (let
    [rule : String (lint_core.lint-rule-single-element-array-cell-id)]
    (cond
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : i64
  (let
    [cur : (Array i64 1) (array 0)]
    (begin
      (set! (array-ref cur 0) 3)
      (array-ref cur 0))))"
            (& rule))
          1)
        60]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (read-cell [cur : (Array i64 1)]) : i64
  (array-ref cur 0))"
            (& rule))
          1)
        61]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : i64
  (let
    [cur : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (begin
      (set! (array-ref cur 0) 3)
      (array-ref cur 0))))"
            (& rule))
          1)
        62]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : i64
  (let
    [cur : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (begin
      (set! (array-ref cur 0) 3)
      (array-ref cur 0))))"
            (& rule))
          1)
        63]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : i64
  (let
    [cur : (Array i64 2) (array 1 2)]
    (array-ref cur 1)))"
            (& rule))
          0)
        64]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main [index : i64]) : i64
  (let
    [cur : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (array-ref cur index)))"
            (& rule))
          0)
        65]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (use-array [items : (__tl_dyn-array i64)]) : i64
  (array-length items))
(define (main) : i64
  (let
    [cur : (__tl_dyn-array i64) (__tl_make-array i64 1)]
    (use-array cur)))"
            (& rule))
          0)
        66]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : String
  (let
    [cur : (Array String 1) (array \"x\")]
    (array-ref cur 0)))"
            (& rule))
          0)
        67]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : i64
  (let
    ;; lint-allow: single-element-array-cell
    [cur : (Array i64 1) (array 0)]
    (array-ref cur 0)))"
            (& rule))
          0)
        68]
      [(not
          (string.eq
            (lint_core.lint-rule-message rule)
            (lint_core.lint-rule-single-element-array-cell-message)))
        69]
      [else 42])))

(define (selfhost-lint-dynamic-array-literal-self-test) : i64
  (let
    [rule : String (lint_core.lint-rule-prefer-dynamic-array-literal-id)]
    (cond
      [(!=
          (selfhost-lint-source-rule-count
            "(define (make-items [a : i64] [b : i64] [c : i64]) : (__tl_dyn-array i64)
  (let
    [items : (__tl_dyn-array i64) (__tl_make-array i64 3)]
    (begin
      (set! (array-ref items 0) a)
      (set! (array-ref items 1) b)
      (set! (array-ref items 2) c)
      items)))"
            (& rule))
          1)
        140]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (make-items) : (__tl_dyn-array i64)
  (let
    [items : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (begin
      (set! (array-ref items 0) 4)
      (set! (array-ref items 1) 7)
      items)))"
            (& rule))
          1)
        141]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (make-items) : (__tl_dyn-array i64)
  (let
    [items : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (begin
      (set! (array-ref items 0) 4)
      (set! (array-ref items 1) 7)
      (return items))))"
            (& rule))
          1)
        152]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (set-items [result : (__tl_dyn-array i64)]) : unit
  (let
    [items : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (begin
      (set! (array-ref items 0) 4)
      (set! (array-ref items 1) 7)
      (set! result items))))"
            (& rule))
          1)
        153]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (make-items [first : i64] [second : i64]) : (__tl_dyn-array i64)
  (let
    [items : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (begin
      (set! (array-ref items 0) first)
      (set! (array-ref items 1) second)
      items)))"
            (& rule))
          0)
        149]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (make-items) : (__tl_dyn-array i64)
  (let
    [items : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (begin
      (set! (array-ref items 0) 4)
      (array-ref items 0)
      (set! (array-ref items 1) 7)
      items)))"
            (& rule))
          0)
        142]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (make-items [index : i64]) : (__tl_dyn-array i64)
  (let
    [items : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (begin
      (set! (array-ref items index) 4)
      (set! (array-ref items 1) 7)
      items)))"
            (& rule))
          0)
        143]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (make-items) : (__tl_dyn-array i64)
  (let
    [items : (__tl_dyn-array i64) (__tl_make-array i64 3)]
    (begin
      (set! (array-ref items 0) 4)
      (set! (array-ref items 0) 7)
      (set! (array-ref items 2) 9)
      items)))"
            (& rule))
          0)
        150]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (make-items) : (__tl_dyn-array i64)
  (let
    [items : (__tl_dyn-array i64) (__tl_make-array i64 3)]
    (begin
      (set! (array-ref items 0) 4)
      (set! (array-ref items 2) 7)
      (set! (array-ref items 1) 9)
      items)))"
            (& rule))
          0)
        151]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (make-items) : (__tl_dyn-array i64)
  (let
    [items : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (begin
      (set! (array-ref items 0) 4)
      items)))"
            (& rule))
          0)
        144]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (consume [items : (__tl_dyn-array i64)]) : unit unit)
(define (make-items) : (__tl_dyn-array i64)
  (let
    [items : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (begin
      (set! (array-ref items 0) 4)
      (consume items)
      (set! (array-ref items 1) 7)
      items)))"
            (& rule))
          0)
        145]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (make-items) : (__tl_dyn-array i64)
  (let
    ;; lint-allow: prefer-dynamic-array-literal
    [items : (__tl_dyn-array i64) (__tl_make-array i64 2)]
    (begin
      (set! (array-ref items 0) 4)
      (set! (array-ref items 1) 7)
      items)))"
            (& rule))
          0)
        146]
      [(not
          (string.eq
            (lint_core.lint-rule-message (& rule))
            (lint_core.lint-rule-prefer-dynamic-array-literal-message)))
        147]
      [(not
          (string.eq
            (lint_core.lint-rule-suggestion rule)
            (lint_core.lint-rule-prefer-dynamic-array-literal-suggestion)))
        148]
      [else 42])))

;; Compatibility helper retained for the nested-if-ladder metadata shape.
(define (selfhost-lint-reported-finding-ok?
  [findings : (& findings lint_core.LintFindings)]
  [depth : i64]
  [message : String]) : bool
  (if (= findings.len 0)
    false
    (let
      [finding : (& findings lint_core.LintFinding)
        (& (array-ref findings.slots 0))]
      (and
        (= finding.depth depth)
        (> (cast finding.span.start-line : i64) 0)
        (string.eq
          (& finding.rule-id)
          (lint_core.lint-rule-nested-if-ladder-id))
        (string.eq finding.message message)))))

(define (selfhost-lint-nested-let-finding-ok?
  [findings : (& findings lint_core.LintFindings)]) : bool
  (if (= findings.len 0)
    false
    (let
      [finding : (& findings lint_core.LintFinding)
        (& (array-ref findings.slots 0))]
      (and
        (> (cast finding.span.start-line : i64) 0)
        (string.eq (& finding.rule-id) (lint_core.lint-rule-nested-let-id))))))

(define (selfhost-lint-return-path-finding-ok?
  [findings : (& findings lint_core.LintFindings)]) : bool
  (if (= findings.len 0)
    false
    (let
      [finding : (& findings lint_core.LintFinding)
        (& (array-ref findings.slots 0))]
      (and
        (= finding.depth 3)
        (> (cast finding.span.start-line : i64) 0)
        (string.eq
          (& finding.rule-id)
          (lint_core.lint-rule-return-path-chain-id))))))

(define (selfhost-lint-unit-if-finding-ok?
  [findings : (& findings lint_core.LintFindings)]) : bool
  (if (= findings.len 0)
    false
    (let
      [finding : (& findings lint_core.LintFinding)
        (& (array-ref findings.slots 0))]
      (and
        (= finding.depth 1)
        (> (cast finding.span.start-line : i64) 0)
        (string.eq (& finding.rule-id) (lint_core.lint-rule-unit-if-guard-id))))))

(define (selfhost-lint-cascading-and-or-finding-ok?
  [findings : (& findings lint_core.LintFindings)]
  [message : String]) : bool
  (if (= findings.len 0)
    false
    (let
      [finding : (& findings lint_core.LintFinding)
        (& (array-ref findings.slots 0))]
      (and
        (= finding.depth 3)
        (> (cast finding.span.start-line : i64) 0)
        (string.eq
          (& finding.rule-id)
          (lint_core.lint-rule-cascading-and-or-id))
        (string.eq finding.message message)))))

(define (selfhost-lint-transitional-core-macro-finding-ok?
  [findings : (& findings lint_core.LintFindings)]) : bool
  (if (= findings.len 0)
    false
    (let
      [finding : (& findings lint_core.LintFinding)
        (& (array-ref findings.slots 0))]
      (and
        (= findings.len 5)
        (string.eq
          (& finding.rule-id)
          (lint_core.lint-rule-transitional-core-macro-qualifier-id))
        (string.eq
          finding.message
          "transitional core macro qualifier: use when instead of core.when")))))

(define (compiler-lint-driver-self-test) : i64
  (let
    [reported : lint_core.LintFindings
      (selfhost-lint-source-with-roots
        "lint_driver_self_test.tl"
        (selfhost-lint-ladder-source)
        (lint_svec.new))]
    [guard-reported : lint_core.LintFindings
      (selfhost-lint-source-with-roots
        "lint_driver_self_test.tl"
        "(define (check [a : bool] [b : bool] [c : bool]) : i64
  (begin
    (if a
      (return 1)
      (if b
        (return 2)
        (if c
          (return 3)
          unit)))
    42))"
        (lint_svec.new))]
    [return-reported : lint_core.LintFindings
      (selfhost-lint-source-with-roots
        "lint_driver_self_test.tl"
        "(define (check [a : bool] [b : bool] [c : bool]) : i64
  (if a
    (if b
      (if c
        42
        3)
      2)
    1))"
        (lint_svec.new))]
    [all-exit-ladder-reported : lint_core.LintFindings
      (selfhost-lint-source-with-roots
        "lint_driver_self_test.tl"
        "(define (classify [x : i64]) : i64
  (if (= x 0)
    (return 10)
    (if (= x 1)
      (return 20)
      (if (= x 2)
        (return 30)
        (return 0)))))"
        (lint_svec.new))]
    [unit-reported : lint_core.LintFindings
      (selfhost-lint-source-with-roots
        "lint_driver_self_test.tl"
        "(define (check [ok : bool]) : i64
  (begin
    (if ok
      (return 1)
      unit)
    42))"
        (lint_svec.new))]
    [unit-set-reported : lint_core.LintFindings
      (selfhost-lint-source-with-roots
        "lint_driver_self_test.tl"
        "(define (check [ok : bool]) : i64
  (let
    [seen : bool true]
    (begin
      (if (not ok)
        unit
        (set! seen false))
      (if seen 42 0))))"
        (lint_svec.new))]
    [two-reported : lint_core.LintFindings
      (selfhost-lint-source-with-roots
        "lint_driver_self_test.tl"
        "(define (first [x : i64]) : i64
  (if (= x 0)
    0
    (if (= x 1)
      1
      (if (= x 2)
        2
        3))))

(define (second [x : i64]) : i64
  (if (= x 0)
    10
    (if (= x 1)
      20
      (if (= x 2)
        30
        40))))"
        (lint_svec.new))]
    [cascading-and-reported : lint_core.LintFindings
      (selfhost-lint-source-with-roots
        "lint_driver_self_test.tl"
        "(define (check [a : bool] [b : bool] [c : bool]) : bool
  (and a (and b c)))"
        (lint_svec.new))]
    [cascading-or-reported : lint_core.LintFindings
      (selfhost-lint-source-with-roots
        "lint_driver_self_test.tl"
        "(define (check [a : bool] [b : bool] [c : bool]) : bool
  (or (or a b) c))"
        (lint_svec.new))]
    [cascading-core-and-reported : lint_core.LintFindings
      (selfhost-lint-source-with-roots
        "lint_driver_self_test.tl"
        "(define (check [a : bool] [b : bool] [c : bool]) : bool
  (and a (and b c)))"
        (lint_svec.new))]
    [transitional-core-reported : lint_core.LintFindings
      (selfhost-lint-source-with-roots
        "lint_driver_self_test.tl"
        "(define (check [flag : bool]) : i64
  (begin
    (core.when flag unit)
    (core.unless false unit)
    (if (core.and flag (core.or false true))
      (if (core.cond [flag true] [else false]) 42 1)
      1)))"
        (lint_svec.new))]
    (cond
      [(or
          (!= reported.len 1)
          (not
            (selfhost-lint-reported-finding-ok?
              reported
              5
              (lint_core.lint-rule-nested-if-ladder-value-message))))
        1]
      [(or
          (!= guard-reported.len 1)
          (not
            (selfhost-lint-reported-finding-ok?
              guard-reported
              3
              (lint_core.lint-rule-nested-if-ladder-guard-message))))
        70]
      [(!= return-reported.len 1) 9]
      [(not (selfhost-lint-return-path-finding-ok? return-reported)) 10]
      [(!=
          (selfhost-lint-findings-rule-count
            all-exit-ladder-reported
            (lint_core.lint-rule-nested-if-ladder-id))
          0)
        41]
      [(!= unit-reported.len 1) 12]
      [(not (selfhost-lint-unit-if-finding-ok? unit-reported)) 13]
      [(!= unit-set-reported.len 1) 16]
      [(not (selfhost-lint-unit-if-finding-ok? unit-set-reported)) 17]
      [(!= (lint_core.lint-findings-count two-reported) 2) 18]
      [(!= cascading-and-reported.len 1) 20]
      [(not
          (selfhost-lint-cascading-and-or-finding-ok?
            cascading-and-reported
            "cascading and: prefer flat n-ary form (and a b c)"))
        21]
      [(!= cascading-or-reported.len 1) 22]
      [(not
          (selfhost-lint-cascading-and-or-finding-ok?
            cascading-or-reported
            "cascading or: prefer flat n-ary form (or a b c)"))
        23]
      [(!= cascading-core-and-reported.len 1) 24]
      [(not
          (selfhost-lint-cascading-and-or-finding-ok?
            cascading-core-and-reported
            "cascading and: prefer flat n-ary form (and a b c)"))
        25]
      [(!= transitional-core-reported.len 5) 37]
      [(not
          (selfhost-lint-transitional-core-macro-finding-ok?
            transitional-core-reported))
        38]
      [(!=
          (selfhost-lint-source-rule-count
            ";; core.cond in a comment is not an expression call head.
(import stdlib.core_macros as core)
(define core-dot-cond-text : String \"core.cond\")
(define (main) : i64
  (let
    [value : i64 core.cond]
    value))"
            (lint_core.lint-rule-transitional-core-macro-qualifier-id))
          0)
        39]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : i64
  ;; lint-allow: transitional-core-macro-qualifier
  (if (core.cond [true true] [else false]) 42 1))"
            (lint_core.lint-rule-transitional-core-macro-qualifier-id))
          0)
        40]
      [(!=
          (selfhost-lint-source-finding-count
            "(define (check [a : bool] [b : bool] [c : bool]) : bool
  (and a b c))")
          0)
        26]
      [(!=
          (selfhost-lint-source-finding-count
            "(define (check [a : bool] [b : bool] [c : bool]) : bool
  (and a (or b c)))")
          0)
        27]
      [(!=
          (selfhost-lint-source-finding-count
            "(define (check [a : bool] [b : bool] [c : bool]) : bool
  ;; lint-allow: cascading-and-or
  (and a (and b c)))")
          0)
        28]
      [(!=
          (selfhost-lint-source-finding-count
            "(define (check [a : bool] [b : bool] [c : bool]) : i64
  ;; lint-allow: return-path-chain
  (if a
    (if b
      (if c
        42
        3)
      2)
    1))")
          0)
        11]
      [(!=
          (selfhost-lint-source-finding-count
            "(define (check [ok : bool]) : i64
  (begin
    ;; lint-allow: unit-if-guard
    (if ok
      (return 1)
      unit)
    42))")
          0)
        14]
      [(!=
          (selfhost-lint-source-finding-count
            "(define (check [a : bool] [b : bool]) : i64
  (begin
    (when a (return 1))
    (unless b (return 2))
    42))")
          0)
        15]
      [(!=
          (selfhost-lint-source-rule-count
            (selfhost-lint-redundant-divergence-padding-source)
            (lint_core.lint-rule-redundant-divergence-padding-id))
          4)
        29]
      [(!=
          (selfhost-lint-source-finding-count
            (selfhost-lint-redundant-divergence-padding-source))
          4)
        30]
      [(!=
          (selfhost-lint-source-finding-count
            "(define (main [flag : bool]) : i64
  (if flag
    (io.panic \"stop\")
    4))")
          0)
        31]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : i64
  (begin
    ;; lint-allow: redundant-divergence-padding
    (io.panic \"stop\")
    ;; lint-allow: unreachable-code
    0))"
            (lint_core.lint-rule-redundant-divergence-padding-id))
          0)
        32]
      [(!=
          (selfhost-lint-source-finding-count
            (selfhost-lint-suppressed-ladder-source))
          0)
        3]
      [(!=
          (selfhost-lint-source-finding-count
            (selfhost-lint-wrong-allow-ladder-source))
          1)
        4]
      [(!= (selfhost-lint-source-finding-count (selfhost-lint-clean-source)) 0)
        5]
      [(not
          (selfhost-lint-nested-let-finding-ok?
            (&
              (selfhost-lint-source-with-roots
                "lint_driver_self_test.tl"
                "(define (main) : i64
  (let
    [a : i64 1]
    (let
      [b : i64 (+ a 1)]
      (+ a b))))"
                (lint_svec.new)))))
        9]
      [(!=
          (selfhost-lint-source-finding-count
            "(define (main) : i64
  (let
    [a : i64 1]
    (let
      [a : i64 (+ a 1)]
      a)))")
          0)
        10]
      [(!=
          (selfhost-lint-source-finding-count
            "(define (main) : i64
  (let
    [a : i64 1]
    (begin
      (let [b : i64 (+ a 1)] b)
      a)))")
          0)
        11]
      [(!=
          (selfhost-lint-source-finding-count
            "(define (main) : i64
  ;; lint-allow: nested-let
  (let
    [a : i64 1]
    (let
      [b : i64 (+ a 1)]
      (+ a b))))")
          0)
        12]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : i64
  (begin 42))"
            (lint_core.lint-rule-single-begin-id))
          1)
        33]
      [(!=
          (selfhost-lint-source-finding-count
            "(define (main) : i64
  (begin
    unit
    42))")
          0)
        34]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : i64
  (begin
    (cfg compile-profile (io.panic \"profile\"))
    42))"
            (lint_core.lint-rule-single-begin-id))
          0)
        36]
      [(!=
          (selfhost-lint-source-rule-count
            "(define (main) : i64
  ;; lint-allow: single-begin
  (begin 42))"
            (lint_core.lint-rule-single-begin-id))
          0)
        35]
      [(!= (lint_driver.selfhost-lint-enforce-exit true 1) 1) 6]
      [(!= (lint_driver.selfhost-lint-enforce-exit true 0) 0) 7]
      [(!= (lint_driver.selfhost-lint-enforce-exit false 1) 0) 8]
      [(!= (selfhost-lint-batch-self-test) 42) 43]
      [else 42])))

(define (selfhost-lint-surface-summary-from-source [source : String]) : compiler_load.CompilerLoadSurfaceSummary
  (let
    [path : String "target/lint_driver_core_tests/unsafe_surface_lists.tl"]
    (match (parser.parse-ast-source-diagnostic
      (string.copy (& path))
      (& source))
      [(Ok program)
        (match (compiler_load.compiler-load-surface-summary-build
          (& path)
          0
          ""
          (& program)
          0
          false)
          [(Ok summary) summary]
          [(Err _)
            (io.panic
              "lint_driver_core_tests: unsafe-surface summary build failed")])]
      [(Err _) (io.panic "lint_driver_core_tests: unsafe-surface parse failed")])))

(define (selfhost-lint-surface-mark-generated
  [summary : (&mut summary compiler_load.CompilerLoadSurfaceSummary)]
  [generated-name : String]) : unit
  (let
    [count : i64
      (compiler_load.compiler-load-surface-decl-list-count (& summary.decls))]
    (for [index (iterator.range 0 count)]
      (let
        [decl (&mut (array-ref summary.decls.slots index))]
        (when
          (string.eq (ci.intern-str decl.name) generated-name)
          (set! decl.has-generated-meta true))))))

(define (selfhost-lint-unsafe-surface-fact-at-ok?
  [names : (& names lint_driver.SelfhostLintUnsafeSurfaceNames)]
  [index : i64]
  [want : String]
  [unsafe : bool]) : bool
  (let
    [fact : (& names lint_driver.SelfhostLintUnsafeSurfaceName)
      (& (array-ref names.slots index))]
    (and (string.eq fact.name want) (= fact.requires-unsafe unsafe))))

(define (selfhost-lint-unsafe-surface-large-source
  [module-name : String]
  [count : i64]) : String
  (let
    [source : String
      (str_cat.str-cat
        "(module "
        module-name
        ")
(defmacro (ignored-large [x : Expr]) : Expr x)
")]
    (for [index (iterator.range 0 count)]
      (if (= (% index 2) 0)
        (set!
          source
          (str_cat.str-cat
            source
            "(define (bulk-"
            (string.int->string index)
            " [x : i64]) : i64 x)\n"))
        (set!
          source
          (str_cat.str-cat
            source
            "(unsafe (define (bulk-"
            (string.int->string index)
            " [x : i64]) : i64 x))\n"))))
    (str_cat.str-cat source "(define (generated-large [x : i64]) : i64 x)\n")))

(define (selfhost-lint-unsafe-surface-lists-self-test) : i64
  (let
    [empty-source : String "(module surface_lists_empty)"]
    [empty-summary : compiler_load.CompilerLoadSurfaceSummary
      (selfhost-lint-surface-summary-from-source empty-source)]
    [empty-names : lint_driver.SelfhostLintUnsafeSurfaceNames
      (lint_driver.selfhost-lint-unsafe-surface-copy-decls
        (& empty-summary.decls)
        empty-summary.declaration-module-id)]
    [mixed-source : String
      (str_cat.str-cat
        "(module surface_lists_mixed)
(define (safe-one [x : i64]) : i64 x)
(unsafe (define (danger-one [x : i64]) : i64 x))
(defstruct Pair (x i64))
(defenum Mode (Ready) (Waiting))
(defdispatch Select (scalar safe-one) (avx2 safe-one))
(defmacro (ignored [x : Expr]) : Expr x)
"
        "(test hidden unit)
(define value : i64 1)
(define (generated-one [x : i64]) : i64 x)
(module nested.surface_lists
  (define (foreign-one [x : i64]) : i64 x))")]
    [mixed-summary : compiler_load.CompilerLoadSurfaceSummary
      (selfhost-lint-surface-summary-from-source mixed-source)]
    [_mark : unit
      (selfhost-lint-surface-mark-generated
        (&mut mixed-summary)
        "generated-one")]
    [mixed-names : lint_driver.SelfhostLintUnsafeSurfaceNames
      (lint_driver.selfhost-lint-unsafe-surface-copy-decls
        (& mixed-summary.decls)
        mixed-summary.declaration-module-id)]
    [large-source : String
      (selfhost-lint-unsafe-surface-large-source "surface_lists_large" 128)]
    [large-summary : compiler_load.CompilerLoadSurfaceSummary
      (selfhost-lint-surface-summary-from-source large-source)]
    [_mark-large : unit
      (selfhost-lint-surface-mark-generated
        (&mut large-summary)
        "generated-large")]
    [large-names : lint_driver.SelfhostLintUnsafeSurfaceNames
      (lint_driver.selfhost-lint-unsafe-surface-copy-decls
        (& large-summary.decls)
        large-summary.declaration-module-id)]
    (cond
      [(!= empty-names.len 0) 602]
      [(!= mixed-names.len 5) 603]
      [(not
          (selfhost-lint-unsafe-surface-fact-at-ok?
            (& mixed-names)
            0
            "safe-one"
            false))
        605]
      [(not
          (selfhost-lint-unsafe-surface-fact-at-ok?
            (& mixed-names)
            1
            "danger-one"
            true))
        606]
      [(not
          (selfhost-lint-unsafe-surface-fact-at-ok?
            (& mixed-names)
            2
            "Pair"
            false))
        607]
      [(not
          (selfhost-lint-unsafe-surface-fact-at-ok?
            (& mixed-names)
            3
            "Mode"
            false))
        608]
      [(not
          (selfhost-lint-unsafe-surface-fact-at-ok?
            (& mixed-names)
            4
            "Select"
            false))
        609]
      [(!= large-names.len 128) 610]
      [(not
          (selfhost-lint-unsafe-surface-fact-at-ok?
            (& large-names)
            0
            "bulk-0"
            false))
        612]
      [(not
          (selfhost-lint-unsafe-surface-fact-at-ok?
            (& large-names)
            1
            "bulk-1"
            true))
        613]
      [(not
          (selfhost-lint-unsafe-surface-fact-at-ok?
            (& large-names)
            64
            "bulk-64"
            false))
        614]
      [(not
          (selfhost-lint-unsafe-surface-fact-at-ok?
            (& large-names)
            127
            "bulk-127"
            true))
        615]
      [else 42])))

(define (selfhost-lint-unsafe-surface-cache-parse-count) : i64
  lint_driver.selfhost-lint-unsafe-surface-parse-count)

(define (selfhost-lint-unsafe-surface-cache-hit-count) : i64
  lint_driver.selfhost-lint-unsafe-surface-hit-count)

(define (selfhost-lint-unused-unsafe-fallback-count) : i64
  lint_driver.selfhost-lint-unused-unsafe-fallback-file-count)

(define (selfhost-lint-unused-unsafe-surface-required-total) : i64
  lint_driver.selfhost-lint-unused-unsafe-surface-required-count)

(define (selfhost-lint-unused-unsafe-surface-classified-total) : i64
  (+
    lint_driver.selfhost-lint-unused-unsafe-surface-required-count
    lint_driver.selfhost-lint-unused-unsafe-surface-unused-count))

(define (selfhost-lint-source-with-roots-and-all-options
  [path : (& path str)]
  [source : (& source str)]
  [stdlib-roots : lint_svec.Vec]
  [deprecated-string-concat : bool]
  [redundant-function-name : bool]
  [redundant-begin : bool]
  [prefer-dotted-field : bool]
  [name-case : bool]) : lint_core.LintFindings
  ;; Source mode returns policy-neutral findings; like the LSP adapter, drop
  ;; the ones a `lint-allow` line suppresses.
  (let
    [findings
      (lint_driver.selfhost-lint-source-with-roots-and-all-options-with-cfg
        path
        (string.copy source)
        stdlib-roots
        (lint_driver.selfhost-lint-language-cfgs
          (& (lint_driver.selfhost-lint-default-invocation true)))
        deprecated-string-concat
        redundant-function-name
        redundant-begin
        prefer-dotted-field
        name-case)]
    [kept (lint_core.lint-findings-empty)]
    (for [i (iterator.range 0 findings.len)]
      (let
        [finding
          (lint_core.clone-lint-finding (& (array-ref findings.slots i)))]
        (unless
          (lint_driver.selfhost-lint-suppressed?
            source
            (lint_core.clone-lint-finding (& finding)))
          (set! kept (lint_core.lint-findings-add finding kept)))))
    kept))

(define (selfhost-lint-source-with-roots-and-staged-options
  [path : (& path str)]
  [source : (& source str)]
  [stdlib-roots : lint_svec.Vec]
  [deprecated-string-concat : bool]
  [redundant-function-name : bool]
  [prefer-dotted-field : bool]) : lint_core.LintFindings
  (selfhost-lint-source-with-roots-and-all-options
    path
    source
    stdlib-roots
    deprecated-string-concat
    redundant-function-name
    false
    prefer-dotted-field
    false))

(define (selfhost-lint-source-with-roots-and-options
  [path : (& path str)]
  [source : (& source str)]
  [stdlib-roots : lint_svec.Vec]
  [deprecated-string-concat : bool]) : lint_core.LintFindings
  (selfhost-lint-source-with-roots-and-staged-options
    path
    source
    stdlib-roots
    deprecated-string-concat
    false
    false))

(define (selfhost-lint-policy-with-rule-warn [rule-id : String]) : lint_policy.LintPolicyResolution
  (let
    [slots : (__tl_dyn-array lint_policy.LintPolicyAssignment)
      (__tl_make-array
        (lint_policy.lint-policy-rule-assignment
          rule-id
          (Warn)
          (Cli)
          (Exact)
          true
          (lint_policy.lint-policy-origin "test" "test")))]
    (lint_policy.lint-policy-resolve
      (lint_policy.lint-policy-groups-empty)
      (lint_policy.LintPolicyAssignments slots 1))))

(define (selfhost-lint-invocation-with-rule-warn
  [flat-output : bool]
  [rule-id : String]) : lint_driver.SelfhostLintInvocation
  (lint_driver.SelfhostLintInvocation
    (target_cfg.compiler-target-cfg-host)
    (lint_svec.new)
    false
    flat-output
    0
    (selfhost-lint-policy-with-rule-warn rule-id)))

(define (selfhost-lint-source-with-roots-and-policy
  [path : (& path str)]
  [source : (& source str)]
  [stdlib-roots : lint_svec.Vec]
  [policy : (& lint_policy.LintPolicyResolution)]) : lint_core.LintFindings
  (let
    [findings
      (lint_driver.selfhost-lint-source-with-roots-and-cfg-and-policy
        path
        (string.copy source)
        stdlib-roots
        (lint_driver.selfhost-lint-language-cfgs
          (& (lint_driver.selfhost-lint-default-invocation true)))
        policy)]
    [kept (lint_core.lint-findings-empty)]
    (for [i (iterator.range 0 findings.len)]
      (let
        [finding
          (lint_core.clone-lint-finding (& (array-ref findings.slots i)))]
        (unless
          (lint_driver.selfhost-lint-suppressed?
            source
            (lint_core.clone-lint-finding (& finding)))
          (set! kept (lint_core.lint-findings-add finding kept)))))
    kept))

;; Parse `source` (attributed to `path`) and run the lint rules over this source
;; unit only. Imports are linted when their own files are selected by the repo
;; lint gate, so a public driver does not duplicate every imported finding.
(define (selfhost-lint-source-with-roots
  [path : (& path str)]
  [source : (& source str)]
  [stdlib-roots : lint_svec.Vec]) : lint_core.LintFindings
  (selfhost-lint-source-with-roots-and-options path source stdlib-roots false))

(define (selfhost-lint-package-dead-count-for-source-from
  [path : (& path str)]
  [source : (& source str)]
  [items : (& items lint_driver.SelfhostLintDeadDecls)]
  [count : i64]) : i64
  (for [index
    (iterator.range 0 (lint_driver.selfhost-lint-dead-decls-count items))]
    (let
      [decl : lint_driver.SelfhostLintDeadDecl
        (lint_driver.selfhost-lint-dead-decls-ref items index)]
      [next-count : i64
        (if (and
          (string.eq (& decl.path) path)
          decl.reportable
          (not decl.root)
          (not
            (lint_driver.selfhost-lint-suppressed?
              source
              (lint_core.lint-dead-code-finding
                (string.copy (& decl.name))
                decl.span))))
          (+ count 1)
          count)]
      (set! count next-count)))
  count)

(define (selfhost-lint-package-dead-count-for-source
  [path : (& path str)]
  [source : (& source str)]
  [items : (& items lint_driver.SelfhostLintDeadDecls)]) : i64
  (selfhost-lint-package-dead-count-for-source-from path source items 0))

;; Unreachable match arm fixtures (#9530): `St` carries a local `Src` payload.
;; Only one earlier arm alone can make an arm unreachable.
(define (selfhost-lint-unreachable-match-arm-enums) : String
  "(defenum Src (Original) (Mated))
(defenum St (Queenright i64 Src) (Swarm Src Src) (Dead))
")

(define (selfhost-lint-unreachable-match-arm-count [body : String]) : i64
  (selfhost-lint-source-rule-count
    (str_cat.str-cat (selfhost-lint-unreachable-match-arm-enums) body)
    (lint_core.lint-rule-unreachable-match-arm-id)))

(define (selfhost-lint-unreachable-match-arm-message [body : String]) : String
  (let
    [findings : lint_core.LintFindings
      (selfhost-lint-source-with-roots
        "lint_driver_self_test.tl"
        (str_cat.str-cat (selfhost-lint-unreachable-match-arm-enums) body)
        (lint_svec.new))]
    (match (lint_core_tests.lint-findings-get findings 0)
      [(Some finding) (string.copy (& finding.message))]
      [(No) ""])))

(define (selfhost-lint-unreachable-match-arm-self-test) : i64
  (cond
    ;; r05: an exact duplicate of an earlier covering arm.
    [(not
        (string.eq
          (selfhost-lint-unreachable-match-arm-message
            "(define (r05 [s : St]) : i64
  (match s
    [(Queenright d _) d]
    [(Queenright d _) (+ d 1)]
    [_ 0]))")
          "unreachable match arm: arm 1 (line 5) already matches every value this arm matches"))
      1]
    ;; r04: arms that only together enumerate every `Src` payload are not
    ;; reported, since that needs the payload's type.
    [(!=
        (selfhost-lint-unreachable-match-arm-count
          "(define (r04 [s : St]) : i64
  (match s
    [(Queenright d (Original)) d]
    [(Queenright d (Mated)) (+ d 1)]
    [(Queenright d _) (+ d 2)]
    [_ 0]))")
        0)
      2]
    ;; Or-patterns: an earlier alternative covers, or every later one is.
    [(!=
        (selfhost-lint-unreachable-match-arm-count
          "(define (alternatives [s : St]) : i64
  (match s
    [(or (Dead) (Queenright _ (Original))) 0]
    [(Queenright 1 (Original)) 1]
    [(Queenright _ (Mated)) 2]
    [(or (Dead) (Queenright 3 (Original))) 3]
    [_ 4]))")
        2)
      3]
    [(!=
        (selfhost-lint-unreachable-match-arm-count
          "(define (alternatives [s : St]) : i64
  (match s
    [(Queenright d (or (Original) (Mated))) d]
    [(Queenright d (Mated)) (+ d 1)]
    [_ 0]))")
        1)
      4]
    ;; Named fields pair up by name; arm 4 asks less than arm 3.
    [(!=
        (selfhost-lint-unreachable-match-arm-count
          "(defstruct P (x i64) (y Src))
(defenum E (A P) (B))
(define (named [e : E]) : i64
  (match e
    [(A (P [x 1] [y])) 0]
    [(A (P [y (Original)] [x 1])) 1]
    [(A (P [y (Mated)] & _)) 2]
    [(A (P [x a] & _)) a]
    [(A (P [y b] [x a])) (+ a 1)]
    [_ 5]))")
        2)
      41]
    ;; Nested payloads compare slot by slot; arm 4 is covered only by the
    ;; arms before it together, so it is not reported.
    [(!=
        (selfhost-lint-unreachable-match-arm-count
          "(define (nested [s : St]) : i64
  (match s
    [(Swarm (Original) _) 1]
    [(Swarm (Mated) (Original)) 2]
    [(Swarm (Mated) (Mated)) 3]
    [(Swarm _ _) 4]
    [(Swarm (Mated) _) 5]
    [_ 0]))")
        1)
      5]
    ;; A refutable literal payload covers only that literal.
    [(!=
        (selfhost-lint-unreachable-match-arm-count
          "(define (literal [s : St]) : i64
  (match s
    [(Queenright 1 _) 1]
    [(Queenright 2 (Original)) 2]
    [(Queenright d _) d]
    [(Queenright 1 (Mated)) 3]
    [_ 0]))")
        1)
      6]
    ;; Distinct variants and partial enumerations stay reachable.
    [(!=
        (selfhost-lint-unreachable-match-arm-count
          "(define (distinct [s : St]) : i64
  (match s
    [(Queenright d (Original)) d]
    [(Swarm _ _) 1]
    [(Queenright d _) d]
    [(Dead) 0]))")
        0)
      7]
    ;; A top-level scrutinee's enum is never enumerated: only a payload slot's
    ;; declared type tells which enum's variant list applies.
    [(!=
        (selfhost-lint-unreachable-match-arm-count
          "(define (top [s : Src]) : i64
  (match s
    [(Original) 0]
    [(Mated) 1]
    [_ 2]))")
        0)
      8]
    ;; A non-enum scrutinee: a literal covers only itself.
    [(!=
        (selfhost-lint-unreachable-match-arm-count
          "(define (ints [x : i64]) : i64
  (match x
    [1 1]
    [2 2]
    [_ 0]))
(define (repeated [x : i64]) : i64
  (match x
    [1 1]
    [2 2]
    [1 3]
    [_ 0]))")
        1)
      9]
    [(!=
        (selfhost-lint-unreachable-match-arm-count
          "(define (suppressed [s : St]) : i64
  (match s
    [(Queenright d _) d]
    ;; lint-allow: unreachable-match-arm
    [(Queenright d _) (+ d 1)]
    [_ 0]))")
        0)
      10]
    ;; An unqualified variant name resolves by the scrutinee's type, so a
    ;; local enum sharing the name says nothing about an imported payload.
    [(!=
        (selfhost-lint-unreachable-match-arm-count
          "(import other)
(defenum Tone (Red) (Green))
(defenum Local (Fill Tone))
(define (paint [p : other.Paint]) : i64
  (match p
    [(Fill (Red)) 1]
    [(Fill (Green)) 2]
    [(Fill _) 3]
    [(Empty) 4]))")
        0)
      11]
    [else 42]))

;; LF and CRLF each end one line (#11031): dead-code and the syntax lints
;; report the same positions, and `lint-allow` reads the line above. A raw bare
;; `\r` is rejected by lexing instead of ending a line.
(define (selfhost-lint-line-terminator-source [eol : (& eol str)]) : String
  (str_cat.str-cat
    "(define (main) : i64 0)"
    eol
    "(define (unused-eol-helper [x : i64]) : bool"
    eol
    "  (not (= x 1)))"
    eol))

(define (selfhost-lint-dead-span-is?
  [decls : (& decls lint_driver.SelfhostLintDeadDecls)]
  [name : (& name str)]
  [line : i64]
  [col : i64]) : bool
  (let
    [found : bool false]
    (for [index
      (iterator.range 0 (lint_driver.selfhost-lint-dead-decls-count decls))]
      (let
        [decl : lint_driver.SelfhostLintDeadDecl
          (lint_driver.selfhost-lint-dead-decls-ref decls index)]
        (when
          (and
            (string.eq (& decl.name) name)
            (= (ast.ast-source-span-start-line decl.span) line)
            (= (ast.ast-source-span-start-col decl.span) col))
          (set! found true))))
    found))

(define (selfhost-lint-finding-span-is?
  [findings : (& findings lint_core.LintFindings)]
  [rule-id : String]
  [line : i64]
  [col : i64]) : bool
  (let
    [found : bool false]
    (for [index (iterator.range 0 findings.len)]
      (let
        [finding : (& findings lint_core.LintFinding)
          (& (array-ref findings.slots index))]
        (when
          (and
            (string.eq (& finding.rule-id) (& rule-id))
            (= (cast finding.span.start-line : i64) line)
            (= (cast finding.span.start-col : i64) col))
          (set! found true))))
    found))

(define (selfhost-lint-line-terminator-positions-ok? [eol : (& eol str)]) : bool
  (let
    [source : String (selfhost-lint-line-terminator-source eol)]
    [decls : lint_driver.SelfhostLintDeadDecls
      (selfhost-lint-package-dead-code-fixture-decls
        (string.copy (& source))
        (selfhost-lint-clean-source)
        (& compiler_load.CompilerPkgKind.CompilerPkgKindBin))]
    [policy : lint_policy.LintPolicyResolution
      (selfhost-lint-policy-with-rule-warn
        (lint_core.lint-rule-noncanonical-boolean-expression-id))]
    [findings : lint_core.LintFindings
      (selfhost-lint-source-with-roots-and-policy
        "lint_driver_self_test.tl"
        source
        (lint_svec.new)
        (& policy))]
    (and
      (selfhost-lint-dead-span-is? (& decls) "unused-eol-helper" 2 1)
      (selfhost-lint-finding-span-is?
        (& findings)
        (lint_core.lint-rule-noncanonical-boolean-expression-id)
        3
        3))))

;; Dead-code findings left after `lint-allow` in `source`, as `pkg/a.tl`.
(define (selfhost-lint-line-terminator-dead-count [source : String]) : i64
  (selfhost-lint-package-dead-count-for-source
    "pkg/a.tl"
    (string.copy (& source))
    (&
      (selfhost-lint-package-dead-code-fixture-decls
        source
        (selfhost-lint-clean-source)
        (& compiler_load.CompilerPkgKind.CompilerPkgKindBin)))))

(define (selfhost-lint-bare-cr-rejected? [source : String]) : bool
  (match (parser.parse-ast-source-diagnostic "pkg/a.tl" (& source))
    [(Err _) true]
    [_ false]))

(define (selfhost-lint-line-terminator-self-test) : i64
  (cond
    [(not (selfhost-lint-line-terminator-positions-ok? "\n")) 1]
    [(not (selfhost-lint-line-terminator-positions-ok? "\r\n")) 2]
    [(not
        (selfhost-lint-bare-cr-rejected?
          "(define (main) : i64 0)\r;; lint-allow: dead-code\n(define (allowed-helper) : i64 1)\n"))
      3]
    ;; A bare CR in a `;` comment cannot hide the form after it.
    [(not
        (selfhost-lint-bare-cr-rejected?
          "; note\r(define (main) : i64 missing)"))
      4]
    [(not
        (selfhost-lint-bare-cr-rejected?
          "(define (main) : i64 0)\n(define (early-helper) : i64 1)\r(define (late-helper) : i64 2) ;; lint-allow: dead-code\n"))
      5]
    ;; CRLF comments still run to their LF and `lint-allow` reads the line above.
    [(!=
        (selfhost-lint-line-terminator-dead-count
          "(define (main) : i64 0)\r\n;; lint-allow: dead-code\r\n(define (allowed-helper) : i64 1)\r\n")
        0)
      6]
    [else 42]))

(define (selfhost-lint-batch-paths-2 [a : String] [b : String]) : lint_svec.Vec
  (let
    [v (lint_svec.new)]
    (lint_svec.push-ref! (&mut v) a)
    (lint_svec.push-ref! (&mut v) b)
    v))

(define (selfhost-lint-batch-paths-3 [a : String] [b : String] [c : String]) : lint_svec.Vec
  (let
    [v (selfhost-lint-batch-paths-2 a b)]
    (lint_svec.push-ref! (&mut v) c)
    v))

(define (selfhost-lint-batch-run-count
  [paths : (& lint_svec.Vec)]
  [enforcing : bool]
  [inv : (& lint_driver.SelfhostLintInvocation)]
  [out-checks : (&mut (__tl_dyn-array i64))]) : i64
  (let
    [before lint_driver.selfhost-lint-check-count]
    [st
      (lint_driver.selfhost-lint-files
        paths
        (lint_svec.new)
        enforcing
        false
        0
        inv)]
    (set!
      (array-ref (deref out-checks) 0)
      (- lint_driver.selfhost-lint-check-count before))
    st))

(define (selfhost-lint-batch-self-test) : i64
  (let
    [inv (lint_driver.selfhost-lint-default-invocation true)]
    [checks (__tl_make-array i64 1)]
    ;; 1 & 2. DAG batch equivalence + both orders ([a,b,c] vs [c,b,a]) in 1 check
    (compiler_load.compiler-load-test-mkdir "target/lint_batch_dag")
    (selfhost-lint-write-text
      "target/lint_batch_dag/a.tl"
      "(module a)
(defenum Tok (:must-use) (Ok))
(define (make-tok) : Tok (Ok))
(define (a-fn) : i64
  (begin
    (make-tok)
    1))")
    (selfhost-lint-write-text
      "target/lint_batch_dag/b.tl"
      "(module b)
(import a)
(define (b-fn) : i64 (+ (a.a-fn) 1))")
    (selfhost-lint-write-text
      "target/lint_batch_dag/c.tl"
      "(module c)
(import b)
(define (main) : i64 (b.b-fn))")
    (let
      [p-fwd
        (selfhost-lint-batch-paths-3
          "target/lint_batch_dag/a.tl"
          "target/lint_batch_dag/b.tl"
          "target/lint_batch_dag/c.tl")]
      [p-rev
        (selfhost-lint-batch-paths-3
          "target/lint_batch_dag/c.tl"
          "target/lint_batch_dag/b.tl"
          "target/lint_batch_dag/a.tl")]
      [st-fwd
        (selfhost-lint-batch-run-count (& p-fwd) true (& inv) (&mut checks))]
      [ck-fwd (array-ref checks 0)]
      [st-rev
        (selfhost-lint-batch-run-count (& p-rev) true (& inv) (&mut checks))]
      [ck-rev (array-ref checks 0)]
      (when (or (!= st-fwd 1) (!= ck-fwd 1)) (return 1))
      (when (or (!= st-rev 1) (!= ck-rev 1)) (return 2)))
    ;; 3. Error-in-root peeling: m3_err fails; clean m0..m2 still batch in 1 check
    (compiler_load.compiler-load-test-mkdir "target/lint_batch_peel")
    (selfhost-lint-write-text
      "target/lint_batch_peel/m0.tl"
      "(module m0)
(define (f0) : i64 1)")
    (selfhost-lint-write-text
      "target/lint_batch_peel/m1.tl"
      "(module m1)
(import m0)
(define (f1) : i64 (+ (m0.f0) 1))")
    (selfhost-lint-write-text
      "target/lint_batch_peel/m2.tl"
      "(module m2)
(import m1)
(define (f2) : i64 (+ (m1.f1) 1))")
    (selfhost-lint-write-text
      "target/lint_batch_peel/m3_err.tl"
      "(module m3_err)
(import m2)
(define (main) : i64 (+ (m2.f2) \"bad\"))")
    (let
      [p-peel
        (selfhost-lint-batch-paths-3
          "target/lint_batch_peel/m0.tl"
          "target/lint_batch_peel/m1.tl"
          "target/lint_batch_peel/m2.tl")]
      (lint_svec.push-ref! (&mut p-peel) "target/lint_batch_peel/m3_err.tl")
      (let
        [st-peel
          (selfhost-lint-batch-run-count (& p-peel) true (& inv) (&mut checks))]
        [ck-peel (array-ref checks 0)]
        ;; 3 checks total (m3_err batch fail + m2..m0 1 batch + m3_err standalone) < 4 files
        (when (or (!= st-peel 0) (!= ck-peel 3)) (return 3))))
    ;; 4. Import cycle fallback: Kahn's rejects cycle, both fall back cleanly
    (compiler_load.compiler-load-test-mkdir "target/lint_batch_cyc")
    (selfhost-lint-write-text
      "target/lint_batch_cyc/x.tl"
      "(module x)
(import y)
(define (fx) : i64 (y.fy))")
    (selfhost-lint-write-text
      "target/lint_batch_cyc/y.tl"
      "(module y)
(import x)
(define (fy) : i64 (x.fx))")
    (let
      [p-cyc
        (selfhost-lint-batch-paths-2
          "target/lint_batch_cyc/x.tl"
          "target/lint_batch_cyc/y.tl")]
      [_st-cyc
        (selfhost-lint-batch-run-count (& p-cyc) false (& inv) (&mut checks))]
      [ck-cyc (array-ref checks 0)]
      (when (!= ck-cyc 2) (return 4)))
    ;; 5. Same-named modules fallback
    (compiler_load.compiler-load-test-mkdir "target/lint_batch_dup")
    (selfhost-lint-write-text
      "target/lint_batch_dup/a.tl"
      "(module same_mod)
(define (fa) : i64 1)")
    (selfhost-lint-write-text
      "target/lint_batch_dup/b.tl"
      "(module same_mod)
(define (fb) : i64 2)")
    (let
      [p-dup
        (selfhost-lint-batch-paths-2
          "target/lint_batch_dup/a.tl"
          "target/lint_batch_dup/b.tl")]
      [st-dup
        (selfhost-lint-batch-run-count (& p-dup) true (& inv) (&mut checks))]
      [ck-dup (array-ref checks 0)]
      (when (or (!= st-dup 0) (!= ck-dup 2)) (return 5)))
    ;; 6. Inline tests fallback: catches must-use inside test declarations
    (compiler_load.compiler-load-test-mkdir "target/lint_batch_tst")
    (selfhost-lint-write-text
      "target/lint_batch_tst/lib.tl"
      "(module lib)
(defenum Tok (:must-use) (Ok))
(define (make-tok) : Tok (Ok))")
    (selfhost-lint-write-text
      "target/lint_batch_tst/with_test.tl"
      (str_cat.str-cat
        "(module with_test)
(import lib)
(define (main) : i64 0)
(te"
        "st t-must-use
  (begin
    (lib.make-tok)
    unit))"))
    (let
      [p-tst
        (selfhost-lint-batch-paths-2
          "target/lint_batch_tst/lib.tl"
          "target/lint_batch_tst/with_test.tl")]
      [st-tst
        (selfhost-lint-batch-run-count (& p-tst) true (& inv) (&mut checks))]
      [ck-tst (array-ref checks 0)]
      (when (or (!= st-tst 1) (!= ck-tst 2)) (return 6)))
    ;; 7. --cfg batching: active cfg checks in 1 check and reports finding; off is clean
    (compiler_load.compiler-load-test-mkdir "target/lint_batch_cfg")
    (selfhost-lint-write-text
      "target/lint_batch_cfg/opt.tl"
      "(module opt)
(defenum Tok (:must-use) (Ok))
(define (make-tok) : Tok (Ok))")
    (selfhost-lint-write-text
      "target/lint_batch_cfg/main.tl"
      "(module main)
(cfg feat (import opt))
(define (main) : i64
  (begin
    (cfg feat (opt.make-tok))
    0))")
    (let
      [p-cfg
        (selfhost-lint-batch-paths-2
          "target/lint_batch_cfg/opt.tl"
          "target/lint_batch_cfg/main.tl")]
      [inv-on (lint_driver.selfhost-lint-default-invocation true)]
      (lint_svec.push-ref! (&mut inv-on.cfgs) "feat")
      (let
        [st-on
          (selfhost-lint-batch-run-count
            (& p-cfg)
            true
            (& inv-on)
            (&mut checks))]
        [ck-on (array-ref checks 0)]
        [st-off
          (selfhost-lint-batch-run-count (& p-cfg) true (& inv) (&mut checks))]
        (when (or (!= st-on 1) (!= ck-on 1)) (return 7))
        (when (!= st-off 0) (return 8))))
    ;; 8. Embedded/TLI stdlib shadowing: note-paths skips <embedded-stdlib>: & <tli-stdlib>:
    (let
      [decl-paths (ast.ast-decl-path-list-new)]
      [noted (lint_str_i64_map.with-capacity 8)]
      (ast.ast-decl-path-list-push-with-owner-and-provenance-id
        (&mut decl-paths)
        "stdlib/string.tl"
        (ci.intern "stdlib/string.tl")
        (ci.intern "<embedded-stdlib>:stdlib/string.tl"))
      (ast.ast-decl-path-list-push-with-owner-id
        (&mut decl-paths)
        "<embedded-stdlib>:stdlib/math.tl"
        (ci.intern "<embedded-stdlib>:stdlib/math.tl"))
      (ast.ast-decl-path-list-push-with-owner-and-provenance-id
        (&mut decl-paths)
        "stdlib/io.tl"
        (ci.intern "stdlib/io.tl")
        (ci.intern "<tli-stdlib>:stdlib/io.tl"))
      (ast.ast-decl-path-list-push-with-owner-id
        (&mut decl-paths)
        "target/lint_batch_dag/a.tl"
        (ci.intern "target/lint_batch_dag/a.tl"))
      (lint_driver.selfhost-lint-batch-note-paths! (& decl-paths) (&mut noted))
      (when
        (or
          (lint_str_i64_map.contains-borrowed? (& noted) "stdlib/string.tl")
          (lint_str_i64_map.contains-borrowed?
            (& noted)
            "<embedded-stdlib>:stdlib/math.tl")
          (lint_str_i64_map.contains-borrowed? (& noted) "stdlib/io.tl")
          (not
            (lint_str_i64_map.contains-borrowed?
              (& noted)
              "target/lint_batch_dag/a.tl")))
        (return 9)))
    ;; 9. --extra-tli disables batching so local files are checked individually
    (compiler_load.compiler-load-test-mkdir "target/lint_batch_tli")
    (let
      [recs (__tl_make-array tli.TliModuleRecord 1)]
      [cfgs (lint_driver.selfhost-lint-language-cfgs (& inv))]
      [cfg-digest (tli_hydrate.tli-hydrate-cfg-digest cfgs)]
      (set!
        (array-ref recs 0)
        (tli.TliModuleRecord
          "unused_tli_stub"
          "target/lint_batch_tli/stub.tl"
          (make-array u8 32)
          cfg-digest
          0
          (__tl_make-array tli.TliImport 0)
          (__tl_make-array String 0)
          (__tl_make-array tli.TliTypeDecl 0)
          (__tl_make-array tli.TliFnDecl 0)
          (tli.tli-fn-rows-empty)
          (__tl_make-array tli.TliValueDecl 0)
          (__tl_make-array tli.TliMacroHandle 0)
          (__tl_make-array tli.TliDispatchDecl 0)
          (__tl_make-array tli.TliType 0)
          (__tl_make-array (__tl_dyn-array i64) 0)
          -1
          (__tl_make-array i64 0)
          (__tl_make-array (__tl_dyn-array tli.TliGlobalWrite) 0)
          (__tl_make-array tli.TliGeneratedRow 0)
          (__tl_make-array tli.TliGlobalWrite 0)
          (tli.tli-template-payload-empty)))
      (let
        [encoded
          (tli_codec.tli-encode-bundle
            (&
              (tli.TliBundle
                0
                (build_id.compiler-build-producer-identity)
                (tli_cli.tli-sysroot-target-triple
                  (target_cfg.compiler-target-cfg-host))
                recs
                (__tl_make-array tli.TliCompactGlobal 0)
                (__tl_make-array tli.TliCompactBodyEntry 0))))]
        [buf (byte_buf.from-array encoded)]
        [tli-paths (cli_option.compiler-invocation-paths)]
        [p-tli
          (selfhost-lint-batch-paths-3
            "target/lint_batch_dag/a.tl"
            "target/lint_batch_dag/b.tl"
            "target/lint_batch_dag/c.tl")]
        (io.write-file
          "target/lint_batch_tli/stub.tli"
          (byte_buf.as-bytes (& buf)))
        (set! tli-paths.extra-tli-select-cfg true)
        (lint_svec.push-ref!
          (&mut tli-paths.extra-tli-paths)
          "target/lint_batch_tli/stub.tli")
        (let
          [sess (compiler_load.compiler-command-session-enter (& tli-paths))]
          [st-tli
            (selfhost-lint-batch-run-count (& p-tli) true (& inv) (&mut checks))]
          [ck-tli (array-ref checks 0)]
          [_fin (compiler_load.compiler-command-session-finish sess 0)]
          (when (or (!= st-tli 1) (!= ck-tli 3)) (return 10)))))
    ;; 10. --manual-result-propagation disables batching and avoids double-count
    (compiler_load.compiler-load-test-mkdir "target/lint_batch_mrp")
    (selfhost-lint-write-text
      "target/lint_batch_mrp/a.tl"
      "(module a)
(defenum Res (:must-use) (Ok i64) (Err i64))
(define (make-res) : Res (Ok 1))
(define (prop [r : Res]) : Res
  (match r
    [(Ok v) (Ok v)]
    [(Err e) (Err e)]))
(define (a-fn) : i64
  (begin
    (make-res)
    1))")
    (selfhost-lint-write-text
      "target/lint_batch_mrp/b.tl"
      "(module b)
(import a)
(define (main) : i64 (a.a-fn))")
    (let
      [inv-mrp (lint_driver.selfhost-lint-default-invocation true)]
      [p-mrp
        (selfhost-lint-batch-paths-2
          "target/lint_batch_mrp/a.tl"
          "target/lint_batch_mrp/b.tl")]
      (set!
        inv-mrp.policy
        (lint_policy.lint-policy-legacy-resolution
          false
          false
          false
          true
          false
          false))
      (lint_manual_result.manual-result-reset-summary!)
      (let
        [st-mrp
          (selfhost-lint-batch-run-count
            (& p-mrp)
            true
            (& inv-mrp)
            (&mut checks))]
        [ck-mrp (array-ref checks 0)]
        [mrp-files lint_manual_result.manual-result-file-total]
        [mrp-cands lint_manual_result.manual-result-candidate-total]
        [mrp-finds lint_manual_result.manual-result-finding-total]
        (lint_manual_result.manual-result-reset-summary!)
        (when
          (or
            (!= st-mrp 1)
            (!= ck-mrp 2)
            (!= mrp-files 2)
            (!= mrp-cands 1)
            (!= mrp-finds 1))
          (return 11))))
    42))