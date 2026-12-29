;; One process exercises several header requests. Keep this sequence separate
;; from the goldens so both suites fit the compile-profile stderr budget.
(import stdlib.io)
(import stdlib.fs)
(import stdlib.byte_buf)
(import stdlib.test)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.vector)
(import (vector.vector String) as svec)
(import compiler_abi)
(import compiler_diagnostic as cdiag)
(import compiler_diagnostic_tests as cdiag_tests)
(import compiler_ffi_abi as abi)
(import compiler_target_cfg_core as target_cfg)
(import header_cli_core as header_cli)
(import compiler_cfg_core as cfg_core)
(import compiler_check_core as check_core)
(import compiler_intern as ci)
(import compiler_load as cload)
(import sym_i64_env)

(define (header-test-names [name : String]) : svec.Vec
  (let
    [names : svec.Vec (svec.new)]
    (svec.push-ref! (&mut names) name)
    names))

(define (header-test-render [table : (& abi.FfiAbiTable)]) : String
  (str_cat.str-cat
    (header_cli.header-output table false)
    "\n--ABI--\n"
    (header_cli.header-output table true)))

(define (header-test-both-with-cfgs
  [source : String]
  [cfg-names : svec.Vec]
  [target : target_cfg.CompilerTargetCfg]) : String
  (match (header_cli.header-table-from-source
    "fixture.tl"
    source
    (svec.new)
    cfg-names
    target)
    [(Ok table) (header-test-render (& table))]
    [(Err diagnostics)
      (io.panic
        (cdiag.compiler-diagnostic-render
          (cdiag.compiler-diagnostic-list-ref (& diagnostics) 0)))]))

(define (header-test-invalid [source : String]) : String
  (match (header_cli.header-table-from-source
    "fixture.tl"
    source
    (svec.new)
    (svec.new)
    target_cfg.CompilerTargetCfg.Linux)
    [(Ok _) (io.panic "invalid export accepted")]
    [(Err diagnostics)
      (test.assert-true
        (= (cdiag.compiler-diagnostic-list-count diagnostics) 1)
        "one invalid export")
      (let
        [diag (cdiag.compiler-diagnostic-list-ref (& diagnostics) 0)]
        (str_cat.str-cat
          "!"
          (string.int->string (cdiag.compiler-diagnostic-line diag))
          ": "
          (cdiag.compiler-diagnostic-message diag)
          "\n"))]))

;; Repeated same-process calls must reset interners before rebuilding cfg
;; keys and generated vector modules. Witness a bang macro, a cfg-gated export,
;; target selection, a second element family, and repeated invalid recovery.
(test
  header-repeats-generic-instantiation-with-cfg-and-target-resets
  (let
    [push-src : String
      "(import stdlib.vector)\n(import (vector.vector i64 core) as ivec)\n(define (gen-add [x : i64])\n  (:c-export \"gen_add\") : i64\n  (let\n    [v : ivec.Vec (ivec.new)]\n    (ivec.push! v x)\n    (ivec.len (& v))))\n(cfg header-feature (define (feature-add [x : i64])\n  (:c-export \"feature_add\") : i64 x))\n(cfg target-linux (define (linux-add [x : i64])\n  (:c-export \"linux_add\") : i64 x))\n(cfg target-windows (define (windows-add [x : i64])\n  (:c-export \"windows_add\") : i64 x))\n(define (main) : i64 0)\n"]
    [push-ref-src : String
      "(import stdlib.vector)\n(import (vector.vector i64 core) as ivec)\n(define (gen-add [x : i64])\n  (:c-export \"gen_add\") : i64\n  (let\n    [v : ivec.Vec (ivec.new)]\n    (ivec.push-ref! (&mut v) x)\n    (ivec.len (& v))))\n(define (main) : i64 0)\n"]
    [other-src : String
      "(import stdlib.vector)\n(import (vector.vector i32 core) as ivec)\n(define (gen-add [x : i32])\n  (:c-export \"gen_add\") : i64\n  (let\n    [v : ivec.Vec (ivec.new)]\n    (ivec.push-ref! (&mut v) x)\n    (cast (ivec.len (& v)) : i64)))\n(define (main) : i64 0)\n"]
    [bad-src : String
      "(import stdlib.vector)\n(import (vector.vector i32 core) as i32vec)\n(define (gen-bad [s : String])\n  (:c-export \"gen_bad\") : i64\n  (let\n    [v : i32vec.Vec (i32vec.new)]\n    (i32vec.len (& v))))\n(define (main) : i64 0)\n"]
    [a1 : String
      (header-test-both-with-cfgs
        (string.copy (& push-ref-src))
        (svec.new)
        target_cfg.CompilerTargetCfg.Linux)]
    [a2 : String
      (header-test-both-with-cfgs
        (string.copy (& push-ref-src))
        (svec.new)
        target_cfg.CompilerTargetCfg.Linux)]
    [b : String
      (header-test-both-with-cfgs
        (string.copy (& other-src))
        (svec.new)
        target_cfg.CompilerTargetCfg.Linux)]
    [a3 : String
      (header-test-both-with-cfgs
        (string.copy (& push-ref-src))
        (svec.new)
        target_cfg.CompilerTargetCfg.Linux)]
    (test.assert-string-eq (& a2) (& a1) "push-ref! repeated header and ABI")
    (test.assert-string-eq (& a3) (& a1) "A/B/A restores exact header and ABI")
    (test.assert-true
      (string.contains (& a1) "int64_t gen_add(int64_t);")
      (string.copy (& a1)))
    (test.assert-true
      (string.contains (& a1) "target linux-x86_64")
      (string.copy (& a1)))
    (test.assert-true
      (string.contains (& b) "int64_t gen_add(int32_t);")
      (string.copy (& b)))
    (test.assert-true
      (not (string.eq (& a1) (& b)))
      "other element type changes the checked ABI")
    (let
      [enabled : String
        (header-test-both-with-cfgs
          (string.copy (& push-src))
          (header-test-names "header-feature")
          target_cfg.CompilerTargetCfg.Linux)]
      [disabled : String
        (header-test-both-with-cfgs
          (string.copy (& push-src))
          (svec.new)
          target_cfg.CompilerTargetCfg.Linux)]
      [reenabled : String
        (header-test-both-with-cfgs
          (string.copy (& push-src))
          (header-test-names "header-feature")
          target_cfg.CompilerTargetCfg.Linux)]
      [windows : String
        (header-test-both-with-cfgs
          (string.copy (& push-src))
          (header-test-names "header-feature")
          target_cfg.CompilerTargetCfg.Windows)]
      (test.assert-string-eq
        (& reenabled)
        (& enabled)
        "cfg enabled/disabled/enabled stability")
      (test.assert-true
        (string.contains (& enabled) "int64_t feature_add(int64_t);")
        (string.copy (& enabled)))
      (test.assert-true
        (and
          (string.contains (& disabled) "int64_t gen_add(int64_t);")
          (string.contains (& disabled) "target linux-x86_64")
          (string.contains (& disabled) "int64_t linux_add(int64_t);")
          (not (string.contains (& disabled) "windows_add"))
          (not (string.contains (& disabled) "feature_add")))
        (string.copy (& disabled)))
      (test.assert-true
        (string.contains (& enabled) "int64_t linux_add(int64_t);")
        (string.copy (& enabled)))
      (test.assert-true
        (not (string.contains (& enabled) "windows_add"))
        (string.copy (& enabled)))
      (test.assert-true
        (string.contains (& windows) "target windows-x86_64")
        (string.copy (& windows)))
      (test.assert-true
        (string.contains (& windows) "int64_t feature_add(int64_t);")
        (string.copy (& windows)))
      (test.assert-true
        (string.contains (& windows) "windows_add")
        (string.copy (& windows)))
      (test.assert-true
        (not (string.contains (& windows) "linux_add"))
        (string.copy (& windows)))
      (let
        [bad1 : String (header-test-invalid (string.copy (& bad-src)))]
        [bad2 : String (header-test-invalid (string.copy (& bad-src)))]
        (test.assert-string-eq
          (& bad2)
          (& bad1)
          "repeated invalid generic diagnostic")
        (test.assert-string-eq
          (& bad1)
          "!3: C export `gen_bad`: parameter 1: type `String` has no C ABI form\n"
          "invalid generic diagnostic text")))))

;; Exercise the same argument parser and owner switch as header-run-from.
(define (header-test-command [out : String]) : i64
  (let
    [args (header_cli.header-args 0 6)]
    (svec.push-ref! (&mut args.framed) "tests/integration/ffi_header_basic.tl")
    (svec.push-ref! (&mut args.framed) "--cfg")
    (svec.push-ref! (&mut args.framed) "nested-feature")
    (svec.push-ref! (&mut args.framed) "--emit-abi")
    (svec.push-ref! (&mut args.framed) "--out")
    (svec.push-ref! (&mut args.framed) out)
    (header_cli.header-run-args (&mut args))))

(define (header-test-output-path) : String
  (match (fs.try-mkdir-if-missing "target/exp")
    [(OkIoUnit) unit]
    [(ErrIoUnit error) (io.panic (io.error-message error))])
  (match (fs.try-mkdir-if-missing "target/exp/header-repeat")
    [(OkIoUnit) unit]
    [(ErrIoUnit error) (io.panic (io.error-message error))])
  (str_cat.str-cat
    "target/exp/header-repeat/"
    (string.int->string (fs.process-id))
    ".abi"))

(test
  header-rejects-live-session-before-reset
  (let
    [table (header-test-proof-table)]
    [out (header-test-output-path)]
    [previous (cload.compiler-load-serial-test-session-state)]
    [live (cload.compiler-load-session-state-new)]
    [_install : unit (cload.compiler-load-session-state-use! (& live))]
    [caller : sym_i64_env.SymI64Env
      (target_cfg.compiler-target-cfgs-with-names
        target_cfg.CompilerTargetCfg.Linux
        (header-test-names "caller-feature"))]
    [id : i64 (ci.intern "caller-feature")]
    [generation : i64 (ci.intern-generation)]
    [status (header-test-command (string.copy (& out)))]
    [proof (header-test-direct-proof table)]
    [_reset : unit (header_cli.header-reset-for-expansion!)]
    [answer
      (header_cli.header-table-from-source
        "nested.tl"
        "(define (f) (:c-export \"f\") : i64 1)"
        (svec.new)
        (header-test-names "nested-feature")
        target_cfg.CompilerTargetCfg.Windows)]
    [unchanged : bool
      (and
        (cload.compiler-load-active-session-live?)
        (= (ci.intern-generation) generation)
        (= (ci.intern "caller-feature") id)
        (cfg_core.compiler-cfg-enabled? caller id)
        (not
          (cfg_core.compiler-cfg-enabled? caller (ci.intern "nested-feature"))))]
    (cload.compiler-load-session-state-restore! previous)
    (cload.compiler-load-session-state-retire! (& live))
    (test.assert-true
      (and (= status 1) (not (io.file-exists? out)))
      "nested header command wrote its output")
    (match proof
      [(Ok _) (io.panic "proof reset a live compiler session")]
      [(Err diagnostics)
        (test.assert-string-eq
          (&
            (cdiag.compiler-diagnostic-render
              (cdiag.compiler-diagnostic-list-ref (& diagnostics) 0)))
          "proof.tl:1:1: header-check-return-provenance: standalone resetting compiler entry cannot run inside an active compiler load session"
          "direct proof guard")])
    (test.assert-true
      unchanged
      "header preserved the caller's interned cfg keys")
    (match answer
      [(Ok _) (io.panic "header reset a live compiler session")]
      [(Err diagnostics)
        (test.assert-string-eq
          (&
            (cdiag.compiler-diagnostic-render
              (cdiag.compiler-diagnostic-list-ref (& diagnostics) 0)))
          "nested.tl:1:1: header-table-from-source: standalone resetting compiler entry cannot run inside an active compiler load session"
          "standalone header guard")])))

(define (header-test-interned [text : String]) : String
  (ci.intern-str (ci.intern text)))

;; The entry path, source and both vectors name bytes above the cache floor.
;; The imported module is only available from the supplied directory.
(define (header-test-interned-table) : abi.FfiAbiTable
  (check_core.compiler-check-reset-interns!)
  (let
    [roots : svec.Vec
      (header-test-names (header-test-interned "tests/integration"))]
    (svec.push-ref! (&mut roots) "stdlib")
    (match (header_cli.header-table-from-source
      (header-test-interned "retained-entry.tl")
      (header-test-interned
        "(module alpha)
(import stdlib.module_view_release_b as dep)
(define (ordinary) (:c-export \"ordinary\") : i64 (dep.base))
(cfg header-extra (define (extra) (:c-export \"extra\") : i64 42))")
      roots
      (header-test-names (header-test-interned "header-extra"))
      target_cfg.CompilerTargetCfg.Linux)
      [(Ok table) table]
      [(Err diagnostics)
        (io.panic
          (cdiag.compiler-diagnostic-render
            (cdiag.compiler-diagnostic-list-ref (& diagnostics) 0)))])))

(define (header-test-proof-source) : String
  (header-test-interned
    "(module bravo)
(import stdlib.module_view_release_b as dep)
(defstruct Node (:repr c) (value i64))
(cfg (all target-windows header-proof)
  (define (keep [p : (Ptr Node)]) (:c-export \"keep\") : (Ptr Node) p))"))

(define (header-test-direct-proof [table : abi.FfiAbiTable]) : abi.ResultFfiAbiTable
  (header_cli.header-check-return-provenance
    (header-test-interned "proof.tl")
    (header-test-proof-source)
    (header-test-names (header-test-interned "tests/integration"))
    (header-test-names (header-test-interned "header-proof"))
    compiler_abi.CompilerRegTargetAbi.Windows
    table))

(define (header-test-proof-table) : abi.FfiAbiTable
  (match (header_cli.header-table-from-source
    (header-test-interned "proof.tl")
    (header-test-proof-source)
    (header-test-names (header-test-interned "tests/integration"))
    (header-test-names (header-test-interned "header-proof"))
    target_cfg.CompilerTargetCfg.Windows)
    [(Ok table) table]
    [(Err diagnostics)
      (io.panic
        (cdiag.compiler-diagnostic-render
          (cdiag.compiler-diagnostic-list-ref (& diagnostics) 0)))]))

(define (header-test-proof-diagnostics) : cdiag.CompilerDiagnosticList
  (match (header_cli.header-table-from-source
    (header-test-interned "unsafe-result.tl")
    (header-test-interned
      "(module rejected)
(define (leak) (:c-export \"leak\") : (MutPtr i64)
  (let [x : i64 7] (unsafe (ptr-addr-of x))))")
    (svec.new)
    (svec.new)
    target_cfg.CompilerTargetCfg.Linux)
    [(Ok _) (io.panic "exported a pointer to a local")]
    [(Err diagnostics) diagnostics]))

(test
  header-direct-proof-owns-inputs-across-reset
  (let
    [table (header-test-proof-table)]
    [before (header-test-render (& table))]
    [_reset : unit (check_core.compiler-check-reset-interns!)]
    (match (header-test-direct-proof table)
      [(Ok verified)
        (test.assert-string-eq
          (& (header-test-render (& verified)))
          (& before)
          "direct proof")]
      [(Err diagnostics)
        (io.panic
          (cdiag.compiler-diagnostic-render
            (cdiag.compiler-diagnostic-list-ref (& diagnostics) 0)))])))

(test
  header-command-preserves-cached-standalone-owner
  (let
    [cached (cload.compiler-load-session-cache-enabled?)]
    [out (header-test-output-path)]
    [source : String
      "(import stdlib.vector)
(import (vector.vector i64 core) as v)
(define (add [x : i64]) (:c-export \"add\") : i64
  (let [a : v.Vec (v.new)] (v.push! a x) (v.len (& a))))"]
    (cload.compiler-load-session-cache-enable!)
    (let
      [before
        (header-test-both-with-cfgs
          (string.copy (& source))
          (svec.new)
          target_cfg.CompilerTargetCfg.Linux)]
      [generation (ci.intern-generation)]
      [floor (cload.compiler-load-session-intern-floor-value)]
      [pool (ci.intern-pool-len)]
      [status (header-test-command (string.copy (& out)))]
      (test.assert-true
        (and
          (= status 1)
          (not (io.file-exists? (string.copy (& out))))
          (cload.compiler-load-session-cache-enabled?)
          (> floor 0)
          (= floor (cload.compiler-load-session-intern-floor-value))
          (= pool (ci.intern-pool-len))
          (= generation (ci.intern-generation)))
        "command displaced the cached owner")
      (test.assert-string-eq
        (&
          (header-test-both-with-cfgs
            source
            (svec.new)
            target_cfg.CompilerTargetCfg.Linux))
        (& before)
        "cached table after command"))
    (cload.compiler-load-session-cache-disable-for-test!)
    (test.assert-true
      (= 0 (header-test-command (string.copy (& out))))
      "ordinary header command")
    (test.assert-true
      (string.contains
        (& (byte_buf.to-string (io.read-file (string.copy (& out)))))
        "export function fh_add ")
      "command emitted the ABI")
    (match (fs.try-remove-file (& out))
      [(OkIoUnit) unit]
      [(ErrIoUnit error) (io.panic (io.error-message error))])
    (when cached (cload.compiler-load-session-cache-enable!))))

(test
  header-owns-request-and-retained-results
  (let
    [cached : bool (cload.compiler-load-session-cache-enabled?)]
    (cload.compiler-load-session-cache-enable!)
    (let
      [_warm : String
        (header-test-both-with-cfgs
          "(define (warm) (:c-export \"warm\") : i64 1)"
          (svec.new)
          target_cfg.CompilerTargetCfg.Linux)]
      [first (header-test-interned-table)]
      [before (header-test-render (& first))]
      [proof (header-test-proof-table)]
      [proof-before (header-test-render (& proof))]
      [errors (header-test-proof-diagnostics)]
      [error-before
        (cdiag.compiler-diagnostic-render
          (cdiag.compiler-diagnostic-list-ref (& errors) 0))]
      [_next : String
        (header-test-both-with-cfgs
          "(module delta)\n(define (f) (:c-export \"f\") : i64 7)"
          (svec.new)
          target_cfg.CompilerTargetCfg.Linux)]
      (test.assert-true
        (and
          (string.contains (& before) "module alpha\n")
          (string.contains (& before) "retained-entry.tl\n")
          (string.contains (& before) "export function ordinary ")
          (string.contains (& before) "export function extra "))
        (string.copy (& before)))
      (test.assert-true
        (and
          (string.contains
            (& proof-before)
            "target windows-x86_64\nmodule bravo\n")
          (string.contains (& proof-before) "export function keep ")
          (string.contains (& proof-before) "proof.tl\n"))
        (string.copy (& proof-before)))
      (test.assert-true
        (string.contains
          (& error-before)
          "unsafe-result.tl:2:1: C export `leak`: raw-pointer result is not post-return safe")
        (string.copy (& error-before)))
      (test.assert-string-eq
        (& (header-test-render (& first)))
        (& before)
        "retained module, paths and ABI")
      (test.assert-string-eq
        (& (header-test-render (& proof)))
        (& proof-before)
        "retained pointer proof table")
      (test.assert-string-eq
        (&
          (cdiag.compiler-diagnostic-render
            (cdiag.compiler-diagnostic-list-ref (& errors) 0)))
        (& error-before)
        "retained proof diagnostic"))
    (unless cached (cload.compiler-load-session-cache-disable-for-test!))))

(define (header-test-event-source [_path : (& str)]) : cdiag.CompilerDiagnosticSource
  (cdiag.compiler-diagnostic-source-unavailable))

(define (header-test-event-text [diag : (& cdiag.CompilerDiagnostic)]) : String
  (cdiag_tests.compiler-diagnostic-event-text
    diag
    "typecheck"
    header-test-event-source))

;; A successful later request resets the interner, so the retained event fields
;; must own the macro name instead of borrowing interned text.
(define (header-test-retained-macro-event [label : (& str)]) : unit
  (match (header_cli.header-table-from-source
    "fixture.tl"
    "(defmacro (wrong-probe [x : Expr]) : Expr `(+ ,x false))\n(define (foo [x : i64]) (:c-export \"foo\") : i64 (wrong-probe x))"
    (svec.new)
    (svec.new)
    target_cfg.CompilerTargetCfg.Linux)
    [(Ok _) (io.panic "wanted macro expansion error")]
    [(Err diagnostics)
      (let
        [before : String
          (header-test-event-text
            (cdiag.compiler-diagnostic-list-ref (& diagnostics) 0))]
        [control : cdiag.CompilerDiagnostic
          (cdiag.compiler-diagnostic-copy-ref
            (cdiag.compiler-diagnostic-list-ref (& diagnostics) 0))]
        (match (header_cli.header-table-from-source
          "fixture.tl"
          "(define (f) (:c-export \"f\") : i64 1)"
          (svec.new)
          (svec.new)
          target_cfg.CompilerTargetCfg.Linux)
          [(Ok _) unit]
          [(Err _) (io.panic "wanted successful intervening header request")])
        (let
          [after : String
            (header-test-event-text
              (cdiag.compiler-diagnostic-list-ref (& diagnostics) 0))]
          [control-after : String (header-test-event-text (& control))]
          (test.assert-true
            (string.contains (& before) "\"macro_name\":\"wrong-probe\"")
            (str_cat.str-cat label ": before JSON lacks expected macro_name"))
          (test.assert-true
            (string.contains (& after) "\"macro_name\":\"wrong-probe\"")
            (str_cat.str-cat label ": retained JSON lost expected macro_name"))
          (test.assert-string-eq
            (& after)
            (& before)
            (str_cat.str-cat
              label
              ": retained JSON changed after successful request"))
          (test.assert-string-eq
            (& control-after)
            (& before)
            (str_cat.str-cat
              label
              ": retained JSON differs from independent control"))))]))

(test
  header-retains-owned-macro-name-in-json-events
  (let
    [was-cached : bool (cload.compiler-load-session-cache-enabled?)]
    (cload.compiler-load-session-cache-disable-for-test!)
    (header-test-retained-macro-event "uncached")
    (cload.compiler-load-session-cache-enable!)
    (header-test-retained-macro-event "cached")
    (unless was-cached (cload.compiler-load-session-cache-disable-for-test!))))