;; mir_route_fixture.tl - prove which functions an executable build emits as
;; typed MIR, for scripts/verify-win64-seh-unwind.sh and MIR route inspection.
;;
;; Positional mode (Win64 SEH verifier):
;;   mir_route_fixture <source> <opt-level> <stdlib-root> <object> <symbol>...
;;
;; Inspect mode (Linux/Windows object emission, optional linking of that same
;; object, deterministic TSV report, and legacy-asm fallback cross-check):
;;   mir_route_fixture --inspect --target <linux-x86_64|windows-x86_64>
;;     --opt-level <0|1|2|s> --stdlib-root <dir> --source <file>
;;     --object <obj> [--link <exe>] --report <tsv>
(import build_run_core as build)
(import compiler_backend_state as be_state)
(import compiler_driver_core)
(import compiler_load as load)
(import compiler_x64_mir_object as mir_obj)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as cli_svec)
(import sym_i64_env)

(define (mir-function? [u : (& mir_obj.MirObjectUnit)] [symbol : (& str)]) : bool
  (any? [i (iterator.range 0 u.fn-units.len)]
    (string.eq (& (array-ref u.fn-units.slots i).symbol) symbol)))

(define (parse-inspect-opt-level [value : (& str)]) : i64
  (cond
    [(string.eq value "0") 0]
    [(string.eq value "1") 1]
    [(string.eq value "2") 2]
    [(string.eq value "s") 3]
    [else -1]))

(define (run-inspect-mode) : i64
  (let
    [argc : i64 (io.arg-count)]
    [i : i64 2]
    [target-str : String ""]
    [opt-str : String ""]
    [source : String ""]
    [object : String ""]
    [link-exe : String ""]
    [report : String ""]
    [roots : cli_svec.Vec (cli_svec.new)]
    (while (< i argc)
      (let
        [flag : String (io.arg i)]
        (when
          (>= (+ i 1) argc)
          (io.eprint "mir-route-fixture: missing value for {}\n" flag)
          (return 2))
        (let
          [val : String (io.arg (+ i 1))]
          (cond
            [(string.eq (& flag) "--target") (set! target-str val)]
            [(string.eq (& flag) "--opt-level") (set! opt-str val)]
            [(string.eq (& flag) "--stdlib-root")
              (cli_svec.push-ref! (&mut roots) val)]
            [(string.eq (& flag) "--source") (set! source val)]
            [(string.eq (& flag) "--object") (set! object val)]
            [(string.eq (& flag) "--link") (set! link-exe val)]
            [(string.eq (& flag) "--report") (set! report val)]
            [else
              (io.eprint "mir-route-fixture: unknown option {}\n" flag)
              (return 2)])
          (+= i 2))))
    (when
      (or
        (string.eq (& target-str) "")
        (string.eq (& opt-str) "")
        (= roots.len 0)
        (string.eq (& source) "")
        (string.eq (& object) "")
        (string.eq (& report) ""))
      (io.print-error
        "mir-route-fixture: --inspect requires --target --opt-level --stdlib-root --source --object --report\n")
      (return 2))
    (let
      [target : be_state.CompilerBackendTarget
        (cond
          [(string.eq (& target-str) "linux-x86_64")
            (be_state.CompilerBackendTarget.Linux)]
          [(string.eq (& target-str) "windows-x86_64")
            (be_state.CompilerBackendTarget.Windows)]
          [else
            (io.eprint "mir-route-fixture: invalid target: {}\n" target-str)
            (return 2)])]
      [level : i64 (parse-inspect-opt-level (& opt-str))]
      [links (build.source-tool-link-inputs-empty)]
      (when
        (< level 0)
        (io.eprint "mir-route-fixture: invalid opt level: {}\n" opt-str)
        (return 2))
      (match (build.source-tool-emit-assembly
        source
        target
        roots
        level
        (be_state.CompilerBackendMode.Sse2)
        (sym_i64_env.sym-i64-empty)
        (build.SourceToolLint.Disabled)
        false
        false
        (&mut links))
        [(Err message)
          (io.print-error (& message))
          1]
        [(Ok unit-out)
          (match (mir_obj.mir-object-unit-write-route-report
            (& unit-out)
            (& report))
            [(Ok) unit]
            [(Err message)
              (io.eprint "{}\n" message)
              (return 1)])
          (match (mir_obj.emit-obj
            (& unit-out)
            target
            (& (string.copy (& object)))
            (& object))
            [(Err message)
              (io.print-error (& message))
              (return 1)]
            [(Ok) unit])
          (when
            (> (string.string-length (& link-exe)) 0)
            (match (build.source-tool-try-remove-file-if-exists (& link-exe))
              [(OkIoUnit) unit]
              [(ErrIoUnit error)
                (io.eprint
                  "mir-route-fixture: cannot remove existing {}: {}\n"
                  (string.copy (& link-exe))
                  (io.error-message error))
                (return 1)])
            (let
              [tools
                (load.compiler-load-native-bindings
                  (compiler_driver_core.compiler-driver-target-cfg-from-backend
                    target))]
              [hydrated
                (build.source-tool-link-inputs-with-hydrated-archives links)]
              [dynamic : build.SourceToolDynamicLink
                (build.SourceToolDynamicLink.Other)]
              [classified
                (build.source-tool-classify-link
                  (& tools)
                  target
                  (& hydrated)
                  false
                  false)]
              (match (build.source-tool-link
                (& tools)
                target
                (& classified)
                (string.copy (& object))
                (string.copy (& link-exe))
                hydrated
                level
                false
                ""
                (& (build.SourceToolCancel.NoCancel))
                (&mut dynamic))
                [(Ok) unit]
                [(Err message)
                  (io.print-error (& message))
                  (return 1)])))
          0]))))

(define (run-positional-mode) : i64
  (when
    (< (io.arg-count) 6)
    (io.print-error "mir-route-fixture: expected arguments\n")
    (return 2))
  (let
    [target (be_state.CompilerBackendTarget.Windows)]
    [roots : cli_svec.Vec (cli_svec.new)]
    [links (build.source-tool-link-inputs-empty)]
    [object : String (io.arg 4)]
    [level
      (match (string.parse-i64 (& (io.arg 2)))
        [(OkParseI64 n) n]
        [_ (io.panic "mir-route-fixture: invalid opt level")])]
    (cli_svec.push-ref! (&mut roots) (io.arg 3))
    (match (build.source-tool-emit-assembly
      (io.arg 1)
      target
      roots
      level
      (be_state.CompilerBackendMode.Sse2)
      (sym_i64_env.sym-i64-empty)
      (build.SourceToolLint.Disabled)
      false
      false
      (&mut links))
      [(Err message)
        (io.print-error (& message))
        1]
      [(Ok unit-out)
        (for [i (iterator.range 5 (io.arg-count))]
          (unless
            (mir-function? (& unit-out) (& (io.arg i)))
            (io.eprint "mir-route-fixture: not emitted as MIR: {}\n" (io.arg i))
            (return 1)))
        (match (mir_obj.emit-obj
          (& unit-out)
          target
          (& (string.copy (& object)))
          (& object))
          [(Err message)
            (io.print-error (& message))
            1]
          [(Ok) 0])])))

(define (main) : i64
  (if (and (>= (io.arg-count) 2) (string.eq (& (io.arg 1)) "--inspect"))
    (run-inspect-mode)
    (run-positional-mode)))