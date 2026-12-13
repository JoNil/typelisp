;; mir_route_fixture.tl - prove which functions an executable build emits as
;; typed MIR, for scripts/verify-win64-seh-unwind.sh. It runs the emission of
;; `typelisp build` for windows-x86_64, fails unless MIR holds every named
;; function, and writes the object. The linked image has no symbols, so the
;; verifier finds those functions in it by the object's instructions.
;;
;; usage: mir_route_fixture <source> <opt-level> <stdlib-root> <object>
;;        <symbol>...
(import build_run_core as build)
(import compiler_backend_state as be_state)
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

(define (main) : i64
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