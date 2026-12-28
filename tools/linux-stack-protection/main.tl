;; Test programs and in-process objects for the Linux stack gate.
(import compiler_backend_state as be_state)
(import build_run_core as build)
(import compiler_x64_mir_object as mir_obj)
(import stdlib.vector)
(import (vector.vector String) as roots)
(import sym_i64_env as cfg)
(import stdlib.io)
(import stdlib.byte_buf)
(import stdlib.string)

(define (generate-small [path : String]) : unit
  (let
    [source : String
      "(define (dive [n : i64]) (:export-symbol \"stack_dive\") : i64\n  (let [child : i64 (dive (+ n 1))]\n    (+ child n)))\n(define (main) : i64 (+ (dive 1) 1))\n"]
    (io.write-file path (byte_buf.str-as-bytes (& source)))))

(define (main) : i64
  (cond
    [(and (= (io.arg-count) 3) (string.eq (io.arg 1) "generate-small"))
      (generate-small (io.arg 2))
      0]
    [(and (= (io.arg-count) 5) (string.eq (io.arg 1) "object"))
      (let
        [search : roots.Vec (roots.new)]
        [link-inputs : build.SourceToolNativeLink
          (build.source-tool-link-inputs-empty)]
        (roots.push-ref! (&mut search) "stdlib")
        (roots.push-ref! (&mut search) "src")
        (match (build.source-tool-emit-program-assembly
          (io.arg 2)
          (build.SourceToolProgram.Source
            search
            (cfg.sym-i64-empty)
            build.SourceToolLint.Disabled
            false)
          (be_state.CompilerBackendTarget.Linux)
          (string.>int (io.arg 3))
          (be_state.CompilerBackendMode.Scalar)
          false
          (&mut link-inputs))
          [(Ok object-unit)
            (match (mir_obj.emit-obj
              (& object-unit)
              (be_state.CompilerBackendTarget.Linux)
              (io.arg 2)
              (io.arg 4))
              [(Ok) 0]
              [(Err message)
                (io.eprintln "{}" message)
                1])]
          [(Err message)
            (io.eprintln "{}" message)
            1]))]
    [else
      (io.eprintln
        "usage: linux-stack-protection generate-small SOURCE | object SOURCE OPT OUTPUT")
      2]))