;; Lowering reads the declaration typecheck recorded for a use and looks the name
;; up nowhere: these tests plant a wrong row in lowering's name index, which must
;; change nothing. A check that records nothing leaves lowering no declaration,
;; so the build must stop at the use.
(import compiler_ast_types as ast)
(import compiler_diagnostic as diag)
(import compiler_intern as ci)
(import compiler_lower as lower)
(import compiler_parse_core as parser)
(import compiler_symbols as csym)
(import compiler_tli_extract as extract)
(import compiler_typecheck_api as api)
(import compiler_typecheck_core as tc)
(import sym_i64_env as sym_env)
(import stdlib.io)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.test)
(import stdlib.vector)
(import (vector.vector String) as strings)

;; Compile SOURCE, whose lowering index says that `m.right` is `dep/wrong`, with
;; a check that records declarations if RECORD?. "" for success, else the
;; rendered error.
(define (agreement-test-error [source : (& str)] [record? : bool]) : String
  (let
    [program : ast.AstProgram
      (match (parser.parse-ast-source source)
        [(Ok program) program]
        [(Err message) (io.panic message)])]
    [request : api.TypecheckRequest
      (api.typecheck-request-serial
        program
        (ast.ast-decl-path-list-new)
        (strings.new)
        ""
        (sym_env.sym-i64-empty)
        (tc.tc-prefix-default-cache-scope))]
    (match (if record?
      (extract.tli-typecheck-for-extract-and-lower request)
      (api.typecheck-compiler-request-checked request))
      [(or (Partial diagnostics _ _ _) (Err diagnostics))
        (io.panic
          (diag.compiler-diagnostic-render
            (&
              (diag.compiler-diagnostic-list-first
                (& (__tl-box-place diagnostics))))))]
      [(Ok _ ctx env paths)
        (let
          [state : lower.CompilerLowerState (lower.compiler-lower-state-new)]
          [checked : ast.AstProgram (tc.tc-context-program ctx)]
          [names : lower.LowerNameEnv
            (match (& checked)
              [(ast.AstProgram.Program decls)
                (lower.lower-name-env-from-decls-with-state
                  state
                  (& (deref decls))
                  (& paths)
                  ""
                  lower.LowerNameEnv.Nil)])]
          [wrong : i64
            (csym.compiler-symbol-module-key-id-by-id
              (ci.intern "dep")
              (ci.intern "wrong"))]
          (unsafe
            (ast.ast-node-pool-context-install! (tc.tc-context-pools ctx)))
          (match (lower.lower-compiler-program-checked-with-names-mode
            state
            ctx
            (tc.tc-env-with-cache env)
            checked
            paths
            ""
            (lower.lower-name-env-bind-ids
              (ci.intern "m.right")
              wrong
              wrong
              names)
            (lower.CompilerLowerMode.Scalar))
            [(Err failure)
              (diag.compiler-diagnostic-render (& (__tl-box-place failure)))]
            [(Ok _ _ owner)
              (lower.compiler-lower-arena-state-release!
                (lower.compiler-lower-state-arenas owner))
              ""]))])))

(define (agreement-test-program [use : (& str)]) : String
  (str_cat.str-cat
    "(module dep)\n(define (right [x : i64]) : i64 x)\n(define (wrong [x : i64]) : i64 (+ x 1))\n(module app)\n(import dep as m)\n(define (apply [f : (-> i64 i64)]) : i64 (f 1))\n(define (get) : i64\n  "
    use
    ")\n(module main)\n(define (main) : i64 0)\n"))

;; The error names PLACE in the program, where USE starts at 8:3. The tree keeps
;; no place for a name that is an argument, so its error names the body of the
;; function around it.
(define (agreement-test-check [use : (& str)] [place : (& str)]) : unit
  (let
    [source : String (agreement-test-program use)]
    [unrecorded : String (agreement-test-error (& source) false)]
    (test.assert-string-eq
      (& (agreement-test-error (& source) true))
      ""
      (string.copy use))
    (test.assert-true
      (string.is-string-prefix-at
        (& unrecorded)
        (str_cat.str-cat
          ":"
          place
          ": lower: internal error: typecheck recorded no declaration for `m.right`; please report this compiler bug")
        0)
      (string.copy (& unrecorded)))))

(test
  lowered-call-reads-the-recorded-declaration
  (agreement-test-check "(+ (m.right 1) 1)" "8:6"))

(test
  lowered-tail-call-reads-the-recorded-declaration
  (agreement-test-check "(m.right 1)" "8:4"))

(test
  lowered-value-reads-the-recorded-declaration
  (agreement-test-check "(apply m.right)" "8:3"))