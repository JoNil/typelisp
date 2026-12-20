;; A nested make-array evaluates its length even in the untaken branch.
;; Whether the enclosing argument succeeds or fails, a later check must
;; still be free to build metadata from its own declarations.
(import compiler_ast_types as ast)
(import compiler_builtin_ids as cbi)
(import compiler_intern as ci)
(import compiler_parse_core as parser)
(import compiler_specialize as spec)
(import compiler_typecheck_core as tc)
(import stdlib.test)

(define (specialize-ok? [job : tc.TcJobState] [source : String]) : bool
  (match (parser.parse-ast-source (& source))
    [(Err _)
      (test.assert-true false "specialization source parses")
      false]
    [(Ok program)
      (let
        [pools (ast.ast-node-pool-context-capture-active)]
        [owner
          (spec.spec-owner-context-new
            pools
            (& (ci.intern-compat-state-capture-active)))]
        (match (tc.tc-specialize
          job
          (& program)
          (& (ast.ast-decl-path-list-new))
          ""
          owner
          false)
          [(Ok _ _) true]
          [(Err _) false]))]))

(test
  specialization-keeps-layout-cache-private
  (let
    [_ (cbi.compiler-builtin-initialize-for-parse!)]
    [job (tc.tc-job-state-new)]
    [state (tc.tc-job-state-macro-state job)]
    (tc.tc-macro-walk-set! state ctfe-needs-metadata true)
    (test.assert-true
      (not
        (specialize-ok?
          job
          "(define (g [comptime n : i64]) : i64 n)
         (define (main) : i64 (g (if true missing (let [p (make-array i64 1)] (array-ref p 0)))))"))
      "unbound argument is rejected")
    (test.assert-true
      (not (tc.tc-macro-walk-field state macro-expand-ctfe-env-ready))
      "failed argument leaves no metadata")
    (test.assert-true
      (specialize-ok?
        job
        "(define (g [comptime n : i64]) : i64 n)
         (define (main) : i64 (g (if true 42 (let [p (make-array i64 1)] (array-ref p 0)))))")
      "valid argument after rejection")
    (test.assert-true
      (not (tc.tc-macro-walk-field state macro-expand-ctfe-env-ready))
      "array length leaves no metadata")
    (tc.tc-job-state-retire-owned-storage! job)))