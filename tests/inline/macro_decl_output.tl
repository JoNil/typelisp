;; Declaration-macro output: the order its forms are parsed in, and the scope
;; each output's generated key resolves to.
(import compiler_ast_types as ast)
(import compiler_diagnostic as diag)
(import vector)
(import (vector.vector i64 core) as effect_words)
(import compiler_typecheck_api as api)
(import compiler_typecheck_core as tc)
(import hashmap)
(import (hashmap.hashmap i64 i64) as key_map)
(import compiler_intern as ci)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.test)

;; Single, grouped, nested and empty forms in one output.
(defmacro (grouped-decls) : Decls
  `(begin
    (define (grouped-a) : i64
      1)
    (begin
      (define (grouped-b) : i64
        20)
      (begin)
      (begin
        (define (grouped-c) : i64
          300)
        (define (grouped-d) : i64
          4000)))
    (begin)
    (define (grouped-e) : i64
      50000)
    (begin
      (define (grouped-f) : i64
        600000)
      (define (grouped-g) : i64
        7000000))))

(grouped-decls)

(defmacro (no-decls) : Decls
  `(begin
    (begin)
    (begin)))

(no-decls)

(test
  macro-decl-output-keeps-every-grouped-form
  (test.assert-i64-eq
    (+
      (grouped-a)
      (grouped-b)
      (grouped-c)
      (grouped-d)
      (grouped-e)
      (grouped-f)
      (grouped-g))
    7654321
    "grouped, nested and empty forms"))

;; An unquoted call head is unknown to the template check, so these malformed
;; bodies are first rejected when the output's forms are parsed.
(define (first-error [forms : String]) : String
  (match (api.typecheck-compiler-source
    (string.concat
      (string.concat
        "(defmacro (bad [plus : Expr] [iff : Expr]) : Decls `(begin (begin (define (a) : i64 1) (define (b) : i64 2)) "
        forms)
      "))\n(bad + if)\n(define (main) : i64 0)"))
    [(Err errors)
      (let
        [first : diag.CompilerDiagnostic
          (diag.compiler-diagnostic-list-first (deref errors))]
        (string.copy (diag.compiler-diagnostic-message (& first))))]
    [(Ok _) ""]))

(test
  macro-decl-output-reports-the-first-bad-form
  (test.assert-true
    (string.contains
      (first-error
        "(define (c) : i64 (,plus 1)) (begin) (define (d) : i64 (,iff 1))")
      "malformed binary expression")
    "binary form first")
  (test.assert-true
    (string.contains
      (first-error
        "(define (d) : i64 (,iff 1)) (begin) (define (c) : i64 (,plus 1))")
      "if expects condition")
    "if form first"))

(define (enter!
  [state : tc.TcMacroState]
  [scopes : (&mut effect_words.Vec)]
  [keys : (&mut key_map.Map)]
  [active : (&mut effect_words.Vec)]
  [key : String]
  [module-id : i64]) : unit
  (let
    [decls : ast.AstDeclList (ast.ast-decl-list-new)]
    (ast.ast-decl-list-push
      (&mut decls)
      (Def
        (ast.AstDeclMeta.Rich
          (box (Comptime (tc.macro-generated-meta "gen" "item" key) 0)))
        (ci.intern "item")
        No
        0))
    (let
      [_scope : i64
        (tc.macro-decl-output-scope-enter!
          state
          scopes
          keys
          active
          (& decls)
          0
          (ast.ast-decl-list-len (& decls))
          -1
          module-id
          0
          0)]
      unit)))

(test
  macro-decl-output-key-finds-its-newest-scope
  (let
    [state : tc.TcMacroState
      (tc.tc-job-state-macro-state (tc.tc-job-state-new))]
    [scopes : effect_words.Vec (effect_words.new)]
    [keys : key_map.Map (key_map.new)]
    [active : effect_words.Vec (effect_words.new)]
    [mod-a : i64 (ci.intern "module-a")]
    [mod-b : i64 (ci.intern "module-b")]
    [mod-c : i64 (ci.intern "module-c")]
    [first : i64 (ci.intern "key-first")]
    (effect_words.push-ref! (&mut active) 0)
    (test.assert-i64-eq
      (tc.macro-decl-output-scope-of-key (& keys) mod-a first)
      -1
      "no output yet")
    (enter! state (&mut scopes) (&mut keys) (&mut active) "key-first" mod-a)
    (test.assert-i64-eq
      (tc.macro-decl-output-scope-of-key (& keys) mod-a first)
      0
      "first scope")
    ;; Outputs of another module open a second scope and join it.
    (for [index (iterator.range 0 100)]
      (enter!
        state
        (&mut scopes)
        (&mut keys)
        (&mut active)
        (string.concat "key-later-" (string.int->string index))
        mod-b))
    (test.assert-i64-eq
      (tc.macro-decl-output-scope-of-key (& keys) mod-a first)
      0
      "later keys keep the first")
    (test.assert-i64-eq
      (tc.macro-decl-output-scope-of-key
        (& keys)
        mod-b
        (ci.intern "key-later-99"))
      1
      "last key")
    (test.assert-i64-eq
      (tc.macro-decl-output-scope-of-key
        (& keys)
        mod-b
        (ci.intern "key-missing"))
      -1
      "missing key")
    (test.assert-i64-eq
      (tc.macro-decl-output-scope-of-key (& keys) mod-a -1)
      -1
      "a declaration without a key")
    (enter! state (&mut scopes) (&mut keys) (&mut active) "key-first" mod-c)
    (test.assert-i64-eq
      (tc.macro-decl-output-scope-of-key (& keys) mod-c first)
      2
      "same key in another module gets its own scope")
    (test.assert-i64-eq
      (tc.macro-decl-output-scope-of-key (& keys) mod-a first)
      0
      "another module does not overwrite module-a")
    (enter! state (&mut scopes) (&mut keys) (&mut active) "key-first" mod-a)
    (test.assert-i64-eq
      (tc.macro-decl-output-scope-of-key (& keys) mod-a first)
      3
      "a repeated key in the same module names its newest scope")))