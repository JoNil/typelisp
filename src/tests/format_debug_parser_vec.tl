(import compiler_ast_types as ast)
(import compiler_parse_core as parse)
(import stdlib.debug)
(import stdlib.format)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector parse.ParsePendingModule core) as modules)
(import (stdlib.debug.derive modules.Vec) as registered)

(define (main) : i64
  (let
    [slots (__tl_make-array ast.AstDecl 2)]
    [spans (__tl_make-array ast.AstSourceSpan 2)]
    [origins (parse.parse-semantic-origin-vec-with-capacity 1)]
    (set!
      (array-ref slots 0)
      (ast.AstDecl.ModuleBody 17 (box (ast.ast-decl-list-new))))
    (set!
      (array-ref slots 1)
      (ast.AstDecl.Def
        (ast.ast-decl-meta-runtime-with-aggregate-markers 0)
        23
        (ast.AstMaybeType.Some (ast.AstType.Array 29 31))
        37))
    (let
      [items (parse.ParseAstDeclVec slots spans origins 0 2)]
      [pending
        (parse.ParsePendingModule items (ptr-null : (MutPtr ast.AstDeclList)))]
      [values (modules.new)]
      (modules.push! values pending)
      (let
        [rendered
          (unsafe
            (format.format "{:?}" values))]
        (if (and
          (string.contains rendered "[ParsePendingModule {")
          (string.contains rendered "ModuleBody(17, AstDeclList {")
          (string.contains rendered ", 23, Some(Array(29, 31)), 37)"))
          42
          1)))))