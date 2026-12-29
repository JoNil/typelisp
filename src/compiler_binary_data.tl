;; compiler_binary_data.tl - The bytes of a loader-generated payload, for the
;; places that emit it. The AST keeps an `include-str-lzss` payload as text, so
;; that neither it nor the core IR depends on the compressor.
(import compiler_ast_types as ast)
(import compiler_lzss as lzss)
(import stdlib.string)

(define (binary-data-bytes [data : (& data ast.AstBinaryData)]) : String
  (match data
    [(Stored bytes) (string.copy bytes)]
    [(LzssSource text window) (lzss.compiler-lzss-encode window text)]))