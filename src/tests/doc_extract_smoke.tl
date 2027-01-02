;; doc_extract_smoke.tl - Runnable structural smoke for doc_extract.tl.
(import doc_extract)
(import stdlib.io)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector doc_extract.DocItem core) as doc_item_vec)
(import format_rules)

(define (main) : i64
  (doc-extract-smoke))

(define (doc-item-ok?
  [item : doc_extract.DocItem]
  [kind-name : String]
  [name : String]
  [doc-text : String]
  [signature-fragment : String]) : bool
  (match item
    [(Item kind item-name item-doc signature _)
      (unless
        (string.eq (doc_extract.doc-kind-name kind) kind-name)
        (return false))
      (unless (string.eq item-name name) (return false))
      (unless (string.eq item-doc doc-text) (return false))
      (string.contains signature signature-fragment)]))

(define (doc-extract-smoke-items-ok? [items : doc_item_vec.Vec]) : bool
  (unless (= (doc_item_vec.len (& items)) 6) (return false))
  (unless
    (doc-item-ok?
      (doc_extract.doc-item-list-ref items 0)
      "define"
      "answer"
      "answer doc\nstill answer"
      "(define answer : i64 42)")
    (return false))
  (unless
    (doc-item-ok?
      (doc_extract.doc-item-list-ref items 1)
      "define-function"
      "main"
      "function doc"
      "(define (main [argc : i64])")
    (return false))
  (unless
    (doc-item-ok?
      (doc_extract.doc-item-list-ref items 2)
      "defenum"
      "Maybe"
      "enum doc"
      "(defenum Maybe")
    (return false))
  (unless
    (doc-item-ok?
      (doc_extract.doc-item-list-ref items 3)
      "extern"
      "io.emit"
      "external doc"
      "(extern (io.emit")
    (return false))
  (unless
    (doc-item-ok?
      (doc_extract.doc-item-list-ref items 4)
      "defstruct"
      "Point"
      "struct doc"
      "(defstruct Point")
    (return false))
  (doc-item-ok?
    (doc_extract.doc-item-list-ref items 5)
    "defmacro"
    "guard"
    "macro doc"
    "(defmacro (guard"))

(define (doc-extract-declaration-smoke-ok?) : bool
  (match (doc_extract.doc-extract-source
    ";: box doc
(defstruct Box_String
  (value String))

;: helper doc
(define (box-string-value [value : Box_String]) : String
  value.value)")
    [(Extraction _ items)
      (and
        (= (doc_item_vec.len (& items)) 2)
        (doc-item-ok?
          (doc_extract.doc-item-list-ref items 0)
          "defstruct"
          "Box_String"
          "box doc"
          "(defstruct Box_String")
        (doc-item-ok?
          (doc_extract.doc-item-list-ref items 1)
          "define-function"
          "box-string-value"
          "helper doc"
          "(define (box-string-value"))]))

(define (doc-extract-source-line-smoke-ok?) : bool
  (match (doc_extract.doc-extract-source ";: docs\n(define answer : i64 42)\n")
    [(Extraction _ items)
      (and
        (= (doc_item_vec.len (& items)) 1)
        (match (doc_extract.doc-item-list-ref items 0)
          [(Item _ _ _ _ line) (= line 2)]))]))

;; Extract `src` and check its module doc, its item count, and the doc text and
;; one-based source line of its first item.
(define (doc-extract-case-ok?
  [src : String]
  [module-doc : (& str)]
  [count : i64]
  [doc-text : (& str)]
  [source-line : i64]) : bool
  (match (doc_extract.doc-extract-source src)
    [(Extraction got-module items)
      (and
        (string.eq got-module module-doc)
        (= (doc_item_vec.len (& items)) count)
        (or
          (= count 0)
          (match (doc_extract.doc-item-list-ref items 0)
            [(Item _ _ got-doc _ got-line)
              (and (string.eq got-doc doc-text) (= got-line source-line))])))]))

(define (doc-format [src : String]) : String
  (match (format_rules.format-rules-render-source-width-result src 80)
    [(Ok formatted) formatted]
    [(Err _) (io.panic "doc-extract: format round-trip source rejected")]))

;; The same extraction before and after `typelisp fmt`; only the item's source
;; line moves, to `formatted-line`.
(define (doc-round-trip-ok?
  [src : String]
  [module-doc : (& str)]
  [count : i64]
  [doc-text : (& str)]
  [source-line : i64]
  [formatted-line : i64]) : bool
  (let
    [formatted : String (doc-format (string.copy (& src)))]
    (and
      (doc-extract-case-ok? src module-doc count doc-text source-line)
      (doc-extract-case-ok? formatted module-doc count doc-text formatted-line))))

;; Whitespace-only lines neither add doc text nor clear pending item docs.
(define (doc-extract-blank-line-smoke-ok?) : bool
  (let
    [doc : String "first\n```tl\n(define q : i64 1)\n```"]
    (and
      (doc-round-trip-ok?
        ";: first\n\n;: ```tl\n \t\n;: (define q : i64 1)\n;: ```\n\n\n(define answer : i64 42)\n"
        ""
        1
        doc
        9
        5)
      (doc-round-trip-ok?
        ";: first\r\n\r\n;: ```tl\r\n \t\r\n;: (define q : i64 1)\r\n;: ```\r\n\r\n\r\n(define answer : i64 42)\r\n"
        ""
        1
        doc
        9
        5))))

;; Comments, module docs, unsupported forms, other text, and EOF drop pending
;; item docs even across whitespace-only lines; trailing markers are comments.
(define (doc-extract-interruption-smoke-ok?) : bool
  (and
    (doc-round-trip-ok?
      ";: lost\n\n;; note\n\n(define x : i64 1)\n"
      ""
      0
      ""
      0
      0)
    (doc-round-trip-ok?
      ";: lost\r\n\r\n;# mod\r\n\r\n(define x : i64 1)\r\n"
      "mod"
      0
      ""
      0
      0)
    (doc-round-trip-ok?
      ";: lost\n\n(import stdlib.io)\n\n(define x : i64 1)\n;: lost\n(test t 1)\n(define y : i64 2)\n;: lost\n42\n(define z : i64 3)\n"
      ""
      0
      ""
      0
      0)
    (doc-round-trip-ok? ";: a\n\n;: b\n \t\n" "" 0 "" 0 0)
    (doc-round-trip-ok? ";: a\r\n\r\n" "" 0 "" 0 0)
    (doc-round-trip-ok?
      "(define a : i64 1) ;: not a doc\n(define b : i64 2) ;# not a module doc\n;: c doc\n(define c : i64 3)\n"
      ""
      1
      "c doc"
      4
      7)))

(define (doc-member-lines-from?
  [members : (__tl_dyn-array doc_extract.DocPublicMember)]
  [count : i64]
  [first : i64]) : bool
  (let
    [expected : i64 first]
    [ok : bool (= (array-length members) count)]
    (for [member (& members)]
      (unless (= member.source-line expected) (set! ok false))
      (+= expected 1))
    ok))

;; CRLF ends a line as LF does, so item and member source lines of a CRLF file
;; match the same file with LF endings.
(define (doc-extract-crlf-source-lines-ok?) : bool
  (match (doc_extract.doc-extract-source
    ";: docs\r\n\r\n(define answer : i64 42)\r\n;: point\r\n(defstruct Point\r\n  (x i64)\r\n  (y i64))\r\n")
    [(Extraction _ items)
      (and
        (= (doc_item_vec.len (& items)) 2)
        (match (doc_extract.doc-item-list-ref items 0)
          [(Item _ _ _ _ line) (= line 3)])
        (match (doc_extract.doc-item-list-ref items 1)
          [(Item _ _ _ _ line) (= line 5)])
        (doc-member-lines-from?
          (doc_extract.doc-item-public-members
            (& (doc_extract.doc-item-list-ref items 1)))
          2
          6))]))

;; The doc file-reading entry rejects a raw bare CR with the lexer TokenError at
;; the CR, including in a comment that would otherwise hide the next form.
(define (doc-extract-bare-cr-rejected?) : bool
  (let
    [error : String
      (doc_extract.doc-source-bare-cr-error
        "bad.tl"
        "; note\r(define (main) : i64 missing)")]
    (and
      (string.contains
        (& error)
        "error[E0102]: bad.tl:1:7: lexer: bare carriage return")
      (string.contains (& error) "lexer: bare carriage return (\\r)"))))

;; A declaration whose doc comment starts with the whole word Internal or
;; Private is omitted; word continuations like Internalize, Internally and a
;; later-line `internals.` keep the item public.
(define (doc-extract-internal-doc-smoke-ok?) : bool
  (match (doc_extract.doc-extract-source
    ";: Internal right-aligned octets.
(defstruct EcdsaOctets (octets (Array u8 48)))

;: Private hidden cursor.
(defstruct Cursor (pos i64))

;:
;: Private after a blank doc line.
(defenum HiddenEnum (A) (B))

;: Internalize-like public.
(define (internalize) : i64 1)

;: Internally public.
(define (internally) : i64 2)

;: Public doc.
;: internals. continuation stays public.
(define (continued) : i64 3)

;: First public line.
;: Internal continuation does not hide it.
(define (second-line) : i64 4)

;: Internal hidden unsafe.
(unsafe (define (hidden-unsafe) : i64 5))

;: Visible after internal.
(define (visible) : i64 6)")
    [(Extraction _ items)
      (and
        (= (doc_item_vec.len (& items)) 5)
        (doc-item-ok?
          (doc_extract.doc-item-list-ref items 0)
          "define-function"
          "internalize"
          "Internalize-like public."
          "(define (internalize")
        (doc-item-ok?
          (doc_extract.doc-item-list-ref items 1)
          "define-function"
          "internally"
          "Internally public."
          "(define (internally")
        (doc-item-ok?
          (doc_extract.doc-item-list-ref items 2)
          "define-function"
          "continued"
          "Public doc.\ninternals. continuation stays public."
          "(define (continued")
        (doc-item-ok?
          (doc_extract.doc-item-list-ref items 3)
          "define-function"
          "second-line"
          "First public line.\nInternal continuation does not hide it."
          "(define (second-line")
        (doc-item-ok?
          (doc_extract.doc-item-list-ref items 4)
          "define-function"
          "visible"
          "Visible after internal."
          "(define (visible"))]))

(define (doc-extract-smoke) : i64
  (match (doc_extract.doc-extract-source
    ";# Module title
;# second module line

;; ordinary comment ignored
;: answer doc
;: still answer
(define answer : i64 42)

;: lost before ordinary comment
;; ordinary comment clears pending docs
(define missed : i64 0)
(define ignored-quote-char : char '\"')
(define ignored-paren-char : char '(')
;: function doc
(define (main [argc : i64]) : i64
  answer)
; ordinary comment clears pending docs
;: enum doc
(defenum Maybe (None) (Some i64))

;# later module
;: external doc
(unsafe (extern (io.emit [arg0 : String]) : unit))
;: struct doc
(defstruct Point (x i64) (y i64))
;: macro doc
(defmacro (guard [condition : bool] [body : unit]) : unit
  `(if ,condition ,body unit))
;: EOF unattached")
    [(Extraction module-doc items)
      (unless
        (string.eq module-doc "Module title\nsecond module line\nlater module")
        (return (io.panic "doc-extract: module doc smoke mismatch")))
      (unless
        (= (doc_item_vec.len (& items)) 6)
        (return (io.panic "doc-extract: item count smoke mismatch")))
      (unless
        (doc-extract-smoke-items-ok? items)
        (return (io.panic "doc-extract: item doc smoke mismatch")))
      (unless
        (doc-extract-declaration-smoke-ok?)
        (return (io.panic "doc-extract: declaration item mismatch")))
      (unless
        (doc-extract-source-line-smoke-ok?)
        (return (io.panic "doc-extract: declaration source line mismatch")))
      (unless
        (doc-extract-blank-line-smoke-ok?)
        (return (io.panic "doc-extract: blank-line attachment mismatch")))
      (unless
        (doc-extract-interruption-smoke-ok?)
        (return (io.panic "doc-extract: pending doc interruption mismatch")))
      (unless
        (doc-extract-crlf-source-lines-ok?)
        (return (io.panic "doc-extract: CRLF source line mismatch")))
      (unless
        (doc-extract-bare-cr-rejected?)
        (return (io.panic "doc-extract: bare CR was not rejected")))
      (unless
        (doc-extract-internal-doc-smoke-ok?)
        (return (io.panic "doc-extract: internal doc filter mismatch")))
      (match (doc_extract.doc-extract-source
        ";# Legacy module
;: legacy item
(define legacy : i64 1)")
        [(Extraction legacy-module legacy-items)
          (unless
            (string.eq legacy-module "Legacy module")
            (return (io.panic "doc-extract: legacy module doc mismatch")))
          (unless
            (= (doc_item_vec.len (& legacy-items)) 1)
            (return (io.panic "doc-extract: legacy item count mismatch")))
          (unless
            (doc-item-ok?
              (doc_extract.doc-item-list-ref legacy-items 0)
              "define"
              "legacy"
              "legacy item"
              "(define legacy : i64 1)")
            (return (io.panic "doc-extract: legacy item mismatch")))
          42])]))