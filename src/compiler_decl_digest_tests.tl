;; What a digest says is different, and that it is the same in every process.
(import stdlib.byte_buf_core as buf)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as seen_text)
(import (hashmap.hashmap i64 i64) as seen_digest)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as texts)
(import compiler_builtin_ids as cbi)
(import compiler_parse_core as parser)
(import lex as lexer)
(import stdlib.test)
(import compiler_ast_types as ast)
(import compiler_decl_digest as digest)
(import compiler_intern as ci)
(import compiler_intern_state as cis)

(define (fresh [ordinal : i64]) : i64
  (let
    [_ready (parser.compiler-parse-source-builtins-prepare!)]
    [name : i64 (ci.intern "shared")]
    (cis.intern-fresh-local-identity-raw
      (cis.intern-structural-session-fresh-local-identity
        (cis.intern-structural-session-handle-from-source-names
          (ci.intern-source-name-session-capture-active-handle))
        ordinal
        name))))

;; `(define (f) : i64 (let [a 1] [b 2] result))`.
(define (two-locals [a : i64] [b : i64] [result : i64]) : i64
  (let
    [bindings : ast.AstLetBindingList (ast.ast-let-binding-list-new)]
    (ast.ast-let-binding-list-push
      (&mut bindings)
      (ast.ast-let-binding-id
        a
        No
        (ast.ast-node-push (Literal (ast.ast-lit-int 1)))))
    (ast.ast-let-binding-list-push
      (&mut bindings)
      (ast.ast-let-binding-id
        b
        No
        (ast.ast-node-push (Literal (ast.ast-lit-int 2)))))
    (digest.decl-digest
      (&
        (ast.ast-decl-def-fn-id
          (ci.intern "f")
          (ast.ast-param-list-new)
          (I64)
          (ast.ast-expr-let-with-pools
            (ast.ast-node-pool-context-capture-active)
            bindings
            (ast.ast-node-push (Var result)))))
      (digest.Names -1 -1))))

(test
  a-digest-numbers-fresh-locals-by-first-use
  (let
    [content : i64 (two-locals (fresh 5) (fresh 6) (fresh 5))]
    (test.assert-i64-eq
      (two-locals (fresh 90) (fresh 12) (fresh 90))
      content
      "other ordinals, same content")
    (test.assert-true
      (!= (two-locals (fresh 5) (fresh 6) (fresh 6)) content)
      "the other local is another content")
    (test.assert-true
      (!= (two-locals (fresh 5) (fresh 5) (fresh 5)) content)
      "one local bound twice is another content")
    (test.assert-true
      (!=
        (two-locals (ci.intern "shared") (fresh 6) (ci.intern "shared"))
        content)
      "a plain name is no fresh local")))

;; A writer that knows no program.
(define (plain-writer) : digest.Out
  (digest.writer (digest.Names -1 -1)))

;; One name of every kind, written in a session that knows BEFORE other names,
;; pairs and locals, so that every id differs.
(define (every-name [before : i64]) : String
  (let
    [state : ci.InternCompatState (ci.intern-compat-state-new)]
    (ci.intern-compat-state-install! state)
    (cbi.compiler-builtin-reset!)
    (parser.compiler-parse-source-builtins-prepare!)
    (for [i (iterator.range 0 before)]
      (ci.intern (str_cat.str-cat "other" (string.int->string i))))
    (let
      [module : i64 (ci.intern "digest.names.module")]
      [low : i64 (ci.intern "digest-names-low")]
      [session : cis.InternStructuralSessionHandle
        (cis.intern-structural-session-handle-from-source-names
          (ci.intern-source-name-session-capture-active-handle))]
      [w (plain-writer)]
      (for [i (iterator.range 0 before)]
        (cis.intern-structural-session-composite-pair-key session i module))
      (let
        [pair : i64
          (cis.intern-structural-key-raw
            (cis.intern-structural-session-composite-pair-key
              session
              module
              low))]
        [template : i64
          (cis.intern-template-source-identity-raw
            (cis.intern-structural-session-template-source-identity session low))]
        [definition
          (cis.intern-structural-session-macro-definition-identity
            session
            module
            low)]
        [plain : i64
          (cis.intern-macro-local-identity-raw
            (cis.intern-structural-session-macro-local-identity
              session
              definition
              3
              low))]
        ;; A computed binder's scope: the depth and the name it came from.
        [scoped : i64
          (cis.intern-macro-local-identity-raw
            (cis.intern-structural-session-macro-local-identity
              session
              definition
              (cis.intern-structural-key-raw
                (cis.intern-structural-session-composite-pair-key
                  session
                  3
                  plain))
              low))]
        [names : (__tl_dyn-array i64)
          (__tl_make-array
            low
            pair
            (cis.intern-structural-key-raw
              (cis.intern-structural-session-composite-triple-key
                session
                module
                low
                module))
            template
            (cis.intern-macro-global-identity-raw
              (cis.intern-structural-session-macro-global-identity
                session
                Context
                module
                low))
            plain
            scoped
            (cis.intern-expression-name-id session plain low low)
            (cis.intern-expression-name-id session 0 low low)
            (cis.intern-fresh-local-identity-raw
              (cis.intern-structural-session-fresh-local-identity
                session
                before
                low)))]
        (for [i (iterator.range 0 (array-length names))]
          (digest.name! (&mut w) (array-ref names i))))
      (buf.byte-buf-builder-to-string (& w.out)))))

(test
  every-kind-of-name-is-written-without-an-id
  (let
    [home : ci.InternCompatState (ci.intern-compat-state-capture-active)]
    [first : String (every-name 0)]
    [second : String (every-name 1000)]
    (ci.intern-compat-state-install! home)
    (cbi.compiler-builtin-reset!)
    (test.assert-true
      (string.eq (& first) (& second))
      "two sessions write the same bytes")))

;; Every two pieces differ in what they say: neither their bytes nor their
;; digests may be equal.
(defstruct Seen
  (names texts.Vec)
  (bytes seen_text.Map)
  (digests seen_digest.Map))

(define (seen-new) : Seen
  (Seen (texts.new) (seen_text.new) (seen_digest.new)))

(define (seen-add! [seen : (&mut Seen)] [name : String] [w : (&mut digest.Out)]) : unit
  (let
    [bytes : String (buf.byte-buf-builder-to-string (& w.out))]
    [number : i64 (digest.finish w)]
    [at : i64 seen.names.len]
    [same-bytes : i64
      (seen_text.get-value-or (& seen.bytes) (string.copy (& bytes)) -1)]
    [same-digest : i64 (seen_digest.get-value-or (& seen.digests) number -1)]
    (when
      (or (>= same-bytes 0) (>= same-digest 0))
      (io.panic
        (str_cat.str-cat
          (if (>= same-bytes 0)
            "same bytes: "
            "same digest: ")
          (& name)
          " and "
          (&
            (array-ref
              seen.names.slots
              (if (>= same-bytes 0)
                same-bytes
                same-digest))))))
    (seen_text.insert-ref! (&mut seen.bytes) bytes at)
    (seen_digest.insert-ref! (&mut seen.digests) number at)
    (texts.push-ref! (&mut seen.names) name)))

(test
  two-small-numbers-never-share-a-digest
  (let
    [seen : Seen (seen-new)]
    (for [a (iterator.range -1 256)]
      (for [b (iterator.range -1 256)]
        (let
          [w (plain-writer)]
          (digest.num! (&mut w) a)
          (digest.num! (&mut w) b)
          (seen-add!
            (&mut seen)
            (str_cat.str-cat (string.int->string a) " " (string.int->string b))
            (&mut w)))))))

;; The declarations of TEXT, each as its own text, once.
(define (split-decls! [out : (&mut texts.Vec)] [text : (& str)]) : unit
  (let
    [depth : i64 0]
    [start : i64 0]
    (for [i (iterator.range 0 (string.string-length text))]
      (let
        [c : char (string.string-ref text i)]
        (when (= c '(') (when (= depth 0) (set! start i)) (+= depth 1))
        (when
          (= c ')')
          (-= depth 1)
          (when
            (= depth 0)
            (let
              [piece : String (string.substring text start (+ (- i start) 1))]
              [known : bool
                (any? [k (iterator.range 0 out.len)]
                  (string.eq (& (array-ref out.slots k)) (& piece)))]
              (unless known (texts.push-ref! out piece)))))))))

(define (add-kinds! [out : (&mut texts.Vec)]) : unit
  (let
    [many : String ""]
    [args : String ""]
    (for [n (iterator.range 0 65)]
      (let
        [number : String (string.int->string n)]
        (split-decls!
          out
          (& (str_cat.str-cat "(defstruct S (p (Array i64 " (& number) ")))")))
        (split-decls!
          out
          (& (str_cat.str-cat "(define (f) : i64 (tuple-ref x " number "))")))
        (when
          (> n 0)
          (split-decls!
            out
            (& (str_cat.str-cat "(defstruct S (p (Tuple" (& many) ")))")))
          (split-decls!
            out
            (& (str_cat.str-cat "(define (f) : i64 (begin" (& args) "))")))
          (split-decls!
            out
            (& (str_cat.str-cat "(define (f) : i64 (tuple" (& args) "))"))))
        (split-decls!
          out
          (& (str_cat.str-cat "(defstruct S (p (->" (& many) " i64)))")))
        (split-decls!
          out
          (& (str_cat.str-cat "(define (f) : i64 (g" (& args) "))")))
        (set! many (str_cat.str-cat many " i64"))
        (set! args (str_cat.str-cat args " x"))))
    (for [n (iterator.range -1 256)]
      (split-decls!
        out
        (& (str_cat.str-cat "(define (f) : i64 " (string.int->string n) ")"))))
    (split-decls!
      out
      "(defstruct S (p (Ptr i64))) (defstruct S (p (MutPtr i64))) (defstruct S (p (Box i64))) (defstruct S (p (Slice i64))) (defstruct S (p i64)) (defstruct S (p i32)) (defstruct S (p i16)) (defstruct S (p i8)) (defstruct S (p u64)) (defstruct S (p u32)) (defstruct S (p u16)) (defstruct S (p u8)) (defstruct S (p f64)) (defstruct S (p f32)) (defstruct S (p bool)) (defstruct S (p char)) (defstruct S (p String)) (defstruct S (p unit)) (defstruct S (p (& i64))) (defstruct S (p (&mut i64))) (defstruct S (p T)) (define (f) : i64 true) (define (f) : i64 false) (define (f) : i64 unit) (define (f) : i64 'a') (define (f) : i64 'b') (define (f) : i64 'c') (define (f) : i64 \"\") (define (f) : i64 \"a\") (define (f) : i64 1.0) (define (f) : i64 a) (define (f) : i64 x) (define (f) : i64 (+ x x)) (define (f) : i64 (- x x)) (define (f) : i64 (* x x)) (define (f) : i64 (/ x x)) (define (f) : i64 (% x x)) (define (f) : i64 (= x x)) (define (f) : i64 (< x x)) (define (f) : i64 (<= x x)) (define (f) : i64 (> x x)) (define (f) : i64 (>= x x)) (define (f) : i64 (bit-and x x)) (define (f) : i64 (bit-or x x)) (define (f) : i64 (bit-xor x x)) (define (f) : i64 (shl x x)) (define (f) : i64 (shr x x)) (define (f) : i64 (not x)) (define (f) : i64 (bit-not x)) (define (f) : i64 (& x)) (define (f) : i64 (&mut x)) (define (f) : i64 (deref x)) (define (f) : i64 (box x)) (define (f) : i64 (array-ref x x)) (define (f) : i64 (if x x x)) (define (f) : i64 (return x)) (define (f) : i64 (unsafe x)) (define (f) : i64 (cast x : i64)) (define (f) : i64 (ann x : i64)) (define (f) : i64 18446744073709551615)")))

(include-str parts "../tests/fixtures/generated-digest/parts.in")

(test
  no-two-declarations-share-a-digest
  (let
    ;; The parser's fixed names come before any other.
    [_ready (parser.compiler-parse-source-builtins-prepare!)]
    [pieces : texts.Vec (texts.new)]
    [seen : Seen (seen-new)]
    (split-decls! (&mut pieces) (& parts))
    (add-kinds! (&mut pieces))
    (test.assert-true (> pieces.len 700) "the table and the kinds are there")
    (for [i (iterator.range 0 pieces.len)]
      (let
        [piece : String (string.copy (& (array-ref pieces.slots i)))]
        [pools : ast.AstNodePoolContext
          (ast.ast-node-pool-context-capture-active)]
        [parsed : parser.ResultAstProgram
          (match (lexer.spanned-result (string.copy (& piece)))
            [(Ok toks)
              (parser.parse-ast-program-with-cfg-and-pools
                (& toks)
                (parser.compiler-cfg-empty)
                pools)]
            [(Err _) (io.panic "does not lex")])]
        (unsafe
          (ast.ast-node-pool-context-install! pools))
        (match parsed
          [(Ok (Program decls))
            (let
              [w (plain-writer)]
              (test.assert-i64-eq
                (ast.ast-decl-list-len (& (__tl-box-place decls)))
                1
                (string.copy (& piece)))
              (digest.write-decl!
                (&mut w)
                (ast.ast-decl-list-ref-borrowed (& (__tl-box-place decls)) 0))
              (seen-add! (&mut seen) piece (&mut w)))]
          [(Err why)
            (io.panic (str_cat.str-cat "does not parse: " piece ": " why))])))))

(test
  free-macro-local-distinguishes-definition-module
  (let
    [_ready (parser.compiler-parse-source-builtins-prepare!)]
    [ses : cis.InternStructuralSessionHandle
      (cis.intern-structural-session-handle-from-source-names
        (ci.intern-source-name-session-capture-active-handle))]
    [def-a1
      (cis.intern-structural-session-macro-definition-identity
        ses
        (ci.intern "mod_a")
        (ci.intern "m1"))]
    [def-a2
      (cis.intern-structural-session-macro-definition-identity
        ses
        (ci.intern "mod_a")
        (ci.intern "m2"))]
    [def-b
      (cis.intern-structural-session-macro-definition-identity
        ses
        (ci.intern "mod_b")
        (ci.intern "m1"))]
    [t : i64 (ci.intern "T")]
    [la1 : i64
      (cis.intern-macro-local-identity-raw
        (cis.intern-structural-session-macro-local-identity ses def-a1 3073 t))]
    [la2 : i64
      (cis.intern-macro-local-identity-raw
        (cis.intern-structural-session-macro-local-identity ses def-a2 3074 t))]
    [lb : i64
      (cis.intern-macro-local-identity-raw
        (cis.intern-structural-session-macro-local-identity ses def-b 3073 t))]
    [oa : i64
      (cis.intern-macro-local-identity-raw
        (cis.intern-structural-session-macro-local-identity ses def-a1 1025 t))]
    [ob : i64
      (cis.intern-macro-local-identity-raw
        (cis.intern-structural-session-macro-local-identity ses def-b 1025 t))]
    [cd : i64
      (cis.intern-macro-local-identity-raw
        (cis.intern-structural-session-macro-local-identity ses def-a1 2048 t))]
    [wa1 (plain-writer)]
    [wa2 (plain-writer)]
    [wb (plain-writer)]
    [woa (plain-writer)]
    [wob (plain-writer)]
    [wcd (plain-writer)]
    (digest.name! (&mut wa1) la1)
    (digest.name! (&mut wa2) la2)
    (digest.name! (&mut wb) lb)
    (digest.name! (&mut woa) oa)
    (digest.name! (&mut wob) ob)
    (digest.name! (&mut wcd) cd)
    (let
      [ha1 : i64 (digest.finish (&mut wa1))]
      [ha2 : i64 (digest.finish (&mut wa2))]
      [hb : i64 (digest.finish (&mut wb))]
      [hoa : i64 (digest.finish (&mut woa))]
      [hob : i64 (digest.finish (&mut wob))]
      [hcd : i64 (digest.finish (&mut wcd))]
      (test.assert-i64-eq
        ha1
        ha2
        "def-bound free names from the same definition module share a digest")
      (test.assert-true
        (!= ha1 hb)
        "def-bound free names from different definition modules have distinct digests")
      (test.assert-i64-eq
        hoa
        hob
        "output-only free names from different definition modules share a digest")
      (test.assert-true
        (and (!= hcd ha1) (!= hcd hoa))
        "caller-deferred scope 2048 stays distinct from free type bands"))))