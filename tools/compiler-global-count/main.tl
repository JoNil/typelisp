;; Source census across host configurations. Follow literal template names
;; and direct place substitutions, without running arbitrary comptime code.
(import compiler_intern as names)
(import lex)
(import read as reader)
(import token)
(import sym_i64_env as scope)
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.hashmap)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.math)
(import (hashmap.hashmap String i64) as table)

(define (read-file [path : (& str)]) : reader.SpannedSexpr
  (let
    [source (byte_buf.to-string (io.read-file (string.copy path)))]
    (match (lex.spanned-result (& source))
      [(Err err)
        (io.error
          (string.concat3-borrowed path ": " (token.source-error-message err)))]
      [(Ok tokens)
        (let
          [cursor (__tl_make-array i64 1)]
          [forms (reader.spanned-sexpr-builder-new)]
          (while (!=
            (reader.peek-spanned-tag (& tokens) (& cursor))
            (token.tag-end))
            (match (reader.form-spanned-result (& tokens) (&mut cursor))
              [(Err err)
                (io.error
                  (string.concat3-borrowed
                    path
                    ": "
                    (token.source-error-message err)))]
              [(Ok form)
                (set! forms (reader.spanned-sexpr-builder-push forms form))]))
          (reader.spanned-sexpr-list-from-builder
            forms
            (token.SourceSpan 1 1 1 1)))])))

;; The smallest class wins across uses. A declaration or enclosing cfg can
;; restrict a write even when the enclosing function is used in production.
(define prod : i64
  0)
(define profile : i64
  1)
(define stress : i64
  2)
(define tests : i64
  3)
(define absent : i64
  4)

(defstruct Census
  (indexing bool)
  (module-id i64)
  (declarations table.Map)
  (references table.Map)
  (macros table.Map)
  (writes table.Map))

(define (lookup [map : (& table.Map)] [key : (& str)] [fallback : i64]) : i64
  (table.lookup-value-or (table.get-borrowed map key) fallback))

(define (record! [map : (&mut table.Map)] [key : (& str)] [mode : i64])
  (when
    (< mode (lookup map key absent))
    (table.insert-ref! map (string.copy key) mode)))

(define (symbol [form : reader.SpannedSexpr]) : i64
  (match form
    [(Sym id _) (names.intern-syntax-id-value id)]
    [_ -1]))

(define (text [form : reader.SpannedSexpr]) : String
  (match form
    [(Sym id _) (names.intern-syntax-id-text id)]
    [_ ""]))

(define (root [id : i64]) : i64
  (if (names.intern-dotted? id)
    (names.intern-leading-dot-id id)
    id))

;; Positive bindings denote imported modules, negative ones lexical bindings.
;; Consume the alias if present, then take just the first field of the path.
(define (resolve [owner : i64] [env : scope.SymI64Env] [id : i64]) : String
  (when (< id 0) (return ""))
  (let
    [base (root id)]
    [binding (scope.sym-i64-lookup-id-or (& env) base 0)]
    (when (< binding 0) (return ""))
    (when
      (> binding 0)
      (let
        [tail (names.intern-dotted-tail-id id)]
        (when (< tail 0) (return ""))
        (set! owner (- binding 1))
        (set! base (root tail))))
    (string.concat3 (names.intern-str owner) "." (names.intern-str base))))

(define (predicate [form : reader.SpannedSexpr] [negated : bool]) : i64
  (match (reader.spanned-sexpr-items form)
    [(slice op & parts)
      (when
        (and (string.eq (text op) "not") (= (length parts) 1))
        (return (predicate (array-ref parts 0) (not negated))))
      (let
        [all? (= (string.eq (text op) "all") (not negated))]
        [mode
          (if all?
            prod
            tests)]
        (for [part parts]
          (let
            [branch (predicate (deref part) negated)]
            (set!
              mode
              (if all?
                (math.i64-max mode branch)
                (math.i64-min mode branch)))))
        mode)]
    [_
      (let
        [flag (text form)]
        (cond
          [negated prod]
          [(string.eq flag "test") tests]
          [(string.eq flag "compile-profile") profile]
          [(string.contains flag "stress") stress]
          [else prod]))]))

;; The implicit prelude can also be imported under a module alias.
(define (prelude-name [env : scope.SymI64Env] [op : reader.SpannedSexpr]) : String
  (let
    [id (symbol op)]
    (when
      (and (>= id 0) (names.intern-dotted? id))
      (let
        [binding (scope.sym-i64-lookup-id-or (& env) (root id) 0)]
        (when
          (and
            (> binding 0)
            (string.eq (names.intern-str (- binding 1)) "stdlib.core_macros"))
          (return (names.intern-str (names.intern-dotted-tail-id id))))))
    (text op)))

;; One bit per operand. Array take writes both storage and its liveness
;; bitmap. A named borrow puts the lifetime before the place.
(define (places
  [c : (& Census)]
  [env : scope.SymI64Env]
  [op : reader.SpannedSexpr]
  [arity : i64]) : i64
  (match (text op)
    ["&mut"
      (if (= arity 2)
        2
        1)]
    ["__tl_array-take!" 3]
    [(or "set!" "replace!" "__tl_array-set!" "__tl_array-push!" "array-set!") 1]
    [_
      ;; Local macros shadow the prelude, including macros with no writes.
      (unless
        c.indexing
        (let
          [mask (lookup (& c.macros) (resolve c.module-id env (symbol op)) -1)]
          (when (>= mask 0) (return mask))))
      (match (prelude-name env op)
        [(or "+=" "-=" "__tl-project-set-field" "__tl-project-set-field-name")
          1]
        [_ 0])]))

(define (write!
  [c : (&mut Census)]
  [env : scope.SymI64Env]
  [caller : i64]
  [mode : i64]
  [place : reader.SpannedSexpr])
  (match (reader.spanned-sexpr-items place)
    [(slice op arg & _)
      ;; The reader lowers trailing .field to __tl_struct-get. Quoted
      ;; templates also admit the older struct-get and box spellings.
      (match (prelude-name env op)
        [(or "array-ref" "__tl_array-ref" "tuple-ref" "__tl_struct-get"
             "struct-get" "deref" "__tl_box-get" "__tl_box-take" "box-get"
             "box-take" "__tl-project-field" "__tl-project-field-name"
             "__tl-box-place" "slice-mut-view")
          (write! c env caller mode arg)]
        ["unquote"
          ;; An unquoted formal in a template place writes the corresponding
          ;; actual at each invocation. Formal i has binding -2-i.
          (when
            (and c.indexing (>= (symbol arg) 0))
            (let
              [slot (scope.sym-i64-lookup-id-or (& env) (root (symbol arg)) -1)]
              (when
                (< slot -1)
                (when (< slot -64) (io.error "macro place beyond 63 operands"))
                (let
                  [key (resolve c.module-id (scope.sym-i64-empty) caller)]
                  [mask (lookup (& c.macros) key 0)]
                  (table.insert-ref!
                    (&mut c.macros)
                    key
                    (bit-or mask (shl 1 (- -2 slot))))))))]
        [_ unit])]
    [_
      (unless
        c.indexing
        (let
          [key (resolve c.module-id env (symbol place))]
          [decl (lookup (& c.declarations) key absent)]
          (when
            (!= decl absent)
            (record! (&mut c.writes) key (math.i64-max decl mode)))))]))

(define (bind-pattern [env : scope.SymI64Env] [form : reader.SpannedSexpr]) : scope.SymI64Env
  (match (reader.sexpr-view form)
    [(Sym _) (scope.sym-i64-bind-id env (symbol form) -1)]
    [(List (slice head & children))
      (let
        [fields? (string.eq (text head) "fields")]
        (for [child children]
          (let
            [pattern (deref child)]
            ;; A bare field binds itself. [pattern field] binds only pattern.
            (when
              fields?
              (match (reader.spanned-sexpr-view pattern)
                [(BracketList (slice inner _) _) (set! pattern inner)]
                [_ unit]))
            (set! env (bind-pattern env pattern)))))
      env]
    [_ env]))

;; Only observed non-production uses demote a writer. A new helper with no
;; callers still counts as production.
(define (definition!
  [c : (&mut Census)]
  [caller : i64]
  [global? : bool]
  [macro? : bool]
  [mode : i64]) : i64
  (let
    [key (resolve c.module-id (scope.sym-i64-empty) caller)]
    (unless
      c.indexing
      (return (math.i64-max mode (lookup (& c.references) key prod))))
    (when
      (and global? (string.is-string-prefix-at key "compiler_" 0))
      (record! (&mut c.declarations) key mode))
    (when
      (and macro? (< (lookup (& c.macros) key -1) 0))
      (table.insert-ref! (&mut c.macros) key 0))
    mode))

(define (walk
  [c : (&mut Census)]
  [env : scope.SymI64Env]
  [caller : i64]
  [mode : i64]
  [form : reader.SpannedSexpr])
  (match (reader.spanned-sexpr-view form)
    [(Sym _ _)
      (when
        (and c.indexing (!= (symbol form) caller))
        (let
          [key (resolve c.module-id env (symbol form))]
          (unless (string.eq key "") (record! (&mut c.references) key mode))))]
    [(BracketList items _)
      (for [item items]
        (walk c env caller mode (deref item)))]
    [(List (slice op & args) _)
      (let
        [head (text op)]
        [n (length args)]
        [start : i64 0]
        (match head
          [(or "quote" "import" "defstruct" "defenum" "extern") (return unit)]
          ["test" (set! mode tests)]
          ["cfg"
            (for [i (iterator.range 1 n)]
              (let
                [branch (predicate (array-ref args 0) (= i 2))]
                (walk
                  c
                  env
                  caller
                  (math.i64-max mode branch)
                  (array-ref args i))))
            (return unit)]
          [(or "define" "defmacro" "lambda" "with" "foreach")
            (when (= n 0) (return unit))
            (let
              [sig (array-ref args 0)]
              [params (reader.spanned-sexpr-items sig)]
              [macro? (string.eq head "defmacro")]
              (set! start 1)
              (when
                (or macro? (string.eq head "define"))
                (set!
                  caller
                  (symbol
                    (if (> (length params) 0)
                      (array-ref params 0)
                      sig)))
                (set!
                  mode
                  (definition! c caller (>= (symbol sig) 0) macro? mode)))
              (for [i (iterator.range 0 (length params))]
                (match (reader.spanned-sexpr-view (array-ref params i))
                  [(BracketList (slice name & values) _)
                    (when
                      (or (string.eq head "with") (string.eq head "foreach"))
                      (for [v values]
                        (walk c env caller mode (deref v))))
                    (let
                      [binding
                        (if macro?
                          (- -1 i)
                          -1)]
                      (set!
                        env
                        (scope.sym-i64-bind-id env (symbol name) binding)))]
                  [_ unit]))
              (when
                (and (> n 2) (string.eq (text (array-ref args 1)) ":"))
                (set! start 3)))]
          [(or "let" "for" "any?" "all?")
            (while (< start n)
              (match (reader.spanned-sexpr-view (array-ref args start))
                [(BracketList (slice name & values) _)
                  ;; A typed let's (&mut lifetime T) is not a borrow.
                  (let
                    [skip : i64
                      (if (and
                        (> (length values) 2)
                        (string.eq (text (array-ref values 0)) ":"))
                        2
                        0)]
                    (for [i (iterator.range skip (length values))]
                      (walk c env caller mode (array-ref values i))))
                  (set! env (bind-pattern env name))
                  (+= start 1)]
                [_ (break)]))]
          ["match"
            (for [i (iterator.range 0 n)]
              (match (reader.spanned-sexpr-view (array-ref args i))
                [(BracketList (slice pattern & body) _)
                  (let
                    [arm (bind-pattern env pattern)]
                    (for [child body]
                      (walk c arm caller mode (deref child))))]
                [_ (walk c env caller mode (array-ref args i))]))
            (return unit)]
          [_
            (walk c env caller mode op)
            (let
              [mask (places c env op n)]
              [i : i64 0]
              (while (and (!= mask 0) (< i n))
                (when
                  (!= (bit-and mask 1) 0)
                  (write! c env caller mode (array-ref args i)))
                (set! mask (shr mask 1))
                (+= i 1)))])
        (for [i (iterator.range start n)]
          (walk c env caller mode (array-ref args i))))]
    [_ unit]))

(define (imports [env : scope.SymI64Env] [form : reader.SpannedSexpr]) : scope.SymI64Env
  (match (reader.spanned-sexpr-items form)
    [(slice op target & rest)
      (match (text op)
        ["cfg"
          (for [child rest]
            (set! env (imports env (deref child))))]
        ["import"
          (when
            (>= (symbol target) 0)
            (let
              [alias
                (if (= (length rest) 2)
                  (symbol (array-ref rest 1))
                  (names.intern-dotted-final-id (symbol target)))]
              (set! env (scope.sym-i64-bind-id env alias (+ 1 (symbol target))))))]
        [_ unit])]
    [_ unit])
  env)

(define (scan! [c : (&mut Census)] [path : String])
  ;; Only owned names cross file boundaries. Bound reader and interner
  ;; storage by the largest module, independent of the size of the tree.
  (names.intern-reset!)
  (reader.sp-node-pool-reset!)
  (let
    [forms (reader.spanned-sexpr-items (read-file path))]
    [env (scope.sym-i64-empty)]
    [name (string.substring path 4 (- (string.string-length path) 7))]
    [mode
      (if (or
        (string.is-string-prefix-at name "tests/" 0)
        (string.is-string-prefix-at name "test_" 0)
        (string.is-string-prefix-at
          name
          "_tests"
          (- (string.string-length name) 6)))
        tests
        prod)]
    (set! c.module-id (reader.stable-symbol-id name))
    (for [form forms]
      (set! env (imports env (deref form))))
    (for [form forms]
      (walk c env -1 mode (deref form)))))

(define (main) : i64
  (let
    [paths
      (fs.read-dir-split-vec (byte_buf.to-string (io.read-file (io.arg 1))))]
    [c (Census true 0 (table.new) (table.new) (table.new) (table.new))]
    [classes (array "prod" "profile" "stress" "test")]
    ;; Resolve aliases locally on both passes. Index declarations, references
    ;; and macro places before attributing any writes, regardless of file order.
    (for [pass (iterator.range 0 2)]
      (set! c.indexing (= pass 0))
      (for [i (iterator.range 0 (fs.string-vector-len (& paths)))]
        (scan! (&mut c) (fs.string-vector-get (& paths) i ""))))
    (for [i (iterator.range 0 (table.iter-end (& c.writes)))]
      (match (table.entry-at (& c.writes) i)
        [(EntrySome key mode)
          (let
            [dot (string.index-of-byte key 0 46)]
            (io.print
              "{}\tsrc/{}.tl\t{}\n"
              (array-ref classes mode)
              (string.substring key 0 dot)
              (string.substring
                key
                (+ dot 1)
                (- (string.string-length key) (+ dot 1)))))]
        [_ unit]))
    0))