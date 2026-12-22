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
(import (hashmap.hashmap String i64) as m)

(define (read-file [path : String]) : reader.ResultSpannedSexpr
  (let
    [source (byte_buf.to-string (io.read-file path))]
    [tokens (try (lex.spanned-result (& source)))]
    [cursor (__tl_make-array i64 1)]
    (reader.list-spanned-items-result
      (& tokens)
      (&mut cursor)
      (token.SourceSpan 1 1 1 1)
      (token.tag-end)
      (reader.spanned-sexpr-builder-new)
      false)))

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

(defenum Use
  (Top)
  (Read)
  (Unknown)
  (Write))

(defstruct Census
  (indexing bool)
  (module-id i64)
  (imports scope.SymI64Env)
  (declarations m.Map)
  (scalars m.Map)
  (references m.Map)
  (macros m.Map)
  (certain m.Map)
  (gate m.Map))

(define (lookup [map : (& m.Map)] [key : (& str)] [fallback : i64]) : i64
  (m.lookup-value-or (m.get-borrowed map key) fallback))

(define (record! [map : (&mut m.Map)] [key : (& str)] [mode : i64])
  (when
    (< mode (lookup map key absent))
    (m.insert-ref! map (string.copy key) mode)))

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

(define (predicate [form : reader.SpannedSexpr] [negated : bool]) : i64
  (match (reader.spanned-sexpr-items form)
    [(slice op & parts)
      (when
        (and (string.eq (text op) "not") (= (length parts) 1))
        (return (predicate (array-ref parts 0) (not negated))))
      (let
        [all? (= (string.eq (text op) "all") (not negated))]
        [mode prod]
        (unless all? (set! mode tests))
        (for [part parts]
          (let
            [branch (predicate (deref part) negated)]
            (if all?
              (set! mode (math.i64-max mode branch))
              (set! mode (math.i64-min mode branch)))))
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

(define (qualified [owner : i64] [id : i64]) : String
  (when (or (< owner 0) (< id 0)) (return ""))
  (string.concat3 (names.intern-str owner) "." (names.intern-str id)))

;; Only the campaign inventory uses caller evidence. The gate charges a
;; production helper even if every visible caller happens to be a test.
(define (observe!
  [c : (&mut Census)]
  [caller : i64]
  [mode : i64]
  [use : Use]
  [key : String]) : i64
  (when c.indexing (record! (&mut c.references) key mode) (return -1))
  (let
    [kind (math.i64-max mode (lookup (& c.declarations) key absent))]
    (when
      (and
        (< kind absent)
        (not (and (= use Read) (= (lookup (& c.scalars) key 0) 1))))
      (record! (&mut c.gate) key kind)
      (when
        (= use Write)
        (let
          [owner (qualified c.module-id caller)]
          [source (lookup (& c.references) owner prod)]
          (record! (&mut c.certain) key (math.i64-max kind source))))))
  (match key
    [(or "stdlib.core_macros.+=" "stdlib.core_macros.-="
         "stdlib.core_macros.__tl-project-set-field"
         "stdlib.core_macros.__tl-project-set-field-name")
      1]
    [_ (lookup (& c.macros) key -1)]))

;; Try all bindings, including alternative cfg imports. A dotted spelling
;; can project a local global, a selected item or a qualified member. Keep
;; the root in each case. Only an actual lexical binding shadows them.
(define (reference!
  [c : (&mut Census)]
  [env : scope.SymI64Env]
  [caller : i64]
  [mode : i64]
  [use : Use]
  [id : i64]) : i64
  (when (< id 0) (return -1))
  (let
    [base (root id)]
    [mask : i64 -1]
    [binding (scope.sym-i64-lookup-id-or (& env) base 1)]
    (when (< binding 0) (return -1))
    ;; A prelude-style binder may shadow the global. Count it conservatively.
    (when (= binding 0) (set! use Unknown))
    (unless
      (and c.indexing (= id caller))
      (set! mask (observe! c caller mode use (qualified c.module-id base))))
    (for [alias (array base -1)]
      (let
        [cursor c.imports.head]
        (while true
          (let
            [target
              (scope.sym-i64-next-key-of! (& c.imports) (&mut cursor) alias -1)]
            (when (< target 0) (break))
            (let
              [key
                (if (= alias -1)
                  (qualified (names.intern-dotted-prefix-id target) base)
                  (names.intern-str target))]
              (set! mask (math.i64-max mask (observe! c caller mode use key))))
            (when
              (and (= alias base) (names.intern-dotted? id))
              (let
                [key (qualified target (root (names.intern-dotted-tail-id id)))]
                (set! mask (math.i64-max mask (observe! c caller mode use key)))))))))
    mask))

;; Direct write evidence is independent of the gate. Propagate a place
;; through projections and through unquoted macro parameters, one bit per
;; operand. A named borrow puts its lifetime before the place.
(define (places [head : (& str)] [use : Use] [arity : i64] [mask : i64]) : i64
  (match head
    ["&mut"
      (if (= arity 2)
        2
        1)]
    ["__tl_array-take!" 3]
    [(or "+=" "-=" "__tl-project-set-field" "__tl-project-set-field-name")
      (if (< mask 0)
        1
        mask)]
    [(or "set!" "replace!" "__tl_array-set!" "__tl_array-push!" "array-set!") 1]
    [(or "array-ref" "__tl_array-ref" "tuple-ref" "__tl_struct-get" "struct-get"
         "deref" "__tl_box-get" "__tl_box-take" "box-get" "box-take"
         "__tl-project-field" "__tl-project-field-name" "__tl-box-place"
         "slice-mut-view")
      (if (= use Write)
        1
        0)]
    [_ (math.i64-max mask 0)]))

(define (bind-pattern [env : scope.SymI64Env] [form : reader.SpannedSexpr]) : scope.SymI64Env
  (match (reader.spanned-sexpr-view form)
    [(Sym _ _) (scope.sym-i64-bind-id env (symbol form) -1)]
    ;; A bare field binds itself. [pattern field] binds only pattern.
    [(BracketList (slice inner _) _) (bind-pattern env inner)]
    [(List (slice _ & children) _)
      (for [child children]
        (set! env (bind-pattern env (deref child))))
      env]
    [_ env]))

(define (walk
  [c : (&mut Census)]
  [env : scope.SymI64Env]
  [caller : i64]
  [mode : i64]
  [use : Use]
  [form : reader.SpannedSexpr])
  (match (reader.spanned-sexpr-view form)
    [(Sym _ _)
      (reference! c env caller mode use (symbol form))
      unit]
    [(BracketList items _)
      (for [item items]
        (walk c env caller mode Unknown (deref item)))]
    [(List (slice op & args) _)
      (let
        [head (text op)]
        [n (length args)]
        [start : i64 0]
        [mask : i64 0]
        [child Unknown]
        ;; Declaration keywords can also name ordinary expression calls.
        [typed? (and (> n 2) (string.eq (text (array-ref args 1)) ":"))]
        (unless
          (or (= use Top) typed?)
          (match head
            [(or "define" "defmacro") (set! head "")]
            [_ unit]))
        (match head
          ["cfg"
            (for [i (iterator.range 1 n)]
              (let
                [branch (predicate (array-ref args 0) (= i 2))]
                [kind (math.i64-max mode branch)]
                (walk c env caller kind use (array-ref args i))))
            (return unit)]
          [(or "define" "defmacro" "lambda" "with" "foreach")
            (when (= n 0) (return unit))
            (let
              [sig (array-ref args 0)]
              [params (reader.spanned-sexpr-items sig)]
              [macro? (string.eq head "defmacro")]
              [resource?
                (or (string.eq head "with") (string.eq head "foreach"))]
              (set! start 1)
              (set! child Read)
              (when
                (or macro? (string.eq head "define"))
                (set! caller (symbol sig))
                (when
                  (> (length params) 0)
                  (set! caller (symbol (array-ref params 0))))
                (when
                  c.indexing
                  (let
                    [key (qualified c.module-id caller)]
                    (when macro? (record! (&mut c.macros) key 0))
                    (when
                      (and (>= (symbol sig) 0) (> n 2))
                      (record! (&mut c.declarations) key mode)
                      (match (text (array-ref args 2))
                        [(or "i64" "i32" "i16" "i8" "u64" "u32" "u16" "u8" "f32"
                             "f64" "bool" "char")
                          (record! (&mut c.scalars) key 1)]
                        [_ (record! (&mut c.scalars) key 0)])))))
              (for [i (iterator.range 0 (length params))]
                (match (reader.spanned-sexpr-view (array-ref params i))
                  [(BracketList (slice name & values) _)
                    (when
                      resource?
                      (for [v values]
                        (walk c env caller mode Unknown (deref v))))
                    (let
                      [slot : i64 -1]
                      (when macro? (set! slot (- -1 i)))
                      (set! env (scope.sym-i64-bind-id env (symbol name) slot)))]
                  [_ unit]))
              (when typed? (set! start 3)))]
          ["let"
            (set! child Read)
            (while (< start n)
              (match (reader.spanned-sexpr-view (array-ref args start))
                [(BracketList (slice name value & rest) _)
                  (when (= (length rest) 2) (set! value (array-ref rest 1)))
                  (walk c env caller mode Read value)
                  (set! env (bind-pattern env name))
                  (+= start 1)]
                [_ (break)]))]
          ["match"
            (for [arg args]
              (match (reader.spanned-sexpr-view (deref arg))
                [(BracketList (slice pattern & body) _)
                  (let
                    [arm (bind-pattern env pattern)]
                    (for [item body]
                      (walk c arm caller mode Read (deref item))))]
                [_ (walk c env caller mode Unknown (deref arg))]))
            (return unit)]
          [_
            (when
              (and c.indexing (= use Write) (string.eq head "unquote") (= n 1))
              (let
                [id (symbol (array-ref args 0))]
                [slot (scope.sym-i64-lookup-id-or (& env) id -1)]
                (when
                  (and (< slot -1) (>= slot -64))
                  (let
                    [key (qualified c.module-id caller)]
                    [bits (lookup (& c.macros) key 0)]
                    [bit (shl 1 (- -2 slot))]
                    (m.insert-ref! (&mut c.macros) key (bit-or bits bit))))))
            (when (< (symbol op) 0) (walk c env caller mode Unknown op))
            (let
              [known (reference! c env caller mode Unknown (symbol op))]
              (set! mask (places head use n known)))
            ;; Calls, projections, addresses and new syntax default to Unknown.
            ;; Only reserved scalar operators and bare scalar values in body
            ;; position qualify as reads. A macro can replace a prelude name.
            (match head
              [(or "+" "-" "*" "/" "%" "=" "!=" "<" "<=" ">" ">=" "neg" "not"
                   "begin" "if" "while" "unsafe" "return")
                (unless (= use Unknown) (set! child Read))]
              ["test" (when (= use Top) (set! mode tests) (set! start 1))]
              ["module" (when (= use Top) (set! start 1) (set! child Top))]
              [(or "import" "defstruct" "defenum" "extern")
                (when
                  (and (= use Top) (> n 0) (>= (symbol (array-ref args 0)) 0))
                  (return unit))]
              [_ unit])])
        (for [i (iterator.range start n)]
          (let
            [arg (array-ref args i)]
            [role child]
            (when (= (bit-and mask 1) 1) (set! role Write))
            (walk c env caller mode role arg)
            (set! mask (shr mask 1))
            (match head
              [(or "for" "any?" "all?")
                (match (reader.spanned-sexpr-view arg)
                  [(BracketList (slice name & _) _)
                    (set! env (scope.sym-i64-bind-id env (symbol name) 0))]
                  [_ unit])]
              [_ unit]))))]
    [_ unit]))

(define (imports [env : scope.SymI64Env] [form : reader.SpannedSexpr]) : scope.SymI64Env
  (match (reader.spanned-sexpr-items form)
    [(slice op target & rest)
      (match (text op)
        [(or "cfg" "module")
          (for [item rest]
            (set! env (imports env (deref item))))]
        ["import"
          (let
            [id (symbol target)]
            (when (< id 0) (return env))
            (let
              [alias (names.intern-dotted-final-id id)]
              (when
                (= (length rest) 2)
                (set! alias (symbol (array-ref rest 1))))
              (when (string.eq (names.intern-str alias) "*") (set! alias -1))
              (set! env (scope.sym-i64-bind-id env id alias))))]
        [_ unit])]
    [_ unit])
  env)

(define (scan! [c : (&mut Census)] [path : String])
  ;; Only owned names cross file boundaries. Bound reader and interner
  ;; storage by the largest module, independent of the size of the tree.
  (names.intern-reset!)
  (reader.sp-node-pool-reset!)
  (let
    [forms
      (match (read-file (string.copy path))
        [(Ok content) (reader.spanned-sexpr-items content)]
        [(Err err)
          (io.error
            (string.concat3-borrowed path ": " (token.source-error-message err)))])]
    [env (scope.sym-i64-empty)]
    [size (- (string.string-length path) 7)]
    [name (string.substring path 4 size)]
    [mode
      (if (or
        (string.is-string-prefix-at name "tests/" 0)
        (string.is-string-prefix-at name "test_" 0)
        (string.is-string-prefix-at name "_tests" (- size 6)))
        tests
        prod)]
    (set! c.module-id (reader.stable-symbol-id name))
    (for [form forms]
      (set! env (imports env (deref form))))
    (set! c.imports env)
    (for [form forms]
      (walk c (scope.sym-i64-empty) -1 mode Top (deref form)))))

(define (main) : i64
  (let
    [paths
      (fs.read-dir-split-vec (byte_buf.to-string (io.read-file (io.arg 1))))]
    [empty (scope.sym-i64-empty)]
    [c (Census true 0 empty (m.new) (m.new) (m.new) (m.new) (m.new) (m.new))]
    [classes (array "prod" "profile" "stress" "test" "-")]
    (for [pass (iterator.range 0 2)]
      (set! c.indexing (= pass 0))
      (for [i (iterator.range 0 (fs.string-vector-len (& paths)))]
        (scan! (&mut c) (fs.string-vector-get (& paths) i ""))))
    (for [i (iterator.range 0 (m.iter-end (& c.gate)))]
      (match (m.entry-at (& c.gate) i)
        [(EntrySome key mode)
          (unless (string.is-string-prefix-at key "compiler_" 0) (continue))
          (let
            [owner (string.replace (string.copy key) "." ".tl\t")]
            (io.print
              "{}\tsrc/{}\t{}\n"
              (array-ref classes (lookup (& c.certain) key absent))
              owner
              (array-ref classes mode)))]
        [_ unit]))
    0))