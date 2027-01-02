(import compiler_tli_extract as extract)
(import compiler_tli_codec as codec)
(import compiler_tli_types as tli)
(import compiler_tli_hydrate as hydrate)
(import tlci_core as tlci)
(import compiler_typecheck_api as api)
(import compiler_ast_types as ast)
(import compiler_builtin_ids as cbi)
(import compiler_diagnostic as diag)
(import compiler_intern as ci)
(import compiler_ir_text as irt)
(import compiler_symbols as csym)
(import compiler_typecheck_core as tc)
(import sym_i64_env)
(import stdlib.byte_buf)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.test)
(import stdlib.vector)
(import (vector.vector String) as strings)

(define (tli-test-bytes-eq?
  [left : (& left (__tl_dyn-array u8))]
  [right : (& right (__tl_dyn-array u8))]) : bool
  (let
    [equal? : bool (= (array-length left) (array-length right))]
    [index : i64 0]
    (while (and equal? (< index (array-length left)))
      (if (= (array-ref left index) (array-ref right index))
        unit
        (set! equal? false))
      (+= index 1))
    equal?))

(define (extract-fixture) : String
  "(module fixture)
(import stdlib.string)
(import stdlib.io)
(import stdlib.arena)
(defstruct Handle (:must-use) (:opaque) (:cleanup close-handle)
  (code i8) (fd i64 (:cleanup close-fd) (:opaque)))
(define (close-fd [fd : i64]) : unit unit)
(defenum Event (Empty) (Ready i64))
(defstruct Raw (:repr c) (code i8) (fd i32 (:align 8)))
(defstruct Borrowed (:lifetimes r) (fd (& r i64)))
(define (borrow [value : (& r i64)]) : (Borrowed r) (Borrowed value))
(define value : i64 (comptime (+ 20 22)))
(define converted : f64 (cast (comptime 42) : f64))
(define g : String \"\")
(define (stash) : unit (set! g (string.append \"a\" \"b\")))
(define (relay) : unit (stash))
(define (arena-handle [a : arena.Arena]) : arena.Arena a)
(define (stash-in-arena [a : arena.Arena]) : unit
  (in-arena (arena-handle a) (set! g (string.copy \"kept\"))))
(define (put [out : (&mut String)]) : unit
  (set! (deref out) (string.append \"a\" \"b\")))
(define (scoped [f : (-> unit)]) : unit (with-arena phase (f)))
(define (noop) : unit unit)
(define (caller [x : i64]) : unit (scoped noop))
(define (forward [a : (-> unit)] [b : (-> unit)]) : unit (scoped b))
(define (wrap [a : (-> unit)] [b : (-> unit)]) : unit
  (scoped b)
  (with-arena phase (b)))
(define (startup) : i64 3)
(define first : i64 (startup))
(define second : i64 (startup))
(defmacro (emit-runtime [f : Expr] [v : Expr]) : Decls
  `(begin
    (define (,f) : unit (set! g (string.append \"a\" \"b\")))
    (define ,v : i64 (startup))))
(emit-runtime mutate generated)
(define (stop) : never (io.panic \"stop\"))
(unsafe (define (unsafe-id [x : i64]) : i64 x))
(defdispatch dispatch (scalar startup))
(unsafe (extern (foreign [fixed : i64] [tail : ...i64]) : i64 (:symbol \"external_name\")))
(unsafe (extern errno-slot (:symbol \"errno_slot\") (:link-lib \"crt_fixture\") : i64))
(defmacro (keep [value : Expr]) : Expr value)
(define (hidden-unsafe) : i64 (unsafe 1))
(define (via-hidden) : i64 (hidden-unsafe))
(define (reads-errno) : i64 (unsafe errno-slot))
")

(define (extract-fixture-bundle-named-flags
  [module-name : String]
  [source : String]
  [flags : i64]) : tli.TliBundle
  (api.compiler-typecheck-reset-load-session!)
  (let
    [cfgs : sym_i64_env.SymI64Env (api.typecheck-compiler-source-language-cfgs)]
    [roots : strings.Vec (strings.new)]
    [sources : (__tl_dyn-array extract.TliSource)
      (__tl_make-array
        (extract.TliSource
          module-name
          ""
          (extract.tli-extract-sha256 (byte_buf.str-as-bytes (& source)))))]
    [bundle : tli.TliBundle
      (match (api.typecheck-compiler-source-load (string.copy (& source)))
        [(Ok decls paths _ _)
          (match (extract.tli-extract
            (api.typecheck-request-serial
              (ast.AstProgram.Program (box decls))
              paths
              roots
              ""
              cfgs
              (tc.tc-prefix-default-cache-scope))
            (& sources)
            flags
            "test"
            "x86_64-unknown-linux-gnu")
            [(Ok bundle) bundle]
            [(Err message) (io.panic message)])]
        [(Err failure)
          (io.panic
            (diag.compiler-diagnostic-render (& (__tl-box-place failure))))])]
    [encoded : (__tl_dyn-array u8) (codec.tli-encode-bundle (& bundle))]
    (match (codec.tli-decode-bundle (& encoded))
      [(Ok decoded)
        (test.assert-true
          (tli-test-bytes-eq?
            (& encoded)
            (& (codec.tli-encode-bundle (& decoded))))
          "extract, decode and re-encode agree byte-for-byte")
        decoded]
      [(Err failure) (io.panic failure.message)])))

(define (extract-fixture-bundle-flags [source : String] [flags : i64]) : tli.TliBundle
  (extract-fixture-bundle-named-flags "fixture" source flags))

(define (extract-fixture-bundle [source : String]) : tli.TliBundle
  (extract-fixture-bundle-flags source tli.tli-is-stdlib-bundle))

(define (extract-fixture-module-named-flags
  [module-name : String]
  [source : String]
  [flags : i64]) : tli.TliModuleRecord
  (let
    [decoded : tli.TliBundle
      (extract-fixture-bundle-named-flags module-name source flags)]
    [live : (__tl_dyn-array bool) (__tl_make-array true)]
    (test.assert-i64-eq (array-length decoded.modules) 1 "one requested module")
    (tuple-ref (__tl_array-take! decoded.modules live 0) 1)))

(define (extract-fixture-module-flags [source : String] [flags : i64]) : tli.TliModuleRecord
  (extract-fixture-module-named-flags "fixture" source flags))

(define (extract-fixture-module [source : String]) : tli.TliModuleRecord
  (extract-fixture-module-flags source tli.tli-is-stdlib-bundle))

(define (extract-assert-impure
  [row : (& row tli.TliModuleRecord)]
  [name : (& str)]) : unit
  (test.assert-i64-eq
    (bit-and (extract-fixture-fn row name).summary.effect-flags 4)
    0
    (string.copy name)))

(define (extract-fixture-fn
  [row : (& row tli.TliModuleRecord)]
  [name : (& str)]) : (& row tli.TliFnDecl)
  (for [index (iterator.range 0 (array-length row.functions))]
    (when
      (string.eq (& (array-ref row.functions index).name) name)
      (return (& (array-ref row.functions index)))))
  (io.panic name))

(define (extract-fixture-value
  [row : (& row tli.TliModuleRecord)]
  [name : (& str)]) : (& row tli.TliValueDecl)
  (for [index (iterator.range 0 (array-length row.values))]
    (when
      (string.eq (& (array-ref row.values index).name) name)
      (return (& (array-ref row.values index)))))
  (io.panic name))

(test
  tli-checked-program-roundtrip
  (let
    [row : tli.TliModuleRecord (extract-fixture-module (extract-fixture))]
    (test.assert-string-eq (& row.name) "fixture" "module owner")
    (test.assert-i64-eq (array-length row.imports) 3 "three import edges")
    (test.assert-i64-eq (array-length row.types) 4 "structs and enum")
    (let
      [event (& (array-ref row.types 1))]
      [handle (& (array-ref row.types 2))]
      (test.assert-string-eq (& event.name) "Event" "enum row")
      (test.assert-i64-eq event.layout-size 16 "tag and payload size")
      (test.assert-i64-eq event.layout-align 8 "payload alignment")
      (match (& event.body)
        [(Enum variants)
          (test.assert-i64-eq (array-length variants) 2 "two variants")]
        [_ (io.panic "expected enum")])
      (test.assert-string-eq (& handle.name) "Handle" "struct row")
      (test.assert-i64-eq handle.flags 19 "must-use, opaque, cleanup")
      (test.assert-i64-eq (array-ref row.types 3).repr-kind 1 "repr c")
      (test.assert-i64-eq handle.layout-size 16 "struct size")
      (test.assert-i64-eq handle.layout-align 8 "struct alignment")
      (match (& handle.cleanup)
        [(Fn name)
          (test.assert-string-eq name "fixture/close-handle" "type cleanup")]
        [_ (io.panic "expected type cleanup")])
      (match (& handle.body)
        [(Struct fields)
          (test.assert-true (not (array-ref fields 0).opaque?) "public field")
          (let
            [fd (& (array-ref fields 1))]
            (test.assert-true fd.opaque? "opaque field")
            (test.assert-i64-eq fd.byte-offset 8 "checked field offset")
            (match (& fd.cleanup)
              [(Fn name)
                (test.assert-string-eq name "fixture/close-fd" "field cleanup")]
              [_ (io.panic "expected field cleanup")]))]
        [_ (io.panic "expected struct")]))
    (let
      [stash (extract-fixture-fn (& row) "stash")]
      [relay (extract-fixture-fn (& row) "relay")]
      [scoped (extract-fixture-fn (& row) "scoped")]
      [stop (extract-fixture-fn (& row) "stop")]
      [foreign (extract-fixture-fn (& row) "foreign")]
      [unsafe-id (extract-fixture-fn (& row) "unsafe-id")]
      [borrow (extract-fixture-fn (& row) "borrow")]
      (test.assert-string-eq
        (& stash.link-symbol)
        "fixture/stash"
        "canonical function symbol")
      (test.assert-i64-eq
        (bit-and relay.summary.effect-flags 16)
        16
        "transitive arena global escape")
      (test.assert-i64-eq
        scoped.summary.arena-arg-store-mask
        1
        "arena-scoped parameter call")
      (test.assert-i64-eq
        (bit-and stop.summary.effect-flags 8)
        8
        "never returns")
      (test.assert-i64-eq
        (bit-and unsafe-id.summary.effect-flags 1)
        1
        "unsafe declaration")
      ;; PURE (4) certifies the transitive comptime-purity walk.
      (test.assert-i64-eq
        (bit-and (extract-fixture-fn (& row) "startup").summary.effect-flags 4)
        4
        "pure body")
      (extract-assert-impure (& row) "hidden-unsafe")
      (extract-assert-impure (& row) "via-hidden")
      (extract-assert-impure (& row) "reads-errno")
      (extract-assert-impure (& row) "stop")
      (extract-assert-impure (& row) "unsafe-id")
      (test.assert-i64-eq foreign.abi 3 "typed C vararg wire tag")
      (test.assert-string-eq
        (& foreign.link-symbol)
        "external_name"
        "explicit extern symbol")
      (test.assert-i64-eq
        (array-length foreign.params)
        2
        "fixed parameters and typed tail")
      (match (& borrow.return-type)
        [(StructArgs name lifetimes)
          (test.assert-string-eq name "fixture/Borrowed" "qualified nominal")
          (test.assert-string-eq
            (& (array-ref lifetimes 0))
            "r"
            "portable lifetime")]
        [_ (io.panic "expected lifetime-parameterized nominal")])
      (test.assert-i64-eq
        (array-length
          (array-ref row.global-write-sets stash.summary.global-write-set))
        1
        "one direct global write")
      (test.assert-i64-eq
        (array-length
          (array-ref row.global-write-sets relay.summary.global-write-set))
        1
        "one transitive global write")
      (let
        [write
          (&
            (array-ref
              (array-ref row.global-write-sets relay.summary.global-write-set)
              0))]
        (test.assert-string-eq
          (& write.symbol)
          "fixture/g"
          "global write symbol")
        (test.assert-i64-eq (cast write.flags : i64) 2 "transitive write flag"))
      (test.assert-i64-eq
        (cast
          (array-ref
            (array-ref row.global-write-sets stash.summary.global-write-set)
            0).flags
          : i64)
        1
        "direct write flag")
      (test.assert-i64-eq
        (extract-fixture-fn (& row) "stash-in-arena").summary.global-write-set
        stash.summary.global-write-set
        "summaries writing the same globals share a write set")
      (test.assert-i64-eq
        (extract-fixture-fn (& row) "borrow").summary.global-write-set
        -1
        "a function writing no global names no write set"))
    (let
      [explicit (extract-fixture-fn (& row) "stash-in-arena")]
      [put (extract-fixture-fn (& row) "put")]
      [caller (extract-fixture-fn (& row) "caller")]
      [forward (extract-fixture-fn (& row) "forward")]
      [wrap (extract-fixture-fn (& row) "wrap")]
      [mutate (extract-fixture-fn (& row) "mutate")]
      (test.assert-i64-eq
        (bit-and explicit.summary.effect-flags 16)
        16
        "a caller's handle may be the ambient arena's")
      (test.assert-i64-eq
        (bit-and put.summary.effect-flags 288)
        256
        "ambient arena argument store has its own effect bit")
      (test.assert-i64-eq caller.summary.arena-arg-store-mask 0 "plain caller")
      (test.assert-i64-eq
        forward.summary.arena-arg-store-mask
        2
        "callback forwarded to an arena-scoped call")
      (test.assert-i64-eq
        wrap.summary.arena-arg-store-mask
        2
        "direct call of parameter 1")
      (test.assert-i64-eq
        (bit-and mutate.summary.effect-flags 6)
        0
        "generated function is runtime and can mutate globals")
      (test.assert-i64-eq
        (array-length
          (array-ref row.global-write-sets mutate.summary.global-write-set))
        1
        "generated function records its global write"))
    (test.assert-i64-eq (bit-and row.flags 1) 1 "module has global inits")
    (test.assert-i64-eq
      (array-length row.global-inits)
      1
      "one startup wrapper per module")
    (test.assert-string-eq
      (& (array-ref row.global-inits 0))
      "__tl_mod_init_fixture"
      "module startup wrapper symbol")
    (let
      [value (extract-fixture-value (& row) "value")]
      [converted (extract-fixture-value (& row) "converted")]
      [generated (extract-fixture-value (& row) "generated")]
      [foreign-value (extract-fixture-value (& row) "errno-slot")]
      (test.assert-true foreign-value.is-extern "extern value is marked")
      (test.assert-true (not value.is-extern) "local value is marked")
      (test.assert-i64-eq
        (array-length foreign-value.extern-link-inputs)
        1
        "extern value link input")
      (test.assert-string-eq
        (& (array-ref foreign-value.extern-link-inputs 0).name)
        "crt_fixture"
        "extern value links its declared library")
      (test.assert-i64-eq
        value.flags
        4
        "comptime expression has a runtime init")
      (test.assert-i64-eq
        converted.flags
        4
        "cast comptime expression has a runtime init")
      (test.assert-i64-eq
        generated.flags
        4
        "generated value has a runtime init")
      (match (& converted.ty)
        [(F64) unit]
        [_ (io.panic "expected an f64 value")])
      (match (& converted.const-value)
        [(None) unit]
        [_ (io.panic "cast comptime initializer has no static payload")]))
    (let
      [emitter (& (array-ref row.macros 0))]
      [macro (& (array-ref row.macros 1))]
      (test.assert-i64-eq
        (cast emitter.result-kind : i64)
        1
        "declaration macro result")
      (test.assert-i64-eq
        (cast macro.result-kind : i64)
        0
        "expression macro result")
      (test.assert-string-eq
        (& macro.identity)
        "fixture/keep"
        "canonical macro identity")
      (test.assert-i64-eq
        macro.tlci-entry-index
        -1
        "source macro has no native entry")
      (test.assert-i64-eq
        (array-length macro.params)
        1
        "macro parameter preserved"))))

(define (extract-assert-arena-mask
  [row : (& row tli.TliModuleRecord)]
  [name : (& str)]
  [mask : i64]) : unit
  (test.assert-i64-eq
    (extract-fixture-fn row name).summary.arena-arg-store-mask
    mask
    (string.copy name)))

(define (extract-assert-dispatch-mask
  [row : (& row tli.TliModuleRecord)]
  [name : (& str)]
  [mask : i64]) : unit
  (for [i (iterator.range 0 (array-length row.dispatches))]
    (let
      [entry (& (array-ref row.dispatches i))]
      (when
        (string.eq (& entry.name) name)
        (test.assert-i64-eq
          entry.summary.arena-arg-store-mask
          mask
          (string.copy name))
        (return unit))))
  (test.assert-true false (string.copy name)))

(test
  tli-fnflow-match
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(defenum Gate (f) (Skip))
(define (known [f : (-> unit)] [gate : Gate]) : unit
  (match gate [f (with-arena phase (f))] [Skip unit]))
(define (nested [f : (-> unit)] [gate : Gate]) : unit
  (match (let [g gate] g) [f (with-arena phase (f))] [Skip unit]))
(define (bound [g : (-> unit)]) : unit
  (match (let [h g] h) [f (with-arena phase (f))]))
")]
    (extract-assert-arena-mask (& row) "known" 1)
    (extract-assert-arena-mask (& row) "nested" 1)
    (extract-assert-arena-mask (& row) "bound" 1)))

(test
  tli-fnflow-loop
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (repeat [a : (-> unit)] [b : (-> unit)] [more : bool]) : unit
  (let [f a] (while more (with-arena phase (f)) (set! f b))))
(define (reset [a : (-> unit)] [b : (-> unit)] [more : bool]) : unit
  (while more (let [f a] (with-arena phase (f)) (set! f b))))
(define (condition [a : (-> unit)] [b : (-> unit)] [more : bool]) : unit
  (let [f a] [g a]
    (while (begin (with-arena phase (f)) more)
      (set! f g)
      (while more (set! g b)))))
")]
    (extract-assert-arena-mask (& row) "repeat" 3)
    (extract-assert-arena-mask (& row) "reset" 1)
    (extract-assert-arena-mask (& row) "condition" 3)))

(test
  tli-fnflow-try
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(defenum Task (OkTask i64) (ErrTask (-> unit)))
(defenum Action (OkAction (-> unit)) (ErrAction i64))
(define (relay [task : Task]) : Task (try task) (OkTask 1))
(define (invoke [task : Task]) : unit
  (match (relay task) [(ErrTask f) (with-arena phase (f))] [_ unit]))
(define (success [action : Action]) : Action
  (let [f (try action)] (with-arena phase (f)) (ErrAction 1)))
(define (discard [action : Action]) : Action (try action) (ErrAction 1))
")]
    (extract-assert-arena-mask (& row) "invoke" 1)
    (extract-assert-arena-mask (& row) "success" 1)
    (extract-assert-arena-mask (& row) "discard" 0)))

(test
  tli-fnflow-lambda
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (run [cb : (-> unit)]) : unit (cb))
(define (ignore [cb : (-> unit)]) : unit unit)
(define (pass [cb : (-> unit)]) : (-> unit) cb)
(define (via-result [f : (-> unit)]) : unit
  (let [cb (pass (lambda () : unit (with-arena phase (f))))] (cb)))
(define (separate [f : (-> unit)]) : unit
  (let [cb (lambda () : unit (with-arena phase (f)))]
       [other (lambda () : unit (f))]
    (other)))
(define (dormant [f : (-> unit)]) : unit
  (let [cb (lambda () : unit (with-arena phase (f)))] (f)))
(define (active [f : (-> unit)]) : unit
  (let [cb (lambda () : unit (with-arena phase (f)))] [alias cb] (alias)))
(define (forward [f : (-> unit)]) : unit
  (let [cb (lambda () : unit (with-arena phase (f)))] (run cb)))
(unsafe (define (erase [entry : (-> unit)]) : i64 (unsafe (cast entry : i64))))
(define (handoff [f : (-> unit)]) : i64
  (unsafe (erase (lambda () : unit (with-arena phase (f))))))
(define (ignored [f : (-> unit)]) : unit
  (ignore (lambda () : unit (with-arena phase (f)))))
")]
    (extract-assert-arena-mask (& row) "dormant" 0)
    (extract-assert-arena-mask (& row) "active" 1)
    (extract-assert-arena-mask (& row) "forward" 1)
    (extract-assert-arena-mask (& row) "via-result" 1)
    (extract-assert-arena-mask (& row) "separate" 0)
    (extract-assert-arena-mask (& row) "handoff" 1)
    (extract-assert-arena-mask (& row) "ignored" 0)))

(test
  tli-fnflow-lambda-store
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop [x : i64]) : unit unit)
(define slot : (-> i64 unit) noop)
(define (call-slot) : unit (with-arena phase (slot 1)))
(define (numeric [f : (-> i64 unit)]) : i64
  (unsafe (cast (ptr->int (ptr-addr-of f)) : i64)))
(define (dormant [f : (-> i64 unit)]) : unit
  (let [cb (lambda () : unit (set! slot f))] (f 1)))
(define (active [f : (-> i64 unit)]) : unit
  (let [cb (lambda () : unit (set! slot f))] (cb)))
")]
    (extract-assert-arena-mask (& row) "numeric" 0)
    (extract-assert-arena-mask (& row) "dormant" 0)
    (extract-assert-arena-mask (& row) "active" 1)))

(test
  tli-fnflow-declaration-order
  ;; The closure starts empty only while helper's summary is pending. An
  ;; unrelated store or return must not become a possible scoped call.
  (let
    [first : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(define slot : (-> unit) noop)
(define (save [f : (-> unit)]) : unit (set! slot f))
(define (pass [f : (-> unit)]) : (-> unit) f)
(define (wrap [f : (-> unit)]) : unit
  (let [h (lambda () : unit (helper f))] (with-arena phase (h))))
(define (helper [g : (-> unit)]) : unit (g))
")]
    (extract-assert-arena-mask (& first) "wrap" 1)
    (extract-assert-arena-mask (& first) "save" 0)
    (extract-assert-arena-mask (& first) "pass" 0))
  (let
    [last : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(define slot : (-> unit) noop)
(define (save [f : (-> unit)]) : unit (set! slot f))
(define (pass [f : (-> unit)]) : (-> unit) f)
(define (helper [g : (-> unit)]) : unit (g))
(define (wrap [f : (-> unit)]) : unit
  (let [h (lambda () : unit (helper f))] (with-arena phase (h))))
")]
    (extract-assert-arena-mask (& last) "wrap" 1)
    (extract-assert-arena-mask (& last) "save" 0)
    (extract-assert-arena-mask (& last) "pass" 0)))

(test
  tli-fnflow-pending-siblings
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (run [a : (-> unit)] [b : (-> unit)] [c : (-> unit)] [d : (-> unit)]) : unit
  (left a) (middle b) (right c d false))
(define (left [f : (-> unit)]) : unit (with-arena phase (f)))
(define (middle [g : (-> unit)]) : unit (g))
(define (right [f : (-> unit)] [g : (-> unit)] [again : bool]) : unit
  (if again (right g f false) (left f)))
")]
    (extract-assert-arena-mask (& row) "run" 13)
    (extract-assert-arena-mask (& row) "right" 3)
    (extract-assert-arena-mask (& row) "middle" 0)))

(test
  tli-fnflow-lexical-aliases
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(defstruct Choice (flag bool) (run (-> unit)))
(define (scoped [g : (-> unit)]) : unit (with-arena z (g)))
(define (known [a : Choice] [b : (-> unit)]) : unit
  (let [x a] [y x] [z y] [flag z.flag] [choose flag]
    (scoped (tuple-ref (tuple choose b) 1))))
(define (unknown [a : (-> unit)] [b : (-> unit)]) : unit
  (let [x (lambda () : unit (a))] [y x] [z y]
    (let [z b] [x z] (x))
    (let [z z] [x z] (scoped x))))
")]
    (extract-assert-arena-mask (& row) "known" 2)
    (extract-assert-arena-mask (& row) "unknown" 1)))

(test
  tli-fnflow-rebinding
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(define slot : (-> unit) noop)
(define (fire [n : i64]) : unit (with-arena phase (slot)))
(define (save [f : (-> unit)]) : unit (set! slot f))
(define (pass [f : (-> unit)]) : (-> unit) f)
(define (idle [f : (-> unit)]) : unit
  (let [h noop] (set! h (lambda () : unit (with-arena phase (f)))) (f)))
(define (live [f : (-> unit)]) : unit
  (let [h noop] (set! h (lambda () : unit (with-arena phase (f)))) (h)))
(define (shadow [f : (-> unit)] [g : (-> unit)]) : unit
  (let [h g] (let [h h] (set! h f)) (with-arena phase (h))))
(define (old [a : (-> unit)] [b : (-> unit)]) : unit
  (let [h a] [g (replace! h b)] (with-arena phase (g))))
(define (updated [a : (-> unit)] [b : (-> unit)]) : unit
  (let [h a] [g (replace! h b)] (with-arena phase (h))))
(define (early [f : (-> unit)]) : i64
  (let [h noop] [p (unsafe (ptr-addr-of h))]
    (set! h f) (unsafe (cast (ptr->int p) : i64))))
(define (late [f : (-> unit)]) : i64
  (let [h noop] (set! h f) (unsafe (cast (ptr->int (ptr-addr-of h)) : i64))))
(define (reuse [f : (-> unit)]) : unit
  (let [h noop] [p (unsafe (ptr-addr-of h))] unit)
  (let [h noop] (set! h f)))
(define (scoped [g : (-> unit)]) : unit (with-arena phase (g)))
(define (ignore [g : (-> unit)]) : unit unit)
(define (clean [f : (-> unit)]) : unit (with ([h noop scoped]) (set! h f)))
(define (drop [f : (-> unit)]) : unit (with ([h noop ignore]) (set! h f)))
")]
    (extract-assert-arena-mask (& row) "save" 1)
    (extract-assert-arena-mask (& row) "pass" 1)
    (extract-assert-arena-mask (& row) "idle" 0)
    (extract-assert-arena-mask (& row) "live" 1)
    (extract-assert-arena-mask (& row) "shadow" 2)
    (extract-assert-arena-mask (& row) "old" 1)
    (extract-assert-arena-mask (& row) "updated" 3)
    (extract-assert-arena-mask (& row) "early" 1)
    (extract-assert-arena-mask (& row) "late" 1)
    (extract-assert-arena-mask (& row) "reuse" 0)
    (extract-assert-arena-mask (& row) "clean" 1)
    (extract-assert-arena-mask (& row) "drop" 0)))

(test
  tli-fnflow-predicates
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (scoped [g : (-> unit)]) : unit (with-arena phase (g)))
(define (noop) : unit unit)
(define (guard [f : (-> unit)] [g : (-> unit)]) : unit
  (let [t (tuple true f)] (scoped (if (tuple-ref t 0) g noop))))
(define (index [f : (-> unit)] [g : (-> unit)]) : unit
  (let [t (tuple 0 f)] (scoped (array-ref (array g) (tuple-ref t 0)))))
(define (branch [f : (-> unit)] [g : (-> unit)]) : unit
  (let [t (tuple true f)]
    (scoped (match (tuple-ref t 0) [true g] [false noop]))))
(define (side [f : (-> unit)] [g : (-> unit)]) : unit
  (let [h noop]
    (if (begin (scoped f) (set! h g) true) unit unit)
    (scoped h)))
(define (field [a : (-> unit)] [b : (-> unit)]) : unit
  (let [p (tuple a 0)] (set! (tuple-ref p 0) b) (scoped (tuple-ref p 0))))
(define (element [a : (-> unit)] [b : (-> unit)]) : unit
  (let [p (array a)] (set! (array-ref p 0) b) (scoped (array-ref p 0))))
")]
    (extract-assert-arena-mask (& row) "guard" 2)
    (extract-assert-arena-mask (& row) "index" 2)
    (extract-assert-arena-mask (& row) "branch" 2)
    (extract-assert-arena-mask (& row) "side" 3)
    (extract-assert-arena-mask (& row) "field" 3)
    (extract-assert-arena-mask (& row) "element" 3)))

(test
  tli-fnflow-sparse
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(define slot : (-> unit) noop)
(define (groups [a : (-> unit)] [b : (-> unit)]
  [c : (-> unit)] [d : (-> unit)] [e : (-> unit)] [f : (-> unit)]
  [g : (-> unit)] [h : (-> unit)] [i : (-> unit)] [j : (-> unit)]
  [k : (-> unit)] [l : (-> unit)] [m : (-> unit)] [n : (-> unit)]
  [o : (-> unit)] [p : (-> unit)]) : unit
  (set! slot b)
  (let [h a] (set! h o) (with-arena phase (h))))
(define (cross [a : (-> unit)] [b : (-> unit)]
  [n2 : i64] [n3 : i64] [n4 : i64] [n5 : i64] [n6 : i64] [n7 : i64]
  [n8 : i64] [n9 : i64] [n10 : i64] [n11 : i64] [n12 : i64] [n13 : i64]
  [n14 : i64] [n15 : i64] [n16 : i64] [n17 : i64] [n18 : i64] [n19 : i64]
  [n20 : i64] [n21 : i64] [n22 : i64] [n23 : i64] [n24 : i64] [n25 : i64]
  [n26 : i64] [n27 : i64] [c : (-> unit)]) : unit
  (set! slot b)
  (let [h a] (set! h c) (with-arena phase (h))))
")]
    (extract-assert-arena-mask (& row) "groups" (+ 1 (shl 1 14)))
    (extract-assert-arena-mask (& row) "cross" (+ 1 (shl 1 28)))))

(test
  tli-fnflow-external-propagation
  ;; A 0-arg helper making an ordinary external call promotes when any caller
  ;; invokes it under an arena, in either declaration order, including multi-hop,
  ;; self-recursive, and mixed-closure callers.
  (let
    [fire-first : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (fire) : unit (slot.f))
(define (run) : unit (with-arena phase (fire)))
")]
    (extract-assert-arena-mask (& fire-first) "reg" 1))
  (let
    [run-first : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (run) : unit (with-arena phase (mid)))
(define (mid) : unit (fire))
(define (fire) : unit (slot.f))
")]
    (extract-assert-arena-mask (& run-first) "reg" 1))
  (let
    [recursive : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (rec [n : i64]) : unit
  (if (> n 0) (with-arena phase (rec (- n 1))) (fire)))
(define (fire) : unit (slot.f))
")]
    (extract-assert-arena-mask (& recursive) "reg" 1))
  (let
    [mixed : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (scoped [g : (-> unit)]) : unit (with-arena phase (g)))
(define (run [f : (-> unit)]) : unit
  (let [h (lambda () : unit (f) (fire))] (scoped h)))
(define (fire) : unit (slot.f))
")]
    (extract-assert-arena-mask (& mixed) "reg" 1)
    (extract-assert-arena-mask (& mixed) "run" 1))
  (let
    [getter : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (scoped [g : (-> unit)]) : unit (with-arena phase (g)))
(define (fire) : unit (scoped (get2)))
(define (get2) : (-> unit) (get1))
(define (get1) : (-> unit) slot.f)
")]
    (extract-assert-arena-mask (& getter) "reg" 1))
  ;; Dormant closures, ordinary unscoped calls, and provisional empty closures
  ;; whose helper later resolves must not trigger external-scoped export.
  (let
    [dormant : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (ignore [g : (-> unit)]) : unit unit)
(define (outer) : unit (with-arena phase (wrap noop)))
(define (wrap [f : (-> unit)]) : unit
  (let [h (lambda () : unit (helper f))] (h)))
(define (helper [g : (-> unit)]) : unit (g))
(define (ord) : unit (mid))
(define (mid) : unit (fire))
(define (dormant-let) : unit
  (let [h (lambda () : unit (fire))] (with-arena phase unit)))
(define (dormant-inner) : unit
  (let [h (lambda () : unit (with-arena phase (fire)))] unit))
(define (dormant-ignore) : unit (ignore (lambda () : unit (fire))))
(define (fire) : unit (slot.f))
(define (known-box) : Slot (Slot noop))
(define (call-box [s : (& Slot)]) : unit (s.f))
(define (use-known) : unit (with-arena phase (call-box (& (known-box)))))
(define (return-cb [f : (-> unit)]) : Slot (Slot f))
")]
    (extract-assert-arena-mask (& dormant) "reg" 0)
    (extract-assert-arena-mask (& dormant) "wrap" 0)
    (extract-assert-arena-mask (& dormant) "return-cb" 0)))

(test
  tli-fnflow-external-precision
  ;; CFunc calls and local known-function structs under an arena must not widen
  ;; package-wide external-scoped exports, while indirect external-calling
  ;; function values, mutable borrows, lambda callback params, and raw pointer
  ;; reads of function values still widen when called under an arena.
  (let
    [clean : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (return-cb [f : (-> unit)]) : Slot (Slot f))
(defstruct CTable (f (CFunc unsafe-non-null (-> i32))))
(unsafe (define (call-c [t : CTable]) : i32 (unsafe (t.f))))
(unsafe (define (run-c [t : CTable]) : i32 (with-arena z (unsafe (call-c t)))))
(define (call-slot [s : (& Slot)]) : unit (s.f))
(define (run-local-slot) : unit
  (let [ops : Slot (Slot (lambda () : unit (noop)))]
    (with-arena z (call-slot (& ops)))))
(define (run-local-fn) : unit
  (let [ops : Slot (Slot noop)]
    (with-arena z (call-slot (& ops)))))
(define (dormant-lam-param) : unit
  (let [h : (-> (-> unit) unit) (lambda ([cb : (-> unit)]) : unit (with-arena z (cb)))]
    unit))
(unsafe (define (read-scalar [p : (Ptr i64)]) : i64
  (with-arena z (unsafe (ptr-read p)))))
")]
    (extract-assert-arena-mask (& clean) "reg" 0)
    (extract-assert-arena-mask (& clean) "return-cb" 0))
  (let
    [indirect-fire : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (call-slot [s : (& Slot)]) : unit (s.f))
(define (run) : unit
  (let [ops : Slot (Slot fire)]
    (with-arena z (call-slot (& ops)))))
(define (fire) : unit (slot.f))
")]
    (extract-assert-arena-mask (& indirect-fire) "reg" 1))
  (let
    [mut-borrow : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (fill! [s : (&mut Slot)]) : unit (set! (deref s).f slot.f))
(define (run) : unit
  (let [ops : Slot (Slot noop)]
    (fill! (&mut ops))
    (with-arena z (ops.f))))
")]
    (extract-assert-arena-mask (& mut-borrow) "reg" 1))
  (let
    [lam-param : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (make-runner) : (-> (-> unit) unit)
  (lambda ([cb : (-> unit)]) : unit (with-arena z (cb))))
")]
    (extract-assert-arena-mask (& lam-param) "reg" 1))
  (let
    [ptr-fn : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(unsafe (define (call-ptr [p : (Ptr (-> unit))]) : unit
  (with-arena z ((unsafe (ptr-read p))))))
")]
    (extract-assert-arena-mask (& ptr-fn) "reg" 1)))

(test
  tli-fnflow-dispatch
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (ig-a [x : i64] [f : (-> unit)]) : i64 x)
(define (ig-b [x : i64] [f : (-> unit)]) : i64 (+ x 1))
(defdispatch disp-ignore (scalar ig-a) (avx2 ig-b))
(define (via-ignore [f : (-> unit)]) : i64 (disp-ignore 1 f))
(define (ar-a [x : i64] [f : (-> unit)]) : i64 x)
(define (ar-b [x : i64] [f : (-> unit)]) : i64 (with-arena phase (f)) x)
(defdispatch disp-arena (scalar ar-a) (avx2 ar-b))
(define (via-arena [f : (-> unit)]) : i64 (disp-arena 1 f))
(define (ri-a [n : i64] [f : (-> unit)]) : i64
  (if (> n 0) (rec-ignore (- n 1) f) 0))
(define (ri-b [n : i64] [f : (-> unit)]) : i64 0)
(defdispatch rec-ignore (scalar ri-a) (avx2 ri-b))
(define (ra-a [n : i64] [f : (-> unit)] [g : (-> unit)]) : i64
  (if (> n 0) (rec-arena (- n 1) g f) 0))
(define (ra-b [n : i64] [f : (-> unit)] [g : (-> unit)]) : i64
  (with-arena phase (f)) 0)
(defdispatch rec-arena (scalar ra-a) (avx2 ra-b))
(define (hi-ig-a [p0 : i64] [p1 : i64] [p2 : i64] [p3 : i64] [p4 : i64]
  [p5 : i64] [p6 : i64] [p7 : i64] [p8 : i64] [p9 : i64] [p10 : i64]
  [p11 : i64] [p12 : i64] [p13 : i64] [p14 : i64] [f : (-> unit)]) : i64 p0)
(define (hi-ig-b [p0 : i64] [p1 : i64] [p2 : i64] [p3 : i64] [p4 : i64]
  [p5 : i64] [p6 : i64] [p7 : i64] [p8 : i64] [p9 : i64] [p10 : i64]
  [p11 : i64] [p12 : i64] [p13 : i64] [p14 : i64] [f : (-> unit)]) : i64 p1)
(defdispatch hi-ignore (scalar hi-ig-a) (avx2 hi-ig-b))
(define (via-hi-ignore [f : (-> unit)]) : i64
  (hi-ignore 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 f))
(define (hi-ar-a [p0 : i64] [p1 : i64] [p2 : i64] [p3 : i64] [p4 : i64]
  [p5 : i64] [p6 : i64] [p7 : i64] [p8 : i64] [p9 : i64] [p10 : i64]
  [p11 : i64] [p12 : i64] [p13 : i64] [p14 : i64] [f : (-> unit)]) : i64 p0)
(define (hi-ar-b [p0 : i64] [p1 : i64] [p2 : i64] [p3 : i64] [p4 : i64]
  [p5 : i64] [p6 : i64] [p7 : i64] [p8 : i64] [p9 : i64] [p10 : i64]
  [p11 : i64] [p12 : i64] [p13 : i64] [p14 : i64] [f : (-> unit)]) : i64
  (with-arena phase (f)) p1)
(defdispatch hi-arena (scalar hi-ar-a) (avx2 hi-ar-b))
(define (via-hi-arena [f : (-> unit)]) : i64
  (hi-arena 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 f))
(unsafe (extern (c-hook [xs : (__tl_dyn-array (-> unit))] ...) : unit (:symbol \"c_hook\")))
(define (via-extern [xs : (__tl_dyn-array (-> unit))]) : unit (unsafe (c-hook xs)))
")]
    (extract-assert-dispatch-mask (& row) "disp-ignore" 0)
    (extract-assert-arena-mask (& row) "via-ignore" 0)
    (extract-assert-dispatch-mask (& row) "disp-arena" 2)
    (extract-assert-arena-mask (& row) "via-arena" 1)
    (extract-assert-dispatch-mask (& row) "rec-ignore" 0)
    (extract-assert-arena-mask (& row) "ri-a" 0)
    (extract-assert-dispatch-mask (& row) "rec-arena" 6)
    (extract-assert-arena-mask (& row) "ra-a" 6)
    (extract-assert-dispatch-mask (& row) "hi-ignore" 0)
    (extract-assert-arena-mask (& row) "via-hi-ignore" 0)
    (extract-assert-dispatch-mask (& row) "hi-arena" (shl 1 15))
    (extract-assert-arena-mask (& row) "via-hi-arena" 1)
    (extract-assert-arena-mask (& row) "via-extern" 1))
  (let
    [disp-ext : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (fa [x : i64]) : i64 (slot.f) x)
(define (fb [x : i64]) : i64 x)
(defdispatch disp-fire (scalar fa) (avx2 fb))
(define (run) : i64 (with-arena phase (disp-fire 1)))
")]
    (extract-assert-arena-mask (& disp-ext) "reg" 1)))

(test
  tli-fnflow-borrow-cleanup-and-def
  ;; Mutable borrow aliases widen their returned value, struct/enum :cleanup
  ;; disposers and borrowed temporaries propagate param-0 and external effects,
  ;; top-level Def initializers surface deferred arena lambdas, and aliased
  ;; scoped functions preserve arena calls without widening safe controls.
  (let
    [mut-alias : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (fill! [r : (&mut r Slot)]) : unit (set! (deref r).f slot.f))
(define (fire) : unit
  (let [ops : Slot (Slot noop)]
    (let [r (&mut ops)]
      (fill! r)
      (with-arena z ((deref r).f)))))
")]
    (extract-assert-arena-mask (& mut-alias) "reg" 1))
  (let
    [imm-alias : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (safe-read) : unit
  (let [ops : Slot (Slot noop)]
    (let [r (& ops)]
      (with-arena z ((deref r).f)))))
")]
    (extract-assert-arena-mask (& imm-alias) "reg" 0))
  (let
    [cleanup-row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (call-in-arena [f : (-> unit)]) : unit (with-arena z (f)))
(define (call-outside [f : (-> unit)]) : unit (f))
(define (drop-noop [f : (-> unit)]) : unit unit)
(define (run-before [f : (-> unit)]) : i64
  (with ([x (CbGuard f) close-cbguard]) 0))
(defstruct CbGuard
  (:cleanup close-cbguard)
  (f (-> unit) (:cleanup call-in-arena)))
(defstruct OuterGuard
  (:cleanup close-outer)
  (inner CbGuard (:owned)))
(defstruct SafeGuard
  (:cleanup close-safe)
  (f (-> unit) (:cleanup call-outside)))
(defstruct NoopGuard
  (:cleanup close-noop)
  (f (-> unit) (:cleanup drop-noop)))
(defenum EGuard
  (:cleanup close-eguard)
  (One (-> unit) (:cleanup call-in-arena)))
(defenum ESafe
  (:cleanup close-esafe)
  (One (-> unit) (:cleanup call-outside)))
(define (touch [g : (& g EGuard)]) : unit unit)
(define (touch-safe [g : (& g ESafe)]) : unit unit)
(define (run-direct [f : (-> unit)]) : unit (close-cbguard (CbGuard f)))
(define (run-owned [f : (-> unit)]) : i64
  (with ([x (OuterGuard (CbGuard f)) close-outer]) 0))
(define (run-temp [f : (-> unit)]) : unit (touch (& (EGuard.One f))))
(define (run-cleanup-in-arena [f : (-> unit)]) : i64
  (with-arena z (with ([x (SafeGuard f) close-safe]) 0)))
(define (run-temp-in-arena [f : (-> unit)]) : unit
  (with-arena z (touch-safe (& (ESafe.One f)))))
(define (safe-with [f : (-> unit)]) : i64
  (with ([x (SafeGuard f) close-safe]) 0))
(define (safe-direct [f : (-> unit)]) : unit (close-safe (SafeGuard f)))
(define (safe-temp [f : (-> unit)]) : unit (touch-safe (& (ESafe.One f))))
(define (safe-noop-in-arena [f : (-> unit)]) : i64
  (with-arena z (with ([x (NoopGuard f) close-noop]) 0)))
")]
    (extract-assert-arena-mask (& cleanup-row) "run-before" 1)
    (extract-assert-arena-mask (& cleanup-row) "run-direct" 1)
    (extract-assert-arena-mask (& cleanup-row) "run-owned" 1)
    (extract-assert-arena-mask (& cleanup-row) "run-temp" 1)
    (extract-assert-arena-mask (& cleanup-row) "run-cleanup-in-arena" 1)
    (extract-assert-arena-mask (& cleanup-row) "run-temp-in-arena" 1)
    (extract-assert-arena-mask (& cleanup-row) "safe-with" 0)
    (extract-assert-arena-mask (& cleanup-row) "safe-direct" 0)
    (extract-assert-arena-mask (& cleanup-row) "safe-temp" 0)
    (extract-assert-arena-mask (& cleanup-row) "safe-noop-in-arena" 0))
  (let
    [cleanup-ext : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (fire-slot [x : i64]) : unit (slot.f))
(defstruct FdGuard
  (:cleanup close-fd)
  (fd i64 (:cleanup fire-slot)))
(define (trigger) : i64
  (with-arena z (with ([g (FdGuard 1) close-fd]) 0)))
")]
    (extract-assert-arena-mask (& cleanup-ext) "reg" 1))
  (let
    [def-lam : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define runner : (-> unit) (lambda () : unit (with-arena z (slot.f))))
(define (fire) : unit (runner))
")]
    (extract-assert-arena-mask (& def-lam) "reg" 1))
  (let
    [def-struct : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (helper) : unit (slot.f))
(define box : Slot (Slot (lambda () : unit (with-arena z (helper)))))
(define (fire) : unit (box.f))
")]
    (extract-assert-arena-mask (& def-struct) "reg" 1))
  (let
    [def-arr : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define runners : (Array (-> unit) 1)
  (array (lambda () : unit (with-arena z (slot.f)))))
(define (fire) : unit ((array-ref runners 0)))
")]
    (extract-assert-arena-mask (& def-arr) "reg" 1))
  (let
    [def-safe : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define safe-runner : (-> unit) (lambda () : unit (slot.f)))
(define safe-box : Slot (Slot (lambda () : unit (noop))))
(define dormant : i64
  (let [h (lambda () : unit (with-arena z (slot.f)))] 0))
(define (fire) : unit (safe-runner) (safe-box.f))
")]
    (extract-assert-arena-mask (& def-safe) "reg" 0))
  (let
    [sibling-safe : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (reg [f : (-> unit)]) : unit (set! slot.f f))
(define (fire) : unit (slot.f))
(define (scoped [g : (-> unit)]) : unit (with-arena z (g)))
(define (pick [c : bool]) : (-> (-> unit) unit) (if c scoped reg))
")]
    (extract-assert-arena-mask (& sibling-safe) "reg" 0)
    (extract-assert-arena-mask (& sibling-safe) "scoped" 1))
  (let
    [for-drain : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (noop) : unit unit)
(define (call-in-arena [f : (-> unit)]) : unit (with-arena z (f)))
(define (call-outside [f : (-> unit)]) : unit (f))
(defstruct CbGuard (:cleanup close-cbguard) (f (-> unit) (:cleanup call-in-arena)))
(defstruct OuterGuard (:cleanup close-outer) (inner CbGuard (:owned)))
(defstruct CbSafe (:cleanup close-cbsafe) (f (-> unit) (:cleanup call-outside)))
(define (mk [f : (-> unit)]) : (Array CbGuard 2) (array (CbGuard noop) (CbGuard f)))
(define (drain-local [f : (-> unit)]) : CbGuard
  (let [arr (array (CbGuard noop) (CbGuard f))]
    (for [x arr] (return x))
    (CbGuard noop)))
(define (drain-call [f : (-> unit)]) : CbGuard
  (for [x (mk f)] (return x))
  (CbGuard noop))
(define (drain-nested [f : (-> unit)]) : OuterGuard
  (let [arr (array (OuterGuard (CbGuard noop)) (OuterGuard (CbGuard f)))]
    (for [x arr] (return x))
    (OuterGuard (CbGuard noop))))
(define (drain-in-arena [f : (-> unit)]) : i64
  (with-arena z
    (let [arr (array (CbSafe noop) (CbSafe f))]
      (for [x arr] (with ([g x close-cbsafe]) (break)))
      0)))
(define (drain-safe [f : (-> unit)]) : CbSafe
  (let [arr (array (CbSafe noop) (CbSafe f))]
    (for [x arr] (return x))
    (CbSafe noop)))
")]
    (extract-assert-arena-mask (& for-drain) "drain-local" 1)
    (extract-assert-arena-mask (& for-drain) "drain-call" 1)
    (extract-assert-arena-mask (& for-drain) "drain-nested" 1)
    (extract-assert-arena-mask (& for-drain) "drain-in-arena" 1)
    (extract-assert-arena-mask (& for-drain) "drain-safe" 0)
    (test.assert-true
      (> (array-length for-drain.arena-call-types) 0)
      "CbGuard exports arena_call_types for function-typed cleanup field"))
  (let
    [ptr-row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (ptr-cb [p : (Ptr (-> unit))]) : unit
  (unsafe (with-arena z ((ptr-read p)))))
(define (keep-cb [f : (-> unit)]) : (-> unit) f)
")]
    (extract-assert-arena-mask (& ptr-row) "keep-cb" 1)
    (test.assert-true
      (> (array-length ptr-row.arena-call-types) 0)
      "ptr-cb exports arena_call_types"))
  (let
    [extern-ptr-row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(unsafe (extern (raw-spawn [p : (Ptr (-> i64 i64))]) : i64 (:symbol \"raw_spawn\")))
(define (launch) : i64
  (let [child : (-> i64 i64) (lambda ([x : i64]) : i64 x)]
    (unsafe (raw-spawn (ptr-cast (ptr-addr-of child) : (Ptr (-> i64 i64)))))))
(define (id-cb [f : (-> unit)]) : (-> unit) f)
")]
    (extract-assert-arena-mask (& extern-ptr-row) "id-cb" 0))
  (let
    [indirect-assumed : tli.TliModuleRecord
      (extract-fixture-module-flags
        "(module fixture)
(defstruct Slot (f (-> i64 unit)))
(define (noop1 [x : i64]) : unit unit)
(define gslot : Slot (Slot noop1))
(define (scoped [g : (-> unit)]) : unit (with-arena z (g)))
(define (call-s [s : Slot]) : unit (s.f 3))
(define (run-slot [s : Slot]) : unit (with-arena z (call-s s)))
(define (run-lam [s : Slot]) : unit (scoped (lambda () : unit (s.f 3))))
(define (reg-slot [s : Slot]) : unit (set! gslot s))
(define (fire) : unit (scoped (lambda () : unit (gslot.f 3))))
"
        0)]
    (extract-assert-arena-mask (& indirect-assumed) "run-slot" 1)
    (extract-assert-arena-mask (& indirect-assumed) "run-lam" 1)
    (extract-assert-arena-mask (& indirect-assumed) "reg-slot" 1)
    (test.assert-true
      (> (array-length indirect-assumed.assumed-calls) 0)
      "indirect helper/lambda arena calls export arena_assumed")
    (test.assert-true
      (> (array-length indirect-assumed.arena-call-types) 0)
      "indirect helper/lambda arena calls export arena_call_types")))

(test
  tli-cleanup-symbols-use-defining-module
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(import stdlib.crypto_secret as other)
(import stdlib.io as sink)
(defstruct Wrapped
  (:cleanup other.close-fixed)
  (qualified i64 (:cleanup stdlib.io/set-error-code))
  (slashed i64 (:cleanup sink/set-error-code)))
(defenum Choice
  (:cleanup other.close-bytes-result)
  (Empty)
  (Payload i64 (:cleanup sink/set-error-code)))
")]
    (match (& (array-ref row.types 0).cleanup)
      [(Fn name)
        (test.assert-string-eq
          name
          "fixture/other.close-bytes-result"
          "type-level enum cleanup stays in defining module")]
      [_ (io.panic "expected an enum cleanup")])
    (match (& (array-ref row.types 0).body)
      [(Enum variants)
        (match (& (array-ref (array-ref variants 1).payloads 0).cleanup)
          [(Fn name)
            (test.assert-string-eq
              name
              "stdlib.io/set-error-code"
              "slash-alias enum payload cleanup")]
          [_ (io.panic "expected an enum payload cleanup")])]
      [_ (io.panic "expected an enum body")])
    (match (& (array-ref row.types 1).cleanup)
      [(Fn name)
        (test.assert-string-eq
          name
          "fixture/other.close-fixed"
          "type-level struct cleanup stays in defining module")]
      [_ (io.panic "expected a struct cleanup")])
    (match (& (array-ref row.types 1).body)
      [(Struct fields)
        (match (& (array-ref fields 0).cleanup)
          [(Fn name)
            (test.assert-string-eq
              name
              "stdlib.io/set-error-code"
              "dotted struct field cleanup")]
          [_ (io.panic "expected dotted struct field cleanup")])
        (match (& (array-ref fields 1).cleanup)
          [(Fn name)
            (test.assert-string-eq
              name
              "stdlib.io/set-error-code"
              "slash-alias struct field cleanup")]
          [_ (io.panic "expected slash-alias struct field cleanup")])]
      [_ (io.panic "expected a struct body")])))

(test
  tli-cold-attribute-round-trip
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(define (cold-unit) (:cold) unit)
(define (cold-result) (:export-symbol \"cold_result\") (:cold) : i64 42)
(define (warm-result) : i64 42)
")]
    [facts : hydrate.TliHydratedFacts (hydrate.tli-hydrated-facts-new 1)]
    [decls : ast.AstDeclList (ast.ast-decl-list-new)]
    [paths : ast.AstDeclPathList (ast.ast-decl-path-list-new)]
    [modules : ast.AstDeclModuleList (ast.ast-decl-module-list-new)]
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "cold-unit").summary.effect-flags
        tli.tli-fn-cold)
      tli.tli-fn-cold
      "a default-unit function retains its marker")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "cold-result").summary.effect-flags
        tli.tli-fn-cold)
      tli.tli-fn-cold
      "the marker composes with an export symbol")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "warm-result").summary.effect-flags
        tli.tli-fn-cold)
      0
      "an unmarked function stays warm")
    (for [i (iterator.range 0 (array-length row.functions))]
      (let
        [fn (& (array-ref row.functions i))]
        (hydrate.tli-hydrate-project-fn-with-context!
          (&mut facts)
          (&mut decls)
          (&mut paths)
          (&mut modules)
          fn
          false
          "provider"
          "0.1.0"
          (& (tlci.tlci-spmd-callables-empty))
          "provider.tl"
          (hydrate.tli-hydrate-name (& fn.module-name))
          0
          0
          i)
        (let
          [decl : ast.AstDecl
            (ast.ast-decl-list-get (& decls) i (ast.ast-decl-fallback))]
          (test.assert-true
            (match (& decl)
              [(Extern meta _ (Function) _ _)
                (=
                  (ast.ast-decl-meta-cold? meta)
                  (not (string.eq (& fn.name) "warm-result")))]
              [_ false])
            "an imported extern retains the function's marker"))))))

;; The callback types of the arena-store buckets a function calls into. A
;; function-typed parameter hashes by arity, so the two higher-order
;; callbacks share one bucket and both signatures name it (#10956).
(define (extract-callback-param [call : (& call tli.TliType)]) : i64
  (match call
    [(tli.TliType.Func args _)
      (match (& (array-ref args 0))
        [(tli.TliType.Func inner _)
          (match (& (array-ref inner 0))
            [(tli.TliType.I64) 1]
            [(tli.TliType.Bool) 2]
            [_ 0])]
        [(tli.TliType.I64) 3]
        [_ 0])]
    [_ 0]))

;; The record's call types in `fn`'s call set: their count, and the bits of
;; their `extract-callback-param` from bit 8 up.
(define (extract-call-set
  [row : (& row tli.TliModuleRecord)]
  [fn : (& fn tli.TliFnDecl)]) : i64
  (let
    [set : i64 fn.summary.arena-call-set]
    [out : i64 0]
    (when
      (>= set 0)
      (let
        [calls (& (array-ref row.arena-call-sets set))]
        (for [k (iterator.range 0 (array-length (deref calls)))]
          (set!
            out
            (bit-or
              (+ out 1)
              (shl
                1
                (+
                  8
                  (extract-callback-param
                    (&
                      (array-ref
                        row.arena-call-types
                        (array-ref (deref calls) k)))))))))))
    out))

(test
  tli-arena-call-buckets-name-every-signature
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        (string.copy
          "(module fixture)
(define (int-cb [n : i64]) : unit unit)
(define (bool-cb [b : bool]) : unit unit)
(define (apply-int! [action : (-> (-> i64 unit) unit)]) : unit
  (action int-cb))
(define (apply-bool! [action : (-> (-> bool unit) unit)]) : unit
  (action bool-cb))
(define (apply-both! [action : (-> (-> i64 unit) unit)]) : unit
  (action int-cb)
  (apply-int! action))
(define (apply-value! [v : i64] [action : (-> i64 unit)]) : unit
  (action v))
(define (plain [v : i64]) : i64 v)
(define (untyped [first? : bool] [a : (-> i64 unit)] [b : (-> i64 unit)]) : unit
  (let [f (match first? [true a] [_ b])] (f 1)))
"))]
    [shared (extract-fixture-fn (& row) "apply-int!")]
    [both (extract-fixture-fn (& row) "apply-both!")]
    [value (extract-fixture-fn (& row) "apply-value!")]
    [plain (extract-fixture-fn (& row) "plain")]
    [untyped (extract-fixture-fn (& row) "untyped")]
    (test.assert-i64-eq
      (extract-call-set (& row) shared)
      (+ 2 (bit-or (shl 1 9) (shl 1 10)))
      "both signatures of the shared bucket")
    (test.assert-i64-eq
      both.summary.arena-call-set
      shared.summary.arena-call-set
      "functions that reach the same buckets share one call set")
    (test.assert-i64-eq
      (extract-call-set (& row) value)
      (+ 1 (shl 1 11))
      "one signature bucket, named by its parameter types")
    (test.assert-i64-eq
      (array-length row.arena-call-types)
      3
      "each signature is in the record once")
    (test.assert-i64-eq
      (bit-and
        (bit-or shared.summary.effect-flags value.summary.effect-flags)
        tli.tli-fn-arena-calls-any)
      0
      "typed calls reach no whole union")
    (test.assert-i64-eq
      plain.summary.arena-call-set
      -1
      "no calls reach no bucket")
    (test.assert-i64-eq
      (bit-and untyped.summary.effect-flags tli.tli-fn-arena-calls-any)
      tli.tli-fn-arena-calls-any
      "an untyped call reaches the whole union")
    (test.assert-i64-eq
      untyped.summary.arena-call-set
      -1
      "the whole union names no call set")))

;; Each arena-store bucket that the module's lambdas join gets one callback
;; row with the effects a source check gives the lambda bodies (#11068).
(test
  tli-lambda-callback-rows-summarize-buckets
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        (string.copy
          "(module fixture)
(define counter : i64 0)
(define (get-bump) : (-> i64 unit)
  (lambda ([n : i64]) : unit (set! counter n)))
(define (get-reset) : (-> i64 unit)
  (lambda ([n : i64]) : unit (set! counter 0)))
(define (get-flag) : (-> bool unit)
  (lambda ([b : bool]) : unit unit))
"))]
    [int-row (extract-fixture-fn (& row) "<lambda fixture 0>")]
    [bool-row (extract-fixture-fn (& row) "<lambda fixture 1>")]
    (test.assert-i64-eq
      (array-length row.functions)
      5
      "lambdas of one bucket share a row")
    (test.assert-i64-eq
      (bit-and
        (bit-and int-row.summary.effect-flags bool-row.summary.effect-flags)
        tli.tli-fn-arena-callback)
      tli.tli-fn-arena-callback
      "a lambda row is a callback of its bucket")
    (test.assert-i64-eq
      (array-length int-row.params)
      1
      "the row takes the lambda's parameters")
    (test.assert-true
      (>= int-row.summary.global-write-set 0)
      "the row names the global writes of the indirect union")))

;; A lambda row declares the lambda's return, so lambdas of one arena-store
;; bucket with different returns get their own rows; an undeclared return
;; gets the type variable that a consumer files with every signature (#11201).
(test
  tli-lambda-callback-rows-keep-returns
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        (string.copy
          "(module fixture)
(define counter : i64 0)
(define (get-flag) : (-> i64 bool)
  (lambda ([n : i64]) : bool (set! counter n) true))
(define (get-other-flag) : (-> i64 bool)
  (lambda ([n : i64]) : bool false))
(define (get-count) : (-> i64 i64)
  (lambda ([n : i64]) : i64 n))
(define (get-wild) : (-> i64 bool)
  (lambda ([n : i64]) true))
"))]
    [flag-row (extract-fixture-fn (& row) "<lambda fixture 0>")]
    [count-row (extract-fixture-fn (& row) "<lambda fixture 1>")]
    [wild-row (extract-fixture-fn (& row) "<lambda fixture 2>")]
    (test.assert-i64-eq
      (array-length row.functions)
      7
      "lambdas of one bucket and return share a row")
    (test.assert-true
      (match (& flag-row.return-type)
        [(tli.TliType.Bool) true]
        [_ false])
      "the row returns the lambda's declared type")
    (test.assert-true
      (match (& count-row.return-type)
        [(tli.TliType.I64) true]
        [_ false])
      "another return gets another row")
    (test.assert-true
      (match (& wild-row.return-type)
        [(tli.TliType.Var name)
          (string.eq name (& (tli.tli-lambda-callback-return-var)))]
        [_ false])
      "an undeclared return is the callback type variable")))

(define (extract-fixture-compact-body
  [bundle : (& bundle tli.TliBundle)]
  [name : (& str)]) : (& bundle tli.TliCompactBodyEntry)
  (for [index (iterator.range 0 (array-length bundle.compact-bodies))]
    (when
      (string.eq (& (array-ref bundle.compact-bodies index).fn-name) name)
      (return (& (array-ref bundle.compact-bodies index)))))
  (io.panic name))

;; Compact SPMD bodies unwrap core macro expansions (`and`, `or`), qualify
;; same-module helper references with dotted source syntax (never `/`), and
;; fail closed when a macro introduces structural hygiene locals (#10962).
(test
  tli-spmd-extract-macros-and-dotted-callees
  (let
    [bundle : tli.TliBundle
      (extract-fixture-bundle
        (string.copy
          "(module fixture)
(define (leaf [x : f64]) : f64 (+ x 1.0))
(define (wrap-leaf [x : f64]) : f64 (leaf x))
(define (in-range [v : f64]) : bool (and (<= v 2.0) (>= v -2.0)))
(define (out-range [v : f64]) : bool (or (< v -2.0) (> v 2.0)))
(define (valid-code [cp : i64]) : bool
  (and (>= cp 0) (<= cp 100) (or (< cp 40) (> cp 60))))
(defmacro (twice-hyg [x : Expr]) : Expr
  `(let [__tmp ,x] (+ __tmp __tmp)))
(define (uses-hyg [x : i64]) : i64 (twice-hyg x))
"))]
    [row (& (array-ref bundle.modules 0))]
    [wrap (extract-fixture-fn row "wrap-leaf")]
    [in-range (extract-fixture-fn row "in-range")]
    [out-range (extract-fixture-fn row "out-range")]
    [valid-code (extract-fixture-fn row "valid-code")]
    [uses-hyg (extract-fixture-fn row "uses-hyg")]
    (test.assert-i64-eq
      (bit-and wrap.summary.effect-flags tli.tli-fn-spmd-inlineable)
      tli.tli-fn-spmd-inlineable
      "same-module wrapper exports a compact SPMD body")
    (test.assert-i64-eq
      (bit-and in-range.summary.effect-flags tli.tli-fn-spmd-inlineable)
      tli.tli-fn-spmd-inlineable
      "top-level and exports a compact SPMD body")
    (test.assert-i64-eq
      (bit-and out-range.summary.effect-flags tli.tli-fn-spmd-inlineable)
      tli.tli-fn-spmd-inlineable
      "top-level or exports a compact SPMD body")
    (test.assert-i64-eq
      (bit-and valid-code.summary.effect-flags tli.tli-fn-spmd-inlineable)
      tli.tli-fn-spmd-inlineable
      "nested and/or exports a compact SPMD body")
    (test.assert-i64-eq
      (bit-and uses-hyg.summary.effect-flags tli.tli-fn-spmd-inlineable)
      0
      "macro with structural hygiene local fails closed")
    (let
      [wrap-body (extract-fixture-compact-body (& bundle) "wrap-leaf")]
      [and-body (extract-fixture-compact-body (& bundle) "in-range")]
      [or-body (extract-fixture-compact-body (& bundle) "out-range")]
      (test.assert-true
        (match (& wrap-body.body.spmd-expr)
          [(tli.TliSpmdExpr.Call callee _)
            (match (& (deref callee))
              [(tli.TliSpmdExpr.Var name) (string.eq name "fixture.leaf")]
              [_ false])]
          [_ false])
        "same-module callee uses dotted source spelling, not slash-qualified")
      (test.assert-true
        (match (& and-body.body.spmd-expr)
          [(tli.TliSpmdExpr.If _ _ _) true]
          [_ false])
        "top-level and extracts as If")
      (test.assert-true
        (match (& or-body.body.spmd-expr)
          [(tli.TliSpmdExpr.If _ _ _) true]
          [_ false])
        "top-level or extracts as If"))))

;; `tli-fn-spawn-callback` derives from the spawn graph (which skips `unsafe`),
;; whereas `tli-fn-arena-callback` derives from `arena-graph` (#11283).
(test
  tli-spawn-callback-skips-unsafe-escape
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        (string.copy
          "(module fixture)
(define counter : i64 0)
(define (safe-writer! [x : i64]) : unit (set! counter x))
(define (unsafe-writer! [x : i64]) : unit (set! counter x))
(define saved : (-> i64 unit) safe-writer!)
(define (get-unsafe) : (-> i64 unit) (unsafe unsafe-writer!))
(define (get-unsafe-lam) : (-> bool unit)
  (unsafe (lambda ([b : bool]) : unit (set! counter 1))))
"))]
    [safe-row (extract-fixture-fn (& row) "safe-writer!")]
    [unsafe-row (extract-fixture-fn (& row) "unsafe-writer!")]
    [lam-row (extract-fixture-fn (& row) "<lambda fixture 0>")]
    (test.assert-i64-eq
      (bit-and safe-row.summary.effect-flags tli.tli-fn-spawn-callback)
      tli.tli-fn-spawn-callback
      "global-initializer escape sets spawn-callback")
    (test.assert-i64-eq
      (bit-and unsafe-row.summary.effect-flags tli.tli-fn-arena-callback)
      tli.tli-fn-arena-callback
      "unsafe-only escape still sets arena-callback")
    (test.assert-i64-eq
      (bit-and unsafe-row.summary.effect-flags tli.tli-fn-spawn-callback)
      0
      "unsafe-only escape clears spawn-callback")
    (test.assert-i64-eq
      (bit-and lam-row.summary.effect-flags tli.tli-fn-arena-callback)
      tli.tli-fn-arena-callback
      "unsafe-only lambda row still sets arena-callback")
    (test.assert-i64-eq
      (bit-and lam-row.summary.effect-flags tli.tli-fn-spawn-callback)
      0
      "unsafe-only lambda row clears spawn-callback")))

;; Direct call from a lambda of another signature does not mark the callee as
;; `tli-fn-spawn-callback`, while a lambda calling a function value inside
;; `(unsafe (in-arena ...))` still sets `tli-fn-has-indirect-effects`.
(test
  tli-routed-indirect-and-non-escaping-spawn-callee
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        (string.copy
          "(module fixture)
(import stdlib.arena)
(define counter : i64 0)
(define (writer! [x : i64]) : unit (set! counter x))
(define other : (-> bool unit)
  (lambda ([b : bool]) : unit (writer! 1)))
(define (maker) : (-> (& arena.Arena) (-> bool bool) bool)
  (lambda ([a : (& a arena.Arena)] [f : (-> bool bool)]) : bool
    (unsafe (in-arena (deref a) (f true)))))
"))]
    [writer-row (extract-fixture-fn (& row) "writer!")]
    [other-lam (extract-fixture-fn (& row) "<lambda fixture 0>")]
    [maker-lam (extract-fixture-fn (& row) "<lambda fixture 1>")]
    (test.assert-i64-eq
      (bit-and writer-row.summary.effect-flags tli.tli-fn-spawn-callback)
      0
      "non-escaping callee of lambda clears spawn-callback")
    (test.assert-i64-eq
      (bit-and other-lam.summary.effect-flags tli.tli-fn-spawn-callback)
      tli.tli-fn-spawn-callback
      "lambda calling writer! still sets spawn-callback")
    (test.assert-i64-eq
      (bit-and other-lam.summary.effect-flags tli.tli-fn-has-indirect-effects)
      0
      "direct-only lambda clears has-indirect-effects")
    (test.assert-i64-eq
      (bit-and maker-lam.summary.effect-flags tli.tli-fn-has-indirect-effects)
      tli.tli-fn-has-indirect-effects
      "unsafe in-arena indirect call in lambda sets has-indirect-effects"))) ;; What a function does with the content it is given (#11653), for callers that

;; have no body to look at.
(define (extract-assert-call-flow
  [row : (& row tli.TliModuleRecord)]
  [name : (& str)]
  [expected : (Array i64 5)]) : unit
  (let
    [fn (extract-fixture-fn row name)]
    (for [role (iterator.range 0 5)]
      (test.assert-i64-eq
        (array-ref fn.summary.call-flow role)
        (array-ref expected role)
        (string.copy name)))))

(test
  tli-explicit-arena-rows
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        (string.copy
          "(module fixture)
(import stdlib.arena)
(import stdlib.string)
(define kept : String \"\")
(define home : arena.Arena (arena.make))
(define (at-home) : unit (in-arena home (set! kept (string.append \"a\" \"b\"))))
(define (at-handle [a : (& arena.Arena)]) : unit
  (in-arena (deref a) (set! kept (string.append \"a\" \"b\"))))
"))]
    [at-home (extract-fixture-fn (& row) "at-home")]
    [at-handle (extract-fixture-fn (& row) "at-handle")]
    (test.assert-i64-eq
      (bit-and at-home.summary.effect-flags 16)
      0
      "a global's arena is not the ambient one")
    (test.assert-i64-eq
      (bit-and at-handle.summary.effect-flags 16)
      16
      "a caller's handle may be the ambient arena's")))

(test
  tli-call-flow-rows
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module
        (string.copy
          "(module fixture)
(import stdlib.arena)
(import stdlib.string)
(define kept : String \"\")
(defstruct Hook (run (-> String unit)))
(define (look [a : (& str)]) : i64 (string.string-length a))
(define (take [a : i64] [b : (&mut String)]) : String (replace! (deref b) \"\"))
(define (keep [a : String]) : unit (set! kept a))
(define (relay [a : i64] [b : String]) : unit (keep b))
(define (put [a : (&mut String)] [b : String]) : unit (set! (deref a) b))
(define (fresh [a : i64]) : String (string.int->string a))
(define (call [f : (-> String unit)] [b : String]) : unit (f b))
(define (hook [a : (& Hook)] [b : String]) : unit (a.run b))
(define (runs [f : (-> unit)]) : unit (f))
(defstruct Line (run (-> unit)) (n i64))
(define (hand-on [a : (& Line)]) : unit (runs a.run))
(defdispatch disp-runs (scalar runs))
(defstruct Lend (run (-> arena.Arena unit)))
(define (lend [a : (& Lend)] [b : arena.Arena]) : unit (a.run b))
(unsafe (extern (each [n : i64] ...) : unit))
(define (invoke [a : (& arena.Arena)]) : unit (unsafe (each 1)))
(define (selected [a : (& arena.Arena)] [b : (& arena.Arena)]) : unit
  (in-arena (deref b) (invoke a)))
(define (mixed [a : (& arena.Arena)] [b : String]) : unit
  (keep b)
  (selected a a))
(unsafe (extern (foreign [a : i64]) : i64 (:symbol \"foreign\")))
"))]
    [unknown : i64 tli.tli-call-flow-unknown]
    (extract-assert-call-flow (& row) "look" (array 0 0 0 0 0))
    (extract-assert-call-flow (& row) "take" (array 0 0 2 0 0))
    (extract-assert-call-flow (& row) "keep" (array 1 0 0 0 0))
    (extract-assert-call-flow (& row) "relay" (array 2 0 0 0 0))
    (extract-assert-call-flow (& row) "put" (array 0 2 0 0 0))
    (extract-assert-call-flow
      (& row)
      "fresh"
      (array 0 0 tli.tli-call-flow-own 0 0))
    (extract-assert-call-flow (& row) "call" (array 0 0 0 1 0))
    ;; What a stored function keeps is up to the program that reads the row.
    (extract-assert-call-flow
      (& row)
      "hook"
      (array tli.tli-call-flow-values 0 (+ tli.tli-call-flow-own 3) 0 0))
    (extract-assert-call-flow
      (& row)
      "hand-on"
      (array tli.tli-call-flow-values 0 0 0 0))
    (extract-assert-call-flow
      (& row)
      "lend"
      (array tli.tli-call-flow-values 0 (+ tli.tli-call-flow-own 3) 0 0))
    ;; What a function value that C code calls back keeps is a fact of its own.
    (extract-assert-call-flow
      (& row)
      "invoke"
      (array 0 0 0 0 tli.tli-call-flow-own))
    (extract-assert-call-flow (& row) "selected" (array 0 0 0 0 2))
    (extract-assert-call-flow (& row) "mixed" (array 2 0 0 0 1))
    (extract-assert-call-flow
      (& row)
      "foreign"
      (array unknown unknown unknown unknown unknown))
    (test.assert-i64-eq
      (array-length row.dispatches)
      1
      "fixture has one dispatch")
    (test.assert-i64-eq
      (array-ref (array-ref row.dispatches 0).summary.call-flow 3)
      1
      "dispatch call-flow records called parameter")))

;; The assumed rows of a module with the functions `body`: the stores asked
;; about of any function value (0: none), and how many entries name a signature.
(define (extract-assert-assumed [body : (& str)] [any : i64] [named : i64]) : unit
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module-flags
        (string.append
          "(module fixture)
(import stdlib.arena)
(unsafe (extern (each [n : i64] ...) : unit))
(define (relay) : unit (unsafe (each 1)))
(define (noop) : unit unit)
(defstruct Slot (f (-> unit)))
(define slot : Slot (Slot noop))
(define (install [f : (-> unit)]) : unit (set! slot.f f))
"
          body)
        0)]
    [asked : i64 0]
    [found : i64 0]
    (for [at (iterator.range 0 (/ (array-length row.assumed-calls) 2))]
      (let
        [set
          (&
            (array-ref
              row.arena-call-sets
              (array-ref row.assumed-calls (* 2 at))))]
        (for [k (iterator.range 0 (array-length (deref set)))]
          (match (& (array-ref row.arena-call-types (array-ref (deref set) k)))
            [(tli.TliType.Unit)
              (set!
                asked
                (bit-or asked (array-ref row.assumed-calls (+ (* 2 at) 1))))]
            [_ (+= found 1)]))))
    (test.assert-i64-eq asked any "any function value")
    (test.assert-i64-eq found named "named signatures")))

(test
  tli-assumed-any-function-value
  (extract-assert-assumed "(define (use) : unit (relay))" 0 0)
  (extract-assert-assumed "(define (use) : unit (with-arena z (relay)))" 1 0)
  (extract-assert-assumed "(define (use) : unit (with-arena z (slot.f)))" 0 1)
  (extract-assert-assumed
    "(define (use) : unit (with-arena z (begin (slot.f) (relay))))"
    1
    1)
  ;; A call that is given storage asks about stores through an argument too, but
  ;; only of named signatures.
  (extract-assert-assumed
    "(define (fill [s : (Box Slot)]) : unit (unsafe (each 1)))
(define (use [s : (Box Slot)]) : unit (with-arena z (fill s)))"
    1
    1)
  ;; An `unsafe` block answers for its own call only, before or after another.
  (extract-assert-assumed
    "(define (use) : unit (with-arena z (unsafe (relay))))"
    0
    0)
  (extract-assert-assumed
    "(define (use) : unit (with-arena z (begin (unsafe (relay)) (relay))))"
    1
    0)
  (extract-assert-assumed
    "(define (use) : unit (with-arena z (begin (relay) (unsafe (relay)))))"
    1
    0)
  ;; A signature called elsewhere is named only where the arena's call was also
  ;; asked for stores through an argument.
  (extract-assert-assumed
    "(define (fire) : unit (slot.f))
(define (use) : unit (with-arena z (relay)))"
    1
    0)
  (extract-assert-assumed
    "(define (fire) : unit (slot.f))
(defstruct Cell (text String))
(define (give [c : (&mut c Cell)]) : unit (relay))
(define (use [c : (&mut c Cell)]) : unit (with-arena z (give c)))"
    1
    1))

;; A module whose arena checks meet the unknown function values of `the`, by one
;; `body`, names `want` as the stores they asked about (`tli-assumed-global` 1,
;; argument 2, chosen 4), or nothing for 0.
(define (extract-assert-questions [body : (& str)] [want : i64]) : unit
  (let
    [bundle : tli.TliBundle
      (extract-fixture-bundle-named-flags
        "fixture"
        (str_cat.str-cat
          "(module fixture)
(import stdlib.arena)
(import stdlib.string)
(defstruct Cell (text String))
(defstruct Hooks
  (plain (-> i64 i64))
  (writes (-> (&mut Cell) i64))
  (drop (-> i64 unit))
  (text (-> String)))
(define (plain [n : i64]) : i64 n)
(define (writes [cell : (&mut Cell)]) : i64 1)
(define (drop [n : i64]) : unit unit)
(define (text) : String \"\")
(define the : Hooks (Hooks plain writes drop text))
(define (run [f : (-> i64 i64)]) : i64 (f 1))
(define (scoped [f : (-> i64 i64)]) : i64 (with-arena z (f 1)))
(define (one) : i64 (the.plain 1))
(defdispatch disp-one (scalar one))
(defdispatch disp-run (scalar run))
(define (clean [n : i64]) : unit (the.drop n))
"
          body
          "\n")
        0)]
    [found? : bool false]
    (for [module (iterator.range 0 (array-length bundle.modules))]
      (let
        [row (& (array-ref bundle.modules module))]
        (when
          (string.eq (& row.name) "fixture")
          (set! found? true)
          (test.assert-i64-eq
            (array-length row.assumed-calls)
            (if (= want 0)
              0
              2)
            (string.copy body))
          (when
            (!= want 0)
            (test.assert-i64-eq
              (array-ref row.assumed-calls 1)
              want
              (string.copy body))))))
    (test.assert-true found? "fixture module")))

(test
  tli-extract-arena-check-questions
  ;; A direct call: what the value captures may be stored into.
  (extract-assert-questions
    "(define (fire) : i64 (with-arena z (the.plain 1)))"
    3)
  (extract-assert-questions
    "(define (fire [cell : Cell]) : i64 (with-arena z (the.writes (&mut cell))))"
    3)
  ;; A relay inside the arena, outside it, and by a lambda.
  (extract-assert-questions
    "(define (fire) : i64 (with-arena z (run the.plain)))"
    3)
  (extract-assert-questions "(define (fire) : i64 (scoped the.plain))" 1)
  (extract-assert-questions
    "(define (fire) : i64 (scoped (lambda ([n : i64]) : i64 (the.plain n))))"
    1)
  ;; A function of the module that calls it.
  (extract-assert-questions "(define (fire) : i64 (with-arena z (one)))" 1)
  ;; `in-arena` over a handle: one ended here, and one that callers answer for.
  (extract-assert-questions
    "(define (fire) : i64
  (let [a (arena.make)] [n (in-arena a (the.plain 1))] (arena.destroy-safe! a) n))"
    3)
  ;; Given content of that arena, it may keep that in an arena it chooses too.
  (extract-assert-questions
    "(define (fire) : i64
  (let
    [a (arena.make)]
    [n (in-arena a (let [cell (Cell (string.append \"a\" \"b\"))] (the.writes (&mut cell))))]
    (arena.destroy-safe! a)
    n))"
    7)
  ;; Callers answer for a parameter, unless it is given content of the arena.
  (extract-assert-questions
    "(define (fire [f : (-> i64 i64)]) : i64
  (let [a (arena.make)] [n (in-arena a (f 1))] (arena.destroy-safe! a) n))"
    0)
  (extract-assert-questions
    "(define (fire [f : (-> (Box Cell) i64)] [cell : (Box Cell)]) : i64
  (let [a (arena.make)] [n (in-arena a (f cell))] (arena.destroy-safe! a) n))"
    0)
  (extract-assert-questions
    "(define (fire [f : (-> String i64)]) : i64
  (let
    [a (arena.make)]
    [n (in-arena a (f (string.append \"a\" \"b\")))]
    (arena.destroy-safe! a)
    n))"
    5)
  (extract-assert-questions
    "(define (fire [a : (& arena.Arena)]) : i64 (in-arena (deref a) (the.plain 1)))"
    0)
  ;; A cleanup that is the value, and one that calls it.
  (extract-assert-questions
    "(define (fire) : unit (with-arena z (with ([n 1 the.drop]) unit)))"
    3)
  (extract-assert-questions
    "(define (fire) : unit (with-arena z (with ([n 1 clean]) unit)))"
    1)
  ;; `defdispatch` whose variant calls it, and is given it.
  (extract-assert-questions "(define (fire) : i64 (with-arena z (disp-one)))" 1)
  (extract-assert-questions
    "(define (fire) : i64 (with-arena z (disp-run the.plain)))"
    3)
  ;; A thread, which runs it in an arena of its own.
  (extract-assert-questions
    "(import stdlib.thread)
(define (fire) : unit
  (match (thread.spawn-string (lambda () : String (the.text))) [_ unit]))"
    1)
  ;; Two checks of one type: the masks are merged into one row.
  (extract-assert-questions
    "(define (fire) : i64 (+ (scoped the.plain) (with-arena z (the.plain 1))))"
    3))

(test
  tli-fnflow-r1-regressions
  ;; Finding 1: unrelated arena-external call must not stop pass-1 propagation
  ;; of per-decl `f.ext`, so multi-hop helpers still export their assumed bucket.
  (let
    [f1 : tli.TliModuleRecord
      (extract-fixture-module-flags
        "(module fixture)
(import stdlib.arena)
(defstruct Slot (f (-> unit)))
(defstruct Slot2 (g (-> i64 unit)))
(define (noop) : unit unit)
(define (noop1 [x : i64]) : unit unit)
(define slot : Slot (Slot noop))
(define slot2 : Slot2 (Slot2 noop1))
(define (unrelated) : unit (with-arena z (slot2.g 1)))
(define (inner) : unit (slot.f))
(define (outer) : unit (inner))
(define (fire) : unit (with-arena z (outer)))
(define (make-setter) : (-> (-> unit) unit)
  (lambda ([f : (-> unit)]) : unit (set! slot.f f)))
"
        0)]
    (test.assert-true
      (> (array-length f1.assumed-calls) 0)
      "f1 exports assumed set")
    (test.assert-i64-eq
      (array-length f1.assumed-calls)
      4
      "f1 exports both slot2.g and outer->inner->slot.f buckets"))
  ;; Finding 2: direct, multi-hop, and container helpers called under an arena
  ;; export assumed buckets for external args without widening `(helper noop)`.
  (let
    [f2 : tli.TliModuleRecord
      (extract-fixture-module-flags
        "(module fixture)
(import stdlib.arena)
(defstruct Slot (f (-> unit)))
(define (noop) : unit unit)
(define slot : Slot (Slot noop))
(define (helper [f : (-> unit)]) : unit (f))
(define (fire) : unit (with-arena z (helper slot.f)))
(define (make-setter) : (-> (-> unit) unit)
  (lambda ([f : (-> unit)]) : unit (set! slot.f f)))
"
        0)]
    (test.assert-true
      (> (array-length f2.assumed-calls) 0)
      "f2 exports helper slot.f bucket"))
  (let
    [f2-multi : tli.TliModuleRecord
      (extract-fixture-module-flags
        "(module fixture)
(import stdlib.arena)
(defstruct Slot (f (-> unit)))
(define (noop) : unit unit)
(define slot : Slot (Slot noop))
(define (helper [f : (-> unit)]) : unit (f))
(define (helper2 [f : (-> unit)]) : unit (helper f))
(define (fire) : unit (with-arena z (helper2 slot.f)))
(define (make-setter) : (-> (-> unit) unit)
  (lambda ([f : (-> unit)]) : unit (set! slot.f f)))
"
        0)]
    (test.assert-true
      (> (array-length f2-multi.assumed-calls) 0)
      "f2 multi-hop helper exports slot.f bucket"))
  (let
    [f2-slot : tli.TliModuleRecord
      (extract-fixture-module-flags
        "(module fixture)
(import stdlib.arena)
(defstruct Slot (f (-> unit)))
(define (noop) : unit unit)
(define gslot : Slot (Slot noop))
(define (helper-slot [s : Slot]) : unit (s.f))
(define (fire) : unit (with-arena z (helper-slot gslot)))
(define (make-setter) : (-> (-> unit) unit)
  (lambda ([f : (-> unit)]) : unit (set! gslot.f f)))
"
        0)]
    (test.assert-true
      (> (array-length f2-slot.assumed-calls) 0)
      "f2 container helper-slot exports gslot bucket"))
  (let
    [f2-safe : tli.TliModuleRecord
      (extract-fixture-module-flags
        "(module fixture)
(import stdlib.arena)
(define (noop) : unit unit)
(define (helper [f : (-> unit)]) : unit (f))
(define (fire) : unit (with-arena z (helper noop)))
"
        0)]
    (test.assert-i64-eq
      (array-length f2-safe.assumed-calls)
      0
      "f2 safe (with-arena z (helper noop)) does not widen assumed set"))
  ;; Finding 3: tc-call-flow fast path must check symbols and generation.
  (let
    [_builtins : unit (cbi.compiler-builtin-initialize-for-parse!)]
    [pools (ast.ast-node-pool-context-new-with-capacities 8 8)]
    [js (tc.tc-job-state-new)]
    [sn (ci.intern-source-name-session-capture-active-handle)]
    [c1
      (tc.tc-context-new-with-source-names-and-job-state
        (ast.ast-program (ast.ast-decl-list-new))
        (csym.compiler-symbols-empty)
        (csym.compiler-registries-empty)
        ""
        cbi.compiler-builtin-id-fix-empty
        pools
        sn
        js)]
    [c2
      (tc.tc-context-new-with-source-names-and-job-state
        (ast.ast-program (ast.ast-decl-list-new))
        (csym.compiler-symbols-empty)
        (csym.compiler-registries-empty)
        ""
        cbi.compiler-builtin-id-fix-empty
        pools
        sn
        js)]
    [fl1 (tc.tc-call-flow c1)]
    (set! c2.program-decls c1.program-decls)
    (test.assert-true
      (= c1.program-decls c2.program-decls)
      "synthetic contexts share program-decls identity")
    (unsafe
      (set! (array-ref (deref fl1).fnflow-vals 0) 2))
    (let
      [fl2 (tc.tc-call-flow c2)]
      (test.assert-i64-eq
        (cast
          (unsafe
            (array-ref (deref fl2).fnflow-vals 0))
          : i64)
        0
        "tc-call-flow invalidates on symbols mismatch")
      (unsafe
        (set! (array-ref (deref fl2).fnflow-vals 0) 2))
      (api.compiler-typecheck-reset-load-session!)
      (let
        [fl3 (tc.tc-call-flow c2)]
        (test.assert-i64-eq
          (cast
            (unsafe
              (array-ref (deref fl3).fnflow-vals 0))
            : i64)
          0
          "tc-call-flow invalidates on generation mismatch")))
    (tc.tc-job-state-retire-owned-storage! js)))

(test
  tli-fnflow-or-pattern-and-extern-scalar
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module-flags
        "(module fixture)
(import stdlib.arena)
(import stdlib.string)
(defstruct Slot (f (-> unit)))
(define (noop) : unit unit)
(define slot : Slot (Slot noop))
(define (unrelated) : unit (with-arena z (slot.f)))
(defenum Prep (NoPrep) (Custom (-> unit)))
(defenum Input (Source String) (Prepared String Prep))
(defstruct Req (input Input))
(define (copy-path [req : Req]) : String
  (match (& req.input)
    [(or (Source p) (Prepared p _)) (string.copy p)]))
(defenum FnInput (FnA (-> unit)) (FnB (-> unit) i64))
(defstruct FnReq (input FnInput))
(define (run-fn [req : FnReq]) : unit
  (match (& req.input)
    [(or (FnA f) (FnB f _)) (with-arena z (f))]))
"
        0)]
    [copy-row (extract-fixture-fn (& row) "copy-path")]
    [run-row (extract-fixture-fn (& row) "run-fn")]
    (test.assert-i64-eq
      copy-row.summary.arena-arg-store-mask
      0
      "or-pattern scalar payload copied via string.copy stays 0")
    (test.assert-i64-eq
      run-row.summary.arena-arg-store-mask
      1
      "or-pattern callback payload called under arena sets bit 0")))

(define (extract-borrow-fixture) : String
  "(module fixture)
(import stdlib.string)
(defenum Slot (Empty) (Full String))
(define cell : Slot (Empty))
(define label : Slot (Empty))
(define (size [s : (& Slot)]) : i64
  (match s [(Full v) (string.string-length v)] [_ 0]))
(define (set-cell) : unit (set! cell (Full (string.append \"a\" \"b\"))))
(define (read-cell) : i64 (size (& cell)))
(define (read-label) : i64 (size (& label)))
(define (lend [f : (-> (&mut Slot) i64)]) : i64 (f (&mut cell)))
(define (show [f : (-> (& Slot) i64)]) : i64 (f (& cell)))
(define (plain [f : (-> i64)]) : i64 (f))
")

(test
  tli-extract-global-reads-and-borrowed-calls
  (let
    [source : String (extract-borrow-fixture)]
    [row : tli.TliModuleRecord (extract-fixture-module-flags source 0)]
    [read-cell (extract-fixture-fn (& row) "read-cell")]
    [read-label (extract-fixture-fn (& row) "read-label")]
    [borrows (& row.borrowed-calls)]
    (test.assert-i64-eq
      (cast
        (array-ref
          (array-ref row.global-write-sets read-cell.summary.global-write-set)
          0).flags
        : i64)
      tli.tli-global-read-only
      "a reader's row says it only reads")
    ;; Nothing can borrow `label` mutably, so nobody needs to know it is read.
    (test.assert-i64-eq
      read-label.summary.global-write-set
      -1
      "a constant's reader")
    ;; Reading a mutable global (`cell`) clears comptime PURE (bit 4) while
    ;; leaving every other effect flag equal to the constant reader (`label`).
    (test.assert-i64-eq
      (bit-and read-label.summary.effect-flags 4)
      4
      "constant global reader stays comptime PURE")
    (test.assert-i64-eq
      (bit-and read-cell.summary.effect-flags 4)
      0
      "mutable global reader is not comptime PURE")
    (test.assert-i64-eq
      (bit-and read-cell.summary.effect-flags (bit-not 4))
      (bit-and read-label.summary.effect-flags (bit-not 4))
      "reading a global adds no non-PURE effect flags")
    (test.assert-i64-eq
      (array-length (deref borrows))
      6
      "a write and a read may conflict with `lend`, a write with `show`")
    (for [at (iterator.range 0 (/ (array-length (deref borrows)) 2))]
      (test.assert-string-eq
        (&
          (array-ref
            (array-ref
              row.global-write-sets
              (array-ref (deref borrows) (* 2 at)))
            0).symbol)
        "fixture/cell"
        "borrowed global")
      (test.assert-i64-eq
        (array-length
          (array-ref
            row.arena-call-sets
            (array-ref (deref borrows) (+ (* 2 at) 1))))
        1
        "one signature is called"))))

;; A frame object counts once per word towards the 16 of a helper that every
;; module's archive member may copy.
(test
  extract-tiny-helper-counts-object-words
  (ci.intern-reset!)
  (test.assert-true
    (extract.tli-partition-cross-module-tiny-helper?
      (&
        (irt.blocks
          "entry:
             %14 = addr_of %13 storage 13 : (Array i64 13)
             store_ptr %14, %0 : i64
             return %0")))
    "a body of 16")
  (test.assert-false
    (extract.tli-partition-cross-module-tiny-helper?
      (&
        (irt.blocks
          "entry:
             %15 = addr_of %14 storage 14 : (Array i64 14)
             store_ptr %15, %0 : i64
             return %0")))
    "a body of 17"))

(test
  tli-extract-sync-return-origin-flags
  (let
    [sync-mask : i64
      (bit-or tli.tli-fn-sync-return-static tli.tli-fn-sync-return-fresh)]
    [row : tli.TliModuleRecord
      (extract-fixture-module-flags
        "(module fixture)
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.string)

(defenum IntRes
  (Ok i64)
  (Err i64))

(defenum MsgRes
  (Ok String)
  (Err i64))

(defenum BadErrRes
  (Ok String)
  (Err String))

(defstruct BoxedPair
  (label String)
  (count i64))

(define global-holder : BoxedPair (BoxedPair \"global\" 0))

(define (static-if [flag : bool]) : String
  (if flag \"alpha\" \"beta\"))

(define (static-early-return [flag : bool]) : String
  (when flag (return \"early\"))
  \"late\")

(define (fresh-copy [s : (& s str)]) : String
  (string.copy s))

(define (fresh-early-return [flag : bool] [n : i64]) : String
  (when flag (return \"zero\"))
  (when (< n 0) (return (string.copy \"neg\")))
  (string.int->string n))

(define (fresh-loop [n : i64]) : String
  (for [i (iterator.range 0 n)]
    (when (= i 3) (return (string.int->string i))))
  (string.append \"n=\" (string.int->string n)))

(define (parse-n [n : i64]) : IntRes
  (if (< n 0) (Err -1) (Ok n)))

(define (fresh-try-ok [n : i64]) : MsgRes
  (let [v : i64 (try (parse-n n))]
    (Ok (string.int->string v))))

(define (fresh-try-chain [n : i64]) : MsgRes
  (let [s : String (try (fresh-try-ok n))]
    (Ok s)))

(define (bad-param [s : String]) : String
  s)

(define (bad-early-param [s : String] [flag : bool]) : String
  (when flag (return s))
  (string.append \"a\" \"b\"))

(define (take-holder [p : (&mut p BoxedPair)]) : String
  (replace! (deref p).label \"\"))

(define (bad-global) : String
  (take-holder (&mut global-holder)))

(define (bad-local-in-arena [other : i64]) : String
  (in-arena
    (unsafe
      (arena.from-raw-handle other))
    (string.append \"a\" \"b\")))

(define (bad-arena-switch [other : i64]) : String
  (let [prev : i64 (arena.tl_arena_current)]
    (unsafe (arena.tl_arena_set other))
    (let [s : String (string.append \"a\" \"b\")]
      (unsafe (arena.tl_arena_set prev))
      s)))

(define (bad-mutated [s : String] [flag : bool]) : String
  (let [out : String (string.append \"a\" \"b\")]
    (when flag (set! out s))
    out))

(define (bad-field [p : BoxedPair]) : String
  p.label)

(define (bad-try-err-string [r : BadErrRes]) : BadErrRes
  (let [s : String (try r)]
    (Ok (string.copy (& s)))))

(define (bad-replace [s : String]) : String
  (string.replace s \"a\" \"b\"))

(define (scalar-only [x : i64]) : i64
  (+ x 1))
"
        0)]
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "static-if").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-return-static
      "static-if sets static return bit")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "static-early-return").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-return-static
      "static-early-return sets static return bit")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "fresh-copy").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-return-fresh
      "fresh-copy sets fresh return bit")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "fresh-early-return").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-return-fresh
      "fresh-early-return sets fresh return bit")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "fresh-loop").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-return-fresh
      "fresh-loop sets fresh return bit")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "fresh-try-ok").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-return-fresh
      "fresh-try-ok sets fresh return bit")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "fresh-try-chain").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-return-fresh
      "fresh-try-chain sets fresh return bit")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "bad-param").summary.effect-flags
        sync-mask)
      0
      "bad-param stays unknown")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "bad-early-param").summary.effect-flags
        sync-mask)
      0
      "bad-early-param stays unknown")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "bad-global").summary.effect-flags
        sync-mask)
      0
      "bad-global stays unknown")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "bad-local-in-arena").summary.effect-flags
        sync-mask)
      0
      "bad-local-in-arena stays unknown")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "bad-arena-switch").summary.effect-flags
        sync-mask)
      0
      "bad-arena-switch stays unknown")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "bad-mutated").summary.effect-flags
        sync-mask)
      0
      "bad-mutated stays unknown")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "bad-field").summary.effect-flags
        sync-mask)
      0
      "bad-field stays unknown")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "bad-try-err-string").summary.effect-flags
        sync-mask)
      0
      "bad-try-err-string stays unknown")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "bad-replace").summary.effect-flags
        sync-mask)
      0
      "bad-replace stays unknown")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "scalar-only").summary.effect-flags
        sync-mask)
      0
      "scalar-only does not set sync return bits")))

(define (extract-fixture-dispatch
  [row : (& row tli.TliModuleRecord)]
  [name : (& name str)]) : (& row tli.TliDispatchDecl)
  (for [i (iterator.range 0 (array-length row.dispatches))]
    (when
      (string.eq (& (array-ref row.dispatches i).name) name)
      (return (& (array-ref row.dispatches i)))))
  (io.panic "missing fixture dispatch"))

(test
  tli-extract-sync-return-origin-soundness-and-dispatch-parity
  (let
    [sync-mask : i64
      (bit-or
        (bit-or tli.tli-fn-sync-return-static tli.tli-fn-sync-return-fresh)
        tli.tli-fn-sync-switches-arena)]
    [row : tli.TliModuleRecord
      (extract-fixture-module-flags
        "(module fixture)
(import stdlib.arena)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)

(define (while-cond-break [bad : String] [flag : bool]) : String
  (when flag (return \"static\"))
  (while true
    (while (begin (break) true) unit))
  bad)

(define (for-source-break [bad : String] [flag : bool]) : String
  (when flag (return \"static\"))
  (while true
    (for [x (begin (break) (iterator.range 0 1))] unit))
  bad)

(define (foreach-bound-break [bad : String] [flag : bool]) : String
  (when flag (return \"static\"))
  (while true
    (foreach ([i : i64 0 (begin (break) 1)]) unit))
  bad)

(define (switch-helper [other : i64]) : unit
  (unsafe (arena.set! (arena.from-raw-handle other))))

(define (via-arena-set [other : i64]) : String
  (unsafe (arena.set! (arena.from-raw-handle other)))
  (string.append \"a\" \"b\"))

(define (via-wrapper [other : i64]) : String
  (switch-helper other)
  (string.append \"a\" \"b\"))

(define (via-lambda [other : i64]) : String
  (let [f (lambda () : unit (unsafe (arena.set! (arena.from-raw-handle other))))]
    (f)
    (string.append \"a\" \"b\")))

(define (via-indirect [cb : (-> unit)]) : String
  (cb)
  (string.append \"a\" \"b\"))

(define (static-with-switch [other : i64]) : String
  (switch-helper other)
  \"static\")

(define (local-static [n : i64]) : String
  \"static\")

(define (local-fresh [n : i64]) : String
  (string.int->string n))

(define (local-never [n : i64]) : String
  (io.panic \"boom\"))

(define (local-switch [n : i64]) : String
  (switch-helper (arena.tl_arena_current))
  (string.int->string n))

(defdispatch disp-hydrated-fresh (scalar string.int->string) (avx2 local-fresh))
(defdispatch disp-never-static (scalar local-static) (avx2 local-never))
(defdispatch disp-never-fresh (scalar local-fresh) (avx2 local-never))
(defdispatch disp-switch (scalar local-fresh) (avx2 local-switch))
"
        0)]
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "while-cond-break").summary.effect-flags
        sync-mask)
      0
      "while-cond-break stays unknown")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "for-source-break").summary.effect-flags
        sync-mask)
      0
      "for-source-break stays unknown")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "foreach-bound-break").summary.effect-flags
        sync-mask)
      0
      "foreach-bound-break stays unknown")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "switch-helper").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-switches-arena
      "switch-helper sets switches-arena")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "via-arena-set").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-switches-arena
      "via-arena-set sets switches-arena and stays unknown")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "via-wrapper").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-switches-arena
      "via-wrapper propagates switches-arena and stays unknown")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "via-lambda").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-switches-arena
      "via-lambda scans lambda body and stays unknown")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "via-indirect").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-switches-arena
      "via-indirect fails closed on indirect call")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-fn (& row) "static-with-switch").summary.effect-flags
        sync-mask)
      (bit-or tli.tli-fn-sync-return-static tli.tli-fn-sync-switches-arena)
      "static-with-switch keeps static and switches-arena")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-dispatch (& row) "disp-hydrated-fresh").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-return-fresh
      "dispatch with hydrated fresh variant keeps fresh flag")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-dispatch (& row) "disp-never-static").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-return-static
      "dispatch with diverging variant keeps static flag")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-dispatch (& row) "disp-never-fresh").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-return-fresh
      "dispatch with diverging variant keeps fresh flag")
    (test.assert-i64-eq
      (bit-and
        (extract-fixture-dispatch (& row) "disp-switch").summary.effect-flags
        sync-mask)
      tli.tli-fn-sync-switches-arena
      "dispatch with arena-switching variant sets switches-arena and drops fresh")))

(test
  tli-purity-effect-based-not-module-name
  (let
    [io-src : String
      "(module io)
(define counter : i64 0)
(define (bump!) : unit (set! counter (+ counter 1)))
(define (read-counter) : i64 counter)
(define (pure-val) : i64 42)
(defdispatch disp (scalar pure-val))
"]
    [row : tli.TliModuleRecord
      (extract-fixture-module-named-flags "io" io-src 0)]
    (test.assert-i64-eq
      (bit-and (extract-fixture-fn (& row) "pure-val").summary.effect-flags 4)
      4
      "pure user module named io keeps PURE flag")
    (test.assert-i64-eq
      (extract-fixture-fn (& row) "pure-val").summary.global-write-set
      -1
      "pure user module function touches no mutable global")
    (test.assert-i64-eq
      (extract-fixture-fn (& row) "pure-val").summary.spawn-read-set
      -1
      "pure user module function reads no runtime global")
    (extract-assert-impure (& row) "bump!")
    (extract-assert-impure (& row) "read-counter")
    (test.assert-i64-eq
      (bit-and (array-ref row.dispatches 0).summary.effect-flags 4)
      0
      "defdispatch is never comptime PURE")))

(test
  tli-extract-foreign-callbacks-lists-other-modules-functions
  (let
    [row : tli.TliModuleRecord
      (extract-fixture-module-named-flags
        "hooks"
        "(module hooks)
(import stdlib.math as math)
(define (own [x : i64]) : i64 x)
(define own-slot : (-> i64 i64) own)
(define abs-slot : (-> i64 i64) math.i64-abs)
(define (again) : (-> i64 i64) math.i64-abs)
(define (calls [a : i64] [b : i64]) : i64 (math.i64-max a b))
"
        0)]
    (test.assert-i64-eq
      (array-length row.foreign-callbacks)
      1
      "neither its own function nor a called one")
    (test.assert-string-eq
      (& (array-ref row.foreign-callbacks 0).symbol)
      "stdlib.math/i64-abs"
      "named by its module")
    (test.assert-i64-eq
      (cast (array-ref row.foreign-callbacks 0).flags : i64)
      3
      "arena and spawn bits")))

(define (tli-extract-test-empty-record
  [name : String]
  [src : String]
  [imports : (__tl_dyn-array tli.TliImport)]) : tli.TliModuleRecord
  (tli.TliModuleRecord
    name
    src
    (make-array u8 32)
    (make-array u8 32)
    0
    imports
    (__tl_make-array String 0)
    (__tl_make-array tli.TliTypeDecl 0)
    (__tl_make-array tli.TliFnDecl 0)
    (tli.tli-fn-rows-empty)
    (__tl_make-array tli.TliValueDecl 0)
    (__tl_make-array tli.TliMacroHandle 0)
    (__tl_make-array tli.TliDispatchDecl 0)
    (__tl_make-array tli.TliType 0)
    (__tl_make-array (__tl_dyn-array i64) 0)
    (__tl_make-array i64 0)
    (__tl_make-array i64 0)
    (__tl_make-array (__tl_dyn-array tli.TliGlobalWrite) 0)
    (__tl_make-array tli.TliGeneratedRow 0)
    (__tl_make-array tli.TliGlobalWrite 0)
    (tli.tli-template-payload-empty)))

(define (tli-extract-test-digest-zero? [d : (& (Array u8 32))]) : bool
  (for [i (iterator.range 0 32)]
    (when (!= (array-ref (deref d) i) (cast 0 : u8)) (return false)))
  true)

(define (tli-extract-test-make-cycle-bundle [flip? : bool]) : tli.TliBundle
  (let
    [z (make-array u8 32)]
    [ext
      (tli-extract-test-empty-record
        "ext"
        "ext.tl"
        (__tl_make-array tli.TliImport 0))]
    [a-imps : (__tl_dyn-array tli.TliImport) (__tl_make-array tli.TliImport 2)]
    [c-imps : (__tl_dyn-array tli.TliImport) (__tl_make-array tli.TliImport 2)]
    [a : tli.TliModuleRecord
      (begin
        (set! (array-ref a-imps 0) (tli.TliImport "b" 0 "b" "" z))
        (set! (array-ref a-imps 1) (tli.TliImport "c" 0 "c" "" z))
        (tli-extract-test-empty-record "a" "a.tl" a-imps))]
    [b
      (tli-extract-test-empty-record
        "b"
        "b.tl"
        (__tl_make-array (tli.TliImport "c" 0 "c" "" z)))]
    [c : tli.TliModuleRecord
      (begin
        (set! (array-ref c-imps 0) (tli.TliImport "a" 0 "a" "" z))
        (set! (array-ref c-imps 1) (tli.TliImport "ext" 0 "ext" "" z))
        (tli-extract-test-empty-record "c" "c.tl" c-imps))]
    [s
      (tli-extract-test-empty-record
        "s"
        "s.tl"
        (__tl_make-array (tli.TliImport "s" 0 "s" "" z)))]
    [mods
      (if flip?
        (__tl_make-array c b a s ext)
        (__tl_make-array ext a b c s))]
    (tli.TliBundle
      0
      "build"
      "target"
      mods
      (__tl_make-array tli.TliCompactGlobal 0)
      (__tl_make-array tli.TliCompactBodyEntry 0))))

(test
  tli-extract-pin-imports-scc-and-determinism
  (let
    [b1 : tli.TliBundle (tli-extract-test-make-cycle-bundle false)]
    [b2 : tli.TliBundle (tli-extract-test-make-cycle-bundle true)]
    (match (extract.tli-extract-pin-imports! (&mut b1))
      [(Ok) unit]
      [(Err msg) (io.panic msg)])
    (match (extract.tli-extract-pin-imports! (&mut b2))
      [(Ok) unit]
      [(Err msg) (io.panic msg)])
    ;; In b1: 0=ext, 1=a, 2=b, 3=c, 4=s
    (test.assert-true
      (tli-extract-test-digest-zero?
        (& (array-ref (array-ref b1.modules 1).imports 0).interface-sha256))
      "a->b intra-SCC edge is zeroed")
    (test.assert-true
      (tli-extract-test-digest-zero?
        (& (array-ref (array-ref b1.modules 1).imports 1).interface-sha256))
      "a->c intra-SCC chord is zeroed")
    (test.assert-true
      (tli-extract-test-digest-zero?
        (& (array-ref (array-ref b1.modules 2).imports 0).interface-sha256))
      "b->c intra-SCC edge is zeroed")
    (test.assert-true
      (tli-extract-test-digest-zero?
        (& (array-ref (array-ref b1.modules 3).imports 0).interface-sha256))
      "c->a intra-SCC edge is zeroed")
    (test.assert-true
      (not
        (tli-extract-test-digest-zero?
          (& (array-ref (array-ref b1.modules 3).imports 1).interface-sha256)))
      "c->ext cross-SCC edge stays pinned")
    (test.assert-true
      (tli-extract-test-digest-zero?
        (& (array-ref (array-ref b1.modules 4).imports 0).interface-sha256))
      "self-loop edge is zeroed")
    ;; Module order does not affect pinned digests or encoded bundle bytes.
    (test.assert-true
      (codec.tli-digest-eq?
        (& (array-ref (array-ref b1.modules 3).imports 1).interface-sha256)
        (& (array-ref (array-ref b2.modules 0).imports 1).interface-sha256))
      "cross-SCC pin matches regardless of module order")
    (let
      [w1 : (__tl_dyn-array u8) (codec.tli-encode-bundle (& b1))]
      [w2 : (__tl_dyn-array u8) (codec.tli-encode-bundle (& b2))]
      (test.assert-i64-eq
        (array-length w1)
        (array-length w2)
        "encoded bundle lengths match across module order")
      (test.assert-true
        (codec.tli-digest-eq?
          (& (codec.tli-content-digest (& w1)))
          (& (codec.tli-content-digest (& w2))))
        "encoded bundle bytes are deterministic across module order")))
  ;; Acyclic bundle has every in-bundle edge pinned non-zero.
  (let
    [z (make-array u8 32)]
    [leaf
      (tli-extract-test-empty-record
        "leaf"
        "leaf.tl"
        (__tl_make-array tli.TliImport 0))]
    [root
      (tli-extract-test-empty-record
        "root"
        "root.tl"
        (__tl_make-array (tli.TliImport "leaf" 0 "leaf" "" z)))]
    [acyc-mods : (__tl_dyn-array tli.TliModuleRecord)
      (__tl_make-array tli.TliModuleRecord 2)]
    [bundle : tli.TliBundle
      (begin
        (set! (array-ref acyc-mods 0) leaf)
        (set! (array-ref acyc-mods 1) root)
        (tli.TliBundle
          0
          "build"
          "target"
          acyc-mods
          (__tl_make-array tli.TliCompactGlobal 0)
          (__tl_make-array tli.TliCompactBodyEntry 0)))]
    (match (extract.tli-extract-pin-imports! (&mut bundle))
      [(Ok) unit]
      [(Err msg) (io.panic msg)])
    (test.assert-true
      (not
        (tli-extract-test-digest-zero?
          (&
            (array-ref (array-ref bundle.modules 1).imports 0).interface-sha256)))
      "acyclic edge remains pinned")))