(import compiler_tli_extract as extract)
(import compiler_tli_codec as codec)
(import compiler_tli_types as tli)
(import compiler_tli_hydrate as hydrate)
(import tlci_core as tlci)
(import compiler_typecheck_api as api)
(import compiler_ast_types as ast)
(import compiler_builtin_ids as cbi)
(import compiler_diagnostic as diag)
(import compiler_incremental_binary as binary)
(import compiler_intern as ci)
(import compiler_symbols as csym)
(import compiler_typecheck_core as tc)
(import sym_i64_env)
(import stdlib.byte_buf)
(import stdlib.hashmap)
(import (hashmap.hashmap i64 i64) as ids)
(import stdlib.io)
(import stdlib.iterator)
(import (vector.vector i64 core) as effect_words)
(import stdlib.string)
(import stdlib.test)
(import stdlib.vector)
(import (vector.vector String) as strings)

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
(extern (foreign [fixed : i64] [tail : ...i64]) : i64 (:symbol \"external_name\"))
(extern errno-slot (:symbol \"errno_slot\") (:link-lib \"crt_fixture\") : i64)
(defmacro (keep [value : Expr]) : Expr value)
(define (hidden-unsafe) : i64 (unsafe 1))
(define (via-hidden) : i64 (hidden-unsafe))
(define (reads-errno) : i64 errno-slot)
")

(define (extract-fixture-bundle-flags [source : String] [flags : i64]) : tli.TliBundle
  (api.compiler-typecheck-reset-load-session!)
  (let
    [cfgs : sym_i64_env.SymI64Env (api.typecheck-compiler-source-language-cfgs)]
    [roots : strings.Vec (strings.new)]
    [sources : (__tl_dyn-array extract.TliSource)
      (__tl_make-array
        (extract.TliSource
          "fixture"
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
          (binary.compiler-incremental-binary-bytes-eq?
            (& encoded)
            (& (codec.tli-encode-bundle (& decoded))))
          "extract, decode and re-encode agree byte-for-byte")
        decoded]
      [(Err failure) (io.panic failure.message)])))

(define (extract-fixture-bundle [source : String]) : tli.TliBundle
  (extract-fixture-bundle-flags source tli.tli-is-stdlib-bundle))

(define (extract-fixture-module-flags [source : String] [flags : i64]) : tli.TliModuleRecord
  (let
    [decoded : tli.TliBundle (extract-fixture-bundle-flags source flags)]
    [live : (__tl_dyn-array bool) (__tl_make-array true)]
    (test.assert-i64-eq (array-length decoded.modules) 1 "one requested module")
    (tuple-ref (__tl_array-take! decoded.modules live 0) 1)))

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
        (extract-contract-demands
          (& row)
          (& scoped.name)
          (array-length scoped.params))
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
        0
        "explicit arena global write does not use the ambient arena")
      (test.assert-i64-eq
        (bit-and put.summary.effect-flags 288)
        256
        "ambient arena argument store has its own effect bit")
      (test.assert-i64-eq
        (extract-contract-demands
          (& row)
          (& caller.name)
          (array-length caller.params))
        0
        "plain caller")
      (test.assert-i64-eq
        (extract-contract-demands
          (& row)
          (& forward.name)
          (array-length forward.params))
        2
        "callback forwarded to an arena-scoped call")
      (test.assert-i64-eq
        (extract-contract-demands
          (& row)
          (& wrap.name)
          (array-length wrap.params))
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

;; Solve for a program that calls `target` with `args`, and may call the rest.
(define (extract-solve-demands!
  [f : (&mut tc.TcDemands)]
  [target : i64]
  [args : i64]) : unit
  (let
    [root (tc.tc-demand-frame! f target args false)]
    [_ (tc.tc-demand-flag! f root 3)]
    (effect_words.push-ref! (&mut f.pending) root)
    (for [i (iterator.range 0 (array-length f.rows))]
      (when (> (array-ref f.rows i).len 5) (tc.tc-demand-root! f i true)))
    (tc.tc-demand-settle! f)
    (tc.tc-demand-report! f)))

;; Instantiate the decoded contract with one callback that stores, leaving
;; every other parameter abstract. The mask is just test notation for the
;; expected individual answers. No mask is written or read by the compiler.
(define (extract-contract-demands
  [row : (& row tli.TliModuleRecord)]
  [name : (& str)]
  [arity : i64]) : i64
  (let
    [table (& row.contracts)]
    [selected : i64 -1]
    [mask : i64 0]
    (for [i (iterator.range 0 (/ (array-length table.names) 2))]
      (when
        (string.eq (& (array-ref table.names (+ (* 2 i) 1))) name)
        (set! selected (+ i 1))))
    (test.assert-true (> selected 0) (string.copy name))
    (for [p (iterator.range 0 arity)]
      (let
        [programs
          (__tl_make-array
            effect_words.Vec
            (+ 1 (/ (array-length table.names) 2)))]
        [marker (effect_words.new)]
        (for [tag (iterator.range 0 5)]
          (effect_words.push-ref!
            (&mut marker)
            (cond
              [(= tag 1) tli.demand-open-arity]
              [(or (= tag 0) (= tag 3)) 1]
              [else 0])))
        (set! (array-ref programs 0) marker)
        ;; A summary can certify an empty contract in place of a program.
        (for [i (iterator.range 0 (/ (array-length table.names) 2))]
          (for [k (iterator.range 0 (array-length row.functions))]
            (let
              [fn (& (array-ref row.functions k))]
              (when
                (and
                  (string.eq
                    (& fn.name)
                    (& (array-ref table.names (+ (* 2 i) 1))))
                  (!=
                    (bit-and fn.summary.effect-flags tli.tli-fn-empty-contract)
                    0))
                (let
                  [empty (effect_words.new)]
                  (effect_words.push-ref! (&mut empty) tli.demand-body)
                  (effect_words.push-ref! (&mut empty) (array-length fn.params))
                  (for [_ (iterator.range 0 3)]
                    (effect_words.push-ref! (&mut empty) 0))
                  (set! (array-ref programs (+ i 1)) empty))))))
        (for [i (iterator.range 0 (array-length table.programs))]
          (let
            [src (& (array-ref table.programs i))]
            [index (+ 1 (/ (array-ref (deref src) 4) 2))]
            [dest (effect_words.new)]
            (for [j (iterator.range 0 (array-length (deref src)))]
              (let
                [word (array-ref (deref src) j)]
                (when
                  (and
                    (= (% j 5) 1)
                    (tli.tli-contract-reference?
                      (array-ref (deref src) (- j 1))))
                  (set! word (+ 1 (/ word 2))))
                (when (= (% j 5) 4) (set! word -1))
                (effect_words.push-ref! (&mut dest) word)))
            (set! (array-ref programs index) dest)))
        (test.assert-true
          (> (array-ref programs selected).len 0)
          (string.copy name))
        (let
          [f (tc.tc-demand-new programs (__tl_make-array bool 0))]
          [args : i64 0]
          (for [i (iterator.range 0 arity)]
            (let
              [value
                (tc.tc-demand-cons!
                  (&mut f)
                  (if (= (+ p i 1) arity)
                    3
                    2)
                  0)]
              (set! args (tc.tc-demand-cons! (&mut f) value args))))
          (extract-solve-demands! (&mut f) (+ selected 3) args)
          (test.assert-true (> f.budget 0) "demand analysis completed")
          ;; An installer and an independent zero-argument caller need not
          ;; share a frame. The scoped use records its requirement by target.
          (when
            (ids.contains? (& f.required) 3)
            (set! mask (bit-or mask (shl 1 p))))
          (for [i (iterator.range 0 f.frames.len)]
            (when
              (= (array-ref f.frames.slots i).failure 3)
              (set! mask (bit-or mask (shl 1 p))))))))
    mask))

(define (extract-assert-arena-mask
  [row : (& row tli.TliModuleRecord)]
  [name : (& str)]
  [mask : i64]) : unit
  (test.assert-i64-eq
    (extract-contract-demands
      row
      name
      (array-length (extract-fixture-fn row name).params))
    mask
    (string.copy name)))

(test
  tli-extern-multiple-callback-parameters
  (let
    [row
      (extract-fixture-module-flags
        "(extern (c-both [f : (MutPtr (-> unit))] [g : (MutPtr (-> unit))]) : unit (:symbol \"c_both\"))
(define (wrap [f : (MutPtr (-> unit))] [g : (MutPtr (-> unit))]) : unit (unsafe (c-both f g)))
"
        0)]
    (extract-assert-arena-mask (& row) "wrap" 3)))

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
          (extract-contract-demands
            row
            name
            (match (& entry.signature)
              [(Func args _) (array-length (deref args))]
              [_ 0]))
          mask
          (string.copy name))
        (return unit))))
  (test.assert-true false (string.copy name)))

(test
  tli-fnflow-missing-contracts-and-limits
  ;; Declaration 1 has no contract. Even joining a known empty body into
  ;; the possible targets cannot prove the missing function or global safe.
  (for [k (iterator.range 0 4)]
    (let
      [rows (__tl_make-array effect_words.Vec 3)]
      [caller (effect_words.new)]
      [empty (effect_words.new)]
      [words
        (__tl_make-array
          tli.demand-body
          0
          2
          0
          -1
          (if (= k 0)
            tli.demand-name
            tli.demand-global)
          1
          0
          0
          -1
          tli.demand-name
          2
          0
          0
          -1
          tli.demand-join
          5
          10
          0
          -1
          tli.demand-call
          15
          0
          33
          -1)]
      (for [i (iterator.range 0 (array-length words))]
        (effect_words.push-ref! (&mut caller) (array-ref words i))
        (when (< i 5) (effect_words.push-ref! (&mut empty) (array-ref words i))))
      (set! (array-ref rows 0) caller)
      (set! (array-ref rows 2) empty)
      (when
        (= k 3)
        (effect_words.set-ref! (&mut (array-ref rows 0)) 5 tli.demand-overflow))
      (let
        [f (tc.tc-demand-new rows (__tl_make-array bool 0))]
        (when (= k 2) (set! f.budget 1))
        (extract-solve-demands! (&mut f) 3 0)
        (if (< k 2)
          (test.assert-true
            (and (> f.budget 0) (> f.bad 0))
            "missing contract is unknown")
          (begin
            (test.assert-true (<= f.budget 0) "analysis limit propagates")
            (test.assert-i64-eq
              f.limit
              (if (= k 2)
                0
                3)
              "the limit is named")))))))

;; Contracts made from a seed, to compare the ways to solve them: bodies,
;; initializers and lambdas whose rows use earlier rows as the builder's do. Each
;; value is joined with an empty one. A callback for which no value came at all is
;; a program the exact solver may reject on its own (`tc-demand-instances!`).
(defstruct ContractGen
  (state i64)
  (count i64)
  (rows effect_words.Vec)
  ;; Rows that hold a value, and those among them that name a place.
  (values effect_words.Vec)
  (places effect_words.Vec)
  (empty i64))

(define (contract-pick! [g : (&mut ContractGen)] [n : i64]) : i64
  (set! g.state (bit-and (+ (* g.state 1103515245) 12345) 2147483647))
  (% (shr g.state 12) n))

(define (contract-one-of!
  [g : (&mut ContractGen)]
  [words : (& (__tl_dyn-array i64))]) : i64
  (array-ref words (contract-pick! g (array-length words))))

(define (contract-row!
  [g : (&mut ContractGen)]
  [op : i64]
  [a : i64]
  [b : i64]
  [flags : i64]) : i64
  (let
    [at g.rows.len]
    (effect_words.push-ref! (&mut g.rows) op)
    (effect_words.push-ref! (&mut g.rows) a)
    (effect_words.push-ref! (&mut g.rows) b)
    (effect_words.push-ref! (&mut g.rows) flags)
    (effect_words.push-ref!
      (&mut g.rows)
      (if (= op tli.demand-call)
        at
        -1))
    at))

;; An earlier row that holds a value or names a place, or `none`.
(define (contract-earlier!
  [g : (&mut ContractGen)]
  [places? : bool]
  [none : i64]) : i64
  (let
    [count
      (if places?
        g.places.len
        g.values.len)]
    (when (= count 0) (return none))
    (let
      [at (contract-pick! g count)]
      (if places?
        (effect_words.get (& g.places) at 0)
        (effect_words.get (& g.values) at 0)))))

(define (contract-value! [g : (&mut ContractGen)] [at : i64] [place? : bool]) : unit
  (when place? (effect_words.push-ref! (&mut g.places) at))
  (let
    [joined (contract-row! g tli.demand-join at g.empty 0)]
    (effect_words.push-ref! (&mut g.values) joined)))

(define (contract-body! [g : (&mut ContractGen)] [arity : i64] [depth : i64]) : unit
  (let
    [values g.values.len]
    [places g.places.len]
    [outer g.empty]
    ;; Parameters come first, so their joins follow the last one.
    [first g.rows.len]
    (for [i (iterator.range 0 arity)]
      (contract-row!
        g
        tli.demand-param
        i
        (contract-one-of! g (& (__tl_make-array 0 1 3 2 4 6)))
        0)
      unit)
    (set! g.empty (contract-row! g tli.demand-empty 0 0 0))
    (for [i (iterator.range 0 arity)]
      (contract-value! g (+ first (* i 5)) true))
    (for [_ (iterator.range 0 (+ 1 (contract-pick! g 7)))]
      (let
        [choice (contract-pick! g 32)]
        [x (contract-earlier! g false g.empty)]
        [y (contract-earlier! g true 0)]
        (cond
          [(< choice 7)
            (contract-value!
              g
              (contract-row! g tli.demand-name (contract-pick! g g.count) 0 0)
              false)]
          [(< choice 10)
            (contract-value!
              g
              (contract-row! g tli.demand-global (contract-pick! g g.count) 0 0)
              true)]
          [(= choice 10)
            (contract-value! g (contract-row! g tli.demand-unknown 0 0 0) false)]
          [(and (< choice 13) (< depth 2))
            (let
              [inner (contract-pick! g 3)]
              [at
                (contract-row!
                  g
                  tli.demand-lambda
                  inner
                  0
                  (contract-one-of! g (& (__tl_make-array 0 1 2 8 16 18 26))))]
              (contract-body! g inner (+ depth 1))
              (effect_words.set-ref! (&mut g.rows) (+ at 2) g.rows.len)
              (contract-value! g at false))]
          [(< choice 15)
            (contract-value! g (contract-row! g tli.demand-copy x 0 0) true)]
          [(and (< choice 18) (> y 0))
            (contract-value! g (contract-row! g tli.demand-address y 0 0) true)]
          [(and (< choice 21) (> y 0))
            (contract-row! g tli.demand-write y x 0)
            unit]
          [(< choice 23)
            (contract-row! g tli.demand-result x 0 0)
            unit]
          [else
            (let
              [args (contract-pick! g 3)]
              [mode
                (contract-one-of!
                  g
                  (& (__tl_make-array 0 0 0 0 1 1 2 3 4 8 9 12 16 20 28)))]
              [known? (> (contract-pick! g 20) 0)]
              [passed (effect_words.new)]
              (for [_ (iterator.range 0 args)]
                (effect_words.push-ref!
                  (&mut passed)
                  (contract-earlier! g false g.empty)))
              (for [i (iterator.range 0 args)]
                (contract-row!
                  g
                  tli.demand-arg
                  (effect_words.get (& passed) i 0)
                  0
                  0)
                unit)
              (contract-value!
                g
                (contract-row!
                  g
                  tli.demand-call
                  x
                  args
                  (if known?
                    (+ mode (* 32 (+ args 1)))
                    mode))
                true))])))
    (set! g.values.len values)
    (set! g.places.len places)
    (set! g.empty outer)))

(define (contract-program [seed : i64]) : (__tl_dyn-array effect_words.Vec)
  (let
    [g
      (ContractGen
        seed
        0
        (effect_words.new)
        (effect_words.new)
        (effect_words.new)
        0)]
    (for [_ (iterator.range 0 3)]
      (contract-pick! (&mut g) 2))
    (set! g.count (+ 2 (contract-pick! (&mut g) 5)))
    (let
      [programs (__tl_make-array effect_words.Vec g.count)]
      (for [d (iterator.range 0 g.count)]
        (let
          [kind (contract-pick! (&mut g) 24)]
          [arity
            (if (< kind 6)
              0
              (contract-pick! (&mut g) 3))]
          [stores
            (contract-one-of!
              (&mut g)
              (& (__tl_make-array 0 0 0 0 1 2 4 8 10 9)))]
          (set! g.rows.len 0)
          (when
            (< kind 23)
            (let
              [_
                (contract-row!
                  (&mut g)
                  (if (< kind 6)
                    tli.demand-init
                    tli.demand-body)
                  arity
                  0
                  stores)]
              (when (< kind 22) (contract-body! (&mut g) arity 0))))
          (for [i (iterator.range 0 g.rows.len)]
            (effect_words.push-ref!
              (&mut (array-ref programs d))
              (effect_words.get (& g.rows) i 0)))))
      programs)))

(define (contract-solver [seed : i64] [exact? : bool]) : tc.TcDemands
  (let
    [f (tc.tc-demand-new (contract-program seed) (__tl_make-array bool 0))]
    (set! f.exact exact?)
    (for [i (iterator.range 0 (array-length f.rows))]
      (when (> (array-ref f.rows i).len 5) (tc.tc-demand-root! (&mut f) i true)))
    (tc.tc-demand-settle! (&mut f))
    (tc.tc-demand-report! (&mut f))
    f))

;; Whether `f` rejects the program or a call in it.
(define (contract-rejects? [f : (& tc.TcDemands)]) : bool
  (for [d (iterator.range 0 (array-length f.rows))]
    (for [k (iterator.range 1 (/ (array-ref f.rows d).len 5))]
      (let
        [site (tc.tc-demand-word f d (+ (* k 5) 4))]
        (when
          (and (>= site 0) (!= (tc.tc-demand-result f (- -1 d) site 0) 0))
          (return true)))))
  (or (!= f.bad 0) (<= f.budget 0)))

;; Bits: 1 the quick answer is that nothing can fail, 2 the solver that shares
;; frames accepts, 4 the exact one does, 8 the quick answer has no effect for a
;; call of a global where the exact solver has one.
(define (contract-compare [seed : i64]) : i64
  (let
    [quick (tc.tc-demand-new (contract-program seed) (__tl_make-array bool 0))]
    [roots (effect_words.new)]
    (for [i (iterator.range 0 (array-length quick.rows))]
      (when
        (> (array-ref quick.rows i).len 5)
        (effect_words.push-ref! (&mut roots) (+ (* i 2) 1))))
    (let
      [clear? (not (tc.tc-demand-quick! (&mut quick) (& roots)))]
      [shared (contract-solver seed false)]
      [exact (contract-solver seed true)]
      [answer : i64 0]
      (when clear? (+= answer 1))
      (unless (contract-rejects? (& shared)) (+= answer 2))
      (unless (contract-rejects? (& exact)) (+= answer 4))
      (when
        clear?
        (for [d (iterator.range 0 (array-length exact.rows))]
          (for [k (iterator.range 1 (/ (array-ref exact.rows d).len 5))]
            (let
              [site (tc.tc-demand-word (& exact) d (+ (* k 5) 4))]
              (when
                (and
                  (>= site 0)
                  (>= (tc.tc-demand-result (& quick) d site -1) 8)
                  (!= (bit-and (tc.tc-demand-result (& exact) d site 0) 39) 0))
                (set! answer (bit-or answer 8)))))))
      answer)))

;; The quick answer and the solver that shares frames may only say less than the
;; exact one: what they accept, it accepts.
(test
  tli-fnflow-faster-answers-are-one-sided
  (let
    [quick : i64 0]
    [shared : i64 0]
    [rejected : i64 0]
    (for [seed (iterator.range 0 4000)]
      (let
        [answer (with-arena scratch (contract-compare seed))]
        (when
          (or (= answer 1) (= answer 2) (= answer 3) (> answer 7))
          (test.assert-i64-eq seed -1 "the exact solver rejects this seed"))
        (+= quick (bit-and answer 1))
        (+= shared (bit-and (shr answer 1) 1))
        (when (= answer 0) (+= rejected 1))))
    (test.assert-true
      (and (> quick 500) (> shared 1500) (> rejected 200))
      "the seeds reach every answer")))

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
(define (save-pass [f : (-> unit)]) : unit (save (pass f)))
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
    (extract-assert-arena-mask (& row) "pass" 0)
    (extract-assert-arena-mask (& row) "save-pass" 1)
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
(define (fire) : unit (let [run (make-runner)] (run slot.f)))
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
(define (fire) : unit (unsafe (call-ptr (ptr-cast (ptr-addr-of slot.f) : (Ptr (-> unit))))))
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
(extern (c-hook [xs : (__tl_dyn-array (-> unit))] ...) : unit (:symbol \"c_hook\"))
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
(define (consume [f : (-> unit)]) : unit
  (let [h (keep-cb f)] (ptr-cb (unsafe (ptr-cast (ptr-addr-of h) : (Ptr (-> unit)))))))
")]
    (extract-assert-arena-mask (& ptr-row) "keep-cb" 0)
    (extract-assert-arena-mask (& ptr-row) "consume" 1)
    (test.assert-true
      (> (array-length ptr-row.arena-call-types) 0)
      "ptr-cb exports arena_call_types"))
  (let
    [extern-ptr-row : tli.TliModuleRecord
      (extract-fixture-module
        "(module fixture)
(extern (raw-spawn [p : (Ptr (-> i64 i64))]) : i64 (:symbol \"raw_spawn\"))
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
      (= indirect-assumed.assumed-call-set -1)
      "resolved helper and lambda requirements stay off unrelated signatures")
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
          (& fn.module-name)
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
  [expected : (Array i64 4)]) : unit
  (let
    [fn (extract-fixture-fn row name)]
    (for [role (iterator.range 0 4)]
      (test.assert-i64-eq
        (array-ref fn.summary.call-flow role)
        (array-ref expected role)
        (string.copy name)))))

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
(defstruct Lend (run (-> arena.Arena unit)))
(define (lend [a : (& Lend)] [b : arena.Arena]) : unit (a.run b))
(extern (foreign [a : i64]) : i64 (:symbol \"foreign\"))
"))]
    [unknown : i64 tli.tli-call-flow-unknown]
    (extract-assert-call-flow (& row) "look" (array 0 0 0 0))
    (extract-assert-call-flow (& row) "take" (array 0 0 2 0))
    (extract-assert-call-flow (& row) "keep" (array 1 0 0 0))
    (extract-assert-call-flow (& row) "relay" (array 2 0 0 0))
    (extract-assert-call-flow (& row) "put" (array 0 2 0 0))
    (extract-assert-call-flow
      (& row)
      "fresh"
      (array 0 0 tli.tli-call-flow-own 0))
    (extract-assert-call-flow (& row) "call" (array 0 0 0 1))
    ;; What the stored function keeps is up to the program that reads the row,
    ;; but for one that takes a handle.
    (extract-assert-call-flow
      (& row)
      "hook"
      (array tli.tli-call-flow-values 0 (+ tli.tli-call-flow-own 3) 0))
    (extract-assert-call-flow
      (& row)
      "lend"
      (array (+ tli.tli-call-flow-own 3) 0 (+ tli.tli-call-flow-own 3) 0))
    (extract-assert-call-flow
      (& row)
      "foreign"
      (array unknown unknown unknown unknown))))

(test
  tli-fnflow-r1-regressions
  ;; Both chains must survive serialization even when unrelated calls
  ;; precede the multi-hop helper. Exercise the returned setter itself.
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
(define (install2 [g : (-> i64 unit)]) : unit (set! slot2.g g))
(define (inner) : unit (slot.f))
(define (outer) : unit (inner))
(define (fire) : unit (with-arena z (outer)))
(define (make-setter) : (-> (-> unit) unit)
  (lambda ([f : (-> unit)]) : unit (set! slot.f f)))
(define (install [g : (-> unit)]) : unit (let [put (make-setter)] (put g)))
"
        0)]
    (extract-assert-arena-mask (& f1) "install" 1)
    (extract-assert-arena-mask (& f1) "install2" 1))
  ;; Direct, multi-hop and aggregate helpers all observe the installation.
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
(define (install [g : (-> unit)]) : unit (let [put (make-setter)] (put g)))
"
        0)]
    (extract-assert-arena-mask (& f2) "install" 1))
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
(define (install [g : (-> unit)]) : unit (let [put (make-setter)] (put g)))
"
        0)]
    (extract-assert-arena-mask (& f2-multi) "install" 1))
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
(define (install [g : (-> unit)]) : unit (let [put (make-setter)] (put g)))
"
        0)]
    (extract-assert-arena-mask (& f2-slot) "install" 1))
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
      f2-safe.assumed-call-set
      -1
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
      (extract-contract-demands
        (& row)
        (& copy-row.name)
        (array-length copy-row.params))
      0
      "or-pattern scalar payload copied via string.copy stays 0")
    (test.assert-i64-eq
      (extract-contract-demands
        (& row)
        (& run-row.name)
        (array-length run-row.params))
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
    (test.assert-i64-eq
      read-cell.summary.effect-flags
      read-label.summary.effect-flags
      "reading a global makes a function no less pure")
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