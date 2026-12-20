;; mir_route_fixture.tl - prove which functions an executable build emits as
;; typed MIR, for scripts/verify-win64-seh-unwind.sh and MIR route inspection.
;;
;; Positional mode (Win64 SEH verifier):
;;   mir_route_fixture <source> <opt-level> <stdlib-root> <object> <symbol>...
;;
;; Inspect mode (Linux/Windows object emission, optional linking of that same
;; object, deterministic TSV report, and legacy-asm fallback cross-check):
;;   mir_route_fixture --inspect --target <linux-x86_64|windows-x86_64>
;;     --opt-level <0|1|2|s> --stdlib-root <dir> --source <file>
;;     --object <obj> [--link <exe>] --report <tsv>
(import build_run_core as build)
(import compiler_backend_state as be_state)
(import compiler_driver_core)
(import compiler_load as load)
(import compiler_x64_mir_object as mir_obj)
(import stdlib.byte_buf)
(import stdlib.hashmap)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.text_buf)
(import stdlib.vector)
(import (hashmap.hashmap String i64) as sym_set)
(import (vector.vector String) as cli_svec)
(import sym_i64_env)

(defstruct InspectRow
  (symbol String)
  (route String)
  (reason String)
  (cold i64)
  (frame-bytes i64)
  (mir-instrs i64)
  (code-bytes i64))

(import (vector.vector InspectRow core) as inspect_rows)

(define (mir-function? [u : (& mir_obj.MirObjectUnit)] [symbol : (& str)]) : bool
  (any? [i (iterator.range 0 u.fn-units.len)]
    (string.eq (& (array-ref u.fn-units.slots i).symbol) symbol)))

(define (sym-set-has? [set : (& sym_set.Map)] [symbol : (& str)]) : bool
  (!= (sym_set.lookup-value-or (sym_set.get-borrowed set symbol) 0) 0))

(define (unquote-view [symbol : (& s str)]) : (& s str)
  (let
    [n : i64 (string.string-length symbol)]
    (if (and
      (> n 2)
      (= (string.string-ref symbol 0) '"')
      (= (string.string-ref symbol (- n 1)) '"'))
      (string.substring-view symbol 1 (- n 2))
      symbol)))

(define (fallback-recorded? [fb-set : (& sym_set.Map)] [symbol : (& str)]) : bool
  (or (sym-set-has? fb-set symbol) (sym-set-has? fb-set (unquote-view symbol))))

(define (legacy-runtime-symbol? [sym : (& str)]) : bool
  (let
    [u (unquote-view sym)]
    (or
      (string.eq u "_tl_start")
      (string.eq u "_start")
      (string.eq u "tl_shared_object_init")
      (string.eq u "__chkstk")
      (string.is-string-prefix-at u "tl_" 0)
      (string.is-string-prefix-at u "__tl_" 0)
      (string.is-string-prefix-at u "__tl$" 0))))

(define (section-is-text? [trimmed : (& str)]) : bool
  (or
    (string.eq trimmed ".text")
    (string.is-string-prefix-at trimmed ".text " 0)
    (string.is-string-prefix-at trimmed ".text\t" 0)
    (string.is-string-prefix-at trimmed ".section .text" 0)
    (string.is-string-prefix-at trimmed ".section \".text" 0)))

(define (section-is-non-text? [trimmed : (& str)]) : bool
  (or
    (string.eq trimmed ".data")
    (string.is-string-prefix-at trimmed ".data " 0)
    (string.is-string-prefix-at trimmed ".data\t" 0)
    (string.eq trimmed ".bss")
    (string.is-string-prefix-at trimmed ".bss " 0)
    (string.is-string-prefix-at trimmed ".bss\t" 0)
    (string.eq trimmed ".rodata")
    (string.is-string-prefix-at trimmed ".rodata " 0)
    (string.is-string-prefix-at trimmed ".rodata\t" 0)
    (string.eq trimmed ".rdata")
    (string.is-string-prefix-at trimmed ".rdata " 0)
    (string.is-string-prefix-at trimmed ".rdata\t" 0)
    (and
      (string.is-string-prefix-at trimmed ".section " 0)
      (not (section-is-text? trimmed)))))

(define (crosscheck-legacy-line
  [fb-set : (& sym_set.Map)]
  [line : (& str)]
  [in-text : (&mut bool)]
  [in-macro : (&mut bool)]) : bool
  (let
    [line-len : i64 (string.string-length line)]
    [trimmed (string.trim-view line)]
    (cond
      [(string.is-string-prefix-at trimmed ".macro " 0)
        (set! (deref in-macro) true)]
      [(or
          (string.eq trimmed ".endm")
          (string.is-string-prefix-at trimmed ".endm " 0))
        (set! (deref in-macro) false)]
      [(deref in-macro) unit]
      [(section-is-text? trimmed) (set! (deref in-text) true)]
      [(section-is-non-text? trimmed) (set! (deref in-text) false)]
      [(and
          (deref in-text)
          (>= line-len 2)
          (= (string.string-ref line (- line-len 1)) ':')
          (let
            [c0 : char (string.string-ref line 0)]
            [b0 : i64 (cast c0 : i64)]
            (and
              (not (string.is-char-whitespace c0))
              (!= c0 '.')
              (!= c0 '#')
              (!= c0 '/')
              (!= c0 '\\')
              (or (< b0 48) (> b0 57)))))
        (let
          [sym (string.substring-view line 0 (- line-len 1))]
          (unless
            (or (legacy-runtime-symbol? sym) (fallback-recorded? fb-set sym))
            (io.eprint
              "mir-route-fixture: unrecorded fallback function in legacy-asm: {}\n"
              (string.copy sym))
            (return false)))]
      [else unit])
    true))

(define (crosscheck-legacy-fallbacks [u : (& mir_obj.MirObjectUnit)]) : bool
  (let
    [mir-set : sym_set.Map (sym_set.with-capacity (+ u.fn-units.len 1))]
    [fb-set : sym_set.Map
      (sym_set.with-capacity (+ (* u.fn-fallbacks.len 2) 1))]
    (for [i (iterator.range 0 u.fn-units.len)]
      (let
        [sym (& (array-ref u.fn-units.slots i).symbol)]
        (when
          (> (string.string-length sym) 0)
          (sym_set.insert-ref! (&mut mir-set) (string.copy sym) 1))))
    (for [i (iterator.range 0 u.fn-fallbacks.len)]
      (let
        [sym (& (array-ref u.fn-fallbacks.slots i).symbol)]
        [unquoted (unquote-view sym)]
        [ulen : i64 (string.string-length unquoted)]
        (when
          (sym-set-has? (& mir-set) sym)
          (io.eprint
            "mir-route-fixture: symbol recorded as both MIR and fallback: {}\n"
            (string.copy sym))
          (return false))
        (sym_set.insert-ref! (&mut fb-set) (string.copy sym) 1)
        (when
          (!= ulen (string.string-length sym))
          (sym_set.insert-ref! (&mut fb-set) (string.copy unquoted) 1))
        (when
          (and
            (> ulen 9)
            (string.is-string-prefix-at unquoted "$typelisp" (- ulen 9)))
          (sym_set.insert-ref!
            (&mut fb-set)
            (string.substring unquoted 0 (- ulen 9))
            1))))
    (let
      [asm (& u.legacy-asm)]
      [n : i64 (string.string-length asm)]
      [pos : i64 0]
      [in-text? : bool true]
      [in-macro? : bool false]
      (while (< pos n)
        (let
          [nl : i64 (string.index-of-byte asm pos (cast 10 : u8))]
          [end : i64
            (if (< nl 0)
              n
              nl)]
          [trim-end : i64
            (if (and
              (> end pos)
              (= (cast (string.string-ref asm (- end 1)) : i64) 13))
              (- end 1)
              end)]
          [line-len : i64 (- trim-end pos)]
          (when
            (> line-len 0)
            (unless
              (crosscheck-legacy-line
                (& fb-set)
                (string.substring-view asm pos line-len)
                (&mut in-text?)
                (&mut in-macro?))
              (return false)))
          (set!
            pos
            (if (< nl 0)
              n
              (+ nl 1)))))
      true)))

(define (str-cmp [a : (& str)] [b : (& str)]) : i64
  (let
    [la : i64 (string.string-length a)]
    [lb : i64 (string.string-length b)]
    [lim : i64
      (if (< la lb)
        la
        lb)]
    (for [i (iterator.range 0 lim)]
      (let
        [ca : i64 (cast (string.string-ref a i) : i64)]
        [cb : i64 (cast (string.string-ref b i) : i64)]
        (when (!= ca cb) (return (- ca cb)))))
    (- la lb)))

(define (row-greater? [rows : (& inspect_rows.Vec)] [ia : i64] [ib : i64]) : bool
  (let
    [a (& (array-ref rows.slots ia))]
    [b (& (array-ref rows.slots ib))]
    [c : i64 (str-cmp (& a.symbol) (& b.symbol))]
    (if (!= c 0)
      (> c 0)
      (> (str-cmp (& a.route) (& b.route)) 0))))

(define (sift-down!
  [rows : (& inspect_rows.Vec)]
  [order : (&mut (__tl_dyn-array i64))]
  [start : i64]
  [end : i64]) : unit
  (let
    [root : i64 start]
    (while (<= (+ (* root 2) 1) end)
      (let
        [child : i64 (+ (* root 2) 1)]
        [swap-idx : i64 root]
        (when
          (row-greater? rows (array-ref order child) (array-ref order swap-idx))
          (set! swap-idx child))
        (when
          (and
            (<= (+ child 1) end)
            (row-greater?
              rows
              (array-ref order (+ child 1))
              (array-ref order swap-idx)))
          (set! swap-idx (+ child 1)))
        (when (= swap-idx root) (return unit))
        (let
          [tmp : i64 (array-ref order root)]
          (set! (array-ref order root) (array-ref order swap-idx))
          (set! (array-ref order swap-idx) tmp)
          (set! root swap-idx))))))

(define (sort-row-order [rows : (& inspect_rows.Vec)]) : (__tl_dyn-array i64)
  (let
    [n : i64 rows.len]
    [order : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    (for [i (iterator.range 0 n)]
      (set! (array-ref order i) i))
    (when (<= n 1) (return order))
    (let
      [start : i64 (/ (- n 2) 2)]
      (while (>= start 0)
        (sift-down! rows (&mut order) start (- n 1))
        (-= start 1)))
    (let
      [end : i64 (- n 1)]
      (while (> end 0)
        (let
          [tmp : i64 (array-ref order end)]
          (set! (array-ref order end) (array-ref order 0))
          (set! (array-ref order 0) tmp)
          (-= end 1)
          (sift-down! rows (&mut order) 0 end))))
    order))

(define (parse-inspect-opt-level [value : (& str)]) : i64
  (cond
    [(string.eq value "0") 0]
    [(string.eq value "1") 1]
    [(string.eq value "2") 2]
    [(string.eq value "s") 3]
    [else -1]))

(define (render-inspect-tsv
  [u : (& mir_obj.MirObjectUnit)]
  [metrics : (& mir_obj.MirObjectCodeMetrics)]) : String
  (let
    [rows : inspect_rows.Vec (inspect_rows.new)]
    [cold-fns : i64 0]
    (for [i (iterator.range 0 u.fn-units.len)]
      (let
        [fu (& (array-ref u.fn-units.slots i))]
        [sym : String
          (if (>= fu.helper 0)
            (str_cat.str-cat ".Lmir_helper_" (string.int->string fu.helper))
            (string.copy (& fu.symbol)))]
        (when fu.cold? (+= cold-fns 1))
        (inspect_rows.push-ref!
          (&mut rows)
          (InspectRow
            sym
            "mir"
            "-"
            (if fu.cold?
              1
              0)
            (mir_obj.mir-fn-frame-bytes u fu)
            fu.instr-len
            (array-ref metrics.fn-code-bytes i)))))
    (for [i (iterator.range 0 u.fn-fallbacks.len)]
      (let
        [fb (& (array-ref u.fn-fallbacks.slots i))]
        (inspect_rows.push-ref!
          (&mut rows)
          (InspectRow
            (string.copy (& fb.symbol))
            "fallback"
            (string.copy (& fb.reason))
            0
            0
            0
            0))))
    (let
      [order : (__tl_dyn-array i64) (sort-row-order (& rows))]
      [mir-fns : i64 u.fn-units.len]
      [fallback-fns : i64 u.fn-fallbacks.len]
      [eligible-fns : i64 (+ mir-fns fallback-fns)]
      [legacy-asm-bytes : i64 (string.string-length (& u.legacy-asm))]
      [out : text_buf.TextBuf (text_buf.empty)]
      (text_buf.append!
        out
        "summary\teligible_fns\tmir_fns\tfallback_fns\tcold_fns\ttotal_code_bytes\tlegacy_asm_bytes\n")
      (text_buf.append! out "summary\t")
      (text_buf.append! out (string.int->string eligible-fns))
      (text_buf.append! out "\t")
      (text_buf.append! out (string.int->string mir-fns))
      (text_buf.append! out "\t")
      (text_buf.append! out (string.int->string fallback-fns))
      (text_buf.append! out "\t")
      (text_buf.append! out (string.int->string cold-fns))
      (text_buf.append! out "\t")
      (text_buf.append! out (string.int->string metrics.total-code-bytes))
      (text_buf.append! out "\t")
      (text_buf.append! out (string.int->string legacy-asm-bytes))
      (text_buf.append! out "\n")
      (text_buf.append!
        out
        "fn\tsymbol\troute\treason\tcold\tframe_bytes\tmir_instrs\tcode_bytes\n")
      (for [k (iterator.range 0 rows.len)]
        (let
          [r (& (array-ref rows.slots (array-ref order k)))]
          (text_buf.append! out "fn\t")
          (text_buf.append! out (string.copy (& r.symbol)))
          (text_buf.append! out "\t")
          (text_buf.append! out (string.copy (& r.route)))
          (text_buf.append! out "\t")
          (text_buf.append! out (string.copy (& r.reason)))
          (text_buf.append! out "\t")
          (text_buf.append! out (string.int->string r.cold))
          (text_buf.append! out "\t")
          (text_buf.append! out (string.int->string r.frame-bytes))
          (text_buf.append! out "\t")
          (text_buf.append! out (string.int->string r.mir-instrs))
          (text_buf.append! out "\t")
          (text_buf.append! out (string.int->string r.code-bytes))
          (text_buf.append! out "\n")))
      (text_buf.render out))))

(define (run-inspect-mode) : i64
  (let
    [argc : i64 (io.arg-count)]
    [i : i64 2]
    [target-str : String ""]
    [opt-str : String ""]
    [source : String ""]
    [object : String ""]
    [link-exe : String ""]
    [report : String ""]
    [roots : cli_svec.Vec (cli_svec.new)]
    (while (< i argc)
      (let
        [flag : String (io.arg i)]
        (when
          (>= (+ i 1) argc)
          (io.eprint "mir-route-fixture: missing value for {}\n" flag)
          (return 2))
        (let
          [val : String (io.arg (+ i 1))]
          (cond
            [(string.eq (& flag) "--target") (set! target-str val)]
            [(string.eq (& flag) "--opt-level") (set! opt-str val)]
            [(string.eq (& flag) "--stdlib-root")
              (cli_svec.push-ref! (&mut roots) val)]
            [(string.eq (& flag) "--source") (set! source val)]
            [(string.eq (& flag) "--object") (set! object val)]
            [(string.eq (& flag) "--link") (set! link-exe val)]
            [(string.eq (& flag) "--report") (set! report val)]
            [else
              (io.eprint "mir-route-fixture: unknown option {}\n" flag)
              (return 2)])
          (+= i 2))))
    (when
      (or
        (string.eq (& target-str) "")
        (string.eq (& opt-str) "")
        (= roots.len 0)
        (string.eq (& source) "")
        (string.eq (& object) "")
        (string.eq (& report) ""))
      (io.print-error
        "mir-route-fixture: --inspect requires --target --opt-level --stdlib-root --source --object --report\n")
      (return 2))
    (let
      [target : be_state.CompilerBackendTarget
        (cond
          [(string.eq (& target-str) "linux-x86_64")
            (be_state.CompilerBackendTarget.Linux)]
          [(string.eq (& target-str) "windows-x86_64")
            (be_state.CompilerBackendTarget.Windows)]
          [else
            (io.eprint "mir-route-fixture: invalid target: {}\n" target-str)
            (return 2)])]
      [level : i64 (parse-inspect-opt-level (& opt-str))]
      [links (build.source-tool-link-inputs-empty)]
      (when
        (< level 0)
        (io.eprint "mir-route-fixture: invalid opt level: {}\n" opt-str)
        (return 2))
      (match (build.source-tool-emit-assembly
        source
        target
        roots
        level
        (be_state.CompilerBackendMode.Sse2)
        (sym_i64_env.sym-i64-empty)
        (build.SourceToolLint.Disabled)
        (&mut links))
        [(Err message)
          (io.print-error (& message))
          1]
        [(Ok unit-out)
          (unless (crosscheck-legacy-fallbacks (& unit-out)) (return 1))
          (match (mir_obj.emit-obj
            (& unit-out)
            target
            (& (string.copy (& object)))
            (& object))
            [(Err message)
              (io.print-error (& message))
              (return 1)]
            [(Ok) unit])
          (when
            (> (string.string-length (& link-exe)) 0)
            (match (build.source-tool-try-remove-file-if-exists (& link-exe))
              [(OkIoUnit) unit]
              [(ErrIoUnit error)
                (io.eprint
                  "mir-route-fixture: cannot remove existing {}: {}\n"
                  (string.copy (& link-exe))
                  (io.error-message error))
                (return 1)])
            (let
              [tools
                (load.compiler-load-native-bindings
                  (compiler_driver_core.compiler-driver-target-cfg-from-backend
                    target))]
              [hydrated
                (build.source-tool-link-inputs-with-hydrated-archives links)]
              [fallback : bool false]
              [dynamic : build.SourceToolDynamicLink
                (build.SourceToolDynamicLink.Other)]
              (match (build.source-tool-link
                (& tools)
                target
                (string.copy (& object))
                (string.copy (& link-exe))
                hydrated
                false
                ""
                (&mut fallback)
                (& (build.SourceToolCancel.NoCancel))
                (&mut dynamic))
                [(Ok) unit]
                [(Err message)
                  (io.print-error (& message))
                  (return 1)])))
          (let
            [metrics : mir_obj.MirObjectCodeMetrics
              (mir_obj.mir-object-unit-code-bytes (& unit-out))]
            (unless
              metrics.valid
              (io.eprint
                "mir-route-fixture: code-byte inspection failed: {}\n"
                (string.copy (& metrics.error)))
              (return 1))
            (let
              [tsv : String (render-inspect-tsv (& unit-out) (& metrics))]
              (match (io.try-write-file
                (& report)
                (byte_buf.str-as-bytes (& tsv)))
                [(OkIoUnit) 0]
                [(ErrIoUnit error)
                  (io.eprint
                    "mir-route-fixture: cannot write report {}: {}\n"
                    (string.copy (& report))
                    (io.error-message error))
                  1])))]))))

(define (run-positional-mode) : i64
  (when
    (< (io.arg-count) 6)
    (io.print-error "mir-route-fixture: expected arguments\n")
    (return 2))
  (let
    [target (be_state.CompilerBackendTarget.Windows)]
    [roots : cli_svec.Vec (cli_svec.new)]
    [links (build.source-tool-link-inputs-empty)]
    [object : String (io.arg 4)]
    [level
      (match (string.parse-i64 (& (io.arg 2)))
        [(OkParseI64 n) n]
        [_ (io.panic "mir-route-fixture: invalid opt level")])]
    (cli_svec.push-ref! (&mut roots) (io.arg 3))
    (match (build.source-tool-emit-assembly
      (io.arg 1)
      target
      roots
      level
      (be_state.CompilerBackendMode.Sse2)
      (sym_i64_env.sym-i64-empty)
      (build.SourceToolLint.Disabled)
      (&mut links))
      [(Err message)
        (io.print-error (& message))
        1]
      [(Ok unit-out)
        (for [i (iterator.range 5 (io.arg-count))]
          (unless
            (mir-function? (& unit-out) (& (io.arg i)))
            (io.eprint "mir-route-fixture: not emitted as MIR: {}\n" (io.arg i))
            (return 1)))
        (match (mir_obj.emit-obj
          (& unit-out)
          target
          (& (string.copy (& object)))
          (& object))
          [(Err message)
            (io.print-error (& message))
            1]
          [(Ok) 0])])))

(define (main) : i64
  (if (and (>= (io.arg-count) 2) (string.eq (& (io.arg 1)) "--inspect"))
    (run-inspect-mode)
    (run-positional-mode)))