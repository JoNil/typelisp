;; compiler_backend_debug_tables.tl - Debug records, the backtrace map and the
;; abort table.
(import compiler_backend_operands as be_operand)
(import compiler_backend_state as be_state)
(import stdlib.iterator)
(import stdlib.fs)
(import compiler_ir_types)
(import compiler_builtin_ids as cbi)
(import compiler_x64_mir_debug as mir_dbg)
(import compiler_x64_mir_object as mir_obj)
(import compiler_intern as ci)
(import stdlib.string)
(import compiler_str_cat as str_cat)

(define (asm1 [prefix : (& str)] [operand : (& str)]) : String
  (str_cat.str-cat prefix operand "\n"))

;; Resolve relative ELF source paths where the source was compiled. The
;; assembly may later be assembled from an unrelated working directory.
(define (compiler-backend-elf-debug-path
  [remap : (& compiler_ir_types.CompilerDebugPathRemap)]
  [path : String]
  [cwd : (& str)]) : String
  (string.replace
    (compiler_ir_types.compiler-debug-path-remap
      remap
      (if (or
        (fs.path-absolute? (& path))
        (string.is-string-prefix-at (& path) "embedded:" 0)
        (compiler_ir_types.compiler-debug-path-remap-matches? remap (& path)))
        path
        (fs.path-join cwd (& path))))
    "\\"
    "/"))

(define (compiler-backend-dwarf-unit?
  [target : be_state.CompilerBackendTarget]
  [index : (& be_state.CompilerBackendSourceSpanIndex)]) : bool
  (and
    (be_state.compiler-backend-target-elf? target)
    (be_state.compiler-backend-state-debug-info?
      (be_state.CompilerBackendState index.backend-state.address))
    (not
      (be_state.compiler-backend-state-library-object?
        (be_state.CompilerBackendState index.backend-state.address)))
    (be_state.compiler-backend-state-unoptimized?
      (be_state.CompilerBackendState index.backend-state.address))
    (match index.debug-files
      [(Files _ _ count) (> count 0)]
      [(No) false])))

(define (compiler-backend-dwarf-scalar-encoding [name : (& str)]) : i64
  (cond
    [(or
        (string.eq name "i8")
        (string.eq name "i16")
        (string.eq name "i32")
        (string.eq name "i64"))
      5]
    [(or
        (string.eq name "u8")
        (string.eq name "u16")
        (string.eq name "u32")
        (string.eq name "u64"))
      7]
    [(or (string.eq name "f32") (string.eq name "f64")) 4]
    [(string.eq name "bool") 2]
    [(string.eq name "char") 8]
    [else 0]))

;; Exclude formals whose incoming slots can be overwritten or exposed by
;; address. Copying a scalar value out of its slot leaves the home intact.
(define (compiler-backend-dwarf-uncertain-formals!
  [blocks : (& blocks compiler_ir_types.CompilerIrBlockList)]
  [uncertain : (&mut (__tl_dyn-array bool))]) : unit
  (match blocks
    [(Array seq)
      (for [b (iterator.range 0 seq.len)]
        (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
          [(Block _ instrs)
            (for [i (iterator.range 0 instrs.len)]
              (let
                [ins : (& blocks compiler_ir_types.CompilerIrInstr)
                  (compiler_ir_types.compiler-ir-instr-seq-borrow instrs i)]
                [var : i64
                  (match ins
                    [(or (AddrOf _ src _ _) (Lend _ (Var src) _)) src]
                    [_ (compiler_ir_types.compiler-ir-instr-dst-or ins -1)])]
                (when
                  (and (>= var 0) (< var (array-length uncertain)))
                  (set! (array-ref uncertain var) true))))]))]))

;; The debug type of formal `i`: -1 for a hidden parameter, -2 without one.
(define (compiler-backend-dwarf-parameter-type
  [types : (& (__tl_dyn-array i64))]
  [i : i64]
  [name : (& str)]) : i64
  (cond
    [(< i (array-length types)) (array-ref types i)]
    [(string.is-string-prefix-at name "$" 0) -1]
    [else -2]))

;; Whether a debugger can inspect a value of debug type `type-id`.
(define (compiler-backend-dwarf-type-readable?
  [graph : (& graph compiler_ir_types.CompilerDebugTypeGraph)]
  [type-id : i64]) : bool
  (if (or (< type-id 0) (>= type-id graph.node-count))
    false
    (let
      [node : (& graph compiler_ir_types.CompilerDebugTypeNode)
        (& (array-ref graph.nodes type-id))]
      (cond
        [(= node.kind compiler_ir_types.compiler-debug-type-scalar)
          (> (compiler-backend-dwarf-scalar-encoding (& node.name)) 0)]
        [(= node.kind compiler_ir_types.compiler-debug-type-pointer)
          (and (>= node.target 0) (< node.target graph.node-count))]
        [(or
            (= node.kind compiler_ir_types.compiler-debug-type-struct)
            (= node.kind compiler_ir_types.compiler-debug-type-tuple)
            (= node.kind compiler_ir_types.compiler-debug-type-enum)
            (= node.kind compiler_ir_types.compiler-debug-type-array)
            (= node.kind compiler_ir_types.compiler-debug-type-view))
          (> node.size 0)]
        [else false]))))

;; Whether a debugger can read a formal of debug type `type-id` from its home:
;; 0 for the value itself, 1 for an address of it, -1 for neither. `group?`
;; says its value takes two words.
(define (compiler-backend-dwarf-parameter-indirect
  [graph : (& graph compiler_ir_types.CompilerDebugTypeGraph)]
  [type-id : i64]
  [group? : bool]) : i64
  (unless (compiler-backend-dwarf-type-readable? graph type-id) (return -1))
  (let
    [node : (& graph compiler_ir_types.CompilerDebugTypeNode)
      (& (array-ref graph.nodes type-id))]
    (cond
      [(or
          (= node.kind compiler_ir_types.compiler-debug-type-scalar)
          (= node.kind compiler_ir_types.compiler-debug-type-pointer))
        (if group?
          -1
          0)]
      [(= node.kind compiler_ir_types.compiler-debug-type-view)
        (if group?
          0
          1)]
      [(or
          (= node.kind compiler_ir_types.compiler-debug-type-tuple)
          (= node.kind compiler_ir_types.compiler-debug-type-array))
        (cond
          [(and (<= node.size 8) (<= node.align 8))
            (if group?
              -1
              0)]
          [(and (<= node.size 16) (<= node.align 8))
            (if group?
              0
              1)]
          [else
            (if group?
              -1
              1)])]
      [group?
        (if (and (= node.register-words 2) (> node.size 8) (<= node.size 16))
          0
          -1)]
      [(= node.register-words 1) 0]
      [(= node.register-words 0) 1]
      [else -1])))

(define (compiler-backend-record-dwarf-types!
  [debug-sink : mir_dbg.MirDebugSinkHandle]
  [graph : (& graph compiler_ir_types.CompilerDebugTypeGraph)]) : unit
  ;; Keep graph node IDs 0..N-1 stable so all forward, member, formal and local
  ;; references stay valid without remapping. Synthesized helper DIEs (index
  ;; i64, view data pointers, and per-variant payload structs) append at N..
  (let
    [n : i64 graph.node-count]
    [i64-id : i64 -1]
    [need-aux-i64? : bool false]
    [view-ptr-ids : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [enum-var-ids : (__tl_dyn-array i64)
      (__tl_make-array i64 graph.member-count)]
    [next-aux : i64 n]
    (for [i (iterator.range 0 n)]
      (set! (array-ref view-ptr-ids i) -1)
      (let
        [node : (& graph compiler_ir_types.CompilerDebugTypeNode)
          (& (array-ref graph.nodes i))]
        (when
          (and
            (< i64-id 0)
            (= node.kind compiler_ir_types.compiler-debug-type-scalar)
            (string.eq (& node.name) "i64"))
          (set! i64-id i))))
    (for [m (iterator.range 0 graph.member-count)]
      (set! (array-ref enum-var-ids m) -1))
    (for [i (iterator.range 0 n)]
      (let
        [node : (& graph compiler_ir_types.CompilerDebugTypeNode)
          (& (array-ref graph.nodes i))]
        (when
          (and
            (< i64-id 0)
            (or
              (= node.kind compiler_ir_types.compiler-debug-type-array)
              (and
                (= node.kind compiler_ir_types.compiler-debug-type-view)
                (= node.member-count 0))))
          (set! need-aux-i64? true)
          (set! i64-id next-aux)
          (+= next-aux 1))))
    (for [i (iterator.range 0 n)]
      (let
        [node : (& graph compiler_ir_types.CompilerDebugTypeNode)
          (& (array-ref graph.nodes i))]
        (when
          (and
            (= node.kind compiler_ir_types.compiler-debug-type-view)
            (= node.member-count 0)
            (>= node.target 0))
          (set! (array-ref view-ptr-ids i) next-aux)
          (+= next-aux 1))))
    (for [i (iterator.range 0 n)]
      (let
        [node : (& graph compiler_ir_types.CompilerDebugTypeNode)
          (& (array-ref graph.nodes i))]
        (when
          (= node.kind compiler_ir_types.compiler-debug-type-enum)
          (for [m
            (iterator.range
              node.first-member
              (+ node.first-member node.member-count))]
            (when
              (< (array-ref graph.members m).type 0)
              (set! (array-ref enum-var-ids m) next-aux)
              (+= next-aux 1))))))
    (for [i (iterator.range 0 n)]
      (let
        [node : (& graph compiler_ir_types.CompilerDebugTypeNode)
          (& (array-ref graph.nodes i))]
        [encoding
          (if (= node.kind compiler_ir_types.compiler-debug-type-scalar)
            (compiler-backend-dwarf-scalar-encoding (& node.name))
            0)]
        [tag : i64
          (cond
            [(> encoding 0) 0x24]
            [(or
                (= node.kind compiler_ir_types.compiler-debug-type-struct)
                (= node.kind compiler_ir_types.compiler-debug-type-tuple)
                (= node.kind compiler_ir_types.compiler-debug-type-view))
              0x13]
            [(= node.kind compiler_ir_types.compiler-debug-type-array) 0x01]
            [(= node.kind compiler_ir_types.compiler-debug-type-enum) 0x33]
            [(= node.kind compiler_ir_types.compiler-debug-type-pointer) 0x0f]
            [(= node.kind compiler_ir_types.compiler-debug-type-forward) 0]
            [else 0x3b])]
        [operand : i64
          (if (> encoding 0)
            encoding
            node.target)]
        (mir_dbg.mir-debug-sink-push-dwarf-type!
          debug-sink
          tag
          node.size
          operand
          (& node.name))
        (cond
          [(= node.kind compiler_ir_types.compiler-debug-type-struct)
            (for [m
              (iterator.range
                node.first-member
                (+ node.first-member node.member-count))]
              (let
                [member : (& graph compiler_ir_types.CompilerDebugTypeMember)
                  (& (array-ref graph.members m))]
                (mir_dbg.mir-debug-sink-push-dwarf-member!
                  debug-sink
                  member.type
                  member.offset
                  (& member.name))))]
          [(= node.kind compiler_ir_types.compiler-debug-type-tuple)
            (for [m
              (iterator.range
                node.first-member
                (+ node.first-member node.member-count))]
              (let
                [member : (& graph compiler_ir_types.CompilerDebugTypeMember)
                  (& (array-ref graph.members m))]
                [field-name : String (str_cat.str-cat "_" (& member.name))]
                (mir_dbg.mir-debug-sink-push-dwarf-member!
                  debug-sink
                  member.type
                  member.offset
                  (& field-name))))]
          [(= node.kind compiler_ir_types.compiler-debug-type-view)
            (if (> node.member-count 0)
              (for [m
                (iterator.range
                  node.first-member
                  (+ node.first-member node.member-count))]
                (let
                  [member : (& graph compiler_ir_types.CompilerDebugTypeMember)
                    (& (array-ref graph.members m))]
                  (mir_dbg.mir-debug-sink-push-dwarf-member!
                    debug-sink
                    member.type
                    member.offset
                    (& member.name))))
              (when
                (>= (array-ref view-ptr-ids i) 0)
                (mir_dbg.mir-debug-sink-push-dwarf-member!
                  debug-sink
                  (array-ref view-ptr-ids i)
                  0
                  "data")
                (mir_dbg.mir-debug-sink-push-dwarf-member!
                  debug-sink
                  i64-id
                  8
                  "len")))]
          [(= node.kind compiler_ir_types.compiler-debug-type-array)
            (mir_dbg.mir-debug-sink-push-dwarf-member!
              debug-sink
              i64-id
              node.count
              "")]
          [(= node.kind compiler_ir_types.compiler-debug-type-enum)
            (for [m
              (iterator.range
                node.first-member
                (+ node.first-member node.member-count))]
              (let
                [member : (& graph compiler_ir_types.CompilerDebugTypeMember)
                  (& (array-ref graph.members m))]
                (when
                  (< member.type 0)
                  (mir_dbg.mir-debug-sink-push-dwarf-member!
                    debug-sink
                    (array-ref enum-var-ids m)
                    member.variant
                    (& member.name)))))]
          [else unit])))
    (when
      need-aux-i64?
      (mir_dbg.mir-debug-sink-push-dwarf-type! debug-sink 0x24 8 5 "i64"))
    (for [i (iterator.range 0 n)]
      (when
        (>= (array-ref view-ptr-ids i) 0)
        (let
          [node : (& graph compiler_ir_types.CompilerDebugTypeNode)
            (& (array-ref graph.nodes i))]
          (mir_dbg.mir-debug-sink-push-dwarf-type!
            debug-sink
            0x0f
            8
            node.target
            ""))))
    (for [i (iterator.range 0 n)]
      (let
        [node : (& graph compiler_ir_types.CompilerDebugTypeNode)
          (& (array-ref graph.nodes i))]
        (when
          (= node.kind compiler_ir_types.compiler-debug-type-enum)
          (let
            [end : i64 (+ node.first-member node.member-count)]
            (for [m (iterator.range node.first-member end)]
              (let
                [header : (& graph compiler_ir_types.CompilerDebugTypeMember)
                  (& (array-ref graph.members m))]
                (when
                  (< header.type 0)
                  (let
                    [vname : String
                      (str_cat.str-cat (& node.name) "::" (& header.name))]
                    (mir_dbg.mir-debug-sink-push-dwarf-type!
                      debug-sink
                      0x13
                      node.size
                      0
                      (& vname))
                    (let
                      [p : i64 (+ m 1)]
                      (while (and
                        (< p end)
                        (>= (array-ref graph.members p).type 0)
                        (= (array-ref graph.members p).variant header.variant))
                        (let
                          [payload : (&
                            graph
                            compiler_ir_types.CompilerDebugTypeMember)
                            (& (array-ref graph.members p))]
                          [fname : String
                            (str_cat.str-cat "_" (& payload.name))]
                          (mir_dbg.mir-debug-sink-push-dwarf-member!
                            debug-sink
                            payload.type
                            payload.offset
                            (& fname)))
                        (+= p 1)))))))))))))

(define (compiler-backend-record-dwarf-unit!
  [target : be_state.CompilerBackendTarget]
  [index : (& be_state.CompilerBackendSourceSpanIndex)]
  [spans : (& compiler_ir_types.CompilerSourceSpans)]) : unit
  (when
    (compiler-backend-dwarf-unit? target index)
    (let
      [backend-state : be_state.CompilerBackendState
        (be_state.CompilerBackendState index.backend-state.address)]
      [sink-addr : i64
        (be_state.compiler-backend-state-mir-data-sink-address backend-state)]
      (when
        (!= sink-addr 0)
        (let
          [debug-sink : mir_dbg.MirDebugSinkHandle
            (mir_obj.mir-data-sink-debug
              (mir_obj.mir-data-sink-from-address sink-addr))]
          [main-file
            (match (compiler_ir_types.compiler-source-spans-lookup-location
              spans
              (compiler_ir_types.compiler-ir-symbol-typed-id
                cbi.compiler-builtin-id-fix-main))
              [(Some (compiler_ir_types.CompilerSourceLocation path-id _))
                (be_state.compiler-backend-debug-file-number index path-id)]
              [(No) 0])]
          (mir_dbg.mir-debug-sink-set-dwarf-primary-file!
            debug-sink
            (if (> main-file 0)
              main-file
              1))
          (match (be_state.compiler-backend-state-debug-types backend-state)
            [(Graph graph)
              (compiler-backend-record-dwarf-types! debug-sink (& graph))]
            [(None) unit]))))))

(define (compiler-backend-record-debug-files!
  [debug-sink : mir_dbg.MirDebugSinkHandle]
  [target : be_state.CompilerBackendTarget]
  [index : (& be_state.CompilerBackendSourceSpanIndex)]) : unit
  (let
    [backend-state : be_state.CompilerBackendState
      (be_state.CompilerBackendState index.backend-state.address)]
    (match (& index.debug-files)
      [(No) unit]
      [(Files _ paths count)
        (let
          [backend (be_state.compiler-backend-state-data backend-state)]
          [elf? (be_state.compiler-backend-target-elf? target)]
          [cwd : String
            (if elf?
              (fs.current-dir)
              "")]
          (for [path-index (iterator.range 0 count)]
            (let
              [path-id : i64 (array-ref paths path-index)]
              [source-path
                (ci.intern-compat-state-str
                  (be_state.compiler-backend-state-intern backend-state)
                  path-id)]
              [path : String
                (if elf?
                  (compiler-backend-elf-debug-path
                    (& backend.debug-path-remap)
                    source-path
                    (& cwd))
                  (compiler_ir_types.compiler-debug-path-remap
                    (& backend.debug-path-remap)
                    source-path))]
              (mir_dbg.mir-debug-sink-push-file! debug-sink (& path)))))])))

(define (compiler-backend-record-cv-function-ids!
  [debug-sink : mir_dbg.MirDebugSinkHandle]
  [functions : (& funcs compiler_ir_types.CompilerIrFunctionSeq)]
  [program-index : be_state.CompilerBackendProgramIndex]) : unit
  (for [index (iterator.range 0 functions.len)]
    (match (& (array-ref functions.slots index))
      [(Function name _ _ _ _ _ _)
        (match (be_operand.compiler-backend-index-function-slot
          program-index
          name)
          [(LookupFound function-id)
            (mir_dbg.mir-debug-sink-push-cv-function-id! debug-sink function-id)]
          [(LookupMissing) unit])])))

(define (compiler-backend-record-debug-prefix!
  [target : be_state.CompilerBackendTarget]
  [functions : (& compiler_ir_types.CompilerIrFunctionSeq)]
  [program-index : be_state.CompilerBackendProgramIndex]
  [span-index : (& be_state.CompilerBackendSourceSpanIndex)]
  [backtrace? : bool]) : unit
  (when
    (be_state.compiler-backend-state-debug-info? program-index.backend-state)
    (let
      [sink-addr : i64
        (be_state.compiler-backend-state-mir-data-sink-address
          program-index.backend-state)]
      (when
        (!= sink-addr 0)
        (let
          [debug-sink : mir_dbg.MirDebugSinkHandle
            (mir_obj.mir-data-sink-debug
              (mir_obj.mir-data-sink-from-address sink-addr))]
          (mir_dbg.mir-debug-sink-set-backtrace-map! debug-sink backtrace?)
          (when
            (be_state.compiler-backend-target-coff? target)
            (mir_dbg.mir-debug-sink-set-cv-stringtable! debug-sink)
            (mir_dbg.mir-debug-sink-set-cv-checksums! debug-sink))
          (compiler-backend-record-debug-files! debug-sink target span-index)
          (when
            (be_state.compiler-backend-target-coff? target)
            (compiler-backend-record-cv-function-ids!
              debug-sink
              functions
              program-index)))))))

;; Allocation-free fatal backtraces use a deliberately small, target-neutral
;; map instead of teaching the runtime to parse DWARF, CodeView, or PDB files.
;; One fixed eight-word row names a final text range and its source function.
;; The source strings live in a separate read-only section, so the row section
;; remains densely indexable and corruption checks can reject a non-multiple of
;; 64 bytes before reading it. Non-debug builds emit neither rows nor accessors:
;; compiler-driver installs `compiler-backtrace` together with debug-info.
(define (compiler-backend-backtrace-map-section
  [target : be_state.CompilerBackendTarget]
  [function-section : (& function-section str)]
  [shared-object : bool]) : String
  (cond
    [(be_state.compiler-backend-target-coff? target)
      (if (string.eq function-section "")
        "    .section .rdata$TLBTM,\"dr\"\n"
        (asm1 "    .section .rdata$TLBTM,\"dr\",associative," function-section))]
    [shared-object
      "    .section .data.rel.ro.typelisp_backtrace,\"aw\",@progbits\n"]
    [else
      (let
        [text : String ".text"]
        (asm1
          "    .section tl_backtrace_map_data,\"ao\",@progbits,"
          (if (string.eq function-section "")
            (& text)
            function-section)))]))

;; The `.tl_abort_row` macro of printed assembly: the text form of the row that
;; `mir-emit-abort-row!` writes into an object. A row is 8 bytes: the return
;; address, relative to its field, then `line << 12 | column`. A path header
;; `1, path - .` sets the path of the rows after it (a row's return address is in
;; another section, so it is never 1).
;; Each path's rows get their own section that starts with its header, so a
;; header is paid once per path, not per row. The path's NUL-terminated bytes
;; are defined by the first row naming it; on ELF they sit in a mergeable
;; string section, so the linker keeps one copy of each path across objects.
;; Every row of the image lands in one table that a single lookup scans, so no
;; object keeps a table of its own. A library object gives every function its
;; own section, and each row follows its function: an ELF SHF_LINK_ORDER
;; section, or a COFF associative COMDAT, is kept exactly when the function is.
;; An executable object keeps its functions in one section, so its rows follow
;; that section. A shared object is one closed object whose rows all share one
;; section, so its lookup scans that section alone (LOCAL-TABLE?): `ld -shared`
;; would put linker-defined `__start_`/`__stop_` symbols in the dynamic symbol
;; table. There, and in a COFF function's single associative section (which
;; bounds the object's section count), a function's first row in the text
;; heads its rows. Cold-stub placement reorders them, so a row of another path
;; is a self-contained `2, path - ., pc - ., location` instead.
(define (compiler-backend-abort-table-prefix
  [target : be_state.CompilerBackendTarget]
  [library? : bool]
  [local-table? : bool]) : String
  (let
    [windows? : bool (be_state.compiler-backend-target-coff? target)]
    [row-headers? : bool (or local-table? (and windows? library?))]
    ;; An ELF path section links to a label of its own in the function's
    ;; section (or `.text`), which keeps it apart from other paths' sections.
    [key : String
      (if library?
        "\\path\\fn"
        "\\path")]
    (str_cat.str-cat
      "    .macro .tl_abort_row fn, pc, path, text, location, kind\n    .ifndef \\path\n"
      (if windows?
        "    .pushsection .rdata,\"dr\"\n"
        "    .pushsection .rodata.str1.1,\"aMS\",@progbits,1\n")
      "\\path:\n    .asciz \"\\text\"\n    .popsection\n    .endif\n"
      (cond
        [(and windows? library?)
          "    .pushsection .rdata$TLAS,\"dr\",associative,\\fn\n"]
        [windows? "    .pushsection .rdata$TLAS\\path,\"dr\"\n"]
        [local-table?
          "    .pushsection tl_abort_sites,\"ao\",@progbits,.text\n"]
        [else
          (str_cat.str-cat
            "    .ifndef .L_tl_abort_key"
            key
            (if library?
              "\n"
              "\n    .pushsection .text\n")
            ".L_tl_abort_key"
            key
            (if library?
              ":\n    .endif\n"
              ":\n    .popsection\n    .endif\n")
            "    .pushsection tl_abort_sites,\"ao\",@progbits,.L_tl_abort_key"
            key
            "\n")])
      "    .balign 4\n    .ifndef .L_tl_abort_table\n.L_tl_abort_table:\n    .endif\n"
      (if row-headers?
        "    .ifndef .L_tl_abort_head\\fn\n.L_tl_abort_head\\fn:\n    .long 1, \\path - .\n    .set .L_tl_abort_is\\path\\fn, 1\n    .endif\n    .ifdef .L_tl_abort_is\\path\\fn\n    .long \\pc - ., \\location\n    .set .L_tl_abort_row\\pc, 1\n    .endif\n    .ifndef .L_tl_abort_row\\pc\n    .long 2, \\path - ., \\pc - ., \\location\n    .endif\n"
        (str_cat.str-cat
          "    .ifndef .L_tl_abort_head"
          key
          "\n.L_tl_abort_head"
          key
          ":\n    .long 1, \\path - .\n    .endif\n    .long \\pc - ., \\location\n"))
      "    .popsection\n    .endm\n")))

;; The 20-bit line and 12-bit column of an abort row. A coordinate past its
;; field saturates instead of wrapping into the other one.
(define (compiler-backend-abort-row-location [line : i64] [column : i64]) : i64
  (let
    [line-max : i64 1048575]
    [column-max : i64 4095]
    (bit-or
      (shl (cond [(< line 0) 0] [(> line line-max) line-max] [else line]) 12)
      (cond [(< column 0) 0] [(> column column-max) column-max] [else column]))))

;; The private labels enclose complete branch fragments. The assembler drops
;; this block before relaxing the lookup unless it commits packed rows.
;; The descriptor temporarily holds path, PC, packed location + remaining
;; count, and the continuation. Save SysV's fourth (shift flag) argument in
;; the unused first argument register while %cl supplies the SLEB shift.
(define (compiler-backend-abort-delta-reader [windows? : bool] [site : (& str)]) : String
  (let
    [base
      (if windows?
        "32(%rsp)"
        "(%rsp)")]
    [pc
      (if windows?
        "40(%rsp)"
        "8(%rsp)")]
    [loc
      (if windows?
        "48(%rsp)"
        "16(%rsp)")]
    [left
      (if windows?
        "52(%rsp)"
        "20(%rsp)")]
    [saved
      (if windows?
        "56(%rsp)"
        "24(%rsp)")]
    [restore
      (str_cat.str-cat
        (if windows?
          ""
          "    movq %rdi, %rcx\n")
        "    movq "
        saved
        ", %r11\n")]
    ;; Negating the bit count gives the left shift modulo 64 that brings
    ;; the terminal sign bit to bit 63. Both deltas fit in five groups.
    [delta
      "    xorl %eax, %eax\n    xorl %ecx, %ecx\n9:\n    movzbq (%r10), %r11\n    incq %r10\n    andl $127, %r11d\n    shlq %cl, %r11\n    orq %r11, %rax\n    addl $7, %ecx\n    cmpb $0, -1(%r10)\n    js 9b\n    negl %ecx\n    shlq %cl, %rax\n    sarq %cl, %rax\n"]
    (str_cat.str-cat
      ".L_tl_abort_delta_v1:\n    cmpq $3, "
      site
      "\n    jne .L_tl_abort_delta_end\n"
      (if windows?
        ""
        "    movq %rcx, %rdi\n")
      "    movq %r11, "
      saved
      "\n    movslq (%r10), %rax\n    addq %r10, %rax\n    movq %rax, "
      base
      "\n    movslq 4(%r10), %rax\n    leaq 4(%r10,%rax), %rax\n    movq %rax, "
      pc
      "\n    movq 8(%r10), %rax\n    movq %rax, "
      loc
      "\n    addq $16, %r10\n.L_tl_abort_match:\n    movq 8(%rbp), %rax\n    cmpq %rax, "
      pc
      "\n    je .L_tl_abort_hit\n    subl $1, "
      left
      "\n    jb .L_tl_abort_next\n"
      delta
      "    addq %rax, "
      pc
      "\n"
      delta
      "    addl %eax, "
      loc
      "\n    jmp .L_tl_abort_match\n.L_tl_abort_next:\n"
      restore
      "    addq $3, %r10\n    andq $-4, %r10\n    jmp 2b\n.L_tl_abort_hit:\n"
      restore
      "    leaq "
      base
      ", "
      site
      "\n    movl 16("
      site
      "), %eax\n    andl $127, %eax\n    movq %rax, 24("
      site
      ")\n    movl 16("
      site
      "), %eax\n    shrl $7, %eax\n    movq %rax, 16("
      site
      ")\n    jmp .L_tl_abort_length\n.L_tl_abort_delta_end:\n")))

;; The runtime handler of an abort kind bit.
(define (compiler-backend-abort-handler [kind : i64]) : String
  (cond
    [(= kind 1) "tl_oob_abort_at"]
    [(= kind 2) "tl_div_abort_at"]
    [(= kind 4) "tl_shift_abort_at"]
    [else "tl_panic_at"]))

;; One bound label of a table. A shared object's own
;; bounds also take the names that `ld` gives an executable's.
(define (compiler-backend-emit-bound!
  [sink : mir_obj.MirDataSinkHandle]
  [section : (& mir_obj.MirSectionSpec)]
  [tier : i64]
  [alignment : i64]
  [linker-name : (& str)]
  [name : (& str)]) : unit
  (let
    [start : i64 (mir_obj.mir-data-sink-begin-unit sink)]
    (when (> alignment 1) (mir_obj.mir-data-sink-push-align! sink alignment))
    (unless
      (string.eq linker-name "")
      (mir_obj.mir-data-sink-push-hidden! sink linker-name)
      (mir_obj.mir-data-sink-push-label! sink linker-name))
    (unless (string.eq name "") (mir_obj.mir-data-sink-push-label! sink name))
    (mir_obj.mir-data-sink-end-unit! sink section tier start)))

;; The bounds of the abort rows of a whole image. COFF orders contributions by
;; their $ suffix, so deduplicated COMDATs around the `.rdata$TLAS` rows mark
;; them. ELF linkers define theirs, which no image exports. A shared object's
;; are its own (LOCAL-TABLE?), the end one behind every row.
(define (compiler-backend-emit-abort-bounds!
  [sink : mir_obj.MirDataSinkHandle]
  [target : be_state.CompilerBackendTarget]
  [local-table? : bool]) : unit
  (cond
    [local-table?
      (let
        [rows : mir_obj.MirSectionSpec (Named "tl_abort_sites" 1 130 ".text")]
        (compiler-backend-emit-bound! sink (& rows) -1 4 "" ".L_tl_abort_table")
        (compiler-backend-emit-bound!
          sink
          (& rows)
          0
          1
          ""
          ".L_tl_abort_table_end"))]
    [(be_state.compiler-backend-target-coff? target)
      (for [i (iterator.range 0 2)]
        (let
          [name : String
            (if (= i 0)
              "tl_abort_rows_begin"
              "tl_abort_rows_end")]
          [section : String
            (if (= i 0)
              ".rdata$TLAR"
              ".rdata$TLAZ")]
          [start : i64 (mir_obj.mir-data-sink-begin-unit sink)]
          (mir_obj.mir-data-sink-push-global! sink (& name))
          (mir_obj.mir-data-sink-push-align! sink 4)
          (mir_obj.mir-data-sink-push-label! sink (& name))
          (mir_obj.mir-data-sink-push-word-const! sink 0 4)
          (mir_obj.mir-data-sink-end-unit!
            sink
            (& (mir_obj.MirSectionSpec.Named section 1 0 name))
            -1
            start)))]
    [else
      (let
        [start : i64 (mir_obj.mir-data-sink-begin-unit sink)]
        (mir_obj.mir-data-sink-push-hidden! sink "__start_tl_abort_sites")
        (mir_obj.mir-data-sink-push-hidden! sink "__stop_tl_abort_sites")
        (mir_obj.mir-data-sink-end-unit!
          sink
          (& (mir_obj.MirSectionSpec.NoSection))
          -1
          start))]))

;; Each object with abort rows defines the entry stub of every kind it
;; used and the lookup, all as deduplicated COMDATs: one copy of each reaches
;; the image, and none roots anything a surviving abort call does not (an
;; object's own five-byte jump to each used stub keeps only that stub). On ELF
;; each kind's jump has its own section, so a live jump to one kind keeps no
;; other kind's stub and handler. lld-link drops only COMDATs, and a COMDAT jump
;; could be discarded with another object's copy of its leader, so a COFF jump
;; stays in `.text`. A stub
;; passes its handler continuation in %r11; the lookup finds the row of the
;; return address and calls it with the four-word descriptor the runtime
;; readers expect. Only volatile scratch registers are touched before the
;; call. The frame pointer describes both incoming stack alignments (a SysV
;; abort-only leaf can call from its red zone), and Win64 gets its own outgoing
;; shadow space. A linker may pad between COFF contributions with zeros; a
;; real row's return-address field is never zero, so the scan steps over them.
;; KINDS marks the handlers of the object's rows.
(define (compiler-backend-abort-table-trailer
  [target : be_state.CompilerBackendTarget]
  [local-table? : bool]
  [kinds : i64]
  [debug? : bool]
  [backtrace? : bool]
  [compact? : bool]) : String
  (when (= kinds 0) (return ""))
  (let
    [windows? : bool (be_state.compiler-backend-target-coff? target)]
    [site-reg : String
      (if windows?
        "%rcx"
        "%rdi")]
    [descriptor : String
      (if windows?
        "32"
        "0")]
    [table-begin : String
      (cond
        [windows? "tl_abort_rows_begin"]
        [local-table? ".L_tl_abort_table"]
        [else "__start_tl_abort_sites"])]
    [table-end : String
      (cond
        [windows? "tl_abort_rows_end"]
        [local-table? ".L_tl_abort_table_end"]
        [else "__stop_tl_abort_sites"])]
    [stubs : String ""]
    (for [bit (iterator.range 0 4)]
      (when
        (!= (bit-and kinds (shl 1 bit)) 0)
        (let
          [kind : String (compiler-backend-abort-handler (shl 1 bit))]
          ;; An assembler resolves an alias of a symbol defined in the same
          ;; object to its section, which may be a discarded duplicate. The
          ;; object's own jump names the stub's symbol instead.
          (set!
            stubs
            (str_cat.str-cat
              stubs
              (if windows?
                "    .section .text\n"
                (str_cat.str-cat
                  "    .section .text..L_tl_abort_"
                  kind
                  ",\"ax\",@progbits\n"))
              ".L_tl_abort_"
              kind
              ":\n    jmp tl_site_"
              kind
              (if windows?
                "\n    .section .text,\"xr\",discard,tl_site_"
                (str_cat.str-cat
                  "\n    .section .text.tl_site_"
                  kind
                  ",\"axG\",@progbits,tl_site_"))
              kind
              (if windows?
                ""
                (str_cat.str-cat ",comdat\n    .hidden tl_site_" kind))
              "\n    .globl tl_site_"
              kind
              "\ntl_site_"
              kind
              ":\n    leaq 1f(%rip), %r11\n    jmp tl_abort_lookup\n1:\n    jmp "
              kind
              "\n")))))
    (str_cat.str-cat
      stubs
      (if windows?
        (str_cat.str-cat
          "    .section .text,\"xr\",discard,tl_abort_lookup\n    .globl tl_abort_lookup\n"
          "    .seh_proc tl_abort_lookup\ntl_abort_lookup:\n    pushq %rbp\n    .seh_pushreg %rbp\n    subq $64, %rsp\n    .seh_stackalloc 64\n    leaq 64(%rsp), %rbp\n    .seh_setframe %rbp, 64\n    .seh_endprologue\n    andq $-16, %rsp\n")
        (str_cat.str-cat
          "    .section .text.tl_abort_lookup,\"axG\",@progbits,tl_abort_lookup,comdat\n    .globl tl_abort_lookup\n    .hidden tl_abort_lookup\n"
          (if debug?
            "tl_abort_lookup:\n    .cfi_startproc\n    pushq %rbp\n    .cfi_def_cfa_offset 16\n    .cfi_offset %rbp, -16\n    movq %rsp, %rbp\n    .cfi_def_cfa_register %rbp\n    andq $-16, %rsp\n    subq $32, %rsp\n"
            "tl_abort_lookup:\n    pushq %rbp\n    movq %rsp, %rbp\n    andq $-16, %rsp\n    subq $32, %rsp\n")))
      "    leaq "
      table-begin
      "(%rip), %r10\n    movq 8(%rbp), %rax\n2:\n    leaq "
      table-end
      "(%rip), "
      site-reg
      "\n    cmpq "
      site-reg
      ", %r10\n    jae 3f\n    movslq (%r10), "
      site-reg
      "\n    addq $4, %r10\n    cmpq $1, "
      site-reg
      ;; Zero is padding, 1 a path header (its path is saved in the
      ;; descriptor's first word) and 2 a row with its own path.
      "\n    jb 2b\n    je 5f\n    cmpq $2, "
      site-reg
      "\n    je 8f\n"
      (if compact?
        (compiler-backend-abort-delta-reader windows? (& site-reg))
        "")
      "    leaq -4(%r10,"
      site-reg
      "), "
      site-reg
      "\n    addq $4, %r10\n    cmpq %rax, "
      site-reg
      "\n    jne 2b\n4:\n    leaq "
      descriptor
      "(%rsp), "
      site-reg
      "\n    movl -4(%r10), %eax\n    shrl $12, %eax\n    movq %rax, 16("
      site-reg
      ")\n    movl -4(%r10), %eax\n    andl $4095, %eax\n    movq %rax, 24("
      site-reg
      ")\n"
      (if compact?
        ".L_tl_abort_length:\n"
        "")
      "    movq ("
      site-reg
      ;; The path's byte length, counted up to its NUL.
      "), %rax\n    movq %rax, %r10\n6:\n    cmpb $0, (%r10)\n    je 7f\n    incq %r10\n    jmp 6b\n7:\n    subq %rax, %r10\n    movq %r10, 8("
      site-reg
      ")\n    call *%r11\n    ud2\n8:\n    movslq 4(%r10), "
      site-reg
      "\n    leaq 4(%r10,"
      site-reg
      "), "
      site-reg
      "\n    addq $12, %r10\n    cmpq %rax, "
      site-reg
      "\n    jne 2b\n    movslq -12(%r10), %rax\n    leaq -12(%r10,%rax), %rax\n    movq %rax, "
      descriptor
      "(%rsp)\n    jmp 4b\n5:\n    movslq (%r10), "
      site-reg
      "\n    addq %r10, "
      site-reg
      "\n    movq "
      site-reg
      ", "
      descriptor
      "(%rsp)\n    addq $4, %r10\n    jmp 2b\n3:\n    ud2\n"
      (cond
        [(not backtrace?) ""]
        [windows? "    .globl tl_abort_lookup_end\ntl_abort_lookup_end:\n"]
        [else
          "    .globl tl_abort_lookup_end\n    .hidden tl_abort_lookup_end\ntl_abort_lookup_end:\n"])
      (cond
        [windows? "    .seh_endproc\n"]
        [debug? "    .cfi_endproc\n"]
        [else ""])
      (if backtrace?
        (str_cat.str-cat
          (compiler-backend-backtrace-map-section
            target
            "tl_abort_lookup"
            local-table?)
          "    .balign 8\n    .quad tl_abort_lookup\n    .quad tl_abort_lookup_end\n"
          "    .quad tl_backtrace_string_data_begin\n    .quad 0\n"
          "    .quad tl_backtrace_string_data_begin\n    .quad 0\n"
          ;; An empty name and line -1 mark the abort lookup frame, which
          ;; must not consume a slot in the runtime's backtrace frame budget.
          "    .quad -1\n    .quad 0\n")
        "")
      "    .text\n")))

;; The labels around the backtrace map and its strings.
;; COFF orders contributions by their $ suffix across objects and archives.
;; The base subsection names mark the start of each table, before M rows
;; and strings and Z end labels.
;; ELF linkers define the bounds for executable links. A shared object has its
;; own table and defines hidden bounds for it in the same assembly file, the
;; end ones behind every row.
(define (compiler-backend-emit-backtrace-bounds!
  [sink : mir_obj.MirDataSinkHandle]
  [target : be_state.CompilerBackendTarget]
  [library-object : bool]
  [shared-object : bool]) : unit
  (let
    [coff? : bool (be_state.compiler-backend-target-coff? target)]
    [image? : bool (and coff? (not library-object))]
    [strings : mir_obj.MirSectionSpec
      (cond
        [image? (Named ".rdata$TLBS" 1 0 "")]
        [coff? (Named ".rdata$TLBSM" 1 0 "")]
        [else (Named "tl_backtrace_string_data" 1 2 "")])]
    [map : mir_obj.MirSectionSpec
      (cond
        [image? (Named ".rdata$TLBT" 1 0 "")]
        [coff? (Named ".rdata$TLBTM" 1 0 "")]
        [shared-object (Named ".data.rel.ro.typelisp_backtrace" 1 3 "")]
        [else (Named "tl_backtrace_map_data" 1 130 ".text")])]
    (compiler-backend-emit-bound!
      sink
      (& strings)
      -1
      1
      (if shared-object
        "__start_tl_backtrace_string_data"
        "")
      "tl_backtrace_string_data_begin")
    (compiler-backend-emit-bound!
      sink
      (& map)
      -1
      8
      (if shared-object
        "__start_tl_backtrace_map_data"
        "")
      "tl_backtrace_map_data_begin")
    (cond
      [image?
        (compiler-backend-emit-bound!
          sink
          (& (mir_obj.MirSectionSpec.Named ".rdata$TLBTZ" 1 0 ""))
          0
          8
          ""
          "tl_backtrace_map_data_end")
        (compiler-backend-emit-bound!
          sink
          (& (mir_obj.MirSectionSpec.Named ".rdata$TLBSZ" 1 0 ""))
          0
          1
          ""
          "tl_backtrace_string_data_end")]
      [shared-object
        (compiler-backend-emit-bound!
          sink
          (& map)
          0
          1
          "__stop_tl_backtrace_map_data"
          "")
        (compiler-backend-emit-bound!
          sink
          (& strings)
          0
          1
          "__stop_tl_backtrace_string_data"
          "")]
      [else unit])))