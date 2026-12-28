;; compiler_backend_debug_tables.tl - Debug records, the backtrace map and the abort table.
(import compiler_backend_operands as be_operand)
(import compiler_backend_program_facts as be_facts)
(import compiler_backend_state as be_state)
(import stdlib.arena)
(import stdlib.iterator)
(import stdlib.io)
(import stdlib.fs)
(import compiler_ir_types)
(import compiler_ast_types)
(import compiler_builtin_ids as cbi)
(import compiler_abi)
(import compiler_liveness)
(import stdlib.text_buf)
(import compiler_x64_mir_debug as mir_dbg)
(import compiler_x64_mir_object as mir_obj)
(import compiler_intern as ci)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as backend_string_i64_map)

;; Block labels are interned ids, so their maps are integer-keyed.
(import stdlib.string)
(import compiler_str_cat as str_cat)
(import stdlib.option)
(import (option.option i64) as option_i64)
(import compiler_owned_view as owned_view)

(define (asm1 [prefix : (& str)] [operand : (& str)]) : String
  (str_cat.str-cat prefix operand "\n"))

(define (asm2-op [op : (& str)] [src : (& str)] [dst : (& str)]) : String
  (str_cat.str-cat (str_cat.str-cat "    " op " ") src ", " dst "\n"))

(define (compiler-backend-function-readable-symbol
  [index : be_state.CompilerBackendProgramIndex]
  [name : i64]) : String
  (let
    [name-text : String
      (be_state.compiler-backend-symbol-text-index index name)]
    (if (and
      (not
        (be_state.compiler-backend-state-library-object? index.backend-state))
      (be_operand.compiler-backend-compact-function-symbol? name-text)
      (not (be_operand.compiler-backend-index-extern-provided? index name)))
      (be_state.compiler-backend-user-symbol-uncached
        (be_operand.compiler-backend-symbol-leaf name-text))
      "")))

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
                    [(or (AddrOf _ src _) (Lend _ (Var src) _)) src]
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

;; Whether a debugger can read a formal of debug type `type-id` from its home:
;; 0 for the value itself, 1 for an address of it, -1 for neither. `group?`
;; says its value takes two words.
(define (compiler-backend-dwarf-parameter-indirect
  [graph : (& graph compiler_ir_types.CompilerDebugTypeGraph)]
  [type-id : i64]
  [group? : bool]) : i64
  (let
    [node : (& graph compiler_ir_types.CompilerDebugTypeNode)
      (& (array-ref graph.nodes type-id))]
    [struct? (= node.kind compiler_ir_types.compiler-debug-type-struct)]
    [scalar?
      (and
        (= node.kind compiler_ir_types.compiler-debug-type-scalar)
        (> (compiler-backend-dwarf-scalar-encoding (& node.name)) 0))]
    [pointer?
      (and
        (= node.kind compiler_ir_types.compiler-debug-type-pointer)
        (let
          [target (& (array-ref graph.nodes node.target))]
          (=
            (if (= target.kind compiler_ir_types.compiler-debug-type-forward)
              (__tl-project-field (array-ref graph.nodes target.target) kind)
              target.kind)
            compiler_ir_types.compiler-debug-type-struct)))]
    (cond
      [(not (or scalar? pointer? (and struct? (> node.size 0)))) -1]
      [(!= group? (and struct? (= node.register-words 2))) -1]
      [(and struct? (= node.register-words 0)) 1]
      [else 0])))

(define (compiler-backend-record-dwarf-types!
  [debug-sink : mir_dbg.MirDebugSinkHandle]
  [graph : (& graph compiler_ir_types.CompilerDebugTypeGraph)]) : unit
  (for [i (iterator.range 0 graph.node-count)]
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
          [(= node.kind compiler_ir_types.compiler-debug-type-struct) 0x13]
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
      (when
        (= tag 0x13)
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
              (& member.name))))))))

(define (compiler-backend-dwarf-unit-directive
  [target : be_state.CompilerBackendTarget]
  [index : (& be_state.CompilerBackendSourceSpanIndex)]
  [spans : (& compiler_ir_types.CompilerSourceSpans)]) : String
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
            [(None) unit])
          (return "")))))
  "")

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

(define (compiler-backend-debug-prefix
  [target : be_state.CompilerBackendTarget]
  [functions : (& compiler_ir_types.CompilerIrFunctionSeq)]
  [program-index : be_state.CompilerBackendProgramIndex]
  [span-index : (& be_state.CompilerBackendSourceSpanIndex)]) : String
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
          (when
            (be_state.compiler-backend-target-coff? target)
            (mir_dbg.mir-debug-sink-set-cv-stringtable! debug-sink))
          (compiler-backend-record-debug-files! debug-sink target span-index)
          (when
            (be_state.compiler-backend-target-coff? target)
            (compiler-backend-record-cv-function-ids!
              debug-sink
              functions
              program-index))
          (return "")))))
  "")

(define (compiler-backend-debug-trailer
  [target : be_state.CompilerBackendTarget]
  [debug? : bool]
  [backend-state : be_state.CompilerBackendState]) : String
  (when
    (and debug? (be_state.compiler-backend-target-coff? target))
    (let
      [sink-addr : i64
        (be_state.compiler-backend-state-mir-data-sink-address backend-state)]
      (when
        (!= sink-addr 0)
        (mir_dbg.mir-debug-sink-set-cv-checksums!
          (mir_obj.mir-data-sink-debug
            (mir_obj.mir-data-sink-from-address sink-addr)))
        (return ""))))
  (if (not debug?)
    ""
    (if (be_state.compiler-backend-target-coff? target)
      "    .section .debug$S,\"dr\"\n    .cv_filechecksums\n    .text\n"
      "    .section .text.typelisp_runtime,\"ax\"\n")))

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

;; The row travels with its call through speculative function emission and
;; cold-stub placement. Only an assembled row marks the table and its kind as
;; used. A row is 8 bytes: the return address, relative to its field, then
;; `line << 12 | column`. A path header `1, path - .` sets the path of the rows
;; after it (a row's return address is in another section, so it is never 1).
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
      "    .popsection\n    .set .L_tl_abort_used_\\kind, 1\n    .endm\n")))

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

;; Each object that assembled a row defines the entry stub of every kind it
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
;; MIR-KINDS marks the handlers (1 bounds, 2 div, 4 shift) whose rows MIR
;; functions emit after this text is read, so their stubs exist here.
(define (compiler-backend-abort-table-trailer
  [target : be_state.CompilerBackendTarget]
  [local-table? : bool]
  [site-count : i64]
  [mir-kinds : i64]
  [debug? : bool]
  [compact? : bool]) : String
  (when (and (= site-count 0) (= mir-kinds 0)) (return ""))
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
    (str_cat.str-cat
      (if (= mir-kinds 0)
        ""
        (str_cat.str-cat
          "    .ifndef .L_tl_abort_table\n    .set .L_tl_abort_table, 0\n    .endif\n"
          (if (!= (bit-and mir-kinds 1) 0)
            "    .set .L_tl_abort_used_tl_oob_abort_at, 1\n"
            "")
          (if (!= (bit-and mir-kinds 2) 0)
            "    .set .L_tl_abort_used_tl_div_abort_at, 1\n"
            "")
          (if (!= (bit-and mir-kinds 4) 0)
            "    .set .L_tl_abort_used_tl_shift_abort_at, 1\n"
            "")
          (if (!= (bit-and mir-kinds 8) 0)
            "    .set .L_tl_abort_used_tl_panic_at, 1\n"
            "")))
      "    .section .text\n    .ifdef .L_tl_abort_table\n"
      (if (and local-table? (not windows?))
        "    .pushsection tl_abort_sites,\"ao\",@progbits,.text\n.L_tl_abort_table_end:\n    .popsection\n"
        "")
      "    .irp kind, tl_oob_abort_at, tl_div_abort_at, tl_shift_abort_at, tl_panic_at\n"
      ;; An assembler resolves an alias of a symbol defined in the same
      ;; object to its section, which may be a discarded duplicate. The
      ;; object's own jump names the stub's symbol instead.
      "    .ifdef .L_tl_abort_used_\\kind\n"
      (if windows?
        "    .section .text\n"
        "    .section .text..L_tl_abort_\\kind,\"ax\",@progbits\n")
      ".L_tl_abort_\\kind:\n    jmp tl_site_\\kind\n"
      (if windows?
        "    .section .text,\"xr\",discard,tl_site_\\kind\n    .globl tl_site_\\kind\n"
        "    .section .text.tl_site_\\kind,\"axG\",@progbits,tl_site_\\kind,comdat\n    .globl tl_site_\\kind\n    .hidden tl_site_\\kind\n")
      "tl_site_\\kind:\n    leaq 1f(%rip), %r11\n    jmp tl_abort_lookup\n1:\n    jmp \\kind\n"
      "    .endif\n    .endr\n"
      (if windows?
        (str_cat.str-cat
          "    .section .rdata$TLAR,\"dr\",discard,tl_abort_rows_begin\n    .globl tl_abort_rows_begin\n    .balign 4\ntl_abort_rows_begin:\n    .long 0\n"
          "    .section .rdata$TLAZ,\"dr\",discard,tl_abort_rows_end\n    .globl tl_abort_rows_end\n    .balign 4\ntl_abort_rows_end:\n    .long 0\n"
          "    .section .text,\"xr\",discard,tl_abort_lookup\n    .globl tl_abort_lookup\n"
          "    .seh_proc tl_abort_lookup\ntl_abort_lookup:\n    pushq %rbp\n    .seh_pushreg %rbp\n    subq $64, %rsp\n    .seh_stackalloc 64\n    leaq 64(%rsp), %rbp\n    .seh_setframe %rbp, 64\n    .seh_endprologue\n    andq $-16, %rsp\n")
        (str_cat.str-cat
          "    .section .text.tl_abort_lookup,\"axG\",@progbits,tl_abort_lookup,comdat\n    .globl tl_abort_lookup\n    .hidden tl_abort_lookup\n"
          (if local-table?
            ""
            "    .hidden __start_tl_abort_sites\n    .hidden __stop_tl_abort_sites\n")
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
        [(not debug?) ""]
        [windows? "    .globl tl_abort_lookup_end\ntl_abort_lookup_end:\n"]
        [else
          "    .globl tl_abort_lookup_end\n    .hidden tl_abort_lookup_end\ntl_abort_lookup_end:\n"])
      (cond
        [windows? "    .seh_endproc\n"]
        [debug? "    .cfi_endproc\n"]
        [else ""])
      (if debug?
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
      "    .text\n    .endif\n")))

(define (compiler-backend-backtrace-string-section
  [target : be_state.CompilerBackendTarget]) : String
  (if (be_state.compiler-backend-target-coff? target)
    "    .section .rdata$TLBSM,\"dr\"\n"
    "    .section tl_backtrace_string_data,\"a\",@progbits\n"))

;; COFF orders contributions by their $ suffix across objects and archives.
;; The base subsection names mark the start of each table, before M rows
;; and strings and Z end labels.
;; ELF linkers define the bounds for executable links. A shared object has its
;; own table and defines hidden bounds for it in the same assembly file.
(define (compiler-backend-backtrace-map-prefix
  [target : be_state.CompilerBackendTarget]
  [library-object : bool]
  [shared-object : bool]
  [debug? : bool]) : String
  (if (not debug?)
    ""
    (str_cat.str-cat
      (if (and
        (be_state.compiler-backend-target-coff? target)
        (not library-object))
        "    .section .rdata$TLBS,\"dr\"\n"
        (compiler-backend-backtrace-string-section target))
      (if shared-object
        ".hidden __start_tl_backtrace_string_data\n__start_tl_backtrace_string_data:\n"
        "")
      "tl_backtrace_string_data_begin:\n"
      (if (and
        (be_state.compiler-backend-target-coff? target)
        (not library-object))
        "    .section .rdata$TLBT,\"dr\"\n"
        (compiler-backend-backtrace-map-section target "" shared-object))
      "    .balign 8\n"
      (if shared-object
        ".hidden __start_tl_backtrace_map_data\n__start_tl_backtrace_map_data:\n"
        "")
      "tl_backtrace_map_data_begin:\n    .text\n")))

(define (compiler-backend-backtrace-map-trailer
  [target : be_state.CompilerBackendTarget]
  [library-object : bool]
  [shared-object : bool]
  [debug? : bool]) : String
  (cond
    [(not debug?) ""]
    [(and (be_state.compiler-backend-target-coff? target) (not library-object))
      "    .section .rdata$TLBTZ,\"dr\"\n    .balign 8\ntl_backtrace_map_data_end:
    .section .rdata$TLBSZ,\"dr\"\ntl_backtrace_string_data_end:
    .text\n"]
    [shared-object
      (str_cat.str-cat
        (compiler-backend-backtrace-map-section target "" shared-object)
        ".hidden __stop_tl_backtrace_map_data\n__stop_tl_backtrace_map_data:\n"
        (compiler-backend-backtrace-string-section target)
        ".hidden __stop_tl_backtrace_string_data\n__stop_tl_backtrace_string_data:\n    .text\n")]
    [else ""]))

;; Cold runtime-abort provenance for the instruction currently being emitted.
;; The descriptor itself is placed inline after the non-returning call; the
;; normal path branches over all argument setup and descriptor bytes.
(define (compiler-backend-stdlib-io-panic-name?
  [backend-state : be_state.CompilerBackendState]
  [name : i64]) : bool
  (let
    [text : String
      (be_state.compiler-backend-symbol-text-state backend-state name)]
    [leaf-start : i64 (- (string.string-length (& text)) 5)]
    (or
      (string.eq text "_tl_stdlib_io_stdlib_io_panic")
      (and
        (> leaf-start 0)
        (string.is-string-prefix-at (& text) "panic" leaf-start)
        (let
          [delimiter : char (string.string-ref (& text) (- leaf-start 1))]
          (or (= delimiter '/') (= delimiter ':')))
        (or
          (be_operand.compiler-backend-string-contains? text "stdlib/io.tl::")
          (be_operand.compiler-backend-string-contains? text "stdlib\\io.tl::")
          (be_operand.compiler-backend-string-contains? text "stdlib.io/"))))))

(define (compiler-backend-optional-runtime-function?
  [backend-state : be_state.CompilerBackendState]
  [name : i64]) : bool
  (or
    (be_operand.compiler-backend-stdlib-runtime-function-name?
      (& (be_state.compiler-backend-symbol-text-state backend-state name)))
    (compiler-backend-stdlib-io-panic-name? backend-state name)))

;; Move one word of a value between two homes: registers of either bank, or a
;; register and memory.
(define (compiler-backend-emit-group-word-move
  [src : (& src str)]
  [dst : (& dst str)]
  [sse? : bool]) : String
  (if (string.eq src dst)
    ""
    (let
      [cross-gp? : bool
        (and
          sse?
          (or
            (and
              (be_operand.compiler-backend-peephole-register-operand? src)
              (not (string.is-string-prefix-at src "%xmm" 0)))
            (and
              (be_operand.compiler-backend-peephole-register-operand? dst)
              (not (string.is-string-prefix-at dst "%xmm" 0)))))]
      (asm2-op
        (&
          (if (and sse? (not cross-gp?))
            "movsd"
            "movq"))
        src
        dst))))

(define (compiler-backend-group-return-reg
  [type-segment-bases : i64]
  [program-index : be_state.CompilerBackendProgramIndex]
  [ty : (& compiler_ast_types.AstType)]
  [word-index : i64]) : String
  (if (be_facts.compiler-backend-group-word-sse?
    type-segment-bases
    program-index
    ty
    word-index)
    (if (and
      (= word-index 1)
      (be_facts.compiler-backend-group-word-sse?
        type-segment-bases
        program-index
        ty
        0))
      "%xmm1"
      "%xmm0")
    (if (and
      (= word-index 1)
      (not
        (be_facts.compiler-backend-group-word-sse?
          type-segment-bases
          program-index
          ty
          0)))
      "%rdx"
      "%rax")))

;; Test bit 63 directly instead of `(>= n 2^63)`. The unsigned compare against a
;; constant whose own bit 63 is set is miscompiled by the opt2 pipeline when this
;; helper is inlined into the magic-division codegen below: the opt2-built
;; compiler then treated `0x6666666666666667` (signed-/10 magic, bit 63 clear) as
;; high-bit-set and emitted a spurious "add dividend back" correction, corrupting
;; every constant `/`,`%` in the release self-build (garbled int formatting).
;; A bit-test (`!= 0`) is sign-agnostic and lowers identically at every
;; opt level, so it dodges the bad rewrite while staying provably equivalent.
(define (compiler-backend-u64-high-bit? [n : u64]) : bool
  (not (= (bit-and n (shl (cast 1 : u64) 63)) (cast 0 : u64))))

(define (compiler-backend-u64-power-of-two? [n : u64]) : bool
  (and (> n (cast 0 : u64)) (= (bit-and n (- n (cast 1 : u64))) (cast 0 : u64))))

(define (compiler-backend-u64-log2 [n : u64]) : i64
  (let
    [out : i64 0]
    [cursor : u64 n]
    (while (> cursor (cast 1 : u64))
      (set! cursor (shr cursor 1))
      (+= out 1))
    out))

(define (compiler-backend-shift-count-width
  [type-segment-bases : i64]
  [ty : (& compiler_ast_types.AstType)]) : i64
  (* (be_operand.compiler-backend-type-size type-segment-bases ty) 8))

(define (compiler-backend-shift-count-valid-typed?
  [type-segment-bases : i64]
  [count : i64]
  [count-ty : compiler_ast_types.AstType]
  [lhs-ty : (& compiler_ast_types.AstType)]) : bool
  (if (be_facts.compiler-backend-type-signed? type-segment-bases count-ty)
    (and
      (>= count 0)
      (< count (compiler-backend-shift-count-width type-segment-bases lhs-ty)))
    (match count-ty
      [(U64)
        (<
          (cast count : u64)
          (cast
            (compiler-backend-shift-count-width type-segment-bases lhs-ty)
            : u64))]
      [_
        (and
          (>= count 0)
          (<
            count
            (compiler-backend-shift-count-width type-segment-bases lhs-ty)))])))

;; Shift counts proven in range. `(shr x (bit-and n 63))` is the idiom for a
;; bit position, and its count can only be 0..63: a `bit_and` with a literal
;; `c >= 0` keeps no bit `c` lacks, so the result lies in [0, c]. A shift whose
;; count var is that bounded, below the shifted width, can neither abort, so its
;; guard is unreachable.
;;
;; The table is read off the blocks being EMITTED (after coloring, where one var
;; id may name several values), per var id: the largest `c` over its
;; definitions, plus one, when EVERY definition is such a `bit_and`; -1 when any
;; is not, when a parameter binds it, or when an `addr_of` takes its address (a
;; store through the address redefines it with no instruction naming it); 0 when
;; nothing defines it.
(define (compiler-backend-bit-and-literal-bound
  [lhs : (& compiler_ir_types.CompilerIrValue)]
  [rhs : (& compiler_ir_types.CompilerIrValue)]) : i64
  (match rhs
    [(I64 c) c]
    [_
      (match lhs
        [(I64 c) c]
        [_ -1])]))

(define (compiler-backend-shift-count-bounds-note!
  [bounds : (&mut bounds (__tl_dyn-array i64))]
  [var : i64]
  [bound : i64]) : unit
  (if (or (< var 0) (>= var (array-length bounds)))
    unit
    (let
      [current : i64 (array-ref bounds var)]
      (cond
        [(< current 0) unit]
        [(or (< bound 0) (>= bound 2147483647))
          (set! (array-ref bounds var) -1)]
        [(> (+ bound 1) current) (set! (array-ref bounds var) (+ bound 1))]
        [else unit]))))

(define (compiler-backend-shift-count-bounds-instr-seq!
  [bounds : (&mut bounds (__tl_dyn-array i64))]
  [cast-defined : (&mut cast-defined (__tl_dyn-array i64))]
  [instrs : (& compiler_ir_types.CompilerIrInstrSeq)]) : unit
  (for [index (iterator.range 0 instrs.len)]
    (let
      [instr (compiler_ir_types.compiler-ir-instr-seq-borrow instrs index)]
      (match instr
        [(BinOp dst (BitAnd) lhs rhs _)
          (compiler-backend-shift-count-bounds-note!
            bounds
            dst
            (compiler-backend-bit-and-literal-bound lhs rhs))]
        [(AddrOf dst src _storage-words)
          (compiler-backend-shift-count-bounds-note! bounds dst -1)
          (compiler-backend-shift-count-bounds-note! bounds src -1)]
        [_
          (let
            [dst : i64 (compiler_ir_types.compiler-ir-instr-dst instr)]
            ;; A same-width cast takes its source's bound once every block is
            ;; seen (compiler-backend-shift-count-bounds-casts!).
            (if (and
              (>= (compiler-backend-same-width-int-cast-src instr) 0)
              (>= dst 0)
              (< dst (array-length cast-defined)))
              (set! (array-ref cast-defined dst) 1)
              (compiler-backend-shift-count-bounds-note! bounds dst -1)))]))))

;; The source var of a cast between integer types of one width (64 or 32 bits),
;; or -1. The cast changes no bit of the value, so a bound on its source bounds
;; it too, and a shift masking its count masks either one the same way.
(define (compiler-backend-same-width-int-cast-src
  [instr : (& compiler_ir_types.CompilerIrInstr)]) : i64
  (match instr
    [(Cast _ (Var src) from-ty to-ty)
      (let
        [width : i64
          (compiler-backend-shift-count-mask-width
            (& (compiler_ir_types.ir-type-unpack from-ty)))]
        (if (and
          (> width 0)
          (=
            width
            (compiler-backend-shift-count-mask-width
              (& (compiler_ir_types.ir-type-unpack to-ty)))))
          src
          -1))]
    [_ -1]))

;; Each same-width cast's destination takes its source's bound. A source that a
;; cast itself defines may not have its final bound yet, so it gives none.
(define (compiler-backend-shift-count-bounds-casts!
  [bounds : (&mut bounds (__tl_dyn-array i64))]
  [cast-defined : (& cast-defined (__tl_dyn-array i64))]
  [instrs : (& compiler_ir_types.CompilerIrInstrSeq)]) : unit
  (for [index (iterator.range 0 instrs.len)]
    (let
      [instr (compiler_ir_types.compiler-ir-instr-seq-borrow instrs index)]
      [src : i64 (compiler-backend-same-width-int-cast-src instr)]
      (when
        (>= src 0)
        (compiler-backend-shift-count-bounds-note!
          bounds
          (compiler_ir_types.compiler-ir-instr-dst instr)
          (if (and
            (< src (array-length bounds))
            (= (array-ref cast-defined src) 0)
            (> (array-ref bounds src) 0))
            (- (array-ref bounds src) 1)
            -1))))))

(define (compiler-backend-shift-count-bounds
  [vars : i64]
  [params : (& compiler_ir_types.CompilerIrParamSeq)]
  [blocks : (& compiler_ir_types.CompilerIrBlockList)]) : (__tl_dyn-array i64)
  (let
    [bounds : (__tl_dyn-array i64)
      (__tl_make-array
        i64
        (if (< vars 0)
          0
          vars))]
    [cast-defined : (__tl_dyn-array i64)
      (__tl_make-array i64 (array-length bounds))]
    (for [position (iterator.range 0 params.len)]
      (match (compiler_ir_types.compiler-ir-param-seq-borrow params position)
        [(Param _ _ id)
          (compiler-backend-shift-count-bounds-note! (&mut bounds) id -1)]))
    (match blocks
      [(Array seq)
        (for [b (iterator.range 0 seq.len)]
          (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
            [(Block _ instrs)
              (compiler-backend-shift-count-bounds-instr-seq!
                (&mut bounds)
                (&mut cast-defined)
                instrs)]))
        (for [b (iterator.range 0 seq.len)]
          (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
            [(Block _ instrs)
              (compiler-backend-shift-count-bounds-casts!
                (&mut bounds)
                (& cast-defined)
                instrs)]))])
    bounds))

;; x86 masks a 32-bit shift's `%cl` count by 31 and a 64-bit one's by 63, so a
;; count defined as `bit_and c, 31` (`63`) and read ONLY by shifts of that width
;; computes the same result from `c` itself: the `and` emits as a move. An 8- or
;; 16-bit shift also masks by 31, not by its width minus one, so its `and` stays.
;; The table keeps the count's bound (compiler-backend-shift-count-bounds), so
;; the shift guard stays elided. Per var id over the emitted blocks: 1 when its
;; single definition is that `bit_and` over a var (not one a load or gep just
;; before defines, which the fusion cluster may leave without a home) and every
;; use counted in `use-counts` is such a shift count, or its one use is a
;; same-width cast (compiler-backend-same-width-int-cast-src) defined only there
;; whose every use is such a shift count; 0 otherwise.
(define (compiler-backend-shift-count-mask-width
  [ty : (& ty compiler_ast_types.AstType)]) : i64
  (match ty
    [(or (I64) (U64)) 64]
    [(or (I32) (U32)) 32]
    [_ 0]))

(define (compiler-backend-shift-count-mask-free
  [vars : i64]
  [blocks : (& blocks compiler_ir_types.CompilerIrBlockList)]
  [use-counts : (& use-counts (__tl_dyn-array i64))]) : (__tl_dyn-array i64)
  (let
    [n : i64
      (if (< vars 0)
        0
        vars)]
    [defs : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [masks : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [reads : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    ;; Per var, one plus the source of its same-width cast definition (0 for
    ;; none), and one plus the destination of a cast reading it.
    [cast-src : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [cast-of : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [out : (__tl_dyn-array i64) (__tl_make-array i64 n)]
    [seq (compiler_liveness.compiler-live-ir-block-list-to-seq blocks)]
    ;; Pass 0 records definitions, pass 1 the shift reads: block order need
    ;; not put a definition first.
    (for [pass (iterator.range 0 2)]
      (for [b
        (iterator.range 0 (compiler_ir_types.compiler-ir-block-seq-count seq))]
        (match (compiler_ir_types.compiler-ir-block-seq-borrow seq b)
          [(Block _ instrs)
            (for [index
              (iterator.range
                0
                (compiler_ir_types.compiler-ir-instr-seq-count instrs))]
              (let
                [instr
                  (compiler_ir_types.compiler-ir-instr-seq-borrow instrs index)]
                [dst : i64 (compiler_ir_types.compiler-ir-instr-dst instr)]
                (if (= pass 0)
                  (begin
                    (when
                      (and (>= dst 0) (< dst n))
                      (set! (array-ref defs dst) (+ (array-ref defs dst) 1)))
                    (match instr
                      [(BinOp d (BitAnd) (Var src) (I64 m) _)
                        (when
                          (and
                            (>= d 0)
                            (< d n)
                            (or (= m 31) (= m 63))
                            ;; A load or gep right before may be pinned to fold
                            ;; into the `and` (no home of its own); keep it.
                            (not
                              (and
                                (> index 0)
                                (match (compiler_ir_types.compiler-ir-instr-seq-borrow
                                  instrs
                                  (- index 1))
                                  [(or (Load prev _ _) (Gep prev _ _ _))
                                    (= prev src)]
                                  [_ false]))))
                          (set! (array-ref masks d) (+ m 1)))]
                      [_
                        (let
                          [src : i64
                            (compiler-backend-same-width-int-cast-src instr)]
                          (when
                            (and (>= src 0) (< src n) (>= dst 0) (< dst n))
                            (set! (array-ref cast-src dst) (+ src 1))
                            (set! (array-ref cast-of src) (+ dst 1))))]))
                  (match instr
                    [(BinOp _ op _ (Var count) ty)
                      (when
                        (and
                          (compiler-backend-binop-shift-op? op)
                          (>= count 0)
                          (< count n))
                        ;; A width mismatch poisons the count for good. A cast
                        ;; count carries its source's mask.
                        (if (=
                          (if (> (array-ref cast-src count) 0)
                            (array-ref masks (- (array-ref cast-src count) 1))
                            (array-ref masks count))
                          (compiler-backend-shift-count-mask-width
                            (& (compiler_ir_types.ir-type-unpack ty))))
                          (set!
                            (array-ref reads count)
                            (+ (array-ref reads count) 1))
                          (set! (array-ref reads count) -1099511627776)))]
                    [_ unit]))))])))
    (for [v (iterator.range 0 n)]
      (when
        (and
          (= (array-ref defs v) 1)
          (> (array-ref masks v) 0)
          (< v (array-length use-counts))
          (or
            (and
              (> (array-ref reads v) 0)
              (= (array-ref use-counts v) (array-ref reads v)))
            (let
              [c : i64 (- (array-ref cast-of v) 1)]
              (and
                (>= c 0)
                (< c (array-length use-counts))
                (= (array-ref use-counts v) 1)
                (= (array-ref defs c) 1)
                (= (array-ref cast-src c) (+ v 1))
                (> (array-ref reads c) 0)
                (= (array-ref use-counts c) (array-ref reads c))))))
        (set! (array-ref out v) 1)))
    out))

(define (compiler-backend-binop-shift-op?
  [op : (& op compiler_ir_types.CompilerIrBinOp)]) : bool
  (match op
    [(Rotr) true]
    [_ (compiler_ir_types.compiler-ir-binop-shift? op)]))

;; The success label of a check that bounds_dom moved ahead of earlier ones says
;; how many checks its record holds. This finds a lost entry, not a wrong one: a
;; record with the entries out of order or with a wrong distance would pass.
(define (compiler-backend-bounds-record-whole? [label : i64] [earlier : i64]) : bool
  (= earlier (compiler_ir_types.compiler-ir-widened-label-count label)))

;; Without its whole record the abort could name the wrong access.
(define (compiler-backend-check-bounds-record! [label : i64] [earlier : i64]) : unit
  (unless
    (compiler-backend-bounds-record-whole? label earlier)
    (io.panic
      "internal compiler error: a widened bounds check lost part of its record")))

;; The shift count for a power-of-two scale > 1, or None. Scales are small
;; positive type sizes, so the scan is bounded.
(define (compiler-backend-power-of-two-shift [scale : i64]) : option_i64.Option
  (let
    [count : i64 0]
    [value : i64 scale]
    (while (and (> value 1) (= (% value 2) 0))
      (set! value (/ value 2))
      (+= count 1))
    (if (and (= value 1) (> count 0))
      (Some count)
      (None))))

(define (compiler-backend-copy-chunk-size [remaining : i64]) : i64
  (cond [(>= remaining 8) 8] [(>= remaining 4) 4] [(>= remaining 2) 2] [else 1]))

;; Provisioned thunk table size. Past it, copies stay inline: the cap keeps
;; the per-emission table a fixed allocation and the decision local.
(define compiler-backend-copy-thunk-capacity : i64
  8192)

(define (compiler-backend-state-copy-thunks
  [state : be_state.CompilerBackendState]) : backend_string_i64_map.Map
  (let
    [data : be_state.CompilerBackendStateData
      (be_state.compiler-backend-state-data state)]
    data.copy-thunks))

(define (compiler-backend-state-set-copy-thunks!
  [state : be_state.CompilerBackendState]
  [thunks : backend_string_i64_map.Map]) : unit
  (unsafe
    (set!
      (deref (be_state.compiler-backend-state-ptr state)).copy-thunks
      thunks)))

(define (compiler-backend-state-copy-thunk-bodies
  [state : be_state.CompilerBackendState]) : (__tl_dyn-array String)
  (let
    [data : be_state.CompilerBackendStateData
      (be_state.compiler-backend-state-data state)]
    data.copy-thunk-bodies))

(define (compiler-backend-state-set-copy-thunk-bodies!
  [state : be_state.CompilerBackendState]
  [bodies : (__tl_dyn-array String)]) : unit
  (unsafe
    (set!
      (deref (be_state.compiler-backend-state-ptr state)).copy-thunk-bodies
      bodies)))

(define (compiler-backend-state-copy-thunk-count
  [state : be_state.CompilerBackendState]) : i64
  (let
    [data : be_state.CompilerBackendStateData
      (be_state.compiler-backend-state-data state)]
    data.copy-thunk-count))

(define (compiler-backend-state-set-copy-thunk-count!
  [state : be_state.CompilerBackendState]
  [count : i64]) : unit
  (unsafe
    (set!
      (deref (be_state.compiler-backend-state-ptr state)).copy-thunk-count
      count)))

(define (compiler-backend-copy-thunk-size-count
  [state : be_state.CompilerBackendState]
  [bytes : i64]) : i64
  (let
    [data : be_state.CompilerBackendStateData
      (be_state.compiler-backend-state-data state)]
    [counts : (__tl_dyn-array i64) data.copy-thunk-size-counts]
    [len : i64 (array-length counts)]
    (if (= len 0)
      2
      (let
        [bucket : i64 (be_state.compiler-backend-copy-thunk-size-bucket bytes)]
        (if (and (>= bucket 0) (< bucket len))
          (array-ref counts bucket)
          0)))))

;; Arena for the registry's map and the keys and bodies it holds. It is
;; created on first use and rewound by `compiler-backend-copy-thunks-reset!`,
;; so nothing registered for one program survives that program's emission.
;; The emit-time arenas cannot host the registry (they are rewound around
;; program composition, underneath it) and the state's long-lived lazy arena
;; must not either: its pages are never reclaimed, so every thunk table and
;; body would still be live after the compile.
(define (compiler-backend-copy-thunk-arena-ensure!
  [state : be_state.CompilerBackendState]) : arena.Arena
  (let
    [data : (MutPtr be_state.CompilerBackendStateData)
      (be_state.compiler-backend-state-ptr state)]
    (unsafe
      (if (= (deref data).copy-thunk-arena 0)
        (let
          [home : arena.Arena (arena.current)]
          [owner : arena.Arena
            (unsafe
              (arena.from-raw-handle (arena.tl_arena_make_small)))]
          ;; lint-allow: raw-arena-op -- moved from the audited compiler_backend module.
          [_set-owner : unit (arena.set! owner)]
          [mark : arena.ArenaMark (arena.mark)]
          ;; lint-allow: raw-arena-op -- moved from the audited compiler_backend module.
          (arena.set! home)
          (set! (deref data).copy-thunk-arena (arena.raw-handle owner))
          (set! (deref data).copy-thunk-mark (arena.mark-raw-handle mark))
          owner)
        (unsafe
          (arena.from-raw-handle (deref data).copy-thunk-arena))))))

(define (compiler-backend-copy-thunk-registered?
  [key : (& str)]
  [backend-state : be_state.CompilerBackendState]) : bool
  (let
    [seen : backend_string_i64_map.Map
      (compiler-backend-state-copy-thunks backend-state)]
    (match (backend_string_i64_map.get-borrowed (& seen) key)
      [(LookupFound _) true]
      [(LookupMissing) false])))

;; Emit the body of a canonical thunk for `remaining` bytes (`remaining % 4 == 0`)
;; copying `0(src-reg)` -> `dst-bias(dst-reg)` using only `xmm-scratch`
;; (`movups`, `movsd`, `movss`). Neither `src-reg`, `dst-reg`, flags, nor any
;; other GP register is written.
(define (compiler-backend-emit-copy-bytes-chunks-canonical
  [dst-reg : (& str)]
  [src-reg : (& str)]
  [xmm-scratch : (& str)]
  [offset : i64]
  [remaining : i64]
  [dst-bias : i64]) : String
  (if (<= remaining 0)
    ""
    (let
      [src-disp : String
        (if (= offset 0)
          ""
          (string.int->string offset))]
      [dst-off : i64 (+ offset dst-bias)]
      [dst-disp : String
        (if (= dst-off 0)
          ""
          (string.int->string dst-off))]
      [chunk-xmm : String
        (if (string.eq xmm-scratch "%xmm2-5")
          (cond
            [(< remaining 16) "%xmm2"]
            [(= (bit-and (shr offset 4) 3) 0) "%xmm2"]
            [(= (bit-and (shr offset 4) 3) 1) "%xmm3"]
            [(= (bit-and (shr offset 4) 3) 2) "%xmm4"]
            [else "%xmm5"])
          (string.copy xmm-scratch))]
      (cond
        [(>= remaining 16)
          (str_cat.str-cat
            "    movups "
            src-disp
            "("
            src-reg
            "), "
            chunk-xmm
            "\n    movups "
            chunk-xmm
            ", "
            dst-disp
            "("
            dst-reg
            ")\n"
            (compiler-backend-emit-copy-bytes-chunks-canonical
              dst-reg
              src-reg
              xmm-scratch
              (+ offset 16)
              (- remaining 16)
              dst-bias))]
        [(>= remaining 8)
          (str_cat.str-cat
            "    movsd "
            src-disp
            "("
            src-reg
            "), "
            chunk-xmm
            "\n    movsd "
            chunk-xmm
            ", "
            dst-disp
            "("
            dst-reg
            ")\n"
            (compiler-backend-emit-copy-bytes-chunks-canonical
              dst-reg
              src-reg
              xmm-scratch
              (+ offset 8)
              (- remaining 8)
              dst-bias))]
        [else
          (str_cat.str-cat
            "    movss "
            src-disp
            "("
            src-reg
            "), "
            chunk-xmm
            "\n    movss "
            chunk-xmm
            ", "
            dst-disp
            "("
            dst-reg
            ")\n")]))))

;; Extract the exact XMM clobber bitmask (`1 << N` for `%xmmN`, rotating
;; `%xmm2-5` range by leading byte count, 0 for an empty body, or -1
;; fail-closed) from a canonical copy-thunk key (`bytes|src|dst|dst-bias|xmm`).
(define (compiler-backend-copy-thunk-key-xmm-mask
  [key : (& str)]
  [body : (& str)]) : i64
  (if (= (string.string-length body) 0)
    0
    (let
      [klen : i64 (string.string-length key)]
      [data : (Ptr u8)
        (unsafe
          (string-data key))]
      [bar : i64 (- klen 1)]
      (while (and
        (>= bar 0)
        (!= (be_state.compiler-backend-peephole-byte-at data bar) 124))
        (-= bar 1))
      (let
        [s : i64 (+ bar 1)]
        [len : i64 (- klen s)]
        (cond
          [(not
              (and
                (>= len 5)
                (= (be_state.compiler-backend-peephole-byte-at data s) 37)
                (=
                  (be_state.compiler-backend-peephole-byte-at data (+ s 1))
                  120)
                (=
                  (be_state.compiler-backend-peephole-byte-at data (+ s 2))
                  109)
                (=
                  (be_state.compiler-backend-peephole-byte-at data (+ s 3))
                  109)))
            -1]
          [(or (= len 5) (= len 6))
            (let
              [d0 : i64
                (be_state.compiler-backend-peephole-byte-at data (+ s 4))]
              (cond
                [(or (< d0 48) (> d0 57)) -1]
                [(= len 5) (shl 1 (- d0 48))]
                [else
                  (let
                    [d1 : i64
                      (be_state.compiler-backend-peephole-byte-at data (+ s 5))]
                    (if (or (< d1 48) (> d1 57))
                      -1
                      (let
                        [reg : i64 (+ (* (- d0 48) 10) (- d1 48))]
                        (if (< reg 16)
                          (shl 1 reg)
                          -1))))]))]
          [(and
              (= len 7)
              (= (be_state.compiler-backend-peephole-byte-at data (+ s 4)) 50)
              (= (be_state.compiler-backend-peephole-byte-at data (+ s 5)) 45)
              (= (be_state.compiler-backend-peephole-byte-at data (+ s 6)) 53))
            (let
              [i : i64 0]
              [bytes : i64 0]
              [ok : bool true]
              (while (and
                ok
                (< i bar)
                (!= (be_state.compiler-backend-peephole-byte-at data i) 124))
                (let
                  [ch : i64 (be_state.compiler-backend-peephole-byte-at data i)]
                  (if (and (>= ch 48) (<= ch 57))
                    (set!
                      bytes
                      (if (< bytes 64)
                        (+ (* bytes 10) (- ch 48))
                        64))
                    (set! ok false)))
                (+= i 1))
              (cond
                [(or
                    (not ok)
                    (= i 0)
                    (<= bytes 0)
                    (!= (be_state.compiler-backend-peephole-byte-at data i) 124))
                  -1]
                [(>= bytes 64) 60]
                [(>= bytes 48) 28]
                [(>= bytes 32) 12]
                [else 4]))]
          [else -1])))))

;; Register `key`'s thunk (its instruction text is `body`) and return the
;; symbol to call. The index is the registration order, so the symbols and the
;; emitted program text depend only on emission order.
(define (compiler-backend-copy-thunk-register
  [key : String]
  [body : String]
  [backend-state : be_state.CompilerBackendState]) : String
  (let
    [seen : backend_string_i64_map.Map
      (compiler-backend-state-copy-thunks backend-state)]
    (match (backend_string_i64_map.get-borrowed (& seen) (& key))
      [(LookupFound index)
        (str_cat.str-cat "tl_copy_chunks_" (string.int->string index))]
      [(LookupMissing)
        (let
          [index : i64 (compiler-backend-state-copy-thunk-count backend-state)]
          [bodies : (__tl_dyn-array String)
            (compiler-backend-state-copy-thunk-bodies backend-state)]
          [xmm-mask : i64
            (compiler-backend-copy-thunk-key-xmm-mask (& key) (& body))]
          [masks : (__tl_dyn-array i64)
            (be_state.compiler-backend-state-copy-thunk-xmm-masks backend-state)]
          (if (< index (array-length bodies))
            (set! (array-ref bodies index) body)
            (begin
              (__tl_array-push! bodies body)
              (compiler-backend-state-set-copy-thunk-bodies!
                backend-state
                bodies)))
          (if (< index (array-length masks))
            (set! (array-ref masks index) xmm-mask)
            (begin
              (__tl_array-push! masks xmm-mask)
              (be_state.compiler-backend-state-set-copy-thunk-xmm-masks!
                backend-state
                masks)))
          (backend_string_i64_map.insert-ref! (&mut seen) key index)
          (compiler-backend-state-set-copy-thunks! backend-state seen)
          (compiler-backend-state-set-copy-thunk-count!
            backend-state
            (+ index 1))
          (str_cat.str-cat "tl_copy_chunks_" (string.int->string index)))])))

;; The emission's thunk text, in registration order, as a run of leaf
;; functions in the ordinary executable section. Debug/backtrace emissions
;; never register a thunk, so no `.cfi` or backtrace row describes code whose
;; crash site has no source line.
(define (compiler-backend-copy-thunk-text
  [program-index : be_state.CompilerBackendProgramIndex]) : String
  (if (<=
    (compiler-backend-state-copy-thunk-count program-index.backend-state)
    0)
    ""
    (let
      [bodies : (__tl_dyn-array String)
        (compiler-backend-state-copy-thunk-bodies program-index.backend-state)]
      [buf : text_buf.TextBuf (text_buf.append (text_buf.empty) "    .text\n")]
      (for [index
        (iterator.range
          0
          (compiler-backend-state-copy-thunk-count program-index.backend-state))]
        (set!
          buf
          (text_buf.append
            (text_buf.append
              (text_buf.append
                (text_buf.append buf "tl_copy_chunks_")
                (string.int->string index))
              ":\n")
            (str_cat.str-cat
              (owned_view.compiler-owned-element-view (& bodies) index)
              "    ret\n"))))
      (text_buf.render buf))))

;; Whether the argument at the given bank indexes is passed on the stack.
;; Windows shares one positional slot bank (`position`); System V keeps
;; the integer and float banks independent, so an arg spills only once its own
;; bank is exhausted (rdi..r9 / xmm0..xmm7).
(define (compiler-backend-stack-call-arg-for-banks?
  [target : be_state.CompilerBackendTarget]
  [convention : compiler_abi.CompilerCallConvention]
  [is-float : bool]
  [int-idx : i64]
  [float-idx : i64]
  [position : i64]) : bool
  (compiler_abi.compiler-abi-stack-call-arg-for-banks?
    (be_state.compiler-backend-target-abi target)
    convention
    is-float
    int-idx
    float-idx
    position))

(define (compiler-backend-spmd-symbol-prefix?
  [backend-state : be_state.CompilerBackendState]
  [name : i64]
  [prefix : String]) : bool
  (be_operand.compiler-backend-string-prefix-at?
    (be_state.compiler-backend-symbol-text-state backend-state name)
    prefix
    0))

(define (compiler-backend-spmd-varying-return-function?
  [backend-state : be_state.CompilerBackendState]
  [name : i64]) : bool
  (compiler-backend-spmd-symbol-prefix?
    backend-state
    name
    "__tl_spmd_ret_varying_"))

(define (compiler-backend-spmd-mask-return-function?
  [backend-state : be_state.CompilerBackendState]
  [name : i64]) : bool
  (compiler-backend-spmd-symbol-prefix?
    backend-state
    name
    "__tl_spmd_ret_mask_"))