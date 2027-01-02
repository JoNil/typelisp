;; compiler_x64_mir_debug_tests.tl - Direct DWARF & CodeView metadata parity
;; (module-level and per-MIR-function) and the debug directives that
;; runtime text must omit (#7055).
(import compiler_abi as abi)
(import compiler_assemble_linux_x64 as linux_asm)
(import compiler_assemble_windows_x64 as windows_asm)
(import compiler_ast_types as ast)
(import compiler_backend as backend)
(import compiler_backend_runtime_common as runtime_common)
(import compiler_backend_state as be_state)
(import compiler_intern as ci)
(import compiler_lower as lower)
(import compiler_object_archive as archive)
(import compiler_object_layout as layout)
(import compiler_profile_state as profile_state)
(import compiler_x64_mir_debug as mir_dbg)
(import compiler_x64_mir_entry as mir_entry)
(import compiler_x64_mir_leaf as mir_leaf)
(import compiler_x64_mir_object as mir_obj)
(import compiler_x64_mir_print as mir_print)
(import linker_coff_object_reader as cor)
(import linker_elf_object_reader as elf_reader)
(import stdlib.byte_buf as buf)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.sort)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import stdlib.test)
(import stdlib.text_buf)
(import stdlib.vector)
(import (vector.vector i64 core) as ints)
(import (vector.vector String) as names)
(import (sort.vec String) as name_sort)

(define (unwrap-object [res : archive.ResultObject]) : archive.Object
  (match res
    [(Ok obj) obj]
    [(Err reason) (io.panic reason)]))

(define (expect-err [res : archive.ResultObject] [label : (& str)]) : unit
  (match res
    [(Ok _) (test.assert-true false (string.copy label))]
    [(Err _) unit]))

(test
  mir-debug-linux-elf64-dwarf-v5-byte-parity
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [dbg-sink (mir_obj.mir-data-sink-debug sink)]
    (mir_dbg.mir-debug-sink-push-file! dbg-sink "src/types.tl")
    (mir_dbg.mir-debug-sink-push-file! dbg-sink "src/main.tl")
    (mir_dbg.mir-debug-sink-push-file! dbg-sink "")
    (mir_dbg.mir-debug-sink-set-dwarf-primary-file! dbg-sink 2)
    ;; 0: i64 scalar, 1: bool scalar, 2: Pair struct, 3: ptr->Pair, 4: fwd->Pair, 5: opaque
    (mir_dbg.mir-debug-sink-push-dwarf-type! dbg-sink 0x24 8 5 "i64")
    (mir_dbg.mir-debug-sink-push-dwarf-type! dbg-sink 0x24 1 2 "bool")
    (mir_dbg.mir-debug-sink-push-dwarf-type! dbg-sink 0x13 16 0 "Pair")
    (mir_dbg.mir-debug-sink-push-dwarf-member! dbg-sink 0 0 "left")
    (mir_dbg.mir-debug-sink-push-dwarf-member! dbg-sink 0 8 "right")
    (mir_dbg.mir-debug-sink-push-dwarf-type! dbg-sink 0x0f 8 2 "(& Pair)")
    (mir_dbg.mir-debug-sink-push-dwarf-type! dbg-sink 0 16 2 "Pair")
    (mir_dbg.mir-debug-sink-push-dwarf-type! dbg-sink 0x3b 8 0 "Opaque")
    (let
      [body-asm
        ".text
    .globl entry_fn
    .type entry_fn,@function
entry_fn:
    .cfi_startproc
    .tl_dwarf_function 2, \"entry_fn\"
    .tl_dwarf_parameter 0, -8, 0, 0, \"x\"
    .tl_dwarf_parameter 3, -16, 0, 0, \"p\"
    .loc 2 10 1
    pushq %rbp
    .cfi_def_cfa_offset 16
    .cfi_offset %rbp, -16
    movq %rsp, %rbp
    .cfi_def_cfa_register %rbp
    .tl_dwarf_home
    .loc 2 12 3
    movq %rdi, %rax
    leave
    ret
    .cfi_endproc
    .size entry_fn, . - entry_fn
"]
      [unit-out
        (mir_obj.mir-data-sink-finish
          sink
          (text_buf.append (text_buf.empty) (string.copy (& body-asm))))]
      [legacy-text
        (str_cat.str-cat
          "    .file 1 \"src/types.tl\"
    .file 2 \"src/main.tl\"
    .file 3 \"\"
    .macro .tl_dwarf_unit file
    .endm
    .macro .tl_dwarf_function file, name
    .endm
    .macro .tl_dwarf_parameter type, offset, second, indirect, name
    .endm
    .macro .tl_dwarf_type tag, size, operand, name
    .endm
    .macro .tl_dwarf_member type, offset, name
    .endm
    .macro .tl_dwarf_home
    .endm
    .macro .tl_dwarf_home_end
    .endm
    .tl_dwarf_unit 2
    .tl_dwarf_type 36, 8, 5, \"i64\"
    .tl_dwarf_type 36, 1, 2, \"bool\"
    .tl_dwarf_type 19, 16, 0, \"Pair\"
    .tl_dwarf_member 0, 0, \"left\"
    .tl_dwarf_member 0, 8, \"right\"
    .tl_dwarf_type 15, 8, 2, \"(& Pair)\"
    .tl_dwarf_type 0, 16, 2, \"Pair\"
    .tl_dwarf_type 59, 8, 0, \"Opaque\"
"
          body-asm)]
      [direct
        (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) false))]
      [legacy
        (unwrap-object
          (linux_asm.assemble-linux-x64-object (& legacy-text) false))]
      [direct-ar
        (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) true))]
      [legacy-ar
        (unwrap-object
          (linux_asm.assemble-linux-x64-object (& legacy-text) true))]
      (test.assert-true
        (string.eq (& direct.bytes) (& legacy.bytes))
        "Linux ELF64 DWARF v5 direct metadata must match the same input assembled from text byte-for-byte")
      (test.assert-true
        (string.eq (& direct-ar.bytes) (& legacy-ar.bytes))
        "Linux ELF64 archive DWARF v5 direct metadata must match the same input assembled from text byte-for-byte"))))

(test
  mir-debug-linux-elf64-dwarf-v5-locals-scopes-types-byte-parity
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [dbg-sink (mir_obj.mir-data-sink-debug sink)]
    (mir_dbg.mir-debug-sink-push-file! dbg-sink "src/locals.tl")
    (mir_dbg.mir-debug-sink-set-dwarf-primary-file! dbg-sink 1)
    ;; 0: i64, 1: fixed array [i64; 3], 2: enum Option<i64>, 3: Option::None (empty), 4: Option::Some
    (mir_dbg.mir-debug-sink-push-dwarf-type! dbg-sink 0x24 8 5 "i64")
    (mir_dbg.mir-debug-sink-push-dwarf-type! dbg-sink 0x01 24 0 "(Array i64 3)")
    (mir_dbg.mir-debug-sink-push-dwarf-member! dbg-sink 0 3 "")
    (mir_dbg.mir-debug-sink-push-dwarf-type! dbg-sink 0x33 16 0 "Option")
    (mir_dbg.mir-debug-sink-push-dwarf-member! dbg-sink 3 0 "None")
    (mir_dbg.mir-debug-sink-push-dwarf-member! dbg-sink 4 1 "Some")
    (mir_dbg.mir-debug-sink-push-dwarf-type! dbg-sink 0x13 16 0 "Option::None")
    (mir_dbg.mir-debug-sink-push-dwarf-type! dbg-sink 0x13 16 0 "Option::Some")
    (mir_dbg.mir-debug-sink-push-dwarf-member! dbg-sink 0 8 "_0")
    (let
      [body-asm
        ".text
    .globl scoped_fn
    .type scoped_fn,@function
scoped_fn:
    .cfi_startproc
    .tl_dwarf_function 1, \"scoped_fn\"
    .tl_dwarf_scope -1
    .tl_dwarf_scope 0
    .tl_dwarf_variable 0, 1, 1, 5, -32, 0, 0, \"xs\"
    .tl_dwarf_variable 1, 2, 1, 7, -48, -40, 0, \"opt\"
    .tl_dwarf_variable 1, 0, 1, 8, 0, 0, 0, \"moved\"
    .loc 1 4 1
    pushq %rbp
    .cfi_def_cfa_offset 16
    .cfi_offset %rbp, -16
    movq %rsp, %rbp
    .cfi_def_cfa_register %rbp
    .tl_dwarf_home
    .tl_dwarf_scope_begin 0
    .tl_dwarf_var_live 0
    .loc 1 5 3
    nop
    .tl_dwarf_scope_begin 1
    .tl_dwarf_var_live 1
    .loc 1 7 5
    nop
    .tl_dwarf_var_dead 1
    .tl_dwarf_scope_end 1
    .loc 1 9 3
    nop
    .tl_dwarf_scope_end 0
    leave
    ret
    .cfi_endproc
    .size scoped_fn, . - scoped_fn
"]
      [unit-out
        (mir_obj.mir-data-sink-finish
          sink
          (text_buf.append (text_buf.empty) (string.copy (& body-asm))))]
      [legacy-text
        (str_cat.str-cat
          "    .file 1 \"src/locals.tl\"\n"
          (mir_dbg.mir-debug-dwarf-macros)
          "    .tl_dwarf_unit 1
    .tl_dwarf_type 36, 8, 5, \"i64\"
    .tl_dwarf_type 1, 24, 0, \"(Array i64 3)\"
    .tl_dwarf_member 0, 3, \"\"
    .tl_dwarf_type 51, 16, 0, \"Option\"
    .tl_dwarf_member 3, 0, \"None\"
    .tl_dwarf_member 4, 1, \"Some\"
    .tl_dwarf_type 19, 16, 0, \"Option::None\"
    .tl_dwarf_type 19, 16, 0, \"Option::Some\"
    .tl_dwarf_member 0, 8, \"_0\"
"
          body-asm)]
      [direct
        (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) false))]
      [legacy
        (unwrap-object
          (linux_asm.assemble-linux-x64-object (& legacy-text) false))]
      (test.assert-true
        (string.eq (& direct.bytes) (& legacy.bytes))
        "Linux ELF64 DWARF v5 locals, scopes, arrays, and variant_part enums must match text assembly byte-for-byte"))))

(test
  mir-debug-linux-elf64-dwarf-v4-byte-parity
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [dbg-sink (mir_obj.mir-data-sink-debug sink)]
    (mir_dbg.mir-debug-sink-push-file! dbg-sink "math.tl")
    (let
      [body-asm
        ".text
    .globl f
    .type f,@function
f:
    .loc 1 3 7
    .cfi_startproc
    pushq %rbp
    .cfi_def_cfa_offset 16
    .cfi_offset %rbp, -16
    .loc 1 4 1
    popq %rbp
    ret
    .cfi_endproc
    .size f, . - f
"]
      [unit-out
        (mir_obj.mir-data-sink-finish
          sink
          (text_buf.append (text_buf.empty) (string.copy (& body-asm))))]
      [legacy-text (str_cat.str-cat "    .file 1 \"math.tl\"\n" body-asm)]
      [direct
        (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) false))]
      [legacy
        (unwrap-object
          (linux_asm.assemble-linux-x64-object (& legacy-text) false))]
      (test.assert-true
        (string.eq (& direct.bytes) (& legacy.bytes))
        "Linux ELF64 DWARF v4 direct file metadata must match the same input assembled from text byte-for-byte"))))

(test
  mir-debug-windows-coff64-codeview-byte-parity
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    [dbg-sink (mir_obj.mir-data-sink-debug sink)]
    (mir_dbg.mir-debug-sink-set-cv-stringtable! dbg-sink)
    (mir_dbg.mir-debug-sink-push-file! dbg-sink "a.tl")
    (mir_dbg.mir-debug-sink-push-file! dbg-sink "")
    (mir_dbg.mir-debug-sink-push-file! dbg-sink "sub\\b.tl")
    (mir_dbg.mir-debug-sink-push-cv-function-id! dbg-sink 0)
    (mir_dbg.mir-debug-sink-push-cv-function-id! dbg-sink 1)
    (mir_dbg.mir-debug-sink-push-cv-function-id! dbg-sink 2)
    (mir_dbg.mir-debug-sink-set-cv-checksums! dbg-sink)
    (let
      [body-asm
        ".text
    .globl f0
f0:
    .cv_loc 0 1 10 2
    nop
    .cv_loc 0 3 11 4
    ret
.Lcv_func_end_0:
    .pushsection .debug$S,\"dr\"
    .cv_linetable 0, f0, .Lcv_func_end_0
    .popsection
    .globl f2
f2:
    .cv_loc 2 1 20 1
    ret
.Lcv_func_end_2:
    .pushsection .debug$S,\"dr\"
    .cv_linetable 2, f2, .Lcv_func_end_2
    .popsection
"]
      [unit-out
        (mir_obj.mir-data-sink-finish
          sink
          (text_buf.append (text_buf.empty) (string.copy (& body-asm))))]
      [legacy-text
        (str_cat.str-cat
          "    .section .debug$S,\"dr\"
    .long 4
    .cv_stringtable
    .cv_file 1 \"a.tl\"
    .cv_file 2 \"\"
    .cv_file 3 \"sub\\\\b.tl\"
    .cv_func_id 0
    .cv_func_id 1
    .cv_func_id 2
    .text
"
          body-asm
          "    .section .debug$S,\"dr\"
    .cv_filechecksums
    .text
")]
      [direct
        (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) false))]
      [legacy
        (unwrap-object
          (windows_asm.assemble-windows-x64-object (& legacy-text) false))]
      [direct-ar
        (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) true))]
      [legacy-ar
        (unwrap-object
          (windows_asm.assemble-windows-x64-object (& legacy-text) true))]
      (test.assert-true
        (string.eq (& direct.bytes) (& legacy.bytes))
        "Windows COFF64 CodeView direct metadata must match the same input assembled from text byte-for-byte")
      (test.assert-true
        (string.eq (& direct-ar.bytes) (& legacy-ar.bytes))
        "Windows COFF64 archive CodeView direct metadata must match the same input assembled from text byte-for-byte"))))

(test
  mir-debug-validation-errors
  ;; Invalid DWARF primary file out of range
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [dbg-sink (mir_obj.mir-data-sink-debug sink)]
    (mir_dbg.mir-debug-sink-push-file! dbg-sink "only.tl")
    (mir_dbg.mir-debug-sink-set-dwarf-primary-file! dbg-sink 2)
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (expect-err
        (mir_obj.mir-object-unit-assemble (& u) false)
        "Out-of-range DWARF primary file must be rejected")))
  ;; DWARF type without primary file
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [dbg-sink (mir_obj.mir-data-sink-debug sink)]
    (mir_dbg.mir-debug-sink-push-file! dbg-sink "only.tl")
    (mir_dbg.mir-debug-sink-push-dwarf-type! dbg-sink 0x24 8 5 "i64")
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (expect-err
        (mir_obj.mir-object-unit-assemble (& u) false)
        "DWARF type without primary file must be rejected")))
  ;; Invalid CodeView function ID order
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    [dbg-sink (mir_obj.mir-data-sink-debug sink)]
    (mir_dbg.mir-debug-sink-set-cv-stringtable! dbg-sink)
    (mir_dbg.mir-debug-sink-push-cv-function-id! dbg-sink 1)
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (expect-err
        (mir_obj.mir-object-unit-assemble (& u) false)
        "Non-sequential CodeView function ID must be rejected")))
  ;; CodeView checksums without stringtable
  (let
    [sink (mir_obj.mir-data-sink-new true false)]
    [dbg-sink (mir_obj.mir-data-sink-debug sink)]
    (mir_dbg.mir-debug-sink-set-cv-checksums! dbg-sink)
    (let
      [u (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      (expect-err
        (mir_obj.mir-object-unit-assemble (& u) false)
        "CodeView checksums without stringtable must be rejected"))))

;; --- Object readers for the debug-metadata equivalence checks -------------
(defstruct ElfView
  (sections (__tl_dyn-array elf_reader.ElfSection))
  (symbols (__tl_dyn-array elf_reader.ElfSymbol))
  (relocations (__tl_dyn-array elf_reader.ElfRelocation)))

(define (elf-view [obj : (& str)]) : ElfView
  (let
    [bytes (buf.to-array (buf.from-string (string.copy obj)))]
    [request
      (elf_reader.ElfReadRequest
        (elf_reader.ElfIdentity 1 2)
        (elf_reader.default-limits))]
    (match (elf_reader.read-object (& bytes) (& request))
      [(ReadFailed _) (io.panic "ELF reader rejected debug object")]
      [(ReadObject parsed)
        (for [i (iterator.range 0 (array-length parsed.sections))]
          (test.assert-i64-eq
            (array-ref parsed.sections i).id.index
            i
            "ELF sections are read in index order"))
        (ElfView parsed.sections parsed.symbols parsed.relocations)])))

(define (elf-section [obj : (& str)] [view : (& ElfView)] [wanted : (& str)]) : i64
  (for [i (iterator.range 0 (array-length view.sections))]
    (let
      [name (array-ref view.sections i).name]
      (when
        (string.eq (& (string.substring obj name.offset name.size)) wanted)
        (return i))))
  (io.panic "missing ELF section"))

(define (elf-section-bytes [obj : (& str)] [name : (& str)]) : String
  (let
    [view (elf-view obj)]
    [section : i64 (elf-section obj (& view) name)]
    (string.substring
      obj
      (elf-section-offset (& view) section)
      (cast (array-ref view.sections section).size : i64))))

(define (elf-section-offset [view : (& ElfView)] [section : i64]) : i64
  (cast (array-ref view.sections section).file-offset : i64))

(define (elf-function-offset
  [obj : (& str)]
  [view : (& ElfView)]
  [wanted : (& str)]) : i64
  (for [i (iterator.range 0 (array-length view.symbols))]
    (let
      [name (array-ref view.symbols i).name]
      (when
        (string.eq (& (string.substring obj name.offset name.size)) wanted)
        (return (cast (array-ref view.symbols i).value : i64)))))
  (io.panic "missing ELF function"))

;; The place the relocation at `offset` of `section` resolves to, packed as
;; `section << 32 | offset`.
(define (elf-reloc-target [view : (& ElfView)] [section : i64] [offset : i64]) : i64
  (let
    [r : i64 -1]
    (for [i (iterator.range 0 (array-length view.relocations))]
      (when
        (and
          (= (array-ref view.relocations i).target.index section)
          (= (cast (array-ref view.relocations i).offset : i64) offset))
        (set! r i)))
    (test.assert-true (>= r 0) "ELF relocation is present")
    (let
      [symbol : i64 (array-ref view.relocations r).symbol.offset]
      [addend : i64 (array-ref view.relocations r).addend]
      (for [k (iterator.range 0 (array-length view.symbols))]
        (let
          [defined : i64
            (match (array-ref view.symbols k).section
              [(DefinedSection id) id.index]
              [_ -1])]
          (when
            (and (= (array-ref view.symbols k).id.offset symbol) (>= defined 0))
            (return
              (bit-or
                (shl defined 32)
                (+ (cast (array-ref view.symbols k).value : i64) addend))))))))
  (io.panic "missing ELF relocation"))

;; The function symbol of `section` that holds `offset` (that starts at it
;; when `start?`).
(define (elf-fn-at
  [obj : (& str)]
  [view : (& ElfView)]
  [target : i64]
  [start? : bool]) : String
  (let
    [section : i64 (shr target 32)]
    [offset : i64 (bit-and target 0xffffffff)]
    (for [i (iterator.range 0 (array-length view.symbols))]
      (let
        [s (& (array-ref view.symbols i))]
        [value : i64 (cast s.value : i64)]
        (when
          (and
            (match s.symbol-type
              [(FunctionSymbol) true]
              [_ false])
            (match s.section
              [(DefinedSection id) (= id.index section)]
              [_ false])
            (if start?
              (= offset value)
              (and (>= offset value) (< offset (+ value (cast s.size : i64))))))
          (return (string.substring obj s.name.offset s.name.size)))))
    "?"))

(define (elf-text
  [obj : (& str)]
  [view : (& ElfView)]
  [target : i64]
  [len : i64]) : String
  (string.substring
    obj
    (+ (elf-section-offset view (shr target 32)) (bit-and target 0xffffffff))
    len))

(define (uleb [obj : (& str)] [at : (&mut i64)]) : i64
  (let
    [v : i64 0]
    [shift : i64 0]
    (while true
      (let
        [byte (layout.compiler-object-layout-u8-at obj (deref at))]
        (set! (deref at) (+ (deref at) 1))
        (set! v (bit-or v (shl (bit-and byte 0x7f) shift)))
        (+= shift 7)
        (when (< byte 0x80) (break))))
    v))

(define (sleb [obj : (& str)] [at : (&mut i64)]) : i64
  (let
    [start : i64 (deref at)]
    [v : i64 (uleb obj at)]
    [bits : i64 (* 7 (- (deref at) start))]
    (if (!=
      0
      (bit-and (layout.compiler-object-layout-u8-at obj (- (deref at) 1)) 0x40))
      (- v (shl 1 bits))
      v)))

(define (c-string [obj : (& str)] [at : i64]) : String
  (let
    [end : i64 at]
    (while (!= (layout.compiler-object-layout-u8-at obj end) 0)
      (+= end 1))
    (string.substring obj at (- end at))))

;; A `.debug_line` row: the place it starts (`section << 32 | offset`), its
;; file index, line and column.
(defstruct LineRow
  (address i64)
  (file i64)
  (line i64)
  (col i64))

(import (vector.vector LineRow core) as line_rows)

(defstruct LineTable
  (files names.Vec)
  (rows line_rows.Vec))

;; Decode a `.debug_line` program with the standard opcodes the assembler
;; writes: DWARF 3, or DWARF 5 for a unit with subprograms. `files` holds the
;; file names by index; DWARF 3 has no file 0.
(define (decode-line-rows [obj : (& str)] [view : (& ElfView)]) : LineTable
  (let
    [section : i64 (elf-section obj view ".debug_line")]
    [base : i64 (elf-section-offset view section)]
    [end : i64 (+ base (+ 4 (layout.compiler-object-layout-u32-at obj base)))]
    [version : i64 (layout.compiler-object-layout-u16-at obj (+ base 4))]
    ;; DWARF 5 puts the address and segment selector sizes before the header
    ;; length, and an operation count behind the minimum instruction length.
    [length-at : i64
      (+
        base
        (if (= version 5)
          8
          6))]
    [opcode-base-at : i64
      (+
        length-at
        (if (= version 5)
          9
          8))]
    [at : i64
      (+
        opcode-base-at
        (layout.compiler-object-layout-u8-at obj opcode-base-at))]
    [files : names.Vec (names.new)]
    [rows : line_rows.Vec (line_rows.new)]
    [address : i64 0]
    [file : i64 1]
    [line : i64 1]
    [col : i64 0]
    (if (= version 5)
      ;; One directory, then the files, each a DW_LNCT_path / DW_FORM_string.
      (for [table (iterator.range 0 2)]
        (test.assert-i64-eq
          (layout.compiler-object-layout-u16-at obj at)
          0x0101
          "one path per line table entry")
        (test.assert-i64-eq
          (layout.compiler-object-layout-u8-at obj (+ at 2))
          8
          "inline line table paths")
        (+= at 3)
        (let
          [count : i64 (uleb obj (&mut at))]
          (for [_ (iterator.range 0 count)]
            (let
              [name (c-string obj at)]
              (+= at (+ 1 (string.string-length (& name))))
              (when (= table 1) (names.push-ref! (&mut files) name))))))
      (begin
        (test.assert-i64-eq version 3 "line table is DWARF 3")
        (names.push-ref! (&mut files) "")
        ;; include_directories, then file_names (name, directory, time, size).
        (while (!= (layout.compiler-object-layout-u8-at obj at) 0)
          (+= at (+ 1 (string.string-length (& (c-string obj at))))))
        (+= at 1)
        (while (!= (layout.compiler-object-layout-u8-at obj at) 0)
          (let
            [name (c-string obj at)]
            (+= at (+ 1 (string.string-length (& name))))
            (names.push-ref! (&mut files) name)
            (uleb obj (&mut at))
            (uleb obj (&mut at))
            (uleb obj (&mut at))
            unit))))
    (set!
      at
      (+ (+ length-at 4) (layout.compiler-object-layout-u32-at obj length-at)))
    (while (< at end)
      (let
        [op (layout.compiler-object-layout-u8-at obj at)]
        (+= at 1)
        (cond
          [(= op 0)
            (let
              [len : i64 (uleb obj (&mut at))]
              [sub (layout.compiler-object-layout-u8-at obj at)]
              (cond
                [(= sub 1)
                  (set! address 0)
                  (set! file 1)
                  (set! line 1)
                  (set! col 0)]
                [(= sub 2)
                  (set!
                    address
                    (elf-reloc-target view section (- (+ at 1) base)))]
                [else (io.panic "unexpected DWARF extended line opcode")])
              (+= at len))]
          [(= op 1)
            (line_rows.push-ref! (&mut rows) (LineRow address file line col))]
          [(= op 2) (+= address (uleb obj (&mut at)))]
          [(= op 3) (+= line (sleb obj (&mut at)))]
          [(= op 4) (set! file (uleb obj (&mut at)))]
          [(= op 5) (set! col (uleb obj (&mut at)))]
          [(or (= op 6) (= op 10)) unit]
          [else (io.panic "unexpected DWARF line opcode")])))
    (LineTable files rows)))

(define (row-word [obj : (& str)] [row : i64] [k : i64]) : i64
  (layout.compiler-object-layout-u32-at obj (+ row k)))

(define (listed? [names-in : (& names.Vec)] [name : (& str)]) : bool
  (for [n names-in]
    (when (string.eq n name) (return true)))
  false)

;; The debug metadata a function set's object records: `lines` holds one
;; "fn file:line:col" entry per line-table row, `files` its "fn file"
;; projection and `rows` one "fn name path:line:col" entry per backtrace-map
;; row.
(defstruct DebugFacts
  (lines names.Vec)
  (files names.Vec)
  (rows names.Vec))

(define (debug-facts-new) : DebugFacts
  (DebugFacts (names.new) (names.new) (names.new)))

(define (push-line-fact!
  [facts : (&mut DebugFacts)]
  [owner : (& str)]
  [file : (& str)]
  [line : i64]
  [col : i64]) : unit
  (names.push-ref!
    (&mut facts.files)
    (str_cat.str-cat (string.copy owner) " " (string.copy file)))
  (names.push-ref!
    (&mut facts.lines)
    (str_cat.str-cat
      (string.copy owner)
      " "
      (string.copy file)
      ":"
      (string.int->string line)
      ":"
      (string.int->string col))))

(define (has-prefix? [facts : (& names.Vec)] [prefix : (& str)]) : bool
  (for [f facts]
    (when (string.is-string-prefix-at f prefix 0) (return true)))
  false)

;; Whether function `sym` has a line row whose place ends in `place`.
(define (has-line? [lines : (& names.Vec)] [sym : (& str)] [place : (& str)]) : bool
  (let
    [prefix (str_cat.str-cat (string.copy sym) " ")]
    [size : i64 (string.string-length place)]
    (for [f lines]
      (let
        [at : i64 (- (string.string-length f) size)]
        (when
          (and
            (> at 0)
            (string.is-string-prefix-at f (& prefix) 0)
            (string.is-string-prefix-at f place at))
          (return true))))
    false))

;; `text` from `at` up to the first `stop`, or to its end.
(define (part [text : (& str)] [at : i64] [stop : char]) : String
  (let
    [end : i64 at]
    (while (and
      (< end (string.string-length text))
      (!= (string.string-ref text end) stop))
      (+= end 1))
    (string.substring text at (- end at))))

;; `want` has one line per function of the test's own source: its backtrace-map
;; row, ` | ` and the places its line rows must include. More rows are fine, one
;; wherever the code of an IR location starts, but only in the source or in the
;; core macros it uses. `rows` counts the backtrace-map rows of the whole
;; program; each that has a place stands at a line row of its function.
(define (assert-debug-facts!
  [facts : (& DebugFacts)]
  [want : (& str)]
  [rows : i64]) : unit
  (let
    [at : i64 0]
    [own : i64 0]
    (test.assert-i64-eq facts.rows.len rows "backtrace-map rows")
    (for [row (& facts.rows)]
      (let
        [sym (part row 0 ' ')]
        [name (part row (+ (string.string-length (& sym)) 1) ' ')]
        [place : i64
          (+ (string.string-length (& sym)) (string.string-length (& name)) 2)]
        (unless
          (string.is-string-prefix-at row ":0:0" place)
          (test.assert-true
            (has-line?
              (& facts.lines)
              (& sym)
              (&
                (string.substring
                  row
                  place
                  (- (string.string-length row) place))))
            (str_cat.str-cat "no line row at the start of " sym)))
        (when
          (string.is-string-prefix-at row "debug_parity.tl:" place)
          (+= own 1))))
    (while (< at (string.string-length want))
      (let
        [line (part want at '\n')]
        [row (part (& line) 0 '|')]
        [sym (part (& line) 0 ' ')]
        [k : i64 (+ (string.string-length (& row)) 2)]
        (-= own 1)
        (test.assert-true
          (listed?
            (& facts.rows)
            (&
              (string.substring (& row) 0 (- (string.string-length (& row)) 1))))
          (str_cat.str-cat "backtrace-map row " (string.copy (& row))))
        (while (< k (string.string-length (& line)))
          (let
            [place (part (& line) k ' ')]
            (+= k (+ (string.string-length (& place)) 1))
            (test.assert-true
              (has-line?
                (& facts.lines)
                (& sym)
                (& (str_cat.str-cat "debug_parity.tl:" (string.copy (& place)))))
              (str_cat.str-cat (string.copy (& sym)) " line row " place))))
        (for [f (& facts.files)]
          (when
            (string.is-string-prefix-at
              f
              (& (str_cat.str-cat (string.copy (& sym)) " "))
              0)
            (test.assert-true
              (or
                (string.contains f "debug_parity.tl")
                (string.contains f "core_macros.tl"))
              (str_cat.str-cat "line row outside the source: " (string.copy f)))))
        (+= at (+ (string.string-length (& line)) 1))))
    (test.assert-i64-eq
      own
      0
      "functions of the source with a backtrace-map row")))

;; ELF: the (function, file, line, column) set of the `.debug_line` rows and
;; the backtrace-map rows (function, name, path, line, column) of `fns`.
(define (elf-debug-facts [obj : (& str)] [fns : (& names.Vec)]) : DebugFacts
  (let
    [view (elf-view obj)]
    [table (decode-line-rows obj (& view))]
    [facts (debug-facts-new)]
    [map : i64 (elf-section obj (& view) "tl_backtrace_map_data")]
    [map-base : i64 (elf-section-offset (& view) map)]
    [map-size : i64 (cast (array-ref view.sections map).size : i64)]
    (for [ri (iterator.range 0 table.rows.len)]
      (let
        [row : LineRow (array-ref table.rows.slots ri)]
        [owner (elf-fn-at obj (& view) row.address false)]
        (when
          (listed? fns (& owner))
          (push-line-fact!
            (&mut facts)
            (& owner)
            (& (names.get (& table.files) row.file "?"))
            row.line
            row.col))))
    (for [r (iterator.range 0 (/ map-size 64))]
      (let
        [at : i64 (* r 64)]
        [owner (elf-fn-at obj (& view) (elf-reloc-target (& view) map at) true)]
        (when
          (listed? fns (& owner))
          (names.push-ref!
            (&mut facts.rows)
            (str_cat.str-cat
              owner
              " "
              (elf-text
                obj
                (& view)
                (elf-reloc-target (& view) map (+ at 16))
                (row-word obj (+ map-base at) 24))
              " "
              (elf-text
                obj
                (& view)
                (elf-reloc-target (& view) map (+ at 32))
                (row-word obj (+ map-base at) 40))
              ":"
              (string.int->string (row-word obj (+ map-base at) 48))
              ":"
              (string.int->string (row-word obj (+ map-base at) 56)))))))
    facts))

;; The call frame that the FDE at `fde` describes `at` bytes into its code:
;; 10000 * CFA register + 100 * CFA offset + words from the CFA down to the
;; saved %rbp (0: the caller's value is in the register).
(define (frame-at [obj : (& str)] [fde : i64] [at : i64]) : i64
  (let
    [p : i64 (+ fde 17)]
    [end : i64 (+ (+ fde 4) (layout.compiler-object-layout-u32-at obj fde))]
    [pc : i64 0]
    [reg : i64 7]
    [offset : i64 8]
    [rbp : i64 0]
    (while (< p end)
      (let
        [op : i64 (layout.compiler-object-layout-u8-at obj p)]
        ;; Only an advance by 64 and more and the rules 13, 14 and 128 up have
        ;; an operand; all of them fit one byte but for advance_loc2.
        [v : i64
          (if (or (< op 64) (= (shr op 6) 2))
            (layout.compiler-object-layout-u8-at obj (+ p 1))
            0)]
        (cond
          [(= op 0) (return (+ (* 10000 reg) (+ (* 100 offset) rbp)))]
          [(= (shr op 6) 1) (+= pc (bit-and op 63))]
          [(= op 2) (+= pc v)]
          [(= op 3)
            (+= p 1)
            (+=
              pc
              (+ v (shl (layout.compiler-object-layout-u8-at obj (+ p 1)) 8)))]
          [(= op 13) (set! reg v)]
          [(= op 14) (set! offset v)]
          [(= op 134) (set! rbp v)]
          [(= op 198) (set! rbp 0)]
          [else (test.assert-true (>= op 128) "unexpected frame instruction")])
        (when (> pc at) (break))
        (+=
          p
          (if (or (< op 64) (= (shr op 6) 2))
            2
            1))))
    (+ (* 10000 reg) (+ (* 100 offset) rbp))))

;; Every debug MIR frame starts with push %rbp and mov %rsp, %rbp: once, at the
;; start of the function, or `late` times behind code without a frame if that is
;; not -1. Up to the first the CFA is rsp+8 and rbp the caller's. After the push
;; the CFA is rsp+16 and saved rbp is at CFA-16. Three bytes later the CFA must
;; follow rbp, before any stack adjustment.
(define (check-frame-setup!
  [name : (& str)]
  [code : (& str)]
  [obj : (& str)]
  [fde : i64]
  [late : i64]) : unit
  (let
    [found : i64 0]
    (for [at (iterator.range 0 (- (string.string-length code) 3))]
      (when
        (= found 0)
        (test.assert-i64-eq
          (frame-at obj fde at)
          70800
          "the caller's frame up to the prologue"))
      (when
        (= (layout.compiler-object-layout-u32-at code at) 0xe5894855)
        (+= found 1)
        (test.assert-true
          (= (> at 0) (>= late 0))
          "push rbp and establish the frame pointer")
        (test.assert-i64-eq
          (frame-at obj fde at)
          70800
          "the caller's frame at each prologue")
        (for [i (iterator.range 1 4)]
          (test.assert-i64-eq
            (frame-at obj fde (+ at i))
            71602
            "CFA and saved rbp after the push"))
        (test.assert-i64-eq
          (frame-at obj fde (+ at 4))
          61602
          "CFA follows the frame pointer after the prologue")))
    (test.assert-i64-eq
      found
      (if (>= late 0)
        late
        1)
      (str_cat.str-cat "prologues of " (string.copy name)))))

;; The `n` of an entry `name=n` in `late`: the function sets up its frame late,
;; `n` times. Without an entry -1.
(define (late-count [late : (& str)] [name : (& str)]) : i64
  (for [n (iterator.range 0 3)]
    (when
      (string.contains
        late
        (& (str_cat.str-cat (string.copy name) "=" (string.int->string n))))
      (return n)))
  -1)

;; ELF: each of `fns` has exactly one `.eh_frame` FDE over its code, and that
;; FDE covers exactly [sym, sym + size).
(define (elf-check-fn-frames!
  [obj : (& str)]
  [fns : (& names.Vec)]
  [late : (& str)]) : unit
  (let
    [view (elf-view obj)]
    [eh : i64 (elf-section obj (& view) ".eh_frame")]
    [base : i64 (elf-section-offset (& view) eh)]
    [size : i64 (cast (array-ref view.sections eh).size : i64)]
    (for [name fns]
      (let
        [start : i64 -1]
        [len : i64 0]
        [covering : i64 0]
        [at : i64 0]
        (for [i (iterator.range 0 (array-length view.symbols))]
          (let
            [s (& (array-ref view.symbols i))]
            (when
              (string.eq
                (& (string.substring obj s.name.offset s.name.size))
                name)
              (match s.section
                [(DefinedSection id)
                  (set! start (bit-or (shl id.index 32) (cast s.value : i64)))]
                [_ unit])
              (set! len (cast s.size : i64)))))
        (test.assert-true (>= start 0) "MIR function symbol is defined")
        (while (< at size)
          (let
            [record : i64
              (layout.compiler-object-layout-u32-at obj (+ base at))]
            (when (= record 0) (break))
            (unless
              (= (layout.compiler-object-layout-u32-at obj (+ base (+ at 4))) 0)
              (let
                [begin : i64 (elf-reloc-target (& view) eh (+ at 8))]
                [range : i64
                  (layout.compiler-object-layout-u32-at obj (+ base (+ at 12)))]
                (when
                  (and
                    (= (shr begin 32) (shr start 32))
                    (< begin (+ start len))
                    (> (+ begin range) start))
                  (+= covering 1)
                  (test.assert-i64-eq begin start "FDE starts at the function")
                  (test.assert-i64-eq range len "FDE ends at the function end")
                  (check-frame-setup!
                    name
                    (& (elf-text obj (& view) start len))
                    obj
                    (+ base at)
                    (late-count late name)))))
            (+= at (+ 4 record))))
        (test.assert-i64-eq covering 1 "one FDE covers each MIR function")))))

;; CodeView subsections of `kind` in the `.debug$S` bytes [start, start+size).
(define (cv-subsections
  [bytes : (& str)]
  [start : i64]
  [size : i64]
  [kind : i64]) : ints.Vec
  (let
    [out : ints.Vec (ints.new)]
    [at : i64 (+ start 4)]
    (while (< at (+ start size))
      (when
        (= (layout.compiler-object-layout-u32-at bytes at) kind)
        (ints.push-ref! (&mut out) at))
      (set!
        at
        (+
          at
          (+
            8
            (bit-and
              (+ (layout.compiler-object-layout-u32-at bytes (+ at 4)) 3)
              -4)))))
    out))

;; The primary symbol (ordinal) of the COFF relocation at `offset` of section
;; `index`.
(define (coff-reloc-symbol
  [o : (& cor.CoffObject)]
  [index : i64]
  [offset : i64]) : i64
  (let
    [first : i64 (array-ref o.sections.slots index).first-relocation]
    (for [r
      (iterator.range
        first
        (+ first (array-ref o.sections.slots index).relocation-count))]
      (when
        (= (array-ref o.relocations.slots r).offset offset)
        (return (cor.primary-at o (array-ref o.relocations.slots r).symbol))))
    (io.panic "missing COFF relocation")))

(define (coff-reloc-name [o : (& cor.CoffObject)] [index : i64] [offset : i64]) : String
  (string.copy
    (& (array-ref o.symbols.slots (coff-reloc-symbol o index offset)).name)))

;; The text a COFF row word at `offset` of section `index` points at.
(define (coff-text
  [bytes : (& str)]
  [o : (& cor.CoffObject)]
  [index : i64]
  [offset : i64]
  [len : i64]) : String
  (let
    [target : i64 (coff-reloc-symbol o index offset)]
    [section : i64 (- (array-ref o.symbols.slots target).section 1)]
    (string.substring
      bytes
      (+
        (array-ref o.sections.slots section).offset
        (+
          (array-ref o.symbols.slots target).value
          (layout.compiler-object-layout-u32-at
            bytes
            (+ (array-ref o.sections.slots index).offset offset))))
      len)))

;; COFF: the (function, file, line, column) set of the CodeView F2 line rows
;; and the backtrace-map rows (function, name, path, line, column) of `fns`.
(define (coff-debug-facts [obj : (& str)] [fns : (& names.Vec)]) : DebugFacts
  (let
    [data (buf.to-array (buf.from-string (string.copy obj)))]
    [facts (debug-facts-new)]
    (match (cor.read (& data) (& (cor.default-limits)))
      [(Object o)
        (for [i (iterator.range 0 o.sections.len)]
          (let
            [s (& (array-ref o.sections.slots i))]
            (when
              (string.eq (& s.name) ".debug$S")
              (let
                [strings : ints.Vec (cv-subsections obj s.offset s.size 0xf3)]
                [checksums : ints.Vec (cv-subsections obj s.offset s.size 0xf4)]
                [tables : ints.Vec (cv-subsections obj s.offset s.size 0xf2)]
                (for [t (iterator.range 0 tables.len)]
                  (let
                    [f2 : i64 (array-ref tables.slots t)]
                    [owner (coff-reloc-name (& o) i (- (+ f2 8) s.offset))]
                    [columns? : bool
                      (!=
                        0
                        (bit-and
                          (layout.compiler-object-layout-u16-at obj (+ f2 14))
                          1))]
                    [at : i64 (+ f2 20)]
                    [end : i64
                      (+
                        f2
                        (+
                          8
                          (layout.compiler-object-layout-u32-at obj (+ f2 4))))]
                    (while (< at end)
                      (let
                        [file
                          (c-string
                            obj
                            (+
                              (+ (array-ref strings.slots 0) 8)
                              (layout.compiler-object-layout-u32-at
                                obj
                                (+
                                  (+ (array-ref checksums.slots 0) 8)
                                  (layout.compiler-object-layout-u32-at obj at)))))]
                        [n : i64
                          (layout.compiler-object-layout-u32-at obj (+ at 4))]
                        (for [k (iterator.range 0 n)]
                          (when
                            (listed? fns (& owner))
                            (push-line-fact!
                              (&mut facts)
                              (& owner)
                              (& file)
                              (bit-and
                                (layout.compiler-object-layout-u32-at
                                  obj
                                  (+ at (+ 16 (* k 8))))
                                0xffffff)
                              (if columns?
                                (layout.compiler-object-layout-u16-at
                                  obj
                                  (+ at (+ 12 (+ (* n 8) (* k 4)))))
                                0))))
                        (+=
                          at
                          (layout.compiler-object-layout-u32-at obj (+ at 8)))))))))
            (when
              (string.eq (& s.name) ".rdata$TLBTM")
              (for [r (iterator.range 0 (/ s.size 64))]
                (let
                  [at : i64 (* r 64)]
                  [owner (coff-reloc-name (& o) i at)]
                  (when
                    (listed? fns (& owner))
                    (names.push-ref!
                      (&mut facts.rows)
                      (str_cat.str-cat
                        owner
                        " "
                        (coff-text
                          obj
                          (& o)
                          i
                          (+ at 16)
                          (row-word obj (+ s.offset at) 24))
                        " "
                        (coff-text
                          obj
                          (& o)
                          i
                          (+ at 32)
                          (row-word obj (+ s.offset at) 40))
                        ":"
                        (string.int->string (row-word obj (+ s.offset at) 48))
                        ":"
                        (string.int->string (row-word obj (+ s.offset at) 56))))))))))]
      [_ (io.panic "COFF reader rejected debug object")])
    facts))

;; The program entry and the typed runtime functions of Linux have no source.
(define (linux-runtime-symbol? [symbol : (& str)]) : bool
  (or
    (string.eq symbol "_tl_start")
    (string.eq symbol "tl_linux_clone")
    (string.eq symbol "tl_array_zero")
    (string.is-string-prefix-at symbol "tl_mem" 0)
    (string.is-string-prefix-at symbol "tl_thread_" 0)
    (string.is-string-prefix-at symbol "tl_backtrace_" 0)))

(define (check-debug-source!
  [source : (& str)]
  [target : be_state.CompilerBackendTarget]
  [level : i64]
  [mir-count : i64]
  [want : (& str)]
  [rows : i64]
  [late : (& str)]) : unit
  (let
    [unoptimized? : bool (= level 0)]
    [coff? : bool (be_state.compiler-backend-target-coff? target)]
    [request : lower.CompilerLowerRequest
      (lower.compiler-lower-request
        (backend.compiler-backend-lower-mode-for-target
          target
          (be_state.CompilerBackendMode.Scalar)))]
    (set! request.executable true)
    (set! request.debug-info true)
    (let
      [mir-fns : names.Vec (names.new)]
      [direct-bytes : String
        (match (lower.lower-compiler-source-with-request
          "debug_parity.tl"
          (string.copy source)
          (& request))
          [(Ok prog spans owner)
            (let
              [pools (ast.ast-node-pool-reader-context-current)]
              [ps (profile_state.compiler-profile-state-new)]
              [bs
                (be_state.compiler-backend-state-new
                  (ci.intern-compat-state-capture-active))]
              (be_state.compiler-backend-state-set-opt-level! bs level)
              (when
                (and (not coff?) unoptimized?)
                (be_state.compiler-backend-state-set-debug-formals!
                  bs
                  (lower.compiler-lower-state-debug-formals owner)
                  (be_state.CompilerBackendDebugTypes.Graph
                    (lower.compiler-lower-state-debug-type-graph owner))
                  (be_state.compiler-backend-debug-bindings-index
                    (lower.compiler-lower-state-debug-bindings owner))))
              (let
                [mir-out
                  (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                    bs
                    pools
                    prog
                    target
                    (be_state.CompilerBackendMode.Scalar)
                    spans
                    (not coff?)
                    false
                    ps)
                    [(Ok u) u]
                    [(Err _) (io.panic "mir debug emit failed")])]
                [obj
                  (unwrap-object
                    (mir_obj.mir-object-unit-assemble (& mir-out) false))]
                (when
                  unoptimized?
                  (test.assert-i64-eq
                    mir-out.fn-fallbacks.len
                    0
                    "every -O0 function lowers through MIR"))
                (for [k (iterator.range 0 mir-out.fn-units.len)]
                  (let
                    [symbol (& (array-ref mir-out.fn-units.slots k).symbol)]
                    (unless
                      (linux-runtime-symbol? symbol)
                      (names.push-ref!
                        (&mut mir-fns)
                        (mir_obj.mir-unquote-symbol symbol)))))
                (if coff?
                  (begin
                    (test.assert-true
                      mir-out.debug.cv-stringtable
                      "Windows MirDebugUnit must enable CodeView stringtable")
                    (test.assert-true
                      mir-out.debug.cv-checksums
                      "Windows MirDebugUnit must enable CodeView checksums")
                    (test.assert-true
                      (> mir-out.debug.files.len 0)
                      "Windows MirDebugUnit must record debug files")
                    (test.assert-true
                      (> mir-out.debug.cv-function-ids.len 0)
                      "Windows MirDebugUnit must record CodeView function IDs")
                    (test.assert-true
                      (not (string.contains (& mir-out.legacy-asm) ".cv_file "))
                      "Windows runtime text must omit .cv_file directives")
                    (test.assert-true
                      (not
                        (string.contains (& mir-out.legacy-asm) ".cv_func_id "))
                      "Windows runtime text must omit .cv_func_id directives")
                    (test.assert-true
                      (not
                        (string.contains
                          (& mir-out.legacy-asm)
                          ".cv_stringtable"))
                      "Windows runtime text must omit .cv_stringtable directives")
                    (test.assert-true
                      (not
                        (string.contains
                          (& mir-out.legacy-asm)
                          ".cv_filechecksums"))
                      "Windows runtime text must omit .cv_filechecksums directives"))
                  (begin
                    (test.assert-true
                      (> mir-out.debug.files.len 0)
                      "Linux MirDebugUnit must record debug files")
                    (test.assert-true
                      (not
                        (string.contains (& mir-out.legacy-asm) "    .file "))
                      "Linux runtime text must omit module .file directives")
                    (test.assert-true
                      (not
                        (string.contains
                          (& mir-out.legacy-asm)
                          ".macro .tl_dwarf_"))
                      "Linux runtime text must omit .macro .tl_dwarf_* definitions")
                    (test.assert-true
                      (not
                        (string.contains
                          (& mir-out.legacy-asm)
                          ".tl_dwarf_unit "))
                      "Linux runtime text must omit .tl_dwarf_unit directives")
                    (test.assert-true
                      (not
                        (string.contains
                          (& mir-out.legacy-asm)
                          ".tl_dwarf_type "))
                      "Linux runtime text must omit .tl_dwarf_type directives")
                    (test.assert-true
                      (not
                        (string.contains
                          (& mir-out.legacy-asm)
                          ".tl_dwarf_member "))
                      "Linux runtime text must omit .tl_dwarf_member directives")
                    (when
                      unoptimized?
                      (test.assert-true
                        (> mir-out.debug.dwarf-primary-file 0)
                        "Linux unoptimized MirDebugUnit must set DWARF primary file")
                      (test.assert-true
                        (> mir-out.debug.dwarf-types.len 0)
                        "Linux unoptimized MirDebugUnit must record DWARF types")
                      (test.assert-true
                        (> mir-out.debug.dwarf-members.len 0)
                        "Linux unoptimized MirDebugUnit must record DWARF members"))))
                ;; Debug functions run on MIR, each with its own
                ;; record (Win64 <=4-word C-entry leaf stubs, synthetic COMDAT
                ;; abort jump thunks and the Linux runtime carry none).
                (let
                  [expected-dbg : i64 0]
                  (for [k (iterator.range 0 mir-out.fn-units.len)]
                    (let
                      [fu (& (array-ref mir-out.fn-units.slots k))]
                      (unless
                        (or
                          (linux-runtime-symbol? (& fu.symbol))
                          (string.is-string-prefix-at
                            (& fu.symbol)
                            "tl_abort_thunk."
                            0)
                          (and
                            coff?
                            (< fu.seh-push-count 0)
                            (= fu.instr-len 2)
                            (=
                              (cast
                                (array-ref
                                  mir-out.fn-instrs.slots
                                  fu.instr-start).op
                                : i64)
                              mir_obj.mir-op-lea-sym)
                            (=
                              (cast
                                (array-ref
                                  mir-out.fn-instrs.slots
                                  (+ fu.instr-start 1)).op
                                : i64)
                              mir_obj.mir-op-jmp-sym)))
                        (+= expected-dbg 1))))
                  (test.assert-i64-eq
                    mir-out.debug.fns.len
                    expected-dbg
                    "every debug MIR function carries a debug record"))
                (lower.compiler-lower-arena-state-release!
                  (lower.compiler-lower-state-arenas owner))
                obj.bytes))]
          [(Err _) (io.panic "lower failed in the debug test")])]
      (test.assert-i64-eq mir-fns.len mir-count "functions lowered through MIR")
      (assert-debug-facts!
        (&
          (if coff?
            (coff-debug-facts (& direct-bytes) (& mir-fns))
            (elf-debug-facts (& direct-bytes) (& mir-fns))))
        want
        rows)
      ;; On ELF one FDE must cover exactly the code of each function.
      (unless coff? (elf-check-fn-frames! (& direct-bytes) (& mir-fns) late)))))

(test
  mir-debug-end-to-end-linux-and-windows
  (let
    [src
      "(defstruct Pair
  (left i64)
  (right i64))
(defstruct Node
  (value i64)
  (next (Ptr Node)))
(define (sum-pair [p : Pair] [node : (& Node)]) : i64
  (+ p.left p.right node.value))
(define (main) : i64
  (let
    [leaf (Node 7 (unsafe (int->ptr (cast 0 : u64) : (Ptr Node))))]
    (sum-pair (Pair 10 25) (& leaf))))
"]
    ;; The seventh argument forces outgoing stack space. At -O2 both cold
    ;; functions use MIR, not main; nothing but the unwinder reads their %rbp.
    ;; `pick` compares two parameters: a constant may take the register of one
    ;; that its frameless path reads, and then the frame is set up first.
    [stack-src
      "(define (pick [n : i64] [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64]) (:cold) : i64
  (if (= n f) (+ a (+ b (+ c (+ d (+ e f))))) (+ n (pick (- n 1) b c d e f n))))
(define (caller [x : i64]) (:cold) : i64 (+ (pick x x x x x x x) x))
(define (main) : i64 (caller 3))
"]
    ;; -O0 keeps the lines of code MIR would move or share: a constant whose
    ;; only code is at its use, and equal ends of two branches.
    [line-src
      "(defstruct Pair
  (left i64)
  (right i64))
(define (note [x : i64] [y : i64] [z : i64]) : i64
  (+ x (+ y z)))
(define (last [p : Pair]) : i64
  p.right)
(define (choose [x : i64] [y : i64]) : i64
  (if (> x y)
    7
    (if (= x y)
      (note
        x y 5)
      (note
        x y 5))))
(define (main) : i64
  (+ (choose 3 4) (last (Pair 1 2))))
"]
    ;; -O1: all functions including `shifted` (and its COFF COMDAT abort jump
    ;; thunk `tl_abort_thunk.s.at`) lower through MIR; `checked` ends in a
    ;; noreturn call.
    [o1-src
      "(import stdlib.core_macros)
(defstruct Pair
  (left i64)
  (right i64))
(defstruct Node
  (value i64)
  (next (Ptr Node)))
(define (sum-pair [p : Pair] [node : (& Node)]) : i64
  (+ p.left p.right node.value))
(define (clamp [x : i64] [lo : i64] [hi : i64]) : i64
  (cond
    [(< x lo) lo]
    [(> x hi)
      (- hi 1)]
    [else
      x]))
(define (count-up [n : i64] [step : i64]) : i64
  (let
    [acc : i64 0]
    [i : i64 0]
    (while (< i n)
      (set! acc
        (+ acc (clamp (* i step) 2 40)))
      (+= i 1))
    (if (> acc 100)
      (- acc 100)
      acc)))
(define (die [code : i64]) : never
  (die (+ code 1)))
(define (checked [x : i64] [y : i64]) : i64
  (let
    [a : i64 (clamp x 1 9)]
    [b : i64 (clamp y 2 8)]
    (if (> (+ a b) 0)
      (+ (clamp a b x)
        (* y b))
      (die (* a b)))))
(define (shifted [x : i64] [n : i64]) : i64
  (let
    [hi : i64 (shl x n)]
    (bit-xor hi
      (shr x (+ n 1)))))
(define (main) : i64
  (let
    [leaf (Node 7 (unsafe (int->ptr (cast 0 : u64) : (Ptr Node))))]
    (+
      (sum-pair (Pair 10 25) (& leaf))
      (count-up 9 3)
      (checked 4 5)
      (shifted 6 3))))
"]
    [facts
      "_tl_sum_pair sum-pair debug_parity.tl:8:3 | 8:3 8:6
main main debug_parity.tl:10:3 | 10:3 11:17 11:37 12:21 12:24
"]
    [line-facts
      "_tl_choose choose debug_parity.tl:9:3 | 9:3 13:13 15:13
_tl_last last debug_parity.tl:7:3 | 7:3
_tl_note note debug_parity.tl:5:3 | 5:3
main main debug_parity.tl:17:3 | 17:3 17:6 17:14 17:16 17:19 17:31 17:33
"]
    [stack-facts
      "_tl_caller caller debug_parity.tl:3:42 | 3:42 3:45
_tl_pick pick debug_parity.tl:2:3 | 2:3 2:15 2:20 2:25 2:30 2:35 2:47 2:52 2:58 2:63
main main debug_parity.tl:4:22 | 4:22 4:30
"]
    [o1-facts
      "_tl_debug_parity_checked debug_parity.tl::checked debug_parity.tl:31:3 | 31:3 32:14 32:23 32:25 33:14 33:23 33:25 34:12 34:20 35:10 37:7 37:12
_tl_debug_parity_clamp debug_parity.tl::clamp debug_parity.tl:11:3 | 11:3 14:13
_tl_debug_parity_count_up debug_parity.tl::count-up debug_parity.tl:18:3 | 18:3 19:16 20:14 22:7 23:16 23:23 23:34 23:36 24:13 25:16 26:14
_tl_debug_parity_die debug_parity.tl::die debug_parity.tl:29:3 | 29:3 29:8 29:16
_tl_debug_parity_shifted debug_parity.tl::shifted debug_parity.tl:39:3 | 39:3 42:14 42:19
_tl_debug_parity_sum_pair debug_parity.tl::sum-pair debug_parity.tl:9:3 | 9:3 9:6
main main debug_parity.tl:44:3 | 44:3 45:17 45:37 47:7 47:23 47:26 48:7 48:17 48:19 49:7 49:16 49:18 50:7 50:16 50:18
"]
    (check-debug-source!
      (& src)
      (be_state.CompilerBackendTarget.Linux)
      0
      2
      (& facts)
      2
      "")
    (check-debug-source!
      (& src)
      (be_state.CompilerBackendTarget.Windows)
      0
      2
      (& facts)
      2
      "")
    (check-debug-source!
      (& o1-src)
      (be_state.CompilerBackendTarget.Linux)
      0
      31
      (& o1-facts)
      31
      "")
    (check-debug-source!
      (& o1-src)
      (be_state.CompilerBackendTarget.Windows)
      0
      46
      (& o1-facts)
      34
      "")
    (check-debug-source!
      (& line-src)
      (be_state.CompilerBackendTarget.Linux)
      0
      4
      (& line-facts)
      4
      "")
    (check-debug-source!
      (& line-src)
      (be_state.CompilerBackendTarget.Windows)
      0
      4
      (& line-facts)
      4
      "")
    (check-debug-source!
      (& o1-src)
      (be_state.CompilerBackendTarget.Linux)
      1
      31
      (& o1-facts)
      31
      "_tl_debug_parity_clamp=0 _tl_debug_parity_die=0 _tl_stdlib_runtime_stdlib_runtime_string_length=0 _tl_stdlib_runtime_stdlib_runtime_ptr_arg=0 _tl_stdlib_runtime_stdlib_runtime_abort_site_word=0")
    (check-debug-source!
      (& o1-src)
      (be_state.CompilerBackendTarget.Windows)
      1
      47
      (& o1-facts)
      34
      "")
    (check-debug-source!
      (& stack-src)
      (be_state.CompilerBackendTarget.Linux)
      2
      3
      (& stack-facts)
      3
      "_tl_pick=1")
    (check-debug-source!
      (& stack-src)
      (be_state.CompilerBackendTarget.Windows)
      2
      3
      (& stack-facts)
      3
      "_tl_pick=1")))

;; --- Per-MIR-function line rows, call frame and backtrace-map row ---------
;; `source` compiled for Linux at -O0 with debug info: the printed MIR unit,
;; which must assemble to the bytes of the direct object.
(define (o0-debug-asm [source : (& str)]) : String
  (let
    [target (be_state.CompilerBackendTarget.Linux)]
    [request : lower.CompilerLowerRequest
      (lower.compiler-lower-request
        (backend.compiler-backend-lower-mode-for-target
          target
          (be_state.CompilerBackendMode.Scalar)))]
    (set! request.executable true)
    (set! request.debug-info true)
    (match (lower.lower-compiler-source-with-request
      "debug_homes.tl"
      (string.copy source)
      (& request))
      [(Err _) (io.panic "lower failed in the parameter home test")]
      [(Ok prog spans owner)
        (let
          [pools (ast.ast-node-pool-reader-context-current)]
          [ps (profile_state.compiler-profile-state-new)]
          [bs
            (be_state.compiler-backend-state-new
              (ci.intern-compat-state-capture-active))]
          (be_state.compiler-backend-state-set-opt-level! bs 0)
          (be_state.compiler-backend-state-set-debug-formals!
            bs
            (lower.compiler-lower-state-debug-formals owner)
            (be_state.CompilerBackendDebugTypes.Graph
              (lower.compiler-lower-state-debug-type-graph owner))
            (be_state.compiler-backend-debug-bindings-index
              (lower.compiler-lower-state-debug-bindings owner)))
          (let
            [text : String
              (match (backend.compiler-backend-emit-program-mir-object-with-pools-and-crt-and-profile-state-backend-state
                bs
                pools
                prog
                target
                (be_state.CompilerBackendMode.Scalar)
                spans
                true
                false
                ps)
                [(Err _) (io.panic "mir emit failed")]
                [(Ok u)
                  (let
                    [obj
                      (unwrap-object
                        (mir_obj.mir-object-unit-assemble (& u) false))]
                    (match (mir_print.mir-object-unit-verify-print-parity
                      (& u)
                      false
                      (& obj.bytes))
                      [(Ok _) unit]
                      [(Err reason) (io.panic reason)])
                    (mir_print.mir-object-unit-print-asm (& u)))])]
            (lower.compiler-lower-arena-state-release!
              (lower.compiler-lower-state-arenas owner))
            text))])))

;; The text of DWARF5 subprogram `name`, up to its `.cfi_endproc`.
(define (dwarf-fn-text [text : (& str)] [name : (& str)]) : String
  (let
    [quoted (str_cat.str-cat ", \"" (string.copy name) "\"\n")]
    [n : i64 (string.string-length text)]
    [at : i64 0]
    (while (< at n)
      (let
        [end : i64 at]
        (while (and (< end n) (!= (string.string-ref text end) '\n'))
          (+= end 1))
        (let
          [line (string.substring text at (- (+ end 1) at))]
          (when
            (and
              (string.contains (& line) ".tl_dwarf_function ")
              (string.contains (& line) (& quoted)))
            (let
              [stop : i64 end]
              (while (not (string.is-string-prefix-at text ".cfi_endproc" stop))
                (+= stop 1))
              (return (string.substring text at (- stop at))))))
        (set! at (+ end 1))))
    (io.panic (str_cat.str-cat "no DWARF subprogram " (string.copy name)))))

(defstruct Formal
  (type i64)
  (first i64)
  (second i64)
  (indirect i64)
  (name String))

(import (vector.vector Formal core) as formals)

;; The `.tl_dwarf_parameter` rows of a `dwarf-fn-text`.
(define (dwarf-formals [text : (& str)]) : formals.Vec
  (let
    [out : formals.Vec (formals.new)]
    [word ".tl_dwarf_parameter "]
    (for [at (iterator.range 0 (string.string-length text))]
      (when
        (string.is-string-prefix-at text (& word) at)
        (let
          [v : (Array i64 4) (array 0 0 0 0)]
          [p : i64 (+ at (string.string-length (& word)))]
          (for [k (iterator.range 0 4)]
            (let
              [sign : i64
                (if (= (string.string-ref text p) '-')
                  -1
                  1)]
              (when (< sign 0) (+= p 1))
              (while (!= (string.string-ref text p) ',')
                (set!
                  (array-ref v k)
                  (+
                    (* (array-ref v k) 10)
                    (- (cast (string.string-ref text p) : i64) 48)))
                (+= p 1))
              (set! (array-ref v k) (* (array-ref v k) sign))
              (+= p 2)))
          (let
            [end : i64 (+ p 1)]
            (while (!= (string.string-ref text end) '"')
              (+= end 1))
            (formals.push-ref!
              (&mut out)
              (Formal
                (array-ref v 0)
                (array-ref v 1)
                (array-ref v 2)
                (array-ref v 3)
                (string.substring text (+ p 1) (- end (+ p 1)))))))))
    out))

(define (count-text [text : (& str)] [part : (& str)]) : i64
  (let
    [n : i64 0]
    (for [at (iterator.range 0 (string.string-length text))]
      (when (string.is-string-prefix-at text part at) (+= n 1)))
    n))

;; The moves in `text` that store to `place`.
(define (count-stores [text : (& str)] [place : (& str)]) : i64
  (let
    [n : i64 0]
    [line : i64 0]
    [suffix (str_cat.str-cat ", " (string.copy place) "\n")]
    (for [at (iterator.range 0 (string.string-length text))]
      (when
        (and
          (string.is-string-prefix-at text "    mov" line)
          (string.is-string-prefix-at text (& suffix) at))
        (+= n 1))
      (when (= (string.string-ref text at) '\n') (set! line (+ at 1))))
    n))

;; MIR stores the home word at %rbp + `offset` once, ahead of the home row
;; that validates it, and never after.
(define (assert-home-word! [fn-text : (& str)] [offset : i64]) : unit
  (let
    [mark : String "    .tl_dwarf_home\n"]
    [home : i64 0]
    [frame-word : String "    subq $"]
    [depth : i64 0]
    (while (not (string.is-string-prefix-at fn-text (& mark) home))
      (+= home 1))
    (let
      [entry (string.substring fn-text 0 home)]
      [body
        (string.substring fn-text home (- (string.string-length fn-text) home))]
      ;; The first push saves %rbp itself.
      (set! depth (* 8 (- (count-text (& entry) "    pushq ") 1)))
      (for [at (iterator.range 0 home)]
        (when
          (string.is-string-prefix-at (& entry) (& frame-word) at)
          (let
            [p : i64 (+ at (string.string-length (& frame-word)))]
            [size : i64 0]
            (while (!= (string.string-ref (& entry) p) ',')
              (set!
                size
                (+
                  (* size 10)
                  (- (cast (string.string-ref (& entry) p) : i64) 48)))
              (+= p 1))
            (+= depth size))))
      (test.assert-true
        (>= (+ offset depth) 0)
        "a home lies above %rsp, where no call reaches")
      (let
        [place (str_cat.str-cat (string.int->string (+ offset depth)) "(%rsp)")]
        (test.assert-i64-eq
          (count-stores (& entry) (& place))
          1
          (str_cat.str-cat
            "stores before the home row to "
            (string.copy (& place))))
        (test.assert-i64-eq
          (count-stores (& body) (& place))
          0
          (str_cat.str-cat "stores after the home row to " place))))))

;; The name of row `k` of the DWARF type table in `text`.
(define (dwarf-type-name [text : (& str)] [k : i64]) : String
  (let
    [mark : String "\n.tl_dwarf_type "]
    [left : i64 k]
    (for [at (iterator.range 0 (string.string-length text))]
      (when
        (string.is-string-prefix-at text (& mark) at)
        (when
          (= left 0)
          (let
            [row (part text (+ at 1) '\n')]
            [open (part (& row) 0 '"')]
            (return (part (& row) (+ (string.string-length (& open)) 1) '"'))))
        (-= left 1)))
    (io.panic "no such DWARF type")))

;; The formals of `name` are `want`, ` name:type=place` each. The place is `v`
;; (value in one word), `g` (two words), `i` (address of the value), `-` (no
;; location) or `h` (hidden); a formal without a type for the debugger has none.
(define (assert-formals! [mir : (& str)] [name : (& str)] [want : (& str)]) : unit
  (let
    [text (dwarf-fn-text mir name)]
    [got (dwarf-formals (& text))]
    [seen : String ""]
    (for [i (iterator.range 0 got.len)]
      (let
        [g (& (array-ref got.slots i))]
        (when (!= g.first 0) (assert-home-word! (& text) g.first))
        (when (!= g.second 0) (assert-home-word! (& text) g.second))
        (set!
          seen
          (str_cat.str-cat
            seen
            " "
            (string.copy (& g.name))
            (if (< g.type 0)
              ""
              (str_cat.str-cat ":" (dwarf-type-name mir g.type)))
            "="
            (cond
              [(= g.type -1) "h"]
              [(= g.first 0) "-"]
              [(= g.indirect 1) "i"]
              [(!= g.second 0) "g"]
              [else "v"])))))
    (test.assert-owned-string-eq seen (string.copy want) (string.copy name))
    ;; Homes end with the `add` of every epilogue.
    (when
      (or
        (string.contains want "=v")
        (string.contains want "=g")
        (string.contains want "=i"))
      (let
        [frees : i64 (count-text (& text) ", %rsp\n    .tl_dwarf_home_end\n")]
        [exits : i64 (count-text (& text) "    popq %rbp\n")]
        (test.assert-true (> exits 0) (string.copy name))
        (test.assert-i64-eq
          frees
          exits
          (str_cat.str-cat
            "epilogues that end the homes of "
            (string.copy name)))
        (test.assert-i64-eq
          (count-text (& text) ".tl_dwarf_home_end\n")
          exits
          (string.copy name))))))

;; Every home shape. Expected: a formal the body writes or takes the address
;; of, and one of a type no debugger reads, has no location.
(test
  mir-debug-o0-parameter-homes
  (let
    [src
      "(defstruct Pair
  (left i64)
  (right i64))
(defstruct Node
  (value i64)
  (next (Ptr Node)))
(defstruct Wide
  (a i64)
  (b i64)
  (c i64))
(define (shapes [n : i64] [small : i8] [node : (& Node)] [pair : Pair] [wide : Wide]) : i64
  (+ n (cast small : i64) node.value pair.right wide.c))
(define (stacked
  [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64] [g : i64] [tail : Pair]) : i64
  (+ (- a b) (- c d) (- e f) (- g tail.left)))
(define (bump [p : (&mut i64)]) : unit
  (set! (deref p) (+ (deref p) 1)))
(define (exits [a : i64] [b : i64]) : i64
  (when (> a b) (return (- a b)))
  (when (= a b) (return 0))
  (/ a b))
(define (unstable [kept : i64] [written : i64] [taken : i64]) : i64
  (set! written (+ written kept))
  (bump (&mut taken))
  (+ written taken))
(define (widen [seed : i64]) : Wide
  (Wide seed (+ seed 1) (+ seed 2)))
(define (count [n : i64] [a : i64] [b : i64] [c : i64] [d : i64] [e : i64] [f : i64]) : i64
  (if (= n 0) (+ a f) (count (- n 1) b c d e f a)))
(define (main) : i64
  (let
    [leaf (Node 7 (unsafe (int->ptr (cast 0 : u64) : (Ptr Node))))]
    [w (widen 3)]
    [base : i64 2]
    [add : (-> i64 i64) (lambda ([delta : i64]) : i64 (+ base delta))]
    (+
      (shapes 1 (cast 2 : i8) (& leaf) (Pair 10 25) w)
      (stacked 1 2 3 4 5 6 7 (Pair 8 9))
      (unstable 1 2 3)
      (exits 1 2)
      (count 3 1 2 3 4 5 6)
      (add 4))))
"]
    [mir (o0-debug-asm (& src))]
    (assert-formals!
      (& mir)
      "shapes"
      " n:i64=v small:i8=v node:(& Node)=v pair:Pair=g wide:Wide=i")
    (assert-formals!
      (& mir)
      "stacked"
      " a:i64=v b:i64=v c:i64=v d:i64=v e:i64=v f:i64=v g:i64=v tail:Pair=g")
    (assert-formals! (& mir) "bump" " p=-")
    (assert-formals! (& mir) "exits" " a:i64=v b:i64=v")
    (assert-formals! (& mir) "unstable" " kept:i64=v written:i64=- taken:i64=-")
    (assert-formals! (& mir) "widen" " $__sret=h seed:i64=v")
    (assert-formals!
      (& mir)
      "count"
      " n:i64=v a:i64=v b:i64=v c:i64=v d:i64=v e:i64=v f:i64=v")
    (assert-formals! (& mir) "__tl_lambda_main_0" " __tl_env=h delta:i64=v")))

(define (packed-loc [file : i64] [line : i64] [col : i64]) : i64
  (bit-or (shl file 40) (bit-or (shl line 16) col)))

(define (push-rr!
  [b : (&mut mir_obj.MirFnBuilder)]
  [op : i64]
  [cc : i64]
  [dst : i64]
  [src : i64]) : unit
  (mir_obj.mir-fn-builder-push-instr! b op 8 cc dst src 0 0 0 0))

;; `f` (a.tl:7:3): on Linux the debug %rbp frame with a saved %rbx, rows at
;; the prologue and at each add; `ret` closes it.
(define (debug-fn-sink [coff : bool]) : mir_obj.MirDataSinkHandle
  (let
    [sink (mir_obj.mir-data-sink-new coff false)]
    [dbg-sink (mir_obj.mir-data-sink-debug sink)]
    [b (mir_obj.mir-fn-builder-new)]
    [rbp : i64 abi.compiler-reg-id-rbp]
    [rbx : i64 abi.compiler-reg-id-rbx]
    (mir_dbg.mir-debug-sink-push-file! dbg-sink "a.tl")
    (when
      coff
      (mir_dbg.mir-debug-sink-set-cv-stringtable! dbg-sink)
      (mir_dbg.mir-debug-sink-push-cv-function-id! dbg-sink 0)
      (mir_dbg.mir-debug-sink-set-cv-checksums! dbg-sink))
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-note-loc! (&mut b) (packed-loc 1 7 3))
    (unless
      coff
      (push-rr! (&mut b) mir_obj.mir-op-push-r 0 0 rbp)
      (push-rr! (&mut b) mir_obj.mir-op-mov-rr 0 rbp abi.compiler-reg-id-rsp)
      (push-rr! (&mut b) mir_obj.mir-op-push-r 0 0 rbx))
    (mir_obj.mir-fn-builder-note-loc! (&mut b) (packed-loc 1 8 5))
    (push-rr!
      (&mut b)
      mir_obj.mir-op-alu-rr
      mir_obj.mir-alu-add
      abi.compiler-reg-id-rdi
      abi.compiler-reg-id-rsi)
    (mir_obj.mir-fn-builder-note-loc! (&mut b) (packed-loc 1 9 5))
    (push-rr!
      (&mut b)
      mir_obj.mir-op-alu-rr
      mir_obj.mir-alu-add
      abi.compiler-reg-id-rax
      abi.compiler-reg-id-rdi)
    (unless
      coff
      (push-rr! (&mut b) mir_obj.mir-op-pop-r 0 rbx 0)
      (push-rr! (&mut b) mir_obj.mir-op-pop-r 0 rbp 0))
    (push-rr! (&mut b) mir_obj.mir-op-ret 0 0 0)
    (set!
      b.debug-fn
      (mir_dbg.mir-debug-sink-push-fn!
        dbg-sink
        (&
          (mir_dbg.MirDebugFn 0 "f" "a.tl" 7 3 (not coff) 0 0 0 "" 0 0 0 0 0 0))))
    (mir_obj.mir-fn-builder-commit! sink "f" false false 1 (& b))
    sink))

(define (debug-fn-unit [coff : bool]) : mir_obj.MirObjectUnit
  (mir_obj.mir-data-sink-finish (debug-fn-sink coff) (text_buf.empty)))

(define (assert-line-row!
  [table : (& LineTable)]
  [index : i64]
  [offset : i64]
  [line : i64]
  [col : i64]
  [label : String]) : unit
  (let
    [row : LineRow (array-ref table.rows.slots index)]
    (test.assert-i64-eq
      row.address
      (bit-or (shl 1 32) offset)
      (string.copy (& label)))
    (test.assert-owned-string-eq
      (names.get (& table.files) row.file "?")
      "a.tl"
      (string.copy (& label)))
    (test.assert-i64-eq row.line line (string.copy (& label)))
    (test.assert-i64-eq row.col col label)))

(test
  mir-debug-linux-function-lines-frame-and-backtrace-row
  (let
    [unit-out (debug-fn-unit false)]
    [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) false))]
    [ref-asm
      ".file 1 \"a.tl\"
.text
.globl f
.type f,@function
f:
    .cfi_startproc
    .loc 1 7 3
    pushq %rbp
    .cfi_def_cfa_offset 16
    .cfi_offset %rbp, -16
    movq %rsp, %rbp
    .cfi_def_cfa_register %rbp
    pushq %rbx
    .cfi_offset %rbx, -24
    .loc 1 8 5
    addq %rsi, %rdi
    .loc 1 9 5
    addq %rdi, %rax
    popq %rbx
    popq %rbp
    .cfi_def_cfa_register %rsp
    .cfi_def_cfa_offset 8
    ret
.Lf_end:
    .cfi_endproc
    .size f, .-f
    .section tl_backtrace_string_data,\"a\",@progbits
.Lf_name:
    .ascii \"f\"
.Lf_path:
    .ascii \"a.tl\"
    .section tl_backtrace_map_data,\"ao\",@progbits,.text
    .balign 8
    .quad f
    .quad .Lf_end
    .quad .Lf_name
    .quad 1
    .quad .Lf_path
    .quad 4
    .quad 7
    .quad 3
"]
    [ref
      (unwrap-object (linux_asm.assemble-linux-x64-object (& ref-asm) false))]
    [table (decode-line-rows (& obj.bytes) (& (elf-view (& obj.bytes))))]
    (test.assert-i64-eq
      table.rows.len
      3
      "one DWARF row per MIR location change")
    ;; push %rbp (1) + mov (3) + push %rbx (1); addq (3).
    (assert-line-row! (& table) 0 0 7 3 "prologue row at f+0")
    (assert-line-row! (& table) 1 5 8 5 "first body row after the prologue")
    (assert-line-row! (& table) 2 8 9 5 "second body row after addq")
    (test.assert-true
      (string.eq (& obj.bytes) (& ref.bytes))
      "MIR .loc rows, .cfi frame and backtrace row must match reference assembly")))

;; A copy thunk has no debug function and a closure entry adapter has one
;; without rows; the functions of the runtime have none either. The last
;; row of `f` must end where they start.
(test
  mir-debug-linux-function-without-rows-starts-at-line-0
  (let
    [sink (debug-fn-sink false)]
    (for [thunk? (array true false)]
      (let
        [b (mir_obj.mir-fn-builder-new)]
        (mir_obj.mir-fn-builder-begin-block! (&mut b))
        (push-rr! (&mut b) mir_obj.mir-op-ret 0 0 0)
        (unless
          thunk?
          (set!
            b.debug-fn
            (mir_dbg.mir-debug-sink-push-fn!
              (mir_obj.mir-data-sink-debug sink)
              (&
                (mir_dbg.MirDebugFn 0 "g" "a.tl" 0 0 false 0 0 0 "" 0 0 0 0 0 0)))))
        (mir_obj.mir-fn-builder-commit!
          sink
          (&
            (string.copy
              (if thunk?
                "tl_copy_chunks_0"
                "adapter")))
          false
          false
          1
          (& b))))
    (mir_entry.commit-linux-runtime!
      sink
      (&
        (runtime_common.CompilerBackendRuntimeFeatures
          false
          false
          false
          false
          false
          false
          false
          false
          0))
      false
      false
      false
      ".L_tl_null_arena")
    (let
      [unit-out (mir_obj.mir-data-sink-finish sink (text_buf.empty))]
      [obj
        (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) false))]
      [printed (mir_print.mir-object-unit-print-asm (& unit-out))]
      [again
        (unwrap-object (linux_asm.assemble-linux-x64-object (& printed) false))]
      [view (elf-view (& obj.bytes))]
      [table (decode-line-rows (& obj.bytes) (& view))]
      [runtime
        (array
          "tl_memcpy"
          "tl_array_zero"
          "tl_thread_init"
          "tl_thread_local_word_addr"
          "tl_linux_clone")]
      (test.assert-i64-eq table.rows.len 10 "three rows of f, one per follower")
      ;; `f` ends with popq, popq, ret behind its second three-byte addq.
      (assert-line-row! (& table) 2 8 9 5 "last row of f")
      (assert-line-row! (& table) 3 14 0 0 "thunk")
      (assert-line-row! (& table) 4 15 0 0 "adapter")
      (for [i (iterator.range 0 5)]
        (let
          [name (& (array-ref runtime i))]
          (assert-line-row!
            (& table)
            (+ i 5)
            (elf-function-offset (& obj.bytes) (& view) name)
            0
            0
            (string.copy name))))
      (test.assert-true
        (string.eq (& obj.bytes) (& again.bytes))
        "the printed assembly has the same rows"))))

(define (push-branch!
  [b : (&mut mir_obj.MirFnBuilder)]
  [cc : i64]
  [block : i64]) : unit
  (mir_obj.mir-fn-builder-push-instr! b mir_obj.mir-op-jcc 8 cc 0 0 0 0 0 block))

;; `pop %rbx; pop %rbp` then `ret` or a tail `jmp`.
(define (push-epilogue!
  [b : (&mut mir_obj.MirFnBuilder)]
  [exit : i64]
  [sym : i64]) : unit
  (push-rr! b mir_obj.mir-op-pop-r 0 abi.compiler-reg-id-rbx 0)
  (push-rr! b mir_obj.mir-op-pop-r 0 abi.compiler-reg-id-rbp 0)
  (mir_obj.mir-fn-builder-push-instr! b exit 8 0 0 0 0 0 0 sym))

;; `f` (a.tl:7:3) on Linux: the debug %rbp frame with a saved %rbx, two
;; duplicated `ret` tails, body blocks after each epilogue, a tail-call
;; epilogue and a noreturn end without one.
(define (multi-exit-fn-unit) : mir_obj.MirObjectUnit
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [dbg-sink (mir_obj.mir-data-sink-debug sink)]
    [b (mir_obj.mir-fn-builder-new)]
    [g : i64 (mir_obj.mir-fn-builder-intern-sym! (&mut b) "g")]
    [h : i64 (mir_obj.mir-fn-builder-intern-sym! (&mut b) "h")]
    [rax : i64 abi.compiler-reg-id-rax]
    [rbp : i64 abi.compiler-reg-id-rbp]
    (mir_dbg.mir-debug-sink-push-file! dbg-sink "a.tl")
    ;; 0: prologue, then branch past the first return.
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-note-loc! (&mut b) (packed-loc 1 7 3))
    (push-rr! (&mut b) mir_obj.mir-op-push-r 0 0 rbp)
    (push-rr! (&mut b) mir_obj.mir-op-mov-rr 0 rbp abi.compiler-reg-id-rsp)
    (push-rr! (&mut b) mir_obj.mir-op-push-r 0 0 abi.compiler-reg-id-rbx)
    (mir_obj.mir-fn-builder-note-loc! (&mut b) (packed-loc 1 8 5))
    (push-rr!
      (&mut b)
      mir_obj.mir-op-alu-rr
      mir_obj.mir-alu-add
      rax
      abi.compiler-reg-id-rdi)
    (push-branch! (&mut b) 5 2)
    ;; 1: the first `ret` tail.
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (push-epilogue! (&mut b) mir_obj.mir-op-ret 0)
    ;; 2: framed again after the first epilogue.
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-note-loc! (&mut b) (packed-loc 1 9 5))
    (push-rr!
      (&mut b)
      mir_obj.mir-op-alu-rr
      mir_obj.mir-alu-add
      rax
      abi.compiler-reg-id-rsi)
    (push-branch! (&mut b) 4 4)
    ;; 3: the duplicated `ret` tail.
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (push-epilogue! (&mut b) mir_obj.mir-op-ret 0)
    ;; 4: framed again; the tail call `pop %rbp; jmp g`.
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-note-loc! (&mut b) (packed-loc 1 10 5))
    (push-rr!
      (&mut b)
      mir_obj.mir-op-alu-rr
      mir_obj.mir-alu-add
      rax
      abi.compiler-reg-id-rdx)
    (push-branch! (&mut b) 5 6)
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (push-epilogue! (&mut b) mir_obj.mir-op-jmp-sym g)
    ;; 6: framed again; a noreturn call ends the function.
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-note-loc! (&mut b) (packed-loc 1 11 5))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-call-sym
      8
      0
      0
      0
      0
      0
      0
      h)
    (set!
      b.debug-fn
      (mir_dbg.mir-debug-sink-push-fn!
        dbg-sink
        (& (mir_dbg.MirDebugFn 0 "f" "a.tl" 7 3 true 0 0 0 "" 0 0 0 0 0 0))))
    (mir_obj.mir-fn-builder-commit! sink "f" false false 1 (& b))
    (mir_obj.mir-data-sink-finish sink (text_buf.empty))))

(test
  mir-debug-linux-function-multi-exit-frame
  (let
    [unit-out (multi-exit-fn-unit)]
    [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) false))]
    [ref-asm
      ".file 1 \"a.tl\"
.text
.globl f
.type f,@function
f:
    .cfi_startproc
    .loc 1 7 3
    pushq %rbp
    .cfi_def_cfa_offset 16
    .cfi_offset %rbp, -16
    movq %rsp, %rbp
    .cfi_def_cfa_register %rbp
    pushq %rbx
    .cfi_offset %rbx, -24
    .loc 1 8 5
    addq %rdi, %rax
    jne .Lb2
    popq %rbx
    popq %rbp
    .cfi_def_cfa_register %rsp
    .cfi_def_cfa_offset 8
    ret
.Lb2:
    .cfi_def_cfa_register %rbp
    .cfi_def_cfa_offset 16
    .loc 1 9 5
    addq %rsi, %rax
    je .Lb4
    popq %rbx
    popq %rbp
    .cfi_def_cfa_register %rsp
    .cfi_def_cfa_offset 8
    ret
.Lb4:
    .cfi_def_cfa_register %rbp
    .cfi_def_cfa_offset 16
    .loc 1 10 5
    addq %rdx, %rax
    jne .Lb6
    popq %rbx
    popq %rbp
    .cfi_def_cfa_register %rsp
    .cfi_def_cfa_offset 8
    jmp g
.Lb6:
    .cfi_def_cfa_register %rbp
    .cfi_def_cfa_offset 16
    .loc 1 11 5
    call h
.Lf_end:
    .cfi_endproc
    .size f, .-f
    .section tl_backtrace_string_data,\"a\",@progbits
.Lf_name:
    .ascii \"f\"
.Lf_path:
    .ascii \"a.tl\"
    .section tl_backtrace_map_data,\"ao\",@progbits,.text
    .balign 8
    .quad f
    .quad .Lf_end
    .quad .Lf_name
    .quad 1
    .quad .Lf_path
    .quad 4
    .quad 7
    .quad 3
"]
    [ref
      (unwrap-object (linux_asm.assemble-linux-x64-object (& ref-asm) false))]
    ;; The text assembler records the relaxable `jmp g` fixup after `call
    ;; h`, so `.rela.text` order differs; every other section matches.
    [sections : (Array String 6)
      (array
        ".text"
        ".eh_frame"
        ".rela.eh_frame"
        ".debug_line"
        "tl_backtrace_map_data"
        ".relatl_backtrace_map_data")]
    (for [name (& sections)]
      (test.assert-owned-string-eq
        (elf-section-bytes (& obj.bytes) name)
        (elf-section-bytes (& ref.bytes) name)
        (str_cat.str-cat
          "MIR "
          (string.copy name)
          " across ret tails, re-framed blocks, a tail call and a noreturn end must match reference assembly")))))

;; `f` (a.tl:7:3) on Linux with an empty body: the epilogue follows the
;; prologue, with or without a saved %rbx, and ends in `ret` or a tail call.
(define (empty-body-unit [saved? : bool] [tail? : bool]) : mir_obj.MirObjectUnit
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [dbg-sink (mir_obj.mir-data-sink-debug sink)]
    [b (mir_obj.mir-fn-builder-new)]
    [g : i64 (mir_obj.mir-fn-builder-intern-sym! (&mut b) "g")]
    [rbp : i64 abi.compiler-reg-id-rbp]
    [rbx : i64 abi.compiler-reg-id-rbx]
    (mir_dbg.mir-debug-sink-push-file! dbg-sink "a.tl")
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-note-loc! (&mut b) (packed-loc 1 7 3))
    (push-rr! (&mut b) mir_obj.mir-op-push-r 0 0 rbp)
    (push-rr! (&mut b) mir_obj.mir-op-mov-rr 0 rbp abi.compiler-reg-id-rsp)
    (when
      saved?
      (push-rr! (&mut b) mir_obj.mir-op-push-r 0 0 rbx)
      (push-rr! (&mut b) mir_obj.mir-op-pop-r 0 rbx 0))
    (push-rr! (&mut b) mir_obj.mir-op-pop-r 0 rbp 0)
    (if tail?
      (mir_obj.mir-fn-builder-push-instr!
        (&mut b)
        mir_obj.mir-op-jmp-sym
        8
        0
        0
        0
        0
        0
        0
        g)
      (push-rr! (&mut b) mir_obj.mir-op-ret 0 0 0))
    (set!
      b.debug-fn
      (mir_dbg.mir-debug-sink-push-fn!
        dbg-sink
        (& (mir_dbg.MirDebugFn 0 "f" "a.tl" 7 3 true 0 0 0 "" 0 0 0 0 0 0))))
    (mir_obj.mir-fn-builder-commit! sink "f" false false 1 (& b))
    (mir_obj.mir-data-sink-finish sink (text_buf.empty))))

(test
  mir-debug-linux-empty-body-frame
  ;; The entry CFA is back at the exit even with no instruction in between.
  (for [k (iterator.range 0 4)]
    (let
      [saved? : bool (>= k 2)]
      [tail? : bool (= (% k 2) 1)]
      [unit-out (empty-body-unit saved? tail?)]
      [obj
        (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) false))]
      [ref-asm
        (str_cat.str-cat
          ".text
.globl f
.type f,@function
f:
    .cfi_startproc
    pushq %rbp
    .cfi_def_cfa_offset 16
    .cfi_offset %rbp, -16
    movq %rsp, %rbp
    .cfi_def_cfa_register %rbp
"
          (if saved?
            "    pushq %rbx\n    .cfi_offset %rbx, -24\n    popq %rbx\n"
            "")
          "    popq %rbp
    .cfi_def_cfa_register %rsp
    .cfi_def_cfa_offset 8
"
          (if tail?
            "    jmp g\n"
            "    ret\n")
          "    .cfi_endproc\n    .size f, .-f\n")]
      [ref
        (unwrap-object (linux_asm.assemble-linux-x64-object (& ref-asm) false))]
      [sections : (Array String 2) (array ".text" ".eh_frame")]
      (for [name (& sections)]
        (test.assert-owned-string-eq
          (elf-section-bytes (& obj.bytes) name)
          (elf-section-bytes (& ref.bytes) name)
          (str_cat.str-cat
            "an empty body leaves its frame in "
            (string.copy name))))
      (match (mir_print.mir-object-unit-verify-print-parity
        (& unit-out)
        false
        (& obj.bytes))
        [(Ok _) unit]
        [(Err reason) (io.panic reason)]))))

(define (scalar-exit-frames [restore : (& str)] [resume : (& str)]) : String
  (let
    [body
      (str_cat.str-cat
        ".text
f:
    .cfi_startproc
    pushq %rbp
    .cfi_def_cfa_offset 16
    .cfi_offset %rbp, -16
    movq %rsp, %rbp
    .cfi_def_cfa_register %rbp
    pushq %rbx
    .cfi_offset %rbx, -24
    testq %rdi, %rdi
    jle .Lslow
    popq %rbx
"
        (string.copy restore)
        "    ret\n.Lslow:\n"
        (string.copy resume)
        "    je .Lzero\n    popq %rbx\n"
        (string.copy restore)
        "    jmp g\n.Lzero:\n"
        (string.copy resume)
        "    movq %rbx, %rax\n    popq %rbx\n"
        (string.copy restore)
        "    ret
    .cfi_endproc
g:
    .cfi_startproc
    ret
    .cfi_endproc
")]
    [obj (unwrap-object (linux_asm.assemble-linux-x64-object (& body) false))]
    (elf-section-bytes (& obj.bytes) ".eh_frame")))

(test
  linux-debug-leave-ret-and-tail-frames
  ;; After popping %rbx, %rsp == %rbp. The one-byte pop in the reference
  ;; has the same effect and instruction boundaries as the scalar leave.
  (test.assert-owned-string-eq
    (scalar-exit-frames "    leave\n" "")
    (scalar-exit-frames
      "    popq %rbp\n    .cfi_def_cfa_register %rsp\n    .cfi_def_cfa_offset 8\n"
      "    .cfi_def_cfa_register %rbp\n    .cfi_def_cfa_offset 16\n")
    "leave must switch CFA for each exit and resume only in the next framed block"))

;; `f` (a.tl:7:3) on Linux, its %rbp frame and %rbx saved: three copies of
;; one return, each behind the `jcc` that skips it, then a noreturn end.
;; `merge-tails!` folds the first two into the third.
(define (merged-exit-fn-unit) : mir_obj.MirObjectUnit
  (let
    [sink (mir_obj.mir-data-sink-new false false)]
    [dbg-sink (mir_obj.mir-data-sink-debug sink)]
    [b (mir_obj.mir-fn-builder-new)]
    [h : i64 (mir_obj.mir-fn-builder-intern-sym! (&mut b) "h")]
    [ends (mir_leaf.tail-ends-new)]
    [srcs : (Array i64 3)
      (array
        abi.compiler-reg-id-rdi
        abi.compiler-reg-id-rsi
        abi.compiler-reg-id-rdx)]
    (mir_dbg.mir-debug-sink-push-file! dbg-sink "a.tl")
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-note-loc! (&mut b) (packed-loc 1 7 3))
    (push-rr! (&mut b) mir_obj.mir-op-push-r 0 0 abi.compiler-reg-id-rbp)
    (push-rr!
      (&mut b)
      mir_obj.mir-op-mov-rr
      0
      abi.compiler-reg-id-rbp
      abi.compiler-reg-id-rsp)
    (push-rr! (&mut b) mir_obj.mir-op-push-r 0 0 abi.compiler-reg-id-rbx)
    (for [k (iterator.range 0 3)]
      ;; Block 2k: a framed body.
      (when (> k 0) (mir_obj.mir-fn-builder-begin-block! (&mut b)))
      (mir_obj.mir-fn-builder-note-loc! (&mut b) (packed-loc 1 (+ 8 k) 5))
      (push-rr!
        (&mut b)
        mir_obj.mir-op-alu-rr
        mir_obj.mir-alu-add
        abi.compiler-reg-id-rax
        (array-ref srcs k))
      (push-branch! (&mut b) 5 (+ (* 2 k) 2))
      ;; Block 2k + 1: `mov %rbx, %rax`, the epilogue and `ret`.
      (mir_obj.mir-fn-builder-begin-block! (&mut b))
      (ints.push-ref! (&mut ends.lo) b.instrs.len)
      (mir_obj.mir-fn-builder-note-loc! (&mut b) (packed-loc 1 (+ 20 k) 7))
      (push-rr!
        (&mut b)
        mir_obj.mir-op-mov-rr
        0
        abi.compiler-reg-id-rax
        abi.compiler-reg-id-rbx)
      (push-epilogue! (&mut b) mir_obj.mir-op-ret 0)
      (ints.push-ref! (&mut ends.at) (- b.instrs.len 1)))
    (mir_obj.mir-fn-builder-begin-block! (&mut b))
    (mir_obj.mir-fn-builder-note-loc! (&mut b) (packed-loc 1 11 5))
    (mir_obj.mir-fn-builder-push-instr!
      (&mut b)
      mir_obj.mir-op-call-sym
      8
      0
      0
      0
      0
      0
      0
      h)
    (mir_leaf.merge-tails! (&mut b) (& ends))
    (set!
      b.debug-fn
      (mir_dbg.mir-debug-sink-push-fn!
        dbg-sink
        (& (mir_dbg.MirDebugFn 0 "f" "a.tl" 7 3 true 0 0 0 "" 0 0 0 0 0 0))))
    (mir_obj.mir-fn-builder-commit! sink "f" false false 1 (& b))
    (mir_obj.mir-data-sink-finish sink (text_buf.empty))))

(test
  mir-debug-linux-function-merged-exit-frame
  ;; A dropped copy takes its call-frame and line rows along: the body runs on
  ;; framed, and only the kept `ret` is followed by a re-framed block.
  (let
    [unit-out (merged-exit-fn-unit)]
    [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) false))]
    [ref-asm
      ".file 1 \"a.tl\"
.text
.globl f
.type f,@function
f:
    .cfi_startproc
    .loc 1 7 3
    pushq %rbp
    .cfi_def_cfa_offset 16
    .cfi_offset %rbp, -16
    movq %rsp, %rbp
    .cfi_def_cfa_register %rbp
    pushq %rbx
    .cfi_offset %rbx, -24
    .loc 1 8 5
    addq %rdi, %rax
    je .Lkept
    .loc 1 9 5
    addq %rsi, %rax
    je .Lkept
    .loc 1 10 5
    addq %rdx, %rax
    jne .Lb6
.Lkept:
    .loc 1 22 7
    movq %rbx, %rax
    popq %rbx
    popq %rbp
    .cfi_def_cfa_register %rsp
    .cfi_def_cfa_offset 8
    ret
.Lb6:
    .cfi_def_cfa_register %rbp
    .cfi_def_cfa_offset 16
    .loc 1 11 5
    call h
    .cfi_endproc
    .size f, .-f
"]
    [ref
      (unwrap-object (linux_asm.assemble-linux-x64-object (& ref-asm) false))]
    [sections : (Array String 4)
      (array ".text" ".eh_frame" ".rela.eh_frame" ".debug_line")]
    (for [name (& sections)]
      (test.assert-owned-string-eq
        (elf-section-bytes (& obj.bytes) name)
        (elf-section-bytes (& ref.bytes) name)
        (str_cat.str-cat
          "MIR "
          (string.copy name)
          " after tail merging must match reference assembly")))))

(test
  mir-debug-windows-function-codeview-lines-and-backtrace-row
  (let
    [unit-out (debug-fn-unit true)]
    [obj (unwrap-object (mir_obj.mir-object-unit-assemble (& unit-out) false))]
    [ref-asm
      ".section .debug$S,\"dr\"
.long 4
.cv_stringtable
.cv_file 1 \"a.tl\"
.cv_func_id 0
.text
.globl f
f:
    .cv_loc 0 1 8 5
    addq %rsi, %rdi
    .cv_loc 0 1 9 5
    addq %rdi, %rax
    ret
.Lf_end:
    .section .rdata$TLBSM,\"dr\"
.Lf_name:
    .ascii \"f\"
.Lf_path:
    .ascii \"a.tl\"
    .section .rdata$TLBTM,\"dr\"
    .balign 8
    .quad f
    .quad .Lf_end
    .quad .Lf_name
    .quad 1
    .quad .Lf_path
    .quad 4
    .quad 7
    .quad 3
    .section .debug$S,\"dr\"
    .cv_linetable 0, f, .Lf_end
    .cv_filechecksums
"]
    [ref
      (unwrap-object
        (windows_asm.assemble-windows-x64-object (& ref-asm) false))]
    [bytes (& obj.bytes)]
    [section : i64 -1]
    (for [i (iterator.range 0 (layout.compiler-object-layout-u16-at bytes 2))]
      (when
        (string.is-string-prefix-at bytes ".debug$S" (+ 20 (* i 40)))
        (set! section (+ 20 (* i 40)))))
    (test.assert-true (>= section 0) "MIR COFF object has .debug$S")
    (let
      [start (layout.compiler-object-layout-u32-at bytes (+ section 20))]
      [size (layout.compiler-object-layout-u32-at bytes (+ section 16))]
      [tables : ints.Vec (cv-subsections bytes start size 0xf2)]
      [lines : i64 (array-ref tables.slots 0)]
      (test.assert-i64-eq tables.len 1 "MIR function has a CodeView line table")
      ;; F2: code offset, segment, flags, code size, then one file block.
      (test.assert-i64-eq
        (layout.compiler-object-layout-u32-at bytes (+ lines 16))
        7
        "line table covers both addq and ret")
      (test.assert-i64-eq
        (layout.compiler-object-layout-u32-at bytes (+ lines 24))
        2
        "two CodeView line rows")
      (test.assert-i64-eq
        (layout.compiler-object-layout-u32-at bytes (+ lines 32))
        0
        "first row at f+0")
      (test.assert-i64-eq
        (layout.compiler-object-layout-u32-at bytes (+ lines 36))
        8
        "first row line")
      (test.assert-i64-eq
        (layout.compiler-object-layout-u32-at bytes (+ lines 40))
        3
        "second row after addq")
      (test.assert-i64-eq
        (layout.compiler-object-layout-u32-at bytes (+ lines 44))
        9
        "second row line"))
    (test.assert-true
      (string.eq (& obj.bytes) (& ref.bytes))
      "MIR .cv_loc rows, line table and backtrace row must match reference assembly")))

;; An atomic helper's own definition, inline code at every other level, is an
;; ordinary function here: a frame, a line for its entry, its operation and its
;; return, and homes for all three formals (including the scalar pointer).
(test
  mir-debug-o0-atomic-helpers-are-ordinary-functions
  (let
    [src
      "(import stdlib.runtime)
(define (main) : i64
  (unsafe
    (let
      [p : (MutPtr i64) (int->ptr (cast 4096 : u64) : (MutPtr i64))]
      (runtime.atomic-i64-cas-ptr! p 1 2))))
"]
    [text (o0-debug-asm (& src))]
    [found : i64 -1]
    [name "atomic-i64-cas-ptr!"]
    (for [at (iterator.range 0 (string.string-length (& text)))]
      (when
        (and
          (< found 0)
          (string.is-string-prefix-at (& text) "\ntl_atomic_i64_cas_ptr:\n" at))
        (set! found (+ at 1))))
    (test.assert-true (>= found 0) (string.copy (& name)))
    (let
      [stop : i64 found]
      (while (not (string.is-string-prefix-at (& text) ".cfi_endproc" stop))
        (+= stop 1))
      (let
        [body (string.substring (& text) found (- stop found))]
        [rows (dwarf-formals (& body))]
        (test.assert-true
          (string.contains (& body) (& name))
          "a DWARF5 subprogram")
        (test.assert-i64-eq rows.len 3 "three formals")
        (assert-home-word! (& body) (array-ref rows.slots 0).first)
        (assert-home-word! (& body) (array-ref rows.slots 1).first)
        (assert-home-word! (& body) (array-ref rows.slots 2).first)
        (test.assert-i64-eq
          (count-text (& body) "    .loc ")
          3
          "lines for the entry, the operation and the return")
        (test.assert-i64-eq
          (count-text (& body) "    lock cmpxchgq ")
          1
          "the operation stays inline")))))