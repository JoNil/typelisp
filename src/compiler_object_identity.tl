;; Archive identity guards: small typed sections that make two builds of one
;; package fail to link instead of silently mixing their modules.
(import compiler_assemble_linux_x64 as linux_asm)
(import compiler_assemble_windows_x64 as windows_asm)
(import compiler_backend_state as be_state)
(import compiler_coff_asm_object as coff_object)
(import compiler_linux_asm_layout as asm)
(import compiler_linux_asm_reader as reader)
(import compiler_linux_asm_symbols as sym)
(import compiler_object_archive as archive)
(import compiler_object_layout as layout)
(import stdlib.byte_buf_core as buf)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as strings)

;; Make the member IMAGE need SYMBOL, so that linking it pulls in the guard
;; member of the same build.
(define (reference! [image : (&mut asm.Image)] [symbol : (& str)]) : asm.Status
  (when
    image.coff
    (try (asm.select-coff-section! image ".drectve" 1 8 0 -1))
    (for [text (array " /INCLUDE:" (string.copy symbol) " ")]
      (buf.byte-buf-builder-append-string
        (&mut (array-ref image.items.slots image.current).raw)
        text))
    (return (Ok unit)))
  (try (asm.select-elf-section! image ".rodata.tl_pkg_ref" 1 2))
  (try (asm.emit-align! image 4))
  (let
    [id (sym.named! (&mut image.table) symbol)]
    (when (< id 0) (return (Err "invalid identity symbol")))
    ;; `symbol - .`: a position-independent reference that needs no GOT.
    (asm.emit-data-expr! image (sym.Expression id -2 0 "") 4)))

(define (define-symbol! [image : (&mut asm.Image)] [symbol : (& str)]) : asm.Status
  (let
    [id (sym.named! (&mut image.table) symbol)]
    (when (< id 0) (return (Err "invalid identity symbol")))
    (unless
      image.coff
      (set! (array-ref image.table.entries.slots id).visibility 2))
    (sym.set-symbol-global! (&mut image.table) id)
    (try (asm.define-label-id! image id))
    (asm.emit-data-le! image 0 1)))

;; An archive member that defines DEFINED, one byte each, and needs REFERENCED.
;; Without either it is the placeholder member of an empty archive.
(define (member
  [target : be_state.CompilerBackendTarget]
  [name : String]
  [defined : (& strings.Vec)]
  [referenced : (& strings.Vec)]
  [max-bytes : i64]) : archive.ResultMember
  (let
    [windows? (be_state.compiler-backend-target-coff? target)]
    [parser
      (if windows?
        (reader.new-windows-reader)
        (reader.new-reader))]
    (when
      (> defined.len 0)
      (try
        (if windows?
          (asm.select-coff-section! (&mut parser.image) ".rdata" 1 0 0 -1)
          (asm.select-elf-section! (&mut parser.image) ".rodata.tl_pkg_id" 1 2))))
    (for [symbol defined]
      (try (define-symbol! (&mut parser.image) symbol)))
    (for [symbol referenced]
      (try (reference! (&mut parser.image) symbol)))
    (unless
      windows?
      (try (asm.select-elf-section! (&mut parser.image) ".note.GNU-stack" 0 0)))
    (archive.member
      name
      target
      (try
        (if windows?
          (windows_asm.assemble-windows-image
            (&mut parser.image)
            (& parser.unwind)
            (& parser.codeview)
            true)
          (linux_asm.assemble-image (&mut parser.image) (& parser.debug) true)))
      max-bytes)))

;; Where a serialized object names the build it needs: the raw data of one
;; section, INDEX in the section table.
(defstruct Span
  (index i64)
  (start i64)
  (size i64))

;; COFF names it in `.drectve`, ELF in the symbols' string table. User data
;; may hold the same bytes elsewhere, and a section without file data, such as
;; `.bss`, has a size but no bytes.
(define (identity-span [object : (& str)] [coff? : bool])
  (:cold) : Span
  (if coff?
    (for [i (iterator.range 0 (layout.compiler-object-layout-u16-at object 2))]
      (let
        [row (+ 20 (* i 40))]
        (when
          (string.is-string-prefix-at object ".drectve" row)
          (return
            (Span
              i
              (layout.compiler-object-layout-u32-at object (+ row 20))
              (layout.compiler-object-layout-u32-at object (+ row 16)))))))
    ;; Objects stay below 1 GiB: the low half of an ELF offset is all of it.
    (let
      [rows (layout.compiler-object-layout-u32-at object 40)]
      (for [i
        (iterator.range 0 (layout.compiler-object-layout-u16-at object 60))]
        (let
          [row (+ rows (* i 64))]
          (when
            (= (layout.compiler-object-layout-u32-at object (+ row 4)) 2)
            (let
              [index (layout.compiler-object-layout-u32-at object (+ row 40))]
              [strings (+ rows (* index 64))]
              (return
                (Span
                  index
                  (layout.compiler-object-layout-u32-at object (+ strings 24))
                  (layout.compiler-object-layout-u32-at object (+ strings 32))))))))))
  (Span -1 0 0))

;; Put the now known build symbol SYMBOL in place of PENDING, of equal length,
;; at its one occurrence among the names in OBJECT.
(define (stamp!
  [object : (&mut archive.Object)]
  [target : be_state.CompilerBackendTarget]
  [pending : (& str)]
  [symbol : (& str)])
  (:cold) : asm.Status
  (let
    [coff? (be_state.compiler-backend-target-coff? target)]
    [size (string.string-length pending)]
    [span (identity-span (& object.bytes) coff?)]
    [at : i64 0]
    [found : i64 0]
    ;; The text around the whole symbol: a longer name may contain it.
    [before
      (if coff?
        ':'
        '\0')]
    [after
      (if coff?
        ' '
        '\0')]
    (for [i (iterator.range (+ span.start 1) (- (+ span.start span.size) size))]
      (when
        (and
          (string.is-string-prefix-at (& object.bytes) pending i)
          (= (string.string-ref (& object.bytes) (- i 1)) before)
          (= (string.string-ref (& object.bytes) (+ i size)) after))
        (+= found 1)
        (set! at i)))
    (when
      (or (!= found 1) (!= (string.string-length symbol) size))
      (return (Err "Error: archive member does not have one package identity")))
    (let
      [out (buf.byte-buf-builder-new)]
      (buf.byte-buf-builder-append-string
        (&mut out)
        (string.copy (& object.bytes)))
      (for [i (iterator.range 0 size)]
        (set!
          (array-ref out.slots (+ at i))
          (cast (string.string-ref symbol i) : u8)))
      (when coff? (coff_object.refresh-checksum! (&mut out.slots) span.index))
      (set! object.bytes (buf.byte-buf-builder-finish-string (& out))))
    (Ok unit)))