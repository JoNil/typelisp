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

(define (find-bytes [bytes : (& str)] [needle : (& str)] [start : i64])
  (:cold) : i64
  (let
    [first (cast (string.string-ref needle 0) : u8)]
    [at (string.index-of-byte bytes start first)]
    (while (and (>= at 0) (not (string.is-string-prefix-at bytes needle at)))
      (set! at (string.index-of-byte bytes (+ at 1) first)))
    at))

;; Put the now known build symbol SYMBOL in place of PENDING, of equal length,
;; at its one occurrence in OBJECT: the ELF string table or `.drectve`.
(define (stamp!
  [object : (&mut archive.Object)]
  [target : be_state.CompilerBackendTarget]
  [pending : (& str)]
  [symbol : (& str)])
  (:cold) : asm.Status
  (let
    [size (string.string-length pending)]
    [at (find-bytes (& object.bytes) pending 0)]
    (when
      (or
        (< at 0)
        (!= (string.string-length symbol) size)
        (>= (find-bytes (& object.bytes) pending (+ at size)) 0))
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
      (when
        (be_state.compiler-backend-target-coff? target)
        (coff_object.refresh-checksum! (&mut out.slots) at))
      (set! object.bytes (buf.byte-buf-builder-finish-string (& out))))
    (Ok unit)))