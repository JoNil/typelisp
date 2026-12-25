;; Archive command-line resolution order and pending-edge marking for PE (#12742).
(import compiler_archive as archive)
(import compiler_assemble_windows_x64 as coff_asm)
(import compiler_backend_state as target)
(import compiler_object_archive as summary)
(import linker_explain as explain)
(import linker_gc_core as gc)
(import linker_pe_imports as imp)
(import linker_pe_input as input)
(import linker_pe_resolve as resolve)
(import linker_static_graph as graph)
(import stdlib.byte_buf as buf)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.test)

(define (assemble [text : (& str)]) : summary.Object
  (match (coff_asm.assemble-windows-x64-object text true)
    [(Ok obj) obj]
    [(Err why) (io.panic (string.copy (& why)))]))

(define (object-bytes [text : (& str)]) : (__tl_dyn-array u8)
  (buf.to-array (buf.from-string (assemble text).bytes)))

(define (make-lib [member-name : String] [asm-text : (& str)]) : String
  (let
    [format (target.CompilerBackendTarget.Windows)]
    (match (archive.encode
      (__tl_make-array (summary.Member member-name format (assemble asm-text)))
      format
      (archive.default-limits))
      [(Ok bytes) (buf.to-string bytes)]
      [(Err why) (io.panic (string.copy (& why)))])))

(define (status-text [status : graph.Status]) : String
  (match status
    [(Ok) "ok"]
    [(Err why) why]))

(defstruct Outcome
  (status String)
  (duplicate bool)
  (loaded-files i64)
  (graph graph.Graph)
  (imports imp.State))

(define (run-two-libs
  [primary-asm : (& str)]
  [lib0-name : (& str)]
  [lib0-bytes : String]
  [lib1-name : (& str)]
  [lib1-bytes : String]) : Outcome
  (let
    [g (graph.new)]
    [libs (resolve.new)]
    [s (imp.new)]
    [inspect (resolve.inspection false)]
    (graph.add-section!
      (&mut g)
      (graph.LinkSection "" 0 1 0 (__tl_make-array u8 0) -1 -1 0))
    (graph.discard! (&mut g) 0 (gc.NotAllocated))
    (test.assert-string-eq
      (& (status-text (resolve.add-archive! (&mut libs) lib0-name lib0-bytes)))
      "ok"
      "first archive indexed")
    (test.assert-string-eq
      (& (status-text (resolve.add-archive! (&mut libs) lib1-name lib1-bytes)))
      "ok"
      "second archive indexed")
    (explain.file! (&mut g.explain) lib0-name)
    (explain.file! (&mut g.explain) lib1-name)
    (test.assert-string-eq
      (&
        (status-text
          (resolve.admit!
            (&mut g)
            (&mut libs.policy)
            (&mut inspect)
            (input.primary)
            (object-bytes primary-asm))))
      "ok"
      "primary admitted")
    (let
      [status
        (status-text
          (resolve.select! (&mut g) (&mut libs) (&mut s) (&mut inspect)))]
      [loaded : i64 0]
      (for [i (iterator.range 0 libs.members.len)]
        (when (array-ref libs.members.slots i).loaded (+= loaded 1)))
      (Outcome
        status
        (match (& g.failure)
          [(DuplicateSymbol) true]
          [_ false])
        loaded
        g
        s))))

(define u0-asm : String
  ".text\n.globl k\nk: movl $1, %eax\nret\n")
(define u1-asm : String
  ".text\n.globl h\nh: movl $10, %eax\nret\n.globl k\nk: movl $2, %eax\nret\n")

(define (assert-dup-k [o : (& Outcome)] [label : (& str)]) : unit
  (test.assert-true o.duplicate (string.copy label))
  (test.assert-true
    (string.contains (& o.status) "duplicate symbol: k")
    (string.copy (& o.status)))
  (test.assert-true
    (string.contains (& o.status) "u0.lib")
    (string.copy (& o.status)))
  (test.assert-true
    (string.contains (& o.status) "u1.lib")
    (string.copy (& o.status))))

;; #12742: `call k` then `call h` prepends `h` ahead of `k`, yet `u0.lib`
;; must still be extracted for `k` before `u1.lib` is extracted for `h`.
(test
  pe-archive-order-single-section
  (let
    [primary ".text\n.globl _tl_start\n_tl_start: call k\ncall h\nret\n"]
    [u0-first
      (run-two-libs
        (& primary)
        "u0.lib"
        (make-lib "u0.obj" (& u0-asm))
        "u1.lib"
        (make-lib "u1.obj" (& u1-asm)))]
    [u1-first
      (run-two-libs
        (& primary)
        "u1.lib"
        (make-lib "u1.obj" (& u1-asm))
        "u0.lib"
        (make-lib "u0.obj" (& u0-asm)))]
    (assert-dup-k (& u0-first) "u0 u1 rejects duplicate k")
    (test.assert-string-eq (& u1-first.status) "ok" "u1 u0 links")
    (test.assert-i64-eq u1-first.loaded-files 1 "u1 u0 loads only u1.lib")))

;; Multi-section reachability: `main` calls `f1` -> `h` and `f2` -> `k`.
(test
  pe-archive-order-multi-section
  (let
    [primary
      ".text
.globl _tl_start
_tl_start: call f2
call f1
ret
.section .text$f1,\"xr\",discard,f1
.globl f1
f1: call h
ret
.section .text$f2,\"xr\",discard,f2
.globl f2
f2: call k
ret
"]
    [u0-first
      (run-two-libs
        (& primary)
        "u0.lib"
        (make-lib "u0.obj" (& u0-asm))
        "u1.lib"
        (make-lib "u1.obj" (& u1-asm)))]
    [u1-first
      (run-two-libs
        (& primary)
        "u1.lib"
        (make-lib "u1.obj" (& u1-asm))
        "u0.lib"
        (make-lib "u0.obj" (& u0-asm)))]
    (assert-dup-k (& u0-first) "multi-section u0 u1 rejects duplicate k")
    (test.assert-string-eq (& u1-first.status) "ok" "multi-section u1 u0 links")
    (test.assert-i64-eq
      u1-first.loaded-files
      1
      "multi-section u1 u0 loads only u1.lib")))

;; A pending reference whose symbol becomes defined while another pending edge
;; extracts its member must still follow its COMDAT section.
(test
  pe-archive-order-pending-defined-follows-comdat
  (let
    [primary
      ".text\n.globl _tl_start\n_tl_start: call shared_c\ncall trigger\nret\n"]
    [lib0
      ".text
.globl trigger
trigger: ret
.section .text$sc,\"xr\",discard,shared_c
.globl shared_c
shared_c: call downstream
ret
"]
    [lib1 ".text\n.globl downstream\ndownstream: ret\n"]
    [out
      (run-two-libs
        (& primary)
        "first.lib"
        (make-lib "first.obj" (& lib0))
        "second.lib"
        (make-lib "second.obj" (& lib1)))]
    [sc (graph.global (& out.graph) "shared_c")]
    [ds (graph.global (& out.graph) "downstream")]
    (test.assert-string-eq (& out.status) "ok" "comdat follow links")
    (test.assert-true (>= sc 0) "shared_c defined")
    (test.assert-true
      (graph.live? (& out.graph) (array-ref out.graph.symbols.slots sc).section)
      "shared_c COMDAT section followed")
    (test.assert-true (>= ds 0) "downstream extracted")
    (test.assert-true
      (graph.live? (& out.graph) (array-ref out.graph.symbols.slots ds).section)
      "downstream section live")))

;; Non-archive builtin fallbacks yield to archive-backed pending edges.
(test
  pe-archive-order-builtin-yields-to-archives
  (let
    [primary
      ".text\n.globl _tl_start\n_tl_start: call k\ncall h\ncall CloseHandle\nret\n"]
    [u0-first
      (run-two-libs
        (& primary)
        "u0.lib"
        (make-lib "u0.obj" (& u0-asm))
        "u1.lib"
        (make-lib "u1.obj" (& u1-asm)))]
    [u1-first
      (run-two-libs
        (& primary)
        "u1.lib"
        (make-lib "u1.obj" (& u1-asm))
        "u0.lib"
        (make-lib "u0.obj" (& u0-asm)))]
    (assert-dup-k (& u0-first) "builtin does not mask duplicate k")
    (test.assert-string-eq (& u1-first.status) "ok" "u1 u0 with builtin links")
    (test.assert-i64-eq u1-first.imports.rows.len 1 "CloseHandle import row")))