;; Archive command-line resolution order and pending-edge marking for PE (#12742).
(import compiler_archive as archive)
(import compiler_assemble_windows_x64 as coff_asm)
(import compiler_backend_state as target)
(import compiler_object_archive as summary)
(import compiler_object_coff as coff)
(import compiler_object_layout as layout)
(import linker_coff_resolve_core as rc)
(import linker_explain as explain)
(import linker_gc_core as gc)
(import linker_pe_imports as imp)
(import linker_pe_input as input)
(import linker_pe_resolve as resolve)
(import linker_static_graph as graph)
(import stdlib.byte_buf as buf)
(import stdlib.byte_buf_core as buf_core)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.test)
(import stdlib.vector)
(import (vector.vector summary.Export core) as exports)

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

(define (make-lib-objs
  [m0-name : String]
  [m0 : summary.Object]
  [m1-name : String]
  [m1 : summary.Object]) : String
  (match (archive.encode
    (__tl_make-array
      (summary.Member m0-name (target.CompilerBackendTarget.Windows) m0)
      (summary.Member m1-name (target.CompilerBackendTarget.Windows) m1))
    (target.CompilerBackendTarget.Windows)
    (archive.default-limits))
    [(Ok bytes) (buf.to-string bytes)]
    [(Err why) (io.panic (string.copy (& why)))]))

(define (make-lib-three
  [m0-name : String]
  [m0 : summary.Object]
  [m1-name : String]
  [m1 : summary.Object]
  [m2-name : String]
  [m2 : summary.Object]) : String
  (match (archive.encode
    (__tl_make-array
      (summary.Member m0-name (target.CompilerBackendTarget.Windows) m0)
      (summary.Member m1-name (target.CompilerBackendTarget.Windows) m1)
      (summary.Member m2-name (target.CompilerBackendTarget.Windows) m2))
    (target.CompilerBackendTarget.Windows)
    (archive.default-limits))
    [(Ok bytes) (buf.to-string bytes)]
    [(Err why) (io.panic (string.copy (& why)))]))

(define (make-lib-obj [member-name : String] [obj : summary.Object]) : String
  (let
    [format (target.CompilerBackendTarget.Windows)]
    (match (archive.encode
      (__tl_make-array (summary.Member member-name format obj))
      format
      (archive.default-limits))
      [(Ok bytes) (buf.to-string bytes)]
      [(Err why) (io.panic (string.copy (& why)))])))

;; Minimal COFF object with a 1-byte `.text` defining `sym` (<=8 bytes) and a
;; `.drectve` section carrying `directive`.
(define (make-drectve-obj [sym : (& str)] [directive : (& str)]) : summary.Object
  (let
    [out (buf_core.byte-buf-builder-new)]
    [dir-len (string.string-length directive)]
    [sym-off (+ 101 dir-len)]
    (coff.compiler-object-coff-push-file-header! (&mut out) 2 sym-off 1)
    (coff.compiler-object-coff-push-section-header!
      (&mut out)
      ".text"
      (& (coff.CoffSectionHeader 0 1 100 0 0 0x60100020)))
    (coff.compiler-object-coff-push-section-header!
      (&mut out)
      ".drectve"
      (& (coff.CoffSectionHeader 0 dir-len 101 0 0 0x00100a00)))
    (layout.compiler-object-layout-push-u8! (&mut out) 0xc3)
    (for [i (iterator.range 0 dir-len)]
      (layout.compiler-object-layout-push-u8!
        (&mut out)
        (cast (string.string-ref directive i) : i64)))
    (coff.compiler-object-coff-push-name8! (&mut out) sym)
    (layout.compiler-object-layout-push-u32! (&mut out) 0)
    (layout.compiler-object-layout-push-u16! (&mut out) 1)
    (layout.compiler-object-layout-push-u16! (&mut out) 0)
    (layout.compiler-object-layout-push-u8! (&mut out) 2)
    (layout.compiler-object-layout-push-u8! (&mut out) 0)
    (layout.compiler-object-layout-push-u32! (&mut out) 4)
    (let
      [syms (exports.new)]
      (exports.push-ref! (&mut syms) (summary.Export (string.copy sym) 0))
      (summary.Object
        (buf_core.byte-buf-builder-to-string (& out))
        (summary.ExportSummary syms (string.string-length sym))))))

(define (run-one-lib
  [primary-asm : (& str)]
  [lib-name : (& str)]
  [lib-bytes : String]
  [alt-from : (& str)]
  [alt-to : (& str)]) : Outcome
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
      (& (status-text (resolve.add-archive! (&mut libs) lib-name lib-bytes)))
      "ok"
      "archive indexed")
    (explain.file! (&mut g.explain) lib-name)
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
    (when
      (> (string.string-length alt-from) 0)
      (test.assert-string-eq
        (&
          (status-text
            (rc.alternate! (&mut libs.policy) (&mut g) alt-from alt-to 1)))
        "ok"
        "alternate registered"))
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

(define (run-two-libs-policy
  [primary-asm : (& str)]
  [lib0-name : (& str)]
  [lib0-bytes : String]
  [lib1-name : (& str)]
  [lib1-bytes : String]
  [weak-name : (& str)]
  [weak-target : (& str)]
  [alt0-from : (& str)]
  [alt0-to : (& str)]
  [alt1-from : (& str)]
  [alt1-to : (& str)]
  [inc0 : (& str)]
  [inc1 : (& str)]) : Outcome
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
    (when
      (> (string.string-length weak-name) 0)
      (rc.weak-reference! (&mut libs.policy) (& g) weak-name))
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
    (when
      (> (string.string-length weak-name) 0)
      (let
        [tag g.symbols.len]
        (test.assert-string-eq
          (&
            (status-text
              (graph.add-symbol!
                (&mut g)
                (graph.LinkSymbol
                  (string.copy weak-target)
                  graph.undefined
                  0
                  true
                  false
                  false
                  false
                  0
                  0
                  0))))
          "ok"
          "weak tag added")
        (test.assert-string-eq
          (&
            (status-text
              (rc.weak-alias! (&mut libs.policy) (&mut g) weak-name tag 1)))
          "ok"
          "weak alias registered")))
    (when
      (> (string.string-length alt0-from) 0)
      (test.assert-string-eq
        (&
          (status-text
            (rc.alternate! (&mut libs.policy) (&mut g) alt0-from alt0-to 1)))
        "ok"
        "alt0 registered"))
    (when
      (> (string.string-length alt1-from) 0)
      (test.assert-string-eq
        (&
          (status-text
            (rc.alternate! (&mut libs.policy) (&mut g) alt1-from alt1-to 1)))
        "ok"
        "alt1 registered"))
    (when
      (> (string.string-length inc0) 0)
      (rc.include! (&mut libs.policy) inc0 1))
    (when
      (> (string.string-length inc1) 0)
      (rc.include! (&mut libs.policy) inc1 1))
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

;; Same-archive member order: m1(k) then m2(h, k) must extract m1 first and
;; reject duplicate `k`, whereas m2 then m1 links by loading only m2.
(test
  pe-archive-order-same-archive-members
  (let
    [primary ".text\n.globl _tl_start\n_tl_start: call k\ncall h\nret\n"]
    [m1-first
      (run-one-lib
        (& primary)
        "same.lib"
        (make-lib-objs
          "m1.obj"
          (assemble (& u0-asm))
          "m2.obj"
          (assemble (& u1-asm)))
        ""
        "")]
    [m2-first
      (run-one-lib
        (& primary)
        "same.lib"
        (make-lib-objs
          "m2.obj"
          (assemble (& u1-asm))
          "m1.obj"
          (assemble (& u0-asm)))
        ""
        "")]
    (test.assert-true
      m1-first.duplicate
      "same-archive m1 m2 rejects duplicate k")
    (test.assert-true
      (string.contains (& m1-first.status) "duplicate symbol: k")
      (string.copy (& m1-first.status)))
    (test.assert-true
      (string.contains (& m1-first.status) "same.lib")
      (string.copy (& m1-first.status)))
    (test.assert-string-eq (& m2-first.status) "ok" "same-archive m2 m1 links")
    (test.assert-i64-eq
      m2-first.loaded-files
      1
      "same-archive m2 m1 loads 1 member")))

;; Weak external chain (.weak w; .set w, k) ranks by target archive member
;; order, so `call w; call h` extracts u0(k) before u1(h, k).
(test
  pe-archive-order-weak-external
  (let
    [primary ".text\n.globl _tl_start\n_tl_start: call w\ncall h\nret\n"]
    [u0-first
      (run-two-libs-policy
        (& primary)
        "u0.lib"
        (make-lib "u0.obj" (& u0-asm))
        "u1.lib"
        (make-lib "u1.obj" (& u1-asm))
        "w"
        "k"
        ""
        ""
        ""
        ""
        ""
        "")]
    [u1-first
      (run-two-libs-policy
        (& primary)
        "u1.lib"
        (make-lib "u1.obj" (& u1-asm))
        "u0.lib"
        (make-lib "u0.obj" (& u0-asm))
        "w"
        "k"
        ""
        ""
        ""
        ""
        ""
        "")]
    (assert-dup-k (& u0-first) "weak w->k with u0 u1 rejects duplicate k")
    (test.assert-string-eq
      (& u1-first.status)
      "ok"
      "weak w->k with u1 u0 links")
    (test.assert-i64-eq
      u1-first.loaded-files
      1
      "weak w->k u1 u0 loads only u1.lib")))

;; /ALTERNATENAME chains rank in archive order behind direct hits and ahead of
;; unresolved symbols (so an extracted member can supply an alias for `missing`).
(test
  pe-archive-order-alternatename
  (let
    [pair-asm ".text\n.globl _tl_start\n_tl_start: call a\ncall c\nret\n"]
    [u0-first
      (run-two-libs-policy
        (& pair-asm)
        "u0.lib"
        (make-lib "u0.obj" (& u0-asm))
        "u1.lib"
        (make-lib "u1.obj" (& u1-asm))
        ""
        ""
        "a"
        "k"
        "c"
        "h"
        ""
        "")]
    [u1-first
      (run-two-libs-policy
        (& pair-asm)
        "u1.lib"
        (make-lib "u1.obj" (& u1-asm))
        "u0.lib"
        (make-lib "u0.obj" (& u0-asm))
        ""
        ""
        "a"
        "k"
        "c"
        "h"
        ""
        "")]
    [direct-vs-alt
      (run-two-libs-policy
        ".text\n.globl _tl_start\n_tl_start: call a\ncall h\nret\n"
        "u0.lib"
        (make-lib "u0.obj" (& u0-asm))
        "u1.lib"
        (make-lib "u1.obj" (& u1-asm))
        ""
        ""
        "a"
        "k"
        ""
        ""
        ""
        "")]
    [missing-resolved
      (run-one-lib
        ".text\n.globl _tl_start\n_tl_start: call a\ncall missing\nret\n"
        "u0.lib"
        (make-lib-obj
          "u0.obj"
          (make-drectve-obj "b" " /alternatename:missing=b"))
        "a"
        "b")]
    (assert-dup-k
      (& u0-first)
      "alternatename a=k c=h u0 u1 rejects duplicate k")
    (test.assert-string-eq
      (& u1-first.status)
      "ok"
      "alternatename a=k c=h u1 u0 links")
    (test.assert-i64-eq
      u1-first.loaded-files
      1
      "alternatename u1 u0 loads only u1.lib")
    (test.assert-string-eq
      (& direct-vs-alt.status)
      "ok"
      "direct h beats alt a=k")
    (test.assert-i64-eq
      direct-vs-alt.loaded-files
      1
      "direct h loads only u1.lib")
    (test.assert-string-eq
      (& missing-resolved.status)
      "ok"
      "alt target extracted before missing")
    (test.assert-true
      (>= (graph.global (& missing-resolved.graph) "missing") 0)
      "missing bound")))

;; /INCLUDE roots enter `mark!`'s ranked worklist instead of extracting eagerly:
;; both `/include:h` + `call k` and `/include:h /include:k` against u0(k) u1(h,k)
;; extract u0 first and reject duplicate `k`.
(test
  pe-archive-order-include
  (let
    [inc-and-call-u0
      (run-two-libs-policy
        ".text\n.globl _tl_start\n_tl_start: call k\nret\n"
        "u0.lib"
        (make-lib "u0.obj" (& u0-asm))
        "u1.lib"
        (make-lib "u1.obj" (& u1-asm))
        ""
        ""
        ""
        ""
        ""
        ""
        "h"
        "")]
    [inc-and-call-u1
      (run-two-libs-policy
        ".text\n.globl _tl_start\n_tl_start: call k\nret\n"
        "u1.lib"
        (make-lib "u1.obj" (& u1-asm))
        "u0.lib"
        (make-lib "u0.obj" (& u0-asm))
        ""
        ""
        ""
        ""
        ""
        ""
        "h"
        "")]
    [two-inc-u0
      (run-two-libs-policy
        ".text\n.globl _tl_start\n_tl_start: ret\n"
        "u0.lib"
        (make-lib "u0.obj" (& u0-asm))
        "u1.lib"
        (make-lib "u1.obj" (& u1-asm))
        ""
        ""
        ""
        ""
        ""
        ""
        "h"
        "k")]
    [two-inc-u1
      (run-two-libs-policy
        ".text\n.globl _tl_start\n_tl_start: ret\n"
        "u1.lib"
        (make-lib "u1.obj" (& u1-asm))
        "u0.lib"
        (make-lib "u0.obj" (& u0-asm))
        ""
        ""
        ""
        ""
        ""
        ""
        "h"
        "k")]
    [member-inc
      (run-one-lib
        ".text\n.globl _tl_start\n_tl_start: call k\ncall trig\nret\n"
        "same.lib"
        (make-lib-three
          "m0.obj"
          (make-drectve-obj "trig" " /include:h")
          "m1.obj"
          (assemble (& u0-asm))
          "m2.obj"
          (assemble (& u1-asm)))
        ""
        "")]
    [h-id (graph.global (& two-inc-u1.graph) "h")]
    (assert-dup-k
      (& inc-and-call-u0)
      "/include:h + call k u0 u1 rejects duplicate k")
    (test.assert-string-eq
      (& inc-and-call-u1.status)
      "ok"
      "/include:h + call k u1 u0 links")
    (test.assert-i64-eq
      inc-and-call-u1.loaded-files
      1
      "/include:h + call k loads only u1")
    (assert-dup-k
      (& two-inc-u0)
      "/include:h /include:k u0 u1 rejects duplicate k")
    (test.assert-string-eq
      (& two-inc-u1.status)
      "ok"
      "/include:h /include:k u1 u0 links")
    (test.assert-i64-eq
      two-inc-u1.loaded-files
      1
      "/include:h /include:k loads only u1")
    (test.assert-true
      member-inc.duplicate
      "member /include:h ranks behind earlier m1(k)")
    (test.assert-true
      (string.contains (& member-inc.status) "duplicate symbol: k")
      (string.copy (& member-inc.status)))
    (test.assert-true (>= h-id 0) "included h defined")
    (test.assert-true
      (graph.live?
        (& two-inc-u1.graph)
        (array-ref two-inc-u1.graph.symbols.slots h-id).section)
      "included h section rooted live")))