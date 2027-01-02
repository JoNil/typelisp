;; Focused semantic-cache tests live outside the unified CLI import closure.
(cfg test (import stdlib.iterator))
(cfg test (import stdlib.arena))
(cfg test (import stdlib.byte_buf))
(cfg test (import stdlib.fs))
(cfg test (import stdlib.io))
(cfg test (import stdlib.string))
(cfg test (import stdlib.vector))
(cfg test (import (vector.vector String) as lsp_svec))
(cfg test (import compiler_semantic_index as sem))
(cfg test (import compiler_semantic_index_tests as sem_tests))
(cfg test (import compiler_load))
(cfg test (import read as reader))
(cfg test (import lsp_frame_core as lsp))
(cfg test (import lsp_frame_core_tests as lsp_tests))
(cfg test (import lsp_vector_families as lvf))
(cfg test (import (vector.vector lvf.LspDeclEntry core) as lsp_decl_vec))
(cfg test (import (vector.vector lvf.LspDocument core) as lsp_document_vec))

(cfg
  test
  (define (lsp-workspace-semantic-smoke-workspace-state
    [state : lvf.LspServerState]
    [shared-path : (& shared-path str)]
    [shared-text : (& shared-text str)]
    [open-path : (& open-path str)]
    [open-text : (& open-text str)]
    [closed-path : (& closed-path str)]
    [closed-text : (& closed-text str)]
    [noise-path : (& noise-path str)]
    [noise-text : (& noise-text str)]) : lvf.LspServerState
    (let
      [previous : i64 (arena.tl_arena_current)]
      [owner : i64 (arena.tl_arena_make)]
      [_install : unit
        (unsafe
          (arena.tl_arena_set owner))]
      [draft : lvf.LspServerState (lsp.lsp-server-state-copy-in-current state)]
      [no-root : lvf.LspWorkspaceRootLookup Missing]
      (lsp.lsp-workspace-index-add-text-source!
        (&mut draft.workspace)
        (& no-root)
        (string.copy shared-path)
        (string.copy shared-text)
        true)
      (lsp.lsp-workspace-index-add-text-source!
        (&mut draft.workspace)
        (& no-root)
        (string.copy open-path)
        (string.copy open-text)
        true)
      (lsp.lsp-workspace-index-add-text-source!
        (&mut draft.workspace)
        (& no-root)
        (string.copy closed-path)
        (string.copy closed-text)
        false)
      (lsp.lsp-workspace-index-add-text-source!
        (&mut draft.workspace)
        (& no-root)
        (string.copy noise-path)
        (string.copy noise-text)
        false)
      (lsp.lsp-server-state-finish-swap state draft owner previous))))

(cfg
  test
  (define (lsp-workspace-semantic-smoke-invalidate-state
    [state : lvf.LspServerState]
    [path : (& path str)]) : lvf.LspServerState
    (let
      [previous : i64 (arena.tl_arena_current)]
      [owner : i64 (arena.tl_arena_make)]
      [_install : unit
        (unsafe
          (arena.tl_arena_set owner))]
      [draft : lvf.LspServerState (lsp.lsp-server-state-copy-in-current state)]
      (lsp.lsp-workspace-semantic-cache-invalidate-path!
        (&mut draft.semantic-cache)
        path)
      (lsp.lsp-server-state-finish-swap state draft owner previous))))

(cfg
  test
  (define (lsp-workspace-semantic-smoke-add-source-state
    [state : lvf.LspServerState]
    [path : (& path str)]
    [text : (& text str)]
    [overlay : bool]) : lvf.LspServerState
    (let
      [previous : i64 (arena.tl_arena_current)]
      [owner : i64 (arena.tl_arena_make)]
      [_install : unit
        (unsafe
          (arena.tl_arena_set owner))]
      [draft : lvf.LspServerState (lsp.lsp-server-state-copy-in-current state)]
      [no-root : lvf.LspWorkspaceRootLookup Missing]
      (lsp.lsp-workspace-index-add-text-source!
        (&mut draft.workspace)
        (& no-root)
        (string.copy path)
        (string.copy text)
        overlay)
      (lsp.lsp-server-state-finish-swap state draft owner previous))))

(cfg
  test
  (define (lsp-workspace-semantic-test-retained-owners
    [state : (& state lvf.LspServerState)]) : i64
    (let
      [count : i64 0]
      [doc-view : (& state (Slice lvf.LspDocument))
        (lsp_document_vec.view (& state.documents))]
      (for [index (iterator.range 0 (array-length doc-view))]
        (if (array-ref doc-view index).semantic.present
          (+= count 1)
          unit))
      (for [index (iterator.range 0 state.semantic-cache.len)]
        (if (> (array-ref state.semantic-cache.slots index).index.owner-arena 0)
          (+= count 1)
          unit))
      count)))

(cfg
  test
  (define (lsp-workspace-semantic-test-retained-records
    [state : (& state lvf.LspServerState)]) : i64
    (let
      [count : i64 0]
      [doc-view : (& state (Slice lvf.LspDocument))
        (lsp_document_vec.view (& state.documents))]
      (for [index (iterator.range 0 (array-length doc-view))]
        (let
          [doc : (& state lvf.LspDocument) (& (array-ref doc-view index))]
          (if doc.semantic.present
            (+=
              count
              (sem.compiler-semantic-source-index-len (& doc.semantic.index)))
            unit)))
      (for [index (iterator.range 0 state.semantic-cache.len)]
        (let
          [entry : (& state lvf.LspWorkspaceSemanticCacheEntry)
            (& (array-ref state.semantic-cache.slots index))]
          (if (> entry.index.owner-arena 0)
            (+= count (sem.compiler-semantic-source-index-len (& entry.index)))
            unit)))
      count)))

(cfg
  test
  (define (lsp-workspace-semantic-test-role-tag
    [role : (& role sem.CompilerSemanticRecordRole)]) : i64
    (match (deref role)
      [(Definition) 0]
      [(Use) 1]
      [(TemplateUse) 2])))

(cfg
  test
  (define (lsp-workspace-semantic-smoke-query-complete?
    [query : (& query lsp.LspWorkspaceSemanticQuery)]) : bool
    (= query.completeness 0)))

(cfg
  test
  (define (lsp-workspace-semantic-smoke-query-incomplete?
    [query : (& query lsp.LspWorkspaceSemanticQuery)]) : bool
    (= query.completeness 2)))

(cfg
  test
  (define (lsp-workspace-semantic-smoke-fact-at?
    [facts : (& facts lsp.LspWorkspaceSemanticQuery)]
    [path : String]
    [role : sem.CompilerSemanticRecordRole]) : bool
    (let
      [normalized : String (lsp.lsp-normalized-absolute-path path)]
      [wanted-role : i64 (lsp-workspace-semantic-test-role-tag (& role))]
      [index : i64 0]
      [found : bool false]
      (while (and (< index facts.len) (not found))
        (let
          [fact : lvf.LspWorkspaceSemanticFact
            (lsp.lsp-workspace-semantic-facts-get facts index)]
          (if (and
            (string.eq fact.span.path normalized)
            (= (lsp-workspace-semantic-test-role-tag (& fact.role)) wanted-role))
            (set! found true)
            unit)
          (+= index 1)))
      found)))

(cfg
  test
  (define (lsp-workspace-semantic-cache-smoke-with-open
    [owners-before : i64]
    [shared-path : String]
    [shared-text : String]
    [open-path : String]
    [open-text : String]
    [closed-path : String]
    [closed-text : String]
    [noise-path : String]
    [noise-text : String]
    [shared-index : sem.CompilerSemanticSourceIndex]
    [open-index : sem.CompilerSemanticSourceIndex]) : bool
    (let
      [shared-uri : String (lsp.lsp-path-to-file-uri (& shared-path))]
      [open-uri : String (lsp.lsp-path-to-file-uri (& open-path))]
      [docs : lsp_document_vec.Vec
        (lsp_tests.lsp-semantic-smoke-install
          (lsp_tests.lsp-semantic-smoke-install
            (lsp_document_vec.new)
            (& shared-uri)
            (& shared-path)
            (& shared-text)
            1
            shared-index)
          (& open-uri)
          (& open-path)
          (& open-text)
          1
          open-index)]
      [empty-state : lvf.LspServerState (lsp.lsp-server-state-new)]
      [document-state : lvf.LspServerState
        (match (lsp.lsp-server-state-copy-document-result
          empty-state
          (Continue docs)
          false)
          [(Continue next) next]
          [(Exit next) next])]
      [workspace-state : lvf.LspServerState
        (lsp-workspace-semantic-smoke-workspace-state
          document-state
          (& shared-path)
          (& shared-text)
          (& open-path)
          (& open-text)
          (& closed-path)
          (& closed-text)
          (& noise-path)
          (& noise-text))]
      [roots : lsp_svec.Vec (lsp_svec.new)]
      [cold-state : lvf.LspServerState
        (lsp.lsp-server-state-refresh-semantic-cache-ref
          workspace-state
          (& roots))]
      [shared-doc-index : i64
        (lsp.lsp-documents-find-index (& cold-state.documents) (& shared-uri))]
      [shared-doc-view : (& cold-state (Slice lvf.LspDocument))
        (lsp_document_vec.view (& cold-state.documents))]
      [shared-doc : (& cold-state lvf.LspDocument)
        (& (array-ref shared-doc-view shared-doc-index))]
      [definition-index : i64
        (sem_tests.compiler-semantic-source-index-find-definition
          (& shared-doc.semantic.index)
          shared-path
          "target-value")]
      [definition : sem.CompilerSemanticRecord
        (sem.compiler-semantic-source-index-get
          (& shared-doc.semantic.index)
          definition-index)]
      [canonical-key : String
        (sem.compiler-semantic-source-index-record-canonical-key
          (& shared-doc.semantic.index)
          (& definition))]
      [cold-query : lsp.LspWorkspaceSemanticQuery
        (lsp.lsp-workspace-semantic-query (& cold-state) roots canonical-key)]
      [cold-records : i64
        (lsp-workspace-semantic-test-retained-records (& cold-state))]
      [cold-owners : i64
        (lsp-workspace-semantic-test-retained-owners (& cold-state))]
      [cold-source-checks : i64 cold-state.semantic-cache.source-checks]
      [cold-cache-len : i64 cold-state.semantic-cache.len]
      [warm-state : lvf.LspServerState
        (lsp.lsp-server-state-refresh-semantic-cache-ref cold-state (& roots))]
      [warm-query : lsp.LspWorkspaceSemanticQuery
        (lsp.lsp-workspace-semantic-query (& warm-state) roots canonical-key)]
      [warm-records : i64
        (lsp-workspace-semantic-test-retained-records (& warm-state))]
      [warm-owners : i64
        (lsp-workspace-semantic-test-retained-owners (& warm-state))]
      [warm-source-checks : i64 warm-state.semantic-cache.source-checks]
      [invalidated-state : lvf.LspServerState
        (lsp-workspace-semantic-smoke-invalidate-state
          warm-state
          (& shared-path))]
      [affected-only : bool (= invalidated-state.semantic-cache.len 1)]
      [final-state : lvf.LspServerState
        (lsp.lsp-server-state-refresh-semantic-cache-ref
          invalidated-state
          (& roots))]
      [ok : bool
        (and
          (>= definition-index 0)
          (> (string.string-length canonical-key) 0)
          (= cold-source-checks 2)
          (= cold-cache-len 2)
          (= cold-owners 4)
          (> cold-records 0)
          (lsp-workspace-semantic-smoke-query-complete? (& cold-query))
          (= cold-query.len 3)
          (lsp-workspace-semantic-smoke-fact-at?
            (& cold-query)
            shared-path
            Definition)
          (lsp-workspace-semantic-smoke-fact-at? (& cold-query) open-path Use)
          (lsp-workspace-semantic-smoke-fact-at? (& cold-query) closed-path Use)
          (not
            (lsp-workspace-semantic-smoke-fact-at?
              (& cold-query)
              noise-path
              Definition))
          (= warm-source-checks 0)
          (= warm-owners 4)
          (= warm-records cold-records)
          (lsp-workspace-semantic-smoke-query-complete? (& warm-query))
          (= warm-query.len cold-query.len)
          affected-only
          (= final-state.semantic-cache.source-checks 1)
          (= final-state.semantic-cache.len 2)
          (= (lsp-workspace-semantic-test-retained-owners (& final-state)) 4))]
      (lsp.lsp-server-state-destroy! final-state)
      (and
        ok
        (=
          owners-before
          (sem_tests.compiler-semantic-source-index-live-owner-count))))))

(cfg
  test
  (define (lsp-workspace-semantic-cache-smoke-ok?) : bool
    (let
      [shared-path : String "src/tests/semantic/lsp_cache/shared.tl"]
      [open-path : String "src/tests/lsp_semantic_cache_open_consumer.tl"]
      [closed-path : String "src/tests/lsp_semantic_cache_closed_consumer.tl"]
      [noise-path : String "src/tests/semantic/lsp_cache/noise.tl"]
      [shared-text : String (lsp.lsp-read-file-text-or (& shared-path) "")]
      [open-text : String (lsp.lsp-read-file-text-or (& open-path) "")]
      [closed-text : String (lsp.lsp-read-file-text-or (& closed-path) "")]
      [noise-text : String (lsp.lsp-read-file-text-or (& noise-path) "")]
      [owners-before : i64
        (sem_tests.compiler-semantic-source-index-live-owner-count)]
      (match (sem_tests.compiler-check-source-index-with-roots-and-cfg
        (string.copy (& shared-path))
        (string.copy (& shared-text))
        (lsp_svec.new)
        (lsp_tests.lsp-test-default-cfgs))
        [(Ok _ shared-index)
          (match (sem_tests.compiler-check-source-index-with-roots-and-cfg
            (string.copy (& open-path))
            (string.copy (& open-text))
            (lsp_svec.new)
            (lsp_tests.lsp-test-default-cfgs))
            [(Ok _ open-index)
              (lsp-workspace-semantic-cache-smoke-with-open
                owners-before
                shared-path
                shared-text
                open-path
                open-text
                closed-path
                closed-text
                noise-path
                noise-text
                shared-index
                open-index)]
            [(Partial _ partial)
              (sem.compiler-semantic-source-index-release! (&mut partial))
              (sem.compiler-semantic-source-index-release! (&mut shared-index))
              false]
            [(Err _)
              (sem.compiler-semantic-source-index-release! (&mut shared-index))
              false])]
        [(Partial _ partial)
          (sem.compiler-semantic-source-index-release! (&mut partial))
          false]
        [(Err _) false]))))

(cfg
  test
  (define (lsp-workspace-semantic-cache-incomplete-smoke-ok?) : bool
    (let
      [path : String "src/tests/semantic/lsp_cache/invalid.tl"]
      [text : String (lsp.lsp-read-file-text-or (& path) "")]
      [roots : lsp_svec.Vec (lsp_svec.new)]
      [owners-before : i64
        (sem_tests.compiler-semantic-source-index-live-owner-count)]
      [state : lvf.LspServerState
        (lsp-workspace-semantic-smoke-add-source-state
          (lsp.lsp-server-state-new)
          path
          text
          false)]
      [cold-state : lvf.LspServerState
        (lsp.lsp-server-state-refresh-semantic-cache-ref state (& roots))]
      [query : lsp.LspWorkspaceSemanticQuery
        (lsp.lsp-workspace-semantic-query
          (& cold-state)
          roots
          "missing-canonical-key")]
      [cold-owners : i64
        (lsp-workspace-semantic-test-retained-owners (& cold-state))]
      [cold-records : i64
        (lsp-workspace-semantic-test-retained-records (& cold-state))]
      [cold-source-checks : i64 cold-state.semantic-cache.source-checks]
      [cold-cache-len : i64 cold-state.semantic-cache.len]
      [final-state : lvf.LspServerState
        (lsp.lsp-server-state-refresh-semantic-cache-ref cold-state (& roots))]
      [ok : bool
        (and
          (= cold-source-checks 1)
          (= cold-cache-len 1)
          (lsp-workspace-semantic-smoke-query-incomplete? (& query))
          (= query.len 0)
          (= final-state.semantic-cache.source-checks 0)
          (= final-state.semantic-cache.len 1)
          (=
            (lsp-workspace-semantic-test-retained-owners (& final-state))
            cold-owners)
          (=
            (lsp-workspace-semantic-test-retained-records (& final-state))
            cold-records))]
      (lsp.lsp-server-state-destroy! final-state)
      (and
        ok
        (=
          owners-before
          (sem_tests.compiler-semantic-source-index-live-owner-count))))))

(cfg
  test
  (define (lsp-workspace-semantic-cache-overlay-smoke-with-index
    [owners-before : i64]
    [shared-path : String]
    [shared-text : String]
    [closed-path : String]
    [closed-text : String]
    [shared-index : sem.CompilerSemanticSourceIndex]) : bool
    (let
      [shared-uri : String (lsp.lsp-path-to-file-uri (& shared-path))]
      [docs : lsp_document_vec.Vec
        (lsp_tests.lsp-semantic-smoke-install
          (lsp_document_vec.new)
          (& shared-uri)
          (& shared-path)
          (& shared-text)
          7
          shared-index)]
      [empty-state : lvf.LspServerState (lsp.lsp-server-state-new)]
      [document-state : lvf.LspServerState
        (match (lsp.lsp-server-state-copy-document-result
          empty-state
          (Continue docs)
          false)
          [(Continue next) next]
          [(Exit next) next])]
      [overlay-state : lvf.LspServerState
        (lsp-workspace-semantic-smoke-add-source-state
          document-state
          (& shared-path)
          (& shared-text)
          true)]
      [workspace-state : lvf.LspServerState
        (lsp-workspace-semantic-smoke-add-source-state
          overlay-state
          (& closed-path)
          (& closed-text)
          false)]
      [roots : lsp_svec.Vec (lsp_svec.new)]
      [cold-state : lvf.LspServerState
        (lsp.lsp-server-state-refresh-semantic-cache-ref
          workspace-state
          (& roots))]
      [doc-view : (& cold-state (Slice lvf.LspDocument))
        (lsp_document_vec.view (& cold-state.documents))]
      [doc : (& cold-state lvf.LspDocument) (& (array-ref doc-view 0))]
      [definition-index : i64
        (sem_tests.compiler-semantic-source-index-find-definition
          (& doc.semantic.index)
          shared-path
          "target-value")]
      [definition : sem.CompilerSemanticRecord
        (sem.compiler-semantic-source-index-get
          (& doc.semantic.index)
          definition-index)]
      [canonical-key : String
        (sem.compiler-semantic-source-index-record-canonical-key
          (& doc.semantic.index)
          (& definition))]
      [query : lsp.LspWorkspaceSemanticQuery
        (lsp.lsp-workspace-semantic-query (& cold-state) roots canonical-key)]
      [negative : bool
        (if (= cold-state.semantic-cache.len 1)
          (not
            (>
              (array-ref cold-state.semantic-cache.slots 0).index.owner-arena
              0))
          false)]
      [cold-owners : i64
        (lsp-workspace-semantic-test-retained-owners (& cold-state))]
      [cold-source-checks : i64 cold-state.semantic-cache.source-checks]
      [cold-cache-len : i64 cold-state.semantic-cache.len]
      [final-state : lvf.LspServerState
        (lsp.lsp-server-state-refresh-semantic-cache-ref cold-state (& roots))]
      [ok : bool
        (and
          (>= definition-index 0)
          (= cold-source-checks 1)
          (= cold-cache-len 1)
          (= cold-owners 1)
          negative
          (lsp-workspace-semantic-smoke-query-incomplete? (& query))
          (= query.len 1)
          (lsp-workspace-semantic-smoke-fact-at?
            (& query)
            shared-path
            Definition)
          (not
            (lsp-workspace-semantic-smoke-fact-at? (& query) closed-path Use))
          (= final-state.semantic-cache.source-checks 0)
          (= final-state.semantic-cache.len 1)
          (= (lsp-workspace-semantic-test-retained-owners (& final-state)) 1))]
      (lsp.lsp-server-state-destroy! final-state)
      (and
        ok
        (=
          owners-before
          (sem_tests.compiler-semantic-source-index-live-owner-count))))))

(cfg
  test
  (define (lsp-workspace-semantic-cache-overlay-smoke-ok?) : bool
    (let
      [shared-path : String "src/tests/semantic/lsp_cache/shared.tl"]
      [closed-path : String "src/tests/lsp_semantic_cache_closed_consumer.tl"]
      [shared-text : String
        "(module semantic.lsp_cache.shared)\n;; Unsaved authoritative overlay.\n(define target-value : i64 41)\n"]
      [closed-text : String (lsp.lsp-read-file-text-or (& closed-path) "")]
      [owners-before : i64
        (sem_tests.compiler-semantic-source-index-live-owner-count)]
      (match (sem_tests.compiler-check-source-index-with-roots-and-cfg
        (string.copy (& shared-path))
        (string.copy (& shared-text))
        (lsp_svec.new)
        (lsp_tests.lsp-test-default-cfgs))
        [(Ok _ shared-index)
          (lsp-workspace-semantic-cache-overlay-smoke-with-index
            owners-before
            shared-path
            shared-text
            closed-path
            closed-text
            shared-index)]
        [(Partial _ partial)
          (sem.compiler-semantic-source-index-release! (&mut partial))
          false]
        [(Err _) false]))))

(cfg
  test
  (define (lsp-workspace-semantic-cache-compaction-with-open
    [owners-before : i64]
    [shared-path : String]
    [shared-text : String]
    [open-path : String]
    [open-text : String]
    [closed-path : String]
    [closed-text : String]
    [noise-path : String]
    [noise-text : String]
    [shared-index : sem.CompilerSemanticSourceIndex]
    [open-index : sem.CompilerSemanticSourceIndex]) : bool
    (let
      [shared-uri : String (lsp.lsp-path-to-file-uri (& shared-path))]
      [open-uri : String (lsp.lsp-path-to-file-uri (& open-path))]
      [docs : lsp_document_vec.Vec
        (lsp_tests.lsp-semantic-smoke-install
          (lsp_tests.lsp-semantic-smoke-install
            (lsp_document_vec.new)
            (& shared-uri)
            (& shared-path)
            (& shared-text)
            1
            shared-index)
          (& open-uri)
          (& open-path)
          (& open-text)
          1
          open-index)]
      [empty-state : lvf.LspServerState (lsp.lsp-server-state-new)]
      [document-state : lvf.LspServerState
        (match (lsp.lsp-server-state-copy-document-result
          empty-state
          (Continue docs)
          false)
          [(Continue next) next]
          [(Exit next) next])]
      [workspace-state : lvf.LspServerState
        (lsp-workspace-semantic-smoke-workspace-state
          document-state
          (& shared-path)
          (& shared-text)
          (& open-path)
          (& open-text)
          (& closed-path)
          (& closed-text)
          (& noise-path)
          (& noise-text))]
      [roots : lsp_svec.Vec (lsp_svec.new)]
      [cold-state : lvf.LspServerState
        (lsp.lsp-server-state-refresh-semantic-cache-ref
          workspace-state
          (& roots))]
      [rows-after-cold : i64 (reader.sp-node-pool-len)]
      [shared-doc-index : i64
        (lsp.lsp-documents-find-index (& cold-state.documents) (& shared-uri))]
      [shared-doc-view : (& cold-state (Slice lvf.LspDocument))
        (lsp_document_vec.view (& cold-state.documents))]
      [shared-doc : (& cold-state lvf.LspDocument)
        (& (array-ref shared-doc-view shared-doc-index))]
      [definition-index : i64
        (sem_tests.compiler-semantic-source-index-find-definition
          (& shared-doc.semantic.index)
          shared-path
          "target-value")]
      [definition : sem.CompilerSemanticRecord
        (sem.compiler-semantic-source-index-get
          (& shared-doc.semantic.index)
          definition-index)]
      [canonical-key : String
        (sem.compiler-semantic-source-index-record-canonical-key
          (& shared-doc.semantic.index)
          (& definition))]
      [invalidated-state : lvf.LspServerState
        (lsp-workspace-semantic-smoke-invalidate-state
          cold-state
          (& closed-path))]
      [admitted-state : lvf.LspServerState
        (lsp.lsp-server-state-refresh-semantic-cache-ref
          invalidated-state
          (& roots))]
      [admitted-checks : i64 admitted-state.semantic-cache.source-checks]
      [rows-after-admit : i64 (reader.sp-node-pool-len)]
      [reinvalidated-state : lvf.LspServerState
        (lsp-workspace-semantic-smoke-invalidate-state
          admitted-state
          (& closed-path))]
      [rechecked-state : lvf.LspServerState
        (lsp.lsp-server-state-refresh-semantic-cache-ref
          reinvalidated-state
          (& roots))]
      [rows-after-recheck : i64 (reader.sp-node-pool-len)]
      [rechecked-query : lsp.LspWorkspaceSemanticQuery
        (lsp.lsp-workspace-semantic-query
          (& rechecked-state)
          roots
          canonical-key)]
      [rechecked-checks : i64 rechecked-state.semantic-cache.source-checks]
      [rechecked-owners : i64
        (lsp-workspace-semantic-test-retained-owners (& rechecked-state))]
      [warm-state : lvf.LspServerState
        (lsp.lsp-server-state-refresh-semantic-cache-ref
          rechecked-state
          (& roots))]
      [rows-after-warm : i64 (reader.sp-node-pool-len)]
      [warm-query : lsp.LspWorkspaceSemanticQuery
        (lsp.lsp-workspace-semantic-query (& warm-state) roots canonical-key)]
      (unless (>= definition-index 0) (io.panic "compaction: missing def"))
      (unless
        (>= rows-after-admit rows-after-cold)
        (io.panic "compaction: reader rows dropped across admission"))
      (unless (= admitted-checks 1) (io.panic "compaction: admit count"))
      (unless (= rechecked-checks 1) (io.panic "compaction: recheck count"))
      (unless
        (= rows-after-recheck rows-after-admit)
        (io.panic
          (string.concat3-borrowed
            "compaction: reader rows grew from "
            (string.int->string rows-after-admit)
            (string.concat3-borrowed
              " to "
              (string.int->string rows-after-recheck)
              ""))))
      (unless (= rechecked-owners 4) (io.panic "compaction: recheck owners"))
      (unless
        (and
          (lsp-workspace-semantic-smoke-query-complete? (& rechecked-query))
          (= rechecked-query.len 3)
          (lsp-workspace-semantic-smoke-fact-at?
            (& rechecked-query)
            shared-path
            Definition)
          (lsp-workspace-semantic-smoke-fact-at?
            (& rechecked-query)
            open-path
            Use)
          (lsp-workspace-semantic-smoke-fact-at?
            (& rechecked-query)
            closed-path
            Use))
        (io.panic "compaction: rechecked query mismatch"))
      (unless
        (= warm-state.semantic-cache.source-checks 0)
        (io.panic "compaction: warm rechecked"))
      (unless
        (= rows-after-warm rows-after-admit)
        (io.panic "compaction: warm reader rows changed"))
      (unless
        (and
          (= (lsp-workspace-semantic-test-retained-owners (& warm-state)) 4)
          (lsp-workspace-semantic-smoke-query-complete? (& warm-query))
          (= warm-query.len 3))
        (io.panic "compaction: warm query mismatch"))
      (lsp.lsp-server-state-destroy! warm-state)
      (lsp.lsp-frame-fresh-session-reset!)
      (unless
        (=
          owners-before
          (sem_tests.compiler-semantic-source-index-live-owner-count))
        (io.panic "compaction: leaked semantic index owners"))
      true)))

(cfg
  test
  (define (lsp-workspace-semantic-cache-compaction-ok?) : bool
    (compiler_load.compiler-load-session-cache-disable-for-test!)
    (lsp.lsp-frame-session-cache-enable!)
    (let
      [shared-path : String "src/tests/semantic/lsp_cache/shared.tl"]
      [open-path : String "src/tests/lsp_semantic_cache_open_consumer.tl"]
      [closed-path : String "src/tests/lsp_semantic_cache_closed_consumer.tl"]
      [noise-path : String "src/tests/semantic/lsp_cache/noise.tl"]
      [shared-text : String (lsp.lsp-read-file-text-or (& shared-path) "")]
      [open-text : String (lsp.lsp-read-file-text-or (& open-path) "")]
      [closed-text : String (lsp.lsp-read-file-text-or (& closed-path) "")]
      [noise-text : String (lsp.lsp-read-file-text-or (& noise-path) "")]
      [owners-before : i64
        (sem_tests.compiler-semantic-source-index-live-owner-count)]
      (match (sem_tests.compiler-check-source-index-with-roots-and-cfg
        (string.copy (& shared-path))
        (string.copy (& shared-text))
        (lsp_svec.new)
        (lsp_tests.lsp-test-default-cfgs))
        [(Ok _ shared-index)
          (match (sem_tests.compiler-check-source-index-with-roots-and-cfg
            (string.copy (& open-path))
            (string.copy (& open-text))
            (lsp_svec.new)
            (lsp_tests.lsp-test-default-cfgs))
            [(Ok _ open-index)
              (lsp-workspace-semantic-cache-compaction-with-open
                owners-before
                shared-path
                shared-text
                open-path
                open-text
                closed-path
                closed-text
                noise-path
                noise-text
                shared-index
                open-index)]
            [(Partial _ partial)
              (sem.compiler-semantic-source-index-release! (&mut partial))
              (sem.compiler-semantic-source-index-release! (&mut shared-index))
              (lsp.lsp-frame-fresh-session-reset!)
              false]
            [(Err _)
              (sem.compiler-semantic-source-index-release! (&mut shared-index))
              (lsp.lsp-frame-fresh-session-reset!)
              false])]
        [(Partial _ partial)
          (sem.compiler-semantic-source-index-release! (&mut partial))
          (lsp.lsp-frame-fresh-session-reset!)
          false]
        [(Err _)
          (lsp.lsp-frame-fresh-session-reset!)
          false]))))

(test
  lsp-workspace-semantic-cache
  (unless
    (lsp-workspace-semantic-cache-smoke-ok?)
    (io.panic "lsp-workspace-semantic-cache failed")))

(test
  lsp-workspace-semantic-cache-incomplete
  (unless
    (lsp-workspace-semantic-cache-incomplete-smoke-ok?)
    (io.panic "lsp-workspace-semantic-cache-incomplete failed")))

(test
  lsp-workspace-semantic-cache-overlay
  (unless
    (lsp-workspace-semantic-cache-overlay-smoke-ok?)
    (io.panic "lsp-workspace-semantic-cache-overlay failed")))

(cfg
  test
  (define (lsp-workspace-semantic-cache-absent-and-unreadable-ok?) : bool
    (compiler_load.compiler-load-session-cache-disable-for-test!)
    (lsp.lsp-frame-session-cache-enable!)
    (let
      [root : String "target/lsp_sem_cache_absent_unreadable"]
      [main-path : String (string.concat (string.copy (& root)) "/main.tl")]
      [lib-path : String (string.concat (string.copy (& root)) "/lib.tl")]
      [helper-path : String (string.concat (string.copy (& root)) "/helper.tl")]
      [main-src : String "(import lib.*)\n(define (main) : i64 (bar))\n"]
      [lib-src : String "(module lib)\n(define (bar) : i64 42)\n"]
      [helper-src : String "(module helper)\n(define (id) : i64 99)\n"]
      [owners-before : i64
        (sem_tests.compiler-semantic-source-index-live-owner-count)]
      [_mkdir (fs.try-mkdir-if-missing (& root))]
      [_rm-dir (fs.try-remove-dir-if-exists (& helper-path))]
      [_w1
        (io.try-write-file (& main-path) (byte_buf.str-as-bytes (& main-src)))]
      [_w2 (io.try-write-file (& lib-path) (byte_buf.str-as-bytes (& lib-src)))]
      [_w3
        (io.try-write-file
          (& helper-path)
          (byte_buf.str-as-bytes (& helper-src)))]
      (let
        [root-abs : String (lsp.lsp-normalized-absolute-path (& root))]
        [root-uri : String (lsp.lsp-resolved-path-to-file-uri (& root-abs))]
        [main-abs : String (lsp.lsp-normalized-absolute-path (& main-path))]
        [main-uri : String (lsp.lsp-resolved-path-to-file-uri (& main-abs))]
        [lib-abs : String (lsp.lsp-normalized-absolute-path (& lib-path))]
        [helper-abs : String (lsp.lsp-normalized-absolute-path (& helper-path))]
        [helper-uri : String (lsp.lsp-resolved-path-to-file-uri (& helper-abs))]
        [roots : lsp_svec.Vec (lsp_svec.new)]
        [initial-state : lvf.LspServerState
          (lsp_tests.lsp-freshness-test-init-state (& root-uri))]
        (match (sem_tests.compiler-check-source-index-with-roots-and-cfg
          (string.copy (& main-abs))
          (string.copy (& main-src))
          (lsp_svec.new)
          (lsp_tests.lsp-test-default-cfgs))
          [(Ok _ main-index)
            (let
              [open-state : lvf.LspServerState
                (let
                  [previous : i64 (arena.tl_arena_current)]
                  [owner : i64 (arena.tl_arena_make)]
                  [_install : unit
                    (unsafe
                      (arena.tl_arena_set owner))]
                  [draft : lvf.LspServerState
                    (lsp.lsp-server-state-copy-in-current (& initial-state))]
                  (lsp.lsp-documents-set-versioned!
                    (&mut draft.documents)
                    (string.copy (& main-uri))
                    (string.copy (& main-abs))
                    (string.copy (& main-src))
                    1
                    (lsp.lsp-diagnostic-uris-empty))
                  (lsp.lsp-document-install-semantic-index!
                    (&mut (array-ref draft.documents.slots 0))
                    1
                    main-index)
                  (lsp.lsp-workspace-index-refresh-path!
                    (&mut draft.workspace)
                    (& draft.documents)
                    (& main-abs)
                    false)
                  (lsp.lsp-server-state-finish-swap
                    (& initial-state)
                    draft
                    owner
                    previous))]
              [warm-state : lvf.LspServerState
                (lsp.lsp-server-state-refresh-semantic-cache-ref
                  (& open-state)
                  (& roots))]
              [doc-view : (& warm-state (Slice lvf.LspDocument))
                (lsp_document_vec.view (& warm-state.documents))]
              [doc : (& warm-state lvf.LspDocument) (& (array-ref doc-view 0))]
              [def-index : i64
                (sem_tests.compiler-semantic-source-index-find-definition
                  (& doc.semantic.index)
                  lib-abs
                  "bar")]
              [def-record : sem.CompilerSemanticRecord
                (sem.compiler-semantic-source-index-get
                  (& doc.semantic.index)
                  def-index)]
              [canonical-key : String
                (sem.compiler-semantic-source-index-record-canonical-key
                  (& doc.semantic.index)
                  (& def-record))]
              ;; 1. Silent deletion of helper.tl retires the row and stays complete.
              [_del (fs.try-remove-file (& helper-path))]
              [status-after-del : lsp.LspWorkspaceSemanticCacheStatus
                (lsp.lsp-workspace-semantic-cache-status
                  (& warm-state)
                  (& roots))]
              [after-del : lvf.LspServerState
                (lsp.lsp-server-state-refresh-semantic-cache-ref
                  (& warm-state)
                  (& roots))]
              [query-after-del : lsp.LspWorkspaceSemanticQuery
                (lsp.lsp-workspace-semantic-query
                  (& after-del)
                  (& roots)
                  (& canonical-key))]
              [status-still-del : lsp.LspWorkspaceSemanticCacheStatus
                (lsp.lsp-workspace-semantic-cache-status
                  (& after-del)
                  (& roots))]
              [helper-idx-del : i64
                (lsp.lsp-workspace-sources-find-uri
                  (& after-del.workspace.sources)
                  (& helper-uri))]
              [retired-ok? : bool
                (and
                  (>= helper-idx-del 0)
                  (let
                    [row : lvf.LspWorkspaceSource
                      (lsp.lsp-workspace-sources-get
                        (& after-del.workspace.sources)
                        helper-idx-del)]
                    (and row.absent (= (lsp_decl_vec.len (& row.decls)) 0))))]
              ;; 2. Silent return rebuilds helper.tl cleanly.
              [_ret
                (io.try-write-file
                  (& helper-path)
                  (byte_buf.str-as-bytes (& helper-src)))]
              [status-after-ret : lsp.LspWorkspaceSemanticCacheStatus
                (lsp.lsp-workspace-semantic-cache-status
                  (& after-del)
                  (& roots))]
              [after-ret : lvf.LspServerState
                (lsp.lsp-server-state-refresh-semantic-cache-ref
                  (& after-del)
                  (& roots))]
              [query-after-ret : lsp.LspWorkspaceSemanticQuery
                (lsp.lsp-workspace-semantic-query
                  (& after-ret)
                  (& roots)
                  (& canonical-key))]
              [helper-idx-ret : i64
                (lsp.lsp-workspace-sources-find-uri
                  (& after-ret.workspace.sources)
                  (& helper-uri))]
              [rebuilt-ok? : bool
                (and
                  (>= helper-idx-ret 0)
                  (let
                    [row : lvf.LspWorkspaceSource
                      (lsp.lsp-workspace-sources-get
                        (& after-ret.workspace.sources)
                        helper-idx-ret)]
                    (and
                      (not row.absent)
                      (> (lsp_decl_vec.len (& row.decls)) 0))))]
              ;; 3. Present-unreadable (directory replacing helper.tl) reports
              ;; LspWorkspaceCacheIncomplete / completeness 2 rather than
              ;; silently dropping.
              [_del2 (fs.try-remove-file (& helper-path))]
              [_mkunr (fs.try-mkdir-if-missing (& helper-path))]
              [after-unr : lvf.LspServerState
                (lsp.lsp-server-state-refresh-semantic-cache-ref
                  (& after-ret)
                  (& roots))]
              [query-after-unr : lsp.LspWorkspaceSemanticQuery
                (lsp.lsp-workspace-semantic-query-run
                  (& after-unr)
                  (& roots)
                  (& canonical-key)
                  false)]
              [status-unr : lsp.LspWorkspaceSemanticCacheStatus
                (lsp.lsp-workspace-semantic-cache-status
                  (& after-unr)
                  (& roots))]
              [query-unr-verify : lsp.LspWorkspaceSemanticQuery
                (lsp.lsp-workspace-semantic-query
                  (& after-unr)
                  (& roots)
                  (& canonical-key))]
              ;; 4. Removing directory restores confirmed-absent completeness.
              [_rmdir2 (fs.try-remove-dir-if-exists (& helper-path))]
              [status-recovered : lsp.LspWorkspaceSemanticCacheStatus
                (lsp.lsp-workspace-semantic-cache-status
                  (& after-unr)
                  (& roots))]
              [after-rec : lvf.LspServerState
                (lsp.lsp-server-state-refresh-semantic-cache-ref
                  (& after-unr)
                  (& roots))]
              [query-rec : lsp.LspWorkspaceSemanticQuery
                (lsp.lsp-workspace-semantic-query
                  (& after-rec)
                  (& roots)
                  (& canonical-key))]
              [ok : bool
                (and
                  (>= def-index 0)
                  (match status-after-del
                    [(LspWorkspaceCacheRefreshable) true]
                    [_ false])
                  (= query-after-del.completeness 0)
                  (match status-still-del
                    [(LspWorkspaceCacheFresh) true]
                    [_ false])
                  retired-ok?
                  (match status-after-ret
                    [(LspWorkspaceCacheRefreshable) true]
                    [_ false])
                  (= query-after-ret.completeness 0)
                  rebuilt-ok?
                  (= query-after-unr.completeness 2)
                  (match status-unr
                    [(LspWorkspaceCacheIncomplete) true]
                    [_ false])
                  (= query-unr-verify.completeness 2)
                  (match status-recovered
                    [(LspWorkspaceCacheRefreshable) true]
                    [_ false])
                  (= query-rec.completeness 0))]
              (lsp.lsp-server-state-destroy! after-rec)
              (lsp.lsp-frame-fresh-session-reset!)
              (and
                ok
                (=
                  owners-before
                  (sem_tests.compiler-semantic-source-index-live-owner-count))))]
          [(Partial _ partial)
            (sem.compiler-semantic-source-index-release! (&mut partial))
            (lsp.lsp-server-state-destroy! initial-state)
            (lsp.lsp-frame-fresh-session-reset!)
            false]
          [(Err _)
            (lsp.lsp-server-state-destroy! initial-state)
            (lsp.lsp-frame-fresh-session-reset!)
            false])))))

(test
  lsp-workspace-semantic-cache-compaction
  (unless
    (lsp-workspace-semantic-cache-compaction-ok?)
    (io.panic "lsp-workspace-semantic-cache-compaction failed")))

(test
  lsp-workspace-semantic-cache-absent-and-unreadable
  (unless
    (lsp-workspace-semantic-cache-absent-and-unreadable-ok?)
    (io.panic "lsp-workspace-semantic-cache-absent-and-unreadable failed")))