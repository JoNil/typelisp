## LSP framing, state, edit and validation results (#7462)

Mark 21 declarations in `src/lsp_frame_core.tl` and
`src/lsp_vector_families.tl`. Each carries a recoverable failure, the
authoritative next document/server state, a checked cache outcome or a
committed edit/validation result, so a discard can lose an error, a state
transition, the semantic owner or the arena that owns the retained roots.
`LspResolvedCompilerConfig`, marked earlier as a compiler-configuration error
carrier under #11227, remains marked and listed by the inventory.

| Family | Count | Declarations | Rationale |
| --- | ---: | --- | --- |
| Framing and transcript | 4 | `LspFrameRead`, `LspTranscriptResult`, `ResultLspTranscriptBatchEntry`, `LspLengthParse` | Preserve EOF/error/payload, captured stdout/stderr/status, manifest parse/CLI errors and Content-Length parse errors. |
| Conversion and configuration | 3 | `LspStringResult`, `LspUriPath`, `LspInitializeLanguageConfig` | Percent/form conversion, file-URI conversion and initialize target/cfg failures must reach the request or startup handler. |
| Authoritative state | 5 | `LspDocumentHandleResult`, `LspHandleResult`, `LspAnalyzeResult`, `lsp_vector_families.LspCheckCache`, `lsp_vector_families.LspServerState` | Preserve the Continue/Exit decision, installed document generation with its diagnostic URI set, check cache, semantic owner and arena-swapped root state. |
| Rename, edit, batch and validation | 9 | `LspRenameValidation`, `LspRenameModuleMoveLookup`, `LspEditResult`, `LspSaveResult`, `LspBatchOpResult`, `LspBatchRunResult`, `LspPathParam`, `LspPathLookup`, `LspValidationResult` | Errors and invalid edits must become the correct JSON-RPC failure and successful edits/saves/batches commit once. |

Exclusions remain unmarked:

- Lookup and query observations: `LspJsonText`, `LspJsonValue`,
  `LspJsonFieldRef`, `LspCodeActionDocument`, `LspDocumentLookup`,
  `LspSemanticDocumentLookup`, `LspDocumentDeclsLookup`,
  `LspRenameTargetLookup`, `LspRenameSourceLookup`, `LspCallContextLookup`,
  `LspCompletionContextLookup`, `LspOffsetLookup`, `LspImportTarget`,
  `LspSemanticSymbolQuery`, `LspSemanticSnapshotStatus` and the
  `lsp_vector_families` `LspWorkspaceDeclLookup` / `LspWorkspaceRootLookup`.
- Request-local output collections: `LspWorkspaceSymbolResults`,
  `LspCompletionResults`, `LspWorkspaceSemanticQuery` and
  `LspDocumentHighlightResults`.
- Data records, candidates, cursors, contexts and ordinary document/workspace
  collections such as `LspTranscriptBatchEntry`, `LspLineCol`, `LspDocument`
  and `LspWorkspaceIndex`.

Every existing consumer already matches, binds, returns or passes the value,
including the single-probe #7557 module-move path and the arena-owner/cache
lifecycle transitions, so no call site changes.

`lsp-must-use-inventory` and `lsp-must-use-production-zero-findings` in
[`src/lsp_frame_core_tests.tl`](../../../src/lsp_frame_core_tests.tl) parse
both modules, require a row for every marked declaration and enum with an
`Err` variant, reject marked exclusions or missing/duplicate entries, and run
the typed lint collector over both production files to require zero
`unused-must-use-value` findings. `tests/cli/lsp-must-use.cases` checks
discarded, returned, matched, local-binding and `_ack` uses plus unmarked
controls through source imports, including the imported
`lsp_vector_families.LspServerState` and `LspCheckCache`.
