;; What a macro body calls is resolved again for every edit, in storage the
;; language server reuses (#12877).
(import stdlib.arena)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.vector)
(import (vector.vector String) as lsp_svec)
(cfg test (import compiler_load))
(cfg test (import compiler_typecheck_core as tc))
(cfg test (import lsp_frame_core as lsp))
(cfg test (import lsp_frame_core_tests as frame))
(cfg test (import lsp_vector_families as lvf))

;; The stdlib's string.append (no import: one of the stdlib grows the syntax
;; pools by itself), the user's, and a user's bare one in a macro
;; that nothing calls.
(cfg
  test
  (define (edit-source [version : i64]) : String
    (cond
      [(= (% version 3) 0)
        "(define (append [_a : String] [_b : String]) : String \"user\")\n(defmacro (size) : i64 (expr-int (string-length (append \"a\" \"b\"))))\n(define (main) : i64 0)"]
      [(= (% version 3) 1)
        "(defmacro (size) : i64 (expr-int (string-length (string.append \"a\" \"b\"))))\n(define (main) : i64 (size))"]
      [else
        "(import user.string)\n(defmacro (size) : i64 (expr-int (string-length (string.append \"a\" \"b\"))))\n(define (main) : i64 (size))"])))

(test
  lsp-macro-helper-edits-keep-owners-and-verdicts
  (compiler_load.compiler-load-session-cache-disable-for-test!)
  (lsp.lsp-frame-session-cache-enable!)
  (let
    [transport : arena.Arena (arena.make)]
    [job : tc.TcJobState (tc.tc-job-state-new)]
    [state : lvf.LspServerState (lsp.lsp-server-state-new)]
    [roots : lsp_svec.Vec (lsp_svec.new)]
    [uri : String
      (lsp.lsp-resolved-path-to-file-uri "tests/safety/macro_helper/edits.tl")]
    [root : i64 (arena.tl_arena_current)]
    ;; The name table holds the current text's names: one floor for each source.
    [floor : (Array i64 24) (make-array i64 24)]
    (for [version (iterator.range 1 60)]
      (in-arena
        transport
        (frame.lsp-test-install-message
          (&
            (frame.lsp-test-document-event
              (if (= version 1)
                "textDocument/didOpen"
                "textDocument/didChange")
              uri
              (& (edit-source version))
              version))
          transport))
      (set! state (frame.lsp-test-next state (& roots) job))
      (let
        [refused? : bool
          (match (& (array-ref state.documents.slots 0).check-cache)
            [(LspCheckCacheOk) false]
            [(LspCheckCacheErr message)
              (string.contains message "function of module user.string")]
            [(LspCheckCacheInvalid) (io.panic "the edit was not checked")])]
        [now : (Array i64 8)
          (in-arena transport (frame.lsp-test-retained-owner-sizes root))]
        (unless
          (= refused? (= (% version 3) 2))
          (io.print-format "version {}\n" version)
          (io.panic "an edit kept the previous edit's string.append"))
        (for [i (iterator.range 0 (array-length now))]
          (let
            [slot : i64 (+ (* 8 (% version 3)) i)]
            (when
              (<= version 9)
              (set! (array-ref floor slot) (array-ref now i)))
            (unless
              (= (array-ref floor slot) (array-ref now i))
              (io.print-format
                "owner {} at version {}: {} -> {}\n"
                i
                version
                (array-ref floor slot)
                (array-ref now i))
              (io.panic "a macro edit leaked retained owner arena"))))))
    (lsp.lsp-server-state-destroy! state)
    (tc.tc-job-state-retire-owned-storage! job)
    (lsp.lsp-frame-memory-reset!)
    (arena.destroy-safe! transport)
    (lsp.lsp-frame-fresh-session-reset!)))