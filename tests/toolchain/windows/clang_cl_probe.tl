;; Real-host four-mode CRT probe check against clang-cl.exe (#11254).
;; Usage: clang_cl_probe.tl -- <absolute clang-cl.exe> <absolute scratch dir>
(import toolchain_profile_probe as probe)
(import toolchain_profile_windows_discovery as windows)
(import toolchain_profile_windows_import_core as wi)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat)

(define (fail [message : (& str)]) : i64
  (io.print-error
    (& (str_cat.str-cat "clang-cl-probe: " (string.copy message) "\n")))
  1)

(define (main) : i64
  (when
    (< (io.arg-count) 3)
    (return (fail "usage: clang_cl_probe.tl -- <clang-cl.exe> <scratch dir>")))
  (let
    [compiler : String (io.arg 1)]
    [scratch : String (io.arg 2)]
    [modes : (Array bool 4) (array true true true true)]
    (match (windows.probe-crt
      (probe.setup-discovery-authority)
      (& compiler)
      (& scratch)
      (& modes))
      [(ErrEvidenceRows message) (fail (& message))]
      [(OkEvidenceRows rows _ probes output-bytes elapsed-ms)
        (when
          (!= (array-length (& rows)) 4)
          (return (fail "expected 4 CRT probe evidence rows")))
        (when (!= probes 4) (return (fail "expected probe count 4")))
        (for [i (iterator.range 0 4)]
          (let
            [row (& (array-ref rows i))]
            (when
              (= (array-length (& row.default-libs)) 0)
              (return
                (fail
                  (&
                    (str_cat.str-cat
                      "missing /DEFAULTLIB evidence for mode "
                      (wi.mode-key i))))))))
        (io.println
          "ok clang-cl 4 modes (probes {} output-bytes {} elapsed-ms {})"
          probes
          output-bytes
          elapsed-ms)
        0])))