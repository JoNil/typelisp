;; Package builds reset the intern arena between inline-test phases, so a
;; parsed manifest must own every configured lint name.
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.vector)
(import compiler_intern as ci)
(import compiler_load as load)
(import lint_config_schema as schema)
(import (vector.vector schema.SpannedLintDeclaration core) as declarations)

(define (lint-name-is? [rows : (& declarations.Vec)] [expected : (& str)]) : bool
  (and
    (= (declarations.len rows) 1)
    (match (& (array-ref rows.slots 0).value)
      [(or (Rule name _) (Group name _)) (string.eq name expected)]
      [(Baseline _ _) false])))

(test
  manifest-lint-names-outlive-interns
  (match (load.compiler-load-parse-manifest-diagnostic
    "typelisp.pkg"
    "(package (name \"lib\") (version \"1\") (lint (rule redundant-begin deny)) (profile release (lint (group style warn))))")
    [(Err _) (io.panic "lint manifest did not parse")]
    [(Ok manifest)
      ;; Intern storage is reused by the generation that replaces it.
      (ci.intern-persistent-arena-reset!)
      (with-scratch
        (let
          [slots : (__tl_dyn-array i64) (__tl_make-array i64 1048576)]
          (for [index (iterator.range 0 (array-length slots))]
            (set! (array-ref slots index) 7666))))
      (let
        [copy : load.CompilerPkgManifest
          (load.clone-compiler-pkg-manifest (& manifest))]
        (unless
          (and
            (lint-name-is? (& copy.settings.project.lint) "redundant-begin")
            (lint-name-is? (& copy.settings.release.lint) "style"))
          (io.panic "lint names escaped intern storage")))]))