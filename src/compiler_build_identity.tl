;; Commit provenance and exact source-content identity have different jobs.
;; Both are named static arrays: the commit must never name a literal or enter
;; the compressed stdlib image, and the compile-profile gate replaces the tree
;; identity in a linked compiler, where a literal may share its bytes with
;; others. The tree identity keys TLCI/frontend admission, so different commits
;; of one tree execute the same compiler work.
;; Plain source-tool builds carry `unknown` and cannot trust frontend surfaces.
(import stdlib.comptime)
(import stdlib.string)

(cfg
  (any stage0-build-version compiler-build-identity)
  (include-str-comptime
    compiler-build-git-hash-input
    "../target/build-stage0/git-hash.txt"))

(cfg
  (any stage0-build-version compiler-build-identity)
  (include-str-comptime
    compiler-build-tree-hash-input
    "../target/build-stage0/tree-hash.txt"))

;; Expand to scalar literals so the existing static-array lowering emits one
;; fixed-size, symbol-named identity field with no content-derived labels.
(defmacro (compiler-build-hash-array [identity : Expr]) : Expr
  (let
    [text : String (comptime.expr-string-value identity)]
    [length : i64 (string.string-length text)]
    [bytes : comptime.ExprList (comptime.expr-list-empty)]
    (while (> length 40)
      (match (string.string-ref text (- length 1))
        ['\n' unit]
        ['\r' unit]
        [_
          (comptime.comptime-error
            "compiler identity must be a full Git object name")])
      (set! length (- length 1)))
    (if (!= length 40)
      (comptime.comptime-error
        "compiler identity must be a full Git object name")
      unit)
    (while (> length 0)
      (set! length (- length 1))
      (let
        [byte : char (string.string-ref text length)]
        (if (if (>= byte '0')
          (if (<= byte '9')
            true
            (if (>= byte 'a')
              (<= byte 'f')
              false))
          false)
          unit
          (comptime.comptime-error
            "compiler identity must be a full Git object name"))
        (set!
          bytes
          (comptime.expr-list-cons (comptime.expr-int (cast byte : i64)) bytes))))
    `(array ,@bytes)))

(cfg
  (any stage0-build-version compiler-build-identity)
  (define compiler-build-commit-bytes : (Array u8 40)
    (compiler-build-hash-array (compiler-build-git-hash-input))))
(cfg
  (any stage0-build-version compiler-build-identity)
  (define compiler-build-git-hash : String
    (unsafe
      (string-from-bytes
        (ptr-cast (__tl_array-data compiler-build-commit-bytes) : (Ptr u8))
        40))))
(cfg
  (not (any stage0-build-version compiler-build-identity))
  (define compiler-build-git-hash : String
    "unknown"))
(cfg
  (any stage0-build-version compiler-build-identity)
  (define compiler-build-tree-bytes : (Array u8 40)
    (compiler-build-hash-array (compiler-build-tree-hash-input))))

(cfg
  (any stage0-build-version compiler-build-identity)
  (define (compiler-build-producer-identity) : String
    (unsafe
      (string-from-bytes
        (ptr-cast (__tl_array-data compiler-build-tree-bytes) : (Ptr u8))
        40))))

(cfg
  (not (any stage0-build-version compiler-build-identity))
  (define (compiler-build-producer-identity) : String
    "unknown"))