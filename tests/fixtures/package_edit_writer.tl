;; Exercise the edit API without adding a public package mutation command.
(import compiler_load as load)
(import package_lock_core as edit)
(import package_lock_controls_core as controls)
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.string)

(define (package-edit-capture [manifest : String] [lock-path : String])
  (:cold) : edit.ResultPackageEditSnapshot
  (let
    [root : String (fs.dirname (& lock-path))]
    [candidate : String (edit.package-edit-guard-name (& root))]
    (unless
      (match (edit.package-edit-enrolled? (& root) (& candidate))
        [(OkIoBool present) present]
        [(ErrIoBool error) (return (Err (io.error-message error)))])
      (let
        [first : edit.ResultPackageEditSnapshot
          (edit.package-edit-read-pair
            (string.copy (& manifest))
            (string.copy (& lock-path)))]
        (unless
          (match (edit.package-edit-enrolled? (& root) (& candidate))
            [(OkIoBool present) present]
            [(ErrIoBool error) (return (Err (io.error-message error)))])
          (return first))))
    (let
      [guard (try (edit.package-lock-transaction-lock-path (& lock-path)))]
      [lock (try (edit.package-edit-acquire (& guard)))]
      [result : edit.ResultPackageEditSnapshot
        (match (edit.package-edit-recover (& guard) (& root) true)
          [(Err message) (Err message)]
          [(Ok _) (edit.package-edit-read-pair manifest lock-path)])]
      [_ (try (edit.package-edit-release lock))]
      result)))

(define (package-lock-transaction-read [path : String])
  (:cold) : edit.ResultPackageEditSnapshot
  (package-edit-capture
    (fs.path-join (& (fs.dirname (& path))) "typelisp.pkg")
    path))

;; Mutation clients validate the manifest in its compiler context. The lock
;; parser stays canonical. Only the fixed package documents may be journaled.
(define (package-edit-commit
  [controls : (& controls.PackageLockTestControls)]
  [old : (& edit.PackageEditSnapshot)]
  [manifest : String]
  [lock-source : String]
  [has-lock : bool]
  [validate-manifest : (-> String String edit.ResultPackageLockString)]
  [validate-lock : (-> String String edit.ResultPackageLockString)])
  (:cold) : edit.ResultPackageLockCommit
  (let
    [root : String (fs.dirname (& old.lock.path))]
    (unless
      (and
        old.manifest.existed
        (string.eq (fs.basename (& old.manifest.path)) "typelisp.pkg")
        (string.eq (fs.dirname (& old.manifest.path)) (& root))
        (string.eq
          (fs.basename (& old.lock.path))
          (edit.package-lock-file-name)))
      (return
        (Err "package edit requires the package manifest and its sibling lock")))
    (try
      (validate-manifest
        (string.copy (& old.manifest.path))
        (string.copy (& manifest))))
    (when
      has-lock
      (begin
        (try
          (validate-lock
            (string.copy (& old.lock.path))
            (string.copy (& lock-source))))
        unit))
    (let
      [desired : edit.PackageEditSnapshot
        (edit.PackageEditSnapshot
          (edit.PackageLockSnapshot
            (string.copy (& old.manifest.path))
            manifest
            true)
          (edit.PackageLockSnapshot
            (string.copy (& old.lock.path))
            lock-source
            has-lock))]
      (edit.package-edit-commit-validated
        controls
        old
        (& desired)
        (& (edit.PackageEditLockValidator.CallerLock validate-lock))))))

(define (main) : i64
  (let
    [lock : String (fs.path-join (& (io.arg 1)) "typelisp.lock")]
    [manifest : String (byte_buf.to-string (io.read-file (io.arg 2)))]
    [lock-input : String (io.arg 3)]
    [present : bool (not (string.eq (& lock-input) "-"))]
    [text : String
      (if present
        (byte_buf.to-string (io.read-file lock-input))
        "")]
    (match (package-lock-transaction-read lock)
      [(Err message)
        (io.print-error message)
        1]
      [(Ok snapshot)
        (match (package-edit-commit
          (& (controls.capture (& (fs.current-dir))))
          (& snapshot)
          manifest
          text
          present
          load.compiler-load-validate-package-edit
          edit.package-lock-validate-source)
          [(Err message)
            (io.print-error message)
            1]
          [(Ok _) 0])])))