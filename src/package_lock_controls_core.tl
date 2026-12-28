;; Host inputs for one package lock transaction.
(import stdlib.env)
(cfg package-lock-test-controls (import stdlib.fs))
(import stdlib.string)

(defstruct PackageLockTestControls
  (fault String)
  (pause String)
  (release-file env.EnvMaybeString))

(define (empty) : PackageLockTestControls
  (PackageLockTestControls "" "" EnvNoString))

(define (capture [_cwd : (& str)]) : PackageLockTestControls
  (cfg
    package-lock-test-controls
    (PackageLockTestControls
      (env.var-value "TYPELISP_PACKAGE_LOCK_TEST_FAULT")
      (env.var-value "TYPELISP_PACKAGE_LOCK_TEST_PAUSE")
      (match (env.get "TYPELISP_PACKAGE_LOCK_TEST_RELEASE_FILE")
        [(EnvNoString) EnvNoString]
        [(EnvSomeString path)
          (EnvSomeString
            (if (or (string.eq path "") (fs.path-absolute? (& path)))
              path
              (fs.path-normalize (& (fs.path-join _cwd (& path))))))]))
    (empty)))

(define (clone-controls [controls : (& PackageLockTestControls)]) : PackageLockTestControls
  (PackageLockTestControls
    (string.copy (& controls.fault))
    (string.copy (& controls.pause))
    (match (& controls.release-file)
      [(EnvNoString) EnvNoString]
      [(EnvSomeString path) (EnvSomeString (string.copy path))])))