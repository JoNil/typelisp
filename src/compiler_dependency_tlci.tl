;; compiler_dependency_tlci.tl - Package TLCI discovery and admission.
;;
;; This module sits above compiler_load and package_source_core so the loader
;; session can own admitted catalogs without introducing an import cycle.
(import stdlib.iterator)
(import stdlib.arena)
(cfg test (import stdlib.byte_buf))
(import stdlib.crypto_sha256 as sha256)
(cfg (any test dependency-tlci-verification) (import stdlib.io))
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import compiler_load as load)
(import package_source_core as package_source)
(import tlci_core as tlci)
(cfg test (import stdlib.fs))
(cfg embedded-stdlib-tlci (import tlci_loader as loader))
(cfg
  embedded-stdlib-tlci
  (import compiler_embedded_stdlib_tlci as comptime_host))

(define (compiler-dependency-tlci-sha256 [bytes : (& (__tl_dyn-array u8))]) : (Array
    u8
    32)
  (let
    [st : sha256.Sha256State (sha256.new)]
    [n : i64 (array-length (deref bytes))]
    (when
      (> n 0)
      (unsafe
        (let
          [_ : sha256.Sha256UpdateResult
            (sha256.update-from-pointer!
              (&mut st)
              (ptr-cast (__tl_array-data (deref bytes)) : (Ptr u8))
              n)]
          unit)))
    (match (sha256.finalize! (&mut st))
      [(Sha256FinalizeOk digest) (sha256.digest-bytes (& digest))]
      [_ (make-array u8 32)])))

(define (compiler-dependency-tlci-own-text [text : (& str)]) : String
  (string.substring text 0 (string.string-length text)))

(cfg
  dependency-tlci-verification
  (define (compiler-dependency-tlci-verification-record!
    [state : (& state load.CompilerLoadSessionState)]
    [phase : String]
    [requests : i64]) : unit
    (if (not (load.compiler-load-session-state-verify-dependency-tlci? state))
      unit
      (let
        [observed : load.CompilerLoadDependencyCatalogObservation
          (load.compiler-load-dependency-catalog-observe state)]
        (io.print-error
          (str_cat.str-cat
            "dependency-tlci-verification|phase="
            phase
            "|requests="
            (string.int->string requests)
            "|entries="
            (string.int->string observed.entries)
            "|generation="
            (string.int->string observed.generation)
            "|unavailable="
            (string.int->string observed.unavailable)
            "|metadata="
            (string.int->string observed.metadata-only)
            "|code="
            (string.int->string observed.trusted-code)
            "|code-bytes="
            (string.int->string observed.code-bytes)
            "|fixup-bytes="
            (string.int->string observed.fixup-bytes)
            "|entry-bytes="
            (string.int->string observed.entry-bytes)
            "|import-bytes="
            (string.int->string observed.import-bytes)
            "|tli-active="
            (if observed.tli-active
              "1"
              "0")
            "|tli-package-bundles="
            (string.int->string observed.tli-package-bundles)
            "|tli-hydrated-package-bundles="
            (string.int->string observed.tli-hydrated-package-bundles)
            "|tli-hydrated-modules="
            (string.int->string observed.tli-hydrated-modules)
            "|tli-package-hits="
            (string.int->string observed.tli-package-hits)
            "|tli-force-source="
            (if observed.tli-force-source
              "1"
              "0")
            "\n"))))))

(define (compiler-dependency-tlci-verification-finish!
  [_state : (& _state load.CompilerLoadSessionState)]) : unit
  (cfg
    dependency-tlci-verification
    (compiler-dependency-tlci-verification-record! _state "finished" -1)
    unit))

(define (compiler-dependency-tlci-key
  [canonical-root : (& str)]
  [package-name : (& str)]
  [package-version : (& str)]
  [component-identity : (& str)]
  [source-digest : i64]
  [image-content-hash : i64]
  [host-platform : i64]
  [callback-abi-version : i64]
  [compiler-identity : (& str)]) : load.CompilerLoadDependencyCatalogKey
  (load.CompilerLoadDependencyCatalogKey
    (compiler-dependency-tlci-own-text canonical-root)
    (compiler-dependency-tlci-own-text package-name)
    (compiler-dependency-tlci-own-text package-version)
    (compiler-dependency-tlci-own-text component-identity)
    source-digest
    image-content-hash
    host-platform
    callback-abi-version
    (compiler-dependency-tlci-own-text compiler-identity)))

(define (compiler-dependency-tlci-record-unavailable!
  [state : (& load.CompilerLoadSessionState)]
  [key : load.CompilerLoadDependencyCatalogKey]
  [failure : load.CompilerLoadDependencyCatalogFailure]) : i64
  (load.compiler-load-dependency-catalog-record-owned!
    state
    (load.CompilerLoadDependencyCatalogEntry
      key
      None
      (tlci.tlci-spmd-callables-empty)
      (make-array u8 32)
      (Unavailable failure))))

(define (compiler-dependency-tlci-record-image!
  [state : (& load.CompilerLoadSessionState)]
  [key : load.CompilerLoadDependencyCatalogKey]
  [image : tlci.TlciImage]
  [catalog-sha256 : (Array u8 32)]
  [status : load.CompilerLoadDependencyCatalogStatus]) : i64
  (let
    [callables
      (load.compiler-load-copy-spmd-callables (& image.metadata.spmd-callables))]
    (load.compiler-load-dependency-catalog-record-owned!
      state
      (load.CompilerLoadDependencyCatalogEntry
        key
        (Some image)
        callables
        catalog-sha256
        status))))

(define (compiler-dependency-tlci-base-key
  [source-set : (& package_source.PackageSourceSet)]
  [component-identity : (& str)]
  [source-digest : i64]) : load.CompilerLoadDependencyCatalogKey
  (compiler-dependency-tlci-key
    (load.compiler-load-canonical-path (& source-set.manifest-dir))
    source-set.manifest.name
    source-set.manifest.version
    component-identity
    source-digest
    -1
    -1
    -1
    ""))

(define (compiler-dependency-tlci-image-key
  [source-set : (& package_source.PackageSourceSet)]
  [component-identity : (& str)]
  [source-digest : i64]
  [image-content-hash : i64]
  [image : (& tlci.TlciImage)]) : load.CompilerLoadDependencyCatalogKey
  (compiler-dependency-tlci-key
    (load.compiler-load-canonical-path (& source-set.manifest-dir))
    source-set.manifest.name
    source-set.manifest.version
    component-identity
    source-digest
    image-content-hash
    image.host-platform
    image.callback-abi-version
    image.compiler-build-hash))

(define (compiler-dependency-tlci-host-failure
  [image : tlci.TlciImage]
  [message : String]) : load.CompilerLoadDependencyCatalogFailure
  (let
    [host : i64 (tlci.tlci-build-host-platform)]
    (if (and
      (match (tlci.tlci-image-classify image)
        [(CodeBearing) true]
        [(MetadataOnly) false])
      (tlci.tlci-host-platform-supported? image.host-platform)
      (tlci.tlci-host-platform-supported? host)
      (not (= image.host-platform host)))
      (WrongPlatform image.host-platform host)
      (Unsupported (compiler-dependency-tlci-own-text message)))))

(define (compiler-dependency-tlci-map-status
  [_owner : i64]
  [_bytes : (__tl_dyn-array u8)]) : load.CompilerLoadDependencyCatalogStatus
  (cfg
    embedded-stdlib-tlci
    (match (comptime_host.compiler-comptime-host-load-from-bytes
      _owner
      (& _bytes)
      false)
      [(Ok loaded)
        (load.CompilerLoadDependencyCatalogStatus.TrustedCode loaded)]
      [(Err message)
        (load.CompilerLoadDependencyCatalogStatus.Unavailable
          (MappingFailure (compiler-dependency-tlci-own-text message)))])
    (load.CompilerLoadDependencyCatalogStatus.Unavailable
      (Unsupported
        "dependency native catalogs require embedded-stdlib-tlci host callbacks"))))

(define (compiler-dependency-tlci-source-digest
  [source-set : (& package_source.PackageSourceSet)]) : package_source.ResultPackageSourceDigestDiagnostic
  (package_source.package-source-files-digest
    (& source-set.manifest-path)
    (& source-set.manifest-dir)
    (& source-set.sources)))

(define (compiler-dependency-tlci-admit-parsed!
  [state : (& load.CompilerLoadSessionState)]
  [owner : i64]
  [source-set : (& source-set package_source.PackageSourceSet)]
  [component-identity : (& str)]
  [source-digest : i64]
  [bytes : (__tl_dyn-array u8)]
  [image : tlci.TlciImage]) : i64
  (let
    [key : load.CompilerLoadDependencyCatalogKey
      (compiler-dependency-tlci-image-key
        source-set
        component-identity
        source-digest
        (tlci.tlci-content-hash bytes)
        (& image))]
    [reused : i64
      (load.compiler-load-dependency-catalog-find-key-slot state (& key))]
    (if (>= reused 0)
      reused
      (let
        [metadata (& image.metadata)]
        (if (or
          (not (string.eq metadata.package-name source-set.manifest.name))
          (not (string.eq metadata.package-version source-set.manifest.version)))
          (compiler-dependency-tlci-record-unavailable!
            state
            key
            (PackageMismatch
              (compiler-dependency-tlci-own-text source-set.manifest.name)
              (compiler-dependency-tlci-own-text source-set.manifest.version)
              (compiler-dependency-tlci-own-text metadata.package-name)
              (compiler-dependency-tlci-own-text metadata.package-version)))
          (match (tlci.tlci-package-source-binding-admit
            (& image.rodata)
            source-digest)
            [(Match _)
              (let
                [code?
                  (match (tlci.tlci-image-admit-host
                    (& image)
                    (tlci.tlci-build-host-platform))
                    [(MetadataOnly) false]
                    [(CodeBearing) true]
                    [(Rejected message)
                      (return
                        (compiler-dependency-tlci-record-unavailable!
                          state
                          key
                          (compiler-dependency-tlci-host-failure image message)))])]
                [digest (compiler-dependency-tlci-sha256 (& bytes))]
                (compiler-dependency-tlci-record-image!
                  state
                  key
                  image
                  digest
                  (if code?
                    (compiler-dependency-tlci-map-status owner bytes)
                    TrustedMetadataOnly)))]
            [(Mismatch expected actual)
              (compiler-dependency-tlci-record-unavailable!
                state
                key
                (StaleSource expected actual))]
            [(MissingOrLegacy)
              (compiler-dependency-tlci-record-unavailable!
                state
                key
                (Unsupported
                  "dependency tlci has no current package-source binding"))]
            [(UnsupportedSchema schema)
              (compiler-dependency-tlci-record-unavailable!
                state
                key
                (Unsupported
                  (str_cat.str-cat
                    "dependency tlci uses unsupported package-source binding schema "
                    (string.int->string schema))))]
            [(Malformed message)
              (compiler-dependency-tlci-record-unavailable!
                state
                key
                (Malformed (compiler-dependency-tlci-own-text message)))]))))))

(define (compiler-dependency-tlci-prepare-selected!
  [state : (& load.CompilerLoadSessionState)]
  [source-set : (& package_source.PackageSourceSet)]
  [component-identity : (& str)]
  [selected : (& (__tl_dyn-array u8))]) : i64
  (let
    [owner (load.compiler-load-dependency-catalog-owner-arena-ensure! state)]
    (in-arena
      (unsafe
        (arena.from-raw-handle owner))
      (let
        [source
          (match (compiler-dependency-tlci-source-digest source-set)
            [(Ok digest) digest]
            [(Err failure)
              (return
                (compiler-dependency-tlci-record-unavailable!
                  state
                  (compiler-dependency-tlci-base-key
                    source-set
                    component-identity
                    -1)
                  (match failure
                    [(SourceReadFailure path message)
                      (UnreadableSource path message)]
                    [(InvalidSourceSet message) (Malformed message)])))])]
        (when
          (or
            (= (array-length (deref selected)) 0)
            (load.compiler-load-session-state-dependency-tlci-force-source?
              state))
          (return
            (compiler-dependency-tlci-record-unavailable!
              state
              (compiler-dependency-tlci-base-key
                source-set
                component-identity
                source)
              (Missing
                (if (string.eq component-identity "")
                  "dependency tlci disabled by verification source control"
                  (compiler-dependency-tlci-own-text component-identity))))))
        (let
          [bytes (tlci.tlci-copy-bytes selected)]
          (match (tlci.tlci-parse-image (& bytes) true)
            [(Err message)
              (compiler-dependency-tlci-record-unavailable!
                state
                (compiler-dependency-tlci-base-key
                  source-set
                  component-identity
                  source)
                (Malformed (compiler-dependency-tlci-own-text message)))]
            [(Ok image)
              (compiler-dependency-tlci-admit-parsed!
                state
                owner
                source-set
                component-identity
                source
                bytes
                image)]))))))

(define (compiler-dependency-tlci-retire!
  [state : (& load.CompilerLoadSessionState)]
  [root : (& str)]
  [package : (& str)]
  [version : (& str)]) : unit
  (let
    [items
      (& (array-ref (load.compiler-load-session-catalog-data state).entries 0))]
    (when
      (>= (load.compiler-load-dependency-catalog-find-root-slot items root) 0)
      (in-arena
        (unsafe
          (arena.from-raw-handle
            (load.compiler-load-dependency-catalog-owner-arena-ensure! state)))
        (compiler-dependency-tlci-record-unavailable!
          state
          (compiler-dependency-tlci-key root package version "" -1 -1 -1 -1 "")
          (Missing "library has no companion"))
        unit))))

(define (compiler-dependency-tlci-prepare-dep-transitive!
  [state : (&mut load.CompilerLoadSessionState)]
  [manifest-dir : String]
  [dep : load.CompilerPkgDep]) : i64
  (let
    [root : String
      (load.compiler-load-normalize-path
        (if (load.compiler-load-absolute-path? dep.path)
          dep.path
          (load.compiler-load-join-root-path manifest-dir dep.path)))]
    [manifest-path : String
      (load.compiler-load-join-root-path (string.copy (& root)) "typelisp.pkg")]
    (match (package_source.package-source-discover-for
      "build dependency catalog"
      manifest-path
      true)
      [(Ok source-set)
        (let
          [sub-deps : load.CompilerPkgDepList
            (load.compiler-pkg-deps-list
              (load.compiler-pkg-deps-normal (& source-set.manifest.deps)))]
          (for [i
            (iterator.range 0 (load.compiler-pkg-dep-list-count (& sub-deps)))]
            (compiler-dependency-tlci-prepare-dep-transitive!
              state
              (string.copy (& source-set.manifest-dir))
              (load.compiler-pkg-dep-list-at (& sub-deps) i))
            unit)
          (compiler-dependency-tlci-prepare-selected!
            state
            (& source-set)
            ""
            (& (tlci.tlci-empty-bytes))))]
      [(Err message)
        (let
          [owner : i64
            (load.compiler-load-dependency-catalog-owner-arena-ensure! state)]
          (in-arena
            (unsafe
              (arena.from-raw-handle owner))
            (compiler-dependency-tlci-record-unavailable!
              state
              (compiler-dependency-tlci-key
                (load.compiler-load-canonical-path (& root))
                (& dep.alias)
                ""
                ""
                -1
                -1
                -1
                -1
                "")
              (Malformed (compiler-dependency-tlci-own-text message)))))])))

(define (compiler-dependency-tlci-prepare-deps-from!
  [state : (&mut load.CompilerLoadSessionState)]
  [manifest-dir : String]
  [deps : (& deps load.CompilerPkgDepList)]) : unit
  (for [index (iterator.range 0 (load.compiler-pkg-dep-list-count deps))]
    (compiler-dependency-tlci-prepare-dep-transitive!
      state
      (string.copy (& manifest-dir))
      (load.compiler-pkg-dep-list-at deps index))
    unit))

(define (compiler-dependency-tlci-prepare-deps!
  [state : (&mut state load.CompilerLoadSessionState)]
  [manifest-dir : String]
  [deps : load.CompilerPkgDeps]) : unit
  (let
    [items : load.CompilerPkgDepList (load.compiler-pkg-deps-list deps)]
    (load.compiler-load-session-state-set-dependency-tlci-force-source!
      state
      (load.compiler-load-session-state-force-dependency-source? state))
    (when
      (load.compiler-load-session-state-dependency-tlci-force-source? state)
      (compiler-dependency-tlci-prepare-deps-from! state manifest-dir items)
      (cfg
        dependency-tlci-verification
        (compiler-dependency-tlci-verification-record!
          state
          "prepared"
          (load.compiler-pkg-dep-list-count items))
        unit))))

(cfg
  test
  (define compiler-dependency-tlci-test-root : String
    (str_cat.str-cat
      "target/compiler_dependency_tlci_fixture/"
      (string.int->string (fs.process-id)))))

(cfg
  test
  (define (compiler-dependency-tlci-test-path [suffix : String]) : String
    (load.compiler-load-join-root-path
      (string.copy (& compiler-dependency-tlci-test-root))
      suffix)))

(cfg
  test
  (define (compiler-dependency-tlci-test-mkdir [path : String]) : bool
    (match (fs.try-mkdir-if-missing (& path))
      [(OkIoUnit) true]
      [(ErrIoUnit _) false])))

(cfg
  test
  (define (compiler-dependency-tlci-test-write-text
    [path : (& path str)]
    [contents : (& contents str)]) : bool
    (match (io.try-write-file path (byte_buf.str-as-bytes contents))
      [(OkIoUnit) true]
      [(ErrIoUnit _) false])))

(cfg
  test
  (define (compiler-dependency-tlci-test-write-bytes
    [path : (& path str)]
    [contents : (__tl_dyn-array u8)]) : bool
    (let
      [buffer : byte_buf.ByteBuf (byte_buf.from-array contents)]
      (match (io.try-write-file path (byte_buf.as-bytes (& buffer)))
        [(OkIoUnit) true]
        [(ErrIoUnit _) false]))))

(cfg
  test
  (define (compiler-dependency-tlci-test-setup!) : bool
    (and
      (compiler-dependency-tlci-test-mkdir "target")
      (compiler-dependency-tlci-test-mkdir
        "target/compiler_dependency_tlci_fixture")
      (compiler-dependency-tlci-test-mkdir
        (string.copy (& compiler-dependency-tlci-test-root)))
      (compiler-dependency-tlci-test-mkdir
        (compiler-dependency-tlci-test-path "src"))
      (compiler-dependency-tlci-test-mkdir
        (compiler-dependency-tlci-test-path "target"))
      (compiler-dependency-tlci-test-mkdir
        (compiler-dependency-tlci-test-path "target/dev"))
      (compiler-dependency-tlci-test-write-text
        (compiler-dependency-tlci-test-path "typelisp.pkg")
        "(package\n  (name \"metadata_dep\")\n  (version \"1.0.0\")\n  (kind \"staticlib\")\n  (entry \"src/lib.tl\"))\n")
      (compiler-dependency-tlci-test-write-text
        (compiler-dependency-tlci-test-path "src/lib.tl")
        "(module metadata_dep)\n(define (answer) : i64 42)\n"))))

(cfg
  test
  (define (compiler-dependency-tlci-test-source-set) : package_source.PackageSourceSet
    (match (package_source.package-source-discover-for
      "dependency tlci test"
      (compiler-dependency-tlci-test-path "typelisp.pkg")
      true)
      [(Ok source-set) source-set]
      [(Err message) (io.panic message)])))

(cfg
  test
  (define (compiler-dependency-tlci-test-digest
    [source-set : (& package_source.PackageSourceSet)]) : i64
    (match (compiler-dependency-tlci-source-digest source-set)
      [(Ok digest) digest]
      [(Err failure)
        (io.panic (package_source.package-source-render-digest-failure failure))])))

(cfg
  test
  (define (compiler-dependency-tlci-test-rodata
    [schema : i64]
    [digest : i64]
    [payload-len : i64]) : (__tl_dyn-array u8)
    (let
      [payload : (__tl_dyn-array u8) (__tl_make-array u8 payload-len)]
      [sections : (__tl_dyn-array tlci.TlciAuxSection)
        (__tl_make-array tlci.TlciAuxSection 1)]
      (if (>= payload-len 8)
        (tlci.tlci-set-u64! (&mut payload) 0 digest)
        unit)
      (set!
        (array-ref sections 0)
        (tlci.TlciAuxSection
          tlci.tlci-aux-kind-package-source-binding
          schema
          payload))
      (match (tlci.tlci-aux-pack-rodata (& (tlci.tlci-empty-bytes)) sections)
        [(Ok packed) packed]
        [(Err message) (io.panic message)]))))

(cfg
  test
  (define (compiler-dependency-tlci-test-image
    [name : String]
    [platform : i64]
    [rodata : (__tl_dyn-array u8)]) : tlci.TlciImage
    (tlci.tlci-make-image
      platform
      tlci.tlci-callback-abi-version
      "0000000000000000000000000000000000000000"
      (tlci.tlci-make-metadata-v2 name "1.0.0" (tlci.tlci-spmd-callables-empty))
      rodata
      (tlci.tlci-empty-bytes)
      (tlci.tlci-empty-bytes)
      (tlci.tlci-empty-bytes)
      (tlci.tlci-empty-bytes)
      (tlci.tlci-empty-bytes))))

(cfg
  test
  (define (compiler-dependency-tlci-test-emit [image : tlci.TlciImage]) : (__tl_dyn-array
      u8)
    (match (tlci.tlci-emit-image (& image))
      [(Ok bytes) bytes]
      [(Err message) (io.panic message)])))

(cfg
  test
  (define (compiler-dependency-tlci-test-release!
    [state : (&mut load.CompilerLoadSessionState)]) : unit
    (match (load.compiler-load-session-state-dependency-catalog-release! state)
      [(Ok) unit]
      [(Err message) (io.panic message)])))

(cfg
  test
  (define (compiler-dependency-tlci-test-fixture-path
    [source-set : (& package_source.PackageSourceSet)]) : String
    (load.compiler-load-join-root-path
      (load.compiler-load-join-root-path
        (load.compiler-load-join-root-path
          (string.copy (& source-set.manifest-dir))
          "target")
        "dev")
      "fixture.tlci")))

(cfg
  test
  (define (compiler-dependency-tlci-test-component-id
    [bytes : (& (__tl_dyn-array u8))]) : String
    (if (= (array-length (deref bytes)) 0)
      "missing:tlci:t.tlci"
      (str_cat.str-cat
        "gen:tlci:t.tlci:"
        (string.int->string (tlci.tlci-content-hash bytes))))))

(cfg
  test
  (define (compiler-dependency-tlci-test-prepare-source-set!
    [state : (&mut load.CompilerLoadSessionState)]
    [source-set : (& package_source.PackageSourceSet)]) : i64
    (let
      [path (compiler-dependency-tlci-test-fixture-path source-set)]
      [bytes
        (match (io.try-read-file (& path))
          [(OkIoBytes content) (byte_buf.to-array content)]
          [_ (tlci.tlci-empty-bytes)])]
      [component-id (compiler-dependency-tlci-test-component-id (& bytes))]
      (compiler-dependency-tlci-prepare-selected!
        state
        source-set
        (& component-id)
        (& bytes)))))

(cfg
  test
  (define (compiler-dependency-tlci-test-prepare-admitted-image!
    [state : (&mut load.CompilerLoadSessionState)]
    [source-set : (& package_source.PackageSourceSet)]) : load.CompilerLoadDependencyCatalogAdmittedImage
    (let
      [slot : i64
        (compiler-dependency-tlci-test-prepare-source-set! state source-set)]
      (load.compiler-load-dependency-catalog-admitted-image state slot))))

(cfg
  test
  (define (compiler-dependency-tlci-test-opposite-platform) : i64
    (if (= (tlci.tlci-build-host-platform) tlci.tlci-host-platform-x86-64-linux)
      tlci.tlci-host-platform-x86-64-windows
      tlci.tlci-host-platform-x86-64-linux)))

(cfg
  test
  (test
    compiler-dependency-tlci-metadata-only-admission
    (if (not (compiler-dependency-tlci-test-setup!))
      (io.panic "dependency tlci: unable to create metadata fixture")
      (let
        [source-set : package_source.PackageSourceSet
          (compiler-dependency-tlci-test-source-set)]
        [digest : i64 (compiler-dependency-tlci-test-digest (& source-set))]
        [wrong-digest : i64
          (if (= digest 2147483646)
            0
            (+ digest 1))]
        [artifact : String
          (compiler-dependency-tlci-test-fixture-path (& source-set))]
        [good-image : tlci.TlciImage
          (compiler-dependency-tlci-test-image
            "metadata_dep"
            (tlci.tlci-build-host-platform)
            (compiler-dependency-tlci-test-rodata
              tlci.tlci-package-source-binding-schema-version
              digest
              8))]
        [good-bytes : (__tl_dyn-array u8)
          (compiler-dependency-tlci-test-emit good-image)]
        [state : load.CompilerLoadSessionState
          (load.compiler-load-session-state-new)]
        [opposite-state : load.CompilerLoadSessionState
          (load.compiler-load-session-state-new)]
        [stale-state : load.CompilerLoadSessionState
          (load.compiler-load-session-state-new)]
        [mismatch-state : load.CompilerLoadSessionState
          (load.compiler-load-session-state-new)]
        [unsupported-state : load.CompilerLoadSessionState
          (load.compiler-load-session-state-new)]
        [malformed-state : load.CompilerLoadSessionState
          (load.compiler-load-session-state-new)]
        [missing-state : load.CompilerLoadSessionState
          (load.compiler-load-session-state-new)]
        [parse-state : load.CompilerLoadSessionState
          (load.compiler-load-session-state-new)]
        (unless
          (compiler-dependency-tlci-test-write-bytes
            artifact
            (tlci.tlci-copy-bytes (& good-bytes)))
          (return (io.panic "dependency tlci: unable to write trusted image")))
        (let
          [first : i64
            (compiler-dependency-tlci-test-prepare-source-set!
              (&mut state)
              (& source-set))]
          [second : i64
            (compiler-dependency-tlci-test-prepare-source-set!
              (&mut state)
              (& source-set))]
          [observed : load.CompilerLoadDependencyCatalogObservation
            (load.compiler-load-dependency-catalog-observe state)]
          [stored-key
            (load.compiler-load-dependency-catalog-key-copy
              (&
                (array-ref
                  (array-ref
                    (load.compiler-load-session-catalog-data (& state)).entries
                    0).slots
                  first).key))]
          (unless
            (and
              (= first 0)
              (= second first)
              (not (string.contains (& stored-key.component-identity) "/"))
              (not (string.contains (& stored-key.component-identity) "\\"))
              (not
                (string.contains (& stored-key.component-identity) ".tl-snap"))
              (= observed.entries 1)
              (= observed.generation 1)
              (= observed.unavailable 0)
              (= observed.metadata-only 1)
              (= observed.trusted-code 0)
              (= observed.code-bytes 0)
              (= observed.fixup-bytes 0)
              (= observed.entry-bytes 0)
              (= observed.import-bytes 0)
              (match (load.compiler-load-dependency-catalog-lookup-macro
                (& state)
                first
                "metadata_dep/missing")
                [(MetadataOnly) true]
                [_ false]))
            (return
              (io.panic
                "dependency tlci: trusted metadata observation mismatch"))))
        (unless
          (compiler-dependency-tlci-test-write-bytes
            artifact
            (compiler-dependency-tlci-test-emit
              (compiler-dependency-tlci-test-image
                "metadata_dep"
                (compiler-dependency-tlci-test-opposite-platform)
                (compiler-dependency-tlci-test-rodata
                  tlci.tlci-package-source-binding-schema-version
                  digest
                  8))))
          (return
            (io.panic "dependency tlci: unable to write cross-host image")))
        (unless
          (match (compiler-dependency-tlci-test-prepare-admitted-image!
            (&mut opposite-state)
            (& source-set))
            [(TrustedMetadataOnly image)
              (and
                (=
                  image.host-platform
                  (compiler-dependency-tlci-test-opposite-platform))
                (= (array-length image.code) 0))]
            [_ false])
          (return
            (io.panic
              "dependency tlci: cross-host metadata image was not admitted")))
        (unless
          (compiler-dependency-tlci-test-write-bytes
            artifact
            (compiler-dependency-tlci-test-emit
              (compiler-dependency-tlci-test-image
                "metadata_dep"
                (tlci.tlci-build-host-platform)
                (compiler-dependency-tlci-test-rodata
                  tlci.tlci-package-source-binding-schema-version
                  wrong-digest
                  8))))
          (return (io.panic "dependency tlci: unable to write stale image")))
        (unless
          (match (compiler-dependency-tlci-test-prepare-admitted-image!
            (&mut stale-state)
            (& source-set))
            [(Unavailable (StaleSource expected actual))
              (and (= expected digest) (= actual wrong-digest))]
            [_ false])
          (return (io.panic "dependency tlci: stale image was not classified")))
        (unless
          (compiler-dependency-tlci-test-write-bytes
            artifact
            (compiler-dependency-tlci-test-emit
              (compiler-dependency-tlci-test-image
                "wrong_dep"
                (tlci.tlci-build-host-platform)
                (compiler-dependency-tlci-test-rodata
                  tlci.tlci-package-source-binding-schema-version
                  digest
                  8))))
          (return
            (io.panic "dependency tlci: unable to write identity mismatch")))
        (unless
          (match (compiler-dependency-tlci-test-prepare-admitted-image!
            (&mut mismatch-state)
            (& source-set))
            [(Unavailable (PackageMismatch expected-name _ actual-name _))
              (and
                (string.eq expected-name "metadata_dep")
                (string.eq actual-name "wrong_dep"))]
            [_ false])
          (return
            (io.panic "dependency tlci: identity mismatch was not classified")))
        (unless
          (compiler-dependency-tlci-test-write-bytes
            artifact
            (compiler-dependency-tlci-test-emit
              (compiler-dependency-tlci-test-image
                "metadata_dep"
                (tlci.tlci-build-host-platform)
                (compiler-dependency-tlci-test-rodata 2 digest 8))))
          (return
            (io.panic "dependency tlci: unable to write unsupported schema")))
        (unless
          (match (compiler-dependency-tlci-test-prepare-admitted-image!
            (&mut unsupported-state)
            (& source-set))
            [(Unavailable (Unsupported _)) true]
            [_ false])
          (return
            (io.panic "dependency tlci: unsupported schema was not classified")))
        (unless
          (compiler-dependency-tlci-test-write-bytes
            artifact
            (compiler-dependency-tlci-test-emit
              (compiler-dependency-tlci-test-image
                "metadata_dep"
                (tlci.tlci-build-host-platform)
                (compiler-dependency-tlci-test-rodata
                  tlci.tlci-package-source-binding-schema-version
                  digest
                  7))))
          (return
            (io.panic "dependency tlci: unable to write malformed schema")))
        (unless
          (match (compiler-dependency-tlci-test-prepare-admitted-image!
            (&mut malformed-state)
            (& source-set))
            [(Unavailable (Malformed _)) true]
            [_ false])
          (return
            (io.panic "dependency tlci: malformed schema was not classified")))
        (match (fs.try-remove-file (& artifact))
          [(OkIoUnit) unit]
          [(ErrIoUnit error) (return (io.panic (io.error-message error)))])
        (unless
          (match (compiler-dependency-tlci-test-prepare-admitted-image!
            (&mut missing-state)
            (& source-set))
            [(Unavailable (Missing id)) (string.eq id "missing:tlci:t.tlci")]
            [_ false])
          (return
            (io.panic "dependency tlci: missing image was not classified")))
        (unless
          (compiler-dependency-tlci-test-write-text artifact "not a tlci")
          (return (io.panic "dependency tlci: unable to write parse failure")))
        (unless
          (match (compiler-dependency-tlci-test-prepare-admitted-image!
            (&mut parse-state)
            (& source-set))
            [(Unavailable (Malformed _)) true]
            [_ false])
          (return
            (io.panic "dependency tlci: malformed image was not classified")))
        (compiler-dependency-tlci-test-release! (&mut state))
        (unless
          (and
            (= (load.compiler-load-dependency-catalog-observe state).entries 0)
            (=
              (load.compiler-load-dependency-catalog-observe opposite-state).entries
              1))
          (return (io.panic "dependency tlci: session release leaked state")))
        (compiler-dependency-tlci-test-release! (&mut opposite-state))
        (compiler-dependency-tlci-test-release! (&mut stale-state))
        (compiler-dependency-tlci-test-release! (&mut mismatch-state))
        (compiler-dependency-tlci-test-release! (&mut unsupported-state))
        (compiler-dependency-tlci-test-release! (&mut malformed-state))
        (compiler-dependency-tlci-test-release! (&mut missing-state))
        (compiler-dependency-tlci-test-release! (&mut parse-state))
        (compiler-dependency-tlci-test-write-bytes artifact good-bytes)
        unit))))