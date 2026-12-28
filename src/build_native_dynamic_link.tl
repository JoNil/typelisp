;; `typelisp build`'s C-runtime link on Linux (C282). A program that names a
;; native library (`--link-lib`, `--link-search`, `--link-arg`) links into a
;; dynamic ET_EXEC through the internal dynamic link driver, under the
;; dyn-nonpie mode of a sealed toolchain profile: its start and end files,
;; runtime libraries, loader and PT_INTERP spelling, and its library search
;; roots. `acquire-profile` reuses the profile the user cache's
;; `toolchain_profile_store` holds for the C driver's pinned identity (path,
;; size, SHA-256) and the discovery probe-matrix and translation versions;
;; otherwise, or when a sealed file no longer matches, it derives the profile
;; by in-process discovery and import (about fifteen driver probes, run in the
;; link's cancel scope) and stores it. Before the link, every sealed file's
;; digest is checked against its profile row. Resolution then owns the bytes
;; shared by package freshness and the image writer.
(import package_archive as pa)
(import linker_input_file as link_input)
(import stdlib.math)
(import cli_event_core as events)
(import native_link_facts as nlf)
(import native_link_manifest_types as n)
(import toolchain_profile_probe as probe)
(import toolchain_profile_linux_discovery as discovery)
(import toolchain_profile_linux_discovery_types as d)
(import toolchain_profile_linux_discovery_import as discovery_import)
(import toolchain_profile_linux_import_types as t)
(import toolchain_profile_revalidate as rv)
(import toolchain_profile_store as store)
(import build_artifact_generation as gen)
(import linker_elf_dynamic_link as driver)
(import linker_elf_dso_select as select)
(import linker_elf_dynamic_bind as bind)
(import linker_elf_static as static_elf)
(import linker_script_subset as script)
(import stdlib.byte_buf)
(import stdlib.env)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat_runtime as cat)
(import stdlib.vector)
(import (vector.vector String) as svec)
(import (vector.vector driver.Source core) as sources)

;: A sealed profile and the machine-local bindings of its logical roots.
(defstruct SealedProfile
  (profile n.NativeToolchainProfile)
  (bindings rv.ToolchainRootBindings))

;; Only an already sealed and revalidated generation can give a package hit.
;; A store miss commits us to rebuilding before we run discovery, even if it
;; reproduces exactly the generation in the previous runtime transcript.
(defstruct ProfileUse
  (provenance String)
  (generation String)
  (reused? bool))

;: `Interrupted`: the link's
;: cancel scope was interrupted while discovery probed the C driver; the
;: running probe tree was terminated.
(defenum ProfileResult
  (:must-use)
  (Ok SealedProfile ProfileUse)
  (Err String)
  (Interrupted))

;: A discovered profile with its canonical frame, store key and probe count.
(defenum DiscoverResult
  (Discovered SealedProfile (__tl_dyn-array u8) String i64)
  (DiscoverFailed String)
  (DiscoverInterrupted))

(defenum LinkResult
  (:must-use)
  (Ok)
  (Err String))

;: The link's cancel scope: `cancelled?` of `mask` reports a deferred
;: interrupt when `mask` is zero or more; -1 is no scope.
(defstruct CancelScope
  (mask i64)
  (cancelled? (-> i64 bool)))

(define (no-cancel-scope) : CancelScope
  (CancelScope -1 probe.never-cancelled))

(define (interrupted? [cancel : (& CancelScope)]) : bool
  (and (>= cancel.mask 0) (cancel.cancelled? cancel.mask)))

(define (discover
  [driver-path : (& str)]
  [dialect : d.LinuxDriverDialect]
  [scratch : (& str)]
  [cancel : (& CancelScope)]) : discovery.ResultLinuxDiscovery
  (discovery.discover
    (probe.native-link-discovery-authority cancel.mask cancel.cancelled?)
    driver-path
    dialect
    scratch
    (svec.new)
    (svec.new)))

;: The store key of the dyn-nonpie profile discovered from the driver at
;: `driver-path` with `size` bytes and SHA-256 `digest` (hex).
(define (store-key [driver-path : (& str)] [size : i64] [digest : (& str)]) : String
  (cat.str-cat
    "linux-driver-discovery mode dyn-nonpie probe-matrix "
    (string.int->string (cast discovery.probe-matrix-version : i64))
    " translation "
    (string.int->string (cast discovery_import.translation-version : i64))
    " floor 1.0.0 profile build size "
    (string.int->string size)
    " sha256 "
    (string.copy digest)
    " driver "
    (string.copy driver-path)))

;: The dyn-nonpie profile of the C driver at `driver-path`, a GCC- or
;: Clang-compatible x86-64 Linux driver, probed in a private directory beneath
;: `scratch`. The build declares no C runtime floor; 1.0 is the least the
;: importer admits and records.
(define (discover-profile
  [driver-path : (& str)]
  [scratch : (& str)]
  [cancel : (& CancelScope)]) : DiscoverResult
  (let
    [request : d.LinuxDiscoveredImportRequest
      (match (discover driver-path (d.DialectGcc) scratch cancel)
        [(OkLinuxDiscovery found) found]
        [(ErrLinuxDiscovery gcc-why)
          (when (interrupted? cancel) (return (DiscoverInterrupted)))
          (match (discover driver-path (d.DialectClang) scratch cancel)
            [(OkLinuxDiscovery found) found]
            [(ErrLinuxDiscovery clang-why)
              (when (interrupted? cancel) (return (DiscoverInterrupted)))
              (return
                (DiscoverFailed
                  (cat.str-cat
                    "toolchain discovery of "
                    (string.copy driver-path)
                    " failed as a GCC driver: "
                    gcc-why
                    "; as a Clang driver: "
                    clang-why)))])])]
    (match (discovery_import.plan-import
      (& request)
      (n.RuntimeVersion (cast 1 : u32) (cast 0 : u32) (cast 0 : u32))
      "build")
      [(ErrImportPlan why)
        (DiscoverFailed (cat.str-cat "toolchain profile import failed: " why))]
      [(OkImportPlan planned)
        (match (discovery_import.import-plan (& planned))
          [(ErrImportRun why)
            (DiscoverFailed
              (cat.str-cat "toolchain profile import failed: " why))]
          [(OkImportRun run)
            (match run.outcome
              [(ErrLinuxImport error)
                (DiscoverFailed
                  (cat.str-cat
                    "toolchain profile import rejected "
                    error.field
                    ": "
                    error.detail))]
              [(OkLinuxImport result)
                (for [i (iterator.range 0 (array-length result.modes))]
                  (let
                    [outcome : (& result t.LinuxModeOutcome)
                      (& (array-ref result.modes i))]
                    (when
                      (match (& outcome.kind)
                        [(t.ModeDynNonPie) true]
                        [_ false])
                      (return
                        (match (& outcome.status)
                          [(ModeProfile profile frame _)
                            (Discovered
                              (SealedProfile
                                (n.clone-native-toolchain-profile profile)
                                (rv.ToolchainRootBindings
                                  rv.bindings-version
                                  (rv.copy-roots (& planned.roots))))
                              (store.copy-array frame)
                              (store-key
                                driver-path
                                request.driver.size
                                (& request.driver.digest))
                              request.metrics.probes)]
                          [(ModeNotSupported _)
                            (DiscoverFailed
                              (cat.str-cat
                                "toolchain profile lacks the dyn-nonpie mode: "
                                (string.copy (& (array-ref planned.reasons 1)))))])))))
                (DiscoverFailed "toolchain profile lacks the dyn-nonpie mode")])])])))

;: The C driver's dyn-nonpie profile with every sealed file revalidated,
;: and its provenance: reused from the user cache's store, or discovered
;: (with its probe count). A stored profile is reused only under the
;: driver's current identity and while every sealed file still matches its
;: row; otherwise discovery runs and its profile replaces the entry (a store
;: that cannot be written only costs the next build its reuse).
(define (acquire-profile
  [driver-path : (& str)]
  [scratch : (& str)]
  [cancel : (& CancelScope)]) : ProfileResult
  (unless
    (fs.path-absolute? driver-path)
    (return
      (Err
        (cat.str-cat
          "the C driver `"
          (string.copy driver-path)
          "` is not an absolute path; it was not found on PATH (set TYPELISP_LINUX_CC or CC)"))))
  (let
    [dir : String (store.cache-dir)]
    [observed : String
      (if (string.eq (& dir) "")
        ""
        (store.observe-head (& dir) driver-path "dyn-nonpie"))]
    (unless
      (string.eq (& dir) "")
      (match (probe.acquire driver-path (& (probe.default-limits)))
        [(OkPinnedExecutable pinned)
          (match (store.load
            (& dir)
            driver-path
            "dyn-nonpie"
            (& (store-key driver-path pinned.size (& pinned.digest))))
            [(Loaded stored)
              (let
                [sealed : SealedProfile
                  (SealedProfile stored.profile stored.bindings)]
                (when
                  (and
                    (string.eq
                      (&
                        (store.stale-file
                          (& sealed.profile)
                          (& sealed.bindings)))
                      "")
                    (input-rows-resolve? (& sealed)))
                  (return
                    (Ok
                      sealed
                      (ProfileUse
                        "toolchain profile: reused, 0 probes"
                        stored.generation
                        true)))))]
            [(Stale _) unit])]
        [(ErrPinnedExecutable _) unit]))
    (match (discover-profile driver-path scratch cancel)
      [(DiscoverInterrupted) (Interrupted)]
      [(DiscoverFailed why) (Err why)]
      [(Discovered sealed frame key probes)
        (let
          [stale : String
            (store.stale-file (& sealed.profile) (& sealed.bindings))]
          (unless
            (string.eq (& stale) "")
            (return
              (Err
                (cat.str-cat
                  "toolchain profile file changed since it was sealed: "
                  stale))))
          ;; A busy or failed store, or another build's entry, only costs
          ;; the next build its reuse.
          (unless
            (string.eq (& dir) "")
            (let
              [_ignored : store.SaveResult
                (store.save!
                  (& dir)
                  driver-path
                  "dyn-nonpie"
                  (& key)
                  (& frame)
                  (& sealed.bindings)
                  (& observed)
                  false
                  (gen.no-faults))]
              unit))
          (let
            [generation
              (store.buf-trailer-hex
                (&
                  (store.encode-bindings
                    (& key)
                    (& (store.encode-profile (& frame)))
                    (& sealed.bindings))))]
            (Ok
              sealed
              (ProfileUse
                (cat.str-cat
                  "toolchain profile: discovered, "
                  (string.int->string probes)
                  " probes")
                generation
                false))))])))

;: The selected stored profile (#7368): the generation this process
;: already loaded and revalidated, read again from `store` (its digests pin
;: the bytes) without hashing its files again. No driver runs and no cache is
;: consulted. It must be a dyn-nonpie import whose input rows all name sealed
;: files.
(define (selected-profile [dir : (& str)] [id : (& str)] [generation : (& str)]) : ProfileResult
  (match (store.load-checked dir id generation false)
    [(Stale why)
      (Err (cat.str-cat "toolchain profile " (string.copy id) ": " why))]
    [(Loaded stored)
      (let
        [dynamic? : bool
          (and
            (= (array-length (& stored.profile.outputs)) 1)
            (match (& (array-ref stored.profile.outputs 0))
              [(n.DynamicExecutable) true]
              [_ false]))]
        [sealed : SealedProfile (SealedProfile stored.profile stored.bindings)]
        (cond
          [(not dynamic?)
            (Err
              (cat.str-cat
                "toolchain profile "
                (string.copy id)
                " is not a dyn-nonpie import; a C-runtime link needs one"))]
          [(not (input-rows-resolve? (& sealed)))
            (Err
              (cat.str-cat
                "toolchain profile "
                (string.copy id)
                " names an input row with no sealed file"))]
          [else
            (Ok
              sealed
              (ProfileUse
                (cat.str-cat
                  "toolchain profile: selected "
                  (string.copy id)
                  ", 0 probes")
                stored.generation
                true))]))]))

;; The host path of a profile path: its root's binding joined with it.
(define (host-path [s : (& s SealedProfile)] [path : (& n.NativePathRef)]) : String
  (store.bound-path (& s.bindings.roots) (& path.root-id) (& path.relative)))

(define (file-path [s : (& s SealedProfile)] [id : (& str)]) : String
  (for [i (iterator.range 0 (array-length s.profile.files))]
    (let
      [file : (& s n.ProfileFile) (& (array-ref s.profile.files i))]
      (when (string.eq (& file.id) id) (return (host-path s (& file.path))))))
  "")

;: Whether each input row names a sealed file; a stored profile that fails
;: this is a miss, not a link error.
(define (input-rows-resolve? [s : (& s SealedProfile)]) : bool
  (all? [i (iterator.range 0 (array-length s.profile.inputs))]
    (not
      (string.eq
        (& (file-path s (& (array-ref s.profile.inputs i).file-id)))
        ""))))

(define (regular-file? [path : (& str)]) : bool
  (match (fs.try-file-metadata path)
    [(OkFsMetadata metadata)
      (fs.file-kind-regular? (fs.metadata-kind metadata))]
    [(ErrFsMetadata _) false]))

;; The ordered link inputs, each with its as-needed state, and the files a
;; linker script or a DSO's DT_NEEDED may name.
(defstruct Inputs
  (remaining i64)
  (direct sources.Vec)
  (group-start i64)
  (group-end i64)
  (named sources.Vec)
  ;; The program's object, whose DWARF a debug link keeps.
  (object i64))

(define (read-direct!
  [inputs : (&mut Inputs)]
  [path : String]
  [as-needed : bool]) : LinkResult
  (let
    [source (driver.read-source path (&mut inputs.remaining))]
    (match (& source.data)
      [(Err why) (return (Err (string.copy why)))]
      [_ unit])
    (set! source.as-needed as-needed)
    (sources.push-ref! (&mut inputs.direct) source)
    (Ok)))

(define (position-rank [position : (& n.InputPosition)]) : i64
  (match position
    [(n.StartupInput) 0]
    [(or (n.DefaultInput) (n.RuntimeInput)) 1]
    [(n.EndInput) 2]))

;; The profile's input rows of `rank` (0 start files, 1 runtime libraries, 2
;; end files), in profile order.
(define (profile-rows!
  [inputs : (&mut Inputs)]
  [s : (& s SealedProfile)]
  [rank : i64]) : LinkResult
  (for [i (iterator.range 0 (array-length s.profile.inputs))]
    (let
      [row : (& s n.ProfileInput) (& (array-ref s.profile.inputs i))]
      (when
        (= (position-rank (& row.position)) rank)
        (let
          [path : String (file-path s (& row.file-id))]
          (when
            (string.eq (& path) "")
            (return
              (Err
                (cat.str-cat
                  "toolchain profile lacks the file of input row "
                  (string.copy (& row.file-id))))))
          (try (read-direct! inputs path row.as-needed))))))
  (Ok))

;; `-lNAME` as GNU ld finds it: `libNAME.so`, then `libNAME.a` in each
;; directory of `dirs` in order, or only `libNAME.a` when `static-only` is
;; active (`-Wl,-Bstatic`).
(define (find-library
  [dirs : (& svec.Vec)]
  [name : (& str)]
  [static-only : bool]) : String
  (for [i (iterator.range 0 (svec.len dirs))]
    (let
      [dir : String (svec.get dirs i "")]
      (for [suffix
        (iterator.range
          (if static-only
            1
            0)
          2)]
        (let
          [path : String
            (fs.path-join
              (& dir)
              (&
                (cat.str-cat
                  "lib"
                  (string.copy name)
                  (if (= suffix 0)
                    ".so"
                    ".a"))))]
          (when (regular-file? (& path)) (return path))))))
  "")

;; `-l:FILENAME` as GNU ld finds it: exact `FILENAME` in each directory of
;; `dirs` in order.
(define (find-exact-library [dirs : (& svec.Vec)] [filename : (& str)]) : String
  (for [i (iterator.range 0 (svec.len dirs))]
    (let
      [path : String (fs.path-join (& (svec.get dirs i "")) filename)]
      (when (regular-file? (& path)) (return path))))
  "")

(define (path-index [files : (& sources.Vec)] [path : (& str)]) : i64
  (for [k (iterator.range 0 files.len)]
    (when (string.eq (& (array-ref files.slots k).path) path) (return k)))
  -1)

;; A file a linker script names: an absolute path as written; a bare name
;; (ncurses' `INPUT(libncursesw.so.6 -ltinfo)`) in each directory of `dirs`,
;; as GNU ld looks it up on its library search path; `-lNAME` as
;; `find-library` finds it.
(define (script-input-path
  [dirs : (& svec.Vec)]
  [input : (& script.LinkerScriptInput)]) : String
  (match input.kind
    [(script.Library) (find-library dirs (& input.name) false)]
    [(script.Path)
      (when
        (fs.path-absolute? (& input.name))
        (return (string.copy (& input.name))))
      (for [i (iterator.range 0 (svec.len dirs))]
        (let
          [path : String (fs.path-join (& (svec.get dirs i "")) (& input.name))]
          (when (regular-file? (& path)) (return path))))
      ""]))

;; Record the chosen named file for every searched script operand. Repeating
;; the lookup by basename in the combined inventory could select a later raw
;; argument instead. Keep the original bytes and parsed spellings intact.
(define (read-searched!
  [inputs : (&mut Inputs)]
  [dirs : (& svec.Vec)]
  [path : String]
  [as-needed : bool]
  [depth : i64]) : LinkResult
  (let
    [data : driver.SourceData
      (match (driver.read-data (& path) (&mut inputs.remaining))
        [(Err why) (return (Err why))]
        [(Binary bytes kind) (Binary bytes kind)]
        [(Script bytes parsed _)
          (when
            (>= depth select.max-script-depth)
            (return (Err (cat.str-cat path ": linker scripts nest too deeply"))))
          (let
            [targets (__tl_make-array i64 parsed.inputs.len)]
            (for [i (iterator.range 0 parsed.inputs.len)]
              (let
                [input (& (array-ref parsed.inputs.slots i))]
                [found : String (script-input-path dirs input)]
                (when
                  (string.eq (& found) "")
                  (return
                    (Err
                      (cat.str-cat
                        path
                        ": cannot find "
                        (match input.kind
                          [(script.Library) "-l"]
                          [(script.Path) ""])
                        (string.copy (& input.name))
                        " in "
                        (joined dirs)))))
                (let
                  [index (path-index (& inputs.named) (& found))]
                  (when
                    (< index 0)
                    (try (read-searched! inputs dirs found false (+ depth 1)))
                    (set! index (- inputs.named.len 1)))
                  (set! (array-ref targets i) index))))
            (Script bytes parsed targets))])]
    (sources.push-ref!
      (if (= depth 0)
        (&mut inputs.direct)
        (&mut inputs.named))
      (driver.Source path as-needed data))
    (Ok)))

(define (suffix? [text : (& str)] [tail : (& str)]) : bool
  (let
    [at : i64 (- (string.string-length text) (string.string-length tail))]
    (and (>= at 0) (string.is-string-prefix-at text tail at))))

;; The directories `values` for a message.
(define (joined [values : (& svec.Vec)]) : String
  (let
    [out : String ""]
    (for [i (iterator.range 0 (svec.len values))]
      (set!
        out
        (cat.str-cat
          out
          (if (= i 0)
            ""
            ", ")
          (events.redacted-cache-path (& (svec.get values i ""))))))
    out))

;; A `--link-arg` input path: an existing object, archive or shared object.
(define (input-path? [arg : (& str)]) : bool
  (and
    (regular-file? arg)
    (or
      (suffix? arg ".o")
      (suffix? arg ".a")
      (nlf.native-link-shared-object? arg))))

;; The program object has no input bytes until assembly. Its position,
;; unlike its staging path, is fixed before the package checks freshness.
(defstruct Plan
  (request driver.Request)
  (archive-digests svec.Vec)
  (object i64)
  (remaining i64))

(defenum PlanResult
  (:must-use)
  (Ok Plan)
  (Err String))

(defenum WlTokensResult
  (:must-use)
  (Ok svec.Vec)
  (Err String))

;; Split a `-Wl,...` argument into its comma-separated linker tokens,
;; rejecting an empty list or empty elements.
(define (split-wl-tokens [arg : (& str)]) : WlTokensResult
  (let
    [n : i64 (string.string-length arg)]
    [out : svec.Vec (svec.new)]
    [start : i64 4]
    (when
      (<= n 4)
      (return
        (Err
          (cat.str-cat
            "--link-arg `"
            (string.copy arg)
            "`: empty option list after -Wl,"))))
    (while (<= start n)
      (let
        [end : i64 start]
        (while (and
          (< end n)
          (not (string.char-eq (string.string-ref arg end) ',')))
          (+= end 1))
        (when
          (= end start)
          (return
            (Err
              (cat.str-cat
                "--link-arg `"
                (string.copy arg)
                "`: empty option in -Wl, list"))))
        (svec.push-ref! (&mut out) (string.substring arg start (- end start)))
        (set! start (+ end 1))))
    (Ok out)))

(define (push-search-dir! [dirs : (&mut svec.Vec)] [dir : (& str)]) : unit
  (unless (svec.contains? dirs dir) (svec.push-ref! dirs (string.copy dir))))

;; Pre-scan `RawArg` rows for `-L` search directories so `-L` applies to every
;; `-l` in link order before `LIBRARY_PATH` and the profile's search roots,
;; matching GNU ld.
(define (collect-raw-search-dirs!
  [rows : (& nlf.NativeLinkFacts)]
  [dirs : (&mut svec.Vec)]) : LinkResult
  (for [row (& rows.rows)]
    (match (& row.kind)
      [(RawArg)
        (let
          [value (& row.value)]
          [n : i64 (string.string-length value)]
          (cond
            [(string.is-string-prefix-at value "-L" 0)
              (when
                (<= n 2)
                (return
                  (Err
                    "--link-arg `-L`: missing search directory (use -L<dir> or --link-search <dir>)")))
              (push-search-dir! dirs (& (string.substring value 2 (- n 2))))]
            [(string.is-string-prefix-at value "-Wl," 0)
              (let
                [tokens : svec.Vec (try (split-wl-tokens value))]
                [count : i64 (svec.len (& tokens))]
                [i : i64 0]
                (while (< i count)
                  (let
                    [tok : String (svec.get (& tokens) i "")]
                    [tlen : i64 (string.string-length (& tok))]
                    (cond
                      [(or
                        (string.eq (& tok) "-L")
                        (string.eq (& tok) "--library-path"))
                        (when
                          (>= (+ i 1) count)
                          (return
                            (Err
                              (cat.str-cat
                                "--link-arg `"
                                (string.copy value)
                                "`: missing search directory after "
                                tok))))
                        (+= i 1)
                        (push-search-dir! dirs (& (svec.get (& tokens) i "")))]
                      [(string.is-string-prefix-at (& tok) "-L" 0)
                        (push-search-dir!
                          dirs
                          (& (string.substring (& tok) 2 (- tlen 2))))]
                      [(string.is-string-prefix-at (& tok) "--library-path=" 0)
                        (when
                          (<= tlen 15)
                          (return
                            (Err
                              (cat.str-cat
                                "--link-arg `"
                                (string.copy value)
                                "`: empty directory in --library-path="))))
                        (push-search-dir!
                          dirs
                          (& (string.substring (& tok) 15 (- tlen 15))))]
                      [(or
                          (string.eq (& tok) "-l")
                          (string.eq (& tok) "--library")
                          (string.eq (& tok) "-rpath")
                          (string.eq (& tok) "--rpath")
                          (string.eq (& tok) "-R")
                          (string.eq (& tok) "-z"))
                        (+= i 1)]
                      [else unit]))
                  (+= i 1)))]
            [else unit]))]
      [_ unit]))
  (Ok))

;; Mutable linker state accumulated across `--link-arg` rows in order.
(defstruct LinkArgState
  (as-needed bool)
  (static-only bool)
  (export-dynamic bool)
  (gc-sections bool)
  (new-dtags bool)
  (origin bool)
  ;; 0: none, 1: SHA-1, 2: SHA-256.
  (build-id i64)
  (group-depth i64)
  (rpaths svec.Vec))

(define (resolve-library-arg!
  [inputs : (&mut Inputs)]
  [dirs : (& svec.Vec)]
  [profile : (& n.NativeToolchainProfile)]
  [spec : (& str)]
  [as-needed : bool]
  [static-only : bool]
  [origin-arg : (& str)]) : LinkResult
  (let
    [n : i64 (string.string-length spec)]
    (when
      (= n 0)
      (return
        (Err
          (cat.str-cat
            "--link-arg `"
            (string.copy origin-arg)
            "`: missing library name"))))
    (if (string.is-string-prefix-at spec ":" 0)
      (let
        [filename : String (string.substring spec 1 (- n 1))]
        (when
          (= (string.string-length (& filename)) 0)
          (return
            (Err
              (cat.str-cat
                "--link-arg `"
                (string.copy origin-arg)
                "`: empty filename in -l:"))))
        (let
          [path : String (find-exact-library dirs (& filename))]
          (when
            (string.eq (& path) "")
            (return
              (Err
                (cat.str-cat "cannot find -l:" filename " in " (joined dirs)))))
          (read-searched! inputs dirs path as-needed 0)))
      (let
        [path : String (find-library dirs spec static-only)]
        (when
          (string.eq (& path) "")
          (return
            (Err
              (cat.str-cat
                "cannot find -l"
                (string.copy spec)
                (if static-only
                  ": no libNAME.a in "
                  ": no libNAME.so or libNAME.a in ")
                (joined dirs)
                (if (= (array-length profile.search-roots) 0)
                  " (the toolchain profile declares no library search root)"
                  "")))))
        (read-searched! inputs dirs path as-needed 0)))))

(define (apply-rpath!
  [state : (&mut LinkArgState)]
  [dir : (& str)]
  [arg : (& str)]
  [from-cap-r : bool]) : LinkResult
  (when
    (= (string.string-length dir) 0)
    (return
      (Err
        (cat.str-cat
          "--link-arg `"
          (string.copy arg)
          "`: empty runtime search path"))))
  (when
    (and from-cap-r (regular-file? dir))
    (return
      (Err
        (cat.str-cat
          "--link-arg `"
          (string.copy arg)
          "`: -R on a regular file (--just-symbols) is not supported"))))
  (svec.push-ref! (&mut state.rpaths) (string.copy dir))
  (Ok))

(define (apply-wl-arg!
  [inputs : (&mut Inputs)]
  [dirs : (& svec.Vec)]
  [profile : (& n.NativeToolchainProfile)]
  [state : (&mut LinkArgState)]
  [arg : (& str)]) : LinkResult
  (let
    [tokens : svec.Vec (try (split-wl-tokens arg))]
    [count : i64 (svec.len (& tokens))]
    [i : i64 0]
    (while (< i count)
      (let
        [tok : String (svec.get (& tokens) i "")]
        [tlen : i64 (string.string-length (& tok))]
        (cond
          [(or (string.eq (& tok) "-L") (string.eq (& tok) "--library-path"))
            ;; Already validated and added in `collect-raw-search-dirs!`.
            (+= i 1)]
          [(or
              (string.is-string-prefix-at (& tok) "-L" 0)
              (string.is-string-prefix-at (& tok) "--library-path=" 0))
            unit]
          [(or (string.eq (& tok) "-l") (string.eq (& tok) "--library"))
            (when
              (>= (+ i 1) count)
              (return
                (Err
                  (cat.str-cat
                    "--link-arg `"
                    (string.copy arg)
                    "`: missing library name after "
                    tok))))
            (+= i 1)
            (try
              (resolve-library-arg!
                inputs
                dirs
                profile
                (& (svec.get (& tokens) i ""))
                state.as-needed
                state.static-only
                arg))]
          [(string.is-string-prefix-at (& tok) "-l" 0)
            (try
              (resolve-library-arg!
                inputs
                dirs
                profile
                (& (string.substring (& tok) 2 (- tlen 2)))
                state.as-needed
                state.static-only
                arg))]
          [(string.is-string-prefix-at (& tok) "--library=" 0)
            (try
              (resolve-library-arg!
                inputs
                dirs
                profile
                (& (string.substring (& tok) 10 (- tlen 10)))
                state.as-needed
                state.static-only
                arg))]
          [(or (string.eq (& tok) "-rpath") (string.eq (& tok) "--rpath"))
            (when
              (>= (+ i 1) count)
              (return
                (Err
                  (cat.str-cat
                    "--link-arg `"
                    (string.copy arg)
                    "`: missing directory after "
                    tok))))
            (+= i 1)
            (try (apply-rpath! state (& (svec.get (& tokens) i "")) arg false))]
          [(string.is-string-prefix-at (& tok) "-rpath=" 0)
            (try
              (apply-rpath!
                state
                (& (string.substring (& tok) 7 (- tlen 7)))
                arg
                false))]
          [(string.is-string-prefix-at (& tok) "--rpath=" 0)
            (try
              (apply-rpath!
                state
                (& (string.substring (& tok) 8 (- tlen 8)))
                arg
                false))]
          [(string.eq (& tok) "-R")
            (when
              (>= (+ i 1) count)
              (return
                (Err
                  (cat.str-cat
                    "--link-arg `"
                    (string.copy arg)
                    "`: missing directory after -R"))))
            (+= i 1)
            (try (apply-rpath! state (& (svec.get (& tokens) i "")) arg true))]
          [(string.is-string-prefix-at (& tok) "-R" 0)
            (try
              (apply-rpath!
                state
                (& (string.substring (& tok) 2 (- tlen 2)))
                arg
                true))]
          [(string.eq (& tok) "--enable-new-dtags") (set! state.new-dtags true)]
          [(string.eq (& tok) "--disable-new-dtags")
            (set! state.new-dtags false)]
          [(string.eq (& tok) "--as-needed") (set! state.as-needed true)]
          [(string.eq (& tok) "--no-as-needed") (set! state.as-needed false)]
          [(string.eq (& tok) "--no-undefined") unit]
          [(or (string.eq (& tok) "--export-dynamic") (string.eq (& tok) "-E"))
            (set! state.export-dynamic true)]
          [(string.eq (& tok) "--no-export-dynamic")
            (set! state.export-dynamic false)]
          [(or (string.eq (& tok) "--start-group") (string.eq (& tok) "-("))
            (when
              (> state.group-depth 0)
              (return
                (Err
                  (cat.str-cat
                    "--link-arg `"
                    (string.copy arg)
                    "`: --start-group may not be nested"))))
            (set! state.group-depth 1)]
          [(or (string.eq (& tok) "--end-group") (string.eq (& tok) "-)"))
            (when
              (= state.group-depth 0)
              (return
                (Err
                  (cat.str-cat
                    "--link-arg `"
                    (string.copy arg)
                    "`: unmatched --end-group without preceding --start-group"))))
            (set! state.group-depth 0)]
          [(string.eq (& tok) "--gc-sections") (set! state.gc-sections true)]
          [(string.eq (& tok) "--no-gc-sections")
            (set! state.gc-sections false)]
          [(string.eq (& tok) "--eh-frame-hdr") unit]
          [(string.eq (& tok) "-z")
            (when
              (>= (+ i 1) count)
              (return
                (Err
                  (cat.str-cat
                    "--link-arg `"
                    (string.copy arg)
                    "`: missing keyword after -z"))))
            (+= i 1)
            (let
              [kw : String (svec.get (& tokens) i "")]
              (cond
                [(or
                    (string.eq (& kw) "defs")
                    (string.eq (& kw) "relro")
                    (string.eq (& kw) "now")
                    (string.eq (& kw) "noexecstack"))
                  unit]
                [(string.eq (& kw) "origin") (set! state.origin true)]
                [else
                  (return
                    (Err
                      (cat.str-cat
                        "--link-arg `"
                        (string.copy arg)
                        "`: unsupported -z option `"
                        kw
                        "`")))]))]
          [(or
              (string.eq (& tok) "--build-id")
              (string.eq (& tok) "--build-id=sha1"))
            (set! state.build-id 1)]
          [(string.eq (& tok) "--build-id=sha256") (set! state.build-id 2)]
          [(string.eq (& tok) "--build-id=none") (set! state.build-id 0)]
          [(string.is-string-prefix-at (& tok) "--build-id=" 0)
            (return
              (Err
                (cat.str-cat
                  "--link-arg `"
                  (string.copy arg)
                  "`: unsupported --build-id style `"
                  tok
                  "` (supported: --build-id, --build-id=sha1, --build-id=sha256, --build-id=none)")))]
          [(string.eq (& tok) "-Bstatic") (set! state.static-only true)]
          [(string.eq (& tok) "-Bdynamic") (set! state.static-only false)]
          [(input-path? (& tok))
            (try (read-direct! inputs tok state.as-needed))]
          [else
            (return
              (Err
                (cat.str-cat
                  "--link-arg `"
                  (string.copy arg)
                  "`: unsupported linker option `"
                  tok
                  "` for Linux dynamic linking")))]))
      (+= i 1)))
  (Ok))

(define (apply-raw-arg!
  [inputs : (&mut Inputs)]
  [dirs : (& svec.Vec)]
  [profile : (& n.NativeToolchainProfile)]
  [state : (&mut LinkArgState)]
  [value : String]) : LinkResult
  (let
    [n : i64 (string.string-length (& value))]
    (cond
      [(string.is-string-prefix-at (& value) "-Wl," 0)
        (apply-wl-arg! inputs dirs profile state (& value))]
      [(string.is-string-prefix-at (& value) "-L" 0)
        ;; Already validated and added in `collect-raw-search-dirs!`.
        (Ok)]
      [(string.is-string-prefix-at (& value) "-l" 0)
        (resolve-library-arg!
          inputs
          dirs
          profile
          (& (string.substring (& value) 2 (- n 2)))
          state.as-needed
          state.static-only
          (& value))]
      [(string.eq (& value) "-pthread")
        (let
          [path : String (find-library dirs "pthread" state.static-only)]
          (if (string.eq (& path) "")
            (Ok)
            (read-searched! inputs dirs path state.as-needed 0)))]
      [(string.eq (& value) "-rdynamic")
        (set! state.export-dynamic true)
        (Ok)]
      ;; Raw scripts resolve against the driver's explicit inventory.
      ;; Only -l libraries introduce additional search-path lookups.
      [(input-path? (& value)) (read-direct! inputs value state.as-needed)]
      [else
        (Err
          (cat.str-cat
            "--link-arg `"
            value
            "` is not supported by the Linux dynamic linker"))])))

(define (manifest-events [state : (& LinkArgState)]) : (__tl_dyn-array
    n.NativeLinkEvent)
  (let
    [rpath-count : i64 (svec.len (& state.rpaths))]
    [total : i64
      (+
        1
        rpath-count
        (if state.gc-sections
          1
          0)
        (if state.origin
          1
          0)
        (if (> state.build-id 0)
          1
          0))]
    [out : (__tl_dyn-array n.NativeLinkEvent)
      (__tl_make-array n.NativeLinkEvent total)]
    [at : i64 0]
    (set! (array-ref out at) (relro-default))
    (+= at 1)
    (for [i (iterator.range 0 rpath-count)]
      (let
        [dir : String (svec.get (& state.rpaths) i "")]
        [path : n.NativePathRef
          (n.NativePathRef
            "external"
            dir
            (n.SharedObjectFile)
            (n.UnspecifiedContent))]
        (set!
          (array-ref out at)
          (n.NativeLinkEvent
            (cast at : u64)
            (cat.str-cat "build.rpath." (string.int->string i))
            (n.CommandLineOrigin (cast at : u64))
            (n.Control
              (if state.new-dtags
                (n.RunpathControl path)
                (n.RpathControl path)))))
        (+= at 1)))
    (when
      state.gc-sections
      (set!
        (array-ref out at)
        (n.NativeLinkEvent
          (cast at : u64)
          "build.section-gc"
          (n.CommandLineOrigin (cast at : u64))
          (n.Control (n.SectionGcControl (n.CollectUnusedSections)))))
      (+= at 1))
    (when
      state.origin
      (set!
        (array-ref out at)
        (n.NativeLinkEvent
          (cast at : u64)
          "build.z-origin"
          (n.CommandLineOrigin (cast at : u64))
          (n.ExternalArgument (n.ExternalCompatibilityArg "-z origin"))))
      (+= at 1))
    (cond
      [(= state.build-id 1)
        (set!
          (array-ref out at)
          (n.NativeLinkEvent
            (cast at : u64)
            "build.build-id"
            (n.CommandLineOrigin (cast at : u64))
            (n.Control
              (n.DebugControl
                (n.DebugPolicy (n.NoDebug) (n.ContentBuildId) (n.NoPdb) true)))))]
      [(= state.build-id 2)
        (set!
          (array-ref out at)
          (n.NativeLinkEvent
            (cast at : u64)
            "build.build-id"
            (n.CommandLineOrigin (cast at : u64))
            (n.ExternalArgument
              (n.ExternalCompatibilityArg "--build-id=sha256"))))]
      [else unit])
    out))

;; `-l` searches the declared search paths (including `-L` from `--link-arg`),
;; then `library-path` (the dispatch-time LIBRARY_PATH, as the C driver
;; appended it to its own library search path), then the profile's search
;; roots.
(define (link-inputs
  [s : (& s SealedProfile)]
  [debug? : bool]
  [rows : (& nlf.NativeLinkFacts)]
  [library-path : (& str)]) : PlanResult
  (let
    [inputs : Inputs
      (Inputs driver.max-link-bytes (sources.new) -1 -1 (sources.new) -1)]
    [digests (svec.new)]
    [dirs : svec.Vec (nlf.native-link-search-paths rows)]
    [listed : svec.Vec (env.path-split-with-separator-vec library-path ":")]
    [state : LinkArgState
      (LinkArgState false false false false true false 0 0 (svec.new))]
    (try (collect-raw-search-dirs! rows (&mut dirs)))
    (for [i (iterator.range 0 (svec.len (& listed)))]
      (let
        [dir : String (svec.get (& listed) i "")]
        (unless (string.eq (& dir) "") (svec.push-ref! (&mut dirs) dir))))
    (for [i (iterator.range 0 (array-length s.profile.search-roots))]
      (let
        [root : (& s n.ProfileSearchRoot)
          (& (array-ref s.profile.search-roots i))]
        (svec.push-ref!
          (&mut dirs)
          (host-path
            s
            (&
              (n.NativePathRef
                (string.copy (& root.root-id))
                (string.copy (& root.relative))
                (n.ObjectFile)
                (n.UnspecifiedContent)))))))
    (try (profile-rows! (&mut inputs) s 0))
    (set! inputs.object inputs.direct.len)
    (sources.push-ref!
      (&mut inputs.direct)
      (driver.Source
        ""
        false
        (driver.SourceData.Err "program object not assembled")))
    ;; The rows form one group, so an archive may need a library named before
    ;; it. `--as-needed` and `-Bstatic` hold for the rows after them;
    ;; `--no-undefined` / `-z defs` is an executable's own rule.
    (set! inputs.group-start inputs.direct.len)
    (for [row (& rows.rows)]
      (let
        [value : String (string.copy (& row.value))]
        (match (& row.kind)
          [(Library)
            (try
              (resolve-library-arg!
                (&mut inputs)
                (& dirs)
                (& s.profile)
                (& value)
                state.as-needed
                state.static-only
                "--link-lib"))]
          [(Archive)
            (let
              [index (pa.find (& rows.archives) (& value))]
              (if (< index 0)
                (try (read-direct! (&mut inputs) value state.as-needed))
                (match (link_input.read-archive
                  (& rows.archives)
                  (& value)
                  (math.i64-min
                    inputs.remaining
                    (driver.input-limit driver.kind-archive)))
                  [(Ok bytes)
                    (-= inputs.remaining (byte_buf.len (& bytes)))
                    (while (< digests.len inputs.direct.len)
                      (svec.push-ref! (&mut digests) ""))
                    (svec.push-ref!
                      (&mut digests)
                      (string.copy
                        (& (array-ref rows.archives.items.slots index).digest)))
                    (sources.push-ref!
                      (&mut inputs.direct)
                      (driver.Source
                        value
                        state.as-needed
                        (driver.Binary bytes driver.kind-archive)))]
                  [(Limit)
                    (return
                      (Err
                        (cat.str-cat
                          value
                          ": archive exceeds link input budget")))]
                  [(Failure why) (return (Err why))])))]
          [(RawArg)
            (try
              (apply-raw-arg!
                (&mut inputs)
                (& dirs)
                (& s.profile)
                (&mut state)
                value))]
          [_ unit])))
    (when
      (> state.group-depth 0)
      (return
        (Err "--link-arg: unclosed --start-group without matching --end-group")))
    (set! inputs.group-end inputs.direct.len)
    (try (profile-rows! (&mut inputs) s 1))
    (try (profile-rows! (&mut inputs) s 2))
    ;; The profile's shared objects and loader, which DT_NEEDED may name.
    (for [i (iterator.range 0 (array-length s.profile.files))]
      (let
        [file : (& s n.ProfileFile) (& (array-ref s.profile.files i))]
        (match file.path.kind
          [(or (n.SharedObjectFile) (n.RuntimeFile))
            (let
              [path : String (host-path s (& file.path))]
              (unless
                (or
                  (>= (path-index (& inputs.direct) (& path)) 0)
                  (>= (path-index (& inputs.named) (& path)) 0))
                (let
                  [source (driver.read-source path (&mut inputs.remaining))]
                  (match (& source.data)
                    [(Err why) (return (Err (string.copy why)))]
                    [_ (sources.push-ref! (&mut inputs.named) source)]))))]
          [_ unit])))
    (let
      [external? : bool
        (or (> (svec.len (& state.rpaths)) 0) state.origin (= state.build-id 2))]
      (Ok
        (Plan
          (driver.Request
            (bind.Policy
              (bind.DynamicExec)
              false
              true
              (if state.export-dynamic
                (bind.ExportAll)
                (bind.ExportReferenced))
              (__tl_make-array String 0))
            (n.NativeLinkSemanticInput
              (n.NativeLinkManifest
                (cast 1 : u32)
                (cast 0 : u32)
                (n.LinuxX86_64)
                (string.copy (& s.profile.target-triple))
                (n.SysVAMD64)
                (n.DynamicExecutable)
                "typelisp.build"
                (n.ProfileIdentity
                  (string.copy (& s.profile.id))
                  s.profile.version
                  (n.ContentIdentity (cast 1 : u32) (make-array u8 32)))
                (if external?
                  (n.ExplicitExternalCompatibility)
                  (n.HermeticInputs))
                (__tl_make-array n.LogicalRoot 0)
                (manifest-events (& state)))
              (n.clone-native-toolchain-profile (& s.profile)))
            inputs.direct
            inputs.group-start
            inputs.group-end
            inputs.named
            "_start"
            (if debug?
              inputs.object
              -1))
          digests
          inputs.object
          inputs.remaining)))))

;; Hardening policy (C282): a native dynamic executable has RELRO unless its
;; profile explicitly says norelro, so it never has less hardening than the
;; host `cc` link it replaces, whose GNU ld applies `-z relro` by default. A v1
;; profile cannot say norelro (discovery rejects `-z norelro`); an off row only
;; means the driver left RELRO to the linker's default. The loader writes
;; RELRO as full RELRO, with BIND_NOW.
(define (relro-default) : n.NativeLinkEvent
  (n.NativeLinkEvent
    (cast 0 : u64)
    "build.hardening.relro"
    (n.CommandLineOrigin (cast 0 : u64))
    (n.Control
      (n.HardeningControl
        (n.HardeningRow
          (n.Relro)
          (n.Required)
          "typelisp.native-link.hardening.v1"
          (string.copy (& n.elf-full-relro-contract)))))))

;; Gate-only (scripts/verify-elf-dynamic-image.sh): when this variable names
;; a path prefix, a successful link also keeps its object as `<prefix>.o` and
;; writes the GNU ld arguments of its ordered inputs to `<prefix>.link-inputs`,
;; one per line, so the gate links the same inputs with ld.lld.
(define link-inputs-variable : String
  "TYPELISP_TEST_LINK_INPUTS")

(define (write-link-inputs!
  [prefix : (& str)]
  [obj : (& byte_buf.ByteBuf)]
  [inputs : (& driver.Request)]
  [object : i64]) : LinkResult
  (let
    [copy : String (cat.str-cat (string.copy prefix) ".o")]
    [text : String ""]
    (match (io.try-write-file (& copy) (byte_buf.as-bytes obj))
      [(ErrIoUnit why) (return (Err (io.error-message why)))]
      [(OkIoUnit) unit])
    (for [i (iterator.range 0 inputs.inputs.len)]
      (let
        [as-needed (array-ref inputs.inputs.slots i).as-needed]
        [group : bool (< inputs.group-start inputs.group-end)]
        (when
          (and group (= i inputs.group-start))
          (set! text (cat.str-cat text "--start-group\n")))
        (when as-needed (set! text (cat.str-cat text "--as-needed\n")))
        (set!
          text
          (cat.str-cat
            text
            (if (= i object)
              (string.copy (& copy))
              (string.copy (& (array-ref inputs.inputs.slots i).path)))
            "\n"))
        (when as-needed (set! text (cat.str-cat text "--no-as-needed\n")))
        (when
          (and group (= (+ i 1) inputs.group-end))
          (set! text (cat.str-cat text "--end-group\n")))))
    (match (io.try-write-file
      (& (cat.str-cat (string.copy prefix) ".link-inputs"))
      (byte_buf.str-as-bytes (& text)))
      [(ErrIoUnit why) (Err (io.error-message why))]
      [(OkIoUnit) (Ok)])))

;: Supply the assembled object and consume the resolved files once.
(define (link! [plan : (&mut Plan)] [obj : (& str)] [out : (& str)]) : LinkResult
  (let
    [source (driver.read-source (string.copy obj) (&mut plan.remaining))]
    [prefix (env.var-value link-inputs-variable)]
    ;; Only the oracle keeps a copy after selection consumes the object.
    [saved (byte_buf.new)]
    (unless
      (string.eq (& prefix) "")
      (match (& source.data)
        [(Binary bytes _)
          (set! saved (byte_buf.from-bytes (byte_buf.as-bytes bytes)))]
        [_ unit]))
    (set! (array-ref plan.request.inputs.slots plan.object) source)
    (let
      [image (try (driver.link (&mut plan.request)))]
      [bytes (byte_buf.from-array image.bytes)]
      (try (static_elf.publish out (byte_buf.as-bytes (& bytes)))))
    ;; The image is published. A sidecar failure only warns.
    (unless
      (string.eq (& prefix) "")
      (match (write-link-inputs!
        (& prefix)
        (& saved)
        (& plan.request)
        plan.object)
        [(Err why)
          (let
            [warning
              (cat.str-cat
                "warning: "
                (& link-inputs-variable)
                " sidecar not written: "
                why
                "\n")]
            (io.stderr-write (byte_buf.str-as-bytes (& warning))))]
        [_ unit]))
    (Ok)))