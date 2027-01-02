;; A valid record digest and canonical frame do not establish that the entry
;; belongs to the explicit import store.
(import native_link_manifest_types as n)
(import native_link_manifest_core as core)
(import native_link_manifest_codec as codec)
(import toolchain_profile_cli as cli)
(import toolchain_profile_store as store)
(import build_artifact_generation as gen)
(import toolchain_profile_store_tests as store_fixture)
(import toolchain_profile_show as show)
(import toolchain_profile_revalidate as rv)
(import toolchain_profile_linux_import as li)
(import tests.toolchain_profile_linux_import_tests as linux-fixture)
(import toolchain_profile_windows_discovery as windows)
(import toolchain_profile_windows_import_core as wi)
(import toolchain_profile_windows_import_tests as fixture)
(import stdlib.clone)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat)
(import stdlib.test)
(import stdlib.vector)
(import (vector.vector String) as svec)

(define (check-record
  [profile : (& n.NativeToolchainProfile)]
  [bindings : (& rv.ToolchainRootBindings)]
  [mode : String]
  [expected : String]) : unit
  (let
    [dir
      (match (fs.try-create-temp-dir "typelisp-show")
        [(OkIoString path) path]
        [(ErrIoString why) (io.panic (io.error-message why))])]
    [path (store.head-path (& dir) (& profile.id) (& mode))]
    [key (store.import-key (& profile.id) (& mode))]
    [limits (core.default-limits)]
    [frame
      (match (codec.encode-profile-record profile (& limits.wire))
        [(NativeBytes bytes) bytes]
        [_ (io.panic "cannot encode fixture")])]
    [saved
      (match (store.save!
        (& dir)
        (& profile.id)
        (& mode)
        (& key)
        (& frame)
        bindings
        ""
        true
        (gen.no-faults))
        [(or (SaveFailed why) (Conflict why)) why]
        [(Saved) "listed"]
        [_ "unchanged"])]
    [listed? (io.file-exists? (string.copy (& path)))]
    ;; Bypass save admission with an independently checksummed generation,
    ;; using the matching key and file name even for the deliberately false
    ;; modes.
    [fixture
      (store_fixture.Fixture
        (string.copy (& profile.id))
        (string.copy (& mode))
        (string.copy (& key))
        frame
        (rv.ToolchainRootBindings
          rv.bindings-version
          (rv.copy-roots (& bindings.roots))))]
    [generation (store_fixture.plant! (& dir) (& fixture))]
    (test.assert-true
      (= listed? (string.eq (& expected) "listed"))
      "only a valid import is published")
    (let
      [decoded
        (match (store.load-generation (& dir) (& generation) (& key))
          [(Stale why) why]
          [(Loaded _) "listed"])]
      [actual
        (match (show.show-record (& dir) (& path) true false)
          [(ShowError why) why]
          [(ShowProfile _ _) "listed"])]
      (store_fixture.remove-tree (& dir))
      (test.assert-true
        (string.eq (& decoded) (& expected))
        (str_cat.str-cat "decode " (string.copy (& profile.id)) ": " decoded))
      (test.assert-true
        (string.eq (& actual) (& expected))
        (str_cat.str-cat "show " (string.copy (& profile.id)) ": " actual))
      (test.assert-true
        (string.eq (& saved) (& expected))
        (str_cat.str-cat "save " (string.copy (& profile.id)) ": " saved)))))

;; Break one seal at a time, including files outside the current mode's
;; schedule. A missing file identity is the importer's rejection; an
;; unsupported algorithm is the common validator's, under the path's field.
;; Tool identities are mandatory fields, so version zero exercises the
;; missing identity and version two an unsupported algorithm.
(define (check-inventory
  [original : (& n.NativeToolchainProfile)]
  [bindings : (& rv.ToolchainRootBindings)]
  [mode : (& str)]) : unit
  (let
    [profile (n.clone-native-toolchain-profile original)]
    (for [i (iterator.range 0 (array-length (& original.files)))]
      (set! (array-ref profile.files i).path.content (n.UnspecifiedContent))
      (check-record
        (& profile)
        bindings
        (string.copy mode)
        "profile.files.content")
      (set!
        (array-ref profile.files i).path.content
        (n.ExactContent (n.ContentIdentity (cast 2 : u32) (make-array u8 32))))
      (check-record
        (& profile)
        bindings
        (string.copy mode)
        "profile.files.path")
      (set!
        (array-ref profile.files i).path.content
        (clone.deep (array-ref original.files i).path.content)))
    (for [i (iterator.range 0 (array-length (& original.tools)))]
      (for [variant (iterator.range 0 2)]
        (set!
          (array-ref profile.tools i).content.algorithm-version
          (cast (* 2 variant) : u32))
        (check-record
          (& profile)
          bindings
          (string.copy mode)
          "profile.tools.content"))
      (set!
        (array-ref profile.tools i).content.algorithm-version
        (cast 1 : u32)))
    ;; A dynamic Linux mode names its sealed loader again as the interpreter.
    (let
      [saved : n.NativeToolchainProfile
        (n.clone-native-toolchain-profile original)]
      (match (& saved.interpreter)
        [(n.ExplicitInterpreter path)
          (for [variant (iterator.range 0 2)]
            (set!
              profile.interpreter
              (n.ExplicitInterpreter
                (n.NativePathRef
                  (string.copy (& path.root-id))
                  (string.copy (& path.relative))
                  (n.SharedObjectFile)
                  (if (= variant 0)
                    (n.UnspecifiedContent)
                    (n.ExactContent
                      (n.ContentIdentity (cast 2 : u32) (make-array u8 32)))))))
            (check-record
              (& profile)
              bindings
              (string.copy mode)
              (if (= variant 0)
                "profile.interpreter.content"
                "profile.interpreter")))]
        [_ unit])
      (set! profile.interpreter saved.interpreter))
    (set! profile.version (cast 0 : u32))
    (check-record
      (& profile)
      bindings
      (string.copy mode)
      "profile.identity.version")
    (set! profile.version original.version)
    (set! (array-ref profile.roots 0).id "unbound")
    (check-record
      (& profile)
      bindings
      (string.copy mode)
      "invalid import roots")
    (set! profile.roots (clone.deep original.roots))
    (set! (array-ref profile.tools 0).relative "../tool")
    (check-record (& profile) bindings (string.copy mode) "invalid-path")
    (set! profile.tools (clone.deep original.tools))
    (set!
      (array-ref profile.tools 0).id
      (string.copy (& (array-ref original.files 0).id)))
    (check-record
      (& profile)
      bindings
      (string.copy mode)
      "invalid import tool roles")
    (set! profile.tools (clone.deep original.tools))
    (set! (array-ref profile.tools 0).size (cast -1 : u64))
    (check-record
      (& profile)
      bindings
      (string.copy mode)
      "invalid import tool roles")))

;; Remove each role in isolation. Keep all mandatory roles present when
;; duplicating the assembler under a second, distinct tool id.
(define (check-tools
  [original : (& n.NativeToolchainProfile)]
  [bindings : (& rv.ToolchainRootBindings)]
  [mode : (& str)]
  [windows? : bool]) : unit
  (let
    [profile (n.clone-native-toolchain-profile original)]
    [count (array-length (& original.tools))]
    (test.assert-true (= count 4) "fixture has all four tool roles")
    (check-inventory original bindings mode)
    (for [i (iterator.range 0 count)]
      (match (array-ref original.tools i).role
        [(n.DriverRole)
          (set! (array-ref profile.tools i).role (n.AssemblerRole))]
        [_ unit]))
    (check-record
      (& profile)
      bindings
      (string.copy mode)
      "invalid import tool roles")
    (for [i (iterator.range 0 count)]
      (let
        [optional?
          (match (array-ref original.tools i).role
            [(n.DriverRole) true]
            [(n.AssemblerRole) windows?]
            [_ false])]
        (set! profile.tools (__tl_make-array n.ProfileTool (- count 1)))
        (for [j (iterator.range 0 (- count 1))]
          (set!
            (array-ref profile.tools j)
            (clone.deep
              (array-ref
                original.tools
                (if (< j i)
                  j
                  (+ j 1))))))
        (check-record
          (& profile)
          bindings
          (string.copy mode)
          (if optional?
            "listed"
            "invalid import tool roles"))))))

(test
  toolchain-show-checks-mode-and-import-key
  (let
    [req (linux-fixture.fake-request false)]
    [bound (linux-fixture.fake-binding (& req) (cfg windows "C:/sdk" "/sdk"))]
    [bindings
      (rv.ToolchainRootBindings
        rv.bindings-version
        (rv.copy-roots (& bound.roots)))]
    [result
      (linux-fixture.imported (li.import-linux-profiles (& req) (& bound)))]
    (match (& (array-ref result.modes 2).status)
      [(ModeProfile original _ _)
        (check-record original (& bindings) "pie" "listed")
        (check-record original (& bindings) "static" "import key differs")
        (check-record original (& bindings) "pie.extra" "import key differs")
        (let
          [profile (clone.deep (deref original))]
          (set! profile.id "linux.unknown")
          (check-record
            (& profile)
            (& bindings)
            "unknown"
            "unknown profile mode")
          (set! profile.id "linux.static")
          (check-record
            (& profile)
            (& bindings)
            "static"
            "unknown profile mode"))
        (check-tools original (& bindings) "pie" false)]
      [_ (io.panic "missing Linux PIE profile")])))

(test
  toolchain-store-rejects-ordinary-windows-frame
  (let
    [req (fixture.request false)]
    [bound (fixture.binding (& req) (cfg windows "C:/sdk/" "/sdk/"))]
    [bindings
      (rv.ToolchainRootBindings
        rv.bindings-version
        (rv.copy-roots (& bound.roots)))]
    [variants (array true false)]
    (for [seal? (& variants)]
      (match (wi.import-request (& req) (& bound) (deref seal?))
        [(OkWindowsImport result)
          (match (& (array-ref result.profiles 0).status)
            [(WindowsProfile profile _ _)
              (check-record
                profile
                (& bindings)
                "md.console"
                (if (deref seal?)
                  "listed"
                  "invalid import tool roles"))]
            [_ (io.panic "missing Windows MD profile")])]
        [_ (io.panic "cannot import Windows fixture")]))))

(test
  toolchain-store-checks-windows-crt
  (let
    [req (fixture.request true)]
    [bound (fixture.binding (& req) (cfg windows "C:/sdk/" "/sdk/"))]
    [bindings
      (rv.ToolchainRootBindings
        rv.bindings-version
        (rv.copy-roots (& bound.roots)))]
    [outcome (wi.import-request (& req) (& bound) true)]
    (match (& outcome)
      [(OkWindowsImport result)
        (for [crt (iterator.range 0 4)]
          (match (& (array-ref result.profiles (* crt wi.output-count)).status)
            [(WindowsProfile original _ _)
              (when
                (= crt 0)
                (check-tools original (& bindings) "md.console" true))
              (let
                [profile (clone.deep (deref original))]
                [mode (wi.profile-mode crt 0)]
                [other-crt (% (+ crt 2) 4)]
                [other (wi.profile-mode other-crt 0)]
                (check-record
                  (& profile)
                  (& bindings)
                  (string.copy (& mode))
                  "listed")
                ;; In particular, claim mt.console with the MD startup and libraries.
                (set!
                  profile.id
                  (str_cat.str-cat "vs2022." (string.copy (& other))))
                (check-record
                  (& profile)
                  (& bindings)
                  (string.copy (& other))
                  "unknown profile mode")
                ;; Changing the startup tag alone still leaves the other mode's libraries.
                (set!
                  profile.startup
                  (n.CrtStartup
                    (string.copy (& (array-ref wi.library-stems other-crt)))))
                (check-record
                  (& profile)
                  (& bindings)
                  other
                  "unknown profile mode")
                (set! profile.id (string.copy (& original.id)))
                (set! profile.startup (n.ProfileStartup))
                (check-record
                  (& profile)
                  (& bindings)
                  mode
                  "unknown profile mode"))]
            [_ (io.panic "missing CRT profile")]))]
      [_ (io.panic "cannot import CRT fixture")])))

;: The fake Windows import with its roots beneath `prefix`.
(define (windows-import [prefix : String]) : windows.WindowsImport
  (let
    [req (fixture.request true)]
    [bound (fixture.binding (& req) prefix)]
    [outcome (wi.import-request (& req) (& bound) true)]
    (windows.WindowsImport req bound outcome 0 (cast 0 : u64))))

;: Every head of the store `dir`, as the commands observe them.
(define (heads [dir : (& str)]) : String
  (let
    [observed (store.observe dir)]
    [out : String ""]
    (for [i (iterator.range 0 (svec.len (& observed.heads)))]
      (set!
        out
        (str_cat.str-cat
          out
          (svec.get (& observed.names) i "")
          "="
          (svec.get (& observed.heads) i "")
          " ")))
    out))

;; A command observes the store's heads when it starts. An import committed
;; while it still discovers is a conflict: the store step changes nothing.
(test
  toolchain-store-conflicts-with-commit-during-discovery
  (let
    [dir (store_fixture.temp-store)]
    [value (windows-import (cfg windows "C:/sdk/" "/sdk/"))]
    [concurrent (windows-import (cfg windows "C:/moved/" "/moved/"))]
    [observed (store.observe (& dir))]
    (test.assert-true
      (cli.store-windows (& concurrent) (& dir) (& (store.observe (& dir))))
      "the import committed during discovery")
    (let
      [committed (heads (& dir))]
      [generations (store_fixture.listing (& (store.generations-dir (& dir))))]
      (test.assert-true
        (not (cli.store-windows (& value) (& dir) (& observed)))
        "the command's own import conflicts")
      (test.assert-true
        (string.eq (& (heads (& dir))) (& committed))
        "every head stays")
      (test.assert-true
        (string.eq
          (& (store_fixture.listing (& (store.generations-dir (& dir)))))
          (& generations))
        "no generation is added")
      (test.assert-true
        (cli.store-windows (& value) (& dir) (& (store.observe (& dir))))
        "a fresh observation stores"))
    (store_fixture.remove-tree (& dir))))