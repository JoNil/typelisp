;; A valid record digest and canonical frame do not establish that the entry
;; belongs to the explicit import store.
(import native_link_manifest_types as n)
(import native_link_manifest_profiles as profiles)
(import native_link_manifest_core as core)
(import native_link_manifest_codec as codec)
(import toolchain_profile_store as store)
(import toolchain_profile_show as show)
(import toolchain_profile_revalidate as rv)
(import toolchain_profile_windows_import_core as wi)
(import toolchain_profile_windows_import_tests as fixture)
(import stdlib.byte_buf)
(import stdlib.clone)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat)
(import stdlib.test)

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
    [path (store.entry-path (& dir) (& profile.id) (& mode))]
    [key (store.import-key (& profile.id) (& mode))]
    [limits (core.default-limits)]
    [frame
      (match (codec.encode-profile-record profile (& limits.wire))
        [(NativeBytes bytes) bytes]
        [_ (io.panic "cannot encode fixture")])]
    [saved
      (match (store.save! (& path) (& key) (& frame) bindings)
        [(SaveFailed why) why]
        [(Saved) "listed"]
        [_ "unchanged"])]
    ;; Bypass save admission with an independently checksummed record, using
    ;; the matching key and file name even for the deliberately false modes.
    [record (store.encode-record (& key) (& frame) bindings)]
    (test.assert-true
      (io.result-unit-ok?
        (io.try-write-file (& path) (byte_buf.as-bytes (& record))))
      "write resealed fixture")
    (let
      [actual
        (match (show.show-record (& dir) (& path) true false)
          [(ShowError why) why]
          [(ShowProfile _ _) "listed"])]
      (test.assert-true
        (io.result-unit-ok? (fs.try-remove-file (& path)))
        "remove record")
      (test.assert-true
        (io.result-unit-ok? (fs.try-remove-dir (& dir)))
        "remove directory")
      (test.assert-true
        (string.eq (& actual) (& expected))
        (str_cat.str-cat "show " (string.copy (& profile.id)) ": " actual))
      (test.assert-true
        (string.eq (& saved) (& expected))
        (str_cat.str-cat "save " (string.copy (& profile.id)) ": " saved)))))

(define (check-entry [id : String] [mode : String] [expected : String]) : unit
  (let
    [profile (profiles.freestanding-profile (n.LinuxX86_64))]
    [bindings
      (rv.ToolchainRootBindings
        rv.bindings-version
        (__tl_make-array n.NativeRootBinding 0))]
    (set! profile.id id)
    (set! profile.outputs (__tl_make-array (n.PieExecutable)))
    (check-record (& profile) (& bindings) mode expected)))

(test
  toolchain-show-checks-mode-and-import-key
  (check-entry "linux.pie" "pie" "listed")
  (check-entry "linux.unknown" "unknown" "unknown profile mode")
  (check-entry "linux.static" "static" "unknown profile mode")
  (check-entry "linux.pie" "static" "import key differs")
  (check-entry "linux.pie" "pie.extra" "import key differs"))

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