;; The link schedule, origins and byte identity of lowered native link facts.
;; Nothing here reads a file or runs a tool.
(import package_archive as pa)
(import cli_event_core as events)
(import external_link_plan_test_support as plans)
(import native_link_facts as nlf)
(import native_link_lower as lower)
(import native_link_manifest_builder as builder)
(import native_link_manifest_codec as codec)
(import native_link_manifest_profiles as profiles)
(import native_link_manifest_records as records)
(import native_link_manifest_types as n)
(import stdlib.byte_buf)
(import stdlib.hashmap)
(import stdlib.iterator)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.test)
(import stdlib.vector)
(import (hashmap.hashmap String i64) as root_map)
(import (vector.vector n.NativeRootBinding core) as roots_vec)

(define (number [value : u64]) : String
  (string.int->string (cast value : i64)))

(define (path-text [path : (& n.NativePathRef)]) : String
  (str_cat.str-cat (& path.root-id) "/" (& path.relative)))

;; The payload of one event, or "" for a control.
(define (payload-text [payload : (& n.NativeEventPayload)]) : String
  (match payload
    [(n.FileInput path) (str_cat.str-cat "file " (path-text path))]
    [(n.LibraryLookup name) (str_cat.str-cat "lib " (string.copy name))]
    [(n.SearchRoot root) (str_cat.str-cat "dir " (string.copy root))]
    [(n.ExternalArgument arg)
      (str_cat.str-cat "arg " (string.copy (& arg.argv-element)))]
    [(n.ResourceInput path) (str_cat.str-cat "res " (path-text path))]
    [(n.ProfileFileInput _ path _)
      (str_cat.str-cat "profile " (path-text path))]
    [(n.BeginGroup _) "begin"]
    [(n.EndGroup _) "end"]
    [_ ""]))

(define (origin-text [origin : (& n.NativeLinkProvenance)]) : String
  (match origin
    [(n.CommandLineOrigin index) (str_cat.str-cat "cli " (number index))]
    [(n.SourceOrigin _ module declaration span)
      (str_cat.str-cat
        "extern "
        (string.copy module)
        " "
        (string.copy declaration)
        " "
        (number span.start-line)
        ":"
        (number span.start-col)
        "-"
        (number span.end-line)
        ":"
        (number span.end-col))]
    [(n.PackageOrigin manifest package field index)
      (str_cat.str-cat
        (path-text manifest)
        " "
        (string.copy package)
        " "
        (string.copy field)
        " "
        (number index))]
    [(n.DependencyOrigin from to manifest field index)
      (str_cat.str-cat
        (string.copy from)
        " -> "
        (string.copy to)
        " "
        (path-text manifest)
        " "
        (string.copy field)
        " "
        (number index))]
    [(n.ArtifactOrigin _ export index)
      (str_cat.str-cat (string.copy export) " " (number index))]
    [(n.ProfileRowOrigin _ row index)
      (str_cat.str-cat (string.copy row) " " (number index))]
    [(n.CompilerRuntimeOrigin name index)
      (str_cat.str-cat (string.copy name) " " (number index))]
    [_ "?"]))

;; One line for each event that is not a control.
(define (schedule-text [lowered : (& lower.Lowered)]) : String
  (let
    [out : String ""]
    (for [i (iterator.range 0 (array-length lowered.input.manifest.events))]
      (let
        [event (& (array-ref lowered.input.manifest.events i))]
        [payload : String (payload-text (& event.payload))]
        (unless
          (string.eq (& payload) "")
          (set!
            out
            (str_cat.str-cat
              out
              payload
              " | "
              (origin-text (& event.provenance))
              "\n")))))
    out))

(define (lowered
  [facts : (& nlf.NativeLinkFacts)]
  [profile : n.NativeToolchainProfile]
  [output : n.NativeOutputKind]
  [object : (& str)]) : lower.Lowered
  (match (lower.lower
    facts
    profile
    output
    (& (__tl_make-array (string.copy object))))
    [(Ok value) value]
    [(Err why)
      (test.assert-true false why)
      (string.tl_oob_abort)]))

(define (c-profile) : n.NativeToolchainProfile
  (plans.c-profile
    false
    (n.DynamicExecutable)
    (& (plans.fake-seals (n.ExactContent (plans.identity 5))))
    (plans.no-profile-tools)))

(define (linked [facts : (& nlf.NativeLinkFacts)] [object : (& str)]) : lower.Lowered
  (lowered facts (c-profile) (n.DynamicExecutable) object))

(define (bytes-of [value : (& lower.Lowered)]) : (__tl_dyn-array u8)
  (let
    [limits (lower.lower-limits)]
    (match (records.encode-manifest-record
      (& value.input.manifest)
      (& limits.wire))
      [(codec.NativeBytes data) data]
      [_ (string.tl_oob_abort)])))

(define (same-bytes? [a : (& lower.Lowered)] [b : (& lower.Lowered)]) : bool
  (codec.bytes-equal? (& (bytes-of a)) (& (bytes-of b))))

(define (expect-text [actual : String] [want : (& str)] [what : (& str)]) : unit
  (test.assert-true
    (string.eq (& actual) want)
    (str_cat.str-cat (string.copy what) ":\n" actual)))

(define (add!
  [facts : (&mut nlf.NativeLinkFacts)]
  [kind : nlf.NativeLinkKind]
  [value : String]
  [origin : nlf.NativeLinkOrigin]) : unit
  (nlf.native-link-facts-add! facts kind (& value) origin))

;; A package's rows as the build appends them: each scope's libraries, search
;; paths and raw arguments, all targets first.
(define (add-package!
  [facts : (&mut nlf.NativeLinkFacts)]
  [root : (& str)]
  [name : (& str)]
  [windows? : bool]) : unit
  (let
    [dir : String (str_cat.str-cat (string.copy root) "/" (string.copy name))]
    [manifest : String (str_cat.str-cat (& dir) "/typelisp.pkg")]
    (for [scope (iterator.range 0 2)]
      (for [k (iterator.range 0 3)]
        (let
          [prefix : String
            (cond [(= scope 0) "all"] [windows? "win"] [else "lin"])]
          (add!
            facts
            (match k
              [0 (nlf.NativeLinkKind.Library)]
              [1 (nlf.NativeLinkKind.SearchPath)]
              [_ (nlf.NativeLinkKind.RawArg)])
            (match k
              [0 (str_cat.str-cat prefix "lib")]
              [1 (str_cat.str-cat (& dir) "/" prefix)]
              [_ (str_cat.str-cat "-" prefix)])
            (nlf.NativeLinkOrigin.Package
              (string.copy name)
              (string.copy (& manifest))
              (cond
                [(= scope 0) (nlf.NativeLinkPlatform.AllTargets)]
                [windows? (nlf.NativeLinkPlatform.WindowsOnly)]
                [else (nlf.NativeLinkPlatform.LinuxOnly)])
              0)))))))

(define (add-dependency!
  [facts : (&mut nlf.NativeLinkFacts)]
  [root : (& str)]
  [name : (& str)]) : unit
  (add!
    facts
    (nlf.NativeLinkKind.Archive)
    (str_cat.str-cat
      (string.copy root)
      "/"
      (string.copy name)
      "/out/lib"
      (string.copy name)
      ".a")
    (nlf.NativeLinkOrigin.DependencyArchive
      (string.copy name)
      (str_cat.str-cat
        (string.copy root)
        "/"
        (string.copy name)
        "/typelisp.pkg")))
  (add-package! facts root name false))

(define (add-cli!
  [facts : (&mut nlf.NativeLinkFacts)]
  [kind : nlf.NativeLinkKind]
  [option : (& str)]
  [value : (& str)]
  [argv : i64]) : unit
  (add!
    facts
    kind
    (string.copy value)
    (nlf.NativeLinkOrigin.Cli (string.copy option) argv)))

;; Interleaved `extern` rows of two modules.
;; A row on `line`, or no span for 0.
(define (span [line : i64]) : n.SourceSpan
  (let
    [at : u64 (cast line : u64)]
    (if (= line 0)
      (n.SourceSpan at at at at)
      (n.SourceSpan at (cast 5 : u64) at (cast 20 : u64)))))

(define (add-externs! [facts : (&mut nlf.NativeLinkFacts)] [root : (& str)]) : unit
  (let
    [main : String (str_cat.str-cat (string.copy root) "/app/src/main.tl")]
    [util : String (str_cat.str-cat (string.copy root) "/app/src/net/u_1.tl")]
    (add!
      facts
      (nlf.NativeLinkKind.RawArg)
      "-first"
      (nlf.NativeLinkOrigin.Extern "" "f" (string.copy (& main)) "" (span 3)))
    (add!
      facts
      (nlf.NativeLinkKind.Library)
      "x"
      (nlf.NativeLinkOrigin.Extern "" "f" (string.copy (& main)) "" (span 6)))
    (add!
      facts
      (nlf.NativeLinkKind.SearchPath)
      (str_cat.str-cat (string.copy root) "/app/src/net/native/lib")
      (nlf.NativeLinkOrigin.Extern
        ""
        "g"
        (string.copy (& util))
        "src.net"
        (span 9)))
    (add!
      facts
      (nlf.NativeLinkKind.Library)
      "x"
      (nlf.NativeLinkOrigin.Extern "" "g" util "src.net" (span 12)))))

(define (runtime-archive! [facts : (&mut nlf.NativeLinkFacts)]) : unit
  (add!
    facts
    (nlf.NativeLinkKind.Archive)
    "/sysroot/lib/libstdlib.a"
    (nlf.NativeLinkOrigin.Undeclared)))

(define (package-facts [root : (& str)] [windows? : bool]) : nlf.NativeLinkFacts
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (set! facts.root-package "app")
    (set!
      facts.root-path
      (str_cat.str-cat (string.copy root) "/app/typelisp.pkg"))
    (add-package! (&mut facts) root "app" windows?)
    facts))

;; Every step of the schedule in one link. A build has either a root package
;; or link options; the lowering orders both.
(define (full-facts [root : (& str)]) : nlf.NativeLinkFacts
  (let
    [facts : nlf.NativeLinkFacts (package-facts root false)]
    (add-externs! (&mut facts) root)
    (add-dependency! (&mut facts) root "two")
    (add-dependency! (&mut facts) root "one")
    (add-cli! (&mut facts) (nlf.NativeLinkKind.RawArg) "--link-arg" "-last" 4)
    (add-cli! (&mut facts) (nlf.NativeLinkKind.Library) "--link-lib" "x" 6)
    (runtime-archive! (&mut facts))
    facts))

(include-str schedule-golden "../../tests/fixtures/native-link-lower/schedule.expected")
(include-str rows-golden "../../tests/fixtures/native-link-lower/rows.expected")

(test
  native-link-lower-schedules-every-input-class
  (let
    [value : lower.Lowered (linked (& (full-facts "/home/a")) "/tmp/x/main.o")]
    (expect-text (schedule-text (& value)) (& schedule-golden) "full schedule")
    ;; Host directories are bindings only.
    (let
      [text : String
        (byte_buf.to-string (byte_buf.from-array (bytes-of (& value))))]
      (test.assert-false
        (or
          (string.contains (& text) "/home/a")
          (string.contains (& text) "/tmp/x"))
        "no host directory in the canonical bytes"))))

(test
  native-link-lower-keeps-interleaved-and-repeated-rows
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (set! facts.root-path "app/main.tl")
    (for [round (iterator.range 0 2)]
      (add-cli!
        (&mut facts)
        (nlf.NativeLinkKind.RawArg)
        "--link-arg"
        "-same"
        (+ 3 (* round 6)))
      (add-cli!
        (&mut facts)
        (nlf.NativeLinkKind.SearchPath)
        "--link-search"
        (if (= round 0)
          "."
          "../up")
        (+ 5 (* round 6)))
      (add-cli!
        (&mut facts)
        (nlf.NativeLinkKind.Library)
        "--link-lib"
        "same"
        (+ 7 (* round 6))))
    (add!
      (&mut facts)
      (nlf.NativeLinkKind.Library)
      "same"
      (nlf.NativeLinkOrigin.Extern "" "f" "app/main.tl" "" (span 0)))
    (add!
      (&mut facts)
      (nlf.NativeLinkKind.Library)
      "same"
      (nlf.NativeLinkOrigin.Extern "" "f" "/lib/other/dep.tl" "" (span 0)))
    (expect-text
      (schedule-text (& (linked (& facts) "main.o")))
      "profile crt/crt1.o | crt 0
profile crt/crti.o | crt 1
profile gcc/crtbegin.o | crt 2
file object/main.o | native-object 0
begin | link-group 0
lib same | extern source:main.tl f 0:0-0:0
lib same | extern external f 0:0-0:0
arg -same | cli 0
dir invocation | cli 1
lib same | cli 2
arg -same | cli 3
dir invocation:..:up | cli 4
lib same | cli 5
end | link-group 1
profile gcc/crtend.o | crt 3
profile crt/crtn.o | crt 4
"
      "rows keep their order, repeats and origins")))

(test
  native-link-lower-static-archive-has-members-only
  (let
    [facts : nlf.NativeLinkFacts (full-facts "/home/a")]
    (for [windows (iterator.range 0 2)]
      (let
        [value : lower.Lowered
          (match (lower.lower
            (& facts)
            (profiles.freestanding-profile
              (if (= windows 0)
                (n.LinuxX86_64)
                (n.WindowsX86_64)))
            (n.StaticArchive)
            (& (__tl_make-array (string.copy "b.o") (string.copy "a.o"))))
            [(Ok value) value]
            [(Err why)
              (test.assert-true false why)
              (string.tl_oob_abort)])]
        [manifest (& value.input.manifest)]
        (expect-text
          (schedule-text (& value))
          "file object/b.o | native-object 0\nfile object/a.o | native-object 1\n"
          "members only")
        (test.assert-i64-eq
          (array-length manifest.events)
          18
          "members and the sixteen policy controls")
        (for [i (iterator.range 2 18)]
          (test.assert-true
            (match (& (array-ref manifest.events i).payload)
              [(n.Control (n.StartupControl (n.NoStartup))) true]
              [(n.Control (n.StartupControl _)) false]
              [(n.Control (n.EntryControl (n.NoEntry))) true]
              [(n.Control (n.EntryControl _)) false]
              [(n.Control _) true]
              [_ false])
            "archive policy has no startup, entry or runtime input"))))))

(test
  native-link-lower-bytes-follow-semantics-not-places
  (let
    [facts : nlf.NativeLinkFacts (full-facts "/home/a")]
    [base : lower.Lowered (linked (& facts) "/tmp/x/main.o")]
    (test.assert-true
      (same-bytes?
        (& base)
        (& (linked (& (full-facts "/srv/b/c")) "/var/y/main.o")))
      "checkout and staging directory")
    (test.assert-true
      (string.eq (& (array-ref base.roots 0).host-path) "/tmp/x")
      "bindings keep the staging directory")
    ;; Relative manifests, as after `cd /home/a`.
    (let
      [local : nlf.NativeLinkFacts (full-facts ".")]
      (test.assert-true
        (same-bytes? (& base) (& (linked (& local) "main.o")))
        "working directory"))
    ;; `-o x` before the link options moves their argv indices only.
    (let
      [shifted : nlf.NativeLinkFacts (full-facts "/home/a")]
      (for [i (iterator.range 0 (nlf.native-link-facts-len (& shifted)))]
        (let
          [origin : nlf.NativeLinkOrigin
            (match (& (array-ref shifted.rows.slots i).origin)
              [(Cli option index)
                (nlf.NativeLinkOrigin.Cli (string.copy option) (+ index 2))]
              [_
                (nlf.clone-native-link-origin
                  (& (array-ref shifted.rows.slots i).origin))])]
          (set! (array-ref shifted.rows.slots i).origin origin)))
      (test.assert-true
        (same-bytes? (& base) (& (linked (& shifted) "/tmp/x/main.o")))
        "an output option leaves the bytes alone"))
    ;; Each semantic change moves the bytes.
    (for [change (iterator.range 0 8)]
      (let
        [changed : nlf.NativeLinkFacts (full-facts "/home/a")]
        (match change
          [0
            (set!
              (array-ref changed.rows.slots 0).origin
              (nlf.NativeLinkOrigin.Package
                "app"
                "/home/a/app/typelisp.pkg"
                (nlf.NativeLinkPlatform.AllTargets)
                1))]
          [1
            (set!
              (array-ref changed.rows.slots 7).origin
              (nlf.NativeLinkOrigin.Extern
                ""
                "g"
                "/home/a/app/src/main.tl"
                ""
                (span 0)))]
          [2
            (set!
              (array-ref changed.rows.slots 7).origin
              (nlf.NativeLinkOrigin.Extern
                ""
                "f"
                "/home/a/app/src/other.tl"
                ""
                (span 0)))]
          [3 (set! (array-ref changed.rows.slots 4).value "/home/a/app/win")]
          [4 (set! changed.root-package "renamed")]
          [5
            (set!
              (array-ref changed.rows.slots 10).value
              "/home/a/two/libtwo.a")]
          [6
            (let
              [left : nlf.NativeLinkFact
                (nlf.clone-native-link-fact
                  (& (array-ref changed.rows.slots 6)))]
              [right : nlf.NativeLinkFact
                (nlf.clone-native-link-fact
                  (& (array-ref changed.rows.slots 7)))]
              (set! (array-ref changed.rows.slots 6) right)
              (set! (array-ref changed.rows.slots 7) left))]
          [_
            (add-cli!
              (&mut changed)
              (nlf.NativeLinkKind.Library)
              "--link-lib"
              "x"
              6)])
        (test.assert-false
          (same-bytes? (& base) (& (linked (& changed) "/tmp/x/main.o")))
          (str_cat.str-cat "semantic change " (string.int->string change)))))
    ;; Dependency order, and the profile.
    (let
      [swapped : nlf.NativeLinkFacts (package-facts "/home/a" false)]
      [ordered : nlf.NativeLinkFacts (package-facts "/home/a" false)]
      (add-dependency! (&mut swapped) "/home/a" "one")
      (add-dependency! (&mut swapped) "/home/a" "two")
      (add-dependency! (&mut ordered) "/home/a" "two")
      (add-dependency! (&mut ordered) "/home/a" "one")
      (test.assert-false
        (same-bytes?
          (& (linked (& swapped) "main.o"))
          (& (linked (& ordered) "main.o")))
        "dependency order"))
    (let
      [profile : n.NativeToolchainProfile (c-profile)]
      (set! profile.version (cast 9 : u32))
      (test.assert-false
        (same-bytes?
          (& base)
          (& (lowered (& facts) profile (n.DynamicExecutable) "/tmp/x/main.o")))
        "profile"))))

(test
  native-link-lower-activates-the-selected-target
  (let
    [linux : String
      (schedule-text (& (linked (& (package-facts "/a" false)) "main.o")))]
    [windows : String
      (schedule-text (& (linked (& (package-facts "/a" true)) "main.o")))]
    (test.assert-true
      (and
        (string.contains
          (& linux)
          "lib linlib | package.app/typelisp.pkg app linux-libraries 0")
        (string.contains
          (& windows)
          "dir package.app:win | package.app/typelisp.pkg app windows-search-paths 0")
        (not (string.contains (& linux) "windows-"))
        (not (string.contains (& windows) "linux-")))
      "each row names its target's field")))

(test
  native-link-lower-separates-equally-named-packages
  (let
    [facts : nlf.NativeLinkFacts (package-facts "/a" false)]
    (add-dependency! (&mut facts) "/b" "app")
    (test.assert-true
      (string.contains
        (& (schedule-text (& (linked (& facts) "main.o"))))
        "file package.app::2:out/libapp.a | app -> app package.app::2/typelisp.pkg archives 0")
      "a second directory gets its own root")))

(define (ids
  [windows? : bool]
  [root : (& str)]
  [base : (& str)]
  [paths : (__tl_dyn-array String)]) : String
  (let
    [l : lower.Lowering
      (lower.Lowering
        windows?
        (string.copy root)
        (builder.event-builder 1)
        (roots_vec.new)
        (root_map.new)
        (root_map.new)
        (root_map.new))]
    [out : String ""]
    (for [i (iterator.range 0 (array-length paths))]
      (set!
        out
        (str_cat.str-cat
          out
          (lower.logical-id (& l) "p" base (& (array-ref paths i)))
          " ")))
    out))

(test
  native-link-lower-ids-follow-normalized-paths
  (expect-text
    (ids
      false
      "."
      "."
      (__tl_make-array "a" "./a" "a/../a" "a//b/" "b" "../a" "../b" "." "" "/a"))
    "p:a p:a p:a p:a:b p:b p:..:a p:..:b p p external "
    "beneath the working directory")
  (expect-text
    (ids
      false
      "/co/app/"
      "/co/app/"
      (__tl_make-array
        "/co/app"
        "/co//app/./x"
        "/co/lib/x"
        "/co"
        "//co/app/x"
        "/srv/app/x"
        "/"
        "/co/application"
        "x"
        "../x"))
    "p p:x p:..:lib:x p:.. p:x external external p:..:application invocation:x invocation:..:x "
    "an absolute base")
  ;; `base` leaves the working directory, whose name no text has.
  (expect-text
    (ids
      false
      "../co/app"
      "../co/app"
      (__tl_make-array "../co/app/x" "../co/lib" "../lib" "lib" "../../lib"))
    "p:x p:..:lib p:..:..:lib invocation:lib p:..:..:..:lib "
    "a base outside the working directory")
  (expect-text
    (ids false "/" "/" (__tl_make-array "/x" "/" "x"))
    "p:x p invocation:x "
    "a base at the root")
  ;; A backslash is part of a Linux name and separates on Windows.
  (expect-text
    (ids
      false
      "."
      "."
      (__tl_make-array "a\\b" "a/b" "a:b" "a_b" "C:\\x" "a_92_b" "a\\..\\b"))
    "p:a_92_b p:a:b p:a_58_b p:a_95_b p:C_58__92_x p:a_95_92_95_b p:a_92_.._92_b "
    "Linux names")
  (expect-text
    (ids
      true
      "."
      "."
      (__tl_make-array
        "v\\a"
        "v/a"
        "v\\b"
        ".\\v\\a"
        "..\\a"
        "C:a"
        "C:b"
        "C:\\a"))
    "p:v:a p:v:a p:v:b p:v:a p:..:a p:C_58_a p:C_58_b external "
    "Windows names")
  (expect-text
    (ids
      true
      "C:\\Co\\App"
      "C:\\Co\\App"
      (__tl_make-array
        "c:/co/app/V"
        "C:\\co\\Lib"
        "C:\\srv"
        "D:\\co\\app\\x"
        "\\co\\app\\x"
        "C:"
        "C:x"
        "\\\\s\\d\\x"))
    "p:V p:..:Lib external external external invocation:C_58_ invocation:C_58_x external "
    "a drive")
  (expect-text
    (ids true "C:" "C:" (__tl_make-array "C:\\x" "C:\\" "D:\\x"))
    "p:x p external "
    "the root of a drive")
  (expect-text
    (ids
      true
      "\\\\srv\\share\\co\\app"
      "\\\\srv\\share\\co\\app"
      (__tl_make-array
        "//SRV/share/co/app/x"
        "\\\\srv\\share\\co\\lib"
        "\\\\srv\\share\\lib"
        "\\\\srv\\other\\co"
        "\\\\two\\share\\co"
        "C:\\co"))
    "p:x p:..:lib external external external external "
    "a share")
  (expect-text
    (ids
      false
      "."
      "../two"
      (__tl_make-array "target/x" "../lib" "../two/x" "/x"))
    "root:target:x p:..:lib p:x external "
    "the same from the root directory")
  ;; A dependency outside the root directory, whose names no id has.
  (expect-text
    (ids
      false
      "/co/app"
      "/cache/two"
      (__tl_make-array "/co/app/target/x" "/co/app" "/co/lib" "/cache/x"))
    "root:target:x root external p:..:x "
    "an absolute dependency")
  (expect-text
    (ids
      false
      "../app"
      "../two"
      (__tl_make-array "../app/target/x" "../lib" "lib" "/x"))
    "root:target:x p:..:lib invocation:lib external "
    "a relative dependency"))

(define (search-facts [value : (& str)]) : nlf.NativeLinkFacts
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (set! facts.root-path "/co/app/main.tl")
    (add-cli!
      (&mut facts)
      (nlf.NativeLinkKind.SearchPath)
      "--link-search"
      value
      1)
    facts))

(define (extern-facts [path : (& str)]) : nlf.NativeLinkFacts
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (set! facts.root-path "/co/app/main.tl")
    (add!
      (&mut facts)
      (nlf.NativeLinkKind.Library)
      "x"
      (nlf.NativeLinkOrigin.Extern "" "f" (string.copy path) "" (span 0)))
    facts))

;; A library and a directory of `module`, in the file `path` of a build of
;; `root`.
(define (module-facts
  [root : (& str)]
  [path : (& str)]
  [module : (& str)]
  [dir : (& str)]) : nlf.NativeLinkFacts
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (set! facts.root-path (string.copy root))
    (for [search? (iterator.range 0 2)]
      (add!
        (&mut facts)
        (if (= search? 0)
          (nlf.NativeLinkKind.Library)
          (nlf.NativeLinkKind.SearchPath))
        (if (= search? 0)
          "x"
          (string.copy dir))
        (nlf.NativeLinkOrigin.Extern
          ""
          "f"
          (string.copy path)
          (string.copy module)
          (span 0))))
    facts))

(define (same-link? [a : nlf.NativeLinkFacts] [b : nlf.NativeLinkFacts]) : bool
  (same-bytes? (& (linked (& a) "main.o")) (& (linked (& b) "main.o"))))

(test
  native-link-lower-bytes-tell-directories-apart
  (test.assert-false
    (or
      (same-link? (search-facts "./a") (search-facts "./b"))
      (same-link? (search-facts "../a") (search-facts "../b"))
      (same-link? (search-facts "a\\b") (search-facts "a/b")))
    "two directories")
  (test.assert-true
    (and
      (same-link? (search-facts "./a") (search-facts "a"))
      (same-link? (search-facts "a/../a") (search-facts "a")))
    "one directory")
  (test.assert-false
    (or
      (same-link? (extern-facts "/co/lib/a.tl") (extern-facts "/co/lib/b.tl"))
      (same-link? (extern-facts "lib/a.tl") (extern-facts "lib/b.tl")))
    "two modules outside the root")
  ;; Two spellings are two roots of one link, unlike any directory's name.
  (let
    [twice : nlf.NativeLinkFacts (search-facts "a")]
    [other : nlf.NativeLinkFacts (search-facts "a")]
    (add-cli!
      (&mut twice)
      (nlf.NativeLinkKind.SearchPath)
      "--link-search"
      "./a"
      3)
    (add-cli!
      (&mut other)
      (nlf.NativeLinkKind.SearchPath)
      "--link-search"
      "a.2"
      3)
    (test.assert-false (same-link? twice other) "a repeat is no directory")))

;; A dependency's file is an absolute path even where the root manifest is not.
(test
  native-link-lower-names-modules-not-files
  (for [vendored (iterator.range 0 2)]
    (let
      [dep : String
        (if (= vendored 0)
          "/co/dep/"
          "/co/app/vendor/dep/")]
      [file : String (str_cat.str-cat (& dep) "src/lib.tl")]
      (for [dir (array "src/native" "native")]
        (let
          [path : String (str_cat.str-cat (& dep) dir)]
          [local : nlf.NativeLinkFacts
            (module-facts "app/typelisp.pkg" (& file) "dep.src.lib" (& path))]
          [full : nlf.NativeLinkFacts
            (module-facts
              "/co/app/typelisp.pkg"
              (& file)
              "dep.src.lib"
              (& path))]
          (expect-text
            (schedule-text (& (linked (& local) "main.o")))
            (& (schedule-text (& (linked (& full) "main.o"))))
            "relative and absolute manifest")
          (test.assert-true
            (string.contains
              (& (schedule-text (& (linked (& local) "main.o"))))
              (if (string.eq dir "native")
                "dir module:dep.src.lib:..:native | extern module:dep.src.lib f"
                "dir module:dep.src.lib:native | extern module:dep.src.lib f"))
            (schedule-text (& (linked (& local) "main.o"))))
          (test.assert-true
            (same-link? local full)
            "relative and absolute manifest bytes")))))
  ;; The package's own files are absolute where its manifest is.
  (for [module (array "" "src.side")]
    (for [dir (array "app/src/native" "app/native" "native")]
      (test.assert-true
        (same-link?
          (module-facts "app/typelisp.pkg" "app/src/side.tl" module dir)
          (module-facts
            "/co/app/typelisp.pkg"
            "/co/app/src/side.tl"
            module
            (& (str_cat.str-cat "/co/" dir))))
        "own file")))
  (test.assert-false
    (or
      (same-link?
        (module-facts "a.pkg" "/d/lib.tl" "d.lib" "/d/a")
        (module-facts "a.pkg" "/d/lib.tl" "e.lib" "/d/a"))
      (same-link?
        (module-facts "a.pkg" "/d/lib.tl" "d.lib" "/d/a")
        (module-facts "a.pkg" "/d/lib.tl" "d.lib" "/d/b")))
    "another module or directory"))

(define (one-library [kind : nlf.NativeLinkKind] [value : String]) : nlf.NativeLinkFacts
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (add-cli! (&mut facts) kind "--link-lib" (& value) 1)
    facts))

(define (repeated [text : (& str)] [count : i64]) : String
  (let
    [out : String ""]
    [piece : String (string.copy text)]
    [left : i64 count]
    (while (> left 0)
      (when (= (bit-and left 1) 1) (set! out (str_cat.str-cat out (& piece))))
      (set! piece (str_cat.str-cat (& piece) (& piece)))
      (set! left (shr left 1)))
    out))

(test
  native-link-fault-rejects-library-paths
  (let
    [slash : nlf.NativeLinkFacts
      (one-library (nlf.NativeLinkKind.Library) "sub/X")]
    [backslash : nlf.NativeLinkFacts
      (one-library (nlf.NativeLinkKind.Library) "sub\\X")]
    [directory : nlf.NativeLinkFacts
      (one-library (nlf.NativeLinkKind.SearchPath) "sub/dir")]
    (for [windows (iterator.range 0 2)]
      (expect-text
        (lower.link-fault (& slash) (= windows 1))
        "Error: native link input: library declared by --link-lib names a path, `sub/X`: a library name has no path separator; give its directory as a search path (`--link-search`)"
        "a slash on every target")
      (expect-text
        (lower.link-fault (& directory) (= windows 1))
        ""
        "a search path is a directory"))
    (expect-text
      (lower.link-fault (& backslash) false)
      ""
      "a backslash is part of a Linux name")
    (test.assert-true
      (string.contains
        (& (lower.link-fault (& backslash) true))
        "names a path, `sub\\X`")
      "a backslash separates on Windows")
    ;; An `extern` row is named with its place, if it has one.
    (for [line (iterator.range 0 2)]
      (let
        [row : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
        (add!
          (&mut row)
          (nlf.NativeLinkKind.Library)
          "sub/X"
          (nlf.NativeLinkOrigin.Extern "" "f" "app/main.tl" "" (span line)))
        (test.assert-true
          (string.contains
            (& (lower.link-fault (& row) false))
            (if (= line 0)
              "declared by extern `f` (app/main.tl) names"
              "declared by extern `f` (app/main.tl:1:5) names"))
          "the row's place")))))

;; The rows a linker takes follow the manifest's events, not their classes, and
;; a Linux library may be named with the characters Windows paths are made of.
(test
  native-link-rows-follow-the-schedule
  (let
    [facts : nlf.NativeLinkFacts (full-facts "/co")]
    [names : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [out : String ""]
    [rows : nlf.NativeLinkFacts (lower.link-rows (& facts))]
    (for [row (& rows.rows)]
      (set!
        out
        (str_cat.str-cat
          out
          (nlf.native-link-kind-name (& row.kind))
          " "
          (& row.value)
          "\n")))
    (expect-text (lower.link-problem (& facts) false) "" "every input links")
    (expect-text out rows-golden "link rows")
    (for [name (array "a\\b" "a:b")]
      (add-cli! (&mut names) (nlf.NativeLinkKind.Library) "--link-lib" name 0)
      (expect-text (lower.link-problem (& names) false) "" name))
    (test.assert-false
      (string.eq (& (lower.link-problem (& names) true)) "")
      "a Windows path as a library name")))

;; No manifest can hold this archive on Linux, so the check of a link that
;; lowers its rows fails. The compiler's own archives are not lowered (#12758).
(test
  native-link-problem-lowers-declared-rows-only
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (for [i (iterator.range 0 2)]
      (add!
        (&mut facts)
        (nlf.NativeLinkKind.Archive)
        "out\\l.a"
        (nlf.NativeLinkOrigin.Undeclared)))
    (expect-text (lower.link-problem (& facts) false) "" "undeclared rows")
    (test.assert-i64-eq
      (nlf.native-link-facts-len (& (lower.link-rows (& facts))))
      1
      "a repeated archive links once")
    (add-cli! (&mut facts) (nlf.NativeLinkKind.Library) "--link-lib" "m" 0)
    (let
      [problem : String (lower.link-problem (& facts) false)]
      (test.assert-true
        (and
          (string.is-string-prefix-at
            (& problem)
            "Error: cannot link: native link manifest: [e2] invalid-path event.input"
            0)
          (string.contains (& problem) "[e3] invalid-path event.input"))
        problem))))

(test
  native-link-fault-bounds-rows-and-bytes
  (let
    [raw : nlf.NativeLinkKind (nlf.NativeLinkKind.RawArg)]
    [at : nlf.NativeLinkFacts
      (one-library
        (nlf.clone-native-link-kind (& raw))
        (repeated "x" lower.max-value-bytes))]
    [over : nlf.NativeLinkFacts
      (one-library
        (nlf.clone-native-link-kind (& raw))
        (repeated "x" (+ lower.max-value-bytes 1)))]
    [nul : nlf.NativeLinkFacts
      (one-library
        raw
        (byte_buf.to-string
          (byte_buf.from-array (__tl_make-array (cast 97 : u8) (cast 0 : u8)))))]
    [total : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [value : String (repeated "y" lower.max-value-bytes)]
    (expect-text (lower.link-fault (& at) false) "" "longest value")
    (expect-text
      (lower.link-fault (& over) false)
      "Error: native link input: arg declared by --link-lib is longer than 16384 bytes"
      "one byte more")
    (expect-text
      (lower.link-fault (& nul) false)
      "Error: native link input: arg declared by --link-lib contains a NUL byte"
      "NUL")
    (for [i (iterator.range 0 (/ lower.max-total-bytes lower.max-value-bytes))]
      (add-cli!
        (&mut total)
        (nlf.NativeLinkKind.RawArg)
        "--link-arg"
        (& value)
        i))
    (expect-text (lower.link-fault (& total) false) "" "all bytes")
    (add-cli! (&mut total) (nlf.NativeLinkKind.RawArg) "--link-arg" "z" 1)
    (test.assert-true
      (string.contains
        (& (lower.link-fault (& total) false))
        "exceeds the size limit of all link inputs")
      "one byte too many in all")))

(test
  native-link-lower-row-limit
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (for [i (iterator.range 0 lower.max-rows)]
      (add-cli! (&mut facts) (nlf.NativeLinkKind.RawArg) "--link-arg" "-x" i))
    (expect-text (lower.link-fault (& facts) false) "" "the most rows")
    (test.assert-i64-eq
      (array-length (linked (& facts) "main.o").input.manifest.events)
      (+ lower.max-rows 24)
      "the most rows lower: object, group, five profile files, controls")
    (add-cli! (&mut facts) (nlf.NativeLinkKind.RawArg) "--link-arg" "-x" 1)
    (expect-text
      (lower.link-fault (& facts) false)
      "Error: native link input: more than 2048 declarations"
      "one row more")
    (match (lower.lower
      (& facts)
      (c-profile)
      (n.DynamicExecutable)
      (& (__tl_make-array (string.copy "main.o"))))
      [(Ok _) (test.assert-true false "one row more must not lower")]
      [(Err why)
        (expect-text
          why
          "[manifest] resource-limit manifest.rows: a native link takes at most 2048 inputs"
          "one row more")])))

(test
  native-link-lower-longest-paths-in-bounded-memory
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [count : i64 (/ lower.max-total-bytes lower.max-value-bytes)]
    ;; Every byte of the first takes five in an id.
    [escaped : String (repeated "~" (- lower.max-value-bytes 8))]
    [deep : String (repeated "directory/" (/ (- lower.max-value-bytes 8) 10))]
    (for [i (iterator.range 0 count)]
      (add-cli!
        (&mut facts)
        (nlf.NativeLinkKind.SearchPath)
        "--link-search"
        (&
          (if (= (% i 2) 0)
            (str_cat.str-cat (& escaped) (string.int->string i))
            (str_cat.str-cat (& deep) (string.int->string i))))
        i))
    (expect-text (lower.link-fault (& facts) false) "" "within the limits")
    (let
      [before : i64 (events.peak-rss-kib 0)]
      (test.assert-i64-eq
        (array-length (linked (& facts) "main.o").input.manifest.roots)
        (+ count 1)
        "each path and the object have a root")
      (test.assert-true
        (< (- (events.peak-rss-kib 0) before) 1048576)
        "less than 1 GiB"))))

;; `app` depends on `two`, whose search path is `../lib`. `app` and `two` are
;; the directories as one working directory names them.
(define (sibling-facts [app : (& str)] [two : (& str)]) : nlf.NativeLinkFacts
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (set! facts.root-package "app")
    (set! facts.root-path (str_cat.str-cat app "typelisp.pkg"))
    (add!
      (&mut facts)
      (nlf.NativeLinkKind.SearchPath)
      (str_cat.str-cat two "../lib")
      (nlf.NativeLinkOrigin.Package
        "two"
        (str_cat.str-cat two "typelisp.pkg")
        (nlf.NativeLinkPlatform.AllTargets)
        0))
    facts))

(test
  native-link-lower-bytes-ignore-the-working-directory
  (let
    [links : (__tl_dyn-array lower.Lowered)
      (__tl_make-array
        (linked (& (sibling-facts "/co/app/" "/co/two/")) "main.o")
        (linked (& (sibling-facts "" "../two/")) "main.o")
        (linked (& (sibling-facts "../" "../../two/")) "main.o")
        (linked (& (sibling-facts "app/" "app/../two/")) "main.o"))]
    (for [i (iterator.range 0 (array-length links))]
      (test.assert-true
        (string.contains
          (& (schedule-text (& (array-ref links i))))
          "dir package.two:..:lib | app -> two package.two/typelisp.pkg")
        (schedule-text (& (array-ref links i))))
      (test.assert-true
        (same-bytes? (& (array-ref links 0)) (& (array-ref links i)))
        (str_cat.str-cat "spelling " (string.int->string i)))))
  (expect-text
    (ids true ".." "..\\..\\two" (__tl_make-array "..\\..\\lib" "..\\x" "x"))
    "p:..:lib root:x invocation:x "
    "a root directory above"))

(define (archive-facts [path : (& str)]) : nlf.NativeLinkFacts
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (add-cli! (&mut facts) (nlf.NativeLinkKind.Archive) "--archive" path 1)
    facts))

(test
  native-link-lower-splits-files-by-the-targets-rules
  ;; On Linux it is one file name, which no manifest path can hold.
  (match (lower.lower
    (& (archive-facts "out\\l.a"))
    (c-profile)
    (n.DynamicExecutable)
    (& (__tl_make-array (string.copy "main.o"))))
    [(Ok value) (test.assert-true false (schedule-text (& value)))]
    [(Err why) (test.assert-true (string.contains (& why) "event.input") why)])
  (for [windows (iterator.range 0 2)]
    (let
      [value : lower.Lowered
        (lowered
          (&
            (archive-facts
              (if (= windows 0)
                "out\\l.a"
                "out/l.a")))
          (profiles.freestanding-profile (n.WindowsX86_64))
          (n.FreestandingStaticExecutable)
          "main.obj")]
      (test.assert-true
        (string.contains
          (& (schedule-text (& value)))
          "file invocation:out/l.a | cli 0")
        (schedule-text (& value)))
      (test.assert-true
        (string.eq (& (array-ref value.roots 1).host-path) "out")
        "the archive's directory")))
  ;; The entry file `w\main.tl` is in the working directory.
  (let
    [facts : nlf.NativeLinkFacts (extern-facts "w\\main.tl")]
    (set! facts.root-path "w\\main.tl")
    (test.assert-true
      (string.contains
        (& (schedule-text (& (linked (& facts) "main.o"))))
        "extern source:w_92_main.tl f")
      (schedule-text (& (linked (& facts) "main.o"))))))

;; The most rows and bytes `link-fault` takes: each row has a directory of its
;; own, whose id has the length of all others. Every byte of `~` takes five.
;; The most `extern` rows, each with a span of the largest numbers.
(define (largest-externs) : nlf.NativeLinkFacts
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [most : u64 (cast -1 : u64)]
    (for [i (iterator.range 0 lower.max-rows)]
      (add!
        (&mut facts)
        (nlf.NativeLinkKind.Library)
        "x"
        (nlf.NativeLinkOrigin.Extern
          ""
          "f"
          "main.tl"
          ""
          (n.SourceSpan (- most (cast i : u64)) most most most))))
    facts))

(define (largest-facts [packages? : bool]) : nlf.NativeLinkFacts
  (let
    [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [each : i64 (/ lower.max-total-bytes lower.max-rows)]
    (for [i (iterator.range 0 lower.max-rows)]
      (let
        [name : String (string.int->string (+ 100000 i))]
        (if packages?
          (add!
            (&mut facts)
            (nlf.NativeLinkKind.SearchPath)
            (str_cat.str-cat (& name) "/" (repeated "~" (/ (- each 60) 6)))
            ;; `package.<name>` is as long as the search path's id.
            (nlf.NativeLinkOrigin.Package
              (str_cat.str-cat (& name) (repeated "n" (* 5 (/ (- each 60) 6))))
              (str_cat.str-cat (& name) "/typelisp.pkg")
              (nlf.NativeLinkPlatform.AllTargets)
              0))
          (add-cli!
            (&mut facts)
            (nlf.NativeLinkKind.SearchPath)
            "--link-search"
            (& (str_cat.str-cat (& name) (repeated "~" (- each 6))))
            i))))
    facts))

(test
  native-link-lower-largest-inputs-lower
  (for [packages (iterator.range 0 2)]
    (let
      [facts : nlf.NativeLinkFacts (largest-facts (= packages 1))]
      (expect-text (lower.link-fault (& facts) false) "" "within the limits")
      (test.assert-i64-eq
        (array-length (linked (& facts) "main.o").input.manifest.roots)
        (+ 1 (* lower.max-rows (+ packages 1)))
        "the object, each directory and each package have a root")))
  (let
    [facts : nlf.NativeLinkFacts (largest-externs)]
    (expect-text (lower.link-fault (& facts) false) "" "the most spans")
    (test.assert-true
      (string.contains
        (& (schedule-text (& (linked (& facts) "main.o"))))
        "extern source:main.tl f")
      "the most spans lower")))

(test
  native-link-lower-largest-archive-lowers
  (let
    [members : (__tl_dyn-array String)
      (__tl_make-array String lower.max-members)]
    (for [i (iterator.range 0 lower.max-members)]
      (set!
        (array-ref members i)
        (str_cat.str-cat "d" (string.int->string i) "/m.o")))
    (match (lower.lower
      (& (nlf.native-link-facts-empty))
      (profiles.freestanding-profile (n.LinuxX86_64))
      (n.StaticArchive)
      (& members))
      [(Ok value)
        (test.assert-i64-eq
          (array-length value.roots)
          lower.max-members
          "each member's directory has a root")]
      [(Err why) (test.assert-true false why)])))

(test
  native-link-lower-over-8192-members-succeeds-and-over-cap-fails
  (let
    [members : (__tl_dyn-array String) (__tl_make-array String 8200)]
    (for [i (iterator.range 0 8200)]
      (set!
        (array-ref members i)
        (str_cat.str-cat "d/" (string.int->string i) ".o")))
    (match (lower.lower
      (& (nlf.native-link-facts-empty))
      (profiles.freestanding-profile (n.LinuxX86_64))
      (n.StaticArchive)
      (& members))
      [(Ok value)
        (test.assert-i64-eq
          (array-length value.input.manifest.events)
          8216
          "8200 members plus 16 profile controls")]
      [(Err why) (test.assert-true false why)]))
  (let
    [too-many : (__tl_dyn-array String)
      (__tl_make-array String (+ lower.max-members 1))]
    (for [i (iterator.range 0 (array-length too-many))]
      (set! (array-ref too-many i) "m.o"))
    (match (lower.lower
      (& (nlf.native-link-facts-empty))
      (profiles.freestanding-profile (n.LinuxX86_64))
      (n.StaticArchive)
      (& too-many))
      [(Ok _) (test.assert-true false "one member too many must fail")]
      [(Err why)
        (test.assert-true
          (and
            (string.contains (& why) "[manifest]")
            (string.contains (& why) "more than 65535 archive members"))
          "over-cap archive fails with event id and message")])))

(test
  native-link-fault-counts-the-paths-that-declare-a-row
  (for [case (iterator.range 0 4)]
    (let
      [facts : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
      [half : String (repeated "d" (/ lower.max-total-bytes 2))]
      (for [row (iterator.range 0 2)]
        (add!
          (&mut facts)
          (nlf.NativeLinkKind.Library)
          "x"
          (match case
            [0
              (nlf.NativeLinkOrigin.Extern
                ""
                ""
                (string.copy (& half))
                ""
                (span 0))]
            [1
              (nlf.NativeLinkOrigin.Extern
                ""
                (string.copy (& half))
                ""
                ""
                (span 0))]
            [2
              (nlf.NativeLinkOrigin.Package
                "p"
                (string.copy (& half))
                (nlf.NativeLinkPlatform.AllTargets)
                row)]
            [_ (nlf.NativeLinkOrigin.Cli "--link-lib" row)])))
      (when (= case 3) (set! facts.root-path (string.copy (& half))))
      (test.assert-true
        (string.contains
          (& (lower.link-fault (& facts) false))
          "exceeds the size limit of all link inputs")
        (str_cat.str-cat "case " (string.int->string case))))))

(test
  native-link-lower-leaves-a-deep-directory-in-bounded-memory
  (let
    [before : i64 (events.peak-rss-kib 0)]
    [deep : String (str_cat.str-cat "/co/" (repeated "d/" 2000))]
    (expect-text
      (ids false "/r" (& deep) (__tl_make-array "/co/lib"))
      (str_cat.str-cat "p" (repeated ":.." 2000) ":lib ")
      "two thousand directories up")
    (test.assert-true
      (< (- (events.peak-rss-kib 0) before) 131072)
      "less than 128 MiB")))

(test
  native-link-lower-archive-content-windows-manifest-extern-pkg-and-all-diags
  ;; 1. Archive content identity changes canonical bytes at the same path.
  (let
    [a : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [b : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [d1 : String
      "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"]
    [d2 : String
      "fedcba9876543210fedcba9876543210fedcba9876543210fedcba9876543210"]
    (add!
      (&mut a)
      (nlf.NativeLinkKind.Archive)
      "/co/dep/libdep.a"
      (nlf.NativeLinkOrigin.DependencyArchive "dep" "/co/dep/typelisp.pkg"))
    (add!
      (&mut b)
      (nlf.NativeLinkKind.Archive)
      "/co/dep/libdep.a"
      (nlf.NativeLinkOrigin.DependencyArchive "dep" "/co/dep/typelisp.pkg"))
    (pa.add! (&mut a.archives) (pa.content-only "/co/dep/libdep.a" 64 d1))
    (pa.add! (&mut b.archives) (pa.content-only "/co/dep/libdep.a" 64 d2))
    (test.assert-false
      (same-link? a b)
      "different archive content identities at one path differ"))
  ;; 2. windows-manifest policy changes canonical manifest bytes.
  (let
    [w-def : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [w-none : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [w-struct : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [w-file-a : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [w-file-b : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (set! w-def.windows-manifest (nlf.DefaultManifest))
    (set! w-none.windows-manifest (nlf.NoManifest))
    (set!
      w-struct.windows-manifest
      (nlf.StructuredManifest (n.ManifestRequireAdministrator) true))
    (set!
      w-file-a.windows-manifest
      (nlf.FileManifest
        "/co/app/app.manifest"
        (n.ExactContent (plans.identity 1))))
    (set!
      w-file-b.windows-manifest
      (nlf.FileManifest
        "/co/app/app.manifest"
        (n.ExactContent (plans.identity 2))))
    (let
      [ldef
        (lowered
          (& w-def)
          (profiles.freestanding-profile (n.WindowsX86_64))
          (n.FreestandingStaticExecutable)
          "main.obj")]
      [lnone
        (lowered
          (& w-none)
          (profiles.freestanding-profile (n.WindowsX86_64))
          (n.FreestandingStaticExecutable)
          "main.obj")]
      [lstruct
        (lowered
          (& w-struct)
          (profiles.freestanding-profile (n.WindowsX86_64))
          (n.FreestandingStaticExecutable)
          "main.obj")]
      [lfa
        (lowered
          (& w-file-a)
          (profiles.freestanding-profile (n.WindowsX86_64))
          (n.FreestandingStaticExecutable)
          "main.obj")]
      [lfb
        (lowered
          (& w-file-b)
          (profiles.freestanding-profile (n.WindowsX86_64))
          (n.FreestandingStaticExecutable)
          "main.obj")]
      (test.assert-false (same-bytes? (& ldef) (& lnone)) "default vs none")
      (test.assert-false
        (same-bytes? (& ldef) (& lstruct))
        "default vs structured")
      (test.assert-false (same-bytes? (& lfa) (& lfb)) "file content change")))
  ;; 3. Package of an extern row changes canonical manifest bytes.
  (let
    [p1 : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    [p2 : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (set! p1.root-path "/co/app/typelisp.pkg")
    (set! p2.root-path "/co/app/typelisp.pkg")
    (add!
      (&mut p1)
      (nlf.NativeLinkKind.Library)
      "x"
      (nlf.NativeLinkOrigin.Extern
        "pkg-a"
        "f"
        "/co/app/src/main.tl"
        ""
        (span 1)))
    (add!
      (&mut p2)
      (nlf.NativeLinkKind.Library)
      "x"
      (nlf.NativeLinkOrigin.Extern
        "pkg-b"
        "f"
        "/co/app/src/main.tl"
        ""
        (span 1)))
    (test.assert-false
      (same-link? p1 p2)
      "extern package changes canonical bytes"))
  ;; 4. link-faults collects all bad rows with deterministic event ids.
  (let
    [bad : nlf.NativeLinkFacts (nlf.native-link-facts-empty)]
    (add-cli! (&mut bad) (nlf.NativeLinkKind.Library) "--link-lib" "a/b" 1)
    (add-cli! (&mut bad) (nlf.NativeLinkKind.Library) "--link-lib" "c/d" 2)
    (let
      [faults : (__tl_dyn-array lower.LowerDiagnostic)
        (lower.link-faults (& bad) false)]
      (test.assert-i64-eq (array-length (& faults)) 2 "collects both bad rows")
      (test.assert-true
        (and
          (string.eq (& (array-ref faults 0).event-id) "row-0")
          (string.eq (& (array-ref faults 1).event-id) "row-1"))
        "faults include row event ids"))))