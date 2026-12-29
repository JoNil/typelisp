;; native_link_facts.tl - one ordered list of every native link input and who
;; declared it. Producers append each declaration and never drop one;
;; `native_link_lower` puts them in link order.
(import package_archive as pa)
(import cli_event_core as events)
(import native_link_manifest_types as n)
(import stdlib.clone as clone_gen)
(import stdlib.iterator)
(import stdlib.set)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.vector)
(import (set.set String) as value_set)
(import (vector.vector String) as cli_svec)
(import (vector.vector i64 core) as ints)

(defenum NativeLinkKind
  (Library)
  (SearchPath)
  (RawArg)
  (Archive)
  (WindowsResource)
  (WindowsManifest))

;; The manifest `(link ...)` scope a package declaration came from.
(defenum NativeLinkPlatform
  (AllTargets)
  (LinuxOnly)
  (WindowsOnly))

(defenum NativeLinkOrigin
  ;; Option name and its argv index.
  (Cli String i64)
  ;; Package name ("" for standalone source files), `extern` symbol, its file,
  ;; the module's name ("" for the entry file) and the row's place in the file.
  (Extern String String String String n.SourceSpan)
  ;; Package name, manifest path, the field's scope and the element's index.
  (Package String String NativeLinkPlatform i64)
  ;; Package name and manifest path of a dependency's static archive.
  (DependencyArchive String String)
  ;; Linked but declared by nothing, so no report lists it.
  (Undeclared))

;; Declared Windows application manifest policy carried on `NativeLinkFacts`
;; so `native_link_lower` lowers it directly into a canonical manifest control.
(defenum FactWindowsManifest
  (UnsetManifest)
  (DefaultManifest)
  (NoManifest)
  (StructuredManifest n.WindowsManifestExecutionLevel bool)
  (FileManifest String n.ExpectedContent))

(defstruct NativeLinkFact
  (kind NativeLinkKind)
  (value String)
  (origin NativeLinkOrigin)
  ;; Equal raw arguments link once within a scope: "" for the root, a
  ;; dependency's manifest path for that dependency.
  (scope String))

(clone_gen.gen-clone NativeLinkKind)

(clone_gen.gen-clone NativeLinkPlatform)

(clone_gen.gen-clone NativeLinkOrigin)

(clone_gen.gen-clone FactWindowsManifest)

(clone_gen.gen-clone NativeLinkFact)

(import (vector.vector NativeLinkFact core) as fact_vec)

(defstruct NativeLinkFacts
  (rows fact_vec.Vec)
  (archives pa.Selections)
  ;; The root package, or "" for a source build.
  (root-package String)
  ;; The root package's manifest, which tells its rows from a dependency's, or
  ;; a source build's entry file.
  (root-path String)
  ;; Declared Windows application manifest policy (UnsetManifest => Default).
  (windows-manifest FactWindowsManifest)
  (windows-manifest-origin NativeLinkOrigin))

(define (native-link-facts-empty)
  (:cold) : NativeLinkFacts
  (NativeLinkFacts (fact_vec.new) (pa.empty) "" "" (UnsetManifest) (Undeclared)))

(define (native-link-facts-len [facts : (& NativeLinkFacts)]) : i64
  (fact_vec.len (& facts.rows)))

(define (native-link-facts-ref
  [facts : (& facts NativeLinkFacts)]
  [index : i64]) : (& facts NativeLinkFact)
  (& (array-ref facts.rows.slots index)))

(define (native-link-facts-add!
  [facts : (&mut NativeLinkFacts)]
  [kind : NativeLinkKind]
  [value : (& str)]
  [origin : NativeLinkOrigin]) : unit
  (fact_vec.push-ref!
    (&mut facts.rows)
    (NativeLinkFact kind (string.copy value) origin "")))

;; Append a copy of `right` to `out`, moving it into `scope` when `rescope?`.
(define (native-link-facts-extend!
  [out : (&mut NativeLinkFacts)]
  [right : (& NativeLinkFacts)]
  [rescope? : bool]
  [scope : (& str)]) : unit
  (pa.extend! (&mut out.archives) (& right.archives))
  (when
    (and
      (match (& out.windows-manifest)
        [(UnsetManifest) true]
        [_ false])
      (match (& right.windows-manifest)
        [(UnsetManifest) false]
        [_ true]))
    (set!
      out.windows-manifest
      (clone-fact-windows-manifest (& right.windows-manifest)))
    (set!
      out.windows-manifest-origin
      (clone-native-link-origin (& right.windows-manifest-origin))))
  (for [i (iterator.range 0 (fact_vec.len (& right.rows)))]
    (let
      [fact : NativeLinkFact
        (clone-native-link-fact (& (array-ref right.rows.slots i)))]
      (when rescope? (set! fact.scope (string.copy scope)))
      (fact_vec.push-ref! (&mut out.rows) fact))))

(define (native-link-kind-name [kind : (& NativeLinkKind)]) : String
  (match kind
    [(Library) "library"]
    [(SearchPath) "search-path"]
    [(RawArg) "arg"]
    [(Archive) "archive"]
    [(WindowsResource) "windows-resource"]
    [(WindowsManifest) "windows-manifest"]))

;; Also the order in which a package's fields link.
(define (native-link-kind-tag [kind : (& NativeLinkKind)]) : i64
  (match kind
    [(Archive) 0]
    [(SearchPath) 1]
    [(Library) 2]
    [(RawArg) 3]
    [(WindowsResource) 4]
    [(WindowsManifest) 5]))

(define (native-link-kind?
  [fact : (& NativeLinkFact)]
  [kind : (& NativeLinkKind)]) : bool
  (= (native-link-kind-tag (& fact.kind)) (native-link-kind-tag kind)))

;; Whether `value` names a shared object, as `libx.so` and `libx.so.1` do.
(define (native-link-shared-object? [value : (& str)]) : bool
  (string.contains (str_cat.str-cat value ".") ".so."))

;; Advance the tracked raw-arg toggle state for one `RawArg` value and record
;; whether it contains library or shared-object inputs and under which
;; `static-only` / `as-needed` states they are resolved. Returns true when the
;; argument changes a stateful switch or opens/closes a group, so repeated
;; switches (e.g. toggling `--as-needed` or `-Bstatic`) and multiple balanced
;; groups are retained in order.
(define (raw-arg-state-step!
  [value : (& str)]
  [as-needed : (&mut bool)]
  [static-only : (&mut bool)]
  [gc-sections : (&mut bool)]
  [new-dtags : (&mut bool)]
  [export-dynamic : (&mut bool)]
  [build-id : (&mut i64)]
  [lib-mask : (&mut i64)]
  [opt-lib : (&mut bool)]
  [req-lib : (&mut bool)]) : bool
  (when
    (string.eq value "-rdynamic")
    (if (not (deref export-dynamic))
      (begin
        (set! (deref export-dynamic) true)
        (return true))
      (return false)))
  (unless
    (string.is-string-prefix-at value "-Wl," 0)
    (cond
      [(or
        (string.is-string-prefix-at value "-l" 0)
        (string.is-string-prefix-at value "--library=" 0)
        (string.eq value "--library")
        (string.eq value "-pthread"))
        (set!
          (deref lib-mask)
          (if (deref static-only)
            2
            1))
        (if (deref as-needed)
          (set! (deref opt-lib) true)
          (set! (deref req-lib) true))]
      [(and
          (not (string.is-string-prefix-at value "-" 0))
          (native-link-shared-object? value))
        (if (deref as-needed)
          (set! (deref opt-lib) true)
          (set! (deref req-lib) true))]
      [else unit])
    (return false))
  (let
    [n : i64 (string.string-length value)]
    [start : i64 4]
    [changed : bool false]
    [skip-next : bool false]
    [has-dyn-lib : bool false]
    [has-static-lib : bool false]
    (while (<= start n)
      (let
        [end : i64 start]
        (while (and
          (< end n)
          (not (string.char-eq (string.string-ref value end) ',')))
          (+= end 1))
        (let
          [tok (string.slice-view value start (- end start))]
          (if skip-next
            (set! skip-next false)
            (cond
              [(or
                  (string.eq tok "-L")
                  (string.eq tok "--library-path")
                  (string.eq tok "-rpath")
                  (string.eq tok "--rpath")
                  (string.eq tok "-R")
                  (string.eq tok "-z"))
                (set! skip-next true)]
              [(or (string.eq tok "-l") (string.eq tok "--library"))
                (set! skip-next true)
                (if (deref static-only)
                  (set! has-static-lib true)
                  (set! has-dyn-lib true))
                (if (deref as-needed)
                  (set! (deref opt-lib) true)
                  (set! (deref req-lib) true))]
              [(or
                (string.is-string-prefix-at tok "-l" 0)
                (string.is-string-prefix-at tok "--library=" 0))
                (if (deref static-only)
                  (set! has-static-lib true)
                  (set! has-dyn-lib true))
                (if (deref as-needed)
                  (set! (deref opt-lib) true)
                  (set! (deref req-lib) true))]
              [(string.eq tok "--as-needed")
                (unless
                  (deref as-needed)
                  (set! (deref as-needed) true)
                  (set! changed true))]
              [(string.eq tok "--no-as-needed")
                (when
                  (deref as-needed)
                  (set! (deref as-needed) false)
                  (set! changed true))]
              [(string.eq tok "-Bstatic")
                (unless
                  (deref static-only)
                  (set! (deref static-only) true)
                  (set! changed true))]
              [(string.eq tok "-Bdynamic")
                (when
                  (deref static-only)
                  (set! (deref static-only) false)
                  (set! changed true))]
              [(string.eq tok "--gc-sections")
                (unless
                  (deref gc-sections)
                  (set! (deref gc-sections) true)
                  (set! changed true))]
              [(string.eq tok "--no-gc-sections")
                (when
                  (deref gc-sections)
                  (set! (deref gc-sections) false)
                  (set! changed true))]
              [(string.eq tok "--enable-new-dtags")
                (unless
                  (deref new-dtags)
                  (set! (deref new-dtags) true)
                  (set! changed true))]
              [(string.eq tok "--disable-new-dtags")
                (when
                  (deref new-dtags)
                  (set! (deref new-dtags) false)
                  (set! changed true))]
              [(or (string.eq tok "--export-dynamic") (string.eq tok "-E"))
                (unless
                  (deref export-dynamic)
                  (set! (deref export-dynamic) true)
                  (set! changed true))]
              [(string.eq tok "--no-export-dynamic")
                (when
                  (deref export-dynamic)
                  (set! (deref export-dynamic) false)
                  (set! changed true))]
              [(or
                  (string.eq tok "--build-id")
                  (string.eq tok "--build-id=sha1"))
                (when
                  (!= (deref build-id) 1)
                  (set! (deref build-id) 1)
                  (set! changed true))]
              [(string.eq tok "--build-id=sha256")
                (when
                  (!= (deref build-id) 2)
                  (set! (deref build-id) 2)
                  (set! changed true))]
              [(string.eq tok "--build-id=none")
                (when
                  (!= (deref build-id) 0)
                  (set! (deref build-id) 0)
                  (set! changed true))]
              [(or
                  (string.eq tok "--start-group")
                  (string.eq tok "--end-group")
                  (string.eq tok "-(")
                  (string.eq tok "-)"))
                (set! changed true)]
              [(and
                  (not (string.is-string-prefix-at tok "-" 0))
                  (native-link-shared-object? tok))
                (if (deref as-needed)
                  (set! (deref opt-lib) true)
                  (set! (deref req-lib) true))]
              [else unit])))
        (set! start (+ end 1))))
    (set!
      (deref lib-mask)
      (+
        (if has-dyn-lib
          1
          0)
        (if has-static-lib
          2
          0)))
    changed))

;; The rows of `facts` in `order` that link. A repeated library, search path or
;; archive links once, at its first place, as does a raw argument repeated in
;; its scope: another scope's copy may be half of a pair. Stateful switches
;; (`--as-needed`, `-Bstatic`, `--gc-sections`, `--enable-new-dtags`,
;; `--export-dynamic`, `--build-id`) stay where they change state, group
;; delimiters stay, a library (whether `(Library)`, `-l`, `-Wl,-l`,
;; `--library`, or `-pthread`) links again when `static-only` (`-Bstatic` /
;; `-Bdynamic`) changes, and a library or shared object so far linked only as
;; needed links again where it is not.
(define (native-link-linked
  [facts : (& NativeLinkFacts)]
  [order : (& ints.Vec)]) : NativeLinkFacts
  (let
    [out : NativeLinkFacts (native-link-facts-empty)]
    [seen : value_set.Set (value_set.new)]
    [optional : value_set.Set (value_set.new)]
    [as-needed : bool false]
    [static-only : bool false]
    [gc-sections : bool false]
    [new-dtags : bool true]
    [export-dynamic : bool false]
    [build-id : i64 0]
    (pa.extend! (&mut out.archives) (& facts.archives))
    (for [i (iterator.range 0 order.len)]
      (let
        [fact (native-link-facts-ref facts (array-ref order.slots i))]
        [value (& fact.value)]
        [scope : String
          (match (& fact.kind)
            [(RawArg) (string.copy (& fact.scope))]
            [_ (string.copy "")])]
        [raw? : bool (native-link-kind? fact (& (RawArg)))]
        [lib-mask : i64 0]
        [opt-lib : bool false]
        [req-lib : bool false]
        [switch? : bool
          (if raw?
            (raw-arg-state-step!
              value
              (&mut as-needed)
              (&mut static-only)
              (&mut gc-sections)
              (&mut new-dtags)
              (&mut export-dynamic)
              (&mut build-id)
              (&mut lib-mask)
              (&mut opt-lib)
              (&mut req-lib))
            (begin
              (when
                (native-link-kind? fact (& (Library)))
                (set!
                  lib-mask
                  (if static-only
                    2
                    1))
                (if as-needed
                  (set! opt-lib true)
                  (set! req-lib true)))
              false))]
        ;; `lib-mask` separates `-Bstatic` from `-Bdynamic` lookups of the same
        ;; library input; the length says where the scope ends and the value
        ;; starts.
        [key : String
          (str_cat.str-cat
            (string.int->string (native-link-kind-tag (& fact.kind)))
            ":"
            (string.int->string lib-mask)
            ":"
            (string.int->string (string.string-length (& scope)))
            ":"
            scope
            value)]
        [new? : bool (not (value_set.contains-borrowed? (& seen) (& key)))]
        [promote? : bool
          (and req-lib (value_set.contains-borrowed? (& optional) (& key)))]
        [again? : bool (or switch? promote?)]
        (when promote? (value_set.remove-borrowed! optional (& key)))
        (when
          (and opt-lib new?)
          (value_set.insert! optional (string.copy (& key))))
        (when
          (or again? new?)
          (value_set.insert! seen key)
          (fact_vec.push-ref! (&mut out.rows) (clone-native-link-fact fact)))))
    out))

;; The search paths of `facts`, each once, in order.
(define (native-link-search-paths [facts : (& NativeLinkFacts)]) : cli_svec.Vec
  (let
    [out : cli_svec.Vec (cli_svec.new)]
    (for [fact (& facts.rows)]
      (when
        (and
          (native-link-kind? fact (& (SearchPath)))
          (not (cli_svec.contains? (& out) (& fact.value))))
        (cli_svec.push-ref! (&mut out) (string.copy (& fact.value)))))
    out))

(define (native-link-has? [facts : (& NativeLinkFacts)] [kind : NativeLinkKind]) : bool
  (for [i (iterator.range 0 (fact_vec.len (& facts.rows)))]
    (when
      (native-link-kind? (& (array-ref facts.rows.slots i)) (& kind))
      (return true)))
  false)

;; The declarations reports list, in declaration order.
(define (native-link-declared [facts : (& NativeLinkFacts)]) : NativeLinkFacts
  (let
    [out : NativeLinkFacts (native-link-facts-empty)]
    (for [i (iterator.range 0 (fact_vec.len (& facts.rows)))]
      (let
        [fact (& (array-ref facts.rows.slots i))]
        (match (& fact.origin)
          [(Undeclared) unit]
          [_ (fact_vec.push-ref! (&mut out.rows) (clone-native-link-fact fact))])))
    out))

(define (native-link-package [name : (& str)] [manifest-path : (& str)]) : String
  (str_cat.str-cat "package `" name "` (" manifest-path ")"))

;; The manifest `(link ...)` field that holds `fact`, such as
;; `linux-libraries`.
(define (native-link-field [fact : (& NativeLinkFact)]) : String
  (str_cat.str-cat
    (match (& fact.origin)
      [(Package _ _ (LinuxOnly) _) "linux-"]
      [(Package _ _ (WindowsOnly) _) "windows-"]
      [_ ""])
    (match (& fact.kind)
      [(Library) "libraries"]
      [(SearchPath) "search-paths"]
      [(RawArg) "args"]
      [(Archive) "archives"]
      [(WindowsResource) "resources"]
      [(WindowsManifest) "manifest"])))

;; The value of `fact` for a report. A directory can be in the package cache,
;; as can the file that declares it.
(define (native-link-shown-value [fact : (& NativeLinkFact)]) : String
  (if (native-link-kind? fact (& (SearchPath)))
    (events.redacted-cache-path (& fact.value))
    (string.copy (& fact.value))))

;; Who declared `fact`, such as "package `w` (w/typelisp.pkg) field
;; `linux-libraries`".
(define (native-link-declared-by [fact : (& NativeLinkFact)]) : String
  (match (& fact.origin)
    [(Cli option _) (string.copy option)]
    [(Extern _ symbol path _ _)
      (str_cat.str-cat
        "extern `"
        (string.copy symbol)
        "` ("
        (events.redacted-cache-path path)
        ")")]
    [(Package name manifest-path _ _)
      (str_cat.str-cat
        (native-link-package name manifest-path)
        " field `"
        (native-link-field fact)
        "`")]
    [(DependencyArchive name manifest-path)
      (native-link-package name manifest-path)]
    [(Undeclared) ""]))

;; Who declared `fact`, with the line and column of an `extern` row, for an
;; error about it.
(define (native-link-declared-at [fact : (& NativeLinkFact)]) : String
  (let
    [by : String (native-link-declared-by fact)]
    (match (& fact.origin)
      [(Extern _ _ _ _ span)
        (if (= span.start-line (cast 0 : u64))
          by
          ;; Inside the closing parenthesis.
          (str_cat.str-cat
            (string.substring (& by) 0 (- (string.string-length (& by)) 1))
            ":"
            (string.int->string (cast span.start-line : i64))
            ":"
            (string.int->string (cast span.start-col : i64))
            ")"))]
      [_ by])))