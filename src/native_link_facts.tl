;; native_link_facts.tl - one ordered list of every native link input and who
;; declared it. Producers append each declaration and never drop one; the
;; libraries, search paths, raw arguments, archives and resources the linker
;; sees are views of the list.
(import cli_event_core as events)
(import stdlib.clone as clone_gen)
(import stdlib.iterator)
(import stdlib.process)
(import stdlib.set)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.vector)
(import (set.set String) as value_set)
(import (vector.vector String) as cli_svec)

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
  ;; `extern` symbol and module path.
  (Extern String String)
  ;; Package name, manifest path, the field's scope and the element's index.
  (Package String String NativeLinkPlatform i64)
  ;; Package name and manifest path of a dependency's static archive.
  (DependencyArchive String String)
  ;; Linked but declared by nothing, so no report lists it.
  (Undeclared))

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

(clone_gen.gen-clone NativeLinkFact)

(import (vector.vector NativeLinkFact core) as fact_vec)

(defstruct NativeLinkFacts
  (rows fact_vec.Vec)
  ;; The root package, or "" for a source build.
  (root-package String)
  ;; The root package's manifest, which tells its rows from a dependency's, or
  ;; a source build's entry file.
  (root-path String))

(define (native-link-facts-empty)
  (:cold) : NativeLinkFacts
  (NativeLinkFacts (fact_vec.new) "" ""))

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

;; The first-seen values of `kind`, exact duplicates removed, which never
;; changes what the linker resolves: a search directory applies to every
;; library, and libraries and archives form one group or are searched
;; repeatedly. A raw argument may be one half of a positional pair such as
;; `--whole-archive`, so another scope's copy stays.
(define (native-link-values
  [facts : (& NativeLinkFacts)]
  [kind : NativeLinkKind]) : process.ProcessStringList
  (let
    [out : cli_svec.Vec (cli_svec.new)]
    [seen : value_set.Set (value_set.new)]
    (for [i (iterator.range 0 (fact_vec.len (& facts.rows)))]
      (let
        [fact (& (array-ref facts.rows.slots i))]
        (when
          (native-link-kind? fact (& kind))
          (let
            [key : String
              (match (& kind)
                ;; The length says where the scope ends and the value starts.
                [(RawArg)
                  (str_cat.str-cat
                    (string.int->string (string.string-length (& fact.scope)))
                    ":"
                    (& fact.scope)
                    (& fact.value))]
                [_ (string.copy (& fact.value))])]
            (unless
              (value_set.contains-borrowed? (& seen) (& key))
              (value_set.insert! seen key)
              (cli_svec.push-ref! (&mut out) (string.copy (& fact.value))))))))
    (process.args-from-string-vec (& out))))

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

;; Who declared `fact`, such as "package `w` (w/typelisp.pkg) field
;; `linux-libraries`".
(define (native-link-declared-by [fact : (& NativeLinkFact)]) : String
  (match (& fact.origin)
    [(Cli option _) (string.copy option)]
    [(Extern symbol path)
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