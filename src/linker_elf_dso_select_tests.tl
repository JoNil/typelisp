;; DSO provider selection (#8293) over the checked DSO fixtures: libfixture.so
;; (api@TL_1 hidden, api@@TL_2, weak_api@@TL_1; needs libc.so.6), its Clang
;; twin with the same soname, musl 1.2.5 libc.so (unversioned, no soname) and
;; glibc's real libc.so linker script.
(import linker_elf_dso_select as select)
(import linker_elf_dso_reader as dso)
(import linker_elf_object_reader as elf)
(import linker_script_subset as script)
(import native_link_manifest_types as native)
(import stdlib.byte_buf)
(import stdlib.clone)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat_runtime as cat)
(import stdlib.vector)
(import (vector.vector select.ObjectSymbol core) as object_symbols)
(import stdlib.test)

(define (new-object) : select.ObjectView
  (select.ObjectView (object_symbols.new)))

(define (add-symbol!
  [view : (&mut select.ObjectView)]
  [symbol : select.ObjectSymbol]) : unit
  (object_symbols.push-ref! (&mut view.symbols) symbol))

;: A deterministic text projection: providers with their versions, bindings,
;: trace and diagnostics.
(define (render
  [selection : (& se select.DsoSelection)]
  [request : (& r select.SelectRequest)]) : String
  (let
    [out : String ""]
    (for [k (iterator.range 0 selection.needed.len)]
      (let
        [p : (& se select.NeededProvider)
          (& (array-ref selection.needed.slots k))]
        [f : (& r select.SelectFile) (select.file-at request p.file)]
        (set! out (cat.str-cat out "needed " (& p.name) " " (& f.label) "\n"))
        (for [j (iterator.range 0 p.versions.len)]
          (let
            [v : (& se select.NeededVersion) (& (array-ref p.versions.slots j))]
            (set!
              out
              (cat.str-cat
                out
                "  version "
                (& v.name)
                " hash "
                (string.int->string v.hash)
                " index "
                (string.int->string v.index)
                "\n"))))))
    (for [i (iterator.range 0 selection.bindings.len)]
      (let
        [b : (& se select.Binding) (& (array-ref selection.bindings.slots i))]
        [target : String
          (match b.target
            [(Unbound)
              (if b.weak
                "unbound weak"
                "unbound")]
            [(BoundOutput) "output"]
            [(BoundObject file)
              (let
                [f : (& r select.SelectFile) (select.file-at request file)]
                (cat.str-cat "object " (& f.label)))]
            [(BoundMember file member)
              (let
                [f : (& r select.SelectFile) (select.file-at request file)]
                (cat.str-cat
                  "member "
                  (& f.label)
                  "["
                  (string.int->string member)
                  "]"))]
            [(BoundDso needed symbol version)
              (let
                [p : (& se select.NeededProvider)
                  (& (array-ref selection.needed.slots needed))]
                (cat.str-cat
                  "dso "
                  (& p.name)
                  " symbol "
                  (string.int->string symbol)
                  " "
                  (if (< version 0)
                    "unversioned"
                    (string.copy (& (array-ref p.versions.slots version).name)))))])]
        (set!
          out
          (cat.str-cat out "binding " (& b.reference) " -> " target "\n"))))
    (for [i (iterator.range 0 selection.trace.len)]
      (set!
        out
        (cat.str-cat out "trace " (& (array-ref selection.trace.slots i)) "\n")))
    (for [i (iterator.range 0 selection.diagnostics.len)]
      (set!
        out
        (cat.str-cat
          out
          "error "
          (select.diagnostic-message
            (& (array-ref selection.diagnostics.slots i)))
          "\n")))
    out))

(include-bin gcc-both "../tests/fixtures/elf-dso/gcc-both.in")

(include-bin clang-both "../tests/fixtures/elf-dso/clang-both.in")

(include-bin no-sections "../tests/fixtures/elf-dso/no-sections.in")

(include-bin musl "../tests/fixtures/elf-dso/musl-1.2.5.in")

(include-bin
  glibc-libc
  "../tests/fixtures/linker-scripts/arch-glibc-2.44-libc.so")

(define (dso-body [data : (& d (__tl_dyn-array u8))]) : select.InputBody
  (let
    [request : dso.DsoReadRequest
      (dso.DsoReadRequest
        (elf.ElfIdentity (cast 1 : u64) (cast 1 : u64))
        (dso.default-limits))]
    (match (dso.read-dso data (& request))
      [(ReadFailed error) (io.panic (& error.field))]
      [(ReadDso object)
        (match (select.dso-view (& object))
          [(ViewReady view) (select.DsoInput view (clone.deep (deref data)))]
          [(ViewFailed error) (io.panic (& error.field))])])))

(define (script-body [data : (& d (__tl_dyn-array u8))]) : select.InputBody
  (let
    [limits : script.LinkerScriptLimits (script.default-limits)]
    (match (script.read-linker-script "libc.so" data (& limits))
      [(Ok read) (select.ScriptInput read (__tl_make-array i64 0))]
      [(Err error) (io.panic (& error.message))])))

(define (strong! [o : (&mut select.ObjectView)] [name : (& str)]) : unit
  (add-symbol! o (select.ObjectSymbol (string.copy name) false false false)))

(define (weak! [o : (&mut select.ObjectView)] [name : (& str)]) : unit
  (add-symbol! o (select.ObjectSymbol (string.copy name) false true false)))

(define (def! [o : (&mut select.ObjectView)] [name : (& str)]) : unit
  (add-symbol! o (select.ObjectSymbol (string.copy name) true false false)))

(define (use! [request : (&mut select.SelectRequest)] [file : i64]) : unit
  (select.add-event! request (select.UseFile file)))

(define (as-needed! [request : (&mut select.SelectRequest)] [on : bool]) : unit
  (select.add-event! request (select.AsNeeded on)))

(define (rendered [request : (& select.SelectRequest)]) : String
  (let
    [selection : select.DsoSelection (select.select request)]
    (render (& selection) request)))

(define (expect
  [request : (& select.SelectRequest)]
  [expected : String]
  [what : String]) : unit
  (test.assert-owned-string-eq (rendered request) expected what))

;; main.o references api, api@TL_1, weak_api (weakly) and puts.
(define (main-object) : select.ObjectView
  (let
    [o : select.ObjectView (new-object)]
    (def! (&mut o) "main")
    (strong! (&mut o) "api")
    (strong! (&mut o) "api@TL_1")
    (weak! (&mut o) "weak_api")
    (strong! (&mut o) "puts")
    o))

(define (ordered [fixture-first : bool] [declare-libc : bool]) : select.SelectRequest
  (let
    [r : select.SelectRequest (select.new-request)]
    [main : i64
      (select.add-file! (&mut r) "main.o" (select.ObjectInput (main-object)))]
    [fixture : i64
      (select.add-file! (&mut r) "libfixture.so" (dso-body (& gcc-both)))]
    [libc : i64 (select.add-file! (&mut r) "libc.musl.so" (dso-body (& musl)))]
    (when
      declare-libc
      (select.declare! (&mut r) "sys" "libc.so.6" "/sys/libc.so.6" libc))
    (select.add-event! (&mut r) (select.SearchRoot "sys"))
    (use! (&mut r) main)
    (if fixture-first
      (begin
        (use! (&mut r) fixture)
        (use! (&mut r) libc))
      (begin
        (use! (&mut r) libc)
        (use! (&mut r) fixture)))
    r))

(test
  dso-select-library-order-default-and-non-default-versions
  (expect
    (& (ordered true true))
    "needed libfixture.so libfixture.so
  version TL_2 hash 365090 index 3
  version TL_1 hash 365089 index 2
needed libc.musl.so libc.musl.so
binding api -> dso libfixture.so symbol 6 TL_2
binding api@TL_1 -> dso libfixture.so symbol 7 TL_1
binding weak_api -> dso libfixture.so symbol 9 TL_1
binding puts -> dso libc.musl.so symbol 129 unversioned
trace kept libfixture.so: linked outside AS_NEEDED
trace kept libc.musl.so: linked outside AS_NEEDED
trace transitive libfixture.so needs libc.so.6: declared
"
    "fixture first, hidden TL_1 only by name")
  (let
    [selection : select.DsoSelection (select.select (& (ordered false true)))]
    (test.assert-i64-eq selection.needed.len 2 "two providers")
    (test.assert-owned-string-eq
      (string.copy (& (array-ref selection.needed.slots 0).name))
      "libc.musl.so"
      "manifest order is DT_NEEDED order")
    (test.assert-i64-eq selection.diagnostics.len 0 "usable")))

(test
  dso-select-transitive-needed-present-and-missing
  (expect
    (& (ordered true false))
    "needed libfixture.so libfixture.so
  version TL_2 hash 365090 index 3
  version TL_1 hash 365089 index 2
needed libc.musl.so libc.musl.so
binding api -> dso libfixture.so symbol 6 TL_2
binding api@TL_1 -> dso libfixture.so symbol 7 TL_1
binding weak_api -> dso libfixture.so symbol 9 TL_1
binding puts -> dso libc.musl.so symbol 129 unversioned
trace kept libfixture.so: linked outside AS_NEEDED
trace kept libc.musl.so: linked outside AS_NEEDED
error libfixture.so needs libc.so.6, which no profile search root declares
"
    "undeclared transitive provider"))

(define (puts-only [weak : bool] [fixture-as-needed : bool] [libc-region : i64]) : select.SelectRequest
  (let
    [r : select.SelectRequest (select.new-request)]
    [o : select.ObjectView (new-object)]
    (if weak
      (weak! (&mut o) "puts")
      (strong! (&mut o) "puts"))
    (let
      [main : i64 (select.add-file! (&mut r) "main.o" (select.ObjectInput o))]
      [fixture : i64
        (select.add-file! (&mut r) "libfixture.so" (dso-body (& gcc-both)))]
      [libc : i64
        (select.add-file! (&mut r) "libc.musl.so" (dso-body (& musl)))]
      (select.declare! (&mut r) "sys" "libc.so.6" "/sys/libc.so.6" libc)
      (select.add-event! (&mut r) (select.SearchRoot "sys"))
      (use! (&mut r) main)
      (as-needed! (&mut r) fixture-as-needed)
      (use! (&mut r) fixture)
      ;; 0: AS_NEEDED, 1: AS_NEEDED closed by an explicit no-as-needed region
      (as-needed! (&mut r) true)
      (when (= libc-region 1) (as-needed! (&mut r) false))
      (use! (&mut r) libc)
      (as-needed! (&mut r) false)
      r)))

(test
  dso-select-as-needed-kept-dropped-and-no-as-needed-region
  (expect
    (& (puts-only false true 0))
    "needed libc.musl.so libc.musl.so
binding puts -> dso libc.musl.so symbol 129 unversioned
trace dropped libfixture.so: AS_NEEDED and binds no strong unresolved reference
trace unmodelled libfixture.so: no needed DSO lists libfixture.so in DT_NEEDED; references from needed DSOs are not modelled
trace kept libc.musl.so: AS_NEEDED, binds puts
"
    "AS_NEEDED keeps only the referenced provider")
  (expect
    (& (puts-only true true 0))
    "binding puts -> unbound weak
trace dropped libfixture.so: AS_NEEDED and binds no strong unresolved reference
trace unmodelled libfixture.so: no needed DSO lists libfixture.so in DT_NEEDED; references from needed DSOs are not modelled
trace dropped libc.musl.so: AS_NEEDED and binds no strong unresolved reference
trace unmodelled libc.musl.so: no needed DSO lists libc.musl.so in DT_NEEDED; references from needed DSOs are not modelled
"
    "a weak reference retains nothing")
  (expect
    (& (puts-only true true 1))
    "needed libc.musl.so libc.musl.so
binding puts -> dso libc.musl.so symbol 129 unversioned
trace dropped libfixture.so: AS_NEEDED and binds no strong unresolved reference
trace unmodelled libfixture.so: no needed DSO lists libfixture.so in DT_NEEDED; references from needed DSOs are not modelled
trace kept libc.musl.so: linked outside AS_NEEDED
"
    "an explicit no-as-needed region retains the provider"))

(define (preference [static : bool]) : select.SelectRequest
  (let
    [r : select.SelectRequest (select.new-request)]
    [o : select.ObjectView (new-object)]
    [member : select.ObjectView (new-object)]
    [members (select.new-members)]
    (strong! (&mut o) "api")
    (def! (&mut member) "api")
    (strong! (&mut member) "puts")
    (select.add-member! (&mut members) member)
    (let
      [main : i64 (select.add-file! (&mut r) "main.o" (select.ObjectInput o))]
      [shared : i64
        (select.add-file! (&mut r) "libfixture.so" (dso-body (& gcc-both)))]
      [archive : i64
        (select.add-file! (&mut r) "libfixture.a" (select.ArchiveInput members))]
      [libc : i64 (select.add-file! (&mut r) "libc.so" (dso-body (& musl)))]
      (select.declare!
        (&mut r)
        "lib"
        "libfixture.so"
        "/lib/libfixture.so"
        shared)
      (select.declare!
        (&mut r)
        "lib"
        "libfixture.a"
        "/lib/libfixture.a"
        archive)
      (select.declare! (&mut r) "lib" "libc.so" "/lib/libc.so" libc)
      (select.declare! (&mut r) "lib" "libc.so.6" "/lib/libc.so.6" libc)
      (select.add-event! (&mut r) (select.SearchRoot "empty"))
      (select.add-event! (&mut r) (select.SearchRoot "lib"))
      (use! (&mut r) main)
      (select.add-event!
        (&mut r)
        (select.Preference
          (if static
            (native.PreferStatic)
            (native.PreferDynamic))))
      (select.add-event! (&mut r) (select.Lookup "fixture"))
      (select.add-event! (&mut r) (select.Preference (native.PreferDynamic)))
      (select.add-event! (&mut r) (select.Lookup "c"))
      (select.add-event! (&mut r) (select.Lookup "none"))
      r)))

(test
  dso-select-static-and-dynamic-preference-regions
  (expect
    (& (preference true))
    "needed libc.so libc.so
binding api -> member libfixture.a[0]
binding puts -> dso libc.so symbol 129 unversioned
trace rejected -lfixture: empty/libfixture.a is not declared by the profile
trace rejected -lfixture: lib/libfixture.so is outside the static preference region
trace found -lfixture: lib/libfixture.a
trace pulled libfixture.a member 0 for api
trace rejected -lc: empty/libc.so is not declared by the profile
trace rejected -lc: empty/libc.a is not declared by the profile
trace found -lc: lib/libc.so
trace kept libc.so: linked outside AS_NEEDED
trace rejected -lnone: empty/libnone.so is not declared by the profile
trace rejected -lnone: empty/libnone.a is not declared by the profile
trace rejected -lnone: lib/libnone.so is not declared by the profile
trace rejected -lnone: lib/libnone.a is not declared by the profile
error -lnone: no search root declares a candidate
"
    "static region chooses the archive")
  (expect
    (& (preference false))
    "needed libfixture.so libfixture.so
  version TL_2 hash 365090 index 3
needed libc.so libc.so
binding api -> dso libfixture.so symbol 6 TL_2
trace rejected -lfixture: empty/libfixture.so is not declared by the profile
trace rejected -lfixture: empty/libfixture.a is not declared by the profile
trace found -lfixture: lib/libfixture.so
trace kept libfixture.so: linked outside AS_NEEDED
trace rejected -lc: empty/libc.so is not declared by the profile
trace rejected -lc: empty/libc.a is not declared by the profile
trace found -lc: lib/libc.so
trace kept libc.so: linked outside AS_NEEDED
trace rejected -lnone: empty/libnone.so is not declared by the profile
trace rejected -lnone: empty/libnone.a is not declared by the profile
trace rejected -lnone: lib/libnone.so is not declared by the profile
trace rejected -lnone: lib/libnone.a is not declared by the profile
trace transitive libfixture.so needs libc.so.6: declared
error -lnone: no search root declares a candidate
"
    "dynamic region chooses the shared object"))

(test
  dso-select-missing-provider-and-missing-version
  (let
    [r : select.SelectRequest (select.new-request)]
    [o : select.ObjectView (new-object)]
    (strong! (&mut o) "nosuch")
    (strong! (&mut o) "api@TL_3")
    (strong! (&mut o) "api@@TL_1")
    (let
      [main : i64 (select.add-file! (&mut r) "main.o" (select.ObjectInput o))]
      [fixture : i64
        (select.add-file! (&mut r) "libfixture.so" (dso-body (& gcc-both)))]
      (select.declare! (&mut r) "sys" "libc.so.6" "/sys/libc.so.6" fixture)
      (select.add-event! (&mut r) (select.SearchRoot "sys"))
      (use! (&mut r) main)
      (use! (&mut r) fixture)
      (expect
        (& r)
        "needed libfixture.so libfixture.so
binding nosuch -> unbound
binding api@TL_3 -> unbound
binding api@@TL_1 -> unbound
trace kept libfixture.so: linked outside AS_NEEDED
trace transitive libfixture.so needs libc.so.6: declared
error no selected input provides `nosuch`
error `api@TL_3`: libfixture.so lacks version TL_3 (available: api@@TL_2, api@TL_1)
error `api@@TL_1`: libfixture.so lacks default version TL_1 (available: api@@TL_2, api@TL_1)
"
        "exact diagnostics"))))

(test
  dso-select-script-alias-keeps-first-retained-provider
  (let
    [r : select.SelectRequest (select.new-request)]
    [o : select.ObjectView (new-object)]
    [profile : i64
      (select.add-file!
        (&mut r)
        "/usr/lib/libfixture.so"
        (dso-body (& gcc-both)))]
    [alias : i64
      (select.add-file! (&mut r) "/lib/libfixture.so" (dso-body (& gcc-both)))]
    [text (byte_buf.from-string "INPUT ( /lib/libfixture.so )")]
    [script : i64
      (select.add-file! (&mut r) "fixture.ld" (script-body (& text.slots)))]
    (select.declare! (&mut r) "sys" "libfixture.so" "/lib/libfixture.so" alias)
    (select.declare! (&mut r) "sys" "libc.so.6" "/sys/libc.so.6" profile)
    (select.add-event! (&mut r) (select.SearchRoot "sys"))
    (as-needed! (&mut r) true)
    (use! (&mut r) profile)
    (strong! (&mut o) "api@TL_1")
    (let
      [main : i64 (select.add-file! (&mut r) "main.o" (select.ObjectInput o))]
      (use! (&mut r) main))
    (use! (&mut r) script)
    (as-needed! (&mut r) false)
    (use! (&mut r) profile)
    (expect
      (& r)
      "needed libfixture.so /lib/libfixture.so
  version TL_1 hash 365089 index 2
binding api@TL_1 -> dso libfixture.so symbol 7 TL_1
trace dropped /usr/lib/libfixture.so: AS_NEEDED and binds no strong unresolved reference
trace unmodelled /usr/lib/libfixture.so: no needed DSO lists libfixture.so in DT_NEEDED; references from needed DSOs are not modelled
trace kept /lib/libfixture.so: AS_NEEDED, binds api@TL_1
trace reused /lib/libfixture.so: identical input /usr/lib/libfixture.so
trace transitive libfixture.so needs libc.so.6: declared
"
      "a dropped event reserves no name and a later alias keeps the original binding")))

;; Each expansion competes twice with libfixture.so, then visits the same
;; files under AS_NEEDED. Only the two byte comparisons can be shared.
(test
  dso-select-repeated-script-providers
  (let
    [r (ordered true true)]
    [alias (select.add-file! (&mut r) "alias.so" (dso-body (& gcc-both)))]
    [other (select.add-file! (&mut r) "other.so" (dso-body (& no-sections)))]
    [text
      (byte_buf.from-string
        "INPUT ( /alias /other AS_NEEDED ( /alias /other ) )")]
    [script
      (select.add-file! (&mut r) "repeat.ld" (script-body (& text.slots)))]
    [count : i64 2048]
    (select.declare! (&mut r) "sys" "alias.so" "/alias" alias)
    (select.declare! (&mut r) "sys" "other.so" "/other" other)
    (for [i (iterator.range 0 count)]
      (use! (&mut r) script))
    (let
      [s (select.select (& r))]
      (test.assert-i64-eq s.needed.len 2 "original providers only")
      (test.assert-i64-eq s.diagnostics.len count "one collision per expansion")
      ;; Two original keeps, five traces per expansion, one transitive check.
      (test.assert-i64-eq
        s.trace.len
        (+ 3 (* 5 count))
        "all occurrences traced")
      (for [i (iterator.range 0 count)]
        (let
          [at (+ 2 (* 5 i))]
          (test.assert-string-eq
            (& (array-ref s.trace.slots at))
            "reused libfixture.so: identical input alias.so"
            "alias still traced")
          (test.assert-string-eq
            (& (array-ref s.trace.slots (+ at 1)))
            "dropped alias.so: AS_NEEDED and binds no strong unresolved reference"
            "AS_NEEDED precedes alias reuse")
          (test.assert-string-eq
            (& (array-ref s.trace.slots (+ at 3)))
            "dropped other.so: AS_NEEDED and binds no strong unresolved reference"
            "AS_NEEDED precedes ambiguity")
          (test.assert-owned-string-eq
            (select.diagnostic-message (& (array-ref s.diagnostics.slots i)))
            "DT_NEEDED libfixture.so is provided by both libfixture.so and other.so"
            "distinct input still diagnosed"))))))

(test
  dso-select-ambiguous-provider
  (let
    [r : select.SelectRequest (select.new-request)]
    [o : select.ObjectView (new-object)]
    (strong! (&mut o) "api")
    (let
      [main : i64 (select.add-file! (&mut r) "main.o" (select.ObjectInput o))]
      [gcc : i64
        (select.add-file! (&mut r) "gcc/libfixture.so" (dso-body (& gcc-both)))]
      [clang : i64
        (select.add-file!
          (&mut r)
          "clang/libfixture.so"
          (dso-body (& clang-both)))]
      (select.declare! (&mut r) "sys" "libc.so.6" "/sys/libc.so.6" gcc)
      (select.add-event! (&mut r) (select.SearchRoot "sys"))
      (use! (&mut r) main)
      (use! (&mut r) gcc)
      (use! (&mut r) gcc)
      (use! (&mut r) clang)
      (let
        [selection : select.DsoSelection (select.select (& r))]
        (test.assert-i64-eq selection.needed.len 1 "one DT_NEEDED row")
        (test.assert-i64-eq selection.diagnostics.len 1 "one ambiguity")
        (test.assert-owned-string-eq
          (select.diagnostic-message
            (& (array-ref selection.diagnostics.slots 0)))
          "DT_NEEDED libfixture.so is provided by both gcc/libfixture.so and clang/libfixture.so"
          "both inputs named"))
      ;; The same length, SONAME and exports, differing only in ELF header
      ;; bytes that locate the section table.
      (let
        [other : i64
          (select.add-file!
            (&mut r)
            "stripped/libfixture.so"
            (dso-body (& no-sections)))]
        (use! (&mut r) other)
        (let
          [selection : select.DsoSelection (select.select (& r))]
          (test.assert-i64-eq
            selection.diagnostics.len
            2
            "both collisions survive")
          (test.assert-owned-string-eq
            (select.diagnostic-message
              (& (array-ref selection.diagnostics.slots 1)))
            "DT_NEEDED libfixture.so is provided by both gcc/libfixture.so and stripped/libfixture.so"
            "identical metadata does not establish provider identity"))))))

;; glibc's libc.so script, with musl standing in for libc.so.6 and libfixture
;; for the AS_NEEDED loader.
(define (glibc-script [needs-loader : bool]) : select.SelectRequest
  (let
    [r : select.SelectRequest (select.new-request)]
    [o : select.ObjectView (new-object)]
    [member : select.ObjectView (new-object)]
    [members (select.new-members)]
    (strong! (&mut o) "puts")
    (strong! (&mut o) "nonshared_helper")
    (when needs-loader (strong! (&mut o) "api"))
    (def! (&mut member) "nonshared_helper")
    (strong! (&mut member) "__cxa_atexit")
    (select.add-member! (&mut members) member)
    (let
      [main : i64 (select.add-file! (&mut r) "main.o" (select.ObjectInput o))]
      [libc : i64 (select.add-file! (&mut r) "libc.so.6" (dso-body (& musl)))]
      [nonshared : i64
        (select.add-file!
          (&mut r)
          "libc_nonshared.a"
          (select.ArchiveInput members))]
      [loader : i64
        (select.add-file!
          (&mut r)
          "ld-linux-x86-64.so.2"
          (dso-body (& gcc-both)))]
      [libc-script : i64
        (select.add-file! (&mut r) "libc.so" (script-body (& glibc-libc)))]
      (select.declare! (&mut r) "sys" "libc.so" "/usr/lib/libc.so" libc-script)
      (select.declare! (&mut r) "sys" "libc.so.6" "/usr/lib/libc.so.6" libc)
      (select.declare!
        (&mut r)
        "sys"
        "libc_nonshared.a"
        "/usr/lib/libc_nonshared.a"
        nonshared)
      (select.declare!
        (&mut r)
        "sys"
        "ld-linux-x86-64.so.2"
        "/usr/lib/ld-linux-x86-64.so.2"
        loader)
      (select.add-event! (&mut r) (select.SearchRoot "sys"))
      (use! (&mut r) main)
      (select.add-event! (&mut r) (select.Lookup "c"))
      r)))

(test
  dso-select-glibc-libc-script-group-and-as-needed
  (expect
    (& (glibc-script false))
    "needed libc.so.6 libc.so.6
binding puts -> dso libc.so.6 symbol 129 unversioned
binding nonshared_helper -> member libc_nonshared.a[0]
binding __cxa_atexit -> dso libc.so.6 symbol 1093 unversioned
trace found -lc: sys/libc.so
trace kept libc.so.6: linked outside AS_NEEDED
trace pulled libc_nonshared.a member 0 for nonshared_helper
trace dropped ld-linux-x86-64.so.2: AS_NEEDED and binds no strong unresolved reference
trace unmodelled ld-linux-x86-64.so.2: no needed DSO lists libfixture.so in DT_NEEDED; references from needed DSOs are not modelled
"
    "unreferenced AS_NEEDED loader is dropped")
  (expect
    (& (glibc-script true))
    "needed libc.so.6 libc.so.6
needed libfixture.so ld-linux-x86-64.so.2
  version TL_2 hash 365090 index 3
binding puts -> dso libc.so.6 symbol 129 unversioned
binding nonshared_helper -> member libc_nonshared.a[0]
binding api -> dso libfixture.so symbol 6 TL_2
binding __cxa_atexit -> dso libc.so.6 symbol 1093 unversioned
trace found -lc: sys/libc.so
trace kept libc.so.6: linked outside AS_NEEDED
trace pulled libc_nonshared.a member 0 for nonshared_helper
trace kept ld-linux-x86-64.so.2: AS_NEEDED, binds api
trace transitive libfixture.so needs libc.so.6: declared
"
    "referenced AS_NEEDED loader is kept"))

(test
  dso-select-deterministic-for-identical-manifests
  (test.assert-owned-string-eq
    (rendered (& (glibc-script true)))
    (rendered (& (glibc-script true)))
    "identical manifests select identically"))