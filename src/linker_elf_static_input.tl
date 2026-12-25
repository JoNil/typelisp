;; Translate checked ET_REL records and the selected ordinary GNU ar members
;; to the link graph. Only compiler-owned objects enter this profile.
(import compiler_object_layout as object_layout)
(import linker_elf_object_reader as elf)
(import linker_ar_dialect_reader as ar)
(import linker_archive_core as archive)
(import linker_elf_static_dwarf_profile as dwarf)
(import linker_static_graph as graph)
(import linker_gc_core as gc)
(import linker_explain as explain)
(import compiler_eh_frame as eh)
(import linker_elf_sframe as sframe_input)
(import stdlib.arena)
(import stdlib.byte_buf)
(import stdlib.iterator)
(import stdlib.byte_le as le)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as names)
(import stdlib.vector)
(import (vector.vector i64 core) as ints)
(import stdlib.string)
(import stdlib.str_cat_runtime as cat)

(define code : i64
  1)

;; Keep the physical extent for DWARF references to a losing COMDAT. Its
;; local section symbol still identifies that input, independent of the winner.
(define discarded-code : i64
  -2)
(define rodata : i64
  2)
(define abort-rows : i64
  3)
(define data : i64
  4)
(define bss : i64
  5)
(define tbss : i64
  6)
(define backtrace-map : i64
  7)
(define backtrace-strings : i64
  8)
(define unwind : i64
  9)
(define unwind-index : i64
  10)

;; Merged GNU SFrame: input tables and the synthetic output share the class.
(define sframe : i64
  11)

;; Initialized TLS (`.tdata`): only a dynamic image carries its template.
(define tdata : i64
  12)
(define first-map : i64
  -7)
(define past-map : i64
  -8)
(define first-string : i64
  -9)
(define past-string : i64
  -10)
(define first-row : i64
  -4)
(define past-rows : i64
  -5)

;; Boundaries of the preinit (0), init (1) and fini (2) arrays: kind K starts
;; at `(array-first K)` and ends at one less.
(define first-array : i64
  -11)
(define last-array : i64
  -16)

(define (array-first [kind : i64]) : i64
  (- first-array (* 2 kind)))

;; SHT_PREINIT_ARRAY, SHT_INIT_ARRAY or SHT_FINI_ARRAY as kind 0, 1 or 2.
(define (array-kind [section-type : i64]) : i64
  (match section-type
    [16 0]
    [14 1]
    [15 2]
    [_ -1]))

;; The array kind's section name.
(define (array-base [kind : i64]) : String
  (match kind
    [0 ".preinit_array"]
    [1 ".init_array"]
    [_ ".fini_array"]))

;; GNU ld also collects names with a dot suffix.
(define (section-family? [name : (& str)] [base : (& str)]) : bool
  (and
    (string.is-string-prefix-at name base 0)
    (or
      (= (string.string-length name) (string.string-length base))
      (= (string.string-ref name (string.string-length base)) '.'))))

;; Whether `name` is `.init_array` or `.fini_array` with an optional
;; `.<digits>` priority, or exactly `.preinit_array`, for an array of `kind`.
(define (array-name-fits? [name : (& str)] [kind : i64]) : bool
  (let
    [base (array-base kind)]
    [size (string.string-length (& base))]
    [length : i64 (string.string-length name)]
    (unless (section-family? name (& base)) (return false))
    (when (= length size) (return true))
    (when (or (= kind 0) (= length (+ size 1))) (return false))
    (for [i (iterator.range (+ size 1) length)]
      (let
        [digit : i64 (- (cast (string.string-ref name i) : i64) 48)]
        (when (or (< digit 0) (> digit 9)) (return false))))
    true))

;; A section of an array type named otherwise, or a section named like an
;; array with another type, which GNU ld would still collect into the array.
(define (array-mismatch? [section-type : i64] [name : (& str)]) : bool
  (let
    [kind : i64 (array-kind section-type)]
    (if (< kind 0)
      (and
        (>= (string.string-length name) 11)
        (match (string.string-ref name 1)
          ['p' (section-family? name (& (array-base 0)))]
          ['i' (section-family? name (& (array-base 1)))]
          ['f' (section-family? name (& (array-base 2)))]
          [_ false]))
      (not (array-name-fits? name kind)))))

;; The numeric priority an array section's name carries, -1 without one;
;; any priority past the graph's key limit reads as the limit.
(define (array-priority [s : (& elf.ElfSection)]) : i64
  (match s.priority
    [(Priority value)
      (if (< value (cast graph.array-priority-limit : u64))
        (cast value : i64)
        graph.array-priority-limit)]
    [(NoPriority) -1]))

;; GCC's legacy constructor tables run from the end in their own priority
;; order; the static profile rejects them rather than converting them.
(define (legacy-ctors? [name : (& str)]) : bool
  (and
    (>= (string.string-length name) 6)
    (match (string.string-ref name 1)
      ['c' (section-family? name ".ctors")]
      ['d' (section-family? name ".dtors")]
      [_ false])))

;; `string-from-bytes` aliases the input, so the graph keeps a copy: input
;; bytes end with the scratch arena that read them.
(define (span-name [bytes : (& b (__tl_dyn-array u8))] [span : (& elf.ElfSpan)]) : String
  (if (= span.size 0)
    ""
    (string.copy
      (&
        (unsafe
          (string-from-bytes
            (ptr-offset (__tl_array-data (deref bytes)) span.offset)
            span.size))))))

(define (has-dwarf-cu? [g : (& graph.Graph)]) : bool
  (for [i (iterator.range 0 g.sections.len)]
    (when
      (= (array-ref g.sections.slots i).class (+ dwarf.first dwarf.info))
      (return true)))
  false)

(define (metadata-kind [name : (& str)]) : i64
  (when (< (string.string-length name) 7) (return 0))
  (let
    [c (string.string-ref name 1)]
    (cond
      [(and (= c 'l') (string.eq name "tl_backtrace_map_data")) backtrace-map]
      [(and (= c 'e') (string.eq name ".eh_frame")) unwind]
      [(and (= c 's') (string.eq name ".sframe")) sframe]
      [(and (= c 'd') (string.is-string-prefix-at name ".debug_" 0))
        dwarf.first]
      [(and (= c 'z') (string.is-string-prefix-at name ".zdebug_" 0))
        dwarf.first]
      [else 0])))

;; SHF_GNU_RETAIN: keep the section without a reference.
(define gnu-retain : i64
  2097152)

;; Whether an input section is a retention root: SHF_GNU_RETAIN on ordinary
;; code or data whose group won. Losers and non-allocated sections have class
;; 0; metadata and associated tables only follow their owners.
(define (retain-root? [flags : u64] [class : i64]) : bool
  (and
    (elf.flag? flags gnu-retain)
    (>= class code)
    (or (<= class tbss) (= class tdata))
    (!= class abort-rows)))

;; The allocated notes an image drops: dropping `.note.gnu.property` never
;; claims a property, and the loader ignores crt1's `.note.ABI-tag`.
(define (dropped-note? [name : (& str)]) : bool
  (or (string.eq name ".note.gnu.property") (string.eq name ".note.ABI-tag")))

;; Read-only data flags (SHF_MERGE 16, SHF_STRINGS 32): plain SHF_ALLOC,
;; mergeable constants of any entry size, kept unmerged, or mergeable byte
;; strings.
(define (rodata-flags? [flags : i64] [entry-size : u64]) : bool
  (or
    (= flags 2)
    (and (= flags 18) (> entry-size (cast 0 : u64)))
    (and (= flags 50) (= entry-size (cast 1 : u64)))))

(define (storage
  [s : (& elf.ElfSection)]
  [name : (& str)]
  [meta : i64]
  [strip-debug : bool]) : i64
  (let
    [flags : i64
      (bit-and (cast s.flags : i64) (bit-not (bit-or 512 gnu-retain)))]
    (cond
      [(= meta backtrace-map)
        (if (and
          (= flags 130)
          (= s.section-type 1)
          (= s.alignment (cast 8 : u64))
          (= (% (cast s.size : i64) 64) 0))
          backtrace-map
          -1)]
      [(string.eq name "tl_backtrace_string_data")
        (if (and (= flags 2) (= s.section-type 1))
          backtrace-strings
          -1)]
      [(= meta dwarf.first)
        (cond
          [(and strip-debug (= (bit-and flags 2) 0)) 0]
          [(and
              (= s.flags (cast 0 : u64))
              (= s.section-type 1)
              (= s.alignment (cast 1 : u64))
              (= s.link 0)
              (= s.info 0)
              (= s.entry-size (cast 0 : u64)))
            (dwarf.storage name)]
          [else -1])]
      ;; Clang types its frame table SHT_X86_64_UNWIND, GNU as SHT_PROGBITS.
      [(= meta unwind)
        (if (and
          (= flags 2)
          (or (= s.section-type 1) (= s.section-type 1879048193))
          (<= s.alignment (cast 8 : u64)))
          unwind
          -1)]
      ;; GNU as types its SFrame table SHT_GNU_SFRAME.
      [(= meta sframe)
        (if (and
          (= flags 2)
          (= s.section-type 1879048180)
          (<= s.alignment (cast 8 : u64)))
          sframe
          -1)]
      [(dropped-note? name) 0]
      [(= (bit-and flags 2) 0) 0]
      [(and (= flags 6) (= s.section-type 1)) code]
      [(and (rodata-flags? flags s.entry-size) (= s.section-type 1)) rodata]
      [(and
          (= flags 130)
          (= s.section-type 1)
          (string.eq name "tl_abort_sites"))
        abort-rows]
      [(and (= flags 3) (= s.section-type 1)) data]
      ;; Constructor arrays are runs at the start of `.data`; see the layout.
      [(and (= flags 3) (>= (array-kind s.section-type) 0)) data]
      [(and (= flags 3) (= s.section-type 8)) bss]
      [(and (= flags 1027) (= s.section-type 8)) tbss]
      [(and (= flags 1027) (= s.section-type 1)) tdata]
      [else -1])))

(define (symbol-index
  [obj : (& o (elf.ElfObject input))]
  [id : (& elf.ElfEntryId)]) : i64
  (+ (array-ref obj.sections id.section.index).symbol-start id.index))

;; Mark an undefined referenced only from metadata (1), preserving ordinary
;; archive demand for mixed uses (2) and unreferenced declarations (0).
(define (metadata-symbol-uses
  [g : (& g graph.Graph)]
  [obj : (& o (elf.ElfObject input))]
  [base : i64]) : (__tl_dyn-array u8)
  (let
    [uses : (__tl_dyn-array u8) (__tl_make-array u8 (array-length obj.symbols))]
    (for [i (iterator.range 0 (array-length obj.relocations))]
      (let
        [r : (& o elf.ElfRelocation) (& (array-ref obj.relocations i))]
        [id : i64 (symbol-index obj (& r.symbol))]
        [s : (& g graph.LinkSection)
          (& (array-ref g.sections.slots (+ base r.target.index)))]
        (if (!= (metadata-kind (& s.name)) 0)
          (when
            (= (array-ref uses id) (cast 0 : u8))
            (set! (array-ref uses id) (cast 1 : u8)))
          (set! (array-ref uses id) (cast 2 : u8)))))
    uses))

(defenum ResultSymbol
  (Ok i64)
  (Err String))

;; An `.eh_frame` FDE names its code with R_X86_64_PC32 and an `.sframe`
;; function start with R_X86_64_PC64, both against a physical definition.
;; Returns the graph symbol for the edge. Ordinary name resolution stays
;; unchanged: only the metadata uses a private symbol for a discarded named
;; definition.
(define (code-start-symbol!
  [g : (&mut g graph.Graph)]
  [obj : (& o (elf.ElfObject input))]
  [r : (& o elf.ElfRelocation)]
  [base : i64]
  [symbol : i64]
  [sframe? : bool]) : ResultSymbol
  (let
    [sym : (& o elf.ElfSymbol)
      (& (array-ref obj.symbols (symbol-index obj (& r.symbol))))]
    [expected : String
      (if sframe?
        "sframe: expected PC64 relocation to defined code"
        "eh_frame: expected PC32 relocation to defined code")]
    (match sym.section
      [(DefinedSection id)
        (let
          [owner : i64 (+ base id.index)]
          [section : (& g graph.LinkSection)
            (& (array-ref g.sections.slots owner))]
          (unless
            (and
              (=
                r.number
                (if sframe?
                  24
                  2))
              (or (= section.class code) (= section.class discarded-code)))
            (return (Err expected)))
          (if (< (array-ref g.symbols.slots symbol).section 0)
            (begin
              (unless
                (<= sym.value (cast section.size : u64))
                (return
                  (Err
                    (if sframe?
                      "sframe: function range outside code owner"
                      "eh_frame: FDE range outside code owner"))))
              (try
                (graph.add-symbol!
                  g
                  (graph.LinkSymbol
                    ""
                    owner
                    (cast sym.value : i64)
                    false
                    false
                    false
                    false
                    0
                    0
                    0)))
              (Ok (- g.symbols.len 1)))
            (Ok symbol)))]
      [_ (Err expected)])))

(define (consume!
  [g : (&mut g graph.Graph)]
  [signatures : (&mut names.Map)]
  [obj : (& o (elf.ElfObject input))]
  [strip-debug : bool]) : graph.Status
  (let
    [base : i64 g.sections.len]
    [first-symbol : i64 g.symbols.len]
    [has-metadata : bool false]
    [uses : (__tl_dyn-array u8) (__tl_make-array u8 0)]
    [count : i64 (array-length obj.sections)]
    [debug-seen : (Array bool 6) (make-array bool 6)]
    [debug-count : i64 0]
    [debug-bytes : i64 0]
    [discard : (__tl_dyn-array bool) (__tl_make-array bool count)]
    (unless
      (and
        (= obj.header.flags 0)
        (= obj.header.entry (cast 0 : u64))
        (= obj.header.abi-version 0))
      (return (Err "unsupported ELF object ABI")))
    (for [i (iterator.range 0 (array-length obj.groups))]
      (let
        [group : (& o elf.ElfGroup) (& (array-ref obj.groups i))]
        [key : String
          (span-name
            obj.bytes
            (&
              (array-ref obj.symbols (symbol-index obj (& group.signature))).name))]
        (unless
          (= group.flags 1)
          (return (Err "unsupported ELF section group")))
        (when
          (and g.explain.enabled (names.contains-borrowed? signatures (& key)))
          (explain.record!
            (&mut g.explain)
            explain.symbol-group-loser
            (& key)
            -1
            g.sections.len))
        (unless
          (names.insert-if-absent-ref! signatures key 1)
          (explain.count! (&mut g.explain) explain.symbol-group-loser)
          (for [j (iterator.range 0 group.member-count)]
            (set!
              (array-ref
                discard
                (array-ref obj.members (+ group.member-start j)).index)
              true)))))
    (for [i (iterator.range 0 count)]
      (let
        [s : (& o elf.ElfSection) (& (array-ref obj.sections i))]
        (when
          (and
            (elf.flag? s.flags 128)
            (> s.link 0)
            (< s.link count)
            (array-ref discard s.link))
          (set! (array-ref discard i) true))))
    (for [i (iterator.range 0 count)]
      (let
        [s : (& o elf.ElfSection) (& (array-ref obj.sections i))]
        [name : String (span-name obj.bytes (& s.name))]
        [meta (metadata-kind (& name))]
        [initial (storage s (& name) meta strip-debug)]
        [class : i64
          (if (and (array-ref discard i) (!= meta dwarf.first))
            0
            initial)]
        (when
          (legacy-ctors? (& name))
          (return
            (Err
              (cat.str-cat "legacy .ctors/.dtors section is unsupported: " name))))
        (when
          (array-mismatch? s.section-type (& name))
          (return
            (Err
              (cat.str-cat
                "constructor array section name and type disagree: "
                name))))
        (when
          (= (array-priority s) graph.array-priority-limit)
          (return
            (Err
              (cat.str-cat
                "constructor array priority exceeds 536870911: "
                name))))
        (when
          (>= class dwarf.first)
          (let
            [slot (- class dwarf.first)]
            (when
              (= debug-count 0)
              (for [j (iterator.range 0 base)]
                (when
                  (>= (array-ref g.sections.slots j).class dwarf.first)
                  (return
                    (Err "multiple DWARF compilation units are unsupported")))))
            (when
              (array-ref debug-seen slot)
              (return (Err "duplicate DWARF section")))
            (set! (array-ref debug-seen slot) true)
            (+= debug-count 1)
            (+= debug-bytes s.payload.size)
            (when
              (> debug-bytes 268435456)
              (return (Err (graph.capacity! g "DWARF exceeds image limit"))))))
        (when (!= meta 0) (set! has-metadata true))
        (when
          (or
            (< class 0)
            (and s.gnu-stack (elf.flag? s.flags 4))
            (and
              (> class 0)
              (elf.flag? s.flags gnu-retain)
              (not (retain-root? s.flags class))))
          (return (Err (cat.str-cat "unsupported ELF section: " name))))
        (when
          (and (> class 0) (= s.alignment (cast 0 : u64)))
          (return (Err "invalid allocated section alignment")))
        (when
          (and
            (> class 0)
            (or
              (> s.alignment (cast 4096 : u64))
              (> s.size (cast 268435456 : u64))))
          (return (Err (graph.capacity! g "ELF section exceeds layout limits"))))
        (let
          [graph-class
            (if (and (array-ref discard i) (= initial code))
              discarded-code
              class)]
          [n : i64
            (if (and (> class 0) (!= s.section-type 8))
              s.payload.size
              0)]
          [contents : (__tl_dyn-array u8) (__tl_make-array u8 n)]
          (when
            (> n 0)
            (object_layout.compiler-object-layout-copy-bytes!
              (&mut contents)
              0
              obj.bytes
              s.payload.offset
              n))
          (let
            [section : graph.LinkSection
              (graph.LinkSection
                name
                graph-class
                (cast s.alignment : i64)
                (cast s.size : i64)
                contents
                -1
                -1
                ;; Non-allocated debug spans keep the input base for scanner provenance.
                (if (>= class dwarf.first)
                  base
                  0))]
            (if (>= class dwarf.first)
              (graph.add-metadata-section! g section)
              (graph.add-section! g section))
            ;; A losing group member or a non-allocated section can never
            ;; enter the image, with or without GC.
            (when
              (or (array-ref discard i) (= class 0))
              (graph.discard!
                g
                (- g.sections.len 1)
                (if (array-ref discard i)
                  (gc.GroupLoser)
                  (gc.NotAllocated))))
            ;; GNU ld keeps an SHF_GNU_RETAIN section of a selected input.
            (when
              (retain-root? s.flags class)
              (graph.root! g (- g.sections.len 1) (gc.Retain)))
            ;; Every array contribution of a selected input runs.
            (when
              (and (= class data) (>= (array-kind s.section-type) 0))
              (when
                (> g.sections.len 2147483648)
                (return
                  (Err (graph.capacity! g "too many ELF sections to order"))))
              (graph.add-init-array!
                g
                (- g.sections.len 1)
                (array-kind s.section-type)
                (array-priority s)))))))
    (when
      (> debug-count 0)
      (unless
        (and
          (array-ref debug-seen dwarf.abbrev)
          (array-ref debug-seen dwarf.line)
          (array-ref debug-seen dwarf.info)
          (or
            (and (= debug-count 4) (array-ref debug-seen dwarf.ranges))
            (and
              (= debug-count 5)
              (array-ref debug-seen dwarf.rnglists)
              (array-ref debug-seen dwarf.loclists))))
        (return (Err "incomplete TypeLisp DWARF section set"))))
    ;; A ring keeps every allocated peer live from any entry into a winning group.
    (for [i (iterator.range 0 (array-length obj.groups))]
      (let
        [group : (& o elf.ElfGroup) (& (array-ref obj.groups i))]
        [first : i64 -1]
        [last : i64 -1]
        (for [j (iterator.range 0 group.member-count)]
          (let
            [sec : i64
              (+ base (array-ref obj.members (+ group.member-start j)).index)]
            (when
              (and
                (> (array-ref g.sections.slots sec).class 0)
                (< (array-ref g.sections.slots sec).class backtrace-map))
              (if (< last 0)
                (set! first sec)
                (try (graph.link! g last sec (gc.GroupMember))))
              (set! last sec))))
        (when
          (and (>= last 0) (!= last first))
          (try (graph.link! g last first (gc.GroupMember))))))
    (for [i (iterator.range 0 count)]
      (when
        (= (array-ref g.sections.slots (+ base i)).class abort-rows)
        (let
          [owner : i64 (array-ref obj.sections i).link]
          (unless
            (and (> owner 0) (< owner count))
            (return (Err "invalid abort row owner")))
          (try (graph.link! g (+ base owner) (+ base i) (gc.Associative))))))
    (when has-metadata (set! uses (metadata-symbol-uses g obj base)))
    (for [i (iterator.range 0 (array-length obj.symbols))]
      (let
        [s : (& o elf.ElfSymbol) (& (array-ref obj.symbols i))]
        [name : String (span-name obj.bytes (& s.name))]
        [sec : i64
          (match s.section
            [(DefinedSection id)
              (if (and
                (array-ref discard id.index)
                (not
                  (and
                    (=
                      (array-ref g.sections.slots (+ base id.index)).class
                      discarded-code)
                    (match s.binding
                      [(Local) true]
                      [_ false])
                    (match s.symbol-type
                      [(SectionSymbol) true]
                      [_ false]))))
                graph.undefined
                (+ base id.index))]
            [(CommonSection) g.sections.len]
            [(Undefined)
              (if (= s.id.index 0)
                graph.absolute
                graph.undefined)]
            [(Absolute) graph.absolute]
            [_ -9])]
        [common : bool
          (match s.section
            [(CommonSection) true]
            [_ false])]
        [weak : bool
          (match s.binding
            [(Weak) true]
            [_ false])]
        [external : bool
          (match s.binding
            [(Local) false]
            [(Global) true]
            [(Weak) true]
            [_ false])]
        [tls : bool
          (match s.symbol-type
            [(TlsSymbol) true]
            [_ false])]
        (unless
          (match s.binding
            [(Local) true]
            [_ external])
          (return (Err "unsupported ELF symbol binding")))
        (when
          (and
            (>= sec base)
            (< sec (+ base count))
            (>= (array-ref g.sections.slots sec).class dwarf.first)
            external)
          (return (Err "external symbol in DWARF section")))
        (when
          (or
            (= sec -9)
            (match s.symbol-type
              [(GnuIfunc) true]
              [(UnknownSymbolType _) true]
              [_ false]))
          (return (Err (cat.str-cat "unsupported ELF symbol: " name))))
        (when
          common
          (unless
            (and
              external
              (not weak)
              (not tls)
              (> s.value (cast 0 : u64))
              (elf.alignment? s.value))
            (return (Err "invalid common symbol storage")))
          (when
            (or (> s.value (cast 4096 : u64)) (> s.size (cast 268435456 : u64)))
            (return
              (Err (graph.capacity! g "common symbol exceeds layout limits"))))
          (graph.add-section!
            g
            (graph.LinkSection
              (string.copy (& name))
              bss
              (cast s.value : i64)
              (cast s.size : i64)
              (__tl_make-array u8 0)
              -1
              -1
              0)))
        (when
          (and external (= s.name.size 0))
          (return (Err "unnamed external ELF symbol")))
        (when
          (and (not common) (>= sec 0))
          (let
            [size : u64 (array-ref obj.sections (- sec base)).size]
            (when
              (or (> s.value size) (> s.size (- size s.value)))
              (return
                (Err (cat.str-cat "ELF symbol outside its section: " name))))))
        (try
          (graph.add-symbol!
            g
            (graph.LinkSymbol
              name
              sec
              (if common
                0
                (cast s.value : i64))
              (and
                external
                (not
                  (and
                    has-metadata
                    (= sec graph.undefined)
                    (= (array-ref uses i) (cast 1 : u8)))))
              weak
              tls
              common
              (le.byte-le-at obj.bytes (+ s.id.offset 4))
              s.other
              (cast s.size : i64))))))
    (for [i (iterator.range 0 (array-length obj.relocations))]
      (let
        [r : (& o elf.ElfRelocation) (& (array-ref obj.relocations i))]
        [source : i64 (+ base r.target.index)]
        [class (array-ref g.sections.slots source).class]
        [symbol (+ first-symbol (symbol-index obj (& r.symbol)))]
        (when
          (> class 0)
          (when
            (= (array-ref g.sections.slots source).class backtrace-strings)
            (return (Err "unexpected relocation in backtrace string data")))
          (when
            (or (= class unwind) (= class sframe))
            (set!
              symbol
              (try (code-start-symbol! g obj r base symbol (= class sframe)))))
          (let
            [sym : (& g graph.LinkSymbol)
              (& (array-ref g.symbols.slots symbol))]
            (if (>= class dwarf.first)
              (unless
                (and
                  (= sym.info 3)
                  (>= sym.section base)
                  (< sym.section (+ base count))
                  (= sym.value 0))
                (return (Err "DWARF RELA requires a local section symbol")))
              (when
                (and
                  (>= sym.section 0)
                  (>=
                    (array-ref g.sections.slots sym.section).class
                    dwarf.first))
                (return (Err "allocated relocation references DWARF metadata")))))
          ;; Debug metadata depends on the code it describes, never the reverse.
          ;; Metadata and discarded sections are never expanded, so an edge from
          ;; one could not fire; a discarded group's metadata stays dead.
          (when
            (and
              (>= class dwarf.first)
              (>= (array-ref g.symbols.slots symbol).section 0)
              (graph.expandable? g (array-ref g.symbols.slots symbol).section)
              (!= (gc.outcome (& g.gc) (graph.node g source)) gc.discarded))
            (try
              (graph.link!
                g
                (array-ref g.symbols.slots symbol).section
                source
                (gc.DebugDependency))))
          (graph.add-edge!
            g
            source
            (graph.LinkEdge symbol (cast r.offset : i64) r.number r.addend -1)))))
    (for [i (iterator.range 0 count)]
      (when
        (= (array-ref g.sections.slots (+ base i)).class unwind)
        (try (defer-unwind! g (+ base i))))
      (when
        (= (array-ref g.sections.slots (+ base i)).class sframe)
        (try (sframe_input.defer! g (+ base i))))
      (when
        (= (array-ref g.sections.slots (+ base i)).class backtrace-map)
        (let
          [owner : i64 (array-ref obj.sections i).link]
          (unless
            (and
              (> owner 0)
              (< owner count)
              (= (array-ref g.sections.slots (+ base owner)).class code))
            (return (Err "invalid backtrace map owner")))
          (try (graph.defer-associated! g (+ base owner) (+ base i) -1 -1)))))
    (Ok)))

;; The decoder emits FDEs in physical record order. RELAs may be permuted.
(define (find-location [image : (& eh.CompilerEhFrameImage)] [offset : i64]) : i64
  (let
    [lo : i64 0]
    [hi : i64 (array-length image.fdes)]
    (while (< lo hi)
      (let
        [mid : i64 (/ (+ lo hi) 2)]
        (if (< (array-ref image.fdes mid).location-offset offset)
          (set! lo (+ mid 1))
          (set! hi mid))))
    (if (and
      (< lo (array-length image.fdes))
      (= (array-ref image.fdes lo).location-offset offset))
      lo
      -1)))

;; Each CIE and FDE is a GC record. A live code owner retains its FDE and an
;; FDE its CIE, so unwind metadata never roots code. A record that does not
;; decode or bind here is reported by the unwind stage after GC, which reuses
;; the decoded image.
(define (defer-unwind! [g : (&mut graph.Graph)] [section : i64]) : graph.Status
  (let
    [limits : eh.CompilerEhFrameLimits (eh.compiler-eh-frame-default-limits)]
    [records : i64 -1]
    [decoded : i64 -1]
    (match (eh.compiler-eh-frame-decode
      (& (array-ref g.sections.slots section).bytes)
      section
      (& limits))
      [(Err _) unit]
      [(Ok image)
        (let
          [cies : i64 (gc.count (& g.gc))]
          (for [i (iterator.range 0 (array-length image.cies))]
            (gc.add-node! (&mut g.gc) gc.record section))
          (set! records (gc.count (& g.gc)))
          (for [i (iterator.range 0 (array-length image.fdes))]
            (gc.add-node! (&mut g.gc) gc.record section))
          (for [i (iterator.range 0 (array-length image.fdes))]
            (try
              (graph.gc-status
                (gc.add-edge!
                  (&mut g.gc)
                  (+ records i)
                  (+ cies (array-ref image.fdes i).cie)
                  (gc.UnwindCie)))))
          (let
            [edge : i64 (array-ref g.sections.slots section).first-edge]
            (while (>= edge 0)
              (let
                [r : graph.LinkEdge (array-ref g.edges.slots edge)]
                [id : i64 (find-location (& image) r.offset)]
                [owner : i64 (array-ref g.symbols.slots r.symbol).section]
                (when
                  (and (>= id 0) (>= owner 0))
                  (try
                    (graph.gc-status
                      (gc.add-edge!
                        (&mut g.gc)
                        (graph.node g owner)
                        (+ records id)
                        (gc.UnwindFde)))))
                (set! edge r.next))))
          (set! decoded (graph.keep-unwind-image! g image)))])
    (graph.defer-associated! g graph.per-record-owner section records decoded)))

(define max-input : i64
  536870912)

(define (compiler-request [identity : i64]) : elf.ElfReadRequest
  (let
    [limits : elf.ElfLimits (elf.default-limits)]
    ;; Permit a full-size image payload plus non-loadable object metadata.
    (set! limits.max-input-bytes max-input)
    (elf.ElfReadRequest
      (elf.ElfIdentity (cast identity : u64) (cast 0 : u64))
      limits)))

(define (read-error
  [g : (&mut graph.Graph)]
  [error : (& elf.ElfError)]
  [path : (& str)]
  [member : i64]
  [base : i64]) : graph.Status
  (let
    [capacity
      (match error.kind
        [(or (InputLimit) (SectionLimit) (SymbolLimit) (RelocationLimit)
             (GroupLimit) (NoteLimit) (StringLimit) (RetainedLimit) (WorkLimit))
          true]
        [_ false])]
    [reason
      (if capacity
        "ELF object exceeds reader capacity"
        "invalid ELF object")]
    [message
      (if (< member 0)
        (cat.str-cat
          (string.copy (& reason))
          " at byte "
          (string.int->string error.offset))
        (ar.diagnostic
          path
          member
          -1
          (+ base error.offset)
          (string.copy (& reason))))]
    (Err
      (cond
        [(not capacity) message]
        [(< member 0) (graph.capacity! g message)]
        [else (graph.archive-capacity! g path member (& reason) message)]))))

;; Copy one archive member once into the array the object reader borrows.
(define (member-bytes [text : (& str)] [start : i64] [count : i64]) : (__tl_dyn-array
    u8)
  (byte_buf.check-range (string.string-length text) start count)
  (let
    [out : (__tl_dyn-array u8) (__tl_make-array u8 count)]
    (unsafe
      (string.str-copy-bytes-into
        (ptr-offset (string-data text) start)
        (ptr-cast (__tl_array-data out) : (MutPtr u8))
        0
        count))
    out))

;; View a whole-file read as text without copying it. The String aliases
;; `contents.slots`, so the caller must keep `contents` alive and unchanged
;; for as long as the String is used.
(unsafe
  (define (file-text [contents : (& byte_buf.ByteBuf)]) : String
    (if (= contents.len 0)
      ""
      (unsafe
        (string-from-bytes
          (ptr-cast (__tl_array-data contents.slots) : (Ptr u8))
          contents.len)))))

;; The parsed object lives in a scratch arena that ends here: the graph keeps
;; only what `consume!` copies out of it.
(define (add-object!
  [g : (&mut graph.Graph)]
  [signatures : (&mut names.Map)]
  [bytes : (& b (__tl_dyn-array u8))]
  [strip-debug : bool]) : graph.Status
  (add-input! g signatures bytes strip-debug -1 -1 ""))

;; `add-object!` for member `member`, named `name`, of the ledger's file `file`,
;; or for that file itself where `member` is negative.
(define (add-input!
  [g : (&mut graph.Graph)]
  [signatures : (&mut names.Map)]
  [bytes : (& b (__tl_dyn-array u8))]
  [strip-debug : bool]
  [file : i64]
  [member : i64]
  [name : (& str)]) : graph.Status
  (with
    ([scratch (arena.make) arena.destroy-safe!])
    (let
      [parsed
        (in-arena
          scratch
          (elf.read-object bytes (& (compiler-request g.sections.len))))]
      (match parsed
        [(ReadObject obj)
          (explain.open-input! (&mut g.explain) file member name g.sections.len)
          (try (consume! g signatures (& obj) strip-debug))
          (explain.close-input! (&mut g.explain) g.sections.len)
          (Ok)]
        [(ReadFailed error) (read-error g (& error) "" -1 0)]))))

;; Heap keys are (archive pass * hint count + index). Demands introduced
;; behind the cursor belong to the following pass, as in a sequential scan.
;; Index names stay spans of the archive: `heads` buckets hint index + 1 by
;; name hash and `next` chains the bucket (0 ends it). A demanded name's hints
;; leave their chain when scheduled, so each name is requested once.
(defstruct Requests
  (heads (__tl_dyn-array i64))
  (mask i64)
  (next (__tl_dyn-array i64))
  (heap (__tl_dyn-array i64))
  (len i64))

(define (push! [q : (&mut Requests)] [key : i64]) : unit
  (let
    [i : i64 q.len]
    (+= q.len 1)
    (while (> i 0)
      (let
        [parent : i64 (/ (- i 1) 2)]
        (when (<= (array-ref q.heap parent) key) (break))
        (set! (array-ref q.heap i) (array-ref q.heap parent))
        (set! i parent)))
    (set! (array-ref q.heap i) key)))

(define (pop! [q : (&mut Requests)]) : i64
  (let
    [result : i64 (array-ref q.heap 0)]
    [key : i64 (array-ref q.heap (- q.len 1))]
    [i : i64 0]
    (-= q.len 1)
    (while (< (+ (* i 2) 1) q.len)
      (let
        [child : i64 (+ (* i 2) 1)]
        (when
          (and
            (< (+ child 1) q.len)
            (< (array-ref q.heap (+ child 1)) (array-ref q.heap child)))
          (+= child 1))
        (when (<= key (array-ref q.heap child)) (break))
        (set! (array-ref q.heap i) (array-ref q.heap child))
        (set! i child)))
    (set! (array-ref q.heap i) key)
    result))

(define (demand? [g : (& graph.Graph)] [winner : i64]) : bool
  (or
    (= winner graph.undefined)
    (and (>= winner 0) (array-ref g.symbols.slots winner).common)))

;; Bucket of the `n` name bytes at `start`, from the length and the first,
;; middle and last words: every index name is hashed once per archive.
(define (bucket [q : (& Requests)] [text : (& str)] [start : i64] [n : i64]) : i64
  (string.substring-bounds-check text start n)
  (let
    [h : i64 n]
    (unsafe
      (let
        [p : (Ptr u8) (ptr-offset (string-data text) start)]
        ;; A name has no alignment. Copy eight bytes at a time into a local
        ;; word, as in byte_le.read-u64.
        (if (>= n 8)
          (let
            [last (- n 8)]
            [word : i64 0]
            [dst (ptr-cast (ptr-addr-of word) : (MutPtr (Array u8 8)))]
            (ptr-write! dst (ptr-read (ptr-cast p : (Ptr (Array u8 8)))))
            (set! h (* (bit-xor h word) -4658895280553007687))
            (ptr-write!
              dst
              (ptr-read
                (ptr-cast (ptr-offset p (shr last 1)) : (Ptr (Array u8 8)))))
            (set! h (* (bit-xor h word) -4658895280553007687))
            (ptr-write!
              dst
              (ptr-read (ptr-cast (ptr-offset p last) : (Ptr (Array u8 8)))))
            (set! h (bit-xor h word)))
          (for [i (iterator.range 0 n)]
            (set! h (bit-or (shl h 8) (cast (ptr-read (ptr-offset p i)) : i64)))))))
    (set! h (* h -4658895280553007687))
    (bit-and (bit-xor h (shr h 49)) q.mask)))

(define (schedule-name!
  [q : (&mut Requests)]
  [lib : (& lib (ar.ArArchive input))]
  [bytes : (& input str)]
  [name : (& str)]
  [cursor : i64]) : unit
  (let
    [count : i64 (array-length q.next)]
    [b : i64 (bucket q name 0 (string.string-length name))]
    [prior : i64 0]
    [link : i64 (array-ref q.heads b)]
    (while (> link 0)
      (let
        [i : i64 (- link 1)]
        [hint : (& lib ar.ArSymbolHint) (& (array-ref lib.hints i))]
        [after : i64 (array-ref q.next i)]
        (if (string.eq
          (string.substring-view bytes hint.name-offset hint.name-size)
          name)
          (let
            [pass : i64
              (if (< cursor 0)
                0
                (/ cursor count))]
            (when (and (>= cursor 0) (<= i (% cursor count))) (+= pass 1))
            (push! q (+ (* pass count) i))
            (if (= prior 0)
              (set! (array-ref q.heads b) after)
              (set! (array-ref q.next (- prior 1)) after)))
          (set! prior link))
        (set! link after)))))

(define (schedule!
  [q : (&mut Requests)]
  [g : (& g graph.Graph)]
  [lib : (& lib (ar.ArArchive input))]
  [bytes : (& input str)]
  [start : i64]
  [cursor : i64]) : unit
  (for [j (iterator.range start g.symbols.len)]
    (let
      [s : (& g graph.LinkSymbol) (& (array-ref g.symbols.slots j))]
      (when
        (and
          s.global
          ;; A strong non-common definition cannot leave a demand.
          (or (= s.section graph.undefined) s.common s.weak)
          (demand? g (graph.winner g j)))
        (schedule-name! q lib bytes (& s.name) cursor)))))

;; Whether `name` is a C identifier, which gives its output section GNU's
;; `__start_<name>` and `__stop_<name>`.
(define (c-identifier? [name : (& str)]) : bool
  (let
    [n : i64 (string.string-length name)]
    (and
      (> n 0)
      (all? [k (iterator.range 0 n)]
        (let
          [c : i64 (cast (string.char-at name k) : i64)]
          (or
            (= c 95)
            (and (>= c 65) (<= c 90))
            (and (>= c 97) (<= c 122))
            (and (> k 0) (>= c 48) (<= c 57))))))))

;; The output classes whose C-identifier sections get start/stop symbols.
(define (bounded-class? [class : i64]) : bool
  (or (= class code) (= class rodata) (= class data) (= class bss)))

;; C-identifier section name for a GNU `__start_X`/`__stop_X` symbol, or "".
(define (bound-section-name [sym : (& str)]) : String
  (let
    [p : i64
      (cond
        [(string.is-string-prefix-at sym "__start_" 0) 8]
        [(string.is-string-prefix-at sym "__stop_" 0) 7]
        [else 0])]
    (when (= p 0) (return ""))
    (let
      [name (string.substring sym p (- (string.string-length sym) p))]
      (if (c-identifier? (& name))
        name
        ""))))

(defstruct LiveDemand
  (bound names.Map)
  (watched names.Map)
  (common ints.Vec)
  (sections-seen i64)
  (symbols-seen i64)
  (entry-rooted bool))

(define (watch! [m : (&mut names.Map)] [name : (& str)] [at : i64]) : unit
  (unless
    (names.contains-borrowed? m name)
    (names.insert-ref! m (string.copy name) at)))

(define (follow-sec! [g : (&mut graph.Graph)] [src : i64] [sec : i64]) : graph.Status
  (cond
    [(< sec 0) (Ok)]
    [(< src 0)
      (graph.root! g sec (gc.Entry))
      (Ok)]
    [else
      (graph.gc-status
        (gc.follow! (&mut g.gc) src (graph.node g sec) (gc.Relocation)))]))

(define (retain-bounded-range!
  [g : (&mut graph.Graph)]
  [bound : (& names.Map)]
  [start : i64]) : unit
  (unless
    (names.is-empty? bound)
    (for [i (iterator.range start g.sections.len)]
      (when
        (and
          (bounded-class? (array-ref g.sections.slots i).class)
          (names.contains-borrowed?
            bound
            (& (array-ref g.sections.slots i).name)))
        (graph.root! g i (gc.Retain))))))

(define (expand-live!
  [g : (&mut g graph.Graph)]
  [q : (&mut Requests)]
  [lib : (& lib (ar.ArArchive input))]
  [bytes : (& input str)]
  [live : (&mut LiveDemand)]
  [cursor : i64]) : graph.Status
  (when
    (< live.sections-seen g.sections.len)
    ;; Schedule C460 `.rodata.tl_pkg_ref` guards without rooting them.
    (for [i (iterator.range live.sections-seen g.sections.len)]
      (let
        [s (& (array-ref g.sections.slots i))]
        (when
          (and (> s.class 0) (string.eq (& s.name) ".rodata.tl_pkg_ref"))
          (let
            [e s.first-edge]
            (while (>= e 0)
              (let
                [id (array-ref g.edges.slots e).symbol]
                [sym (& (array-ref g.symbols.slots id))]
                (when
                  (and sym.global (demand? g (graph.winner g id)))
                  (schedule-name! q lib bytes (& sym.name) cursor)))
              (set! e (array-ref g.edges.slots e).next))))))
    (retain-bounded-range! g (& live.bound) live.sections-seen)
    (set! live.sections-seen g.sections.len))
  (when
    (< live.symbols-seen g.symbols.len)
    (unless
      (names.is-empty? (& live.watched))
      (for [i (iterator.range live.symbols-seen g.symbols.len)]
        (when
          (and (array-ref g.symbols.slots i).global (= i (graph.winner g i)))
          (let
            [src
              (names.lookup-value-or
                (names.get-borrowed
                  (& live.watched)
                  (& (array-ref g.symbols.slots i).name))
                -2)]
            (when
              (>= src -1)
              (if (array-ref g.symbols.slots i).common
                (let
                  [nm (& (array-ref g.symbols.slots i).name)]
                  (ints.push-ref! (&mut live.common) src)
                  (ints.push-ref! (&mut live.common) i)
                  (schedule-name! q lib bytes nm cursor))
                (try (follow-sec! g src (array-ref g.symbols.slots i).section))))))))
    (set! live.symbols-seen g.symbols.len))
  (unless
    live.entry-rooted
    (when (> q.len 0) (return (Ok)))
    (let
      [entry (graph.global g "_tl_start")]
      (when (< entry 0) (return (Err "missing ELF entry _tl_start")))
      (let
        [sec (array-ref g.symbols.slots entry).section]
        (unless (>= sec 0) (return (Err "invalid ELF entry symbol")))
        (graph.root! g sec (gc.Entry))
        (when
          (array-ref g.symbols.slots entry).weak
          (names.insert-ref! (&mut live.watched) "_tl_start" -1))
        (set! live.entry-rooted true))))
  (try (graph.flush-roots! g))
  (let
    [at (gc.next! (&mut g.gc))]
    (while (>= at 0)
      (try (graph.gc-status (gc.expand! (&mut g.gc) at)))
      (when
        (= (gc.kind (& g.gc) at) gc.section)
        (let
          [e (array-ref g.sections.slots (gc.subject (& g.gc) at)).first-edge]
          (while (>= e 0)
            (let
              [id (array-ref g.edges.slots e).symbol]
              [w (graph.winner g id)]
              [glob (array-ref g.symbols.slots id).global]
              (when
                (and glob (< w 0))
                (let
                  [nm
                    (bound-section-name (& (array-ref g.symbols.slots id).name))]
                  (when
                    (and
                      (> (string.string-length (& nm)) 0)
                      (names.insert-if-absent-ref! (&mut live.bound) nm 1))
                    (retain-bounded-range! g (& live.bound) 0)
                    (try (graph.flush-roots! g)))))
              (when
                (and
                  glob
                  (or
                    (< w 0)
                    (array-ref g.symbols.slots w).weak
                    (array-ref g.symbols.slots w).common))
                (let
                  [nm (& (array-ref g.symbols.slots id).name)]
                  (watch! (&mut live.watched) nm at)
                  (when
                    (and (>= w 0) (array-ref g.symbols.slots w).common)
                    (ints.push-ref! (&mut live.common) at)
                    (ints.push-ref! (&mut live.common) id))
                  (when (demand? g w) (schedule-name! q lib bytes nm cursor))))
              (when
                (and (>= w 0) (not (and glob (demand? g w))))
                (try (follow-sec! g at (array-ref g.symbols.slots w).section))))
            (set! e (array-ref g.edges.slots e).next))))
      (set! at (gc.next! (&mut g.gc)))))
  (when
    (and (= q.len 0) (> live.common.len 0))
    (for [k (iterator.range 0 (/ live.common.len 2))]
      (let
        [w (graph.winner g (array-ref live.common.slots (+ (* k 2) 1)))]
        (when
          (and (>= w 0) (array-ref g.symbols.slots w).common)
          (try
            (follow-sec!
              g
              (array-ref live.common.slots (* k 2))
              (array-ref g.symbols.slots w).section)))))
    (set! live.common.len 0)
    (try (graph.flush-roots! g))
    (try (graph.gc-status (gc.drain! (&mut g.gc)))))
  (Ok))

(defstruct MemberState
  (loaded bool)
  (probed bool)
  (definitions names.Map))

;; Link each hint to its member's previous one (index + 1, 0 ends), then the
;; last hint of each member. Only a link that probes a member needs it.
(define (member-hints [lib : (& (ar.ArArchive input))]) : (__tl_dyn-array i64)
  (let
    [count : i64 (array-length lib.hints)]
    [links : (__tl_dyn-array i64)
      (__tl_make-array i64 (+ count (array-length lib.members)))]
    (for [i (iterator.range 0 count)]
      (let
        [last : (&mut links i64)
          (&mut
            (array-ref links (+ count (array-ref lib.hints i).target.ordinal)))]
        [prior : i64 (deref last)]
        (set! (deref last) (+ i 1))
        (set! (array-ref links i) prior)))
    links))

;; Keep only indexed names. The cache is bounded by the ar index even if
;; many ELF symbols share offsets into the same string table.
(define (probe-definitions!
  [state : (&mut MemberState)]
  [links : (& (Slice i64))]
  [ordinal : i64]
  [lib : (& lib (ar.ArArchive input))]
  [bytes : (& input str)]
  [member-offset : i64]
  [obj : (& o (elf.ElfObject raw))]) : unit
  (set! state.definitions (names.new))
  (let
    [link : i64 (array-ref links (+ (array-length lib.hints) ordinal))]
    (while (> link 0)
      (let
        [i : i64 (- link 1)]
        [hint : (& lib ar.ArSymbolHint) (& (array-ref lib.hints i))]
        (names.insert-ref!
          (&mut state.definitions)
          (string.substring bytes hint.name-offset hint.name-size)
          0)
        (set! link (array-ref links i)))))
  (for [i (iterator.range 0 (array-length obj.symbols))]
    (let
      [s : (& o elf.ElfSymbol) (& (array-ref obj.symbols i))]
      (when
        (and
          (match s.binding
            [(Global) true]
            [_ false])
          (match s.symbol-type
            [(or (ObjectSymbol) (NoType) (TlsSymbol)) true]
            [_ false])
          (match s.section
            [(or (DefinedSection _) (Absolute)) true]
            [_ false]))
        (let
          [name : String
            (string.substring bytes (+ member-offset s.name.offset) s.name.size)]
          (when
            (=
              (names.lookup-value-or
                (names.get-borrowed (& state.definitions) (& name))
                -1)
              0)
            (names.insert-ref! (&mut state.definitions) name 1))))))
  (set! state.probed true))

(define (eligible? [state : (& MemberState)] [name : (& str)]) : bool
  (=
    (names.lookup-value-or (names.get-borrowed (& state.definitions) name) 0)
    1))

;; Validate the archive and extract demanded members in GNU index order.
;; `live-only?` drives extraction from GC-reached sections (for the verified
;; prebuilt stdlib archive); `false` extracts from all non-metadata sections.
(define (extract!
  [g : (&mut graph.Graph)]
  [signatures : (&mut names.Map)]
  [path : (& str)]
  [bytes : (& input str)]
  [strip-debug : bool]
  [live-only? : bool]) : graph.Status
  (match (ar.read
    bytes
    (archive.ArchiveIdentity (cast 1 : u64) (cast 0 : u64))
    (GnuSystemV)
    (archive.ArchiveLimits max-input 16384 67108864 4 1048576 1 536870912))
    [(ReadFailed error)
      (match error.kind
        [(Container
            (or
              (InputLimit)
              (MemberLimit)
              (RetainedLimit)
              (SpecialLimit)
              (IndexLimit)
              (WorkLimit)))
          (Err
            (graph.archive-capacity!
              g
              path
              error.member
              (& (ar.error-reason (& error)))
              (ar.error-message path (& error))))]
        [_ (Err (ar.error-message path (& error)))])]
    [(ReadArchive lib)
      (let
        [file : i64 (explain.file! (&mut g.explain) path)]
        [count : i64 (array-length lib.hints)]
        [states : (__tl_dyn-array MemberState)
          (__tl_make-array MemberState (array-length lib.members))]
        [links : (__tl_dyn-array i64) (__tl_make-array i64 0)]
        [slots : i64
          (let
            [n : i64 1]
            (while (< n (* count 2))
              (set! n (* n 2)))
            n)]
        [q : Requests
          (Requests
            (__tl_make-array i64 slots)
            (- slots 1)
            (__tl_make-array i64 count)
            (__tl_make-array i64 count)
            0)]
        [live : LiveDemand
          (LiveDemand (names.new) (names.new) (ints.new) 0 g.symbols.len false)]
        [cursor : i64 -1]
        (when
          (< lib.index-member 0)
          (return
            (Err
              (ar.diagnostic path -1 -1 8 "runtime archive has no symbol index"))))
        (for [i (iterator.range 0 count)]
          (let
            [hint : (& lib ar.ArSymbolHint) (& (array-ref lib.hints i))]
            [b : i64 (bucket (& q) bytes hint.name-offset hint.name-size)]
            [head : (&mut q i64) (&mut (array-ref q.heads b))]
            (set! (array-ref q.next i) (deref head))
            (set! (deref head) (+ i 1))))
        (if live-only?
          (when
            (= (graph.global g "_tl_start") graph.undefined)
            (schedule-name! (&mut q) (& lib) bytes "_tl_start" -1))
          (schedule! (&mut q) g (& lib) bytes 0 -1))
        (with
          ([scratch (arena.make) arena.destroy-safe!])
          (while true
            (when
              (= q.len 0)
              (unless live-only? (break))
              (try (expand-live! g (&mut q) (& lib) bytes (&mut live) cursor))
              (when (= q.len 0) (break)))
            (let
              [key : i64 (pop! (&mut q))]
              [hint : (& lib ar.ArSymbolHint)
                (& (array-ref lib.hints (% key count)))]
              [state : (&mut states MemberState)
                (&mut (array-ref states hint.target.ordinal))]
              [owned : String
                (string.substring bytes hint.name-offset hint.name-size)]
              [name (& owned)]
              [prior : i64 (graph.global g name)]
              [ordinal : i64 hint.target.ordinal]
              (set! cursor key)
              (cond
                [state.loaded
                  (explain.note!
                    (&mut g.explain)
                    explain.member-already-loaded
                    name
                    file
                    ordinal)]
                [(not (demand? g prior))
                  (explain.note!
                    (&mut g.explain)
                    explain.member-satisfied
                    name
                    file
                    ordinal)]
                [(and
                    (!= prior graph.undefined)
                    state.probed
                    (not (eligible? state name)))
                  (explain.note!
                    (&mut g.explain)
                    explain.member-not-defined
                    name
                    file
                    ordinal)]
                [else
                  (let
                    [m : (& lib ar.ArMember)
                      (& (array-ref lib.members hint.target.ordinal))]
                    ;; Each member's copy and parse end with its scratch phase.
                    [phase (arena.phase scratch)]
                    [raw
                      (in-arena
                        scratch
                        (member-bytes bytes m.content-offset m.content-size))]
                    [parsed
                      (in-arena
                        scratch
                        (elf.read-object
                          (& raw)
                          (& (compiler-request g.sections.len))))]
                    (match parsed
                      [(ReadFailed error)
                        (return
                          (read-error
                            g
                            (& error)
                            path
                            hint.target.ordinal
                            m.content-offset))]
                      [(ReadObject obj)
                        (when
                          (and (!= prior graph.undefined) (not state.probed))
                          (when
                            (= (array-length links) 0)
                            (set! links (member-hints (& lib))))
                          (probe-definitions!
                            state
                            (slice-view links 0 (array-length links))
                            ordinal
                            (& lib)
                            bytes
                            m.content-offset
                            (& obj)))
                        (if (or
                          (= prior graph.undefined)
                          (eligible? state name))
                          (let
                            [start : i64 g.symbols.len]
                            (explain.open-input!
                              (&mut g.explain)
                              file
                              ordinal
                              (&
                                (string.substring
                                  bytes
                                  m.name-offset
                                  m.name-size))
                              g.sections.len)
                            (match (consume! g signatures (& obj) strip-debug)
                              [(Ok)
                                (explain.close-input!
                                  (&mut g.explain)
                                  g.sections.len)]
                              [(Err reason)
                                (return
                                  (Err
                                    (ar.diagnostic
                                      path
                                      hint.target.ordinal
                                      -1
                                      m.content-offset
                                      reason)))])
                            (when
                              (< (graph.global g name) 0)
                              (return
                                (Err
                                  (ar.diagnostic
                                    path
                                    lib.index-member
                                    (% key count)
                                    hint.name-offset
                                    (cat.str-cat
                                      "runtime archive index names missing definition: "
                                      (string.copy name))))))
                            (set! state.loaded true)
                            (explain.note!
                              (&mut g.explain)
                              explain.member-loaded
                              name
                              file
                              ordinal)
                            (if live-only?
                              (try
                                (expand-live!
                                  g
                                  (&mut q)
                                  (& lib)
                                  bytes
                                  (&mut live)
                                  key))
                              (schedule! (&mut q) g (& lib) bytes start key)))
                          (explain.note!
                            (&mut g.explain)
                            explain.member-not-defined
                            name
                            file
                            ordinal))])
                    (arena.rewind-safe! phase))]))))
        (when
          live-only?
          (try (graph.gc-status (gc.validate! (&mut g.gc))))
          (try (graph.gc-status (gc.finish! (&mut g.gc)))))
        (Ok))]))

(cfg test (import stdlib.test))

;; Allocated notes other than the two dropped ones stay unsupported.
(cfg
  test
  (test
    dropped-notes
    (test.assert-bool-eq (dropped-note? ".note.ABI-tag") true "crt1 ABI tag")
    (test.assert-bool-eq
      (dropped-note? ".note.gnu.property")
      true
      "GNU properties")
    (test.assert-bool-eq
      (dropped-note? ".note.gnu.build-id")
      false
      "build ID note")
    (test.assert-bool-eq (dropped-note? ".note.ABI") false "name prefix")))

;; Mergeable constants such as `.rodata.cst4` are read-only data; wide
;; mergeable strings and a zero-entry-size SHF_MERGE section are not.
(cfg
  test
  (test
    rodata-merge-flags
    (let
      [flags : (Array i64 7) (array 2 18 18 18 50 50 3)]
      [sizes : (Array i64 7) (array 0 4 16 0 1 2 0)]
      [want : (Array bool 7) (array true true true false true false false)]
      (for [i (iterator.range 0 7)]
        (test.assert-bool-eq
          (rodata-flags? (array-ref flags i) (cast (array-ref sizes i) : u64))
          (array-ref want i)
          (cat.str-cat "rodata flags row " (string.int->string i)))))))

;; Array types need their GNU ld names, and array names need their types.
(cfg
  test
  (test
    array-section-names
    (let
      [types : (Array i64 15) (array 14 14 15 16 1 1 14 14 14 16 1 1 1 15 14)]
      [names : (Array String 15)
        (array
          ".init_array"
          ".init_array.65535"
          ".fini_array.00010"
          ".preinit_array"
          ".data"
          ".init_arrayx"
          ".init_array.1.2"
          ".init_array.foo"
          ".init_array."
          ".preinit_array.5"
          ".init_array"
          ".fini_array.5"
          ".preinit_array"
          ".init_array"
          ".data")]
      (for [i (iterator.range 0 15)]
        (test.assert-bool-eq
          (array-mismatch? (array-ref types i) (& (array-ref names i)))
          (>= i 6)
          (cat.str-cat
            "array section rule: "
            (string.copy (& (array-ref names i)))))))))