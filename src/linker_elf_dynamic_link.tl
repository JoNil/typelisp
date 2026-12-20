;; The dynamic link driver (#7042). A PIE's or DSO's inputs are read in order
;; as relocatable objects, archives, shared objects or bounded linker scripts;
;; DSO provider selection (#8293) chooses the DT_NEEDED providers and the
;; archive members; the selected objects form the input graph; and the image
;; writer (#8298) lays out the binding plan's image under the loader plan the
;; manifest and profile give. A toolchain profile hands every path over in a
;; `Request`: nothing is searched for.
(import linker_elf_dynamic_bind as bind)
(import linker_elf_dynamic_loader as loader)
(import linker_elf_dynamic_image as image)
(import linker_elf_dso_reader as dso)
(import linker_elf_dso_select as select)
(import linker_elf_object_reader as elf)
(import linker_elf_static_input as input)
(import linker_elf_static_layout as layout)
(import linker_ar_dialect_reader as ar)
(import linker_archive_core as archive)
(import linker_script_subset as script)
(import linker_static_graph as graph)
(import native_link_manifest_types as native)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as names)
(import stdlib.vector)
(import (vector.vector bind.Provider core) as provider_vec)
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.io)
(cfg (not windows) (import stdlib.fs_rooted_linux as lx))
(cfg windows (import stdlib.fs_rooted_windows as wx))
(import stdlib.iterator)
(import stdlib.math)
(import stdlib.string)
(import stdlib.str_cat_runtime as cat)

;: The resolver owns each read through freshness lookup. Selection takes
;: those same bytes, including for files named only by a script or DSO.
(defenum SourceData
  (Binary byte_buf.ByteBuf i64)
  ;; Indices into profile-files, empty for an explicit inventory lookup.
  (Script byte_buf.ByteBuf script.LinkerScript (__tl_dyn-array i64))
  (Err String))

(defstruct Source
  (path String)
  (as-needed bool)
  (data SourceData))

(import (vector.vector Source core) as sources)

;; One budget for all retained input bytes, including repeated rows, scripts,
;; named files and the eventual program object. Charge by subtraction before
;; allocating the body. The archive ceiling also bounds the complete link.
(define max-link-bytes : i64
  input.max-input)

(cfg
  (not windows)
  (defstruct Reader
    (:cleanup drop-reader)
    (file lx.FsLinuxRootedReadFile (:owned))))

(cfg
  windows
  (defstruct Reader
    (:cleanup drop-reader)
    (file i64 (:cleanup close-input))))

(cfg
  windows
  (define (close-input [file : i64]) : unit
    (when
      (>= file 0)
      (unsafe
        (io.platform-close file)
        unit))))

;; These paths are ordinary linker operands. Let Linux follow symlinks
;; (including merged-/usr aliases), but never block opening a substituted
;; FIFO. The rooted reader owns the descriptor and checks its kind by fstat.
(cfg
  (not windows)
  (define (open-reader [path : (& str)]) : Reader
    (let
      [name (io.c-string path)]
      ;; The NUL-free path was checked before conversion. The terminated
      ;; buffer lives through openat and admission consumes the result once.
      (unsafe
        (Reader
          (lx.linux-rooted-admit-reader
            (lx.linux-rooted-raw-openat
              lx.fs-linux-rooted-at-fdcwd
              (io.array-const-ptr name)
              (bit-or
                lx.fs-linux-rooted-o-nonblock
                lx.fs-linux-rooted-o-cloexec))
            false))))))

;; Open the complete operand with ordinary CreateFileW semantics. Splitting
;; off a drive root changes C:\ into drive-relative C: and rooted traversal
;; would reject aliases that the ordinary file open follows.
(cfg
  windows
  (define (open-reader [path : (& str)]) : Reader
    (let
      [name (io.c-string path)]
      (unsafe
        (Reader
          (io.platform-open (io.array-const-ptr name) (io.open-read-flags) 0))))))

(define (reader-size [reader : (& Reader)]) : i64
  (cfg
    windows
    (unsafe
      (when (< reader.file 0) (return -1))
      (let
        [handle (io.io-windows-fd-handle (cast reader.file : i32))]
        [info (wx.StandardInfo 0 0 (cast 0 : u32) (cast 0 : u8) (cast 0 : u8))]
        (unless (= (wx.file-type handle) (cast 1 : u32)) (return -1))
        (let
          [status
            (wx.query-info
              handle
              (cast 1 : i32)
              (ptr-cast (ptr-addr-of info) : (MutPtr u8))
              (cast (comptime (size-of (type wx.StandardInfo))) : u32))]
          (if (wx.ok-outcome? (wx.reader-info-outcome status (& info)))
            info.length
            -1))))
    (let
      [info (lx.linux-rooted-inspect-metadata (& reader.file))]
      (if (lx.linux-rooted-result-ok? info.result)
        info.length
        -1))))

(define (read-chunk! [reader : (&mut Reader)] [dest : (&mut bytes)]) : i64
  (cfg
    windows
    (unsafe
      (io.platform-read
        reader.file
        (byte_buf.bytes-mut-data dest)
        (byte_buf.bytes-mut-length dest)))
    (let
      [n (byte_buf.bytes-mut-length dest)]
      [read
        (lx.linux-rooted-read-file-into!
          (&mut reader.file)
          dest
          n
          lx.linux-rooted-never-cancelled)]
      (if (lx.linux-rooted-read-into-ok? (& read))
        (lx.linux-rooted-read-into-count (& read))
        -1))))

(define (fill!
  [reader : (&mut Reader)]
  [buf : (&mut byte_buf.ByteBuf)]
  [start : i64]) : bool
  (let
    [pos start]
    (while (< pos buf.len)
      (let
        [n (math.i64-min 1048576 (- buf.len pos))]
        [count
          (read-chunk!
            reader
            (byte_buf.bytes-mut-slice-view (byte_buf.as-mut-bytes buf) pos n))]
        (when (<= count 0) (return false))
        (+= pos count)))
    true))

(define (input-limit [kind : i64]) : i64
  (cond
    [(= kind kind-archive) (archive-limits).max-input-bytes]
    [(= kind kind-object) (elf.default-limits).max-input-bytes]
    [(= kind kind-dso) (dso.default-limits).max-input-bytes]
    [else (script.default-limits).max-bytes]))

;; Classify on just the magic and e_type, then read the remaining bytes on
;; the same handle. Confirm EOF even when the reported length was exact.
(define (read-data [path : (& str)] [remaining : (&mut i64)]) : SourceData
  (unless
    (and
      (< (string.index-of-byte path 0 (cast 0 : u8)) 0)
      (= (fs.file-kind-status path) fs.fs-file-kind-regular-code))
    (return (Err (cat.str-cat path ": expected a regular link input"))))
  (with
    ([reader (open-reader path) drop-reader])
    (let
      [size (reader-size (& reader))]
      (when
        (< size 0)
        (return (Err (cat.str-cat path ": cannot open regular link input"))))
      (when (= size 0) (return (Err (cat.str-cat path ": empty link input"))))
      (let
        [prefix (math.i64-min size 18)]
        [head (byte_buf.from-array (__tl_make-array u8 prefix))]
        (unless
          (fill! (&mut reader) (&mut head) 0)
          (return (Err (cat.str-cat path ": short link input header"))))
        (let
          [kind (kind-of (& head.slots))]
          (when
            (> size (input-limit kind))
            (return
              (Err (cat.str-cat path ": link input exceeds reader byte limit"))))
          (when
            (> size (deref remaining))
            (return
              (Err
                (cat.str-cat path ": link inputs exceed aggregate byte limit"))))
          (-= (deref remaining) size)
          (let
            [bytes (byte_buf.from-array (__tl_make-array u8 size))]
            (for [i (iterator.range 0 prefix)]
              (set! (array-ref bytes.slots i) (array-ref head.slots i)))
            (unless
              (and
                (fill! (&mut reader) (&mut bytes) prefix)
                (=
                  (read-chunk!
                    (&mut reader)
                    (byte_buf.as-mut-bytes (&mut head)))
                  0)
                (= (reader-size (& reader)) size))
              (return
                (Err (cat.str-cat path ": link input changed or read failed"))))
            (if (= kind kind-script)
              (match (script.read-linker-script
                path
                (& bytes.slots)
                (& (script.default-limits)))
                [(Err why) (Err why.message)]
                [(Ok parsed) (Script bytes parsed (__tl_make-array i64 0))])
              (Binary bytes kind))))))))

(define (read-source [path : String] [remaining : (&mut i64)]) : Source
  (let
    [data (read-data (& path) remaining)]
    (Source path false data)))

;: One link. `inputs` are used in order, as on a GNU ld command line; an
;: input whose `as-needed` flag is set records
;: DT_NEEDED only when it resolves a reference (`--as-needed`), and the inputs
;: from `group-start` up to `group-end` form one `--start-group` group (none
;: when they are equal). `profile-files` are declared with `inputs` under the
;: search root "profile", so a linker script's paths and a DSO's DT_NEEDED
;: names resolve to them, but are used only when named. `entry` is the
;: executable's entry symbol, "" for a DSO. `semantic` is the manifest and
;: profile the loader plan comes from. The input at `debug-input` (-1 for
;: none) keeps its DWARF, every other input's is stripped: the input reader
;: takes one TypeLisp DWARF compilation unit.
(defstruct Request
  (policy bind.Policy)
  (semantic native.NativeLinkSemanticInput)
  (inputs sources.Vec)
  (group-start i64)
  (group-end i64)
  (profile-files sources.Vec)
  (entry String)
  (debug-input i64))

;: A read input. DsoInput owns a shared object's bytes. Other inputs keep
;: them here, with each ordinary archive member's start, size and name.
(defstruct InputFile
  (path String)
  (contents byte_buf.ByteBuf)
  (member-starts (__tl_dyn-array i64))
  (member-sizes (__tl_dyn-array i64))
  (member-names (__tl_dyn-array String)))

;: The selected inputs: the graph of the selected objects and the binding
;: plan's provider rows of the retained DSOs.
(defstruct Prepared
  (graph graph.Graph)
  (providers provider_vec.Vec)
  (selection select.DsoSelection))

(defenum PrepareResult
  (Ok Prepared)
  (Err String))

(defenum BodyResult
  (Ok select.InputBody)
  (Err String))

(define (object-request) : elf.ElfReadRequest
  (elf.ElfReadRequest
    (elf.ElfIdentity (cast 1 : u64) (cast 0 : u64))
    (elf.default-limits)))

(define (dso-request) : dso.DsoReadRequest
  (dso.DsoReadRequest
    (elf.ElfIdentity (cast 1 : u64) (cast 0 : u64))
    (dso.default-limits)))

(define (object-body [path : (& str)] [bytes : (& b (__tl_dyn-array u8))]) : BodyResult
  (match (elf.read-object bytes (& (object-request)))
    [(ReadFailed error)
      (Err
        (cat.str-cat
          path
          ": unreadable ELF object at byte "
          (string.int->string error.offset)))]
    [(ReadObject object)
      (Ok (select.ObjectInput (select.object-view (& object))))]))

(define (dso-body [path : (& str)] [bytes : (__tl_dyn-array u8)]) : BodyResult
  (match (dso.read-dso (& bytes) (& (dso-request)))
    [(ReadFailed error)
      (Err (cat.str-cat path ": unreadable DSO field " (& error.field)))]
    [(ReadDso object)
      (match (select.dso-view (& object))
        [(ViewReady view) (Ok (select.DsoInput view bytes))]
        [(ViewFailed error)
          (Err (cat.str-cat path ": unreadable DSO field " (& error.field)))])]))

(define (archive-limits) : archive.ArchiveLimits
  (archive.ArchiveLimits input.max-input 16384 67108864 4 1048576 1 536870912))

;; The ordinary members of the archive `file`, recorded in it as they are
;; viewed for selection.
(define (archive-body [file : (&mut InputFile)]) : BodyResult
  (let
    ;; `text` aliases `file.contents`, which outlives it.
    [text : String
      (unsafe
        (input.file-text (& file.contents)))]
    (match (ar.read
      (& text)
      (archive.ArchiveIdentity (cast 1 : u64) (cast 0 : u64))
      (ar.GnuSystemV)
      (archive-limits))
      [(ReadFailed error) (Err (ar.error-message (& file.path) (& error)))]
      [(ReadArchive lib)
        (let
          [members (select.new-members)]
          [count : i64 0]
          (set!
            file.member-starts
            (__tl_make-array i64 (array-length lib.members)))
          (set!
            file.member-sizes
            (__tl_make-array i64 (array-length lib.members)))
          (set!
            file.member-names
            (__tl_make-array String (array-length lib.members)))
          (for [m (iterator.range 0 (array-length lib.members))]
            (let
              [member : ar.ArMember (array-ref lib.members m)]
              (match member.kind
                [(Ordinary)
                  (let
                    [raw : (__tl_dyn-array u8)
                      (input.member-bytes
                        (& text)
                        member.content-offset
                        member.content-size)]
                    [name : String
                      (string.substring
                        (& text)
                        member.name-offset
                        member.name-size)]
                    [where : String
                      (cat.str-cat
                        (string.copy (& file.path))
                        "("
                        (string.copy (& name))
                        ")")]
                    (match (object-body (& where) (& raw))
                      [(Err why) (return (Err why))]
                      [(Ok (ObjectInput view))
                        (select.add-member! (&mut members) view)
                        (set!
                          (array-ref file.member-starts count)
                          member.content-offset)
                        (set!
                          (array-ref file.member-sizes count)
                          member.content-size)
                        (set! (array-ref file.member-names count) name)
                        (+= count 1)]
                      [(Ok _) unit]))]
                [_ unit])))
          (Ok (select.ArchiveInput members)))])))

;; Whether `bytes` begins with the `n` bytes of `prefix`.
(define (starts-with?
  [bytes : (& b (__tl_dyn-array u8))]
  [prefix : (& p (Array i64 8))]
  [n : i64]) : bool
  (and
    (>= (array-length bytes) n)
    (all? [i (iterator.range 0 n)]
      (= (cast (array-ref bytes i) : i64) (array-ref prefix i)))))

(define kind-archive : i64
  0)
(define kind-dso : i64
  1)
(define kind-object : i64
  2)
(define kind-script : i64
  3)

;; An `!<arch>` archive, an ELF ET_DYN shared object, another ELF file as a
;; relocatable object, or else a linker script.
(define (kind-of [bytes : (& b (__tl_dyn-array u8))]) : i64
  (cond
    [(starts-with? bytes (& (array 33 60 97 114 99 104 62 10)) 8) kind-archive]
    [(and
        (starts-with? bytes (& (array 127 69 76 70 0 0 0 0)) 4)
        (> (array-length bytes) 17))
      (if (= (array-ref bytes 16) (cast 3 : u8))
        kind-dso
        kind-object)]
    [else kind-script]))

;: Selection consumes the script already parsed for name resolution.
(define (read-body
  [file : (&mut InputFile)]
  [data : SourceData]
  [profile-start : i64]) : BodyResult
  (match data
    [(Err why) (Err why)]
    [(Script _ parsed targets)
      ;; The selector places all the direct inputs before the named files.
      (for [i (iterator.range 0 (array-length targets))]
        (+= (array-ref targets i) profile-start))
      (Ok (select.ScriptInput parsed targets))]
    [(Binary contents kind)
      (when (= kind kind-dso) (return (dso-body (& file.path) contents.slots)))
      (set! file.contents contents)
      (if (= kind kind-archive)
        (archive-body file)
        (object-body (& file.path) (& file.contents.slots)))]))

(define (new-file [path : (& str)]) : InputFile
  (InputFile
    (string.copy path)
    (byte_buf.new)
    (__tl_make-array i64 0)
    (__tl_make-array i64 0)
    (__tl_make-array String 0)))

;: Read every input and profile file, each declared in `request` under the
;: "profile" root; the inputs are also used, in order.
(defenum FilesResult
  (Ok (__tl_dyn-array InputFile))
  (Err String))

(define (read-inputs!
  [request : (&mut select.SelectRequest)]
  [link : (&mut l Request)]) : FilesResult
  (let
    [count : i64 link.inputs.len]
    [files : (__tl_dyn-array InputFile)
      (__tl_make-array InputFile (+ count link.profile-files.len))]
    (select.add-event! request (select.SearchRoot "profile"))
    (for [i (iterator.range 0 (array-length files))]
      (let
        [source : (&mut l Source)
          (if (< i count)
            (&mut (array-ref link.inputs.slots i))
            (&mut (array-ref link.profile-files.slots (- i count))))]
        [data
          (replace! source.data (SourceData.Err "link input already consumed"))]
        [path (& source.path)]
        (set! (array-ref files i) (new-file path))
        (match (read-body (&mut (array-ref files i)) data count)
          [(Err why) (return (Err why))]
          [(Ok body)
            (let
              [index : i64 (select.add-file! request (string.copy path) body)]
              (select.declare!
                request
                "profile"
                (fs.basename path)
                (string.copy path)
                index)
              (when
                (< i count)
                (let
                  [as-needed source.as-needed]
                  (when
                    (and (= i link.group-start) (< i link.group-end))
                    (select.add-event! request (select.BeginGroup)))
                  (when
                    as-needed
                    (select.add-event! request (select.AsNeeded true)))
                  (select.add-event! request (select.UseFile index))
                  (when
                    as-needed
                    (select.add-event! request (select.AsNeeded false)))
                  (when
                    (and
                      (= (+ i 1) link.group-end)
                      (< link.group-start link.group-end))
                    (select.add-event! request (select.EndGroup))))))])))
    (Ok files)))

;; Add the object or archive member `origin` names (`file * member-scale`, or
;; that plus member + 1) to the graph.
(define (add-origin!
  [g : (&mut graph.Graph)]
  [groups : (&mut names.Map)]
  [files : (& f (__tl_dyn-array InputFile))]
  [origin : i64]
  [debug-input : i64]) : graph.Status
  (let
    [file : (& f InputFile)
      (& (array-ref files (/ origin select.member-scale)))]
    [member : i64 (- (% origin select.member-scale) 1)]
    (if (< member 0)
      (input.add-object!
        g
        groups
        (& file.contents.slots)
        (!= origin (* debug-input select.member-scale)))
      (let
        ;; `text` aliases `file.contents`, which outlives it.
        [text : String
          (unsafe
            (input.file-text (& file.contents)))]
        [raw : (__tl_dyn-array u8)
          (input.member-bytes
            (& text)
            (array-ref file.member-starts member)
            (array-ref file.member-sizes member))]
        (input.add-object! g groups (& raw) true)))))

;; The input `origin` names: its path, and an archive member's name.
(define (origin-name [files : (& f (__tl_dyn-array InputFile))] [origin : i64]) : String
  (let
    [file : (& f InputFile)
      (& (array-ref files (/ origin select.member-scale)))]
    [member : i64 (- (% origin select.member-scale) 1)]
    (if (< member 0)
      (string.copy (& file.path))
      (cat.str-cat
        (string.copy (& file.path))
        "("
        (string.copy (& (array-ref file.member-names member)))
        ")"))))

;: Why the graph's sections [start, end), which an archive member or a
;: script-named object selection pulled, would be ordered unlike GNU ld's
;: output, or "". The graph holds pulled objects after every direct object,
;: whereas GNU ld places them at their archive or script; `after` is the
;: first section of the direct objects named after the first archive or
;: script and `direct-end` the end of the direct objects' sections. A pulled
;: `.init` or `.fini` would land after crtn's epilogue, and a constructor
;: array entry of the same kind and priority as such a later direct entry
;: would follow it rather than precede it.
(define (pulled-order-error
  [g : (& g graph.Graph)]
  [start : i64]
  [end : i64]
  [after : i64]
  [direct-end : i64]) : String
  (for [i (iterator.range start end)]
    (let
      [name : (& g str) (& (array-ref g.sections.slots i).name)]
      (when
        (or (string.eq name ".init") (string.eq name ".fini"))
        (return
          (cat.str-cat
            "contributes "
            (string.copy name)
            ", whose place in the run would differ from GNU ld's")))))
  (for [k (iterator.range 0 g.init-arrays.len)]
    (let
      [key : i64 (array-ref g.init-arrays.slots k)]
      [section : i64 (graph.array-key-section key)]
      (when
        (and (>= section start) (< section end))
        (for [j (iterator.range 0 g.init-arrays.len)]
          (let
            [other : i64 (array-ref g.init-arrays.slots j)]
            [at : i64 (graph.array-key-section other)]
            (when
              (and
                (>= at after)
                (< at direct-end)
                (= (shr other 31) (shr key 31)))
              (return
                (cat.str-cat
                  "contributes "
                  (string.copy (& (array-ref g.sections.slots section).name))
                  " at the priority of "
                  (string.copy (& (array-ref g.sections.slots at).name))
                  " in a later input, which GNU ld would order after it"))))))))
  "")

;: Read and select the inputs of `link` and build the graph of the selected
;: objects: the objects the inputs name directly, in order, then the archive
;: members and script-named objects selection pulled, in pull order. The
;: output defines GNU ld's `_GLOBAL_OFFSET_TABLE_` and `_DYNAMIC` and the
;: linker boundaries the direct objects may use.
(define (prepare [link : (&mut Request)]) : PrepareResult
  (let
    [request : select.SelectRequest (select.new-request)]
    [files : (__tl_dyn-array InputFile)
      (match (read-inputs! (&mut request) link)
        [(Ok value) value]
        [(Err why) (return (Err why))])]
    [g : graph.Graph (graph.new)]
    [groups : names.Map (names.with-capacity 8)]
    [providers : provider_vec.Vec (provider_vec.new)]
    ;; The first section of the direct objects after the first archive or
    ;; script, which a pulled object would precede under GNU ld.
    [after : i64 -1]
    (for [i (iterator.range 0 link.inputs.len)]
      (match (array-ref request.files.slots i).body
        [(ObjectInput _)
          (match (add-origin!
            (&mut g)
            (&mut groups)
            (& files)
            (* i select.member-scale)
            link.debug-input)
            [(Ok) unit]
            [(Err why)
              (return
                (Err
                  (cat.str-cat
                    (string.copy (& (array-ref files i).path))
                    ": "
                    why)))])]
        [(or (ArchiveInput _) (ScriptInput _ _))
          (when (< after 0) (set! after g.sections.len))]
        [_ unit]))
    (select.define-output! (&mut request) "_GLOBAL_OFFSET_TABLE_")
    (select.define-output! (&mut request) "_DYNAMIC")
    ;; The image provides the abort row and backtrace tables' boundaries when
    ;; it has the tables.
    (for [name
      (array
        "__start_tl_abort_sites"
        "__stop_tl_abort_sites"
        "__start_tl_backtrace_map_data"
        "__stop_tl_backtrace_map_data"
        "__start_tl_backtrace_string_data"
        "__stop_tl_backtrace_string_data")]
      (select.define-output! (&mut request) name))
    (let
      [boundaries : (__tl_dyn-array String) (layout.boundary-names (& g))]
      (for [i (iterator.range 0 (array-length boundaries))]
        (select.define-output!
          (&mut request)
          (string.copy (& (array-ref boundaries i))))))
    (let
      [selection : select.DsoSelection (select.select (& request))]
      [direct-end : i64 g.sections.len]
      (when
        (> selection.diagnostics.len 0)
        (return
          (Err
            (select.diagnostic-message
              (& (array-ref selection.diagnostics.slots 0))))))
      (for [k (iterator.range 0 selection.absorbed.len)]
        (let
          [origin : i64 (array-ref selection.absorbed.slots k)]
          (unless
            (and
              (= (% origin select.member-scale) 0)
              (< (/ origin select.member-scale) link.inputs.len))
            (let
              [start : i64 g.sections.len]
              (match (add-origin!
                (&mut g)
                (&mut groups)
                (& files)
                origin
                link.debug-input)
                [(Ok) unit]
                [(Err why)
                  (return
                    (Err (cat.str-cat (origin-name (& files) origin) ": " why)))])
              (let
                [why : String
                  (pulled-order-error
                    (& g)
                    start
                    g.sections.len
                    (if (< after 0)
                      direct-end
                      after)
                    direct-end)]
                (unless
                  (string.eq (& why) "")
                  (return
                    (Err
                      (cat.str-cat
                        (origin-name (& files) origin)
                        ", pulled by selection, "
                        why)))))))))
      (for [row (iterator.range 0 selection.needed.len)]
        (let
          [file : i64 (array-ref selection.needed.slots row).file]
          (match (dso.read-dso
            (select.dso-bytes (& request) file)
            (& (dso-request)))
            [(ReadDso object)
              (bind.add-selected-providers!
                (&mut providers)
                (& selection)
                row
                (& object))]
            [(ReadFailed _)
              (return
                (Err
                  (cat.str-cat
                    "unreadable DSO: "
                    (& (array-ref files file).path))))])))
      (graph.resolve-winners! (&mut g))
      (Ok (Prepared g providers selection)))))

;: Link `link` into the bytes of a PIE or DSO.
(define (link [link : (&mut l Request)]) : image.ImageResult
  (let
    [plan : loader.LoaderPlan
      (match (loader.plan-output (& link.semantic) (& link.policy.output))
        [(Ok p) p]
        [(Err why) (return (image.ImageResult.Err why))])]
    (match (prepare link)
      [(Err why) (image.ImageResult.Err why)]
      [(Ok prepared)
        (image.link!
          (&mut prepared.graph)
          (& link.policy)
          (slice-view prepared.providers.slots 0 prepared.providers.len)
          (& prepared.selection)
          (& plan)
          (& link.entry))])))

(cfg test (import stdlib.test))

(cfg
  test
  (define (order-section! [g : (&mut graph.Graph)] [name : (& str)]) : i64
    (let
      [index : i64 g.sections.len]
      (graph.add-section!
        g
        (graph.LinkSection
          (string.copy name)
          input.data
          8
          8
          (__tl_make-array u8 8)
          -1
          -1
          0))
      index)))

;; Direct objects hold sections [0, 2), the second after the first archive;
;; selection pulled [2, 5). A pulled unprioritized `.init_array` entry, which
;; GNU ld would place before the later direct one, and a pulled `.fini` fail;
;; a pulled entry of another priority, or one with no later direct entry of
;; its priority, keeps GNU ld's order.
(cfg
  test
  (test
    pulled-member-order
    (let
      [g : graph.Graph (graph.new)]
      [_init : i64 (order-section! (&mut g) ".init")]
      [later : i64 (order-section! (&mut g) ".init_array")]
      [pulled : i64 (order-section! (&mut g) ".init_array")]
      [prioritized : i64 (order-section! (&mut g) ".init_array.00101")]
      [_fini : i64 (order-section! (&mut g) ".fini")]
      (graph.add-init-array! (&mut g) later 1 -1)
      (graph.add-init-array! (&mut g) pulled 1 -1)
      (graph.add-init-array! (&mut g) prioritized 1 101)
      (test.assert-owned-string-eq
        (pulled-order-error (& g) 2 3 1 2)
        "contributes .init_array at the priority of .init_array in a later input, which GNU ld would order after it"
        "same priority as a later direct entry")
      (test.assert-owned-string-eq
        (pulled-order-error (& g) 2 3 2 2)
        ""
        "no later direct entry")
      (test.assert-owned-string-eq
        (pulled-order-error (& g) 3 4 1 2)
        ""
        "another priority")
      (test.assert-owned-string-eq
        (pulled-order-error (& g) 4 5 1 2)
        "contributes .fini, whose place in the run would differ from GNU ld's"
        "a pulled .fini"))))

;; An input is read by its contents, not its name: `!<arch>\n`, an ELF
;; ET_DYN, another ELF type, and anything else as a linker script.
(cfg
  test
  (test
    input-kinds
    (let
      [archive : (__tl_dyn-array u8)
        (__tl_make-array
          (cast 33 : u8)
          (cast 60 : u8)
          (cast 97 : u8)
          (cast 114 : u8)
          (cast 99 : u8)
          (cast 104 : u8)
          (cast 62 : u8)
          (cast 10 : u8))]
      [elf : (__tl_dyn-array u8) (__tl_make-array u8 18)]
      [script : (__tl_dyn-array u8)
        (__tl_make-array
          (cast 71 : u8)
          (cast 82 : u8)
          (cast 79 : u8)
          (cast 85 : u8)
          (cast 80 : u8))]
      (set! (array-ref elf 0) (cast 127 : u8))
      (set! (array-ref elf 1) (cast 69 : u8))
      (set! (array-ref elf 2) (cast 76 : u8))
      (set! (array-ref elf 3) (cast 70 : u8))
      (test.assert-i64-eq (kind-of (& archive)) kind-archive "archive magic")
      (set! (array-ref elf 16) (cast 1 : u8))
      (test.assert-i64-eq (kind-of (& elf)) kind-object "ELF ET_REL")
      (set! (array-ref elf 16) (cast 3 : u8))
      (test.assert-i64-eq (kind-of (& elf)) kind-dso "ELF ET_DYN")
      (test.assert-i64-eq (kind-of (& script)) kind-script "GROUP script")
      (test.assert-i64-eq
        (kind-of (& (__tl_make-array u8 0)))
        kind-script
        "empty input"))))