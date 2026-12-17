;# Render one validated import without reopening the local toolchain. Only
;# the key and rendered text (or the diagnostic) survive the record's scratch
;# arena. The CLI orders these rows by key and diagnostics by file name.
(import native_link_manifest_types as n)
(import cli_event_core as events)
(import toolchain_profile_store as store)
(import stdlib.byte_buf)
(import stdlib.clone)
(import stdlib.crypto_sha256 as sha)
(import stdlib.iterator)
(import stdlib.json)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.text_buf)

(define (runtime-name [family : (& n.RuntimeFamily)]) : String
  (match family
    [(n.CompilerFreestanding) "freestanding"]
    [(n.GlibcRuntime) "glibc"]
    [(n.MuslRuntime) "musl"]
    [(n.MsvcRuntime) "msvc"]
    [(n.UcrtRuntime) "ucrt"]))

(define (frame-hex [frame : (& (__tl_dyn-array u8))]) : String
  (let
    [bytes : byte_buf.ByteBuf (byte_buf.from-array (store.copy-array frame))]
    (match (sha.digest (byte_buf.as-bytes (& bytes)))
      [(Sha256FinalizeOk digest) (sha.to-hex (& digest))]
      [_ ""])))

(define (quoted [text : (& str)]) : String
  (str_cat.str-cat "\"" (json.escape-string (& (events.json-utf8 text))) "\""))

;: One logical file row: id (or "" for a search root), root id and path.
(define (row-text
  [machine? : bool]
  [kind : (& str)]
  [id : (& str)]
  [root : (& str)]
  [path : (& str)]) : String
  (if machine?
    (str_cat.str-cat
      "{"
      (if (string.eq id "")
        ""
        (str_cat.str-cat "\"id\":" (quoted id) ","))
      "\"root\":"
      (quoted root)
      ",\"path\":"
      (quoted path)
      "}")
    (str_cat.str-cat
      "  "
      (string.copy kind)
      " "
      (if (string.eq id "")
        ""
        (str_cat.str-cat (string.copy id) " "))
      (string.copy root)
      " "
      (quoted path)
      "\n")))

(define (shown-text
  [stored : (& s store.StoredProfile)]
  [machine? : bool]
  [local? : bool]) : String
  (let
    [profile : (& s n.NativeToolchainProfile) (& stored.profile)]
    [out (text_buf.empty)]
    [digest (frame-hex (& stored.frame))]
    [schema (string.int->string (cast profile.schema-version : i64))]
    [runtime (runtime-name (& profile.runtime))]
    (text_buf.append!
      out
      (if machine?
        (str_cat.str-cat
          "{\"id\":"
          (quoted (& profile.id))
          ",\"mode\":"
          (quoted (& stored.mode))
          ",\"schema\":"
          schema
          ",\"target\":"
          (quoted (& profile.target-triple))
          ",\"runtime\":"
          (quoted (& runtime))
          ",\"sha256\":"
          (quoted (& digest))
          ",\"files\":[")
        (str_cat.str-cat
          "profile "
          (string.copy (& profile.id))
          " mode "
          (string.copy (& stored.mode))
          " schema "
          schema
          " target "
          (string.copy (& profile.target-triple))
          " runtime "
          runtime
          " sha256 "
          digest
          "\n")))
    (for [i (iterator.range 0 (array-length (& profile.files)))]
      (let
        [file (& (array-ref profile.files i))]
        (when (and machine? (> i 0)) (text_buf.append! out ","))
        (text_buf.append!
          out
          (row-text
            machine?
            "file"
            (& file.id)
            (& file.path.root-id)
            (& file.path.relative)))))
    (when machine? (text_buf.append! out "],\"tools\":["))
    (for [i (iterator.range 0 (array-length (& profile.tools)))]
      (let
        [tool (& (array-ref profile.tools i))]
        (when (and machine? (> i 0)) (text_buf.append! out ","))
        (text_buf.append!
          out
          (row-text
            machine?
            "tool"
            (& tool.id)
            (& tool.root-id)
            (& tool.relative)))))
    (when machine? (text_buf.append! out "],\"search\":["))
    (for [i (iterator.range 0 (array-length (& profile.search-roots)))]
      (let
        [row (& (array-ref profile.search-roots i))]
        (when (and machine? (> i 0)) (text_buf.append! out ","))
        (text_buf.append!
          out
          (row-text machine? "search" "" (& row.root-id) (& row.relative)))))
    (when machine? (text_buf.append! out "],\"roots\":["))
    (for [i (iterator.range 0 (array-length (& stored.bindings.roots)))]
      (let
        [root (& (array-ref stored.bindings.roots i))]
        [path
          (if local?
            (quoted (& root.host-path))
            (if machine?
              "\"<redacted>\""
              "<redacted>"))]
        (when (and machine? (> i 0)) (text_buf.append! out ","))
        (text_buf.append!
          out
          (if machine?
            (str_cat.str-cat
              "{\"id\":"
              (quoted (& root.root-id))
              ",\"path\":"
              path
              "}")
            (str_cat.str-cat
              "  root "
              (string.copy (& root.root-id))
              " "
              path
              "\n")))))
    (when machine? (text_buf.append! out "]}"))
    (text_buf.render out)))

(defenum ShowRow
  (ShowProfile String String)
  (ShowError String))

(clone.gen-clone ShowRow)

(define (show-record
  [dir : (& str)]
  [path : (& str)]
  [machine? : bool]
  [local? : bool]) : ShowRow
  (match (store.load-head dir path "")
    [(Stale why) (ShowError why)]
    [(Loaded stored)
      (let
        [id (& stored.profile.id)]
        [mode (& stored.mode)]
        (cond
          [(string.eq mode "") (ShowError "import key differs")]
          [(not (string.eq path (& (store.head-path dir id mode))))
            (ShowError "entry name differs")]
          [else
            (let
              [text (shown-text (& stored) machine? local?)]
              ;; The checked key has a fixed prefix, then id and mode
              ;; separated by spaces (forbidden in ids).
              (ShowProfile stored.key text))]))]))