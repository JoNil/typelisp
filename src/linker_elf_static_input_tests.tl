(import linker_ar_dialect_reader as ar)
(import linker_archive_core as archive)
(import linker_elf_static_dwarf_profile as dwarf)
(import linker_elf_static_input as input)
(import linker_static_graph as graph)
(import stdlib.byte_buf)
(import stdlib.hashmap)
(import (hashmap.hashmap String i64) as names)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as cat)
(import stdlib.string)
(import stdlib.test)

(test
  elf-section-name-lookalikes
  (test.assert-true (input.legacy-ctors? ".ctors.001") "constructor suffix")
  (test.assert-true (input.legacy-ctors? ".dtors") "destructors")
  (test.assert-true (input.legacy-ctors? ".dtors.") "empty suffix")
  (test.assert-false (input.legacy-ctors? ".ctorsx") "missing delimiter")
  (test.assert-false (input.legacy-ctors? "xdtors.1") "missing dot")
  (test.assert-false (input.array-mismatch? 1 "xinit_array") "lookalike")
  (test.assert-i64-eq (input.metadata-kind ".debug_info") dwarf.first "DWARF")
  (test.assert-i64-eq (input.metadata-kind ".zdebug_") dwarf.first "compressed")
  (test.assert-i64-eq (input.metadata-kind ".debug") 0 "short")
  (test.assert-i64-eq (input.metadata-kind "xdebug_info") 0 "wrong prefix")
  (test.assert-i64-eq (input.metadata-kind ".eh_frame_hdr") 0 "frame header")
  (test.assert-i64-eq (input.metadata-kind ".sframe") input.sframe "SFrame")
  (test.assert-i64-eq
    (input.metadata-kind "tl_backtrace_map_data")
    input.backtrace-map
    "map"))

;; Assemble the word at `at` bytewise in little-endian order.
(define (name-word [name : (& str)] [at : i64]) : i64
  (let
    [word : i64 0]
    (for [j (iterator.range 1 9)]
      (set!
        word
        (bit-or
          (shl word 8)
          (cast (string.string-ref name (+ at (- 8 j))) : i64))))
    word))

;; Mirror bucket's length plus bounded first, middle and last words.
(define (name-hash [name : (& str)]) : i64
  (let
    [n (string.string-length name)]
    [h n]
    (if (< n 8)
      (for [i (iterator.range 0 n)]
        (set! h (bit-or (shl h 8) (cast (string.string-ref name i) : i64))))
      (begin
        (set! h (* (bit-xor h (name-word name 0)) -4658895280553007687))
        (set!
          h
          (* (bit-xor h (name-word name (shr (- n 8) 1))) -4658895280553007687))
        (set! h (bit-xor h (name-word name (- n 8))))))
    (set! h (* h -4658895280553007687))
    (bit-xor h (shr h 49))))

(test
  elf-archive-name-spans
  (let
    [q
      (input.Requests
        (__tl_make-array i64 0)
        65535
        (__tl_make-array i64 0)
        (__tl_make-array i64 0)
        0)]
    [text "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGH"]
    (for [n (iterator.range 0 26)]
      (for [at (iterator.range 0 8)]
        (let
          [name (string.substring (& text) at n)]
          (test.assert-i64-eq
            (input.bucket (& q) (& text) at n)
            (input.bucket (& q) (& name) 0 n)
            "unaligned archive span and exact-length request"))))
    (set! q.mask -1)
    (for [base (iterator.range 0 8)]
      (for [at (iterator.range 0 8)]
        (for [n (iterator.range 0 26)]
          (test.assert-i64-eq
            (input.bucket
              (& q)
              (string.substring-view (& text) base (+ at n))
              at
              n)
            (name-hash (string.substring-view (& text) (+ base at) n))
            "bounded hash at every view and name alignment"))))))

;; A one-bucket chain forces a collision. Only the exact matches leave the
;; chain, even when they straddle another spelling and a pass boundary.
(test
  elf-archive-colliding-demands
  (let
    [index (__tl_make-array u8 22)]
    [data
      (begin
        (set! (array-ref index 3) (cast 3 : u8))
        (for [i (iterator.range 0 3)]
          (set! (array-ref index (+ 7 (* 4 i))) (cast 90 : u8))
          (set!
            (array-ref index (+ 16 (* 2 i)))
            (cast
              (if (= i 1)
                'b'
                'a')
              : u8)))
        (cat.str-cat
          "!<arch>\n/               0           0     0     644     22        `\n"
          (byte_buf.to-string (byte_buf.from-array index))
          "obj             0           0     0     644     1         `\nx\n"))]
    [g (graph.new)]
    [q
      (input.Requests
        (__tl_make-array i64 1)
        0
        (__tl_make-array i64 3)
        (__tl_make-array i64 3)
        0)]
    (set! (array-ref q.heads 0) 3)
    (set! (array-ref q.next 2) 2)
    (set! (array-ref q.next 1) 1)
    (match (ar.read
      (& data)
      (archive.ArchiveIdentity 1 0)
      (GnuSystemV)
      (archive.ArchiveLimits 1024 4 65536 2 4 1 1024))
      [(ReadArchive lib)
        (match (graph.add-symbol!
          (&mut g)
          (graph.LinkSymbol "a" graph.undefined 0 true false false false 0 0 0))
          [(Ok) unit]
          [_ (test.assert-true false "undefined symbol")])
        (input.schedule! (&mut q) (& g) (& lib) (& data) 0 1)
        (test.assert-i64-eq q.len 2 "only equal names")
        (test.assert-i64-eq (input.pop! (&mut q)) 2 "later hint this pass")
        (test.assert-i64-eq (input.pop! (&mut q)) 3 "earlier hint next pass")
        (test.assert-i64-eq (array-ref q.heads 0) 2 "other name retained")
        (test.assert-i64-eq (array-ref q.next 1) 0 "chain repaired")]
      [(ReadFailed error)
        (test.assert-true false (ar.error-message "fixture" (& error)))])))

(define (empty-gnu-archive [ordinary-members : i64]) : String
  (let
    [header "m               0           0     0     644     0         `\n"]
    [index-header
      "!<arch>\n/               0           0     0     644     4         `\n"]
    [buf (byte_buf.with-capacity (+ 72 (* ordinary-members 60)))]
    (set! buf (byte_buf.append-string buf index-header))
    (for [_ (iterator.range 0 4)]
      (set! buf (byte_buf.push buf (cast 0 : u8))))
    (for [_ (iterator.range 0 ordinary-members)]
      (set! buf (byte_buf.append-string buf (string.copy (& header)))))
    (byte_buf.to-string buf)))

;; The static input reader accepts up to 65,535 ordinary members plus 4 special
;; members (65,539 rows total), beyond the former 16,384 cap.
(test
  elf-archive-member-limit-matches-65535
  (let
    [over-old (empty-gnu-archive 16400)]
    [at-cap (empty-gnu-archive 65538)]
    [over-cap (empty-gnu-archive 65539)]
    [g (graph.new)]
    [sigs (names.new)]
    (match (input.extract!
      (&mut g)
      (&mut sigs)
      "over-old.a"
      (& over-old)
      false
      false)
      [(Ok) unit]
      [(Err why) (test.assert-true false why)])
    (match (input.extract!
      (&mut g)
      (&mut sigs)
      "at-cap.a"
      (& at-cap)
      false
      false)
      [(Ok) unit]
      [(Err why) (test.assert-true false why)])
    (match (input.extract!
      (&mut g)
      (&mut sigs)
      "over-cap.a"
      (& over-cap)
      false
      false)
      [(Ok) (test.assert-true false "65540 archive rows must fail")]
      [(Err why)
        (test.assert-true
          (string.contains (& why) "archive exceeds member limit")
          why)])))