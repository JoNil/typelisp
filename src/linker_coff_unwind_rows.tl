;; The order that MSVC's linker requires of an object's RUNTIME_FUNCTION rows:
;; it refuses a `.pdata` whose functions do not ascend (LNK1223), where LLD and
;; the internal linker sort the rows of the whole image themselves.
(import linker_coff_object_reader as coff)
(import stdlib.byte_buf as buf)
(import stdlib.byte_le as le)
(import stdlib.iterator)
(import stdlib.string)

(define imgrel : i64
  3)

;; The section and offset of the address that relocation `k` of `s` puts at
;; `at`, or section 0 if it is another relocation.
(defstruct Address
  (section i64)
  (offset i64))

(define (address
  [data : (& (__tl_dyn-array u8))]
  [o : (& coff.CoffObject)]
  [s : (& coff.CoffSection)]
  [k : i64]
  [at : i64]) : Address
  (let
    [r (& (array-ref o.relocations.slots (+ s.first-relocation k)))]
    [p : i64 (coff.primary-at o r.symbol)]
    (if (or (!= r.offset at) (!= r.kind imgrel) (< p 0))
      (Address 0 0)
      (Address
        (array-ref o.symbols.slots p).section
        (+
          (array-ref o.symbols.slots p).value
          (le.read-u32 data (+ s.offset at)))))))

;; What is wrong with the `.pdata` rows of the COFF object `object`, or "".
(define (problem [object : (& str)]) : String
  (let
    [data (buf.to-array (buf.from-string (string.copy object)))]
    (match (coff.read (& data) (& (coff.default-limits)))
      [(Object o)
        (for [i (iterator.range 0 o.sections.len)]
          (let
            [s (& (array-ref o.sections.slots i))]
            [last (Address 0 0)]
            (when
              (string.eq (& s.name) ".pdata")
              (when
                (or (!= (% s.size 12) 0) (!= (* 4 s.relocation-count) s.size))
                (return "a .pdata section is not rows of three addresses"))
              (for [row (iterator.range 0 (/ s.size 12))]
                (let
                  [at : i64 (* 12 row)]
                  [begin (address (& data) (& o) s (* 3 row) at)]
                  [end (address (& data) (& o) s (+ (* 3 row) 1) (+ at 4))]
                  [info (address (& data) (& o) s (+ (* 3 row) 2) (+ at 8))]
                  (when
                    (or
                      (<= begin.section 0)
                      (!= begin.section end.section)
                      (<= end.offset begin.offset)
                      (<= info.section 0)
                      (!= (% info.offset 4) 0))
                    (return "a .pdata row describes no function"))
                  (when
                    (or
                      (< begin.section last.section)
                      (and
                        (= begin.section last.section)
                        (< begin.offset last.offset)))
                    (return "the .pdata rows do not ascend"))
                  (set! last end))))))
        ""]
      [_ "not a COFF object"])))