;; Compare the dynamic linker's admitted bytes with an independent copy of
;; the archive, including when the operand goes through a filesystem alias.
(import linker_elf_dynamic_link as driver)
(import stdlib.io)
(import stdlib.iterator)

(define (main) : i64
  (let
    [expected (io.read-file (io.arg 1))]
    [remaining expected.len]
    (match (driver.read-data (io.arg 2) (&mut remaining))
      [(Binary bytes kind)
        (if (and
          (= kind driver.kind-archive)
          (= remaining 0)
          (= bytes.len expected.len)
          (all? [i (iterator.range 0 bytes.len)]
            (= (array-ref bytes.slots i) (array-ref expected.slots i))))
          0
          1)]
      [_ 2])))