;; tlci_pages_tests.tl - page mapping, protection and rollback tests kept out
;; of the production module.
(import stdlib.io)
(import stdlib.string)
(import tlci_pages as pages)

(define (tlci-pages-allocate-code [byte-count : i64]) : pages.ResultTlciPageRegion
  (pages.tlci-pages-allocate-rw byte-count true))

(define (tlci-pages-map-code [bytes : (& bytes (__tl_dyn-array u8))]) : pages.ResultTlciPageRegion
  (let
    [region (try (tlci-pages-allocate-code (array-length bytes)))]
    (match (pages.tlci-pages-copy-from-array! region bytes)
      [(Err message) (Err (pages.tlci-pages-rollback-error region message))]
      [(Ok)
        (match (pages.tlci-pages-protect-code-executable region)
          [(Ok executable) (Ok executable)]
          [(Err message) (Err (pages.tlci-pages-rollback-error region message))])])))

(define (tlci-pages-map-data [bytes : (& bytes (__tl_dyn-array u8))]) : pages.ResultTlciPageRegion
  (let
    [region (try (pages.tlci-pages-allocate-data (array-length bytes)))]
    (match (pages.tlci-pages-copy-from-array! region bytes)
      [(Err message) (Err (pages.tlci-pages-rollback-error region message))]
      [(Ok) (Ok region)])))

(define (tlci-pages-read-byte [region : pages.TlciPageRegion] [offset : i64]) : u8
  (unsafe
    (ptr-read (ptr-offset (pages.tlci-pages-addr->ptr-u8 region.addr) offset))))

(define (tlci-pages-test-bytes [a : u8] [b : u8] [c : u8]) : (__tl_dyn-array u8)
  (__tl_make-array a b c))

(define (tlci-pages-test-release-ok? [region : pages.TlciPageRegion]) : bool
  (match (pages.tlci-pages-release region)
    [(Ok) true]
    [(Err _) false]))

(define (tlci-pages-test-panic-if [failed : bool] [message : String]) : unit
  (if failed
    (io.panic message)
    unit))

(cfg
  test
  (define (tlci-pages-test-map-rollback?
    [code? : bool]
    [copy? : bool]
    [protect? : bool]
    [release? : bool]
    [expected : String]) : bool
    (let
      [bytes : (__tl_dyn-array u8)
        (tlci-pages-test-bytes (cast 1 : u8) (cast 2 : u8) (cast 3 : u8))]
      [_inject : unit
        (pages.tlci-pages-test-inject! copy? protect? false release?)]
      [result : pages.ResultTlciPageRegion
        (if code?
          (tlci-pages-map-code bytes)
          (tlci-pages-map-data bytes))]
      [attempts : i64 pages.tlci-pages-test-release-attempts]
      [_reset : unit (pages.tlci-pages-test-inject! false false false false)]
      (and
        (= attempts 1)
        (match result
          [(Err message) (string.eq message expected)]
          [(Ok region)
            (match (pages.tlci-pages-release region)
              [(or (Ok) (Err _)) false])])))))

(test
  tlci-pages-first-error-policy
  (tlci-pages-test-panic-if
    (not
      (and
        (string.eq
          (pages.tlci-pages-first-error
            "tlci pages: injected copy failure"
            (Ok))
          "tlci pages: injected copy failure")
        (string.eq
          (pages.tlci-pages-first-error
            "tlci pages: injected copy failure"
            (Err "tlci pages: page release failed"))
          "tlci pages: injected copy failure; cleanup/release: tlci pages: page release failed")))
    "tlci pages: first-error policy changed"))

(test
  tlci-pages-map-rollback-faults
  (tlci-pages-test-panic-if
    (not
      (and
        (tlci-pages-test-map-rollback?
          true
          true
          false
          false
          "tlci pages: injected copy failure")
        (tlci-pages-test-map-rollback?
          false
          true
          false
          false
          "tlci pages: injected copy failure")
        (tlci-pages-test-map-rollback?
          true
          true
          false
          true
          "tlci pages: injected copy failure; cleanup/release: tlci pages: page release failed")
        (tlci-pages-test-map-rollback?
          false
          true
          false
          true
          "tlci pages: injected copy failure; cleanup/release: tlci pages: page release failed")
        (tlci-pages-test-map-rollback?
          true
          false
          true
          false
          "tlci pages: code page protection failed")
        (tlci-pages-test-map-rollback?
          true
          false
          true
          true
          "tlci pages: code page protection failed; cleanup/release: tlci pages: page release failed")))
    "tlci pages: injected rollback failed"))

(test
  tlci-pages-invalid-size
  (match (tlci-pages-allocate-code 0)
    [(Err _) unit]
    [(Ok region)
      (match (pages.tlci-pages-release region)
        [(Ok) (io.panic "tlci pages: expected invalid size failure")]
        [(Err message) (io.panic message)])]))

(test
  tlci-pages-map-data-non-executable
  (let
    [bytes : (__tl_dyn-array u8)
      (tlci-pages-test-bytes (cast 17 : u8) (cast 34 : u8) (cast 51 : u8))]
    (match (tlci-pages-map-data bytes)
      [(Err message) (io.panic message)]
      [(Ok region)
        (let
          [content-ok : bool
            (and
              (= (cast (tlci-pages-read-byte region 0) : i64) 17)
              (= (cast (tlci-pages-read-byte region 1) : i64) 34)
              (= (cast (tlci-pages-read-byte region 2) : i64) 51))]
          [flags-ok : bool
            (and (not region.code) region.writable (not region.executable))]
          [exec-rejected : bool
            (match (pages.tlci-pages-protect-code-executable region)
              [(Err _) true]
              [(Ok _) false])]
          [release-ok : bool (tlci-pages-test-release-ok? region)]
          (tlci-pages-test-panic-if
            (not (and content-ok flags-ok exec-rejected release-ok))
            "tlci pages: data mapping failed")
          unit)])))

(test
  tlci-pages-map-code-rx
  (let
    [bytes : (__tl_dyn-array u8)
      (tlci-pages-test-bytes (cast 195 : u8) (cast 144 : u8) (cast 144 : u8))]
    (match (tlci-pages-map-code bytes)
      [(Err message) (io.panic message)]
      [(Ok region)
        (let
          [content-ok : bool
            (and
              (= (cast (tlci-pages-read-byte region 0) : i64) 195)
              (= (cast (tlci-pages-read-byte region 1) : i64) 144)
              (= (cast (tlci-pages-read-byte region 2) : i64) 144))]
          [flags-ok : bool
            (and region.code (not region.writable) region.executable)]
          [copy-rejected : bool
            (match (pages.tlci-pages-copy-from-array! region bytes)
              [(Err _) true]
              [(Ok) false])]
          [release-ok : bool (tlci-pages-test-release-ok? region)]
          (tlci-pages-test-panic-if
            (not (and content-ok flags-ok copy-rejected release-ok))
            "tlci pages: code mapping failed")
          unit)])))