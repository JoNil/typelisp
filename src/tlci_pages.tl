;; tlci_pages.tl - Host page mapping/protection helpers for the tlci loader.
;;
;; This module is the OS boundary only: it allocates page-backed memory, copies
;; synthetic byte buffers into it, flips code pages from RW to RX, keeps data
;; pages non-executable, and releases the mapping. Container parsing, fixups,
;; and callback ABI entry belong to tlci_loader.
(import stdlib.str_cat_runtime as str_cat)

(defstruct TlciPageRegion
  (addr i64)
  (size i64)
  (code bool)
  (writable bool)
  (executable bool))

(defenum ResultTlciPageRegion
  (:must-use)
  (Ok TlciPageRegion)
  (Err String))

(defenum ResultTlciPageUnit
  (:must-use)
  (Ok)
  (Err String))

;; Test-only fault controls are reset by each fixture. A simulated failed
;; release deliberately retains its mapping until process exit, matching the
;; real failure contract without attempting an unsafe second unmap.
(cfg
  test
  (define tlci-pages-test-fail-copy : bool
    false))
(cfg
  test
  (define tlci-pages-test-fail-code-protect : bool
    false))
(cfg
  test
  (define tlci-pages-test-fail-data-protect : bool
    false))
(cfg
  test
  (define tlci-pages-test-fail-release : bool
    false))
(cfg
  test
  (define tlci-pages-test-release-attempts : i64
    0))

(cfg
  test
  (define (tlci-pages-test-inject!
    [copy? : bool]
    [code-protect? : bool]
    [data-protect? : bool]
    [release? : bool]) : unit
    (set! tlci-pages-test-fail-copy copy?)
    (set! tlci-pages-test-fail-code-protect code-protect?)
    (set! tlci-pages-test-fail-data-protect data-protect?)
    (set! tlci-pages-test-fail-release release?)
    (set! tlci-pages-test-release-attempts 0)))

(define tlci-pages-page-size : i64
  4096)
(define tlci-pages-linux-prot-read : i64
  1)
(define tlci-pages-linux-prot-write : i64
  2)
(define tlci-pages-linux-prot-exec : i64
  4)
(define tlci-pages-linux-map-private : i64
  2)
(define tlci-pages-linux-map-anonymous : i64
  32)
(cfg
  windows
  (define tlci-pages-windows-mem-commit-reserve : i32
    (cast 12288 : i32)))
(cfg
  windows
  (define tlci-pages-windows-mem-release : i32
    (cast 32768 : i32)))
(cfg
  windows
  (define tlci-pages-windows-page-readwrite : i32
    (cast 4 : i32)))
(cfg
  windows
  (define tlci-pages-windows-page-readonly : i32
    (cast 2 : i32)))
(cfg
  windows
  (define tlci-pages-windows-page-execute-read : i32
    (cast 32 : i32)))

(cfg
  windows
  (unsafe
    (extern (tlci-pages-win-virtual-alloc
      [address : i64]
      [size : i64]
      [allocation-type : i32]
      [protect : i32]) : i64 (:symbol "VirtualAlloc"))))

(cfg
  windows
  (unsafe
    (extern (tlci-pages-win-virtual-protect
      [address : i64]
      [size : i64]
      [new-protect : i32]
      [old-protect : (MutPtr i32)]) : i32 (:symbol "VirtualProtect"))))

(cfg
  windows
  (unsafe
    (extern (tlci-pages-win-virtual-free
      [address : i64]
      [size : i64]
      [free-type : i32]) : i32 (:symbol "VirtualFree"))))

(define (tlci-pages-round-size [byte-count : i64]) : i64
  (bit-and (+ byte-count (- tlci-pages-page-size 1)) (- 0 tlci-pages-page-size)))

(define (tlci-pages-addr->mut-u8 [addr : i64]) : (MutPtr u8)
  (unsafe
    (int->ptr (cast addr : u64) : (MutPtr u8))))

(define (tlci-pages-addr->ptr-u8 [addr : i64]) : (Ptr u8)
  (unsafe
    (int->ptr (cast addr : u64) : (Ptr u8))))

(define (tlci-pages-array-ptr [bytes : (& bytes (__tl_dyn-array u8))]) : (Ptr
    u8)
  (unsafe
    (ptr-cast (__tl_array-data (deref bytes)) : (Ptr u8))))

(unsafe
  (extern (tlci-pages-runtime-copy-bytes!
    [dst : (MutPtr u8)]
    [src : (Ptr u8)]
    [count : i64]) : unit (:symbol "tl_memcpy")))

;; The runtime's bulk copy: mapping the embedded stdlib image copies the whole
;; image here, too much for a byte loop on every compile.
(define (tlci-pages-copy-bytes!
  [dst : (MutPtr u8)]
  [src : (Ptr u8)]
  [count : i64]) : unit
  (if (> count 0)
    (unsafe
      (tlci-pages-runtime-copy-bytes! dst src count))
    unit))

(cfg
  (not windows)
  (define (tlci-pages-linux-status-ok? [result : i64]) : bool
    (not (and (>= result -4095) (< result 0)))))

(cfg
  (not windows)
  (define (tlci-pages-linux-allocate-rw [size : i64]) : i64
    (unsafe
      (syscall
        9
        0
        size
        (+ tlci-pages-linux-prot-read tlci-pages-linux-prot-write)
        (+ tlci-pages-linux-map-private tlci-pages-linux-map-anonymous)
        -1
        0))))

(cfg
  (not windows)
  (define (tlci-pages-linux-protect [region : TlciPageRegion] [prot : i64]) : bool
    (tlci-pages-linux-status-ok?
      (unsafe
        (syscall 10 region.addr region.size prot)))))

(cfg
  (not windows)
  (define (tlci-pages-linux-release [region : TlciPageRegion]) : bool
    (tlci-pages-linux-status-ok?
      (unsafe
        (syscall 11 region.addr region.size)))))

(cfg
  windows
  (define (tlci-pages-windows-allocate-rw [size : i64]) : i64
    (unsafe
      (tlci-pages-win-virtual-alloc
        0
        size
        tlci-pages-windows-mem-commit-reserve
        tlci-pages-windows-page-readwrite))))

(cfg
  windows
  (define (tlci-pages-windows-protect [region : TlciPageRegion] [protect : i32]) : bool
    (let
      [old : (__tl_dyn-array i32) (__tl_make-array i32 1)]
      [ok : i32
        (let
          [old-protect : (MutPtr i32)
            (unsafe
              (ptr-cast (__tl_array-data old) : (MutPtr i32)))]
          (unsafe
            (tlci-pages-win-virtual-protect
              region.addr
              region.size
              protect
              old-protect)))]
      (not (= ok (cast 0 : i32))))))

(cfg
  windows
  (define (tlci-pages-windows-release [region : TlciPageRegion]) : bool
    (not
      (=
        (unsafe
          (tlci-pages-win-virtual-free
            region.addr
            0
            tlci-pages-windows-mem-release))
        (cast 0 : i32)))))

(define (tlci-pages-platform-allocate-rw [size : i64]) : i64
  (cfg
    windows
    (tlci-pages-windows-allocate-rw size)
    (tlci-pages-linux-allocate-rw size)))

(define (tlci-pages-platform-protect-code [region : TlciPageRegion]) : bool
  (cfg
    windows
    (tlci-pages-windows-protect region tlci-pages-windows-page-execute-read)
    (tlci-pages-linux-protect
      region
      (+ tlci-pages-linux-prot-read tlci-pages-linux-prot-exec))))

(define (tlci-pages-platform-protect-data-readonly [region : TlciPageRegion]) : bool
  (cfg
    windows
    (tlci-pages-windows-protect region tlci-pages-windows-page-readonly)
    (tlci-pages-linux-protect region tlci-pages-linux-prot-read)))

(define (tlci-pages-platform-release [region : TlciPageRegion]) : bool
  (cfg
    windows
    (tlci-pages-windows-release region)
    (tlci-pages-linux-release region)))

(define (tlci-pages-allocate-rw [byte-count : i64] [code : bool]) : ResultTlciPageRegion
  (if (<= byte-count 0)
    (Err "tlci pages: byte count must be positive")
    (let
      [size : i64 (tlci-pages-round-size byte-count)]
      [addr : i64 (tlci-pages-platform-allocate-rw size)]
      (if (<= addr 0)
        (Err "tlci pages: page allocation failed")
        (Ok (TlciPageRegion addr size code true false))))))

(define (tlci-pages-allocate-data [byte-count : i64]) : ResultTlciPageRegion
  (tlci-pages-allocate-rw byte-count false))

(define (tlci-pages-copy-from-array!
  [region : TlciPageRegion]
  [bytes : (& bytes (__tl_dyn-array u8))]) : ResultTlciPageUnit
  (let
    [count : i64 (array-length bytes)]
    (cond
      [(cfg test tlci-pages-test-fail-copy false)
        (Err "tlci pages: injected copy failure")]
      [(not region.writable)
        (Err "tlci pages: cannot copy into protected region")]
      [(> count region.size)
        (Err "tlci pages: byte buffer exceeds mapped region")]
      [else
        (tlci-pages-copy-bytes!
          (tlci-pages-addr->mut-u8 region.addr)
          (tlci-pages-array-ptr bytes)
          count)
        (Ok)])))

(define (tlci-pages-protect-code-executable [region : TlciPageRegion]) : ResultTlciPageRegion
  (cond
    [(not region.code) (Err "tlci pages: data pages cannot be executable")]
    [region.executable (Err "tlci pages: code page is already executable")]
    [(and
        (not (cfg test tlci-pages-test-fail-code-protect false))
        (tlci-pages-platform-protect-code region))
      (Ok (TlciPageRegion region.addr region.size true false true))]
    [else (Err "tlci pages: code page protection failed")]))

(define (tlci-pages-protect-data-readonly [region : TlciPageRegion]) : ResultTlciPageRegion
  (if region.code
    (Err "tlci pages: code pages cannot use data protection")
    (if (and
      (not (cfg test tlci-pages-test-fail-data-protect false))
      (tlci-pages-platform-protect-data-readonly region))
      (Ok (TlciPageRegion region.addr region.size false false false))
      (Err "tlci pages: data page protection failed"))))

(define (tlci-pages-release [region : TlciPageRegion]) : ResultTlciPageUnit
  (begin
    (cfg test (+= tlci-pages-test-release-attempts 1) unit)
    (if (and
      (not (cfg test tlci-pages-test-fail-release false))
      (tlci-pages-platform-release region))
      (Ok)
      (Err "tlci pages: page release failed"))))

;; Preserve the primary failure byte-for-byte when cleanup succeeds. A failed
;; release is secondary but never invisible: the caller drops the unmapped or
;; quarantined region and does not retry the release or publish the image.
(define (tlci-pages-first-error
  [primary : String]
  [release : ResultTlciPageUnit]) : String
  (match release
    [(Ok) primary]
    [(Err message)
      (str_cat.str-cat primary (str_cat.str-cat "; cleanup/release: " message))]))

(define (tlci-pages-rollback-error [region : TlciPageRegion] [primary : String]) : String
  (tlci-pages-first-error primary (tlci-pages-release region)))