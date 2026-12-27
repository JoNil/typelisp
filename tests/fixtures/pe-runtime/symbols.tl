(import stdlib.io)

(cfg
  aggregate
  (define (probe)
    (:export-symbol "__tl_global_aggregate_arena") : i64
    42))

(cfg
  boot
  (define (probe)
    (:export-symbol "tl_boot_pool") : i64
    42))

(cfg
  boot
  (define (second)
    (:export-symbol "tl_boot_off") : i64
    1))

(cfg
  setup
  (define (probe)
    (:export-symbol "tl_setup_argv") : i64
    42))

(cfg
  memchr
  (define (probe)
    (:export-symbol "tl_memchr") : i64
    42))

(cfg
  stack
  (define (probe)
    (:export-symbol "__chkstk") : i64
    42))

(cfg
  bridge
  (define (probe)
    (:c-export "tl_boot_off") : i64
    42))

(cfg
  entry
  (define (start) : i64
    42))

(cfg
  cell
  (define start : i64
    42))

(cfg alias (extern used (:symbol "tl-boot-off") : i64))
(cfg private-data (extern used (:symbol "__tl_global_aggregate_arena") : i64))

(cfg
  (not
    (any aggregate boot setup memchr stack bridge entry cell alias private-data))
  (define (probe)
    (:export-symbol "tl_boot_pool_next") : i64
    42))

(define (main) : i64
  (when (!= (io.arg-count) 1) (return 1))
  (cfg
    entry
    (start)
    (cfg
      cell
      start
      (cfg
        (any alias private-data)
        (if (> used 0)
          42
          1)
        (probe)))))