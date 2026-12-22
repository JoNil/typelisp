(import stdlib.net_linux as linux)
(import stdlib.net_linux_core as core)

(define (main) : i64
  (linux.adapter-with-host (core.Host (core.Kernel) linux.now-ms))
  42)