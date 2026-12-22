;; Measurement-only native package fetch allocation probe (opt-in benchmark).
;; Runs the real fetch path in-process and prints runtime allocation deltas.
(import package_fetch_cli_core as fetch)
(import stdlib.io)
(import stdlib.profile)
(import stdlib.string)
(import stdlib.str_cat_runtime as str_cat)
(import user_config_core as user_config)

(define (main) : i64
  (user_config.user-config-initialize!)
  (profile.alloc-reset-peak)
  (let
    [before-total : i64 (profile.alloc-total)]
    [before-live : i64 (profile.alloc-live)]
    [status : i64 (fetch.fetch-run-from 2 (io.arg-count))]
    [after-total : i64 (profile.alloc-total)]
    [after-live : i64 (profile.alloc-live)]
    [peak : i64 (profile.alloc-peak)]
    (let
      [line : String
        (str_cat.str-cat
          "git-checkout-alloc|status="
          (string.int->string status)
          "|alloc_total_delta="
          (string.int->string (- after-total before-total))
          "|alloc_live_delta="
          (string.int->string (- after-live before-live))
          "|alloc_peak_delta="
          (string.int->string (- peak before-live)))]
      (io.print-error (& line))
      (io.print-error "\n"))
    status))