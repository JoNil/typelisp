;; Only the entry module imports cpuid (#9678).
(import entry_import_scope_cpuid_user)
(import entry_import_scope_cpuid_dep.answer as cpuid)

(define (main) : i64
  (-
    (+ (cpuid) (entry_import_scope_cpuid_user.user-leaf))
    (entry_import_scope_cpuid_user.user-leaf)))