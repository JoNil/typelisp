#!/usr/bin/env sh
set -eu

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
CALLER_DIR=$PWD
cd "$ROOT"
. "$ROOT/scripts/lib-ci-gates.sh"
. "$ROOT/scripts/lib-ci-local.sh"

usage() {
    cat >&2 <<'USAGE'
usage: scripts/ci-affected.sh --base REF [--tier required|advisory|all] [--host linux|windows]
                              [--run [--jobs N] [--memory-mib MIB] [--no-cache] [--no-scope]]
       scripts/ci-affected.sh --paths FILE [--tier required|advisory|all] [--host linux|windows]
       scripts/ci-affected.sh --batch FILE

Select local CI gate IDs from changed paths using directory-based rules.
--tier required (default) prints the required local minimum gate IDs.
--tier advisory prints a conservative superset using gate input classes.
--tier all selects the full host gate table.
--base compares the merge base of REF and HEAD with the working tree, including
staged, unstaged, deleted, renamed (both paths) and nonignored untracked files.
Unknown paths fail safe by selecting the full host table.
--run executes the selected tier through ci-verify.sh, up to --jobs N gates at
once (1-16, default min(4, nproc/2)) within --memory-mib MIB of gate memory
reservations (default half of MemAvailable, at most 16384; a budget below the
largest selected gate runs one gate at a time). An explicit INLINE_TEST,
BUILD_INVARIANCE, INTEGRATION or COMPILE_MANIFEST worker count
(TYPELISP_*_WORKERS, 1-3) is kept; an unset one keeps its script default when
each gate gets at least 3 CPUs, otherwise nproc/N (at least 1).
Outside GitHub Actions --run also reuses a content-addressed bootstrap cache in
target/ci-affected-cache/ keyed on src/, stdlib/, the bootstrap scripts and the
target/stage0 seed (--no-cache rebuilds), and scopes eligible checks to the
changed files (--no-scope checks full corpora).
--paths replays a newline-delimited path inventory without running gates.
--batch replays many inventories in one process. Each record starts with an
"@@<TAB>HOST<TAB>TIER<TAB>OUT" header followed by one path per line.
USAGE
}

fail() { echo "[ci-affected] $*" >&2; exit 2; }
base=
paths=
batch=
run=0
host=
tier=
jobs=
memory_mib=
cache=1
scope=1
while [ "$#" -gt 0 ]; do
    case "$1" in
        --base | --paths | --batch | --host | --tier | --jobs | --memory-mib)
            [ "$#" -ge 2 ] && [ -n "$2" ] || { usage; exit 2; }
            case "$1" in
                --base) [ -z "$base" ] || fail 'duplicate --base'; base=$2 ;;
                --paths)
                    [ -z "$paths" ] || fail 'duplicate --paths'
                    paths=$2
                    case "$paths" in /* | [A-Za-z]:[/\\]*) ;; *) paths="$CALLER_DIR/$paths" ;; esac ;;
                --batch)
                    [ -z "$batch" ] || fail 'duplicate --batch'
                    batch=$2
                    case "$batch" in /* | [A-Za-z]:[/\\]*) ;; *) batch="$CALLER_DIR/$batch" ;; esac ;;
                --host) [ -z "$host" ] || fail 'duplicate --host'; host=$2 ;;
                --tier) [ -z "$tier" ] || fail 'duplicate --tier'; tier=$2 ;;
                --jobs) [ -z "$jobs" ] || fail 'duplicate --jobs'; jobs=$2 ;;
                --memory-mib) [ -z "$memory_mib" ] || fail 'duplicate --memory-mib'; memory_mib=$2 ;;
            esac
            shift 2 ;;
        --run) [ "$run" = 0 ] || fail 'duplicate --run'; run=1; shift ;;
        --no-cache) [ "$cache" = 1 ] || fail 'duplicate --no-cache'; cache=0; shift ;;
        --no-scope) [ "$scope" = 1 ] || fail 'duplicate --no-scope'; scope=0; shift ;;
        -h | --help) usage; exit 0 ;;
        *) usage; exit 2 ;;
    esac
done
if [ "$run" = 0 ] && { [ -n "$jobs$memory_mib" ] || [ "$cache$scope" != 11 ]; }; then
    fail '--jobs, --memory-mib, --no-cache and --no-scope require --run'
fi
if [ -n "$batch" ]; then
    [ -z "$base$paths$host$tier" ] && [ "$run" = 0 ] || fail '--batch must stand alone'
else
    [ -n "$base$paths" ] || { usage; exit 2; }
    [ -z "$base" ] || [ -z "$paths" ] || fail 'choose --base or --paths'
    [ "$run" = 0 ] || [ -n "$base" ] || fail '--run requires --base'
    tier=${tier:-required}
    case "$tier" in required | advisory | all) ;; *) fail "unknown tier: $tier" ;; esac

    native_host=unsupported
    case "$(uname -s)" in
        Linux*) native_host=linux ;;
        MINGW* | MSYS* | CYGWIN*) native_host=windows ;;
    esac
    host=${host:-$native_host}
    case "$host" in linux | windows) ;; *) fail "unsupported host: $host" ;; esac
    [ "$run" = 0 ] || [ "$host" = "$native_host" ] || fail '--run requires the native host'
fi

WORKER_NAMES='TYPELISP_INLINE_TEST_WORKERS TYPELISP_BUILD_INVARIANCE_WORKERS TYPELISP_INTEGRATION_WORKERS TYPELISP_COMPILE_MANIFEST_WORKERS'
cpus=1
if [ "$run" = 1 ]; then
    cpus=$(nproc 2>/dev/null || getconf _NPROCESSORS_ONLN 2>/dev/null || echo 1)
    case "$cpus" in '' | *[!0-9]* | 0) cpus=1 ;; esac
    if [ -z "$jobs" ]; then
        jobs=$((cpus / 2))
        [ "$jobs" -ge 1 ] || jobs=1
        [ "$jobs" -le 4 ] || jobs=4
    fi
    case "$jobs" in [1-9] | 1[0-6]) ;; *) fail "--jobs must be an integer from 1 to 16: $jobs" ;; esac
    case "$memory_mib" in "") ;; *[!0-9]* | 0*) fail "--memory-mib must be a positive MiB count: $memory_mib" ;; esac
    for worker_name in $WORKER_NAMES; do
        eval "worker_set=\${$worker_name+set} worker_value=\${$worker_name-}"
        [ "$worker_set" != set ] || case "$worker_value" in
            1 | 2 | 3) ;;
            *) fail "$worker_name must be 1, 2 or 3: $worker_value" ;;
        esac
    done
fi

mkdir -p "$ROOT/target/exp/ci-affected"
work=$(mktemp -d "$ROOT/target/exp/ci-affected/run.XXXXXX")
gates_dir="$ROOT/scripts/ci-gates.d"

inventory() { "$ROOT/scripts/ci-verify.sh" --list-gates "$1" > "$2"; }
ci_gates_load "$gates_dir" > "$work/gates-full.tsv" || { rm -rf -- "$work"; exit 1; }

if [ -n "$base" ]; then
    base_oid=$(git rev-parse --verify --end-of-options "$base^{commit}") || { rm -rf -- "$work"; fail "invalid base ref: $base"; }
    merge_base=$(git merge-base "$base_oid" HEAD) || { rm -rf -- "$work"; fail "no merge base with: $base"; }
    paths="$work/paths.txt"
    # Git quotes unusual paths (including embedded newlines); those fail safe to full.
    git -c core.quotePath=true diff --no-relative --no-ext-diff --no-textconv --name-only --no-renames "$merge_base" -- > "$paths"
    git -c core.quotePath=true ls-files --others --exclude-standard >> "$paths"
    echo "[ci-affected] tier=$tier base=$base_oid merge-base=$merge_base head=$(git rev-parse HEAD); paths=$paths" >&2
fi
if [ -n "$batch" ]; then
    [ -f "$batch" ] && [ -r "$batch" ] || { rm -rf -- "$work"; fail "unreadable query file: $batch"; }
else
    [ -r "$paths" ] && { [ -f "$paths" ] || [ -p "$paths" ]; } || {
        rm -rf -- "$work"
        fail "unreadable path inventory: $paths"
    }
fi

# Directory-based selector over a query stream: each record begins with
# "@@<TAB>HOST<TAB>TIER<TAB>OUT" followed by newline-delimited repo-relative paths.
match_queries() {
    awk -F '\t' -v cache="$work" -v caller="$CALLER_DIR" '
        BEGIN {
            ALWAYS_GATES = "bootstrap-compiler,bootstrap-fixpoint,shared-view-count-ratchet,stage2-repository-doctests,typelisp-source-formatting,typelisp-source-lint"
            PUBLIC_TOOLS = "stage2-public-tool-cli-transcripts-1,stage2-public-tool-cli-transcripts-2,stage2-public-tool-cli-transcripts-3,stage2-public-tool-cli-transcripts-4,stage2-public-tool-corpora"
            SRC_GATES = \
                "arch-ratchet,coff-object-dump-oracle,embedded-stdlib-build-payload,embedded-stdlib-tlci-image," \
                "ffi-header-c-consumer,generated-vector-sweep,ir-observability-golden,linux-compiler-scaling-budgets," \
                "linux-instruction-count-baseline,package-native-tlci-dependency-macros,stage2-archive-cancellation," \
                "stage2-backend-mir-regression,stage2-backend-must-use,stage2-backend-source-import-context," \
                "stage2-backend-target-assembly-parity,stage2-build-package-must-use,stage2-cli-build-run-smoke," \
                "stage2-cli-host-action-smoke,stage2-codegen-target-parity,stage2-coff-import-lib-oracle," \
                "stage2-coff-literal-sections,stage2-coff-relocation-overflow-verifier,stage2-compile-profile-verifier," \
                "stage2-cross-static-link,stage2-deterministic-assembly,stage2-dwarf-parameters,stage2-elf-dso-select," \
                "stage2-elf-dynamic-image-oracle,stage2-elf-dynamic-plan-oracle,stage2-elf-partial-link," \
                "stage2-ffi-return-provenance,stage2-inline-typelisp-tests,stage2-ir-exec,stage2-linker-benchmark-smoke," \
                "stage2-linux-stack-protection,stage2-lsp-must-use,stage2-macro-scalar-routes," \
                "stage2-must-use-metadata-and-abi-codegen,stage2-native-integration-corpus," \
                "stage2-native-integration-corpus-opt-levels,stage2-native-link-generated-programs," \
                "stage2-opt1-opt2-build-invariance,stage2-opt2-built-cli-compile-cross-fixpoint-regression," \
                "stage2-optimize-regalloc-must-use,stage2-owned-archive-oracles,stage2-ownership-model," \
                "stage2-regalloc-backend-asm-shape-gates,stage2-rooted-linux-filesystem-boundary,stage2-safety-corpus," \
                "stage2-selfhost-compile-manifest,stage2-sframe-merge-oracle,stage2-spmd-simd-comparison," \
                "stage2-spmd-simd-shapes-1,stage2-spmd-simd-shapes-2,stage2-ssh-ipc-git-must-use," \
                "stage2-static-elf-link,stage2-static-pe-link,stage2-stdlib-modules-and-fixtures," \
                "stage2-windows-coff-batch-plan,tlci-mutation-bootstrap-fixpoint,win64-seh-unwind-verifier," \
                "windows-native-link-build-run," PUBLIC_TOOLS ",@cmd_toolchain"
            STDLIB_GATES = \
                "embedded-stdlib-build-payload,embedded-stdlib-tlci-image,no-libc-dependency-guard," \
                "stage2-backend-mir-regression,stage2-codegen-target-parity,stage2-compile-profile-verifier," \
                "stage2-crypto-aes-fixed-work-asm-shape-gate,stage2-crypto-aes256-ctr-asm-shape-gate," \
                "stage2-crypto-gcm-fixed-work-asm-shape-gate,stage2-crypto-gcm-native-report," \
                "stage2-crypto-secret-wipe-fixed-work-asm-shape-gate,stage2-crypto-stack-residue," \
                "stage2-deterministic-assembly,stage2-docs-pages-build-path,stage2-examples,stage2-format-conformance," \
                "stage2-idna-runtime,stage2-idna-unicode12-data,stage2-inline-typelisp-tests," \
                "stage2-known-hosts-hmac-sha1-asm-shape-gate,stage2-linux-process-failure-boundary," \
                "stage2-native-integration-corpus,stage2-native-integration-corpus-opt-levels," \
                "stage2-native-link-generated-programs,stage2-opt1-opt2-build-invariance," \
                "stage2-prelude-macro-mutation-guard,stage2-process-capture-prefix,stage2-process-containment," \
                "stage2-regalloc-backend-asm-shape-gates,stage2-rooted-linux-filesystem-boundary,stage2-safety-corpus," \
                "stage2-sde-fallback-spmd-simd,stage2-sde-fallback-spmd-simd-shapes-1,stage2-sde-fallback-spmd-simd-shapes-2," \
                "stage2-spmd-simd-comparison,stage2-spmd-simd-shapes-1,stage2-spmd-simd-shapes-2," \
                "stage2-ssh-ipc-git-must-use,stage2-stdlib-documentation,stage2-stdlib-modules-and-fixtures," \
                "stage2-stdlib-origin,stage2-stdlib-selfhost-verifier,stage2-windows-coff-batch-plan," \
                "tlci-mutation-bootstrap-fixpoint,tlci-native-route-sustained-stress,windows-resolver-pe," PUBLIC_TOOLS
            BENCH_GATES = \
                "ffi-header-c-consumer,linux-heavy-instruction-count-baseline,linux-instruction-count-baseline," \
                "stage2-benchmark-comparison-correctness,stage2-ir-exec,stage2-native-integration-corpus," \
                "stage2-native-integration-corpus-opt-levels,stage2-optimization-corpus-correctness," \
                "stage2-optimization-corpus-opt2-runtime-correctness,stage2-regalloc-backend-asm-shape-gates," \
                "stage2-sde-fallback-spmd-simd,stage2-sde-fallback-spmd-simd-shapes-1,stage2-sde-fallback-spmd-simd-shapes-2," \
                "stage2-spmd-simd-comparison,stage2-spmd-simd-shapes-1,stage2-spmd-simd-shapes-2"
            PERF_BENCH_GATES = \
                "linux-instruction-count-baseline,linux-heavy-instruction-count-baseline," \
                "stage2-benchmark-comparison-correctness,stage2-optimization-corpus-opt2-runtime-correctness"
            INTEGRATION_GATES = \
                "stage2-native-integration-corpus,stage2-native-integration-corpus-opt-levels,stage2-safety-corpus," \
                "stage2-codegen-target-parity,stage2-linux-shared-object-code-model,stage2-opt1-opt2-build-invariance," \
                "no-libc-dependency-guard,stage2-native-link-generated-programs"
            CODEGEN_GATES = \
                "@cmd_codegen,stage2-backend-mir-regression,stage2-cross-mode-semantic-abi-differential," \
                "stage2-native-integration-corpus,stage2-native-integration-corpus-opt-levels," \
                "stage2-native-link-generated-programs,stage2-stdlib-modules-and-fixtures"
            CLI_GATES = \
                "@cmd_cli," PUBLIC_TOOLS ",package-dependency-tlci-frontend-surfaces,stage2-cli-build-run-smoke," \
                "stage2-cli-host-action-smoke,stage2-codegen-target-parity,stage2-format-conformance"
            SPMD_GATES = \
                "@cmd_spmd," PUBLIC_TOOLS ",generated-vector-sweep,generated-vector-sweep-gangs," \
                "stage2-cross-mode-semantic-abi-differential,package-native-tlci-dependency-macros," \
                "stage2-codegen-target-parity"

            load_gate_metadata(cache "/gates-full.tsv")
        }
        function load_gate_metadata(file,   line, f, id, cmd, nc, cls, i) {
            while ((getline line < file) > 0) {
                sub(/\r$/, "", line)
                split(line, f, "\t")
                id = f[1]
                cmd = f[9]
                if (f[12] != "-") {
                    nc = split(f[12], cls, ",")
                    for (i = 1; i <= nc; i++)
                        class_gates[cls[i]] = (class_gates[cls[i]] == "" ? id : class_gates[cls[i]] "," id)
                }
                if (index(cmd, "tests/cli/") > 0)
                    dyn_groups["@cmd_cli"] = (dyn_groups["@cmd_cli"] == "" ? id : dyn_groups["@cmd_cli"] "," id)
                if (index(cmd, "tests/codegen/") > 0)
                    dyn_groups["@cmd_codegen"] = (dyn_groups["@cmd_codegen"] == "" ? id : dyn_groups["@cmd_codegen"] "," id)
                if (index(cmd, "tests/spmd/") > 0 || id ~ /^stage2-(spmd|sde-fallback)-/)
                    dyn_groups["@cmd_spmd"] = (dyn_groups["@cmd_spmd"] == "" ? id : dyn_groups["@cmd_spmd"] "," id)
                if (index(cmd, "tests/toolchain/") > 0)
                    dyn_groups["@cmd_toolchain"] = (dyn_groups["@cmd_toolchain"] == "" ? id : dyn_groups["@cmd_toolchain"] "," id)
            }
            close(file)
        }
        function load_inventory(host, file,   line, fields, lines) {
            if (host in loaded_inventory) return
            loaded_inventory[host] = 1
            lines = 0
            while ((getline line < file) > 0) {
                split(line, fields, "\t")
                if (++lines > 1) id[host, ++id_count[host]] = fields[1]
            }
            close(file)
        }
        function add_list(csv,   n, list, i, tok) {
            if (csv == "" || csv == "-") return
            if (csv == "*") { full = 1; return }
            n = split(csv, list, ",")
            for (i = 1; i <= n; i++) {
                tok = list[i]
                if (tok == "" || tok == "-") continue
                if (tok == "*") { full = 1; return }
                if (tok in dyn_groups) add_list(dyn_groups[tok])
                else if (substr(tok, 1, 1) == "@") add_list(class_gates[substr(tok, 2)])
                else requested[tok] = 1
            }
        }
        function select_rule(req, adv) {
            add_list(req)
            if (record_tier == "advisory") add_list(adv)
        }
        function select_path(p) {
            if (p == "README.md") {
                select_rule("stage2-docs-pages-build-path,stage2-repository-doctests", "@docs")
                return
            }
            if (p ~ /^docs\//) {
                select_rule("stage2-docs-pages-build-path,stage2-repository-doctests,stage2-codegen-target-parity,stage2-public-tool-cli-transcripts-4", "@docs")
                return
            }
            if (p == "SPEC.md") {
                select_rule("stage2-docs-pages-build-path," PUBLIC_TOOLS, "@docs,@corpus")
                return
            }
            if (p == ".gitattributes") {
                return
            }
            if (p ~ /^examples\//) {
                select_rule("stage2-examples,stage2-idna-runtime," PUBLIC_TOOLS, "@corpus")
                return
            }
            if (p ~ /^benchmarks\//) {
                select_rule(BENCH_GATES, "@corpus")
                return
            }
            if (p ~ /^perf\/benchmarks\//) {
                select_rule(PERF_BENCH_GATES, "@corpus")
                return
            }
            if (p == "perf/compiler-scaling-budgets.tsv") {
                select_rule("linux-compiler-scaling-budgets", "@corpus")
                return
            }
            if (p ~ /^stdlib\//) {
                select_rule(STDLIB_GATES, "@stdlib")
                return
            }
            if (p ~ /^src\//) {
                select_rule(SRC_GATES, "@compiler")
                return
            }
            if (p ~ /^tests\/safety\//) {
                select_rule("stage2-safety-corpus,stage2-codegen-target-parity", "@corpus")
                return
            }
            if (p ~ /^tests\/integration\/fs_rooted_linux_/) {
                select_rule(INTEGRATION_GATES ",stage2-rooted-linux-filesystem-boundary", "@corpus")
                return
            }
            if (p ~ /^tests\/integration\/process_runtime_linux_/) {
                select_rule(INTEGRATION_GATES ",stage2-linux-process-failure-boundary,stage2-process-capture-prefix,stage2-process-containment", "@corpus")
                return
            }
            if (p ~ /^tests\/integration\/(compiler_arena_debug|global_aggregate_storage_)/) {
                select_rule(INTEGRATION_GATES ",compiler-arena-debug-native-matrix", "@corpus")
                return
            }
            if (p ~ /^tests\/integration\/spmd_/) {
                select_rule(INTEGRATION_GATES ",stage2-spmd-simd-comparison,stage2-sde-fallback-spmd-simd,stage2-spmd-simd-shapes-1,stage2-spmd-simd-shapes-2,stage2-sde-fallback-spmd-simd-shapes-1,stage2-sde-fallback-spmd-simd-shapes-2", "@corpus")
                return
            }
            if (p ~ /^tests\/integration\/ffi_header_/) {
                select_rule(INTEGRATION_GATES ",ffi-header-c-consumer", "@corpus")
                return
            }
            if (p ~ /^tests\/integration\/linker_pe\//) {
                select_rule(INTEGRATION_GATES ",coff-object-dump-oracle", "@corpus")
                return
            }
            if (p ~ /^tests\/integration\//) {
                select_rule(INTEGRATION_GATES, "@corpus")
                return
            }
            if (p ~ /^tests\/codegen\//) {
                select_rule(CODEGEN_GATES, "@corpus")
                return
            }
            if (p ~ /^tests\/cli\//) {
                select_rule(CLI_GATES, "@corpus")
                return
            }
            if (p ~ /^tests\/spmd\//) {
                select_rule(SPMD_GATES, "@corpus")
                return
            }
            if (p ~ /^tests\/cross-mode\//) {
                select_rule("stage2-cross-mode-semantic-abi-differential,stage2-sde-fallback-cross-mode-differential", "@corpus")
                return
            }
            if (p ~ /^tests\/toolchain\//) {
                select_rule("@cmd_toolchain,stage2-inline-typelisp-tests", "@corpus")
                return
            }
            if (p ~ /^tests\/apps\//) {
                select_rule("stage2-app-workflow-corpus,stage2-codegen-target-parity," PUBLIC_TOOLS, "@corpus")
                return
            }
            if (p ~ /^tests\/no-libc\//) {
                select_rule("no-libc-dependency-guard,stage2-codegen-target-parity", "@corpus")
                return
            }
            if (p ~ /^tests\/shared-object\//) {
                select_rule("stage2-linux-shared-object-code-model,stage2-codegen-target-parity", "@corpus")
                return
            }
            if (p ~ /^tests\/tlci\//) {
                select_rule("tlci-format-corpus,package-native-tlci-dependency-macros,stage2-must-use-metadata-and-abi-codegen,stage2-codegen-target-parity", "@corpus")
                return
            }
            if (p ~ /^tests\/inline\//) {
                select_rule("stage2-inline-typelisp-tests,stage2-idna-runtime,stage2-codegen-target-parity", "@corpus")
                return
            }
            if (p == "tests/inline-aggregate-scaling.fixtures.cases") {
                select_rule("stage2-inline-aggregate-scaling", "@corpus")
                return
            }
            if (p ~ /^tests\/addr-taken-matrix\//) {
                select_rule("stage2-addr-taken-matrix,stage2-native-integration-corpus,stage2-native-integration-corpus-opt-levels", "@corpus")
                return
            }
            if (p ~ /^tests\/(diagnostics|format_conformance)\//) {
                select_rule("stage2-format-conformance", "@corpus")
                return
            }
            if (p ~ /^tests\/format_golden\//) {
                select_rule("stage2-codegen-target-parity," PUBLIC_TOOLS, "@corpus")
                return
            }
            if (p ~ /^tests\/golden\//) {
                select_rule("ir-observability-golden,stage2-arena-sanitizer-selfhost,stage2-codegen-target-parity", "@corpus")
                return
            }
            if (p ~ /^tests\/public-tools\//) {
                select_rule("stage2-codegen-target-parity,stage2-regalloc-backend-asm-shape-gates," PUBLIC_TOOLS, "@corpus")
                return
            }
            if (p ~ /^tools\/backend-source-import-oracle\//) { select_rule("stage2-backend-source-import-context", "@compiler"); return }
            if (p ~ /^tools\/build-stdlib-sysroot\//) { select_rule("stage2-selfhost-compile-manifest,stage2-codegen-target-parity", "@compiler"); return }
            if (p ~ /^tools\/ci-gate-runner\//) { select_rule("stage2-spmd-simd-comparison,stage2-sde-fallback-spmd-simd,stage2-safety-corpus", "@corpus"); return }
            if (p ~ /^tools\/coff-import-lib\//) { select_rule("stage2-coff-import-lib-oracle", "@corpus"); return }
            if (p ~ /^tools\/crypto-gcm-bench\//) { select_rule("stage2-crypto-gcm-native-report", "@corpus"); return }
            if (p ~ /^tools\/crypto-gcm-kat\//) { select_rule("stage2-inline-typelisp-tests", "@corpus"); return }
            if (p ~ /^tools\/diff-fuzzer\//) { select_rule("generated-vector-sweep,generated-vector-sweep-gangs", "@corpus"); return }
            if (p ~ /^tools\/doc-site\//) { select_rule("stage2-docs-pages-build-path", "@docs"); return }
            if (p ~ /^tools\/dwarf-inventory\//) { select_rule("stage2-dwarf-parameters", "@compiler"); return }
            if (p ~ /^tools\/elf-static-oracle\//) { select_rule("stage2-static-elf-link,stage2-elf-partial-link,stage2-elf-dynamic-plan-oracle,stage2-elf-dynamic-image-oracle", "@corpus"); return }
            if (p ~ /^tools\/embedded-stdlib-payload\//) { select_rule("embedded-stdlib-build-payload", "@compiler"); return }
            if (p ~ /^tools\/embedded-stdlib-tlci\//) { select_rule("bootstrap-compiler,tlci-mutation-bootstrap-fixpoint,embedded-stdlib-tlci-bounded-resource-report,embedded-stdlib-tlci-image,stage2-compile-profile-verifier,stage2-must-use-metadata-and-abi-codegen", "@compiler"); return }
            if (p ~ /^tools\/format-conformance\//) { select_rule("stage2-format-conformance", "@corpus"); return }
            if (p ~ /^tools\/git-checkout-alloc-probe\//) { select_rule("stage2-selfhost-compile-manifest", "@compiler"); return }
            if (p ~ /^tools\/linker-bench\//) { select_rule("stage2-linker-benchmark-smoke,stage2-static-elf-link,stage2-elf-partial-link", "@corpus"); return }
            if (p ~ /^tools\/linux-stack-protection\//) { select_rule("stage2-linux-stack-protection", "@compiler"); return }
            if (p ~ /^tools\/pe-static-oracle\//) { select_rule("stage2-static-pe-link,coff-object-dump-oracle", "@corpus"); return }
            if (p ~ /^tools\/soundness-fuzz\//) { select_rule("soundness-fuzz-smoke", "@corpus"); return }

            # scripts/, .github/, tests/fixtures/, tools/codegen-cases-runner/,
            # and any unknown path fail safe to the full host gate table.
            if (p !~ /^(scripts|\.github|tests\/fixtures|tools\/codegen-cases-runner)\//)
                print "[ci-affected] unmapped path; selecting full table: " p > "/dev/stderr"
            full = 1
        }
        function record(   i, csv) {
            for (i = 1; i <= id_count[record_host]; i++)
                if (full || (id[record_host, i] in requested)) csv = csv id[record_host, i] ","
            if (csv == "") {
                print "[ci-affected] map selected no gates for this host" > "/dev/stderr"
                exit 2
            }
            sub(/,$/, "", csv)
            print record_host "\t" record_out "\t" csv
            in_record = 0
        }
        $1 == "@@" {
            if (in_record) record()
            record_host = $2
            record_tier = $3
            record_out = $4
            if (record_out != "-" && record_out !~ /^\// && record_out !~ /^[A-Za-z]:[\/\\]/)
                record_out = caller "/" record_out
            load_inventory(record_host, cache "/inventory." record_host)
            split("", requested)
            full = (record_tier == "all" ? 1 : 0)
            add_list(ALWAYS_GATES)
            in_record = 1
            next
        }
        in_record {
            line = $0
            sub(/\r$/, "", line)
            if (line == "" || full) next
            select_path(line)
            next
        }
        END { if (in_record) record() }
    '
}

# Close each distinct host selection over its needs using ci-verify.sh's
# topologically ordered host inventory.
resolve_plans() {
    cut -f 1,3 "$1" | LC_ALL=C sort -u > "$work/keys"
    awk -F '\t' -v cache="$work" '
        function load(host,   file, line, fields, row) {
            file = cache "/inventory." host
            getline line < file
            while ((getline line < file) > 0) {
                split(line, fields, FS)
                id[host, ++row] = fields[1]
                if (fields[4] != "-") needs[host, row] = fields[4]
            }
            close(file)
            rows[host] = row
        }
        {
            host = $1
            if (!(host in rows)) load(host)
            count = split($2, requested, ",")
            for (i = 1; i <= count; i++) selected[requested[i]] = NR
            for (row = rows[host]; row >= 1; row--) {
                if (selected[id[host, row]] != NR || !((host, row) in needs)) continue
                count = split(needs[host, row], required, ",")
                for (i = 1; i <= count; i++) selected[required[i]] = NR
            }
            csv = ""
            for (row = 1; row <= rows[host]; row++) {
                gate = id[host, row]
                if (selected[gate] == NR) csv = (csv == "" ? gate : csv "," gate)
            }
            if (csv == "") {
                print "[ci-affected] missing plan for: " host > "/dev/stderr"
                exit 1
            }
            print host "\t" $2 "\t" csv
        }
    ' "$work/keys" > "$2"
}

emit_plans() {
    awk -F '\t' '
        FILENAME == ARGV[1] { plan[$1 SUBSEP $2] = $3; next }
        {
            reference = $1 SUBSEP $3
            if (!(reference in plan)) {
                print "[ci-affected] missing plan for: " $1 > "/dev/stderr"
                failed = 1
                next
            }
            count = split(plan[reference], selected, ",")
            for (i = 1; i <= count; i++) {
                if ($2 == "-") print selected[i]
                else print selected[i] > $2
            }
            if ($2 != "-") close($2)
        }
        END { exit failed }
    ' "$1" "$2"
}

if [ -n "$batch" ]; then
    : > "$work/hosts.raw"
    : > "$work/tiers.raw"
    : > "$work/directories.raw"
    awk -F '\t' -v cache="$work" -v caller="$CALLER_DIR" '
        $1 != "@@" { next }
        NF != 4 || $4 == "-" {
            print "[ci-affected] malformed batch record: " $0 > "/dev/stderr"
            bad = 1
            next
        }
        {
            print $2 > (cache "/hosts.raw")
            print $3 > (cache "/tiers.raw")
            directory = ""
            out = ($4 !~ /^\// && $4 !~ /^[A-Za-z]:[\/\\]/) ? caller "/" $4 : $4
            count = split(out, parts, "/")
            for (i = 1; i < count; i++) directory = directory (i > 1 ? "/" : "") parts[i]
            print (directory == "" ? "." : directory) > (cache "/directories.raw")
        }
        END { if (bad) exit 2 }
    ' "$batch"
    LC_ALL=C sort -u "$work/hosts.raw" > "$work/hosts"
    LC_ALL=C sort -u "$work/tiers.raw" > "$work/tiers"
    LC_ALL=C sort -u "$work/directories.raw" > "$work/directories"
    [ -s "$work/hosts" ] || fail "no batch records: $batch"
    while IFS= read -r each; do
        [ -d "$each" ] || fail "missing batch output directory: $each"
    done < "$work/directories"
    while IFS= read -r each; do
        case "$each" in linux | windows) ;; *) fail "unsupported host: $each" ;; esac
        inventory "$each" "$work/inventory.$each"
    done < "$work/hosts"
    while IFS= read -r each; do
        case "$each" in required | advisory | all) ;; *) fail "unknown tier: $each" ;; esac
    done < "$work/tiers"
    match_queries < "$batch" > "$work/jobs"
    resolve_plans "$work/jobs" "$work/plans"
    emit_plans "$work/plans" "$work/jobs"
else
    inventory "$host" "$work/inventory.$host"
    { printf '@@\t%s\t%s\t-\n' "$host" "$tier"; cat "$paths"; } > "$work/query"
    match_queries < "$work/query" > "$work/jobs"
    resolve_plans "$work/jobs" "$work/plans"
    selected=$(emit_plans "$work/plans" "$work/jobs")
    if [ "$run" = 1 ]; then
        largest=$(printf '%s\n' "$selected" | awk -F '\t' '
            NR == FNR { if (FNR > 1) memory[$1] = $5; next }
            ($0 in memory) && memory[$0] + 0 > largest { largest = memory[$0] + 0 }
            END { print largest + 0 }' "$work/inventory.$host" -)
        if [ -n "$memory_mib" ]; then
            [ "$memory_mib" -ge "$largest" ] || fail "--memory-mib $memory_mib is below the largest selected gate reservation ($largest MiB)"
        elif [ "$jobs" -gt 1 ]; then
            available_kib=$(awk '$1 == "MemAvailable:" { print $2 }' /proc/meminfo 2>/dev/null || :)
            case "$available_kib" in '' | *[!0-9]*) available_kib=0 ;; esac
            memory_mib=$((available_kib / 2048))
            [ "$memory_mib" -le 16384 ] || memory_mib=16384
            if [ "$memory_mib" -lt "$largest" ]; then
                echo "[ci-affected] half of MemAvailable ($memory_mib MiB) is below the largest selected gate reservation ($largest MiB); running one gate at a time" >&2
                jobs=1
            fi
        fi
        per_gate=$((cpus / jobs))
        if [ "$per_gate" -lt 3 ]; then
            [ "$per_gate" -ge 1 ] || per_gate=1
            for worker_name in $WORKER_NAMES; do
                eval "worker_set=\${$worker_name+set}"
                [ "$worker_set" = set ] || { eval "$worker_name=$per_gate"; export "$worker_name"; }
            done
        fi
        set --
        if [ "$jobs" -gt 1 ]; then
            set -- --jobs "$jobs" --memory-mib "$memory_mib"
            echo "[ci-affected] up to $jobs gates at once within $memory_mib MiB of reservations" >&2
        fi
    fi
    printf '%s\n' "$selected"
    if [ "$run" = 1 ]; then
        if [ "${GITHUB_ACTIONS:-}" = true ]; then
            cache=0
            scope=0
            echo '[ci-affected] GITHUB_ACTIONS=true: no local bootstrap cache or changed-file scope' >&2
        fi
        unset TYPELISP_CI_LOCAL_CACHE TYPELISP_CI_LOCAL_SCOPE_PATHS TYPELISP_INTEGRATION_LOCAL_CHANGED_FILES
        csv=$(printf '%s\n' "$selected" | paste -sd ',' -)
        if [ "$cache" = 1 ]; then
            TYPELISP_CI_LOCAL_CACHE="$ROOT/target/ci-affected-cache"
            export TYPELISP_CI_LOCAL_CACHE
            seed=$(. "$ROOT/scripts/lib-stage0.sh" && stage0_compiler_path "$ROOT")
            if [ -z "${TYPELISP_BIN:-}" ] && [ -x "$seed" ]; then
                cache_entry="$TYPELISP_CI_LOCAL_CACHE/$(ci_local_cache_key "$ROOT" "$seed")"
                if ci_local_cache_valid "$cache_entry" &&
                    { ! ci_local_cache_needs_provenance "$csv" ||
                        ci_local_cache_matches_provenance "$cache_entry" "$ROOT"; }; then
                    TYPELISP_BIN=$seed
                    export TYPELISP_BIN
                    echo "[ci-affected] local bootstrap cache hit for $seed; skipping the stage0 fetch" >&2
                fi
            fi
        fi
        if [ "$scope" = 1 ]; then
            TYPELISP_CI_LOCAL_SCOPE_PATHS=$paths
            export TYPELISP_CI_LOCAL_SCOPE_PATHS
            if integration_changed=$(ci_local_scope_paths); then
                TYPELISP_INTEGRATION_LOCAL_CHANGED_FILES=$integration_changed
                export TYPELISP_INTEGRATION_LOCAL_CHANGED_FILES
            fi
        fi

        snapshot_tmp_entries() {
            _tmp_dir=$1
            _tmp_out=$2
            : > "$_tmp_out"
            [ -d "$_tmp_dir" ] || return 0
            _tmp_uid=
            if [ "$host" = linux ]; then
                _tmp_uid=$(id -u 2>/dev/null || :)
                case "$_tmp_uid" in '' | *[!0-9]*) _tmp_uid= ;; esac
            fi
            if [ -n "$_tmp_uid" ]; then
                find -H -- "$_tmp_dir" -mindepth 1 -maxdepth 1 -user "$_tmp_uid" -print 2>/dev/null
            else
                find -H -- "$_tmp_dir" -mindepth 1 -maxdepth 1 -print 2>/dev/null
            fi | LC_ALL=C sort -u > "$_tmp_out" || :
        }

        tmp_root=${TMPDIR:-/tmp}
        tmp_before="$work/tmp-before.txt"
        tmp_after="$work/tmp-after.txt"
        tmp_leftovers="$work/tmp-leftovers.txt"
        snapshot_tmp_entries "$tmp_root" "$tmp_before"

        all_ids=$(sed '1d' "$work/inventory.$host" | cut -f 1)
        rc=0
        if [ "$selected" = "$all_ids" ]; then
            echo '[ci-affected] running the full host table through ci-verify.sh' >&2
            "$ROOT/scripts/ci-verify.sh" "$@" || rc=$?
        else
            echo '[ci-affected] running a partial local preflight; full hosted CI remains required' >&2
            "$ROOT/scripts/ci-verify.sh" --gates "$csv" "$@" || rc=$?
        fi
        snapshot_tmp_entries "$tmp_root" "$tmp_after"
        if [ -s "$tmp_after" ]; then
            LC_ALL=C comm -13 "$tmp_before" "$tmp_after" > "$tmp_leftovers" || :
            if [ -s "$tmp_leftovers" ]; then
                echo "[ci-affected] leftover temp entries in $tmp_root:" >&2
                sed 's/^/  /' "$tmp_leftovers" >&2
            fi
        fi
        [ -n "$base" ] || rm -rf -- "$work"
        exit "$rc"
    fi
fi
[ -n "$base" ] || rm -rf -- "$work"
