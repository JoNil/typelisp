#!/usr/bin/env sh
set -eu

# run-diff-fuzzer.sh - thin POSIX driver for the self-hosted TypeLisp
# differential fuzzer (tools/diff-fuzzer/main.tl).

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
SCRIPT_PATH="$ROOT/scripts/$(basename -- "$0")"
# shellcheck source=scripts/lib-linux-entry.sh
. "$ROOT/scripts/lib-linux-entry.sh"
. "$ROOT/scripts/lib-gate.sh"
. "$ROOT/scripts/lib-simd-execution.sh"

# Seeds divisible by this must compile to the same output without --verify-ir.
# It is coprime to the generator's cycles of 4, 9 and 14, so no kind is missed.
UNFLAGGED_SHARE=5

usage() {
    cat >&2 <<'EOF'
usage: scripts/run-diff-fuzzer.sh [options]

Options:
  --seeds N           Number of seeds to run (default: 500)
  --seed-start N      Starting seed integer (default: 1)
  --compiler PATH     Path to typelisp compiler (default: TYPELISP_BIN, else
                      target/stage0/typelisp, for vector target/bootstrap-fixpoint/stage3)
  --jobs N            Parallel worker count (default: auto)
  --verify-ir         Enable --verify-ir checks (default)
  --no-verify-ir      Disable --verify-ir checks
  --out-dir DIR       Disposable output directory (default: target/exp/diff-fuzzer)
  --campaign NAME     classic|valid|fill|select|neg|all|vector
                      (default: all)
  --target TARGET     vector: linux-x86_64 or windows-x86_64 (default: the host's)
  --runner COMMAND    vector: runs programs of another target, e.g. wine. Without
                      it they are only compiled
  --levels "LIST"     vector: optimization levels (default: "0 1 2 s")
  --write-expected    vector: regenerate tools/diff-fuzzer/vector.d for both targets,
                      only the families of --seeds and --seed-start if given
  -h, --help          Show this help
EOF
}

detect_jobs() {
    cpus=$(nproc 2>/dev/null || getconf _NPROCESSORS_ONLN 2>/dev/null || echo 4)
    if [ "$cpus" -gt 32 ]; then
        echo 32
    elif [ "$cpus" -lt 1 ]; then
        echo 1
    else
        echo "$cpus"
    fi
}

host_has_avx2() {
    if [ -r /proc/cpuinfo ] && grep -qm1 -w avx2 /proc/cpuinfo 2>/dev/null; then
        return 0
    fi
    return 1
}

run_with_timeout() {
    if command -v timeout >/dev/null 2>&1; then
        timeout "${RUN_SECONDS:-15}s" "$@"
    else
        "$@"
    fi
}

# Assemble and link one `compile --verify-ir` artifact the way
# scripts/lib-native-link.sh links a Linux program: resolve the entry symbol
# and, when the assembly references prebuilt stdlib symbols, link the sysroot
# archive (libstdlib-s.a at -Os, libstdlib.a otherwise) next to the compiler.
# Without the archive every seed fails on the undefined stdlib symbols the
# runtime shims no longer emit.
assemble_and_link_verify_asm() {
    _alv_asm=$1
    _alv_obj=$2
    _alv_bin=$3
    _alv_err=$4
    _alv_opt=${5:-}
    _alv_entry=$(linux_entry_symbol_for_asm "$_alv_asm") || return $?
    _alv_archive=$(linux_stdlib_archive_for_asm "$_alv_asm" "$COMPILER" "$_alv_opt") || return $?
    as "$_alv_asm" -o "$_alv_obj" 2>"$_alv_err" || return $?
    if [ -n "$_alv_archive" ]; then
        ld -static -e "$_alv_entry" -z noexecstack --gc-sections -z start-stop-gc "$_alv_obj" \
            --start-group "$_alv_archive" --end-group -o "$_alv_bin" \
            2>>"$_alv_err" || return $?
    else
        ld -static -e "$_alv_entry" "$_alv_obj" -o "$_alv_bin" \
            2>>"$_alv_err" || return $?
    fi
}

# ---- vector campaign ---------------------------------------------------------
# One unit is a program (seed), a backend mode and a target. The checked-in list
# tools/diff-fuzzer/vector.d/<family>.tsv has the rows `item modes targets levels
# reason` of everything that does not reach typed MIR as vector code:
#   precheck:* or lower:*  the reason in TYPELISP_MIR_ROUTE_REPORT
#   no-vector-ir           compiled, but without the item's vector operations. A call
#                          is a private SPMD call, or gangs with the helper's code
#   E0711 or backend       the mode rejects the item, levels is `-`
# The item is `NAME/helper` for the private SPMD helpers of kernel NAME.
VECTOR_LIST="$ROOT/tools/diff-fuzzer/vector.d"
VECTOR_FAMILIES=13

# vector_cells FAMILY...: the listed rows as one `item mode target level reason` each.
vector_cells() {
    for _vc_family in "$@"; do
        [ -f "$VECTOR_LIST/$_vc_family.tsv" ] || continue
        awk -F '\t' '/^#/ || NF == 0 { next }
            NF != 5 { print "malformed row: " $0 > "/dev/stderr"; exit 1 }
            {
                sub(/\r$/, "")
                m = split($2, mode, ","); t = split($3, target, ","); l = split($4, level, ",")
                for (i = 1; i <= m; i++) for (j = 1; j <= t; j++) for (k = 1; k <= l; k++)
                    print $1 "\t" mode[i] "\t" target[j] "\t" level[k] "\t" $5
            }' "$VECTOR_LIST/$_vc_family.tsv" || return 1
    done
}

# vector_compact: the inverse of vector_cells, for the cells on stdin.
vector_compact() {
    LC_ALL=C sort -u | awk -F '\t' -v OFS='\t' '
        function add(list, x) { return list == "" ? x : list "," x }
        { key = $1 OFS $5; if (!(key in seen)) { seen[key] = 1; keys[++n] = key }
          cell[key, $2, $3, $4] = 1 }
        END {
            nm = split("scalar sse2 avx2 avx512", mode, " ")
            nt = split("linux windows", target, " ")
            nl = split("- 0 1 2 s", level, " ")
            for (i = 1; i <= n; i++) {
                split(keys[i], part, OFS); delete modes; count = 0
                for (m = 1; m <= nm; m++) {
                    delete targets; kinds = 0
                    for (t = 1; t <= nt; t++) {
                        levels = ""
                        for (l = 1; l <= nl; l++)
                            if ((keys[i], mode[m], target[t], level[l]) in cell) levels = add(levels, level[l])
                        if (levels == "") continue
                        if (!(levels in targets)) order[++kinds] = levels
                        targets[levels] = add(targets[levels], target[t])
                    }
                    for (k = 1; k <= kinds; k++) {
                        shape = targets[order[k]] OFS order[k]
                        if (!(shape in modes)) shapes[++count] = shape
                        modes[shape] = add(modes[shape], mode[m])
                    }
                }
                for (k = 1; k <= count; k++) print part[1], modes[shapes[k]], shapes[k], part[2]
            }
        }' | LC_ALL=C sort
}

# vector_same_list ACTUAL_CELLS EXPECTED_CELLS: 1 and a report unless both hold the same rows.
vector_same_list() {
    LC_ALL=C sort -u "$1" > "$1.sorted"
    LC_ALL=C sort -u "$2" > "$2.sorted"
    cmp -s "$1.sorted" "$2.sorted" && return 0
    LC_ALL=C comm -23 "$1.sorted" "$2.sorted" | sed 's/^/not listed: /'
    LC_ALL=C comm -13 "$1.sorted" "$2.sorted" | sed 's/^/listed, but did not happen: /'
    return 1
}

vector_path() {
    if command -v cygpath >/dev/null 2>&1; then cygpath -am "$1"; else printf '%s\n' "$1"; fi
}

# vector_compile SOURCE LEVEL OUTPUT
#   One compiler run writes the program, the route report to VECTOR_REPORT and
#   the IR, verified, to VECTOR_IR. An empty name is not written. All of them
#   are names in WORK, which the compiler sees as HOST_WORK.
vector_compile() {
    _vk_source=$1
    _vk_level=$2
    _vk_output=$3
    set -- "$HOST_WORK/$_vk_source" --target "$VECTOR_TARGET" --backend-mode "$MODE" \
        --opt-level "$_vk_level" --stdlib-root "$STDLIB_ROOT" -o "$HOST_WORK/$_vk_output"
    if [ "$VECTOR_RUN" -eq 1 ]; then
        set -- build "$@"
    else
        set -- compile "$@" --cfg closed-executable-image ${VECTOR_IR:+--verify-ir}
    fi
    TYPELISP_MIR_ROUTE_REPORT=${VECTOR_REPORT:+$HOST_WORK/$VECTOR_REPORT} \
        TYPELISP_IR_REPORT=${VECTOR_IR:+$HOST_WORK/$VECTOR_IR} "$COMPILER" "$@"
}

# vector_reject LEVEL SOURCE: sets VECTOR_CODE to how the compiler rejects it, or to nothing.
vector_reject() {
    VECTOR_CODE=
    _vj_rc=0
    vector_compile "$2" "$1" one/out > "$WORK/one.log" 2>&1 || _vj_rc=$?
    [ "$_vj_rc" -ne 0 ] || return 0
    [ "$_vj_rc" -eq 1 ] || { VECTOR_CODE=crash-$_vj_rc; return 0; }
    VECTOR_CODE=backend
    while read -r _vj_line; do
        case $_vj_line in
            "error["E[0-9]*"]"*) VECTOR_CODE=${_vj_line#error?}; VECTOR_CODE=${VECTOR_CODE%%]*}; return 0 ;;
        esac
    done < "$WORK/one.log"
}

# vector_rejects LEVEL FILE: `item reason` for each item of FILE that does not
# compile, found by halving a program that does not.
vector_rejects() {
    cp "$2" "$WORK/part.0"
    _vp_top=0
    while [ "$_vp_top" -ge 0 ]; do
        _vp_count=$(wc -l < "$WORK/part.$_vp_top" | tr -d ' ')
        VECTOR_CODE=
        if [ "$_vp_count" -ne 0 ]; then
            "$VECTOR_GEN" --vector "$PROGRAM" "$WORK/one/part" none "$MODE" " $(tr '\n' ' ' < "$WORK/part.$_vp_top")" > /dev/null
            vector_reject "$1" one/part.tl
        fi
        if [ -z "$VECTOR_CODE" ]; then
            _vp_top=$((_vp_top - 1))
        elif [ "$_vp_count" -eq 1 ]; then
            printf '%s\t%s\n' "$(cat "$WORK/part.$_vp_top")" "$VECTOR_CODE"
            _vp_top=$((_vp_top - 1))
        else
            head -n $((_vp_count / 2)) "$WORK/part.$_vp_top" > "$WORK/part.$((_vp_top + 1))"
            sed "1,$((_vp_count / 2))d" "$WORK/part.$_vp_top" > "$WORK/half"
            mv "$WORK/half" "$WORK/part.$_vp_top"
            _vp_top=$((_vp_top + 1))
        fi
    done
}

# The rows of one compiled cell, and an error for an item missing from the
# report or the IR. Reads the items, the route report and the IR dump.
VECTOR_CELL_AWK='
    function type_bytes(type) { return type == "bool" ? 1 : substr(type, 2) / 8 }
    BEGIN { FS = "\t" }
    { sub(/\r$/, "") }
    FILENAME == ARGV[1] { id[++n] = $1; bytes[$1] = $2; witness[$1] = $3; next }
    FILENAME == ARGV[2] {
        if ($1 != "fn" || $2 == "symbol") next
        name = index($2, prefix) == 1 ? substr($2, length(prefix) + 1) : ""; sub(/__.*/, "", name)
        # The private helper of a call in the kernel, or in such a helper: the
        # name of the kernel, then ordinals.
        at = index($2, "__tl_lambda_" substr(prefix, 5))
        if (at) {
            name = substr($2, at + length(prefix) + 8); sub(/__.*/, "", name); sub(/(_[0-9]+)+$/, "", name)
            if (name in bytes) {
                helper[name] = 1
                if ($3 == "fallback") print name "/helper", mode, target, level, $4
                next
            }
        }
        if (!(name in bytes)) {
            if ($3 != "mir") { print "no kernel, but " $3 ": " $2 > "/dev/stderr"; bad = 1 }
            next
        }
        routed[name] = 1
        if ($3 == "fallback") print name, mode, target, level, $4
        else if ($3 != "mir") { print "unknown route " $3 " of " name > "/dev/stderr"; bad = 1 }
        next
    }
    /^function @/ {
        name = $0; sub(/\(.*/, "", name); sub(/.*::/, "", name); sub(/__.*/, "", name)
        name = substr(name, 1, 2) == "v_" ? substr(name, 3) : ""
        if (name in bytes) dumped[name] = 1; else name = ""
        next
    }
    /^}/ { name = ""; next }
    # Gangs have no calls, so these took in the helper.
    name != "" && /^foreach_gang_ready[.0-9]*:/ { gang[name] = 1; next }
    name != "" && match($0, /spmd_call .* lanes [0-9]+ mask /) {
        sub(/.* lanes /, ""); sub(/ .*/, "")
        found[name, "spmd_call", $0] = 1
        next
    }
    name != "" && match($0, / = lane_id [0-9]+ : [a-z0-9]+$/) {
        split(substr($0, RSTART), shape, " ")
        found[name, "lane_id:" shape[5], shape[3]] = 1
        next
    }
    name != "" && match($0, / lanes [0-9]+( : [a-z0-9]+)?$/) {
        split(substr($0, RSTART + 7), shape, " ")
        op = $0; sub(/^ */, "", op); sub(/^%[0-9]+ = /, "", op); sub(/ .*/, "", op)
        found[name, op (shape[3] == "" ? "" : ":" shape[3]), shape[1]] = 1
    }
    END {
        width = mode == "sse2" ? 16 : mode == "avx2" ? 32 : 64
        for (i = 1; i <= n; i++) {
            if (!(id[i] in routed)) { print "no route for " id[i] > "/dev/stderr"; bad = 1 }
            if (ARGC < 4) continue
            if (!(id[i] in dumped)) { print "no IR for " id[i] > "/dev/stderr"; bad = 1; continue }
            count = split(witness[id[i]], ops, ","); missing = 0
            for (k = 1; k <= count; k++) {
                # An operation without a lane type has as many lanes as the item.
                if (ops[k] == "spmd_call" && id[i] in gang) continue
                size = split(ops[k], typed, ":") == 2 ? type_bytes(typed[2]) : bytes[id[i]]
                if (!((id[i], ops[k], width / size) in found)) missing = 1
            }
            if (!missing && ops[1] == "spmd_call" && !(id[i] in gang) && !(id[i] in helper)) {
                print "no route for the helper of " id[i] > "/dev/stderr"; bad = 1
            }
            if (missing) print id[i], mode, target, level, "no-vector-ir"
        }
        exit bad
    }'

vector_worker() {
    _vw_start=$(date +%s)
    PROGRAM=${SEED%%.*}
    MODE=$CODES
    VECTOR_TARGET=$EXPECT
    _vw_target=${VECTOR_TARGET%%-*}
    VECTOR_GEN=$SRC
    VECTOR_REPORT=
    VECTOR_IR=
    VECTOR_RUN=1
    # SDE is slower than any native run.
    RUN_SECONDS=60
    _vw_exe=
    case $_vw_target in windows) _vw_exe=.exe ;; esac
    simd_execution_mode "$MODE" || VECTOR_RUN=0
    # SDE runs only this host's programs.
    if [ "$VECTOR_TARGET" != "$VECTOR_HOST" ] && { [ -z "$VECTOR_RUNNER" ] || [ "$SIMDEX_MODE" = sde ]; }; then
        VECTOR_RUN=0
    fi
    CELLS="$OUT_DIR/cells/$SEED"
    UNFLAGGED_REPRO=
    mkdir -p "$WORK/all" "$WORK/one" "$WORK/tmp" "$OUT_DIR/cells"
    # Builds keep their objects here, not in a /tmp that other jobs can fill.
    TMPDIR=$(CDPATH= cd -- "$WORK/tmp" && pwd)
    export TMPDIR
    : > "$CELLS"
    HOST_WORK=$(vector_path "$WORK")
    SRC="$WORK/all/seed_$PROGRAM.tl"
    "$VECTOR_GEN" --vector "$PROGRAM" "$WORK/all/seed_$PROGRAM" none "$MODE" > /dev/null
    cp "$WORK/all/seed_$PROGRAM.items" "$WORK/items"

    # Rejected items stay out of the program. A listed one is compiled alone.
    : > "$WORK/rejected"
    if [ "$MODE" != scalar ]; then
        vector_cells "${KIND#vector.}" > "$WORK/listed" || save_failure vector-list "$KIND"
        awk -F '\t' -v m="$MODE" -v t="$_vw_target" '$2 == m && $3 == t && $4 == "-" { print $1 }' \
            "$WORK/listed" > "$WORK/candidates"
        [ ! -s "$WORK/candidates" ] ||
            "$VECTOR_GEN" --vector-each "$PROGRAM" "$WORK/one/" none "$MODE" " $(tr '\n' ' ' < "$WORK/candidates")" > /dev/null
        while read -r _vw_id; do
            # An item that no longer exists has no program, so its row is stale.
            VECTOR_CODE=
            [ ! -f "$WORK/one/$_vw_id.tl" ] || vector_reject 0 "one/$_vw_id.tl" < /dev/null
            printf '%s\t%s\n' "$_vw_id" "$VECTOR_CODE"
        done < "$WORK/candidates" > "$WORK/rejected"
        if [ "$VECTOR_WRITE" -eq 1 ]; then
            # Whatever else does not compile is new.
            awk -F '\t' 'FILENAME == ARGV[1] { known[$1] = 1; next } !($1 in known) { print $1 }' \
                "$WORK/candidates" "$WORK/items" > "$WORK/all.ids"
            vector_rejects 0 "$WORK/all.ids" >> "$WORK/rejected"
        fi
    fi
    ! grep "$(printf '\t')crash-" "$WORK/rejected" > "$WORK/crash" ||
        save_failure compiler-crash "$(head -n 1 "$WORK/crash" | tr '\t' ,)"
    awk -F '\t' -v OFS='\t' -v mode="$MODE" -v target="$_vw_target" \
        '$2 != "" { print $1, mode, target, "-", $2 }' "$WORK/rejected" >> "$CELLS"
    # A listed item that compiles after all belongs in the program.
    awk -F '\t' 'FILENAME == ARGV[1] { if ($2 != "") out[$1] = 1; next } !($1 in out) { print $1 }' \
        "$WORK/rejected" "$WORK/items" > "$WORK/chosen"
    if [ -s "$WORK/rejected" ] || [ "$VECTOR_MUTATION" != none ]; then
        "$VECTOR_GEN" --vector "$PROGRAM" "$WORK/all/seed_$PROGRAM" "$VECTOR_MUTATION" "$MODE" \
            " $(tr '\n' ' ' < "$WORK/chosen")" > /dev/null
    fi

    for _vw_level in $VECTOR_LEVELS; do
        _vw_at="$WORK/$_vw_level"
        _vw_rc=0
        [ "$VECTOR_CONTROL" = no-report ] || VECTOR_REPORT=$_vw_level.report
        # Lowering vectorizes, so the form is the same at every level: -O0 shows
        # it, and -O2 that the optimizer kept it.
        _vw_ir=
        # Scalar mode has no vector form to look for.
        case $MODE:$_vw_level in
            scalar:* | *:1 | *:s) ;;
            *) _vw_ir="$_vw_at.ir"; VECTOR_IR=$_vw_level.ir ;;
        esac
        vector_compile "all/seed_$PROGRAM.tl" "$_vw_level" "$_vw_level$_vw_exe" > "$_vw_at.err" 2>&1 || _vw_rc=$?
        VECTOR_REPORT=
        VECTOR_IR=
        if [ "$_vw_rc" -ne 0 ]; then
            ! grep -q 'IR verification failed: ' "$_vw_at.err" || save_failure verify-ir-fail "O$_vw_level"
            # One item stops the whole program: name every item that does.
            vector_rejects "$_vw_level" "$WORK/chosen" > "$WORK/culprits"
            save_failure vector-compile "O$_vw_level,rc=$_vw_rc,$(tr '\t\n' ': ' < "$WORK/culprits")"
        fi
        [ -s "$_vw_at.report" ] || save_failure vector-no-report "O$_vw_level"
        if [ "$VECTOR_CONTROL" = fallback ]; then
            awk -F '\t' -v OFS='\t' '$2 ~ /_v_/ { $3 = "fallback"; $4 = "control" } { print }' "$_vw_at.report" > "$_vw_at.edited"
            mv "$_vw_at.edited" "$_vw_at.report"
        fi
        awk -v OFS='\t' -v mode="$MODE" -v target="$_vw_target" -v level="$_vw_level" \
            -v prefix="_tl_seed_${PROGRAM}_v_" "$VECTOR_CELL_AWK" \
            "$WORK/all/seed_$PROGRAM.items" "$_vw_at.report" ${_vw_ir:+"$_vw_ir"} \
            >> "$CELLS" 2> "$_vw_at.err" ||
            save_failure vector-lost-item "O$_vw_level,$(head -n 3 "$_vw_at.err" | tr '\n' ',')"
        if [ "$VECTOR_RUN" -eq 1 ]; then
            _vw_rc=0
            if [ "$VECTOR_TARGET" = "$VECTOR_HOST" ]; then
                run_with_timeout_simd "$_vw_at$_vw_exe" > "$_vw_at.out" 2> "$_vw_at.err" || _vw_rc=$?
            else
                run_with_timeout "$VECTOR_RUNNER" "$_vw_at$_vw_exe" > "$_vw_at.out" 2> "$_vw_at.err" || _vw_rc=$?
            fi
            [ "$_vw_rc" -eq 0 ] || save_failure runtime-crash "O$_vw_level,rc=$_vw_rc"
            cmp -s "$_vw_at.out" "$WORK/all/seed_$PROGRAM.expect" ||
                save_failure vector-wrong-result "O$_vw_level,$(grep -v '^ok ' "$_vw_at.out" | head -n 1)"
        fi
    done
    _vw_ran=compiled
    [ "$VECTOR_RUN" -eq 0 ] || _vw_ran=$SIMDEX_MODE
    printf '%s\t%s\t%s\t%s\tpass\t%s\titems=%s\t%s\n' "$SEED" "$KIND" "$HAS_ARENA" "$HAS_SPMD" "$_vw_ran" \
        "$(wc -l < "$WORK/items" | tr -d ' ')" "$(($(date +%s) - _vw_start))" > "$RES"
    rm -rf "$WORK"
    exit 0
}

# Runs PROGRAM as the last simd_execution_mode decided.
run_with_timeout_simd() {
    if [ "$SIMDEX_MODE" = sde ]; then
        run_with_timeout "$SIMDEX_SDE_BIN" -spr -- "$1"
    else
        run_with_timeout "$1"
    fi
}

# Internal per-seed worker invoked via xargs -P.
if [ "${1:-}" = "--_worker" ]; then
    shift
    COMPILER=$1
    STDLIB_ROOT=$2
    OUT_DIR=$3
    VERIFY_IR=$4
    HAS_AVX2=$5
    SEED=$6
    KIND=$7
    HAS_ARENA=$8
    HAS_SPMD=$9
    EXPECT=${10}
    CODES=${11}
    SRC=${12}

    WORK="$OUT_DIR/work/seed_$SEED"
    RES="$OUT_DIR/results/seed_$SEED.tsv"
    FAIL_DIR="$OUT_DIR/failures/seed_$SEED"
    mkdir -p "$WORK"

    save_failure() {
        reason=$1
        detail=$2
        mkdir -p "$FAIL_DIR"
        cp "$SRC" "$FAIL_DIR/seed_$SEED.tl"
        for f in "$WORK"/*.out "$WORK"/*.err; do
            [ -f "$f" ] && cp "$f" "$FAIL_DIR/"
        done
        if [ -f "${SRC%.tl}.ctl.tl" ]; then
            cp "${SRC%.tl}.ctl.tl" "$FAIL_DIR/seed_$SEED.ctl.tl"
        fi
        printf 'seed=%s kind=%s arena=%s spmd=%s expect=%s reason=%s detail=%s\n' \
            "$SEED" "$KIND" "$HAS_ARENA" "$HAS_SPMD" "$EXPECT" "$reason" "$detail" > "$FAIL_DIR/failure.txt"
        printf '%s\t%s\t%s\t%s\tfail\t%s\t%s\n' \
            "$SEED" "$KIND" "$HAS_ARENA" "$HAS_SPMD" "$reason" "$detail" > "$RES"
        rm -rf "$WORK"
        exit 0
    }

    case $KIND in vector.*) vector_worker ;; esac

    # Compare $WORK/NAME.s ($1) if the seed is in the unflagged share.
    require_unflagged_same() {
        [ $((SEED % UNFLAGGED_SHARE)) -eq 0 ] || return 0
        _rus_name=$1
        shift
        unflagged_same "$WORK/$_rus_name.s" "$COMPILER" compile "$SRC" "$@" \
            --stdlib-root "$STDLIB_ROOT" > "$WORK/$_rus_name.unflagged.err" 2>&1 && return 0
        cat "$WORK/$_rus_name.unflagged.err" >&2
        save_failure "verify-ir-changes-output" "$_rus_name,$UNFLAGGED_REPRO"
    }
    UNFLAGGED_REPRO="scripts/run-diff-fuzzer.sh --compiler $COMPILER --seeds 1 --seed-start $SEED --campaign $CAMPAIGN"
    # 1. Check vs build(opt0) agreement.
    check_rc=0
    "$COMPILER" check "$SRC" --stdlib-root "$STDLIB_ROOT" \
        >"$WORK/check.out" 2>"$WORK/check.err" || check_rc=$?

    build0_rc=0
    "$COMPILER" build "$SRC" --opt-level 0 --backend-mode scalar \
        --stdlib-root "$STDLIB_ROOT" -o "$WORK/bin0" \
        >"$WORK/build0.out" 2>"$WORK/build0.err" || build0_rc=$?

    if [ "$check_rc" -ge 128 ] || [ "$build0_rc" -ge 128 ] || \
       [ "$check_rc" -eq 124 ] || [ "$build0_rc" -eq 124 ]; then
        save_failure "compiler-crash" "check=$check_rc,build0=$build0_rc"
    fi
    # Negative (mutant) seeds: the injected violation must be rejected by
    # `check` and `build` alike with exit 1 and one of the ownership/region
    # diagnostic codes the manifest records for its violation kind, and the
    # same program without the violation (the control) must be accepted.
    if [ "$EXPECT" = "reject" ]; then
        if [ "$check_rc" -eq 0 ]; then
            save_failure "accepted-mutant" "check=0,build0=$build0_rc"
        fi
        if [ "$check_rc" -ne "$build0_rc" ]; then
            save_failure "check-build-mismatch" "check=$check_rc,build0=$build0_rc"
        fi
        if [ "$check_rc" -ne 1 ]; then
            save_failure "reject-exit-code" "check=$check_rc"
        fi
        if ! grep -Eq "error\[($(printf '%s' "$CODES" | tr ',' '|'))\]" "$WORK/check.err"; then
            save_failure "reject-wrong-code" "expected=$CODES"
        fi
        if [ "$VERIFY_IR" -eq 1 ] && [ $((SEED % UNFLAGGED_SHARE)) -eq 0 ] &&
            ! flagged_reject_same "$build0_rc" "$WORK/build0.err" "$COMPILER" compile "$SRC" \
                --opt-level 0 --backend-mode scalar --stdlib-root "$STDLIB_ROOT" >&2; then
            save_failure "verify-ir-changes-rejection" "$UNFLAGGED_REPRO"
        fi
        ctl_rc=0
        "$COMPILER" check "${SRC%.tl}.ctl.tl" --stdlib-root "$STDLIB_ROOT" \
            >"$WORK/control.out" 2>"$WORK/control.err" || ctl_rc=$?
        if [ "$ctl_rc" -ge 124 ]; then
            save_failure "compiler-crash" "control=$ctl_rc"
        fi
        if [ "$ctl_rc" -ne 0 ]; then
            save_failure "control-invalid" "check=$check_rc,control=$ctl_rc"
        fi
        printf '%s\t%s\t%s\t%s\trejected\trejected\tcheck=%s,control=%s\n' \
            "$SEED" "$KIND" "$HAS_ARENA" "$HAS_SPMD" "$check_rc" "$ctl_rc" > "$RES"
        rm -rf "$WORK"
        exit 0
    fi

    if [ "$check_rc" -ne 0 ] && [ "$build0_rc" -eq 0 ]; then
        save_failure "check-build-mismatch" "check=$check_rc,build0=0"
    fi
    if [ "$check_rc" -eq 0 ] && [ "$build0_rc" -ne 0 ]; then
        save_failure "check-build-mismatch" "check=0,build0=$build0_rc"
    fi
    if [ "$check_rc" -ne 0 ] && [ "$build0_rc" -ne 0 ]; then
        printf '%s\t%s\t%s\t%s\tinvalid\tcheck-reject\tcheck=%s\n' \
            "$SEED" "$KIND" "$HAS_ARENA" "$HAS_SPMD" "$check_rc" > "$RES"
        rm -rf "$WORK"
        exit 0
    fi

    # 2. Build opt1, opt2 and opts (fusing --verify-ir compile + native link when enabled).
    if [ "$VERIFY_IR" -eq 1 ]; then
        v0_rc=0
        "$COMPILER" compile "$SRC" --verify-ir --opt-level 0 \
            --backend-mode scalar --stdlib-root "$STDLIB_ROOT" \
            -o "$WORK/v0.s" >"$WORK/v0.out" 2>"$WORK/v0.err" || v0_rc=$?
        if [ "$v0_rc" -ne 0 ]; then
            save_failure "verify-ir-opt0-fail" "rc=$v0_rc"
        fi
        require_unflagged_same v0 --opt-level 0 --backend-mode scalar

        for opt in 1 2 s; do
            vrc=0
            "$COMPILER" compile "$SRC" --verify-ir --opt-level "$opt" \
                --backend-mode scalar --stdlib-root "$STDLIB_ROOT" \
                -o "$WORK/v${opt}.s" >"$WORK/v${opt}.out" 2>"$WORK/v${opt}.err" || vrc=$?
            if [ "$vrc" -ne 0 ]; then
                save_failure "verify-ir-opt${opt}-fail" "rc=$vrc"
            fi
            require_unflagged_same "v$opt" --opt-level "$opt" --backend-mode scalar
            lrc=0
            assemble_and_link_verify_asm "$WORK/v${opt}.s" "$WORK/v${opt}.o" \
                "$WORK/bin${opt}" "$WORK/link${opt}.err" "$opt" || lrc=$?
            if [ "$lrc" -ne 0 ]; then
                save_failure "build-opt${opt}-fail" "link-rc=$lrc"
            fi
        done
    else
        for opt in 1 2 s; do
            brc=0
            "$COMPILER" build "$SRC" --opt-level "$opt" --backend-mode scalar \
                --stdlib-root "$STDLIB_ROOT" -o "$WORK/bin${opt}" \
                >"$WORK/build${opt}.out" 2>"$WORK/build${opt}.err" || brc=$?
            if [ "$brc" -ne 0 ]; then
                save_failure "build-opt${opt}-fail" "rc=$brc"
            fi
        done
    fi

    # An exact zero fill of a fresh vector keeps its loop at opt0 only.
    if [ "$KIND" = fill.hit ] && [ "$VERIFY_IR" -eq 1 ]; then
        for opt in 0 1; do
            loops=$(awk '/^_tl_.*_fill:$/ { on = 1 }
                on && /while_header/ { loop = 1 }
                /[.]size _tl_.*_fill,/ { on = 0; seen = 1 }
                END { print seen + 0, loop + 0 }' "$WORK/v$opt.s")
            if [ "$loops" != "1 $((1 - opt))" ]; then
                save_failure "zero-fill-not-rewritten" "opt$opt=$loops"
            fi
        done
    fi

    # 3. Run opt0, opt1, opt2, opts and verify no crash + exact exit/stdout
    # parity. Trap seeds must trap (exit >= 128) with the runtime's trap line
    # on stderr and the same status, stdout and trap message at every level.
    rc0=0
    run_with_timeout "$WORK/bin0" >"$WORK/run0.out" 2>"$WORK/run0.err" || rc0=$?
    rc1=0
    run_with_timeout "$WORK/bin1" >"$WORK/run1.out" 2>"$WORK/run1.err" || rc1=$?
    rc2=0
    run_with_timeout "$WORK/bin2" >"$WORK/run2.out" 2>"$WORK/run2.err" || rc2=$?
    rcs=0
    run_with_timeout "$WORK/bins" >"$WORK/runs.out" 2>"$WORK/runs.err" || rcs=$?
    rcs_all="rc0=$rc0,rc1=$rc1,rc2=$rc2,rcs=$rcs"

    if [ "$rc0" -eq 124 ] || [ "$rc1" -eq 124 ] || [ "$rc2" -eq 124 ] || [ "$rcs" -eq 124 ]; then
        save_failure "runtime-timeout" "$rcs_all"
    fi

    if [ "$EXPECT" = "trap" ]; then
        if [ "$rc0" -lt 128 ] || [ "$rc1" -lt 128 ] || [ "$rc2" -lt 128 ] || [ "$rcs" -lt 128 ]; then
            save_failure "trap-missing" "$rcs_all"
        fi
        # Any `tl: ` trap line; slice-view range traps print no
        # file:line:col yet (#10935), so the location is not required.
        if ! grep -q '^tl: ' "$WORK/run0.err"; then
            save_failure "trap-no-message" "$rcs_all"
        fi
        for opt in 1 2 s; do
            if ! cmp -s "$WORK/run0.err" "$WORK/run${opt}.err"; then
                save_failure "trap-message-mismatch" "opt0-vs-opt${opt}"
            fi
        done
    elif [ "$rc0" -ge 128 ] || [ "$rc1" -ge 128 ] || [ "$rc2" -ge 128 ] || [ "$rcs" -ge 128 ]; then
        if [ "$HAS_ARENA" -eq 1 ]; then
            save_failure "arena-poison-crash" "$rcs_all"
        fi
        save_failure "runtime-crash" "$rcs_all"
    fi

    for opt in 0 1 2 s; do
        if ! grep -q '^out=' "$WORK/run${opt}.out"; then
            save_failure "missing-output" "$rcs_all"
        fi
    done
    if grep -q '^leak=' "$WORK/run0.out"; then
        save_failure "alloc-leak" "$rcs_all"
    fi

    if [ "$rc0" -ne "$rc1" ] || [ "$rc0" -ne "$rc2" ] || [ "$rc0" -ne "$rcs" ] || \
       ! cmp -s "$WORK/run0.out" "$WORK/run1.out" || \
       ! cmp -s "$WORK/run0.out" "$WORK/run2.out" || \
       ! cmp -s "$WORK/run0.out" "$WORK/runs.out"; then
        save_failure "opt-parity-mismatch" "$rcs_all"
    fi

    # 4. SPMD scalar vs avx2 parity (on SPMD seeds when host has AVX2).
    if [ "$HAS_SPMD" -eq 1 ] && [ "$HAS_AVX2" -eq 1 ]; then
        if [ "$VERIFY_IR" -eq 1 ]; then
            v_avx_rc=0
            "$COMPILER" compile "$SRC" --verify-ir --opt-level 2 \
                --backend-mode avx2 --stdlib-root "$STDLIB_ROOT" \
                -o "$WORK/v_avx2.s" >"$WORK/v_avx2.out" 2>"$WORK/v_avx2.err" || v_avx_rc=$?
            if [ "$v_avx_rc" -ne 0 ]; then
                save_failure "verify-ir-avx2-fail" "rc=$v_avx_rc"
            fi
            require_unflagged_same v_avx2 --opt-level 2 --backend-mode avx2
            l_avx_rc=0
            assemble_and_link_verify_asm "$WORK/v_avx2.s" "$WORK/v_avx2.o" \
                "$WORK/bin_avx2" "$WORK/link_avx2.err" || l_avx_rc=$?
            if [ "$l_avx_rc" -ne 0 ]; then
                save_failure "build-avx2-fail" "link-rc=$l_avx_rc"
            fi
        else
            b_avx_rc=0
            "$COMPILER" build "$SRC" --opt-level 2 --backend-mode avx2 \
                --stdlib-root "$STDLIB_ROOT" -o "$WORK/bin_avx2" \
                >"$WORK/build_avx2.out" 2>"$WORK/build_avx2.err" || b_avx_rc=$?
            if [ "$b_avx_rc" -ne 0 ]; then
                save_failure "build-avx2-fail" "rc=$b_avx_rc"
            fi
        fi
        rc_avx=0
        run_with_timeout "$WORK/bin_avx2" >"$WORK/run_avx2.out" 2>"$WORK/run_avx2.err" || rc_avx=$?
        if [ "$rc_avx" -eq 124 ]; then
            save_failure "spmd-avx2-timeout" "rc_avx2=$rc_avx"
        fi
        if [ "$rc_avx" -ge 128 ]; then
            save_failure "spmd-avx2-crash" "rc_avx2=$rc_avx"
        fi
        if ! grep -q '^out=' "$WORK/run_avx2.out"; then
            save_failure "spmd-avx2-missing-output" "rc_avx2=$rc_avx"
        fi
        if [ "$rc_avx" -ne "$rc2" ] || ! cmp -s "$WORK/run2.out" "$WORK/run_avx2.out"; then
            save_failure "spmd-scalar-avx2-mismatch" "scalar=$rc2,avx2=$rc_avx"
        fi
    fi

    printf '%s\t%s\t%s\t%s\tpass\tok\trc=%s\n' \
        "$SEED" "$KIND" "$HAS_ARENA" "$HAS_SPMD" "$rc0" > "$RES"
    rm -rf "$WORK"
    exit 0
fi

SEEDS=
SEED_START=
VECTOR_HOST=
VECTOR_TARGET=
VECTOR_RUNNER=
VECTOR_LEVELS="0 1 2 s"
VECTOR_WRITE=0
COMPILER=${TYPELISP_BIN:-}
JOBS=
VERIFY_IR=1
OUT_DIR="$ROOT/target/exp/diff-fuzzer"
CAMPAIGN=all

while [ "$#" -gt 0 ]; do
    case "$1" in
        --seeds)
            SEEDS=${2:?missing value for --seeds}
            shift 2
            ;;
        --seed-start)
            SEED_START=${2:?missing value for --seed-start}
            shift 2
            ;;
        --compiler)
            COMPILER=${2:?missing value for --compiler}
            shift 2
            ;;
        --jobs)
            JOBS=${2:?missing value for --jobs}
            shift 2
            ;;
        --verify-ir)
            VERIFY_IR=1
            shift
            ;;
        --no-verify-ir)
            VERIFY_IR=0
            shift
            ;;
        --out-dir)
            OUT_DIR=${2:?missing value for --out-dir}
            shift 2
            ;;
        --campaign)
            CAMPAIGN=${2:?missing value for --campaign}
            shift 2
            ;;
        --target)
            VECTOR_TARGET=${2:?missing value for --target}
            shift 2
            ;;
        --runner)
            VECTOR_RUNNER=${2:?missing value for --runner}
            shift 2
            ;;
        --levels)
            VECTOR_LEVELS=${2:?missing value for --levels}
            shift 2
            ;;
        --write-expected)
            VECTOR_WRITE=1
            shift
            ;;
        -h | --help)
            usage
            exit 0
            ;;
        *)
            echo "diff-fuzzer: unknown option: $1" >&2
            usage
            exit 2
            ;;
    esac
done

# The vector campaign's seeds start with one program per form family. Its lists
# describe this checkout's compiler, not the published stage0.
if [ "$CAMPAIGN" = vector ]; then
    : "${COMPILER:=$ROOT/target/bootstrap-fixpoint/stage3}"
    : "${SEED_START:=0}"
    # Without --seeds: every family from --seed-start on.
    : "${SEEDS:=$((SEED_START < VECTOR_FAMILIES ? VECTOR_FAMILIES - SEED_START : 1))}"
else
    : "${COMPILER:=$ROOT/target/stage0/typelisp}"
    : "${SEEDS:=500}" "${SEED_START:=1}"
fi

# TYPELISP_DIFF_FUZZER_WORKERS sets the workers where the command line does not.
: "${JOBS:=${TYPELISP_DIFF_FUZZER_WORKERS:-$(detect_jobs)}}"

case "$SEEDS" in '' | 0 | *[!0-9]*) echo "diff-fuzzer: --seeds must be a positive integer" >&2; exit 2 ;; esac
case "$SEED_START" in '' | *[!0-9]*) echo "diff-fuzzer: --seed-start must be a non-negative integer" >&2; exit 2 ;; esac
case "$JOBS" in '' | 0 | *[!0-9]*) echo "diff-fuzzer: --jobs must be a positive integer" >&2; exit 2 ;; esac
case "$CAMPAIGN" in classic | valid | fill | select | neg | all | vector) ;; *) echo "diff-fuzzer: --campaign must be classic, valid, fill, select, neg, all or vector" >&2; exit 2 ;; esac

case "$COMPILER" in
    /*) ;;
    *) COMPILER="$ROOT/$COMPILER" ;;
esac

if [ ! -x "$COMPILER" ]; then
    echo "diff-fuzzer: compiler not executable: $COMPILER" >&2
    exit 1
fi

HAS_AVX2=0
if host_has_avx2; then
    HAS_AVX2=1
fi

# vector_units DIR SEED... -- MODE...: the units of every VECTOR_TARGETS target.
vector_units() {
    _vu_dir=$1
    shift
    _vu_seeds=
    while [ "$1" != -- ]; do _vu_seeds="$_vu_seeds $1"; shift; done
    shift
    mkdir -p "$_vu_dir/cases" "$_vu_dir/work" "$_vu_dir/results" "$_vu_dir/failures" "$_vu_dir/cells"
    for _vu_target in $VECTOR_TARGETS; do
        for _vu_seed in $_vu_seeds; do
            _vu_label=$("$GEN_BIN" --vector "$_vu_seed" "$_vu_dir/cases/seed_$_vu_seed" none scalar)
            for _vu_mode in "$@"; do
                printf '%s.%s.%s\t%s\t0\t1\t%s\t%s\t%s\n' "$_vu_seed" "$_vu_mode" "${_vu_target%%-*}" \
                    "$_vu_label" "$_vu_target" "$_vu_mode" "$GEN_BIN"
            done
        done
    done > "$_vu_dir/cases/manifest.tsv"
}

vector_prepare() {
    simd_execution_init
    case "$(uname -s)" in
        Linux*) VECTOR_HOST=linux-x86_64 ;;
        *) VECTOR_HOST=windows-x86_64 ;;
    esac
    VECTOR_TARGETS=${VECTOR_TARGET:-$VECTOR_HOST}
    VECTOR_CONTROL=
    VECTOR_MUTATION=none
    if [ "$VECTOR_WRITE" -eq 1 ]; then
        VECTOR_TARGETS="linux-x86_64 windows-x86_64"
        VECTOR_LEVELS="0 1 2 s"
    fi
    export VECTOR_HOST VECTOR_RUNNER VECTOR_LEVELS VECTOR_WRITE VECTOR_CONTROL VECTOR_MUTATION
    export SIMDEX_NATIVE_ISAS SIMDEX_SDE_BIN SIMDEX_POLICY
    # shellcheck disable=SC2046
    vector_units "$OUT_DIR" $(awk -v a="$SEED_START" -v n="$SEEDS" 'BEGIN { for (i = 0; i < n; i++) print a + i }') \
        -- scalar sse2 avx2 avx512
}

# Compare what happened with the list, or write the list, then prove that each
# check can fail.
vector_finish() {
    cat "$OUT_DIR"/cells/* > "$OUT_DIR/actual.cells"
    _vf_families=$(cut -f 2 "$OUT_DIR/cases/manifest.tsv" | sed 's/^vector[.]//' | sort -u)
    if grep -q "$(printf '\tfail\t')" "$OUT_DIR"/results/*; then
        echo "diff-fuzzer: vector list not compared, a unit failed"
        return 1
    fi
    if [ "$VECTOR_WRITE" -eq 1 ]; then
        # shellcheck disable=SC2086
        vector_cells $_vf_families > "$OUT_DIR/previous.cells" 2>/dev/null ||
            echo "diff-fuzzer: the previous lists do not parse, so changed rows are not complete"
        vector_same_list "$OUT_DIR/actual.cells" "$OUT_DIR/previous.cells" > "$OUT_DIR/changed-rows" || :
        mkdir -p "$VECTOR_LIST"
        for _vf_family in $_vf_families; do
            {
                echo "# item modes targets levels reason: see tools/diff-fuzzer/README.md. Regenerate with"
                echo "# scripts/run-diff-fuzzer.sh --campaign vector --write-expected"
                awk -F '\t' -v family="$_vf_family" 'FILENAME == ARGV[1] { if ($2 == "vector." family) units[$1] = 1; next }
                    { unit = FILENAME; sub(/.*\//, "", unit); if (unit in units) print }' \
                    "$OUT_DIR/cases/manifest.tsv" "$OUT_DIR"/cells/* | vector_compact
            } > "$VECTOR_LIST/$_vf_family.tsv"
        done
        echo "diff-fuzzer: wrote $VECTOR_LIST: $(grep -c '^listed' "$OUT_DIR/changed-rows") cells gone," \
            "$(grep -c '^not listed' "$OUT_DIR/changed-rows") new, check each in $OUT_DIR/changed-rows"
    fi
    # shellcheck disable=SC2086
    vector_cells $_vf_families > "$OUT_DIR/listed.cells" || return 1
    awk -F '\t' -v targets=" $VECTOR_TARGETS " -v levels=" - $VECTOR_LEVELS " \
        'index(targets, " " $3 "-") && index(levels, " " $4 " ")' "$OUT_DIR/listed.cells" > "$OUT_DIR/expected.cells"
    vector_same_list "$OUT_DIR/actual.cells" "$OUT_DIR/expected.cells" > "$OUT_DIR/list-difference" || {
        head -n 40 "$OUT_DIR/list-difference"
        echo "diff-fuzzer: FAIL $(wc -l < "$OUT_DIR/list-difference" | tr -d ' ') rows differ from $VECTOR_LIST" \
            "(item, mode, target, level, reason), all in $OUT_DIR/list-difference"
        echo "diff-fuzzer: if your change explains every row, rewrite the lists in the same pull request:"
        echo "  scripts/run-diff-fuzzer.sh --campaign vector --write-expected"
        return 1
    }
    echo "diff-fuzzer: vector cells off typed MIR vector code, all listed=$(wc -l < "$OUT_DIR/actual.cells" | tr -d ' ')"
    [ "$VECTOR_WRITE" -eq 1 ] || vector_controls
}

# vector_control NAME MUTATION MODE WANTED: one unit with a defect has to fail as WANTED.
vector_control() {
    VECTOR_CONTROL=$1
    VECTOR_MUTATION=$2
    _vt_dir="$OUT_DIR/control-$1"
    vector_units "$_vt_dir" 0 -- "$3"
    run_workers "$_vt_dir"
    if [ "$1" = fallback ] && ! grep -q "$(printf '\tfail\t')" "$_vt_dir"/results/*; then
        : > "$_vt_dir/none"
        vector_same_list "$_vt_dir/cells/$(ls "$_vt_dir/cells" | head -n 1)" "$_vt_dir/none" > "$_vt_dir/verdict" ||
            sed -n 's/^not listed: .*\tcontrol$/list-differs/p' "$_vt_dir/verdict" | head -n 1 > "$_vt_dir/reason"
    else
        awk -F '\t' '$5 == "fail" { print $6 }' "$_vt_dir"/results/* > "$_vt_dir/reason"
    fi
    _vt_got=$(cat "$_vt_dir/reason" 2>/dev/null || :)
    if [ "$_vt_got" != "$4" ]; then
        echo "diff-fuzzer: FAIL negative control $1: wanted $4, got '${_vt_got:-pass}'"
        return 1
    fi
    echo "diff-fuzzer: negative control $1 fails with $4"
}

vector_controls() {
    VECTOR_LEVELS=0
    VECTOR_TARGETS=$VECTOR_HOST
    vector_control wrong-value wrong sse2 vector-wrong-result &&
        vector_control removed-kernel drop sse2 vector-lost-item &&
        vector_control no-report none scalar vector-no-report &&
        vector_control fallback none scalar list-differs
}

START_TS=$(date +%s)

rm -rf "$OUT_DIR"
mkdir -p "$OUT_DIR/cases" "$OUT_DIR/work" "$OUT_DIR/results" "$OUT_DIR/failures"

GEN_BIN="$OUT_DIR/diff-fuzzer-gen"
case "$(uname -s)" in MINGW* | MSYS* | CYGWIN*) GEN_BIN=$GEN_BIN.exe ;; esac
"$COMPILER" build "$ROOT/tools/diff-fuzzer/main.tl" \
    --opt-level 1 \
    --stdlib-root "$ROOT/stdlib" \
    -o "$GEN_BIN"

run_workers() {
    xargs -P "$JOBS" -n 7 sh "$SCRIPT_PATH" --_worker \
        "$COMPILER" "$ROOT/stdlib" "$1" "$VERIFY_IR" "$HAS_AVX2" \
        < "$1/cases/manifest.tsv"
}

export CAMPAIGN
if [ "$CAMPAIGN" = vector ]; then
    vector_prepare
else
    "$GEN_BIN" --batch "$SEED_START" "$SEEDS" "$OUT_DIR/cases" "$CAMPAIGN"
fi
run_workers "$OUT_DIR"
VECTOR_FAILED=0
IN_CI=0
case "${CI:-}" in 1 | true) IN_CI=1 ;; esac
[ "$CAMPAIGN" != vector ] || vector_finish || VECTOR_FAILED=1

END_TS=$(date +%s)
ELAPSED=$((END_TS - START_TS))

SUMMARY="$OUT_DIR/summary.tsv"
find "$OUT_DIR/results" -type f -name 'seed_*.tsv' | LC_ALL=C sort | xargs cat > "$SUMMARY"

awk -F '\t' -v elapsed="$ELAPSED" -v verify_ir="$VERIFY_IR" -v has_avx2="$HAS_AVX2" \
    -v compiler="$COMPILER" -v out_dir="$OUT_DIR" -v campaign="$CAMPAIGN" -v share="$UNFLAGGED_SHARE" \
    -v vector_failed="$VECTOR_FAILED" -v host="${VECTOR_HOST%%-*}" \
    -v ci="$IN_CI" '
BEGIN {
    total = 0; pass = 0; invalid = 0; fail = 0;
    mutants = 0; rejected = 0; accepted = 0; mutant_fail = 0;
    arena_total = 0; spmd_total = 0;
}
{
    total++
    status = $5
    reason = $6
    mutant = ($2 ~ /^neg-/)
    if (mutant) mutants++
    if ($3 == "1") arena_total++
    if ($4 == "1") spmd_total++
    if ($2 == "fill.miss") fill_misses++
    if ($2 == "fill.hit" && status == "pass" && verify_ir) fill_hits++
    if ($2 ~ /^vector/) {
        if ($6 == "compiled") {
            split($1, unit, ".")
            if (!((unit[2], unit[3]) in unrun)) unrun_kinds[++unrun_count] = unit[2] SUBSEP unit[3]
            unrun[unit[2], unit[3]]++
        }
        vector[$6]++
        if (!($2 in spent)) families[++family_count] = $2
        spent[$2] += $8
    }
    else if (verify_ir && $1 % share == 0 && (status == "pass" || status == "rejected")) compared++
    if (status == "pass") pass++
    else if (status == "invalid") invalid++
    else if (status == "rejected") rejected++
    else {
        fail++
        if (mutant) mutant_fail++
        if (reason == "accepted-mutant") accepted++
        reasons[reason]++
        if (fail <= 20) {
            fail_samples[fail] = "seed=" $1 " kind=" $2 " reason=" reason " (" $7 ")"
        }
    }
}
END {
    programs = total - mutants
    valid = programs - invalid
    valid_pct = (programs > 0) ? (100.0 * valid / programs) : 0.0
    invalid_pct = (programs > 0) ? (100.0 * invalid / programs) : 0.0
    printf "diff-fuzzer: compiler=%s campaign=%s verify-ir=%d avx2=%d elapsed=%ds\n", compiler, campaign, verify_ir, has_avx2, elapsed
    printf "diff-fuzzer: programs=%d valid=%d (%.2f%%) invalid=%d (%.2f%%) pass=%d fail=%d\n",
        programs, valid, valid_pct, invalid, invalid_pct, pass, fail - mutant_fail
    printf "diff-fuzzer: mutants=%d rejected=%d accepted=%d mutant-fail=%d\n",
        mutants, rejected, accepted, mutant_fail
    printf "diff-fuzzer: arena-seeds=%d spmd-seeds=%d\n", arena_total, spmd_total
    printf "diff-fuzzer: zero-fills rewritten=%d near-misses=%d\n", fill_hits, fill_misses
    printf "diff-fuzzer: seeds with equal output with and without --verify-ir=%d\n", compared
    if (campaign == "vector") {
        printf "diff-fuzzer: vector units native=%d sde=%d compiled-only=%d\n", vector["native"], vector["sde"], vector["compiled"]
        printf "diff-fuzzer: worker seconds"
        for (i = 1; i <= family_count; i++) printf " %s=%d", substr(families[i], 8), spent[families[i]]
        printf "\n"
    }
    if (fail > 0) {
        printf "diff-fuzzer: failure-breakdown:\n"
        for (r in reasons) {
            printf "  - %s: %d\n", r, reasons[r]
        }
        printf "diff-fuzzer: sample-failures (repros in %s/failures/):\n", out_dir
        limit = (fail < 20) ? fail : 20
        for (i = 1; i <= limit; i++) {
            printf "  * %s\n", fail_samples[i]
        }
    }
    if (invalid_pct >= 5.0) {
        printf "diff-fuzzer: FAIL invalid-seed rate %.2f%% >= 5.00%%\n", invalid_pct
        exit 1
    }
    for (i = 1; i <= unrun_count; i++) {
        split(unrun_kinds[i], kind, SUBSEP)
        unrun_total += unrun[unrun_kinds[i]]
        printf "diff-fuzzer: WARNING: %s %s RESULTS NOT CHECKED: %d programs were compiled, NONE RAN (%s)\n",
            kind[2], kind[1], unrun[unrun_kinds[i]], kind[2] == host ? \
            "no native " kind[1] (kind[1] == "avx512" ? " and no TYPELISP_SDE_BIN, see scripts/fetch-sde.sh" : "") : "see --runner"
    }
    if (unrun_count && ci) {
        printf "diff-fuzzer: FAIL CI has to run every program\n"
        exit 1
    }
    if (fail > 0 || vector_failed) {
        exit 1
    }
    if (unrun_count) {
        printf "diff-fuzzer: INCOMPLETE: the results above that were not checked\n"
        note = ENVIRON["TYPELISP_GATE_INCOMPLETE_FILE"]
        if (note != "") printf "%d programs were compiled, but not run\n", unrun_total > note
    }
}
' "$SUMMARY"
