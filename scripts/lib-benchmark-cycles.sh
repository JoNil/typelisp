#!/usr/bin/env sh

# Shared opt-in hardware counter measurement for the two Cachegrind harnesses.
# Native samples run the same executables and check against Cachegrind outputs.

BENCH_CYCLES_EVENTS='cycles:u,instructions:u,branches:u,branch-misses:u,L1-dcache-load-misses:u,L1-icache-load-misses:u'
BENCH_CYCLES_PIN_CPU=${BENCH_CYCLES_PIN_CPU:-}
BENCH_CYCLES_TASKSET=${BENCH_CYCLES_TASKSET:-}

# Opt-in compiler cache-miss measurement. The counters are user-space events for
# the compiler process and any compiler worker threads it starts. LLC events are
# probed separately: they are never inferred from cache-misses:u.
BENCH_COMPILER_CACHE_EVENTS='cache-misses:u,cache-references:u,L1-dcache-load-misses:u,L1-icache-load-misses:u,instructions:u,cycles:u'
BENCH_COMPILER_CACHE_AVAILABLE=0
BENCH_COMPILER_CACHE_GROUPS=
BENCH_COMPILER_CACHE_LLC_LOADS=unknown
BENCH_COMPILER_CACHE_LLC_MISSES=unknown
BENCH_COMPILER_CACHE_WORKDIR=
BENCH_COMPILER_CACHE_PIN_CPU=
BENCH_COMPILER_CACHE_PERF=
BENCH_COMPILER_CACHE_TIME_BIN=
BENCH_COMPILER_CACHE_RSS_METHOD=
BENCH_COMPILER_CACHE_SEQ=0
BENCH_COMPILER_CACHE_CLEAN_PATH=

# bench_cycles_parse EXPECTED_CSV STAT_FILE...
#   Validate one or more `perf stat --no-big-num -x ';'` files against
#   EXPECTED_CSV. Requires 100% scheduled coverage (zero multiplexing), exact
#   single occurrence per event, > 0 for cycles:u/instructions:u, and >= 0 for
#   branch/miss counts. Prints counts tab-separated in EXPECTED_CSV order.
bench_cycles_parse() {
    _bcp_expected=$1
    shift
    [ "$#" -gt 0 ] || return 1
    LC_ALL=C awk -F ';' -v expected="$_bcp_expected" '
        BEGIN {
            n = split(expected, order, ",")
            if (n == 0) exit 1
            for (i = 1; i <= n; i++) {
                if (order[i] == "" || (order[i] in want)) exit 1
                want[order[i]] = 1
            }
            positive["cycles:u"] = 1
            positive["instructions:u"] = 1
        }
        /^#/ || /^[[:space:]]*$/ { next }
        {
            ev = $3
            if (!(ev in want) || ++seen[ev] != 1) {
                invalid = 1
                next
            }
            if ($1 !~ /^[0-9]+$/) {
                invalid = 1
                next
            }
            if ((ev in positive) && ($1 + 0 <= 0)) {
                invalid = 1
                next
            }
            if ($5 !~ /^[0-9]+([.][0-9]+)?$/ || $5 + 0 != 100) {
                invalid = 1
                next
            }
            val[ev] = $1
        }
        END {
            if (invalid) exit 1
            for (i = 1; i <= n; i++) {
                if (seen[order[i]] != 1) exit 1
            }
            for (i = 1; i <= n; i++) {
                printf "%s%s", (i == 1 ? "" : "\t"), val[order[i]]
            }
            printf "\n"
        }
    ' "$@"
}

bench_cycles_resolve_taskset() {
    if [ -n "${BENCH_CYCLES_TASKSET:-}" ]; then
        [ -x "$BENCH_CYCLES_TASKSET" ] || fail "CPU pinning taskset is not executable: $BENCH_CYCLES_TASKSET"
        return 0
    fi
    BENCH_CYCLES_TASKSET=$(command -v taskset 2>/dev/null || true)
    [ -n "$BENCH_CYCLES_TASKSET" ] || fail "--cpu pinning requires taskset"
}

bench_cycles_validate_cpu() {
    _bcvc_cpu=$1
    case "$_bcvc_cpu" in
        '' | *[!0-9]*) fail "--cpu requires a non-negative integer: $_bcvc_cpu" ;;
    esac
    bench_cycles_resolve_taskset
    "$BENCH_CYCLES_TASKSET" -c "$_bcvc_cpu" true >/dev/null 2>&1 ||
        fail "logical CPU $_bcvc_cpu is unavailable to this process (taskset failed)"
}

bench_cycles_stat() {
    _bcs_file=$1
    _bcs_events=$2
    shift 2
    if [ -n "${BENCH_CYCLES_PIN_CPU:-}" ]; then
        bench_cycles_resolve_taskset
        env -i LC_ALL=C "$BENCH_CYCLES_TASKSET" -c "$BENCH_CYCLES_PIN_CPU" \
            "$BENCH_PERF" stat --no-big-num -x ';' -o "$_bcs_file" -e "$_bcs_events" -- "$@"
    else
        env -i LC_ALL=C "$BENCH_PERF" stat --no-big-num -x ';' -o "$_bcs_file" -e "$_bcs_events" -- "$@"
    fi
}

bench_cycles_probe_plan_events() {
    _bcppe_expected=$1
    _bcppe_prefix=$2
    _bcppe_plan=$3
    shift 3
    _bcppe_rem=$_bcppe_plan
    _bcppe_gi=0
    while [ -n "$_bcppe_rem" ]; do
        case "$_bcppe_rem" in
            *\;*)
                _bcppe_grp=${_bcppe_rem%%\;*}
                _bcppe_rem=${_bcppe_rem#*\;}
                ;;
            *)
                _bcppe_grp=$_bcppe_rem
                _bcppe_rem=
                ;;
        esac
        _bcppe_gi=$((_bcppe_gi + 1))
        _bcppe_stat="$_bcppe_prefix.g$_bcppe_gi.stat"
        _bcppe_err="$_bcppe_prefix.g$_bcppe_gi.stderr"
        rm -f "$_bcppe_stat" "$_bcppe_err"
        if ! bench_cycles_stat "$_bcppe_stat" "$_bcppe_grp" "$@" >/dev/null 2>"$_bcppe_err" ||
           ! bench_cycles_parse "$_bcppe_grp" "$_bcppe_stat" >/dev/null; then
            BENCH_CYCLES_LAST_PROBE="$_bcppe_stat"
            BENCH_CYCLES_LAST_ERR="$_bcppe_err"
            return 1
        fi
    done
    _bcppe_i=1
    set --
    while [ "$_bcppe_i" -le "$_bcppe_gi" ]; do
        set -- "$@" "$_bcppe_prefix.g$_bcppe_i.stat"
        _bcppe_i=$((_bcppe_i + 1))
    done
    bench_cycles_parse "$_bcppe_expected" "$@" >/dev/null
}

bench_cycles_probe_plan() {
    bench_cycles_probe_plan_events "$BENCH_CYCLES_EVENTS" "$@"
}

# Print candidate un-multiplexed split-group plans for an event CSV, one per
# line. The 6-event plans are the historical cycle plans: 6-in-1, 5+1, 3+3,
# 2+2+2 and 1x6, keeping the first two events (cycles/instructions) together
# whenever at least two PMCs are free.
bench_cycles_group_plans() {
    _bcgp_events=$1
    _bcgp_old_ifs=$IFS
    IFS=,
    set -- $_bcgp_events
    IFS=$_bcgp_old_ifs
    _bcgp_n=$#
    [ "$_bcgp_n" -gt 0 ] || return 1
    printf '%s\n' "$_bcgp_events"
    [ "$_bcgp_n" -gt 1 ] || return 0

    _bcgp_i=0
    _bcgp_prefix=
    _bcgp_last=
    for _bcgp_event do
        _bcgp_i=$((_bcgp_i + 1))
        if [ "$_bcgp_i" -eq "$_bcgp_n" ]; then
            _bcgp_last=$_bcgp_event
        else
            _bcgp_prefix=${_bcgp_prefix}${_bcgp_prefix:+,}$_bcgp_event
        fi
    done
    printf '%s;%s\n' "$_bcgp_prefix" "$_bcgp_last"

    if [ "$_bcgp_n" -eq 6 ]; then
        printf '%s,%s,%s;%s,%s,%s\n' "$1" "$2" "$5" "$3" "$4" "$6"
    elif [ "$_bcgp_n" -ge 4 ]; then
        _bcgp_half=$(((_bcgp_n + 1) / 2))
        _bcgp_i=0
        _bcgp_prefix=
        _bcgp_suffix=
        for _bcgp_event do
            _bcgp_i=$((_bcgp_i + 1))
            if [ "$_bcgp_i" -le "$_bcgp_half" ]; then
                _bcgp_prefix=${_bcgp_prefix}${_bcgp_prefix:+,}$_bcgp_event
            else
                _bcgp_suffix=${_bcgp_suffix}${_bcgp_suffix:+,}$_bcgp_event
            fi
        done
        printf '%s;%s\n' "$_bcgp_prefix" "$_bcgp_suffix"
    fi

    if [ "$_bcgp_n" -ge 4 ] && [ $((_bcgp_n % 2)) -eq 0 ]; then
        _bcgp_i=0
        _bcgp_pairs=
        _bcgp_pair=
        for _bcgp_event do
            _bcgp_i=$((_bcgp_i + 1))
            if [ $((_bcgp_i % 2)) -eq 1 ]; then
                _bcgp_pair=$_bcgp_event
            else
                _bcgp_pairs=${_bcgp_pairs}${_bcgp_pairs:+;}$_bcgp_pair,$_bcgp_event
            fi
        done
        printf '%s\n' "$_bcgp_pairs"
    fi

    _bcgp_i=0
    _bcgp_singles=
    for _bcgp_event do
        _bcgp_i=$((_bcgp_i + 1))
        _bcgp_singles=${_bcgp_singles}${_bcgp_singles:+;}$_bcgp_event
    done
    printf '%s\n' "$_bcgp_singles"
}

bench_cycles_select_groups_from_plans() {
    _bcsgp_expected=$1
    _bcsgp_prefix=$2
    _bcsgp_plans=$3
    shift 3
    BENCH_CYCLES_GROUPS=
    BENCH_CYCLES_LAST_PROBE=
    BENCH_CYCLES_LAST_ERR=
    _bcsgp_idx=0
    _bcsgp_old_ifs=$IFS
    IFS='
'
    for _bcsgp_plan in $_bcsgp_plans; do
        IFS=$_bcsgp_old_ifs
        _bcsgp_idx=$((_bcsgp_idx + 1))
        if bench_cycles_probe_plan_events "$_bcsgp_expected" "$_bcsgp_prefix.p$_bcsgp_idx" "$_bcsgp_plan" "$@"; then
            BENCH_CYCLES_GROUPS=$_bcsgp_plan
            return 0
        fi
        IFS='
'
    done
    IFS=$_bcsgp_old_ifs
    return 1
}

bench_cycles_select_groups_for() {
    _bcsgf_expected=$1
    _bcsgf_prefix=$2
    shift 2
    _bcsgf_plans=$(bench_cycles_group_plans "$_bcsgf_expected") || return 1
    bench_cycles_select_groups_from_plans "$_bcsgf_expected" "$_bcsgf_prefix" "$_bcsgf_plans" "$@"
}

# Probe 6-in-1 first, then fall back to un-multiplexed split groups
# (5+1, 3+3, 2+2+2, 1x6), keeping cycles:u and instructions:u together
# whenever >=2 PMCs are free.
bench_cycles_select_groups() {
    bench_cycles_select_groups_for "$BENCH_CYCLES_EVENTS" "$@"
}

bench_cycles_init() {
    BENCH_PERF=$(command -v perf) || fail "--cycles requires Linux perf"
    case "$CYCLE_RUNS" in
        '' | *[!0-9]*) fail "--cycle-runs requires a positive integer" ;;
    esac
    [ "$CYCLE_RUNS" -gt 0 ] || fail "--cycle-runs requires a positive integer"
    if [ -n "${BENCH_CYCLES_PIN_CPU:-}" ]; then
        bench_cycles_validate_cpu "$BENCH_CYCLES_PIN_CPU"
    fi
    _bci_probe="$WORKDIR/logs/cycles-probe"
    if ! bench_cycles_select_groups "$_bci_probe" /bin/true; then
        [ -z "${BENCH_CYCLES_LAST_PROBE:-}" ] || [ ! -f "$BENCH_CYCLES_LAST_PROBE" ] ||
            cat "$BENCH_CYCLES_LAST_PROBE" >&2
        [ -z "${BENCH_CYCLES_LAST_ERR:-}" ] || [ ! -s "$BENCH_CYCLES_LAST_ERR" ] ||
            cat "$BENCH_CYCLES_LAST_ERR" >&2
        fail "perf stat could not count $BENCH_CYCLES_EVENTS with full counter coverage"
    fi
    {
        printf 'key\tvalue\n'
        printf 'perf\t%s\n' "$("$BENCH_PERF" --version)"
        printf 'events\t%s\n' "$BENCH_CYCLES_EVENTS"
        printf 'counter_groups\t%s\n' "$BENCH_CYCLES_GROUPS"
        printf 'scope\twhole process, user mode\n'
        printf 'runs\t%s\n' "$CYCLE_RUNS"
        printf 'cpu_model\t%s\n' "$(sed -n 's/^model name[[:space:]]*: //p' /proc/cpuinfo 2>/dev/null | head -1)"
        awk '/^Cpus_allowed_list:/ {print "cpu_affinity\t" $2}' /proc/self/status 2>/dev/null || true
        if [ -n "${BENCH_CYCLES_PIN_CPU:-}" ]; then
            printf 'pinned_cpu\t%s\n' "$BENCH_CYCLES_PIN_CPU"
            printf 'cpu_pinning\ttaskset -c %s\n' "$BENCH_CYCLES_PIN_CPU"
        fi
        printf 'kernel\t%s\n' "$(uname -r)"
    } > "$WORKDIR/cycle-metadata.tsv"
    printf 'benchmark\tmode\timplementation\trun\tcycles\tinstructions\tbranches\tbranch_misses\tl1d_misses\tl1i_misses\n' \
        > "$WORKDIR/cycle-runs.tsv"
    printf 'benchmark\tmode\timplementation\tmedian_cycles\tmin_cycles\tmax_cycles\truns\tmedian_instructions\tmedian_branches\tmedian_branch_misses\tmedian_l1d_misses\tmedian_l1i_misses\tipc\tbranch_miss_pct\n' \
        > "$WORKDIR/cycle-summary.tsv"
}

# Run native samples against the Cachegrind status, stdout and stderr.
# Optional leading flags:
#   --cpu N    Pin native runs to logical CPU N via taskset.
#   --round R  Measure only round R (1..CYCLE_RUNS), summarizing when R == CYCLE_RUNS.
bench_cycles_measure() (
    _bcm_round_only=
    while [ "$#" -gt 0 ]; do
        case "$1" in
            --cpu)
                [ "$#" -ge 2 ] || fail "bench_cycles_measure --cpu requires a value"
                BENCH_CYCLES_PIN_CPU=$2
                bench_cycles_validate_cpu "$BENCH_CYCLES_PIN_CPU"
                shift 2
                ;;
            --round)
                [ "$#" -ge 2 ] || fail "bench_cycles_measure --round requires a value"
                _bcm_round_only=$2
                case "$_bcm_round_only" in
                    '' | *[!0-9]*) fail "bench_cycles_measure --round requires a positive integer: $_bcm_round_only" ;;
                esac
                [ "$_bcm_round_only" -ge 1 ] && [ "$_bcm_round_only" -le "$CYCLE_RUNS" ] ||
                    fail "bench_cycles_measure --round out of range (1..$CYCLE_RUNS): $_bcm_round_only"
                shift 2
                ;;
            --)
                shift
                break
                ;;
            *)
                break
                ;;
        esac
    done
    benchmark=$1 mode=$2 implementation=$3 expected_status=$4
    expected_stdout=$5 expected_stderr=$6
    shift 6
    [ -n "${BENCH_CYCLES_GROUPS:-}" ] || fail "bench_cycles_init must run before bench_cycles_measure"
    label="$benchmark/$mode/$implementation"
    log="$WORKDIR/logs/$(bench_safe_name "$label")"
    samples="$log.cycles"
    if [ -n "$_bcm_round_only" ]; then
        run=$_bcm_round_only
        end_run=$_bcm_round_only
        if [ "$run" -eq 1 ]; then
            : > "$samples"
        fi
    else
        run=1
        end_run=$CYCLE_RUNS
        : > "$samples"
    fi
    while [ "$run" -le "$end_run" ]; do
        rem=$BENCH_CYCLES_GROUPS
        gi=0
        while [ -n "$rem" ]; do
            case "$rem" in
                *\;*)
                    group=${rem%%\;*}
                    rem=${rem#*\;}
                    ;;
                *)
                    group=$rem
                    rem=
                    ;;
            esac
            gi=$((gi + 1))
            stat="$log.$run.g$gi.stat"
            out="$log.$run.g$gi.native.stdout"
            err="$log.$run.g$gi.native.stderr"
            status=0
            bench_cycles_stat "$stat" "$group" "$@" > "$out" 2> "$err" || status=$?
            if ! bench_cycles_parse "$group" "$stat" >/dev/null; then
                [ ! -f "$stat" ] || cat "$stat" >&2
                bench_show_logs "$out" "$err"
                fail "missing or multiplexed perf counters ($group) for $label run $run"
            fi
            if [ "$status" -ne "$expected_status" ] ||
               ! cmp -s "$expected_stdout" "$out" ||
               ! cmp -s "$expected_stderr" "$err"; then
                bench_show_logs "$out" "$err"
                fail "native output or exit status differs from Cachegrind for $label run $run (group $gi)"
            fi
        done
        counts=$(
            i=1
            set --
            while [ "$i" -le "$gi" ]; do
                set -- "$@" "$log.$run.g$i.stat"
                i=$((i + 1))
            done
            bench_cycles_parse "$BENCH_CYCLES_EVENTS" "$@"
        ) || fail "failed to merge perf counter groups for $label run $run"
        printf '%s\n' "$counts" >> "$samples"
        printf '%s\t%s\t%s\t%s\t%s\n' "$benchmark" "$mode" "$implementation" "$run" "$counts" \
            >> "$WORKDIR/cycle-runs.tsv"
        run=$((run + 1))
    done
    if [ -n "$_bcm_round_only" ] && [ "$_bcm_round_only" -lt "$CYCLE_RUNS" ]; then
        exit 0
    fi
    LC_ALL=C awk -F '\t' -v benchmark="$benchmark" -v mode="$mode" \
        -v implementation="$implementation" '
        function sort_and_median(arr, n,    i, j, tmp) {
            for (i = 2; i <= n; i++) {
                tmp = arr[i]
                j = i - 1
                while (j >= 1 && arr[j] > tmp) {
                    arr[j + 1] = arr[j]
                    j--
                }
                arr[j + 1] = tmp
            }
            return (arr[int((n + 1) / 2)] + arr[int((n + 2) / 2)]) / 2
        }
        {
            cyc[NR] = $1 + 0
            ins[NR] = $2 + 0
            br[NR]  = $3 + 0
            brm[NR] = $4 + 0
            l1d[NR] = $5 + 0
            l1i[NR] = $6 + 0
        }
        END {
            if (NR == 0) exit 1
            m_cyc = sprintf("%.0f", sort_and_median(cyc, NR)) + 0
            m_ins = sprintf("%.0f", sort_and_median(ins, NR)) + 0
            m_br  = sprintf("%.0f", sort_and_median(br, NR)) + 0
            m_brm = sprintf("%.0f", sort_and_median(brm, NR)) + 0
            m_l1d = sprintf("%.0f", sort_and_median(l1d, NR)) + 0
            m_l1i = sprintf("%.0f", sort_and_median(l1i, NR)) + 0
            ipc = sprintf("%.4f", m_ins / m_cyc)
            br_pct = (m_br > 0) ? sprintf("%.4f", 100.0 * m_brm / m_br) : "n/a"
            printf "%s\t%s\t%s\t%.0f\t%.0f\t%.0f\t%d\t%.0f\t%.0f\t%.0f\t%.0f\t%.0f\t%s\t%s\n", \
                benchmark, mode, implementation, \
                m_cyc, cyc[1], cyc[NR], NR, \
                m_ins, m_br, m_brm, m_l1d, m_l1i, ipc, br_pct
        }
    ' "$samples" >> "$WORKDIR/cycle-summary.tsv"
)

# Measure all legs listed in LEGS_FILE (tab-separated:
#   impl<TAB>expected_status<TAB>expected_stdout<TAB>expected_stderr<TAB>binary<TAB>args
# ), rotating the leg execution order cyclically on each round 1..CYCLE_RUNS.
# Optional leading flag: --cpu N.
bench_cycles_measure_rotated() {
    _bcmr_cpu=
    while [ "$#" -gt 0 ]; do
        case "$1" in
            --cpu)
                [ "$#" -ge 2 ] || fail "bench_cycles_measure_rotated --cpu requires a value"
                _bcmr_cpu=$2
                shift 2
                ;;
            --)
                shift
                break
                ;;
            *)
                break
                ;;
        esac
    done
    [ "$#" -eq 3 ] || fail "usage: bench_cycles_measure_rotated [--cpu N] BENCHMARK MODE LEGS_FILE"
    _bcmr_bench=$1
    _bcmr_mode=$2
    _bcmr_legs=$3
    [ -f "$_bcmr_legs" ] || fail "missing rotated cycle legs file: $_bcmr_legs"
    _bcmr_count=$(awk 'NF > 0 { n++ } END { print n + 0 }' "$_bcmr_legs")
    [ "$_bcmr_count" -gt 0 ] || fail "empty rotated cycle legs file: $_bcmr_legs"
    _bcmr_order_log="$WORKDIR/logs/cycle-order.tsv"
    if [ ! -f "$_bcmr_order_log" ]; then
        printf 'benchmark\tmode\tround\torder\timplementation\n' > "$_bcmr_order_log"
    fi
    _bcmr_round=1
    while [ "$_bcmr_round" -le "$CYCLE_RUNS" ]; do
        _bcmr_pos=1
        while [ "$_bcmr_pos" -le "$_bcmr_count" ]; do
            _bcmr_idx=$((((_bcmr_round + _bcmr_pos - 2) % _bcmr_count) + 1))
            _bcmr_row=$(awk -v target="$_bcmr_idx" 'NF > 0 { n++; if (n == target) { print; exit } }' "$_bcmr_legs")
            [ -n "$_bcmr_row" ] || fail "missing leg index $_bcmr_idx in $_bcmr_legs"
            _bcmr_old_ifs=$IFS
            IFS=$(printf '\t')
            read -r _bcmr_impl _bcmr_status _bcmr_stdout _bcmr_stderr _bcmr_bin _bcmr_args <<EOF
$_bcmr_row
EOF
            IFS=$_bcmr_old_ifs
            printf '%s\t%s\t%s\t%s\t%s\n' \
                "$_bcmr_bench" "$_bcmr_mode" "$_bcmr_round" "$_bcmr_pos" "$_bcmr_impl" \
                >> "$_bcmr_order_log"
            if [ -n "$_bcmr_cpu" ]; then
                # shellcheck disable=SC2086
                bench_cycles_measure --cpu "$_bcmr_cpu" --round "$_bcmr_round" \
                    "$_bcmr_bench" "$_bcmr_mode" "$_bcmr_impl" \
                    "$_bcmr_status" "$_bcmr_stdout" "$_bcmr_stderr" \
                    "$_bcmr_bin" $_bcmr_args || return $?
            else
                # shellcheck disable=SC2086
                bench_cycles_measure --round "$_bcmr_round" \
                    "$_bcmr_bench" "$_bcmr_mode" "$_bcmr_impl" \
                    "$_bcmr_status" "$_bcmr_stdout" "$_bcmr_stderr" \
                    "$_bcmr_bin" $_bcmr_args || return $?
            fi
            _bcmr_pos=$((_bcmr_pos + 1))
        done
        _bcmr_round=$((_bcmr_round + 1))
    done
}

# Cachegrind has already checked case coverage and parity. An SPMD case
# unsupported by TypeLisp has a clang measurement but no paired ratio.
bench_cycles_report() {
    _bcr_cases=$1
    LC_ALL=C awk -F '\t' -v OFS="$(printf '\t')" '
        function signed_int(v) {
            if (v == 0) return "+0"
            return sprintf("%+.0f", v)
        }
        function signed_float4(v,    s) {
            s = sprintf("%+.4f", v)
            if (s == "-0.0000") s = "+0.0000"
            return s
        }
        function miss_ratio(tl_v, ref_v) {
            if (ref_v + 0 == 0) return "n/a"
            return sprintf("%.6f", (tl_v + 0.0) / (ref_v + 0.0))
        }
        BEGIN {
            print "benchmark", "mode", "reference", \
                "typelisp_cycles", "reference_cycles", "ratio_x", \
                "typelisp_instructions", "reference_instructions", "instructions_ratio_x", \
                "typelisp_ipc", "reference_ipc", "ipc_delta", \
                "typelisp_branch_miss_pct", "reference_branch_miss_pct", \
                "typelisp_branch_misses", "reference_branch_misses", \
                "branch_misses_delta", "branch_misses_ratio_x", \
                "typelisp_l1d_misses", "reference_l1d_misses", \
                "l1d_misses_delta", "l1d_misses_ratio_x", \
                "typelisp_l1i_misses", "reference_l1i_misses", \
                "l1i_misses_delta", "l1i_misses_ratio_x"
        }
        FNR == 1 { next }
        NR == FNR {
            if ($3 == "typelisp") {
                tl_cyc[$1, $2] = $4
                tl_ins[$1, $2] = $8
                tl_brm[$1, $2] = $10
                tl_l1d[$1, $2] = $11
                tl_l1i[$1, $2] = $12
                tl_brp[$1, $2] = $14
            }
            next
        }
        $3 != "typelisp" && ($1, $2) in tl_cyc {
            t_cyc = tl_cyc[$1, $2] + 0; r_cyc = $4 + 0
            t_ins = tl_ins[$1, $2] + 0; r_ins = $8 + 0
            t_brm = tl_brm[$1, $2] + 0; r_brm = $10 + 0
            t_l1d = tl_l1d[$1, $2] + 0; r_l1d = $11 + 0
            t_l1i = tl_l1i[$1, $2] + 0; r_l1i = $12 + 0
            t_ipc = t_ins / t_cyc
            r_ipc = r_ins / r_cyc
            printf "%s\t%s\t%s\t%.0f\t%.0f\t%.6f\t%.0f\t%.0f\t%.6f\t%.4f\t%.4f\t%s\t%s\t%s\t%.0f\t%.0f\t%s\t%s\t%.0f\t%.0f\t%s\t%s\t%.0f\t%.0f\t%s\t%s\n", \
                $1, $2, $3, \
                t_cyc, r_cyc, t_cyc / r_cyc, \
                t_ins, r_ins, t_ins / r_ins, \
                t_ipc, r_ipc, signed_float4(t_ipc - r_ipc), \
                tl_brp[$1, $2], $14, \
                t_brm, r_brm, signed_int(t_brm - r_brm), miss_ratio(t_brm, r_brm), \
                t_l1d, r_l1d, signed_int(t_l1d - r_l1d), miss_ratio(t_l1d, r_l1d), \
                t_l1i, r_l1i, signed_int(t_l1i - r_l1i), miss_ratio(t_l1i, r_l1i)
        }
    ' "$WORKDIR/cycle-summary.tsv" "$WORKDIR/cycle-summary.tsv" > "$WORKDIR/cycle-ratios.tsv"
    LC_ALL=C awk -F '\t' -v OFS="$(printf '\t')" -v cases="$_bcr_cases" '
        function signed_int(v) {
            if (v == 0) return "+0"
            return sprintf("%+.0f", v)
        }
        function signed_float4(v,    s) {
            s = sprintf("%+.4f", v)
            if (s == "-0.0000") s = "+0.0000"
            return s
        }
        function fmt_miss_gm(na_flag, log_sum, count) {
            if (na_flag || count == 0) return "n/a"
            return sprintf("%.6f", exp(log_sum / count))
        }
        BEGIN {
            n = split(cases, names, ",")
            for (i = 1; i <= n; i++) selected[names[i]] = 1
            print "mode", "reference", "pairs", "geomean_cycles_ratio_x", \
                "geomean_instructions_ratio_x", "geomean_ipc_ratio_x", "mean_ipc_delta", \
                "branch_misses_delta", "geomean_branch_misses_ratio_x", \
                "l1d_misses_delta", "geomean_l1d_misses_ratio_x", \
                "l1i_misses_delta", "geomean_l1i_misses_ratio_x"
        }
        NR > 1 && (cases == "" || $1 in selected) {
            key = $2 SUBSEP $3
            if (!(key in pairs)) order[++groups] = key
            pairs[key]++
            cyc_log[key] += log(($4 + 0.0) / ($5 + 0.0))
            ins_log[key] += log(($7 + 0.0) / ($8 + 0.0))
            t_ipc = ($7 + 0.0) / ($4 + 0.0)
            r_ipc = ($8 + 0.0) / ($5 + 0.0)
            ipc_log[key] += log(t_ipc / r_ipc)
            ipc_delta_sum[key] += (t_ipc - r_ipc)
            brm_delta[key] += ($15 + 0) - ($16 + 0)
            l1d_delta[key] += ($19 + 0) - ($20 + 0)
            l1i_delta[key] += ($23 + 0) - ($24 + 0)
            if (($15 + 0) > 0 && ($16 + 0) > 0) brm_log[key] += log(($15 + 0.0) / ($16 + 0.0))
            else brm_na[key] = 1
            if (($19 + 0) > 0 && ($20 + 0) > 0) l1d_log[key] += log(($19 + 0.0) / ($20 + 0.0))
            else l1d_na[key] = 1
            if (($23 + 0) > 0 && ($24 + 0) > 0) l1i_log[key] += log(($23 + 0.0) / ($24 + 0.0))
            else l1i_na[key] = 1
        }
        END {
            for (i = 1; i <= groups; i++) {
                key = order[i]
                split(key, fields, SUBSEP)
                p = pairs[key]
                printf "%s\t%s\t%d\t%.6f\t%.6f\t%.6f\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n", \
                    fields[1], fields[2], p, \
                    exp(cyc_log[key] / p), \
                    exp(ins_log[key] / p), \
                    exp(ipc_log[key] / p), \
                    signed_float4(ipc_delta_sum[key] / p), \
                    signed_int(brm_delta[key]), fmt_miss_gm(brm_na[key], brm_log[key], p), \
                    signed_int(l1d_delta[key]), fmt_miss_gm(l1d_na[key], l1d_log[key], p), \
                    signed_int(l1i_delta[key]), fmt_miss_gm(l1i_na[key], l1i_log[key], p)
            }
        }
    ' "$WORKDIR/cycle-ratios.tsv" > "$WORKDIR/cycle-geomeans.tsv"
    cat "$WORKDIR/cycle-ratios.tsv"
    cat "$WORKDIR/cycle-geomeans.tsv"
}

bench_compiler_cache_safe_name() {
    printf '%s' "$1" | tr '/: ' '___' | tr -cd 'A-Za-z0-9_.-'
}

bench_compiler_cache_now_ms() {
    _bccnm_value=$(date +%s%3N 2>/dev/null || true)
    case "$_bccnm_value" in
        *[!0-9]* | "") ;;
        *)
            printf '%s\n' "$_bccnm_value"
            return 0
            ;;
    esac
    if command -v perl >/dev/null 2>&1; then
        perl -MTime::HiRes=time -e 'printf "%d\n", time() * 1000'
        return 0
    fi
    python3 -c 'import time; print(int(time.time() * 1000))'
}

bench_compiler_cache_write_headers() {
    _bccwh_dir=$1
    printf 'workload\tmode\topt_level\tstdlib_route\trun_index\tstatus\tcache_misses_u\tcache_references_u\tl1d_load_misses_u\tl1i_load_misses_u\tinstructions_u\tcycles_u\tllc_loads_u\tllc_load_misses_u\tcoverage_pct\tmpki\telapsed_s\tpeak_rss_kib\n' \
        > "$_bccwh_dir/compiler-cache-runs.tsv"
    printf 'workload\tmode\topt_level\tstdlib_route\truns\tmedian_cache_misses_u\tmin_cache_misses_u\tmax_cache_misses_u\tmedian_cache_references_u\tmin_cache_references_u\tmax_cache_references_u\tmedian_l1d_load_misses_u\tmin_l1d_load_misses_u\tmax_l1d_load_misses_u\tmedian_l1i_load_misses_u\tmin_l1i_load_misses_u\tmax_l1i_load_misses_u\tmedian_instructions_u\tmin_instructions_u\tmax_instructions_u\tmedian_cycles_u\tmin_cycles_u\tmax_cycles_u\tmedian_llc_loads_u\tmin_llc_loads_u\tmax_llc_loads_u\tmedian_llc_load_misses_u\tmin_llc_load_misses_u\tmax_llc_load_misses_u\tmpki\tl1d_mpki\tl1i_mpki\tipc\tcoverage_min_pct\tstatus\n' \
        > "$_bccwh_dir/compiler-cache-summary.tsv"
}

bench_compiler_cache_pmu_value() {
    _bccpv_file="/sys/bus/event_source/devices/cpu/events/$1"
    if [ -r "$_bccpv_file" ]; then
        tr '\n\t' '  ' < "$_bccpv_file" | sed 's/[[:space:]]*$//'
    else
        printf 'unknown'
    fi
}

bench_compiler_cache_find_time() {
    _bccft_candidate=${BENCH_COMPILER_CACHE_TIME_BIN:-}
    if [ -n "$_bccft_candidate" ]; then
        if [ -x "$_bccft_candidate" ]; then
            printf '%s\n' "$_bccft_candidate"
            return 0
        fi
        return 1
    fi
    for _bccft_candidate in /usr/bin/time "$HOME/.local/bin/time"; do
        if [ -x "$_bccft_candidate" ]; then
            printf '%s\n' "$_bccft_candidate"
            return 0
        fi
    done
    return 1
}

# bench_compiler_cache_launch RSS STAT GROUP CMD...
#   Run CMD beneath the outer wall-clock/RSS wrapper and the inner perf stat.
#   LC_ALL=C keeps perf and time output locale-independent; the optional CPU
#   pin wraps perf so the compiler and its workers inherit the affinity.
bench_compiler_cache_launch() {
    _bccl_rss=$1
    _bccl_stat=$2
    _bccl_group=$3
    shift 3
    if [ -n "$BENCH_COMPILER_CACHE_PIN_CPU" ] && command -v taskset >/dev/null 2>&1; then
        set -- taskset -c "$BENCH_COMPILER_CACHE_PIN_CPU" env LC_ALL=C \
            "$BENCH_COMPILER_CACHE_PERF" stat --no-big-num -x ';' \
            -o "$_bccl_stat" -e "$_bccl_group" -- "$@"
    else
        set -- env LC_ALL=C "$BENCH_COMPILER_CACHE_PERF" stat --no-big-num -x ';' \
            -o "$_bccl_stat" -e "$_bccl_group" -- "$@"
    fi
    if [ "$BENCH_COMPILER_CACHE_RSS_METHOD" = gnu-time ]; then
        LC_ALL=C "$BENCH_COMPILER_CACHE_TIME_BIN" -v -o "$_bccl_rss" "$@"
    else
        python3 - "$_bccl_rss" "$@" <<'PY'
import os, sys
rss_file = sys.argv[1]
argv = sys.argv[2:]
pid = os.fork()
if pid == 0:
    os.execvp(argv[0], argv)
_, status, usage = os.wait4(pid, 0)
with open(rss_file, "w") as stream:
    stream.write("%d\n" % usage.ru_maxrss)
if os.WIFEXITED(status):
    sys.exit(os.WEXITSTATUS(status))
if os.WIFSIGNALED(status):
    os.kill(os.getpid(), os.WTERMSIG(status))
sys.exit(1)
PY
    fi
}

# bench_compiler_cache_exec STAT STDOUT STDERR RSS GROUP CMD...
#   Run CMD... beneath the outer wall-clock/RSS wrapper and the inner perf stat.
#   When BENCH_COMPILER_CACHE_CLEAN_PATH is non-empty, remove that path before
#   launching perf (outside perf and wall-clock timing) for O_EXCL outputs.
#   Sets BENCH_COMPILER_CACHE_LAST_MS.
bench_compiler_cache_exec() {
    _bcce_stat=$1
    _bcce_stdout=$2
    _bcce_stderr=$3
    _bcce_rss=$4
    _bcce_group=$5
    shift 5
    : > "$_bcce_rss"
    if [ -n "${BENCH_COMPILER_CACHE_CLEAN_PATH:-}" ]; then
        rm -f "$BENCH_COMPILER_CACHE_CLEAN_PATH"
    fi
    _bcce_start=$(bench_compiler_cache_now_ms)
    _bcce_status=0
    bench_compiler_cache_launch "$_bcce_rss" "$_bcce_stat" "$_bcce_group" "$@" \
        >"$_bcce_stdout" 2>"$_bcce_stderr" || _bcce_status=$?
    _bcce_end=$(bench_compiler_cache_now_ms)
    BENCH_COMPILER_CACHE_LAST_MS=$((_bcce_end - _bcce_start))
    return "$_bcce_status"
}

bench_compiler_cache_peak_kib() {
    _bccpk_file=$1
    if [ ! -s "$_bccpk_file" ]; then
        printf 'n/a\n'
        return 0
    fi
    _bccpk_value=$(sed -n 's/^[[:space:]]*Maximum resident set size (kbytes):[[:space:]]*//p' "$_bccpk_file" | sed -n 1p)
    case "$_bccpk_value" in
        '' | *[!0-9]*)
            _bccpk_value=$(sed -n '1p' "$_bccpk_file")
            ;;
    esac
    case "$_bccpk_value" in
        '' | *[!0-9]*) printf 'n/a\n' ;;
        *) printf '%s\n' "$_bccpk_value" ;;
    esac
}

# bench_compiler_cache_init WORKDIR COMPILER_BIN [PIN_CPU]
#   Probe perf and the LLC events, then write compiler-cache-metadata.tsv and
#   the runs/summary headers. An unusable perf leaves the harness available=0
#   with status=unavailable so ordinary benchmark runs still complete.
bench_compiler_cache_init() {
    _bcci_workdir=$1
    _bcci_compiler=$2
    _bcci_pin=${3:-}
    BENCH_COMPILER_CACHE_WORKDIR=$_bcci_workdir
    BENCH_COMPILER_CACHE_PIN_CPU=$_bcci_pin
    BENCH_COMPILER_CACHE_AVAILABLE=0
    BENCH_COMPILER_CACHE_GROUPS=
    BENCH_COMPILER_CACHE_LLC_LOADS=unknown
    BENCH_COMPILER_CACHE_LLC_MISSES=unknown
    BENCH_COMPILER_CACHE_STATUS=unavailable
    BENCH_COMPILER_CACHE_REASON=
    BENCH_COMPILER_CACHE_PERF=
    BENCH_COMPILER_CACHE_TIME_BIN=
    BENCH_COMPILER_CACHE_RSS_METHOD=
    mkdir -p "$_bcci_workdir/logs" || return 1

    if _bcci_time=$(bench_compiler_cache_find_time); then
        BENCH_COMPILER_CACHE_TIME_BIN=$_bcci_time
        BENCH_COMPILER_CACHE_RSS_METHOD=gnu-time
    elif command -v python3 >/dev/null 2>&1; then
        BENCH_COMPILER_CACHE_RSS_METHOD=python-wait4
    else
        BENCH_COMPILER_CACHE_REASON=no-rss-tool
    fi

    if [ -z "$BENCH_COMPILER_CACHE_REASON" ]; then
        _bcci_perf=${BENCH_COMPILER_CACHE_PERF_OVERRIDE:-}
        if [ -z "$_bcci_perf" ]; then
            _bcci_perf=$(command -v perf 2>/dev/null || true)
        fi
        if [ -z "$_bcci_perf" ] || [ ! -x "$_bcci_perf" ]; then
            BENCH_COMPILER_CACHE_REASON=perf-absent
        elif ! "$_bcci_perf" --version >/dev/null 2>&1; then
            BENCH_COMPILER_CACHE_REASON=perf-unusable
        else
            BENCH_COMPILER_CACHE_PERF=$_bcci_perf
            BENCH_PERF=$_bcci_perf
            if bench_cycles_select_groups_for "$BENCH_COMPILER_CACHE_EVENTS" \
                "$_bcci_workdir/logs/compiler-cache-probe" /bin/true; then
                BENCH_COMPILER_CACHE_GROUPS=$BENCH_CYCLES_GROUPS
                _bcci_llc_stat="$_bcci_workdir/logs/compiler-cache-llc-loads.stat"
                if bench_cycles_stat "$_bcci_llc_stat" 'LLC-loads:u' /bin/true \
                    >/dev/null 2>"$_bcci_workdir/logs/compiler-cache-llc-loads.stderr" &&
                    bench_cycles_parse 'LLC-loads:u' "$_bcci_llc_stat" >/dev/null; then
                    BENCH_COMPILER_CACHE_LLC_LOADS=supported
                else
                    BENCH_COMPILER_CACHE_LLC_LOADS=unsupported
                fi
                _bcci_llc_stat="$_bcci_workdir/logs/compiler-cache-llc-misses.stat"
                if bench_cycles_stat "$_bcci_llc_stat" 'LLC-load-misses:u' /bin/true \
                    >/dev/null 2>"$_bcci_workdir/logs/compiler-cache-llc-misses.stderr" &&
                    bench_cycles_parse 'LLC-load-misses:u' "$_bcci_llc_stat" >/dev/null; then
                    BENCH_COMPILER_CACHE_LLC_MISSES=supported
                else
                    BENCH_COMPILER_CACHE_LLC_MISSES=unsupported
                fi
                BENCH_COMPILER_CACHE_AVAILABLE=1
                BENCH_COMPILER_CACHE_STATUS=available
            else
                BENCH_COMPILER_CACHE_REASON=cache-events-unsupported
            fi
        fi
    fi

    if [ "$BENCH_COMPILER_CACHE_AVAILABLE" -ne 1 ]; then
        BENCH_COMPILER_CACHE_STATUS=unavailable
        BENCH_COMPILER_CACHE_GROUPS=
    fi

    _bcci_perf_version=unknown
    if [ -n "$BENCH_COMPILER_CACHE_PERF" ]; then
        _bcci_perf_version=$("$BENCH_COMPILER_CACHE_PERF" --version 2>&1 | sed -n '1p' || true)
    fi
    _bcci_compiler_version=unknown
    if [ -n "$_bcci_compiler" ] && [ -x "$_bcci_compiler" ]; then
        _bcci_compiler_version=$("$_bcci_compiler" --version 2>&1 | sed -n '1p' || true)
    fi
    _bcci_cpu_model=$(sed -n 's/^model name[[:space:]]*: //p' /proc/cpuinfo 2>/dev/null | sed -n '1p')
    _bcci_cpus_allowed=$(awk '/^Cpus_allowed_list:/ {print $2}' /proc/self/status 2>/dev/null) ||
        _bcci_cpus_allowed=
    _bcci_affinity=$(taskset -pc $$ 2>/dev/null || printf 'unknown')
    {
        printf 'key\tvalue\n'
        printf 'schema_version\t1\n'
        printf 'status\t%s\n' "$BENCH_COMPILER_CACHE_STATUS"
        printf 'reason\t%s\n' "${BENCH_COMPILER_CACHE_REASON:--}"
        printf 'perf\t%s\n' "${BENCH_COMPILER_CACHE_PERF:--}"
        printf 'perf_version\t%s\n' "${_bcci_perf_version:-unknown}"
        printf 'events\t%s\n' "$BENCH_COMPILER_CACHE_EVENTS"
        printf 'counter_groups\t%s\n' "${BENCH_COMPILER_CACHE_GROUPS:--}"
        printf 'scope\tcompiler process and its compiler workers, user mode\n'
        printf 'llc_loads_u\t%s\n' "$BENCH_COMPILER_CACHE_LLC_LOADS"
        printf 'llc_load_misses_u\t%s\n' "$BENCH_COMPILER_CACHE_LLC_MISSES"
        printf 'pmu_cache_misses\t%s\n' "$(bench_compiler_cache_pmu_value cache-misses)"
        printf 'pmu_cache_references\t%s\n' "$(bench_compiler_cache_pmu_value cache-references)"
        printf 'cpu_model\t%s\n' "${_bcci_cpu_model:-unknown}"
        printf 'kernel\t%s\n' "$(uname -r)"
        printf 'cpus_allowed_list\t%s\n' "${_bcci_cpus_allowed:-unknown}"
        printf 'cpu_affinity\t%s\n' "${_bcci_affinity:-unknown}"
        printf 'pinned_cpu\t%s\n' "${BENCH_COMPILER_CACHE_PIN_CPU:--}"
        printf 'compiler\t%s\n' "${_bcci_compiler:--}"
        printf 'compiler_version\t%s\n' "${_bcci_compiler_version:-unknown}"
        printf 'rss_method\t%s\n' "${BENCH_COMPILER_CACHE_RSS_METHOD:--}"
        printf 'time_bin\t%s\n' "${BENCH_COMPILER_CACHE_TIME_BIN:--}"
    } > "$_bcci_workdir/compiler-cache-metadata.tsv"
    bench_compiler_cache_write_headers "$_bcci_workdir"
    return 0
}

bench_compiler_cache_write_empty_summary() {
    _bcces_status=$1
    _bcces_workload=$2
    _bcces_mode=$3
    _bcces_opt=$4
    _bcces_route=$5
    printf '%s\t%s\t%s\t%s\t0' \
        "$_bcces_workload" "$_bcces_mode" "$_bcces_opt" "$_bcces_route"
    _bcces_field=6
    while [ "$_bcces_field" -lt 35 ]; do
        printf '\tn/a'
        _bcces_field=$((_bcces_field + 1))
    done
    printf '\t%s\n' "$_bcces_status"
}

bench_compiler_cache_append_unavailable() {
    _bccu_workload=$1
    _bccu_mode=$2
    _bccu_opt=$3
    _bccu_route=$4
    printf '%s\t%s\t%s\t%s\t0\tunavailable\tn/a\tn/a\tn/a\tn/a\tn/a\tn/a\tn/a\tn/a\tn/a\tn/a\tn/a\tn/a\n' \
        "$_bccu_workload" "$_bccu_mode" "$_bccu_opt" "$_bccu_route" \
        >> "$BENCH_COMPILER_CACHE_WORKDIR/compiler-cache-runs.tsv"
    bench_compiler_cache_write_empty_summary unavailable \
        "$_bccu_workload" "$_bccu_mode" "$_bccu_opt" "$_bccu_route" \
        >> "$BENCH_COMPILER_CACHE_WORKDIR/compiler-cache-summary.tsv"
}

# bench_compiler_cache_measure WORKLOAD MODE OPT_LEVEL STDLIB_ROUTE RUNS CMD...
#   Measure CMD... RUNS times, appending every trial to compiler-cache-runs.tsv
#   and one summary row to compiler-cache-summary.tsv.
bench_compiler_cache_measure() {
    _bccm_workload=$1
    _bccm_mode=$2
    _bccm_opt=$3
    _bccm_route=$4
    _bccm_runs=$5
    shift 5
    [ -n "${BENCH_COMPILER_CACHE_WORKDIR:-}" ] ||
        fail "bench_compiler_cache_init must run before bench_compiler_cache_measure"
    case "$_bccm_runs" in
        '' | *[!0-9]* | 0) fail "compiler cache runs must be a positive integer: $_bccm_runs" ;;
    esac
    if [ "$BENCH_COMPILER_CACHE_AVAILABLE" -ne 1 ]; then
        bench_compiler_cache_append_unavailable "$_bccm_workload" "$_bccm_mode" "$_bccm_opt" "$_bccm_route"
        return 0
    fi
    [ "$#" -gt 0 ] || fail "bench_compiler_cache_measure requires a command"
    BENCH_COMPILER_CACHE_SEQ=$((BENCH_COMPILER_CACHE_SEQ + 1))
    _bccm_tag=$(bench_compiler_cache_safe_name "$_bccm_workload-$_bccm_mode-$_bccm_opt-$_bccm_route")
    _bccm_log="$BENCH_COMPILER_CACHE_WORKDIR/logs/cache-$_bccm_tag.$BENCH_COMPILER_CACHE_SEQ"
    _bccm_samples="$_bccm_log.samples"
    : > "$_bccm_samples"
    _bccm_all_ok=1
    _bccm_run=1
    while [ "$_bccm_run" -le "$_bccm_runs" ]; do
        _bccm_rem=$BENCH_COMPILER_CACHE_GROUPS
        _bccm_gi=0
        _bccm_ms=0
        _bccm_peak=0
        _bccm_failed=0
        _bccm_files=
        while [ -n "$_bccm_rem" ]; do
            case "$_bccm_rem" in
                *\;*) _bccm_group=${_bccm_rem%%\;*}; _bccm_rem=${_bccm_rem#*\;} ;;
                *) _bccm_group=$_bccm_rem; _bccm_rem= ;;
            esac
            _bccm_gi=$((_bccm_gi + 1))
            _bccm_stat="$_bccm_log.r$_bccm_run.g$_bccm_gi.stat"
            _bccm_out="$_bccm_log.r$_bccm_run.g$_bccm_gi.stdout"
            _bccm_err="$_bccm_log.r$_bccm_run.g$_bccm_gi.stderr"
            _bccm_rss="$_bccm_log.r$_bccm_run.g$_bccm_gi.rss"
            if ! bench_compiler_cache_exec "$_bccm_stat" "$_bccm_out" "$_bccm_err" "$_bccm_rss" "$_bccm_group" "$@" ||
               ! bench_cycles_parse "$_bccm_group" "$_bccm_stat" >/dev/null; then
                _bccm_failed=1
                break
            fi
            _bccm_ms=$((_bccm_ms + BENCH_COMPILER_CACHE_LAST_MS))
            _bccm_one_peak=$(bench_compiler_cache_peak_kib "$_bccm_rss")
            case "$_bccm_one_peak" in
                *[!0-9]*) ;;
                *) [ "$_bccm_one_peak" -le "$_bccm_peak" ] || _bccm_peak=$_bccm_one_peak ;;
            esac
            _bccm_files="${_bccm_files}${_bccm_files:+ }$_bccm_stat"
        done

        _bccm_llc_loads=n/a
        _bccm_llc_misses=n/a
        if [ "$_bccm_failed" -eq 0 ]; then
            _bccm_old_ifs=$IFS
            IFS=' '
            _bccm_counts=$(bench_cycles_parse "$BENCH_COMPILER_CACHE_EVENTS" $_bccm_files) ||
                _bccm_failed=1
            IFS=$_bccm_old_ifs
        fi
        if [ "$_bccm_failed" -eq 0 ]; then
            _bccm_old_ifs=$IFS
            IFS=$(printf '\t')
            read -r _bccm_cache_misses _bccm_cache_refs _bccm_l1d _bccm_l1i \
                _bccm_instructions _bccm_cycles <<EOF
$_bccm_counts
EOF
            IFS=$_bccm_old_ifs
            if [ "$BENCH_COMPILER_CACHE_LLC_LOADS" = supported ]; then
                _bccm_stat="$_bccm_log.r$_bccm_run.llc-loads.stat"
                _bccm_out="$_bccm_log.r$_bccm_run.llc-loads.stdout"
                _bccm_err="$_bccm_log.r$_bccm_run.llc-loads.stderr"
                _bccm_rss="$_bccm_log.r$_bccm_run.llc-loads.rss"
                if bench_compiler_cache_exec "$_bccm_stat" "$_bccm_out" "$_bccm_err" "$_bccm_rss" 'LLC-loads:u' "$@" &&
                    _bccm_llc_loads=$(bench_cycles_parse 'LLC-loads:u' "$_bccm_stat"); then
                    _bccm_ms=$((_bccm_ms + BENCH_COMPILER_CACHE_LAST_MS))
                    _bccm_one_peak=$(bench_compiler_cache_peak_kib "$_bccm_rss")
                    case "$_bccm_one_peak" in
                        *[!0-9]*) ;;
                        *) [ "$_bccm_one_peak" -le "$_bccm_peak" ] || _bccm_peak=$_bccm_one_peak ;;
                    esac
                else
                    _bccm_failed=1
                fi
            fi
            if [ "$_bccm_failed" -eq 0 ] && [ "$BENCH_COMPILER_CACHE_LLC_MISSES" = supported ]; then
                _bccm_stat="$_bccm_log.r$_bccm_run.llc-misses.stat"
                _bccm_out="$_bccm_log.r$_bccm_run.llc-misses.stdout"
                _bccm_err="$_bccm_log.r$_bccm_run.llc-misses.stderr"
                _bccm_rss="$_bccm_log.r$_bccm_run.llc-misses.rss"
                if bench_compiler_cache_exec "$_bccm_stat" "$_bccm_out" "$_bccm_err" "$_bccm_rss" 'LLC-load-misses:u' "$@" &&
                    _bccm_llc_misses=$(bench_cycles_parse 'LLC-load-misses:u' "$_bccm_stat"); then
                    _bccm_ms=$((_bccm_ms + BENCH_COMPILER_CACHE_LAST_MS))
                    _bccm_one_peak=$(bench_compiler_cache_peak_kib "$_bccm_rss")
                    case "$_bccm_one_peak" in
                        *[!0-9]*) ;;
                        *) [ "$_bccm_one_peak" -le "$_bccm_peak" ] || _bccm_peak=$_bccm_one_peak ;;
                    esac
                else
                    _bccm_failed=1
                fi
            fi
        fi

        if [ "$_bccm_failed" -eq 0 ]; then
            _bccm_mpki=$(awk -v misses="$_bccm_cache_misses" -v ins="$_bccm_instructions" \
                'BEGIN { printf "%.6f", (ins > 0) ? (misses * 1000.0) / ins : 0 }')
            _bccm_elapsed=$(awk -v ms="$_bccm_ms" 'BEGIN { printf "%.3f", ms / 1000.0 }')
            printf '%s\t%s\t%s\t%s\t%s\tok\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t100.00\t%s\t%s\t%s\n' \
                "$_bccm_workload" "$_bccm_mode" "$_bccm_opt" "$_bccm_route" "$_bccm_run" \
                "$_bccm_cache_misses" "$_bccm_cache_refs" "$_bccm_l1d" "$_bccm_l1i" \
                "$_bccm_instructions" "$_bccm_cycles" "$_bccm_llc_loads" "$_bccm_llc_misses" \
                "$_bccm_mpki" "$_bccm_elapsed" "$_bccm_peak" \
                >> "$BENCH_COMPILER_CACHE_WORKDIR/compiler-cache-runs.tsv"
            printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' \
                "$_bccm_cache_misses" "$_bccm_cache_refs" "$_bccm_l1d" "$_bccm_l1i" \
                "$_bccm_instructions" "$_bccm_cycles" "$_bccm_llc_loads" "$_bccm_llc_misses" \
                "$_bccm_mpki" 100.00 >> "$_bccm_samples"
        else
            _bccm_all_ok=0
            printf '%s\t%s\t%s\t%s\t%s\tfailed\tn/a\tn/a\tn/a\tn/a\tn/a\tn/a\tn/a\tn/a\tn/a\tn/a\tn/a\tn/a\n' \
                "$_bccm_workload" "$_bccm_mode" "$_bccm_opt" "$_bccm_route" "$_bccm_run" \
                >> "$BENCH_COMPILER_CACHE_WORKDIR/compiler-cache-runs.tsv"
        fi
        _bccm_run=$((_bccm_run + 1))
    done

    if [ -s "$_bccm_samples" ]; then
        LC_ALL=C awk -F '\t' -v workload="$_bccm_workload" -v mode="$_bccm_mode" \
            -v opt="$_bccm_opt" -v route="$_bccm_route" -v status="$([ "$_bccm_all_ok" -eq 1 ] && printf ok || printf failed)" '
            function sort(arr, n,    i, j, tmp) {
                for (i = 2; i <= n; i++) {
                    tmp = arr[i]
                    j = i - 1
                    while (j >= 1 && arr[j] > tmp) {
                        arr[j + 1] = arr[j]
                        j--
                    }
                    arr[j + 1] = tmp
                }
            }
            function median(arr, n) {
                sort(arr, n)
                return (arr[int((n + 1) / 2)] + arr[int((n + 2) / 2)]) / 2
            }
            function fmt_med(arr, n) { return sprintf("%.0f", median(arr, n)) }
            {
                cm[NR] = $1 + 0; cr[NR] = $2 + 0; l1d[NR] = $3 + 0; l1i[NR] = $4 + 0
                ins[NR] = $5 + 0; cyc[NR] = $6 + 0; mp[NR] = $9 + 0; cov[NR] = $10 + 0
                if ($7 ~ /^[0-9]+$/) { llcl[NR] = $7 + 0; llcl_n++ }
                if ($8 ~ /^[0-9]+$/) { llcm[NR] = $8 + 0; llcm_n++ }
            }
            END {
                if (NR == 0) exit 1
                cm_med = median(cm, NR)
                cr_med = median(cr, NR)
                l1d_med = median(l1d, NR)
                l1i_med = median(l1i, NR)
                ins_med = median(ins, NR)
                cyc_med = median(cyc, NR)
                mpki_med = median(mp, NR)
                cov_min = cov[1]
                for (i = 2; i <= NR; i++) if (cov[i] < cov_min) cov_min = cov[i]
                if (llcl_n == NR) {
                    llcl_med = fmt_med(llcl, NR); llcl_min = sprintf("%.0f", llcl[1]); llcl_max = sprintf("%.0f", llcl[NR])
                    for (i = 2; i <= NR; i++) {
                        if (llcl[i] < llcl[1]) llcl_min = sprintf("%.0f", llcl[i])
                        if (llcl[i] > llcl[NR]) llcl_max = sprintf("%.0f", llcl[i])
                    }
                } else { llcl_med = llcl_min = llcl_max = "n/a" }
                if (llcm_n == NR) {
                    llcm_med = fmt_med(llcm, NR); llcm_min = sprintf("%.0f", llcm[1]); llcm_max = sprintf("%.0f", llcm[NR])
                    for (i = 2; i <= NR; i++) {
                        if (llcm[i] < llcm[1]) llcm_min = sprintf("%.0f", llcm[i])
                        if (llcm[i] > llcm[NR]) llcm_max = sprintf("%.0f", llcm[i])
                    }
                } else { llcm_med = llcm_min = llcm_max = "n/a" }
                printf "%s\t%s\t%s\t%s\t%d\t%.0f\t%.0f\t%.0f\t%.0f\t%.0f\t%.0f\t%.0f\t%.0f\t%.0f\t%.0f\t%.0f\t%.0f\t%.0f\t%.0f\t%.0f\t%.0f\t%.0f\t%.0f\t%s\t%s\t%s\t%s\t%s\t%s\t%.6f\t%.6f\t%.6f\t%.4f\t%.2f\t%s\n", \
                    workload, mode, opt, route, NR, \
                    cm_med, cm[1], cm[NR], \
                    cr_med, cr[1], cr[NR], \
                    l1d_med, l1d[1], l1d[NR], \
                    l1i_med, l1i[1], l1i[NR], \
                    ins_med, ins[1], ins[NR], \
                    cyc_med, cyc[1], cyc[NR], \
                    llcl_med, llcl_min, llcl_max, \
                    llcm_med, llcm_min, llcm_max, \
                    mpki_med, (ins_med > 0 ? l1d_med * 1000.0 / ins_med : 0), \
                    (ins_med > 0 ? l1i_med * 1000.0 / ins_med : 0), \
                    (cyc_med > 0 ? ins_med / cyc_med : 0), cov_min, status
            }
        ' "$_bccm_samples" >> "$BENCH_COMPILER_CACHE_WORKDIR/compiler-cache-summary.tsv" || return 1
    else
        bench_compiler_cache_write_empty_summary failed \
            "$_bccm_workload" "$_bccm_mode" "$_bccm_opt" "$_bccm_route" \
            >> "$BENCH_COMPILER_CACHE_WORKDIR/compiler-cache-summary.tsv"
    fi
    [ "$_bccm_all_ok" -eq 1 ]
}

# bench_compiler_cache_compare BASE_SUMMARY CAND_SUMMARY OUT_TSV
#   Per workload/mode/opt/route cache-miss comparison. target_10x is yes only
#   for ratio <= 0.10 against a positive baseline; missing and unavailable rows
#   are named explicitly.
bench_compiler_cache_compare() {
    _bccmp_base=$1
    _bccmp_cand=$2
    _bccmp_out=$3
    if [ ! -s "$_bccmp_base" ]; then
        printf 'compiler-cache-compare: %s: empty or missing summary\n' "$_bccmp_base" >&2
        return 1
    fi
    if [ ! -s "$_bccmp_cand" ]; then
        printf 'compiler-cache-compare: %s: empty or missing summary\n' "$_bccmp_cand" >&2
        return 1
    fi
    LC_ALL=C awk -F '\t' -v OFS='\t' '
        function fail(message) {
            print "compiler-cache-compare: " message > "/dev/stderr"
            invalid = 1
            exit 1
        }
        FNR == 1 {
            file_index++
            for (i = 1; i <= NF; i++) {
                if ($i == "workload") col[file_index, "workload"] = i
                else if ($i == "mode") col[file_index, "mode"] = i
                else if ($i == "opt_level") col[file_index, "opt_level"] = i
                else if ($i == "stdlib_route") col[file_index, "stdlib_route"] = i
                else if ($i == "median_cache_misses_u") col[file_index, "cache"] = i
                else if ($i == "status") col[file_index, "status"] = i
            }
            if (!col[file_index, "workload"] || !col[file_index, "cache"] || !col[file_index, "status"])
                fail(ARGV[file_index] ": missing workload/median_cache_misses_u/status header")
            next
        }
        {
            key = $col[file_index, "workload"] SUBSEP \
                $(col[file_index, "mode"] ? col[file_index, "mode"] : col[file_index, "workload"]) SUBSEP \
                $(col[file_index, "opt_level"] ? col[file_index, "opt_level"] : col[file_index, "workload"]) SUBSEP \
                $(col[file_index, "stdlib_route"] ? col[file_index, "stdlib_route"] : col[file_index, "workload"])
            if (!(key in seen)) { seen[key] = 1; order[++count] = key }
            value = $col[file_index, "cache"]
            state = $col[file_index, "status"]
            if (file_index == 1) { base[key] = value; base_status[key] = state }
            else { cand[key] = value; cand_status[key] = state }
        }
        END {
            if (invalid) exit 1
            if (file_index != 2) {
                print "compiler-cache-compare: expected two non-empty summary files" > "/dev/stderr"
                exit 1
            }
            print "workload", "mode", "opt_level", "stdlib_route", \
                "base_cache_misses_u", "candidate_cache_misses_u", \
                "cand_over_base", "target_10x", "regression", "status"
            for (i = 1; i <= count; i++) {
                key = order[i]
                split(key, fields, SUBSEP)
                b = (key in base) ? base[key] : ""
                c = (key in cand) ? cand[key] : ""
                bs = (key in base_status) ? base_status[key] : ""
                cs = (key in cand_status) ? cand_status[key] : ""
                ratio = "n/a"; target = "no"; regression = "no"; status = "ok"
                if (bs == "") status = "missing-base"
                else if (bs == "unavailable") status = "unavailable-base"
                else if (bs != "ok") status = "not-ok-base"
                else if (b !~ /^[0-9]+$/) status = "unavailable-base"
                else if (cs == "") status = "missing-candidate"
                else if (cs == "unavailable") status = "unavailable-candidate"
                else if (cs != "ok") status = "not-ok-candidate"
                else if (c !~ /^[0-9]+$/) status = "unavailable-candidate"
                else if (b + 0 <= 0) status = "zero-baseline"
                else {
                    r = (c + 0.0) / (b + 0.0)
                    ratio = sprintf("%.6f", r)
                    if (r <= 0.10) { target = "yes"; status = "target-10x" }
                    else if (r > 1.0) { regression = "yes"; status = "regression" }
                }
                print fields[1], fields[2], fields[3], fields[4], \
                    (b == "" ? "n/a" : b), (c == "" ? "n/a" : c), \
                    ratio, target, regression, status
            }
        }
    ' "$_bccmp_base" "$_bccmp_cand" > "$_bccmp_out"
}

bench_compiler_cache_self_test() {
    _bccst_dir=$1
    _bccst_root=${ROOT:-$PWD}
    if [ ! -f "$_bccst_root/scripts/check-compiler-cache-coverage.sh" ]; then
        _bccst_root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
    fi
    _bccst_tab=$(printf '\t')
    mkdir -p "$_bccst_dir"
    _bccst_sample="$_bccst_dir/compiler-six.stat"
    cat <<'EOF2' > "$_bccst_sample"
100;;cache-misses:u;13150;100.00;;
500;;cache-references:u;13150;100.00;;
30;;L1-dcache-load-misses:u;13150;100.00;;
10;;L1-icache-load-misses:u;13150;100.00;;
2500;;instructions:u;13150;100.00;;
1000;;cycles:u;13150;100.00;;
EOF2
    _bccst_got=$(bench_cycles_parse "$BENCH_COMPILER_CACHE_EVENTS" "$_bccst_sample") ||
        fail "compiler-cache parse rejected a valid 6-event sample"
    [ "$_bccst_got" = "100${_bccst_tab}500${_bccst_tab}30${_bccst_tab}10${_bccst_tab}2500${_bccst_tab}1000" ] ||
        fail "unexpected compiler-cache parse output: $_bccst_got"

    cat <<'EOF2' > "$_bccst_dir/compiler-g1.stat"
100;;cache-misses:u;13150;100.00;;
500;;cache-references:u;13150;100.00;;
2500;;instructions:u;13150;100.00;;
EOF2
    cat <<'EOF2' > "$_bccst_dir/compiler-g2.stat"
30;;L1-dcache-load-misses:u;13150;100.00;;
10;;L1-icache-load-misses:u;13150;100.00;;
1000;;cycles:u;13150;100.00;;
EOF2
    _bccst_got=$(bench_cycles_parse "$BENCH_COMPILER_CACHE_EVENTS" \
        "$_bccst_dir/compiler-g1.stat" "$_bccst_dir/compiler-g2.stat") ||
        fail "compiler-cache split-group merge rejected"
    [ "$_bccst_got" = "100${_bccst_tab}500${_bccst_tab}30${_bccst_tab}10${_bccst_tab}2500${_bccst_tab}1000" ] ||
        fail "unexpected compiler-cache split merge output: $_bccst_got"

    sed 's/^30;;L1-dcache-load-misses:u;13150;100.00;;/30;;L1-dcache-load-misses:u;13150;82.00;;/' \
        "$_bccst_sample" > "$_bccst_dir/compiler-partial.stat"
    if bench_cycles_parse "$BENCH_COMPILER_CACHE_EVENTS" "$_bccst_dir/compiler-partial.stat" >/dev/null; then
        fail "compiler-cache <100% coverage accepted"
    fi
    sed 's/^500;;cache-references:u;13150;100.00;;/<not supported>;;cache-references:u;0;0.00;;/' \
        "$_bccst_sample" > "$_bccst_dir/compiler-not-supported.stat"
    if bench_cycles_parse "$BENCH_COMPILER_CACHE_EVENTS" "$_bccst_dir/compiler-not-supported.stat" >/dev/null; then
        fail "compiler-cache <not supported> accepted"
    fi

    cat <<'EOF2' > "$_bccst_dir/fake-compiler-perf-template"
#!/bin/sh
if [ "${1:-}" = --version ]; then
    printf 'fake perf 1\n'
    exit 0
fi
name=${0##*/}
llc=0
case "$name" in
    *-llc)
        llc=1
        name=${name%-llc}
        ;;
esac
max=${name##*-}
out=
events=
while [ "$#" -gt 0 ]; do
    case "$1" in
        -o) out=$2; shift 2 ;;
        -e) events=$2; shift 2 ;;
        --) shift; break ;;
        *) shift ;;
    esac
done
case "$events" in
    LLC-loads:u | LLC-load-misses:u)
        if [ "$llc" -eq 0 ]; then
            printf '# not supported\n' > "$out"
            exit 1
        fi
        ;;
esac
status=0
"$@" || status=$?
count=0
rem=$events
while [ -n "$rem" ]; do
    count=$((count + 1))
    case "$rem" in
        *,*) rem=${rem#*,} ;;
        *) rem= ;;
    esac
done
pct=100.00
if [ "$count" -gt "$max" ]; then pct=82.00; fi
{
    printf '# fake perf stat\n\n'
    rem=$events
    while [ -n "$rem" ]; do
        case "$rem" in
            *,*) ev=${rem%%,*}; rem=${rem#*,} ;;
            *) ev=$rem; rem= ;;
        esac
        case "$ev" in
            cache-misses:u) val=100 ;;
            cache-references:u) val=500 ;;
            L1-dcache-load-misses:u) val=30 ;;
            L1-icache-load-misses:u) val=10 ;;
            instructions:u) val=2500 ;;
            cycles:u) val=1000 ;;
            LLC-loads:u) val=40 ;;
            LLC-load-misses:u) val=8 ;;
            *) val=1 ;;
        esac
        printf '%s;;%s;13150;%s;;\n' "$val" "$ev" "$pct"
    done
} > "$out"
exit "$status"
EOF2
    cp "$_bccst_dir/fake-compiler-perf-template" "$_bccst_dir/fake-compiler-perf-6"
    cp "$_bccst_dir/fake-compiler-perf-template" "$_bccst_dir/fake-compiler-perf-3"
    cp "$_bccst_dir/fake-compiler-perf-template" "$_bccst_dir/fake-compiler-perf-3-llc"
    chmod +x "$_bccst_dir/fake-compiler-perf-6" "$_bccst_dir/fake-compiler-perf-3" \
        "$_bccst_dir/fake-compiler-perf-3-llc"
    printf '#!/bin/sh\nprintf "ok\\n"\n' > "$_bccst_dir/fake-compiler-bin"
    chmod +x "$_bccst_dir/fake-compiler-bin"

    BENCH_COMPILER_CACHE_PERF_OVERRIDE="$_bccst_dir/fake-compiler-perf-3"
    bench_compiler_cache_init "$_bccst_dir/available" "$_bccst_dir/fake-compiler-bin" ||
        fail "compiler-cache init failed with a usable fake perf"
    [ "$BENCH_COMPILER_CACHE_AVAILABLE" -eq 1 ] || fail "compiler-cache init did not mark fake perf available"
    [ "$BENCH_COMPILER_CACHE_GROUPS" = 'cache-misses:u,cache-references:u,instructions:u;L1-dcache-load-misses:u,L1-icache-load-misses:u,cycles:u' ] ||
        fail "compiler-cache split-group selection chose: $BENCH_COMPILER_CACHE_GROUPS"
    [ "$(awk -F '\t' '$1 == "llc_loads_u" {print $2}' "$_bccst_dir/available/compiler-cache-metadata.tsv")" = unsupported ] ||
        fail "unsupported LLC-loads was not preserved"
    [ "$(awk -F '\t' '$1 == "llc_load_misses_u" {print $2}' "$_bccst_dir/available/compiler-cache-metadata.tsv")" = unsupported ] ||
        fail "unsupported LLC-load-misses was not preserved"
    bench_compiler_cache_measure cache-demo build 1 stdlib 2 "$_bccst_dir/fake-compiler-bin" ||
        fail "compiler-cache measure failed with fake perf"
    awk -F '\t' '
        NR > 1 && $5 == NR - 1 && $6 == "ok" && $7 == 100 && $8 == 500 && $9 == 30 && $10 == 10 &&
            $11 == 2500 && $12 == 1000 && $13 == "n/a" && $14 == "n/a" &&
            $15 == "100.00" && $16 == "40.000000" && $17 ~ /^[0-9.]+$/ && $18 ~ /^[0-9]+$/ { ok++ }
        END { exit (NR == 3 && ok == 2) ? 0 : 1 }
    ' "$_bccst_dir/available/compiler-cache-runs.tsv" ||
        fail "compiler-cache two-run rows are missing counts, n/a LLC, coverage or mpki"
    awk -F '\t' '
        NR > 1 && $1 == "cache-demo" && $5 == 2 && $6 == 100 && $24 == "n/a" && $27 == "n/a" &&
            $30 == "40.000000" && $34 == "100.00" && $35 == "ok" { ok = 1 }
        END { exit ok ? 0 : 1 }
    ' "$_bccst_dir/available/compiler-cache-summary.tsv" ||
        fail "compiler-cache two-run summary row is missing median/n-a/status fields"

    BENCH_COMPILER_CACHE_PERF_OVERRIDE="$_bccst_dir/fake-compiler-perf-3-llc"
    bench_compiler_cache_init "$_bccst_dir/available-llc" "$_bccst_dir/fake-compiler-bin" ||
        fail "compiler-cache init failed with an LLC-capable fake perf"
    [ "$BENCH_COMPILER_CACHE_LLC_LOADS" = supported ] ||
        fail "LLC-loads support was not detected"
    [ "$BENCH_COMPILER_CACHE_LLC_MISSES" = supported ] ||
        fail "LLC-load-misses support was not detected"
    bench_compiler_cache_measure cache-llc build 1 stdlib 2 "$_bccst_dir/fake-compiler-bin" ||
        fail "compiler-cache measure failed on an LLC-capable host"
    awk -F '\t' '
        NR > 1 && $5 == NR - 1 && $6 == "ok" && $13 == 40 && $14 == 8 { ok++ }
        END { exit (NR == 3 && ok == 2) ? 0 : 1 }
    ' "$_bccst_dir/available-llc/compiler-cache-runs.tsv" ||
        fail "LLC-capable compiler-cache runs did not record LLC loads/misses"
    awk -F '\t' '
        NR > 1 && $1 == "cache-llc" && $5 == 2 && $24 == 40 && $25 == 40 && $26 == 40 &&
            $27 == 8 && $28 == 8 && $29 == 8 && $35 == "ok" { ok = 1 }
        END { exit ok ? 0 : 1 }
    ' "$_bccst_dir/available-llc/compiler-cache-summary.tsv" ||
        fail "LLC-capable compiler-cache summary did not record LLC medians"

    cat <<'EOF2' > "$_bccst_dir/fake-excl-bin"
#!/bin/sh
if [ -e "$1" ]; then
    printf 'EEXIST: %s\n' "$1" >&2
    exit 1
fi
printf 'linked\n' > "$1"
EOF2
    chmod +x "$_bccst_dir/fake-excl-bin"
    _bccst_excl_out="$_bccst_dir/excl-out.bin"
    printf 'stale\n' > "$_bccst_excl_out"
    BENCH_COMPILER_CACHE_PERF_OVERRIDE="$_bccst_dir/fake-compiler-perf-3-llc"
    bench_compiler_cache_init "$_bccst_dir/available-clean" "$_bccst_dir/fake-excl-bin" ||
        fail "compiler-cache init failed for O_EXCL clean-path test"
    BENCH_COMPILER_CACHE_CLEAN_PATH="$_bccst_excl_out"
    _bccst_excl_status=0
    bench_compiler_cache_measure cache-excl link link native 2 \
        "$_bccst_dir/fake-excl-bin" "$_bccst_excl_out" || _bccst_excl_status=$?
    BENCH_COMPILER_CACHE_CLEAN_PATH=
    [ "$_bccst_excl_status" -eq 0 ] ||
        fail "compiler-cache measure failed with BENCH_COMPILER_CACHE_CLEAN_PATH on multi-run O_EXCL output"
    [ -s "$_bccst_excl_out" ] || fail "O_EXCL clean-path test did not leave final output file"
    awk -F '\t' '
        NR > 1 && $1 == "cache-excl" && $5 == NR - 1 && $6 == "ok" && $7 == 100 && $13 == 40 && $14 == 8 { ok++ }
        END { exit (NR == 3 && ok == 2) ? 0 : 1 }
    ' "$_bccst_dir/available-clean/compiler-cache-runs.tsv" ||
        fail "O_EXCL clean-path two-run rows mismatch"
    awk -F '\t' '
        NR > 1 && $1 == "cache-excl" && $5 == 2 && $6 == 100 && $24 == 40 && $27 == 8 && $35 == "ok" { ok = 1 }
        END { exit ok ? 0 : 1 }
    ' "$_bccst_dir/available-clean/compiler-cache-summary.tsv" ||
        fail "O_EXCL clean-path summary row mismatch"
    if bench_compiler_cache_measure cache-excl-uncleaned link link native 2 \
        "$_bccst_dir/fake-excl-bin" "$_bccst_excl_out" 2>/dev/null; then
        fail "O_EXCL simulator unexpectedly succeeded without BENCH_COMPILER_CACHE_CLEAN_PATH"
    fi

    BENCH_COMPILER_CACHE_PERF_OVERRIDE="$_bccst_dir/fake-compiler-perf-6"
    bench_compiler_cache_init "$_bccst_dir/available6" "$_bccst_dir/fake-compiler-bin" ||
        fail "compiler-cache init failed with a 6-PMC fake perf"
    [ "$BENCH_COMPILER_CACHE_GROUPS" = "$BENCH_COMPILER_CACHE_EVENTS" ] ||
        fail "compiler-cache 6-PMC host did not choose one group: $BENCH_COMPILER_CACHE_GROUPS"

    BENCH_COMPILER_CACHE_PERF_OVERRIDE=/nonexistent
    bench_compiler_cache_init "$_bccst_dir/unavailable" "$_bccst_dir/fake-compiler-bin" ||
        fail "compiler-cache unavailable init returned nonzero"
    unset BENCH_COMPILER_CACHE_PERF_OVERRIDE
    [ "$BENCH_COMPILER_CACHE_AVAILABLE" -eq 0 ] || fail "compiler-cache marked absent perf available"
    [ "$(awk -F '\t' '$1 == "status" {print $2}' "$_bccst_dir/unavailable/compiler-cache-metadata.tsv")" = unavailable ] ||
        fail "compiler-cache unavailable metadata status"
    bench_compiler_cache_measure cache-off build 1 stdlib 1 "$_bccst_dir/fake-compiler-bin" ||
        fail "compiler-cache unavailable measure returned nonzero"
    awk -F '\t' '
        NR > 1 && $6 == "unavailable" && $7 == "n/a" && $12 == "n/a" && $13 == "n/a" && $14 == "n/a" { ok = 1 }
        END { exit ok ? 0 : 1 }
    ' "$_bccst_dir/unavailable/compiler-cache-runs.tsv" ||
        fail "compiler-cache unavailable run row used a zero or a count"
    awk -F '\t' 'NR > 1 && $35 == "unavailable" { ok = 1 } END { exit ok ? 0 : 1 }' \
        "$_bccst_dir/unavailable/compiler-cache-summary.tsv" ||
        fail "compiler-cache unavailable summary status"

    _bccst_base="$_bccst_dir/base-summary.tsv"
    _bccst_cand="$_bccst_dir/candidate-summary.tsv"
    printf 'workload\tmode\topt_level\tstdlib_route\tmedian_cache_misses_u\tstatus\n' > "$_bccst_base"
    printf 'w1\tdefault\t1\tstdlib\t1000\tok\n' >> "$_bccst_base"
    printf 'w2\tdefault\t1\tstdlib\t500\tok\n' >> "$_bccst_base"
    printf 'w3\tdefault\t1\tstdlib\tn/a\tunavailable\n' >> "$_bccst_base"
    printf 'w5\tdefault\t1\tstdlib\t50\tok\n' >> "$_bccst_base"
    printf 'w6\tdefault\t1\tstdlib\t0\tok\n' >> "$_bccst_base"
    printf 'w7\tdefault\t1\tstdlib\t1000\tfailed\n' >> "$_bccst_base"
    printf 'w8\tdefault\t1\tstdlib\t1000\tok\n' >> "$_bccst_base"
    printf 'w9\tdefault\t1\tstdlib\tn/a\tfailed\n' >> "$_bccst_base"
    printf 'w10\tdefault\t1\tstdlib\t1000\tok\n' >> "$_bccst_base"
    printf 'workload\tmode\topt_level\tstdlib_route\tmedian_cache_misses_u\tstatus\n' > "$_bccst_cand"
    printf 'w1\tdefault\t1\tstdlib\t100\tok\n' >> "$_bccst_cand"
    printf 'w2\tdefault\t1\tstdlib\t2000\tok\n' >> "$_bccst_cand"
    printf 'w3\tdefault\t1\tstdlib\tn/a\tunavailable\n' >> "$_bccst_cand"
    printf 'w4\tdefault\t1\tstdlib\t10\tok\n' >> "$_bccst_cand"
    printf 'w6\tdefault\t1\tstdlib\t10\tok\n' >> "$_bccst_cand"
    printf 'w7\tdefault\t1\tstdlib\t10\tok\n' >> "$_bccst_cand"
    printf 'w8\tdefault\t1\tstdlib\t10\tfailed\n' >> "$_bccst_cand"
    printf 'w9\tdefault\t1\tstdlib\t10\tok\n' >> "$_bccst_cand"
    printf 'w10\tdefault\t1\tstdlib\tn/a\tfailed\n' >> "$_bccst_cand"
    bench_compiler_cache_compare "$_bccst_base" "$_bccst_cand" "$_bccst_dir/compare.tsv" ||
        fail "compiler-cache compare failed"
    awk -F '\t' '
        NR == 1 && $1 == "workload" && $7 == "cand_over_base" && $8 == "target_10x" && $9 == "regression" { hdr = 1 }
        $1 == "w1" && $7 == "0.100000" && $8 == "yes" && $9 == "no" && $10 == "target-10x" { w1 = 1 }
        $1 == "w2" && $7 == "4.000000" && $8 == "no" && $9 == "yes" && $10 == "regression" { w2 = 1 }
        $1 == "w3" && $10 == "unavailable-base" { w3 = 1 }
        $1 == "w4" && $10 == "missing-base" { w4 = 1 }
        $1 == "w5" && $10 == "missing-candidate" { w5 = 1 }
        $1 == "w6" && $10 == "zero-baseline" { w6 = 1 }
        $1 == "w7" && $7 == "n/a" && $8 == "no" && $9 == "no" && $10 == "not-ok-base" { w7 = 1 }
        $1 == "w8" && $7 == "n/a" && $8 == "no" && $9 == "no" && $10 == "not-ok-candidate" { w8 = 1 }
        $1 == "w9" && $7 == "n/a" && $8 == "no" && $9 == "no" && $10 == "not-ok-base" { w9 = 1 }
        $1 == "w10" && $7 == "n/a" && $8 == "no" && $9 == "no" && $10 == "not-ok-candidate" { w10 = 1 }
        END { exit (hdr && w1 && w2 && w3 && w4 && w5 && w6 && w7 && w8 && w9 && w10) ? 0 : 1 }
    ' "$_bccst_dir/compare.tsv" || fail "compiler-cache compare rows mismatch"
    printf 'workload\tmode\topt_level\tstdlib_route\tcache_misses_u\tstate\n' \
        > "$_bccst_dir/bad-candidate-summary.tsv"
    if bench_compiler_cache_compare "$_bccst_base" "$_bccst_dir/bad-candidate-summary.tsv" \
        "$_bccst_dir/compare-bad.tsv" 2>/dev/null; then
        fail "compiler-cache compare accepted a candidate summary without a status header"
    fi
    : > "$_bccst_dir/empty-summary.tsv"
    if bench_compiler_cache_compare "$_bccst_dir/empty-summary.tsv" "$_bccst_cand" \
        "$_bccst_dir/compare-empty-base.tsv" 2>/dev/null; then
        fail "compiler-cache compare accepted a 0-byte base summary"
    fi
    if bench_compiler_cache_compare "$_bccst_base" "$_bccst_dir/empty-summary.tsv" \
        "$_bccst_dir/compare-empty-cand.tsv" 2>/dev/null; then
        fail "compiler-cache compare accepted a 0-byte candidate summary"
    fi

    _bccst_check="$_bccst_root/scripts/check-compiler-cache-coverage.sh"
    [ -f "$_bccst_check" ] || fail "missing compiler-cache coverage checker: $_bccst_check"
    sh "$_bccst_check" >/dev/null || fail "compiler-cache coverage checker rejected the checked-in registry"
    mkdir -p "$_bccst_dir/coverage-scripts"
    printf '#!/bin/sh\n' > "$_bccst_dir/coverage-scripts/bench-unregistered.sh"
    if sh "$_bccst_check" --scripts-dir "$_bccst_dir/coverage-scripts" >/dev/null 2>&1; then
        fail "compiler-cache coverage checker accepted an unregistered script"
    fi
    echo "[bench-cycles] compiler cache-miss parser, LLC, unavailable and compare self-tests passed"
}

bench_cycles_self_test() (
    WORKDIR="$1/cycle-self-test"
    case "$WORKDIR" in
        /*) ;;
        *) WORKDIR="$PWD/$WORKDIR" ;;
    esac
    rm -rf "$WORKDIR"
    mkdir -p "$WORKDIR/logs"
    _bcst_tab=$(printf '\t')

    # 1. Valid 6-event single-file parse.
    _bcst_file="$WORKDIR/sample6.stat"
    cat <<'EOF' > "$_bcst_file"
# perf stat

1000;;cycles:u;13150;100.00;;
2500;;instructions:u;13150;100.00;;
400;;branches:u;13150;100.00;;
20;;branch-misses:u;13150;100.00;;
30;;L1-dcache-load-misses:u;13150;100.00;;
10;;L1-icache-load-misses:u;13150;100.00;;
EOF
    _bcst_got=$(bench_cycles_parse "$BENCH_CYCLES_EVENTS" "$_bcst_file") ||
        fail "valid 6-event sample rejected"
    [ "$_bcst_got" = "1000${_bcst_tab}2500${_bcst_tab}400${_bcst_tab}20${_bcst_tab}30${_bcst_tab}10" ] ||
        fail "unexpected 6-event parse output: $_bcst_got"

    # 2. Zero branch/miss counts are valid; zero cycles or instructions are not.
    cat <<'EOF' > "$_bcst_file"
1000;;cycles:u;13150;100.00;;
2000;;instructions:u;13150;100.00;;
0;;branches:u;13150;100.00;;
0;;branch-misses:u;13150;100.00;;
0;;L1-dcache-load-misses:u;13150;100.00;;
0;;L1-icache-load-misses:u;13150;100.00;;
EOF
    _bcst_got=$(bench_cycles_parse "$BENCH_CYCLES_EVENTS" "$_bcst_file") ||
        fail "zero-miss sample rejected"
    [ "$_bcst_got" = "1000${_bcst_tab}2000${_bcst_tab}0${_bcst_tab}0${_bcst_tab}0${_bcst_tab}0" ] ||
        fail "unexpected zero-miss parse output: $_bcst_got"

    for _bcst_bad in \
        '0;;cycles:u;13150;100.00;;|2000;;instructions:u;13150;100.00;;|0;;branches:u;13150;100.00;;|0;;branch-misses:u;13150;100.00;;|0;;L1-dcache-load-misses:u;13150;100.00;;|0;;L1-icache-load-misses:u;13150;100.00;;' \
        '1000;;cycles:u;13150;100.00;;|0;;instructions:u;13150;100.00;;|0;;branches:u;13150;100.00;;|0;;branch-misses:u;13150;100.00;;|0;;L1-dcache-load-misses:u;13150;100.00;;|0;;L1-icache-load-misses:u;13150;100.00;;' \
        '1000;;cycles:u;13150;82.00;;|2000;;instructions:u;13150;100.00;;|10;;branches:u;13150;100.00;;|1;;branch-misses:u;13150;100.00;;|2;;L1-dcache-load-misses:u;13150;100.00;;|3;;L1-icache-load-misses:u;13150;100.00;;' \
        '1000;;cycles:u;13150;100.00;;|2000;;instructions:u;13150;100.00;;|10;;branches:u;13150;100.00;;|1;;branch-misses:u;13150;100.00;;|2;;L1-dcache-load-misses:u;13150;85.00;;|3;;L1-icache-load-misses:u;13150;100.00;;' \
        '1000;;cycles:u;13150;100.00;;|2000;;instructions:u;13150;100.00;;|10;;branches:u;13150;100.00;;|1;;branch-misses:u;13150;100.00;;|2;;L1-dcache-load-misses:u;13150;100.00;;|<not counted>;;L1-icache-load-misses:u;0;0.00;;' \
        '1000;;cycles:u;13150;100.00;;|2000;;instructions:u;13150;100.00;;|10;;branches:u;13150;100.00;;|1;;branch-misses:u;13150;100.00;;|2;;L1-dcache-load-misses:u;13150;100.00;;' \
        '1000;;cycles:u;13150;100.00;;|1000;;cycles:u;13150;100.00;;|2000;;instructions:u;13150;100.00;;|10;;branches:u;13150;100.00;;|1;;branch-misses:u;13150;100.00;;|2;;L1-dcache-load-misses:u;13150;100.00;;|3;;L1-icache-load-misses:u;13150;100.00;;'
    do
        printf '%s\n' "$_bcst_bad" | tr '|' '\n' > "$_bcst_file"
        if bench_cycles_parse "$BENCH_CYCLES_EVENTS" "$_bcst_file" >/dev/null; then
            fail "invalid 6-event sample accepted: $_bcst_bad"
        fi
    done

    # 3. Split-group merge (5+1 and 3+3 reordering), duplicate & mux rejection.
    cat <<'EOF' > "$WORKDIR/g5.stat"
1000;;cycles:u;13150;100.00;;
2500;;instructions:u;13150;100.00;;
400;;branches:u;13150;100.00;;
20;;branch-misses:u;13150;100.00;;
30;;L1-dcache-load-misses:u;13150;100.00;;
EOF
    printf '10;;L1-icache-load-misses:u;13150;100.00;;\n' > "$WORKDIR/g1.stat"
    _bcst_got=$(bench_cycles_parse "$BENCH_CYCLES_EVENTS" "$WORKDIR/g5.stat" "$WORKDIR/g1.stat") ||
        fail "5+1 split-group merge rejected"
    [ "$_bcst_got" = "1000${_bcst_tab}2500${_bcst_tab}400${_bcst_tab}20${_bcst_tab}30${_bcst_tab}10" ] ||
        fail "unexpected 5+1 merge output: $_bcst_got"

    cat <<'EOF' > "$WORKDIR/g3a.stat"
1000;;cycles:u;13150;100.00;;
2500;;instructions:u;13150;100.00;;
30;;L1-dcache-load-misses:u;13150;100.00;;
EOF
    cat <<'EOF' > "$WORKDIR/g3b.stat"
400;;branches:u;13150;100.00;;
20;;branch-misses:u;13150;100.00;;
10;;L1-icache-load-misses:u;13150;100.00;;
EOF
    _bcst_got=$(bench_cycles_parse "$BENCH_CYCLES_EVENTS" "$WORKDIR/g3a.stat" "$WORKDIR/g3b.stat") ||
        fail "3+3 split-group merge rejected"
    [ "$_bcst_got" = "1000${_bcst_tab}2500${_bcst_tab}400${_bcst_tab}20${_bcst_tab}30${_bcst_tab}10" ] ||
        fail "unexpected 3+3 merge output: $_bcst_got"

    printf '10;;L1-icache-load-misses:u;13150;82.00;;\n' > "$WORKDIR/g1-mux.stat"
    if bench_cycles_parse "$BENCH_CYCLES_EVENTS" "$WORKDIR/g5.stat" "$WORKDIR/g1-mux.stat" >/dev/null; then
        fail "multiplexed split-group merge accepted"
    fi
    printf '1000;;cycles:u;13150;100.00;;\n10;;L1-icache-load-misses:u;13150;100.00;;\n' > "$WORKDIR/g1-dup.stat"
    if bench_cycles_parse "$BENCH_CYCLES_EVENTS" "$WORKDIR/g5.stat" "$WORKDIR/g1-dup.stat" >/dev/null; then
        fail "duplicate event across split groups accepted"
    fi

    # 4. Fallback probing (6-in-1 -> 5+1 -> 3+3 -> 2+2+2 -> 1x6) and split measure.
    cat <<'EOF' > "$WORKDIR/fake-perf-template"
#!/bin/sh
max=${0##*-}
out=
events=
while [ "$#" -gt 0 ]; do
    case "$1" in
        -o) out=$2; shift 2 ;;
        -e) events=$2; shift 2 ;;
        --) shift; break ;;
        *) shift ;;
    esac
done
status=0
"$@" || status=$?
count=0
rem=$events
while [ -n "$rem" ]; do
    count=$((count + 1))
    case "$rem" in
        *,*) rem=${rem#*,} ;;
        *) rem= ;;
    esac
done
pct=100.00
if [ "$count" -gt "$max" ]; then pct=82.00; fi
{
    printf '# fake perf stat\n\n'
    rem=$events
    while [ -n "$rem" ]; do
        case "$rem" in
            *,*) ev=${rem%%,*}; rem=${rem#*,} ;;
            *) ev=$rem; rem= ;;
        esac
        case "$ev" in
            cycles:u) val=1000 ;;
            instructions:u) val=2500 ;;
            branches:u) val=500 ;;
            branch-misses:u) val=25 ;;
            L1-dcache-load-misses:u) val=40 ;;
            L1-icache-load-misses:u) val=10 ;;
            *) val=1 ;;
        esac
        printf '%s;;%s;13150;%s;;\n' "$val" "$ev" "$pct"
    done
} > "$out"
exit "$status"
EOF
    chmod +x "$WORKDIR/fake-perf-template"
    printf '#!/bin/sh\nprintf "ok\\n"\n' > "$WORKDIR/fake-bin"
    chmod +x "$WORKDIR/fake-bin"

    for _bcst_cap in 6 5 3 2 1; do
        cp "$WORKDIR/fake-perf-template" "$WORKDIR/fake-perf-$_bcst_cap"
        chmod +x "$WORKDIR/fake-perf-$_bcst_cap"
    done
    BENCH_PERF="$WORKDIR/fake-perf-6"
    bench_cycles_select_groups "$WORKDIR/logs/probe6" "$WORKDIR/fake-bin" || fail "6-in-1 probe failed"
    [ "$BENCH_CYCLES_GROUPS" = "$BENCH_CYCLES_EVENTS" ] || fail "6-PMC host did not choose 6-in-1: $BENCH_CYCLES_GROUPS"

    BENCH_PERF="$WORKDIR/fake-perf-5"
    bench_cycles_select_groups "$WORKDIR/logs/probe5" "$WORKDIR/fake-bin" || fail "5+1 probe failed"
    [ "$BENCH_CYCLES_GROUPS" = 'cycles:u,instructions:u,branches:u,branch-misses:u,L1-dcache-load-misses:u;L1-icache-load-misses:u' ] ||
        fail "5-PMC host did not choose 5+1: $BENCH_CYCLES_GROUPS"

    BENCH_PERF="$WORKDIR/fake-perf-3"
    bench_cycles_select_groups "$WORKDIR/logs/probe3" "$WORKDIR/fake-bin" || fail "3+3 probe failed"
    [ "$BENCH_CYCLES_GROUPS" = 'cycles:u,instructions:u,L1-dcache-load-misses:u;branches:u,branch-misses:u,L1-icache-load-misses:u' ] ||
        fail "3-PMC host did not choose 3+3: $BENCH_CYCLES_GROUPS"

    BENCH_PERF="$WORKDIR/fake-perf-2"
    bench_cycles_select_groups "$WORKDIR/logs/probe2" "$WORKDIR/fake-bin" || fail "2+2+2 probe failed"
    [ "$BENCH_CYCLES_GROUPS" = 'cycles:u,instructions:u;branches:u,branch-misses:u;L1-dcache-load-misses:u,L1-icache-load-misses:u' ] ||
        fail "2-PMC host did not choose 2+2+2: $BENCH_CYCLES_GROUPS"

    BENCH_PERF="$WORKDIR/fake-perf-1"
    bench_cycles_select_groups "$WORKDIR/logs/probe1" "$WORKDIR/fake-bin" || fail "1x6 probe failed"
    [ "$BENCH_CYCLES_GROUPS" = 'cycles:u;instructions:u;branches:u;branch-misses:u;L1-dcache-load-misses:u;L1-icache-load-misses:u' ] ||
        fail "1-PMC host did not choose 1x6: $BENCH_CYCLES_GROUPS"

    # Exercise bench_cycles_measure end-to-end with 5+1 split groups and parity check.
    BENCH_PERF="$WORKDIR/fake-perf-5"
    BENCH_CYCLES_GROUPS='cycles:u,instructions:u,branches:u,branch-misses:u,L1-dcache-load-misses:u;L1-icache-load-misses:u'
    CYCLE_RUNS=2
    printf 'benchmark\tmode\timplementation\trun\tcycles\tinstructions\tbranches\tbranch_misses\tl1d_misses\tl1i_misses\n' \
        > "$WORKDIR/cycle-runs.tsv"
    printf 'benchmark\tmode\timplementation\tmedian_cycles\tmin_cycles\tmax_cycles\truns\tmedian_instructions\tmedian_branches\tmedian_branch_misses\tmedian_l1d_misses\tmedian_l1i_misses\tipc\tbranch_miss_pct\n' \
        > "$WORKDIR/cycle-summary.tsv"
    printf 'ok\n' > "$WORKDIR/expected.stdout"
    : > "$WORKDIR/expected.stderr"
    bench_cycles_measure demo default typelisp 0 "$WORKDIR/expected.stdout" "$WORKDIR/expected.stderr" "$WORKDIR/fake-bin" ||
        fail "5+1 bench_cycles_measure failed"
    awk -F '\t' '
        NR == 2 && $0 == "demo\tdefault\ttypelisp\t1000\t1000\t1000\t2\t2500\t500\t25\t40\t10\t2.5000\t5.0000" { ok = 1 }
        END { exit ok ? 0 : 1 }
    ' "$WORKDIR/cycle-summary.tsv" || fail "unexpected split-group summary row"
    printf 'different\n' > "$WORKDIR/bad.stdout"
    if bench_cycles_measure demo default typelisp 0 "$WORKDIR/bad.stdout" "$WORKDIR/expected.stderr" "$WORKDIR/fake-bin" 2>/dev/null; then
        fail "bench_cycles_measure accepted stdout mismatch"
    fi

    # Exercise --cpu pinning and per-round leg-order rotation (plus mismatch negative controls).
    _bcst_ts_log="$WORKDIR/taskset.log"
    : > "$_bcst_ts_log"
    cat > "$WORKDIR/fake-taskset" <<EOF
#!/bin/sh
if [ "\${1:-}" = "-c" ]; then
    printf '%s\n' "\$2" >> "$_bcst_ts_log"
    shift 2
fi
exec "\$@"
EOF
    chmod +x "$WORKDIR/fake-taskset"
    BENCH_CYCLES_TASKSET="$WORKDIR/fake-taskset"
    CYCLE_RUNS=3
    printf 'benchmark\tmode\timplementation\trun\tcycles\tinstructions\tbranches\tbranch_misses\tl1d_misses\tl1i_misses\n' \
        > "$WORKDIR/cycle-runs.tsv"
    printf 'benchmark\tmode\timplementation\tmedian_cycles\tmin_cycles\tmax_cycles\truns\tmedian_instructions\tmedian_branches\tmedian_branch_misses\tmedian_l1d_misses\tmedian_l1i_misses\tipc\tbranch_miss_pct\n' \
        > "$WORKDIR/cycle-summary.tsv"
    _bcst_legs="$WORKDIR/rotated-legs.tsv"
    printf 'typelisp\t0\t%s\t%s\t%s\t\n' "$WORKDIR/expected.stdout" "$WORKDIR/expected.stderr" "$WORKDIR/fake-bin" > "$_bcst_legs"
    printf 'c\t0\t%s\t%s\t%s\t\n' "$WORKDIR/expected.stdout" "$WORKDIR/expected.stderr" "$WORKDIR/fake-bin" >> "$_bcst_legs"
    printf 'c-scalar\t0\t%s\t%s\t%s\t\n' "$WORKDIR/expected.stdout" "$WORKDIR/expected.stderr" "$WORKDIR/fake-bin" >> "$_bcst_legs"
    printf 'c-o3\t0\t%s\t%s\t%s\t\n' "$WORKDIR/expected.stdout" "$WORKDIR/expected.stderr" "$WORKDIR/fake-bin" >> "$_bcst_legs"
    rm -f "$WORKDIR/logs/cycle-order.tsv"
    bench_cycles_measure_rotated --cpu 0 demo default "$_bcst_legs" ||
        fail "rotated bench_cycles_measure_rotated --cpu 0 failed"
    # 4 legs * 3 rounds = 12 paired raw rows; 4 summary rows.
    [ "$(awk 'END { print NR }' "$WORKDIR/cycle-runs.tsv")" -eq 13 ] ||
        fail "rotated cycle-runs.tsv expected 12 rows + header"
    [ "$(awk 'END { print NR }' "$WORKDIR/cycle-summary.tsv")" -eq 5 ] ||
        fail "rotated cycle-summary.tsv expected 4 rows + header"
    # Verify taskset -c 0 ran for validation + every group (12 * 2 = 24 + 12 validation calls).
    [ "$(grep -c '^0$' "$_bcst_ts_log")" -ge 24 ] ||
        fail "taskset -c 0 was not invoked for all rotated cycle measurements"
    # Verify exact cyclic leg order rotation across rounds 1, 2, 3.
    awk -F '\t' '
        NR > 1 { seq[$3] = seq[$3] (seq[$3] == "" ? "" : ",") $5 }
        END {
            ok = (seq[1] == "typelisp,c,c-scalar,c-o3" &&
                  seq[2] == "c,c-scalar,c-o3,typelisp" &&
                  seq[3] == "c-scalar,c-o3,typelisp,c")
            exit ok ? 0 : 1
        }
    ' "$WORKDIR/logs/cycle-order.tsv" || fail "bench_cycles_measure_rotated did not rotate leg order per round"
    # Negative controls: rotated measurement fails on stdout mismatch, stderr mismatch, or status mismatch.
    printf 'wrong\n' > "$WORKDIR/bad.stderr"
    printf 'c-o3\t0\t%s\t%s\t%s\t\n' "$WORKDIR/bad.stdout" "$WORKDIR/expected.stderr" "$WORKDIR/fake-bin" > "$_bcst_legs.bad-out"
    if bench_cycles_measure_rotated --cpu 0 demo default "$_bcst_legs.bad-out" 2>/dev/null; then
        fail "bench_cycles_measure_rotated accepted stdout mismatch"
    fi
    printf 'c-o3\t0\t%s\t%s\t%s\t\n' "$WORKDIR/expected.stdout" "$WORKDIR/bad.stderr" "$WORKDIR/fake-bin" > "$_bcst_legs.bad-err"
    if bench_cycles_measure_rotated --cpu 0 demo default "$_bcst_legs.bad-err" 2>/dev/null; then
        fail "bench_cycles_measure_rotated accepted stderr mismatch"
    fi
    printf 'c-o3\t1\t%s\t%s\t%s\t\n' "$WORKDIR/expected.stdout" "$WORKDIR/expected.stderr" "$WORKDIR/fake-bin" > "$_bcst_legs.bad-status"
    if bench_cycles_measure_rotated --cpu 0 demo default "$_bcst_legs.bad-status" 2>/dev/null; then
        fail "bench_cycles_measure_rotated accepted exit status mismatch"
    fi
    BENCH_CYCLES_TASKSET=

    # 5. Report self-test: IPC, branch_miss_pct, signed miss deltas, miss ratios (and n/a for ref=0).
    printf '%s\n' \
        'benchmark	mode	implementation	median_cycles	min_cycles	max_cycles	runs	median_instructions	median_branches	median_branch_misses	median_l1d_misses	median_l1i_misses	ipc	branch_miss_pct' \
        'kernel	default	typelisp	100	90	110	5	250	50	5	30	10	2.5000	10.0000' \
        'kernel	default	c-scalar	50	45	55	5	100	40	10	0	20	2.0000	25.0000' \
        'micro	default	typelisp	100	90	110	5	150	0	0	0	0	1.5000	n/a' \
        'micro	default	c-scalar	200	180	220	5	300	10	2	5	0	1.5000	20.0000' \
        'unsupported	avx2	clang	100	90	110	5	200	20	1	1	1	2.0000	5.0000' \
        > "$WORKDIR/cycle-summary.tsv"
    bench_cycles_report kernel >/dev/null
    awk -F '\t' '
        NR == 1 && $1 == "benchmark" && $6 == "ratio_x" && $12 == "ipc_delta" &&
            $17 == "branch_misses_delta" && $18 == "branch_misses_ratio_x" &&
            $21 == "l1d_misses_delta" && $22 == "l1d_misses_ratio_x" &&
            $25 == "l1i_misses_delta" && $26 == "l1i_misses_ratio_x" { hdr = 1 }
        NR == 2 && $1 == "kernel" && $2 == "default" && $3 == "c-scalar" &&
            $4 == 100 && $5 == 50 && $6 == "2.000000" &&
            $7 == 250 && $8 == 100 && $9 == "2.500000" &&
            $10 == "2.5000" && $11 == "2.0000" && $12 == "+0.5000" &&
            $13 == "10.0000" && $14 == "25.0000" &&
            $15 == 5 && $16 == 10 && $17 == "-5" && $18 == "0.500000" &&
            $19 == 30 && $20 == 0 && $21 == "+30" && $22 == "n/a" &&
            $23 == 10 && $24 == 20 && $25 == "-10" && $26 == "0.500000" { row1 = 1 }
        NR == 3 && $1 == "micro" && $6 == "0.500000" &&
            $12 == "+0.0000" && $13 == "n/a" && $14 == "20.0000" &&
            $17 == "-2" && $18 == "0.000000" &&
            $21 == "-5" && $22 == "0.000000" &&
            $25 == "+0" && $26 == "n/a" { row2 = 1 }
        END { exit (NR == 3 && hdr && row1 && row2) ? 0 : 1 }
    ' "$WORKDIR/cycle-ratios.tsv" || fail "cycle-ratios.tsv IPC/miss-delta outputs mismatch"
    awk -F '\t' '
        NR == 1 && $1 == "mode" && $4 == "geomean_cycles_ratio_x" &&
            $7 == "mean_ipc_delta" && $8 == "branch_misses_delta" &&
            $10 == "l1d_misses_delta" && $12 == "l1i_misses_delta" { hdr = 1 }
        NR == 2 && $0 == "default\tc-scalar\t1\t2.000000\t2.500000\t1.250000\t+0.5000\t-5\t0.500000\t+30\tn/a\t-10\t0.500000" { row = 1 }
        END { exit (NR == 2 && hdr && row) ? 0 : 1 }
    ' "$WORKDIR/cycle-geomeans.tsv" || fail "cycle-geomeans.tsv output mismatch"
    echo "[bench-cycles] perf stat 6-event parser, split-group, and report self-tests passed"
    bench_compiler_cache_self_test "$WORKDIR/compiler-cache-self-test"
)
