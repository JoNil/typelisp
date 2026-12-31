#!/usr/bin/env sh
set -eu
# Extract complete retained/inlined AES/GCM bodies and verify structural
# constant-time, completeness, wipe, and verify-before-decrypt contracts.
# The general checks tolerate benign backend shifts. The ticket checks pin the
# instruction paths that reserve and propagate the generation.

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)

usage() {
    echo 'usage: check-crypto-aes-shape.sh --generation <assembly> <target> <opt> <output-dir>' >&2
    echo '       check-crypto-aes-shape.sh <assembly> <fresh-output-dir> <target> <opt> [aes|gcm]' >&2
    exit 2
}

# Check only the allocator. Every path uses the RMW result, with an explicit
# spill/reload at O0/O1 and a callee-saved register at O2.
verify_generation() {
    awk -v target="$2" -v opt="$3" '
    BEGIN {
        symbol = "_tl_stdlib_crypto_secret_stdlib_crypto_secret_next_generation"
        counter = "_tl_stdlib_crypto_secret_stdlib_crypto_secret_secret_generation(%rip)"
        win = target == "windows-x86_64"
        address = win ? "%rcx" : "%rdi"
        increment = win ? "%rdx" : "%rsi"
        one = "movl $1, " (win ? "%edx" : "%esi")
    }
    function reserve(load) {
        return "leaq " counter ", " address "\n" load "\nmovq " increment ", %rax\nlock xaddq %rax, (" address ")\n"
    }
    function reserve_loaded() {
        return "leaq " counter ", " address "\nmovq " increment ", %rax\nlock xaddq %rax, (" address ")\n"
    }
    { sub(/\r$/, "") }
    $0 == symbol ":" { active = 1; bodies++; next }
    active && /^[[:space:]]*\.(size|pushsection|globl)[[:space:]]/ { active = 0; next }
    active {
        sub(/^[[:space:]]+/, "")
        sub(/[[:space:]]+$/, "")
        if ($0 ~ /^[^[:space:]]+:$/) labels[substr($0, 1, length($0) - 1)] = n + 1
        else if ($0 !~ /^(#|;|$)/) code[++n] = $0
    }
    END {
        if (opt == 2) {
            step = reserve(one) "movq %rax, %r15\ntestq %r15, %r15\n"
            want = "pushq %r15\n" step "jne @done\n@retry\n" step "je @retry\n"
            want = want "@done\nmovq %r15, %rax\npopq %r15\nret"
        } else if (opt == 0) {
            # The MIR -O0 stack-only planner stages each increment 1 through its
            # own slot, homes the ticket in one slot that both reservations
            # write and the zero test (against a staged 0) and return read.
            ticket = (win ? 32 : -24) "(%rsp)"
            zero = (win ? 24 : -32) "(%rsp)"
            first = (win ? 48 : -8) "(%rsp)"
            again = (win ? 8 : -48) "(%rsp)"
            save = "movq %rax, %r8\nmovq %r8, " ticket "\n"
            want = "movq $1, " first "\nmovq " first ", " increment "\n" reserve_loaded() save
            want = want "@test\nmovq $0, " zero "\nmovq " ticket ", %r8\ncmpq " zero ", %r8\n"
            want = want "jne @done\nmovq $1, " again "\nmovq " again ", " increment "\n" reserve_loaded()
            want = want save "jmp @test\n@done\nmovq " ticket ", %rax\n"
            want = (win ? "subq $56, %rsp\n" : "") want (win ? "addq $56, %rsp\n" : "") "ret"
        } else {
            ticket = (win ? 16 : -16) "(%rsp)"
            save = "movq %rax, %r8\nmovq %r8, " ticket "\n"
            want = reserve(one) save "@test\ncmpq $0, " ticket "\n"
            retry = reserve(one)
            want = want "jne @done\n" retry save "jmp @test\n@done\nmovq " ticket ", %rax\n"
            want = (win ? "subq $40, %rsp\n" : "") want (win ? "addq $40, %rsp\n" : "") "ret"
        }
        count = split(want, expected, /\n/)
        for (i = 1; i <= count; i++) {
            if (expected[i] ~ /^@/) destinations[expected[i]] = j + 1
            else pattern[++j] = expected[i]
        }
        for (i = 1; i <= j; i++) {
            if (pattern[i] ~ / @/) {
                split(pattern[i], branch, / /)
                split(code[i], actual, / /)
                if (branch[1] == actual[1] && labels[actual[2]] == destinations[branch[2]] &&
                    code[i] == actual[1] " " actual[2]) continue
            } else if (code[i] == pattern[i]) continue
            mismatch = 1
            break
        }
        if (bodies != 1 || n != j || mismatch) {
            print symbol ": invalid atomic ticket reservation or provenance (" target "/opt" opt "): " code[i] > "/dev/stderr"
            exit 1
        }
    }
    ' "$1"
}

# Mutate the emitted allocator itself, leaving the input used by the positive
# check untouched. Exercise the ticket flow into the zero test and the return.
test_generation() {
    verify_generation "$1" "$2" "$3" || return 1
    mkdir -p "$4"
    for mutation in test return; do
        awk -v mutation="$mutation" -v target="$2" '
            /^_tl_stdlib_crypto_secret_stdlib_crypto_secret_next_generation:$/ { active = 1 }
            active && mutation == "test" && /movq %rax, %r(8|15)$/ {
                address = target == "windows-x86_64" ? "%rcx" : "%rdi"
                sub(/%rax/, "(" address ")")
            }
            active && mutation == "return" && /movq (-?[0-9]+\(%rsp\)|%r15), %rax$/ {
                sub(/movq .*%rax$/, "movq $1, %rax")
            }
            active && /^[[:space:]]+ret$/ { active = 0 }
            { print }
        ' "$1" > "$4/$mutation.s"
        if verify_generation "$4/$mutation.s" "$2" "$3" 2> "$4/$mutation.err"; then
            echo "generation $mutation provenance mutation unexpectedly passed" >&2
            return 1
        fi
        grep -Fq 'invalid atomic ticket reservation or provenance' "$4/$mutation.err" || return 1
    done
}

# Windows main is the PE entry and must run the four format-writer registry
# initializers in order, storing each returned table exactly once. O2 folds
# the three identical i64-table initializers onto `states`. No registry call
# or access may appear outside the entry prologue.
verify_win_main_init() {
    [ -f "$1" ] || { echo "missing Windows main body: $1" >&2; return 1; }
    awk -v opt="$2" '
    function fail(msg) {
        print "crypto shape contract violation (windows-x86_64/opt" opt "): main: " msg > "/dev/stderr"
        failed = 1
    }
    BEGIN {
        F = "_tl___global_init_stdlib_format_writer_core_stdlib_format_writer_core_format_writer_registry_"
        R = "_tl_stdlib_format_writer_core_stdlib_format_writer_core_format_writer_registry_"
        expected_n = 0
        if (opt == "2") {
            expected[++expected_n] = "call " F "states"
            expected[++expected_n] = "movq %rax, " R "states(%rip)"
            expected[++expected_n] = "call " F "states"
            expected[++expected_n] = "movq %rax, " R "generations(%rip)"
            expected[++expected_n] = "call " F "states"
            expected[++expected_n] = "movq %rax, " R "addresses(%rip)"
            expected[++expected_n] = "call " F "keys"
            expected[++expected_n] = "movq %rax, " R "keys(%rip)"
        } else {
            expected[++expected_n] = "call " F "states"
            expected[++expected_n] = "movq %rax, " R "states(%rip)"
            expected[++expected_n] = "call " F "generations"
            expected[++expected_n] = "movq %rax, " R "generations(%rip)"
            expected[++expected_n] = "call " F "addresses"
            expected[++expected_n] = "movq %rax, " R "addresses(%rip)"
            expected[++expected_n] = "call " F "keys"
            expected[++expected_n] = "movq %rax, " R "keys(%rip)"
        }
        prologue_open = 1
        pro_n = 0
        ref_n = 0
    }
    {
        line = $0
        sub(/\r$/, "", line)
        sub(/^[[:space:]]+/, "", line)
        sub(/[[:space:]]+$/, "", line)
        if (line ~ /:$/) {
            label = substr(line, 1, length(line) - 1)
            if (label != "main") prologue_open = 0
            next
        }
        if (line == "" || line ~ /^[#;]/ || line ~ /^\./) next
        if (prologue_open) pro[++pro_n] = line
        if (line ~ /format_writer_registry_/) ref[++ref_n] = line
    }
    END {
        if (ref_n != expected_n) {
            fail("Windows global-initializer prologue requires " expected_n " ordered call/store pairs, found " ref_n " registry instructions")
        } else {
            for (i = 1; i <= expected_n; i++) {
                if (ref[i] != expected[i]) {
                    fail("Windows global-initializer prologue registry instruction " i " is `" ref[i] "`, expected `" expected[i] "`")
                    break
                }
            }
        }
        if (pro_n < expected_n) {
            fail("Windows entry prologue is missing the " expected_n " ordered initializer call/store instructions")
        } else {
            start = pro_n - expected_n + 1
            for (i = 1; i <= expected_n; i++) {
                if (pro[start + i - 1] != expected[i]) {
                    fail("Windows entry prologue does not end with the " expected_n " ordered initializer call/store instructions")
                    break
                }
            }
        }
        exit failed
    }
    ' "$1"
}

# The shared copy thunk that `open` and `seal-operation` call at O2 is one
# straight run of fixed-offset XMM moves, none through the stack pointer.
verify_copy_thunk() {
    awk '
    { sub(/\r$/, ""); sub(/^[[:space:]]+/, ""); sub(/[[:space:]]+$/, "") }
    $0 == "tl_copy_chunks_0:" { active = 1; bodies++; next }
    !active { next }
    $0 == "ret" { active = 0; next }
    /\(%rsp\)/ || !/^mov(ups|sd) (-?[0-9]*\(%r[a-z0-9]+\), %xmm[0-9]+|%xmm[0-9]+, -?[0-9]*\(%r[a-z0-9]+\))$/ {
        print "tl_copy_chunks_0: disallowed instruction in copy thunk: " $0 > "/dev/stderr"
        failed = 1
        exit
    }
    END {
        if (!failed && (bodies != 1 || active)) {
            print "tl_copy_chunks_0: expected one complete copy thunk, found " bodies + 0 > "/dev/stderr"
            failed = 1
        }
        exit failed
    }
    ' "$1"
}

verify_shape() {
    v_assembly=$1
    v_work=$2
    v_target=$3
    v_opt=$4
    v_family=$5

    case "$v_target" in linux-x86_64|windows-x86_64) ;; *) echo "unknown crypto audit target: $v_target" >&2; return 2 ;; esac
    case "$v_opt" in 1|2) ;; *) echo "unknown crypto audit opt level: $v_opt" >&2; return 2 ;; esac
    case "$v_family" in aes|gcm) ;; *) echo "unknown crypto audit family: $v_family" >&2; return 2 ;; esac
    [ -f "$v_assembly" ] || { echo "missing assembly file: $v_assembly" >&2; return 1; }

    mkdir -p "$v_work"
    : > "$v_work/symbols"
    : > "$v_work/arg-entries"

    # Extract all audited function bodies and validate private argument-copy
    # entry stubs. CR normalization makes the same target host-independent.
    awk -v output="$v_work" -v family="$v_family" '
    function selected(name) {
        if (family == "gcm") {
            return name ~ /^_tl_stdlib_crypto_(aes_core|aes128_gcm|ghash_core|stack_scrub)_/ \
                || name ~ /^gcm_audit_(seal|open)(\$typelisp)?$/ \
                || name ~ /^_tl_stdlib_crypto_secret_stdlib_crypto_secret_(difference_bits|wipe_words_bang)$/ \
                || name == "main"
        }
        return name ~ /^_tl_stdlib_crypto_(aes_core|stack_scrub)_/ \
            || name ~ /^aes_audit_production_(128|256)(\$typelisp)?$/ \
            || name == "main"
    }
    function valid_stub_insn(line) {
        if (line ~ /^[[:space:]]*(#.*|;.*)?$/) return 1
        if (line ~ /^[[:space:]]*nop[[:space:]]*$/) return 1
        if (line ~ /^[[:space:]]*mov[bwlq]?[[:space:]]+%[a-z0-9]+,[[:space:]]*%[a-z0-9]+[[:space:]]*$/) return 1
        return 0
    }
    { sub(/\r$/, "") }
    /^[[:space:]]*\.globl[[:space:]]+/ {
        name = $2
        pending = selected(name) ? name : ""
        active = 0
        next
    }
    /^"__tl_arg_entry:[0-9]+":$/ {
        entry = substr($0, 2, length($0) - 3)
        if (entry in entry_body) {
            print "duplicate arg entry stub: " entry > "/dev/stderr"
            exit 1
        }
        entry_body[entry] = $0
        entry_bad[entry] = ""
        next
    }
    entry != "" && !entry_target {
        if ($0 == "    .size \"" entry "\", . - \"" entry "\"") {
            entry_target = 1
            next
        }
        if (!valid_stub_insn($0) && entry_bad[entry] == "") {
            entry_bad[entry] = $0
        }
        entry_body[entry] = entry_body[entry] "\n" $0
        next
    }
    entry_target {
        if ($0 !~ /^[A-Za-z0-9_.$]+:$/) {
            print "malformed arg entry target after " entry ": " $0 > "/dev/stderr"
            exit 1
        }
        callee = substr($0, 1, length($0) - 1)
        entry_body[entry] = entry_body[entry] "\n" $0
        entry_callee[entry] = callee
        if (selected(callee)) entry_needed[entry] = 1
        entry = ""
        entry_target = 0
    }
    /^[A-Za-z0-9_$]+:$/ && $0 == pending ":" {
        name = pending
        if (defined[name]++) {
            print "duplicate audited function definition: " name > "/dev/stderr"
            exit 1
        }
        file = output "/" name ".body"
        print name > (output "/symbols")
        pending = ""
        active = 1
    }
    /^[[:space:]]*\.(size|section)[[:space:]]/ { active = 0; next }
    active {
        if ($0 ~ /^[[:space:]]*\./ && $0 !~ /^[^[:space:]]+:$/) next
        if ($0 ~ /^[[:space:]]*(#|;|$)/) next
        if ($0 ~ /^[[:space:]]*(callq?|jmpq?)[[:space:]]+"__tl_arg_entry:[0-9]+"$/) {
            entry_needed[substr($2, 2, length($2) - 2)] = 1
        }
        print > file
    }
    END {
        if (entry != "") {
            print "unterminated arg entry stub: " entry > "/dev/stderr"
            exit 1
        }
        for (key in entry_needed) {
            if (!(key in entry_callee)) {
                print "unresolved arg entry stub: " key > "/dev/stderr"
                exit 1
            }
            if (entry_bad[key] != "") {
                print "disallowed instruction in arg entry stub " key ": " entry_bad[key] > "/dev/stderr"
                exit 1
            }
            print "\"" key "\"", entry_callee[key] > (output "/arg-entries")
        }
    }
    ' "$v_assembly" || return 1

    [ -s "$v_work/symbols" ] || { echo 'missing crypto audit roots' >&2; return 1; }
    if [ "$v_target" = windows-x86_64 ] && [ -f "$v_work/main.body" ]; then
        verify_win_main_init "$v_work/main.body" "$v_opt" || return 1
    fi
    LC_ALL=C sort "$v_work/symbols" > "$v_work/sorted-symbols" || return 1

    # Resolve private __tl_arg_entry calls in every audited body.
    while IFS= read -r v_symbol; do
        awk '
            { sub(/\r$/, "") }
            FILENAME == ARGV[1] { callee[$1] = $2; next }
            ($1 ~ /^(callq?|jmpq?)$/) && ($2 in callee) {
                $2 = callee[$2]
                print "    " $1 " " $2
                next
            }
            { print }
        ' "$v_work/arg-entries" "$v_work/$v_symbol.body" > "$v_work/$v_symbol.resolved" || return 1
    done < "$v_work/sorted-symbols"

    # Enforce exact structural constant-time, completeness, wipe, and call-order contracts.
    awk -v work="$v_work" -v target="$v_target" -v opt="$v_opt" -v family="$v_family" '
    function fail(msg) {
        print "crypto shape contract violation (" family "/" target "/opt" opt "): " msg > "/dev/stderr"
        failed = 1
    }
    function add_spec(sym, max_jcc, min_back, max_jmp_local, max_setcc, max_divs, max_vshift, max_ind, rip_rule, max_idx_mem, max_idx_lea, req_calls, opt_calls) {
        expected[sym] = 1
        s_max_jcc[sym] = max_jcc
        s_min_back[sym] = min_back
        s_max_jmp_local[sym] = max_jmp_local
        s_max_setcc[sym] = max_setcc
        s_max_divs[sym] = max_divs
        s_max_vshift[sym] = max_vshift
        s_max_ind[sym] = max_ind
        s_rip_rule[sym] = rip_rule
        s_max_idx_mem[sym] = max_idx_mem
        s_max_idx_lea[sym] = max_idx_lea
        s_req_calls[sym] = req_calls
        s_opt_calls[sym] = opt_calls
    }
    function norm_call(callee) {
        if (callee == ".L_tl_abort_tl_div_abort_at" || callee == "tl_div_abort" || callee == "tl_div_abort_at") return "@abort:div"
        if (callee == ".L_tl_abort_tl_oob_abort_at" || callee == "tl_oob_abort" || callee == "tl_oob_abort_at") return "@abort:oob"
        if (callee == ".L_tl_abort_tl_shift_abort_at" || callee == "tl_shift_abort" || callee == "tl_shift_abort_at") return "@abort:shift"
        # A located abort stub may stage its operands through a shared thunk
        # that tail-jumps to the helper its kind letter names.
        if (callee ~ /^tl_abort_thunk\.d\./) return "@abort:div"
        if (callee ~ /^tl_abort_thunk\.o\./) return "@abort:oob"
        if (callee ~ /^tl_abort_thunk\.s\./) return "@abort:shift"
        if (callee == ".L_tl_abort_tl_panic_at" || callee ~ /^tl_abort_thunk\.p\./) return "tl_panic_at"
        return callee
    }
    function split_operands(ops, out,   i, n, len, depth, in_q, ch, cur) {
        delete out
        len = length(ops)
        if (len == 0) return 0
        n = 0
        depth = 0
        in_q = 0
        cur = ""
        for (i = 1; i <= len; i++) {
            ch = substr(ops, i, 1)
            if (ch == "\"") {
                in_q = !in_q
                cur = cur ch
            } else if (!in_q && ch == "(") {
                depth++
                cur = cur ch
            } else if (!in_q && ch == ")") {
                if (depth > 0) depth--
                cur = cur ch
            } else if (!in_q && depth == 0 && ch == ",") {
                gsub(/^[[:space:]]+|[[:space:]]+$/, "", cur)
                out[++n] = cur
                cur = ""
            } else {
                cur = cur ch
            }
        }
        gsub(/^[[:space:]]+|[[:space:]]+$/, "", cur)
        out[++n] = cur
        return n
    }
    function win_main_init_store_allowed(op, ops, operand, oi) {
        if (op != "movq" || oi != 2 || ops !~ /^%rax[[:space:]]*,/) return 0
        return operand ~ /^_tl_stdlib_format_writer_core_stdlib_format_writer_core_format_writer_registry_(states|generations|addresses|keys)\([[:space:]]*%rip[[:space:]]*\)$/
    }
    function rip_allowed(sym, rule, op, operand, ops, oi,   open_idx, prefix) {
        if (rule == "none") return 0
        if (rule == "str") {
            if (op ~ /^lea[lq]?$/ && operand ~ /^\.L_tl_str_[A-Za-z0-9_]+\([[:space:]]*%rip[[:space:]]*\)$/) return 1
            return op ~ /^mov(l|q|absq)?$/ && operand ~ /^\$\.L_tl_str_[A-Za-z0-9_]+$/
        }
        if (rule == "win_main") {
            return operand ~ /^\.L_tl_(argc|argv)\([[:space:]]*%rip[[:space:]]*\)$/ || win_main_init_store_allowed(op, ops, operand, oi)
        }
        if (rule == "win_main_str") {
            if (operand ~ /^\.L_tl_(argc|argv)\([[:space:]]*%rip[[:space:]]*\)$/) return 1
            if (win_main_init_store_allowed(op, ops, operand, oi)) return 1
            if (op ~ /^lea[lq]?$/ && operand ~ /^\.L_tl_str_[A-Za-z0-9_]+\([[:space:]]*%rip[[:space:]]*\)$/) return 1
            return op ~ /^mov(l|q|absq)?$/ && operand ~ /^\$\.L_tl_str_[A-Za-z0-9_]+$/
        }
        if (rule == "c_entry") {
            if (op !~ /^lea[lq]?$/ || operand !~ /\([[:space:]]*%rip[[:space:]]*\)$/) return 0
            open_idx = index(operand, "(")
            prefix = substr(operand, 1, open_idx - 1)
            return prefix == (sym "$typelisp")
        }
        return 0
    }
    function init_specs(   A, G, H, S, K, B, F, is_win, is_opt1) {
        A = "_tl_stdlib_crypto_aes_core_stdlib_crypto_aes_core_"
        G = "_tl_stdlib_crypto_aes128_gcm_stdlib_crypto_aes128_gcm_"
        H = "_tl_stdlib_crypto_ghash_core_stdlib_crypto_ghash_core_"
        S = "_tl_stdlib_crypto_secret_stdlib_crypto_secret_"
        K = "_tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_"
        B = "_tl_stdlib_byte_buf_stdlib_byte_buf_"
        F = "_tl___global_init_stdlib_format_writer_core_stdlib_format_writer_core_format_writer_registry_"
        is_win = (target == "windows-x86_64")
        is_opt1 = (opt == "1")

        # --- Shared AES core + stack scrub (present in both AES and GCM) ---
        if (is_opt1) {
            # Straight-line AES primitives (strictly 0 branches, 0 set/cmov, 0 div/vshift, 0 rip, 0 idx)
            add_spec(A "absorb_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "transpose_8x8", "")
            add_spec(A "add_round_key_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "absorb_bang", "")
            add_spec(A "mix_columns_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "rotate_rows_1," A "rotate_rows_2", "")
            add_spec(A "rotate_rows_1", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, "", "")
            add_spec(A "rotate_rows_2", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, "", "")
            add_spec(A "squeeze_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "transpose_8x8", "")
            add_spec(A "sub_block_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "absorb_bang," A "sub_bytes_bang," A "squeeze_bang", "")
            add_spec(A "sub_bytes_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, "", "")
            add_spec(A "transpose_8x8", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, "", "")
            add_spec(A "xtime", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, "", "")

            # Audited AES loops and preflight
            add_spec(A "shift_rows_bang", 1, 1, -1, 0, 0, 0, 0, "none", 1, 1, "", "")
            add_spec(A "cipher_bang", 2, 1, -1, 0, 0, 0, 0, "none", 0, 0,
                A "absorb_bang," A "add_round_key_bang," A "mix_columns_bang," A "shift_rows_bang," A "squeeze_bang," A "sub_bytes_bang," K "block_bang," S "wipe_words_bang", "")
            add_spec(A "expand_bang", 11, 4, -1, 7, 1, 0, 0, "str", 4, 0,
                A "sub_block_bang," A "xtime," S "wipe_words_bang", "@abort:div")
            add_spec(A "check_fixed", 4, 0, -1, 2, 0, 0, 0, "none", 0, 0,
                S "fixed_length," S "live_capacity," S "storage_live_question", "")
            add_spec(A "overlap_question", 1, 0, -1, 3, 0, 0, 0, "none", 0, 0, "", "")
            add_spec(A "encrypt_checked_bang", 11, 0, -1, 5, 0, 0, 0, "none", 0, 0,
                A "check_fixed," A "cipher_bang," A "overlap_question," S "bytes_capacity," S "bytes_length," S "storage_live_question", "")
            add_spec(A "construct_schedule", 4, 0, -1, 3, 0, 0, 0, "none", 0, 0,
                A "check_fixed," A "expand_bang," S "bytes_new," S "bytes_set_length_bang," S "close_bytes," S "close_fixed," S "storage_live_question", "")
            add_spec(A "close_128", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, S "close_bytes", "")
            add_spec(A "construct_128", 1, 0, -1, 0, 0, 0, 0, "none", 0, 0, A "construct_schedule", "")
        } else {
            # Straight-line AES primitives at opt2 (pure helpers inlined)
            add_spec(A "add_round_key_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 1, "", "")
            add_spec(A "mix_columns_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, "", "")
            add_spec(A "squeeze_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, "", "")
            add_spec(A "sub_block_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "sub_bytes_bang", "")
            add_spec(A "sub_bytes_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, "", "")

            # Audited AES loops and preflight at opt2
            add_spec(A "shift_rows_bang", 1, 1, -1, 0, 0, 0, 0, "none", 2, 0, "", "")
            add_spec(A "cipher_bang", 4, 2, -1, 0, 0, 0, 0, "none", 2, 1,
                A "add_round_key_bang," A "mix_columns_bang," A "shift_rows_bang," A "squeeze_bang," A "sub_bytes_bang," K "block_bang," S "wipe_words_bang", "")
            # remainder copy of a constant-distance unrolled loop is dead and folded (#10747)
            add_spec(A "expand_bang", 17, 6, -1, 0, 1, 0, 0, "str", 21, 3,
                A "sub_block_bang," S "wipe_words_bang", "@abort:div")
            add_spec(A "check_fixed", 6, 0, -1, 0, 0, 0, 0, "none", 0, 0,
                S "fixed_length," S "live_capacity", "")
            add_spec(A "overlap_question", 1, 0, -1, 2, 0, 0, 0, "none", 0, 0, "", "")
            add_spec(A "encrypt_checked_bang", 18, 0, -1, 0, 0, 0, 0, "none", 0, 0,
                A "check_fixed," A "cipher_bang," A "overlap_question", "")
        }

        add_spec(K "block_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, K "wipe_chunks_bang", "")
        add_spec(K "wipe_chunks_bang", 1, 1, -1, 0, 0, 0, 0, "none", 0, 1, "", "")

        if (family == "aes") {
            add_spec(K "setup_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, K "wipe_chunks_bang", is_win ? "__chkstk" : "")
            if (is_opt1) {
                add_spec(A "close_256", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, S "close_bytes", "")
                add_spec(A "construct_256", 1, 0, -1, 0, 0, 0, 0, "none", 0, 0, A "construct_schedule", "")
                add_spec(A "construct_public_128", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "construct_128," K "setup_bang", "")
                add_spec(A "construct_public_256", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "construct_256," K "setup_bang", "")
                add_spec(A "encrypt_128_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "encrypt_checked_bang", "")
                add_spec(A "encrypt_256_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "encrypt_checked_bang", "")
                if (is_win) {
                    add_spec("aes_audit_production_128", 0, 0, 0, 0, 0, 0, 0, "c_entry", 0, 0, "__tl$c_entry", "")
                    add_spec("aes_audit_production_128$typelisp", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "encrypt_128_bang", "")
                    add_spec("aes_audit_production_256", 0, 0, 0, 0, 0, 0, 0, "c_entry", 0, 0, "__tl$c_entry", "")
                    add_spec("aes_audit_production_256$typelisp", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "encrypt_256_bang", "")
                    add_spec("main", 7, 2, -1, 0, 0, 0, 1, "win_main", 0, 0,
                        F "states," F "generations," F "addresses," F "keys," A "close_128," A "close_256," A "construct_public_128," A "construct_public_256,aes_audit_production_128$typelisp,aes_audit_production_256$typelisp," S "close_fixed," S "fixed_zero", "")
                } else {
                    add_spec("aes_audit_production_128", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "encrypt_128_bang", "")
                    add_spec("aes_audit_production_256", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "encrypt_256_bang", "")
                    add_spec("main", 7, 2, -1, 0, 0, 0, 0, "none", 0, 0,
                        A "close_128," A "close_256," A "construct_public_128," A "construct_public_256,aes_audit_production_128,aes_audit_production_256," S "close_fixed," S "fixed_zero", "")
                }
            } else {
                add_spec(A "construct_schedule", 5, 0, -1, 0, 0, 0, 0, "none", 0, 0,
                    A "check_fixed," A "expand_bang," S "bytes_set_length_bang," S "next_generation," S "storage_close," S "storage_live_question," S "storage_new", "")
                if (is_win) {
                    add_spec("aes_audit_production_128", 0, 0, 0, 0, 0, 0, 0, "c_entry", 0, 0, "__tl$c_entry", "")
                    add_spec("aes_audit_production_128$typelisp", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "encrypt_checked_bang", "")
                    add_spec("aes_audit_production_256", 0, 0, 0, 0, 0, 0, 0, "c_entry", 0, 0, "__tl$c_entry", "")
                    add_spec("aes_audit_production_256$typelisp", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "encrypt_checked_bang", "")
                    add_spec("main", 9, 2, -1, 0, 0, 0, 1, "win_main", 0, 0,
                        F "states," F "keys," A "construct_schedule," A "encrypt_checked_bang," K "setup_bang," S "fixed_zero," S "storage_close", "")
                } else {
                    add_spec("aes_audit_production_128", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "encrypt_checked_bang", "")
                    add_spec("aes_audit_production_256", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "encrypt_checked_bang", "")
                    add_spec("main", 9, 2, -1, 0, 0, 0, 0, "none", 0, 0,
                        A "construct_schedule," A "encrypt_checked_bang," K "setup_bang," S "fixed_zero," S "storage_close", "")
                }
            }
        } else {
            # --- GCM + GHASH + Secret primitives ---
            add_spec(K "tree_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, K "wipe_chunks_bang", is_win ? "__chkstk" : "")
            add_spec(G "seal", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, G "seal_operation," K "tree_bang", "")
            if (is_opt1) {
                add_spec(A "close_raw_key", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, S "close_fixed", "")
                add_spec(A "encrypt_composed_128_bang", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "encrypt_checked_bang", "")
                add_spec(G "close", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, A "close_128," S "close_fixed", "")
                add_spec(G "construct_key", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, G "construct_key_operation," K "tree_bang", "")
                add_spec(G "construct_key_operation", 3, 0, -1, 0, 0, 0, 0, "none", 0, 0,
                    A "check_fixed," A "close_128," A "close_raw_key," A "construct_128," A "encrypt_composed_128_bang," S "close_fixed," S "fixed_zero", "")
                add_spec(G "counter_bang", 4, 2, -1, 0, 0, 1, 0, "str", 1, 1, "", "@abort:oob,@abort:shift")
                add_spec(G "gctr_bang", 4, 2, -1, 0, 0, 0, 0, "str", 2, 0,
                    A "encrypt_composed_128_bang," G "counter_bang,tl_abort_string", "")
                add_spec(G "open", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, G "open_operation," K "tree_bang", "")
                add_spec(G "open_operation", 3, 0, -1, 0, 0, 0, 0, "none", 0, 0,
                    B "with_capacity," G "gctr_bang," G "prepare_bang," G "validate_lengths," H "authenticate_bang," S "close_fixed," S "difference_bits," S "fixed_zero", "")
                add_spec(G "prepare_bang", 2, 0, -1, 0, 0, 0, 0, "none", 0, 0,
                    A "check_fixed," A "encrypt_composed_128_bang," G "counter_bang", "")
                add_spec(G "seal_operation", 5, 2, -1, 0, 0, 0, 0, "str", 3, 0,
                    B "with_capacity," G "gctr_bang," G "prepare_bang," G "validate_lengths," H "authenticate_bang," S "close_fixed," S "fixed_zero", "@abort:oob")
                add_spec(G "validate_lengths", 6, 0, -1, 4, 0, 0, 0, "none", 0, 0, "", "")

                add_spec(H "absorb_bang", 2, 0, -1, 0, 0, 0, 0, "none", 0, 0, H "load_be," H "multiply_bang", "")
                add_spec(H "authenticate_bang", 1, 1, -1, 0, 0, 0, 0, "none", 2, 0,
                    H "multiply_bang," H "region_bang," H "store_be_bang," S "wipe_words_bang", "")
                add_spec(H "load_be", 2, 2, -1, 0, 0, 0, 0, "none", 1, 0, "", "")
                add_spec(H "multiply_bang", 2, 2, -1, 0, 0, 0, 0, "none", 2, 1, H "load_be," S "wipe_words_bang", "")
                add_spec(H "region_bang", 2, 1, -1, 0, 0, 0, 0, "none", 0, 0, H "absorb_bang", "")
                add_spec(H "store_be_bang", 1, 1, -1, 0, 0, 0, 0, "none", 0, 0, "", "")
                add_spec(S "difference_bits", 1, 1, -1, 0, 0, 0, 0, "none", 2, 0, "", "")
                add_spec(S "wipe_words_bang", 1, 1, -1, 0, 0, 0, 0, "none", 0, 1, "", "")

                if (is_win) {
                    add_spec("gcm_audit_open", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, "gcm_audit_open$typelisp", "")
                    add_spec("gcm_audit_open$typelisp", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, G "open", "")
                    add_spec("gcm_audit_seal", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, "gcm_audit_seal$typelisp", "")
                    add_spec("gcm_audit_seal$typelisp", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, G "seal", "")
                    add_spec("main", 4, 0, -1, 0, 0, 0, 1, "win_main_str", 0, 0,
                        F "states," F "generations," F "addresses," F "keys," B "as_bytes," G "close," G "construct_key,gcm_audit_open$typelisp,gcm_audit_seal$typelisp," S "fixed_zero", "")
                } else {
                    add_spec("gcm_audit_open", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, G "open", "")
                    add_spec("gcm_audit_seal", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, G "seal", "")
                    add_spec("main", 4, 0, -1, 0, 0, 0, 0, "str", 0, 0,
                        B "as_bytes," G "close," G "construct_key,gcm_audit_open,gcm_audit_seal," S "fixed_zero", "")
                }
            } else {
                add_spec(G "close", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, S "storage_close", "")
                # construct_key_operation is inlined here; audit_function also
                # requires every return of the merged body to follow the scrub.
                add_spec(G "construct_key", 7, 0, -1, 0, 0, 0, 0, "none", 0, 0,
                    A "check_fixed," A "encrypt_checked_bang," A "expand_bang," K "tree_bang," S "bytes_set_length_bang," S "fixed_zero," S "next_generation," S "storage_close," S "storage_live_question," S "storage_new", "")
                add_spec(G "gctr_bang", 13, 6, -1, 0, 0, 1, 0, "str", 16, 4,
                    A "encrypt_checked_bang,tl_abort_string", "@abort:shift,@abort:oob")
                # remainder copy of a constant-distance unrolled loop is dead and folded (#10747)
                add_spec(G "prepare_bang", 6, 2, -1, 0, 0, 1, 0, "str", 7, 0,
                    A "check_fixed," A "encrypt_checked_bang", "@abort:shift,@abort:oob")
                # remainder copy of a constant-distance unrolled loop is dead and folded (#10747)
                add_spec(G "seal_operation", 6, 2, -1, 0, 0, 0, 0, "none", 12, 0,
                    B "with_capacity," G "gctr_bang," G "prepare_bang," G "validate_lengths," H "authenticate_bang," S "fixed_zero," S "storage_close", "@abort:oob,tl_copy_chunks_0")
                # open_operation is inlined here. The copy thunk moves the
                # finished result to the caller, as in seal_operation.
                add_spec(G "open", 4, 1, -1, 0, 0, 0, 0, "none", 2, 0,
                    B "with_capacity," G "gctr_bang," G "prepare_bang," G "validate_lengths," H "authenticate_bang," K "tree_bang," S "fixed_zero," S "storage_close", "tl_copy_chunks_0")
                add_spec(G "validate_lengths", 3, 0, -1, 0, 0, 0, 0, "none", 0, 0, "", "")

                add_spec(H "absorb_bang", 23, 10, -1, 0, 0, 0, 0, "none", 42, 0, H "multiply_bang", "")
                add_spec(H "authenticate_bang", 2, 2, -1, 0, 0, 0, 0, "none", 9, 2,
                    H "multiply_bang," H "region_bang," H "store_be_bang," S "wipe_words_bang", "")
                add_spec(H "multiply_bang", 2, 2, -1, 0, 0, 0, 0, "none", 3, 0, S "wipe_words_bang", "")
                add_spec(H "region_bang", 2, 1, -1, 0, 0, 0, 0, "none", 0, 2, H "multiply_bang," H "absorb_bang", "")
                add_spec(H "store_be_bang", 1, 1, -1, 0, 0, 0, 0, "none", 1, 0, "", "")
                add_spec(S "wipe_words_bang", 2, 1, -1, 0, 0, 0, 0, "none", 1, 0, "", "")

                if (is_win) {
                    add_spec("gcm_audit_open", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, "gcm_audit_open$typelisp", "")
                    add_spec("gcm_audit_open$typelisp", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, G "open", "")
                    add_spec("gcm_audit_seal", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, "gcm_audit_seal$typelisp", "")
                    add_spec("gcm_audit_seal$typelisp", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, G "seal", "")
                    add_spec("main", 6, 0, -1, 0, 0, 0, 1, "win_main_str", 0, 0,
                        F "states," F "keys," G "close," G "construct_key," G "open," G "seal," S "fixed_zero", "@abort:oob")
                } else {
                    add_spec("gcm_audit_open", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, G "open", "")
                    add_spec("gcm_audit_seal", 0, 0, 0, 0, 0, 0, 0, "none", 0, 0, G "seal", "")
                    add_spec("main", 6, 0, -1, 0, 0, 0, 0, "str", 0, 0,
                        G "close," G "construct_key," G "open," G "seal," S "fixed_zero", "@abort:oob")
                }
            }
        }
    }
    function check_order(sym, seq, seq_len, targets_csv,   want, nwant, wi, si, found, prev_max, cur_min, cur_max) {
        nwant = split(targets_csv, want, ",")
        prev_max = 0
        for (wi = 1; wi <= nwant; wi++) {
            found = 0
            cur_min = 0
            cur_max = 0
            for (si = 1; si <= seq_len; si++) {
                if (seq[si] == want[wi]) {
                    if (!found) cur_min = si
                    cur_max = si
                    found = 1
                }
            }
            if (!found) {
                fail(sym ": required call order violated at " want[wi] " (expected sequence " targets_csv ")")
                return 0
            }
            if (wi > 1 && cur_min <= prev_max) {
                fail(sym ": required call order violated at " want[wi] " (expected all " want[wi - 1] " before all " want[wi] " in " targets_csv ")")
                return 0
            }
            prev_max = cur_max
        }
        return 1
    }
    function norm_gp64(r) {
        if (r ~ /^%e(ax|bx|cx|dx|si|di|bp|sp)$/) return "%r" substr(r, 3)
        if (r ~ /^%r([89]|1[0-5])[dwb]$/) { sub(/[dwb]$/, "", r); return r }
        if (r ~ /^%r(ax|bx|cx|dx|si|di|bp|sp|[89]|1[0-5])$/) return r
        return ""
    }
    function is_csr64(r) {
        return r ~ /^%(rbx|rbp|r1[2-5])$/
    }
    function audit_constructor_generation(sym, callee,   path, line, code, n, arg, size, size32,
                                          previous_instruction, i, ins, op, rest, p, s, d, dn, sn,
                                          val, k, saw_call, saw_size, saw_end,
                                          handle_off, handle_reg, slot_off,
                                          wrote_storage, wrote_ticket, wrote_tag,
                                          base, off, ok) {
        path = work "/" sym ".body"
        n = 0
        previous_instruction = ""
        while ((getline line < path) > 0) {
            if (line ~ ("^[[:space:]]+callq?[[:space:]]+" callee "[[:space:]]*$")) break
            if (line ~ /^[[:space:]]+[[:alpha:]]/) {
                sub(/^[[:space:]]+/, "", line)
                gsub(/\( +/, "(", line)
                previous_instruction = line
            }
        }
        while (n < 16 && (getline line < path) > 0) {
            sub(/^[[:space:]]+/, "", line)
            gsub(/\( +/, "(", line)
            code[++n] = line
            if (family == "aes" && line ~ /^jmp \.L[^[:space:]]+\.cont$/) break
            if (family != "aes" && line ~ /^\.L[^[:space:]]+\.cont:$/) break
        }
        close(path)
        arg = target == "windows-x86_64" ? "%rdx" : "%rsi"
        size = target == "windows-x86_64" ? "%rcx" : "%rdi"
        size32 = target == "windows-x86_64" ? "%ecx" : "%edi"
        delete val
        val["%rax"] = "ticket"
        saw_call = 0; saw_size = 0; saw_end = 0
        wrote_storage = 0; wrote_ticket = 0; wrote_tag = 0
        handle_off = -1; handle_reg = ""
        if (family == "aes") {
            if (previous_instruction ~ /^movq %r[a-z0-9]+, [0-9]+\(%rsp\)$/) {
                split(previous_instruction, p, /,[[:space:]]*/)
                val[p[2]] = "handle"
                handle_off = int(p[2])
            }
        } else {
            if (previous_instruction !~ /^leaq [0-9]+\(%rsp\), %r(bx|bp|1[2-5])$/) {
                fail(sym ": generation ticket does not reach storage and the retained handle")
                return
            }
            split(previous_instruction, p, /,[[:space:]]*/)
            sub(/^leaq /, "", p[1])
            handle_off = int(p[1])
            handle_reg = p[2]
            val[handle_reg] = "handle"
        }
        ok = 1
        for (i = 1; i <= n && ok; i++) {
            ins = code[i]
            if (ins == "call _tl_stdlib_crypto_secret_stdlib_crypto_secret_storage_new") {
                if (saw_call) { ok = 0; break }
                if (val[arg] != "ticket") { ok = 0; break }
                if (!saw_size) { ok = 0; break }
                saw_call = 1
                # Fail closed on caller-saved registers across storage_new.
                for (k in val) {
                    if (k ~ /^%/ && !is_csr64(k)) delete val[k]
                }
                val["%rax"] = "storage"
                continue
            }
            if (family == "aes" && ins ~ /^jmp \.L[^[:space:]]+\.cont$/) {
                saw_end = 1
                break
            }
            if (family != "aes" && ins ~ /^\.L[^[:space:]]+\.cont:$/) {
                saw_end = 1
                break
            }
            op = ins; sub(/[[:space:]].*$/, "", op)
            rest = ins; sub(/^[^[:space:]]+[[:space:]]*/, "", rest)
            if (split(rest, p, /,[[:space:]]*/) != 2) { ok = 0; break }
            s = p[1]; d = p[2]
            if (!saw_call) {
                if (op == "movq") {
                    if (d ~ /^[0-9]+\(%rsp\)$/) {
                        slot_off = int(d)
                        if (val[s] == "ticket" && handle_off >= 0 && slot_off >= handle_off && slot_off < handle_off + 24) {
                            ok = 0; break
                        }
                        val[d] = (s in val) ? val[s] : ""
                    } else {
                        dn = norm_gp64(d)
                        if (dn == "") { ok = 0; break }
                        if (dn == size && (s ~ /^%r(bx|bp|1[2-5])$/ || s ~ /^[0-9]+\(%rsp\)$/)) {
                            saw_size = 1
                        }
                        val[dn] = (s in val) ? val[s] : ""
                    }
                } else if (op == "movl" && family != "aes" && s == "$176" && d == size32) {
                    saw_size = 1
                    val[size] = ""
                } else {
                    dn = norm_gp64(d)
                    if (dn != "") val[dn] = ""
                    else { ok = 0; break }
                }
            } else {
                if (op == "leaq" && s ~ /^8\(%r[a-z0-9]+\)$/) {
                    base = s; sub(/^8\(/, "", base); sub(/\)$/, "", base)
                    dn = norm_gp64(d)
                    if (dn == "") { ok = 0; break }
                    if (val[base] == "handle") val[dn] = "handle+8"
                    else val[dn] = ""
                } else if (op == "movq" && d ~ /^(8|16)?\(%r[a-z0-9]+\)$/) {
                    off = (d ~ /^\(/) ? 0 : int(d)
                    base = d; sub(/^[0-9]*\(/, "", base); sub(/\)$/, "", base)
                    if (family == "aes" && handle_reg == "" && val[base] != "handle" && is_csr64(base)) {
                        handle_reg = base
                        val[base] = "handle"
                    }
                    if (off == 0 && val[base] == "handle+8") {
                        if (val[s] == "storage") wrote_storage = 1
                        else { ok = 0; break }
                    } else if (val[base] == "handle") {
                        if (off == 8) {
                            if (val[s] == "storage") wrote_storage = 1
                            else { ok = 0; break }
                        } else if (off == 16) {
                            if (val[s] == "ticket") wrote_ticket = 1
                            else { ok = 0; break }
                        } else if (off == 0) {
                            if (s == "$0") wrote_tag = 1
                            else { ok = 0; break }
                        } else { ok = 0; break }
                    } else { ok = 0; break }
                } else if (op == "movq") {
                    dn = norm_gp64(d)
                    if (dn == "") { ok = 0; break }
                    val[dn] = (s in val) ? val[s] : ""
                } else {
                    ok = 0; break
                }
            }
        }
        if (!saw_call) {
            fail(sym ": missing storage allocation on the ticket path")
        }
        if (!ok || !saw_end || !wrote_storage || !wrote_ticket || !wrote_tag) {
            fail(sym ": generation ticket does not reach storage and the retained handle")
        }
    }
    function audit_function(sym,   path, line, lbl, op, ops, rest, target_lbl, norm_t,
                            op_arr, op_n, oi, operand, is_direct_ctrl,
                            jcc, jmp_local, back_br, loops, setcc, cmov, divs, vshift, ind_ctrl, bcmp,
                            rip_bad, idx_mem, idx_lea, idx_scale0_mem, bad_mul_idx, bad_wipe_idx,
                            has_vol_store, has_imm_63, has_imm_64,
                            in_open_tag_win, open_tag_cmp16, open_tag_back, open_tag_early_jcc,
                            seen_lbl, open_tag_lbl, calls_seen, call_seq, call_n,
                            allowed, req_arr, opt_arr, n, i, c, status, A, G, H, S, K, B,
                            is_open_opt2, scrubs_exits, scrubbed, bare_exits, exits, jumps) {
        A = "_tl_stdlib_crypto_aes_core_stdlib_crypto_aes_core_"
        G = "_tl_stdlib_crypto_aes128_gcm_stdlib_crypto_aes128_gcm_"
        H = "_tl_stdlib_crypto_ghash_core_stdlib_crypto_ghash_core_"
        S = "_tl_stdlib_crypto_secret_stdlib_crypto_secret_"
        K = "_tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_"
        B = "_tl_stdlib_byte_buf_stdlib_byte_buf_"

        is_open_opt2 = (family == "gcm" && opt == "2" && sym == G "open")

        scrubs_exits = (family == "gcm" && opt == "2" && (sym == G "construct_key" || sym == G "open"))
        scrubbed = 0; bare_exits = 0; exits = 0
        delete jumps

        path = work "/" sym ".resolved"
        jcc = 0; jmp_local = 0; back_br = 0; loops = 0; setcc = 0; cmov = 0
        divs = 0; vshift = 0; ind_ctrl = 0; bcmp = 0
        rip_bad = 0; idx_mem = 0; idx_lea = 0; idx_scale0_mem = 0; bad_mul_idx = 0; bad_wipe_idx = 0
        has_vol_store = 0; has_imm_63 = 0; has_imm_64 = 0
        in_open_tag_win = 0; open_tag_cmp16 = 0; open_tag_back = 0; open_tag_early_jcc = 0
        call_n = 0
        delete seen_lbl
        delete open_tag_lbl
        delete calls_seen
        delete call_seq

        while ((status = getline line < path) > 0) {
            sub(/\r$/, "", line)
            if (line ~ /^[^[:space:]]+:$/) {
                lbl = substr(line, 1, length(line) - 1)
                seen_lbl[lbl] = 1
                scrubbed = 0
                if (in_open_tag_win) open_tag_lbl[lbl] = 1
                continue
            }
            if (line !~ /^[[:space:]]+[A-Za-z]/) continue
            rest = line
            sub(/^[[:space:]]+/, "", rest)
            op = rest
            sub(/[[:space:]].*$/, "", op)
            ops = rest
            if (index(ops, " ") > 0 || index(ops, "\t") > 0) {
                sub(/^[^[:space:]]+[[:space:]]+/, "", ops)
                sub(/[[:space:]]+$/, "", ops)
            } else {
                ops = ""
            }

            # A return is scrubbed when tree_bang is the last call before it and
            # no label lets another path in between. A tail jump is a return, and
            # so is any jump that does not land on a label of this body.
            if (op ~ /^(ret|jmp)q?$/ && ops !~ /^\./) {
                exits++
                if (!scrubbed || op !~ /^ret/) bare_exits++
            } else if (op ~ /^(j[a-z]+|loop[a-z]*)$/) {
                jumps[ops] = 1
            }
            if (op ~ /^(callq?|j[a-z]+|loop[a-z]*)$/) {
                scrubbed = (op ~ /^call/ && ops !~ /^\*/ && norm_call(ops) == K "tree_bang")
            }

            if (op ~ /^jmpq?$/) {
                if (ops ~ /^\*/) {
                    ind_ctrl++
                    fail(sym ": disallowed indirect jmp: " line)
                } else if (ops ~ /^\./ && ops !~ /^\.L_tl_abort_/) {
                    jmp_local++
                    if (ops in seen_lbl) {
                        back_br++
                        if (in_open_tag_win && (ops in open_tag_lbl)) open_tag_back++
                    }
                } else {
                    norm_t = norm_call(ops)
                    calls_seen[norm_t]++
                    call_seq[++call_n] = norm_t
                    if (is_open_opt2) {
                        if (norm_t == H "authenticate_bang") in_open_tag_win = 1
                        else if (norm_t == G "gctr_bang") in_open_tag_win = 0
                    }
                }
            } else if (op ~ /^j[a-z]+$/) {
                jcc++
                if (ops in seen_lbl) {
                    back_br++
                    if (in_open_tag_win && (ops in open_tag_lbl)) {
                        open_tag_back++
                    } else if (in_open_tag_win && open_tag_back == 0) {
                        open_tag_early_jcc++
                    }
                } else if (in_open_tag_win && open_tag_back == 0) {
                    open_tag_early_jcc++
                }
            } else if (op ~ /^loop[a-z]*$/) {
                loops++
            } else if (op ~ /^set[a-z]+$/) {
                setcc++
            } else if (op ~ /^cmov[a-z]+$/) {
                cmov++
            } else if (op ~ /^i?div[bwlq]?$/) {
                divs++
            } else if ((op ~ /^(sh[lr]|sa[lr]|ro[lr]|sh[lr]d)[bwlq]?$/ && ops ~ /^%cl([[:space:]]*,|$)/) \
                    || op ~ /^(sh[lr]x|sarx)[lq]?$/) {
                vshift++
            } else if (op ~ /^callq?$/) {
                if (ops ~ /^\*/) {
                    ind_ctrl++
                } else {
                    norm_t = norm_call(ops)
                    calls_seen[norm_t]++
                    call_seq[++call_n] = norm_t
                    if (is_open_opt2) {
                        if (norm_t == H "authenticate_bang") in_open_tag_win = 1
                        else if (norm_t == G "gctr_bang") in_open_tag_win = 0
                    }
                }
            }

            if (op == "cmpb" || op == "testb") bcmp++

            is_direct_ctrl = (op ~ /^(callq?|jmpq?|j[a-z]+|loop[a-z]*)$/ && ops !~ /^\*/)
            if (!is_direct_ctrl && ops != "") {
                op_n = split_operands(ops, op_arr)
                for (oi = 1; oi <= op_n; oi++) {
                    operand = op_arr[oi]
                    if (op ~ /^(callq?|jmpq?)$/ && operand ~ /^\*/) {
                        sub(/^\*[[:space:]]*/, "", operand)
                    }
                    if (operand ~ /\([[:space:]]*%rip[[:space:]]*\)/) {
                        if (!rip_allowed(sym, s_rip_rule[sym], op, operand, ops, oi)) {
                            rip_bad++
                            fail(sym ": disallowed RIP-relative operand: " line)
                        }
                    } else if (operand ~ /^\$/) {
                        if (operand !~ /^\$[-+]?(0[xXbB][0-9A-Fa-f]+|[0-9]+)$/) {
                            if (!rip_allowed(sym, s_rip_rule[sym], op, operand, ops, oi)) {
                                rip_bad++
                                fail(sym ": disallowed static symbol immediate: " line)
                            }
                        }
                    } else if (operand ~ /\(/) {
                        if (operand !~ /^(%[a-z0-9]+:)?[-+]?(0[xXbB][0-9A-Fa-f]+|[0-9]+)?\(/) {
                            if (!rip_allowed(sym, s_rip_rule[sym], op, operand, ops, oi)) {
                                rip_bad++
                                fail(sym ": disallowed symbol-prefixed memory operand: " line)
                            }
                        }
                    } else if (operand !~ /^%/ && operand !~ /^[-+]?(0[xXbB][0-9A-Fa-f]+|[0-9]+)$/ && op !~ /^(rep|repe|repz|repne|repnz|lock)$/) {
                        if (!rip_allowed(sym, s_rip_rule[sym], op, operand, ops, oi)) {
                            rip_bad++
                            fail(sym ": disallowed static symbol operand: " line)
                        }
                    }

                    if (operand ~ /\([[:space:]]*,[[:space:]]*%/) {
                        if (op ~ /^lea[lq]?$/) {
                            idx_lea++
                        } else {
                            idx_scale0_mem++
                            idx_mem++
                            fail(sym ": disallowed scaled-index table operand: " line)
                        }
                    } else if (operand ~ /\([[:space:]]*%[a-z0-9]+[[:space:]]*,[[:space:]]*%/) {
                        if (op ~ /^lea[lq]?$/) {
                            idx_lea++
                        } else {
                            idx_mem++
                        }
                        if (sym == H "multiply_bang" && operand !~ /\([[:space:]]*%[a-z0-9]+[[:space:]]*,[[:space:]]*%[a-z0-9]+[[:space:]]*,[[:space:]]*8[[:space:]]*\)/) {
                            bad_mul_idx++
                        }
                        if (sym == S "wipe_words_bang" && op !~ /^lea[lq]?$/) {
                            if (op != "movq" || oi != 2 || operand !~ /^\([[:space:]]*%[a-z0-9]+[[:space:]]*,[[:space:]]*%[a-z0-9]+[[:space:]]*,[[:space:]]*8[[:space:]]*\)$/ || operand ~ /\([[:space:]]*%rsp|\([[:space:]]*%rbp/) {
                                bad_wipe_idx++
                            }
                        }
                    }
                }
            }

            if (op == "movq" && ops ~ /^%[a-z0-9]+,[[:space:]]*\([[:space:]]*%[a-z0-9]+([[:space:]]*,[[:space:]]*%[a-z0-9]+[[:space:]]*,[[:space:]]*8)?[[:space:]]*\)$/ && ops !~ /\([[:space:]]*%rsp|\([[:space:]]*%rbp/) {
                has_vol_store = 1
            }
            if (ops ~ /\$63([[:space:],]|$)/) has_imm_63 = 1
            if (ops ~ /\$64([[:space:],]|$)/) has_imm_64 = 1
            if (in_open_tag_win && open_tag_back == 0 && op ~ /^cmp[lq]?$/ && ops ~ /\$16([[:space:],]|$)/) {
                open_tag_cmp16 = 1
            }
        }
        close(path)
        if (status < 0) {
            fail(sym ": cannot read resolved body")
            return
        }

        if (loops > 0) fail(sym ": disallowed loop instruction count=" loops)
        if (cmov > 0) fail(sym ": disallowed cmov instruction count=" cmov)
        if (bcmp > 0) fail(sym ": disallowed cmpb/testb instruction count=" bcmp)
        if (jcc > s_max_jcc[sym]) fail(sym ": conditional branches " jcc " exceed contract bound " s_max_jcc[sym])
        if (back_br < s_min_back[sym]) fail(sym ": backward branches " back_br " below required loop count " s_min_back[sym])
        if (s_max_jmp_local[sym] >= 0 && jmp_local > s_max_jmp_local[sym]) fail(sym ": internal jumps " jmp_local " exceed straight-line bound " s_max_jmp_local[sym])
        if (setcc > s_max_setcc[sym]) fail(sym ": setcc count " setcc " exceeds contract bound " s_max_setcc[sym])
        if (divs > s_max_divs[sym]) fail(sym ": div/idiv count " divs " exceeds contract bound " s_max_divs[sym])
        if (vshift > s_max_vshift[sym]) fail(sym ": variable shift count " vshift " exceeds contract bound " s_max_vshift[sym])
        if (ind_ctrl > s_max_ind[sym]) fail(sym ": indirect call/jmp count " ind_ctrl " exceeds contract bound " s_max_ind[sym])
        if (idx_mem > s_max_idx_mem[sym]) fail(sym ": indexed memory operands " idx_mem " exceed contract bound " s_max_idx_mem[sym])
        if (idx_lea > s_max_idx_lea[sym]) fail(sym ": indexed lea operands " idx_lea " exceed contract bound " s_max_idx_lea[sym])
        if (bad_mul_idx > 0) fail(sym ": ghash multiply has non-word-indexed memory operand")
        if (bad_wipe_idx > 0) fail(sym ": wipe_words_bang has non-word-indexed store memory operand")

        # Validate call-target closure: every emitted call must be allowed, every required call must occur.
        delete allowed
        if (s_req_calls[sym] != "") {
            n = split(s_req_calls[sym], req_arr, ",")
            for (i = 1; i <= n; i++) {
                allowed[req_arr[i]] = 1
                if (!(req_arr[i] in calls_seen)) {
                    fail(sym ": missing required call target " req_arr[i])
                }
            }
        }
        if (s_opt_calls[sym] != "") {
            n = split(s_opt_calls[sym], opt_arr, ",")
            for (i = 1; i <= n; i++) allowed[opt_arr[i]] = 1
        }
        for (c in calls_seen) {
            if (!(c in allowed)) {
                fail(sym ": unauthorized call target " c)
            }
        }

        # Mandatory wipe, loop-bound, and verify-before-decrypt ordering checks.
        if (opt == "2" && (sym == A "construct_schedule" || sym == G "construct_key")) {
            if (calls_seen[S "next_generation"] != 1) {
                fail(sym ": expected exactly one direct next_generation call")
            }
            audit_constructor_generation(sym, S "next_generation")
            check_order(sym, call_seq, call_n, S "next_generation," S "storage_new," A "expand_bang")
        }
        for (lbl in jumps) if (!(lbl in seen_lbl)) bare_exits++
        if (scrubs_exits && (exits < 1 || bare_exits > 0)) {
            fail(sym ": returns without a final stack scrub count=" bare_exits)
        }
        if (sym == A "cipher_bang") {
            check_order(sym, call_seq, call_n, A "sub_bytes_bang," A "squeeze_bang," S "wipe_words_bang," K "block_bang")
        }
        if (sym == A "expand_bang") {
            check_order(sym, call_seq, call_n, A "sub_block_bang," S "wipe_words_bang")
        }
        if (sym == H "multiply_bang") {
            if (!has_imm_63 || !has_imm_64) {
                fail(sym ": missing fixed 64-bit GHASH loop constants ($63/$64)")
            }
        }
        if (sym == H "authenticate_bang") {
            check_order(sym, call_seq, call_n, H "region_bang," H "multiply_bang," H "store_be_bang," S "wipe_words_bang")
        }
        if (sym == S "wipe_words_bang" || sym == K "wipe_chunks_bang") {
            if (!has_vol_store) {
                fail(sym ": missing volatile indirect word store")
            }
        }
        if (sym == G "seal_operation") {
            if (opt == "1") {
                check_order(sym, call_seq, call_n, B "with_capacity," G "prepare_bang," G "gctr_bang," H "authenticate_bang," S "close_fixed")
            } else {
                check_order(sym, call_seq, call_n, B "with_capacity," G "prepare_bang," G "gctr_bang," H "authenticate_bang," S "storage_close")
            }
        }
        if (opt == "1" && sym == G "open") {
            check_order(sym, call_seq, call_n, G "open_operation," K "tree_bang")
        }
        if (sym == G "open_operation") {
            check_order(sym, call_seq, call_n, B "with_capacity," G "prepare_bang," H "authenticate_bang," S "difference_bits," G "gctr_bang," S "close_fixed")
        }
        if (is_open_opt2) {
            check_order(sym, call_seq, call_n, B "with_capacity," G "prepare_bang," H "authenticate_bang," G "gctr_bang," S "storage_close," K "tree_bang")
            if ("tl_copy_chunks_0" in calls_seen) check_order(sym, call_seq, call_n, "tl_copy_chunks_0," K "tree_bang")
            if (!open_tag_cmp16 || open_tag_back < 1) {
                fail(sym ": missing inlined 16-byte constant-time tag comparison loop between authenticate_bang and gctr_bang")
            }
            if (open_tag_early_jcc > 0) {
                fail(sym ": disallowed conditional branch inside opt2 tag-compare loop before backward edge count=" open_tag_early_jcc)
            }
        }
    }
    BEGIN {
        failed = 0
        init_specs()
    }
    {
        sub(/\r$/, "")
        if ($0 == "") next
        actual[$0] = 1
    }
    END {
        for (sym in expected) {
            if (!(sym in actual)) fail("missing audited symbol: " sym)
        }
        for (sym in actual) {
            if (!(sym in expected)) fail("unexpected audited symbol: " sym)
        }
        for (sym in actual) {
            if (sym in expected) audit_function(sym)
        }
        exit failed
    }
    ' "$v_work/sorted-symbols" || return 1
    if [ "$v_family/$v_opt" = gcm/2 ]; then
        verify_copy_thunk "$v_assembly" || return 1
    fi
    if [ "$v_opt" = 2 ]; then
        verify_generation "$v_assembly" "$v_target" "$v_opt"
    fi
}

if [ "$#" -eq 5 ] && [ "$1" = --generation ]; then
    test_generation "$2" "$3" "$4" "$5"
    exit 0
fi

[ "$#" -eq 4 ] || [ "$#" -eq 5 ] || usage
verify_shape "$1" "$2" "$3" "$4" "${5:-aes}"
