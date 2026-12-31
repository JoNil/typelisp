#!/usr/bin/env sh
set -eu
ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"
. "$ROOT/scripts/lib-gate.sh"
gate_compiler
. "$ROOT/scripts/lib-native-link.sh"
native_link_detect_host
configure_toolchain
base=${CRYPTO_STACK_SCRUB_WORKDIR:-target/exp/crypto-stack-scrub}
mkdir -p "$base"
work=$(mktemp -d "$base/run.XXXXXX")
sha256sum -c tests/fixtures/crypto-aes/stack-residue-mutants.sha256
cat > "$work/inline-files.txt" <<'EOF'
stdlib/tests/crypto_aes_lifecycle_inline.tl
stdlib/tests/crypto_aes_kat_inline.tl
stdlib/tests/crypto_aes128_gcm_kat_inline.tl
stdlib/tests/crypto_aes128_gcm_inline.tl
stdlib/tests/crypto_aes_core_inline.tl
stdlib/tests/crypto_aes_fips_inline.tl
stdlib/tests/crypto_aes_work_inline.tl
EOF
sha256sum "$COMPILER" "$0" scripts/check-crypto-stack-scrub.sh \
    stdlib/crypto_aes_core.tl stdlib/crypto_aes128_gcm.tl \
    stdlib/crypto_ghash_core.tl stdlib/crypto_secret.tl \
    stdlib/crypto_stack_scrub.tl stdlib/crypto_p256_secret.tl stdlib/crypto_p256.tl \
    stdlib/crypto_prime_curve.tl \
    stdlib/crypto_p256_ecdh.tl stdlib/crypto_random.tl \
    tests/fixtures/crypto-aes/stack-residue.tl \
    tests/fixtures/crypto-aes/stack-residue-mutants.tsv > "$work/inputs.sha256"
set --
while IFS= read -r input; do
    set -- "$@" "$input"
done < "$work/inline-files.txt"
sha256sum "$@" >> "$work/inputs.sha256"

run_probe() {
    probe_output="$work/opt$1-$2"
    build=production
    case "$3" in 16|17|-16|-17|c16|c17|u16|u17) build=injected ;; esac
    if [ "$2" = positive-injected ]; then build=injected; fi
    scripts/check-crypto-stack-scrub.sh "$work/opt$1-$build.s" "$probe_output" "$NL_BOOTSTRAP_TARGET" "$1" "$3" "$build"
    assemble_and_link "$COMPILER" crypto-stack-residue "$probe_output/probe.s" "$probe_output/probe.$NL_OBJ_EXT" "$probe_output/probe$NL_BIN_EXT"
    status=0
    "$probe_output/probe$NL_BIN_EXT" > "$probe_output/stdout" 2> "$probe_output/stderr" || status=$?
    printf '%s\t%s\t%s\t%s\n' "$NL_BOOTSTRAP_TARGET" "$1" "$2" "$status" > "$probe_output/result.tsv"
    if [ "$status" != "$4" ] || [ -s "$probe_output/stdout" ] || [ -s "$probe_output/stderr" ]; then
        echo "residue probe failed: target=$NL_BOOTSTRAP_TARGET opt=$1 mutant=$2 exit=$status expected=$4" >&2
        exit 1
    fi
}

# Wait for the whole wave and publish outputs in manifest order. If more
# than one job fails, the first failure is the one the serial gate reported.
finish_probes() {
    first_failure=0
    for job do
        pid=${job%%:*}
        job_name=${job#*:}
        job_output="$work/opt$opt-$job_name"
        job_status=0
        wait "$pid" || job_status=$?
        [ "$first_failure" -eq 0 ] || continue
        [ ! -s "$job_output.out" ] || cat "$job_output.out"
        [ ! -s "$job_output.err" ] || cat "$job_output.err" >&2
        if [ -f "$job_output/result.tsv" ]; then
            IFS= read -r result < "$job_output/result.tsv"
            printf '%s\n' "$result" >> "$work/results.tsv"
        fi
        first_failure=$job_status
    done
    return "$first_failure"
}

printf 'target\topt\tmutant\texit\n' > "$work/results.tsv"
tab=$(printf '\t')

verify_rep_rejections() {
    input=$1
    opt_level=$2
    # The original store form remains a valid input to the residue gate.
    if ! awk '
        /^_tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_block_bang:$/ { block=1 }
        /^ *\.(size|seh_endproc|globl)( |$)/ { block=0 }
        block && /^    rep stosq$/ { found=1 }
        END { exit !found }
    ' "$input"; then return; fi
    for mutation in unknown-count out-of-frame nonzero-value unknown-value unknown-destination wrong-slot changed-stack backwards missing-wipe \
        octal-count nondecimal-count octal-frame octal-offset octal-spill octal-reload octal-chunks overwritten-spill preserved-spill; do
        output="$work/opt$opt_level-rep-$mutation"
        mkdir -p "$output"
        awk -v mutation="$mutation" -v target="$NL_BOOTSTRAP_TARGET" '
            /^_tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_block_bang:$/ { block=1 }
            /^ *\.(size|seh_endproc|globl)( |$)/ { block=0 }
            block && mutation=="octal-frame" && /^    (subq|addq) \$[1-9][0-9]*, %rsp$/ {
                sub(/\$/,"$0"); mutated=1
            }
            block && /^    leaq [0-9]+\(%rsp\), %r[a-z0-9]+$/ && !array_reg {
                array_reg=$3
                if (mutation=="octal-offset") {
                    sub(/leaq /,"leaq 0"); mutated=1
                }
            }
            block && /^    rep stosq$/ {
                if (mutation=="unknown-count") print "    movq %r10, %rcx"
                if (mutation=="out-of-frame") print "    movl $2147483647, %ecx"
                if (mutation=="nonzero-value") print "    movl $1, %eax"
                if (mutation=="unknown-value") print "    movq %r10, %rax"
                if (mutation=="unknown-destination") print "    movq %r10, %rdi"
                if (mutation=="wrong-slot") print "    leaq (%rsp), %rdi"
                if (mutation=="changed-stack") print "    subq $8, %rsp"
                if (mutation=="backwards") print "    std"
                if (mutation=="octal-count") print "    movl $0102, %ecx"
                if (mutation=="nondecimal-count") print "    movl $0x66, %ecx"
                # 104 lies inside the emitted block fill but sorts below both
                # of its current starting offsets (8 and 16) as a string.
                if (mutation ~ /^(octal-spill|octal-reload|overwritten-spill|preserved-spill)$/) {
                    slot=(mutation=="overwritten-spill" ? "104" : "0")
                    print "    movq %rdi, " (mutation=="octal-spill" ? "0" : "") slot "(%rsp)"
                }
                if (mutation !~ /^(missing-wipe|octal-frame|octal-offset|octal-chunks)$/) mutated=1
                filled=1
            }
            block && filled && mutation=="octal-chunks" && /^    movl \$1, %(esi|edx)$/ {
                sub(/\$1,/,"$01,"); mutated=1
            }
            block && filled && mutation=="missing-wipe" && /^    callq? / {
                print "    nop"; mutated=1; next
            }
            block && filled && slot!="" && /^    callq? / {
                arg=(target ~ /windows/ ? "%rcx" : $2 ~ /^"/ ? array_reg : "%rdi")
                if (!arg) exit 1
                print "    movq " (mutation=="octal-reload" ? "0" : "") slot "(%rsp), " arg
                slot=""
            }
            { print }
            END { if (!mutated) exit 1 }
        ' "$input" > "$output/input.s"
        if [ "$mutation" = preserved-spill ]; then
            scripts/check-crypto-stack-scrub.sh "$output/input.s" "$output" "$NL_BOOTSTRAP_TARGET" "$opt_level" 0 > "$output/stdout" 2> "$output/stderr"
            continue
        fi
        if scripts/check-crypto-stack-scrub.sh "$output/input.s" "$output" "$NL_BOOTSTRAP_TARGET" "$opt_level" 0 > "$output/stdout" 2> "$output/stderr" ||
            ! grep -Fq 'unproved REP STOSQ reclaim interval: block' "$output/stderr"; then
            echo "unproved REP STOSQ was not rejected: target=$NL_BOOTSTRAP_TARGET opt=$opt_level mutation=$mutation" >&2
            exit 1
        fi
    done
}

# Mutate the raw compiled assembly before check-crypto-stack-scrub.sh (MUTANT=0)
# to prove caller-frame leaks and broken caller-frame contracts fail closed.
verify_caller_frame_rejections() {
    input=$1
    opt_level=$2
    # 1. Static caller-frame contract rejections (must fail check-crypto-stack-scrub.sh directly).
    static_mutations="dynamic-caller-rsp missing-cipher-wipe unproved-cipher-wipe shrink-cipher-wipe missing-watch-table sib-dst-cipher-wipe imul3-dst-cipher-wipe multiwrite-cipher-wipe internal-rsi-cipher-wipe seh-savexmm-prologue post-subq-pushq caller-leave non-epilogue-popq non-adjacent-chkstk tail-jump-window"
    if [ "$opt_level" = 2 ]; then
        static_mutations="$static_mutations csr-redef-after-wipe"
    fi
    for mutation in $static_mutations; do
        output="$work/opt$opt_level-cf-static-$mutation"
        mkdir -p "$output"
        expected_err=""
        case "$mutation" in
            dynamic-caller-rsp|seh-savexmm-prologue|post-subq-pushq|caller-leave|non-epilogue-popq|non-adjacent-chkstk)
                expected_err="unproved scrub caller frame geometry:" ;;
            missing-cipher-wipe) expected_err="missing local wipe_words_bang in cipher_bang" ;;
            unproved-cipher-wipe|sib-dst-cipher-wipe|imul3-dst-cipher-wipe|multiwrite-cipher-wipe|internal-rsi-cipher-wipe|csr-redef-after-wipe)
                expected_err="unproved local wipe_words_bang in scrub caller:" ;;
            shrink-cipher-wipe) expected_err="incomplete local wipe_words_bang in cipher_bang:" ;;
            # A 640-byte frame needs no reclaim under a call, but does under a jump.
            tail-jump-window) expected_err="under-coverage: _tl_stdlib_crypto_aes_core_stdlib_crypto_aes_core_cipher_bang block needs" ;;
            missing-watch-table) expected_err="missing or ambiguous public probe watch table" ;;
        esac
        awk -v mutation="$mutation" -v target="$NL_BOOTSTRAP_TARGET" '
            /^_tl_stdlib_crypto_aes128_gcm_stdlib_crypto_aes128_gcm_construct_key:$/ { in_gcm=1 }
            /^_tl_stdlib_crypto_aes_core_stdlib_crypto_aes_core_cipher_bang:$/ { in_cipher=1 }
            /^ *\.(size|section|seh_endproc)( |$)|^\.L_tl_seh_end_[0-9]+:$/ { in_gcm=0; in_cipher=0 }
            mutation=="missing-watch-table" && /^\.globl .*_probe_watch_words$/ { mutated=1; next }
            in_gcm && mutation=="dynamic-caller-rsp" && /^    callq? _tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_tree_bang$/ {
                print "    subq %r10, %rsp"; mutated=1
            }
            in_gcm && mutation=="seh-savexmm-prologue" && /^    subq \$[0-9]+, %rsp$/ {
                print
                print "    movdqu %xmm6, 16(%rsp)"
                print "    .seh_savexmm %xmm6, 16"
                print "    .seh_endprologue"
                mutated=1; next
            }
            in_gcm && mutation=="post-subq-pushq" && /^    subq \$[0-9]+, %rsp$/ {
                print
                print "    pushq %rax"
                mutated=1; next
            }
            in_gcm && mutation=="caller-leave" && /^    callq? _tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_tree_bang$/ {
                print "    leave"; mutated=1
            }
            in_gcm && mutation=="non-epilogue-popq" && /^    callq? _tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_tree_bang$/ {
                print "    popq %r10"; mutated=1
            }
            in_gcm && mutation=="non-adjacent-chkstk" && /^    subq \$[0-9]+, %rsp$/ {
                sz=$2; sub(/^\$/,"",sz); sub(/,$/,"",sz)
                print "    movl $" sz ", %eax"
                print "    call __chkstk"
                print "    nop"
                print "    subq %rax, %rsp"
                mutated=1; next
            }
            in_cipher && mutation=="missing-cipher-wipe" && /^    callq? _tl_stdlib_crypto_secret_stdlib_crypto_secret_wipe_words_bang$/ {
                print "    nop"; mutated=1; next
            }
            in_cipher && mutation=="unproved-cipher-wipe" && /^    callq? _tl_stdlib_crypto_secret_stdlib_crypto_secret_wipe_words_bang$/ {
                print "    movq %r10, %rsi"
                print "    movq %r10, %rdx"
                mutated=1
            }
            in_cipher && mutation=="sib-dst-cipher-wipe" && /^    callq? _tl_stdlib_crypto_secret_stdlib_crypto_secret_wipe_words_bang$/ {
                ptr=(target ~ /windows/ ? "%rcx" : "%rdi")
                print "    movq (%rax,%r10,8), " ptr
                mutated=1
            }
            in_cipher && mutation=="imul3-dst-cipher-wipe" && /^    callq? _tl_stdlib_crypto_secret_stdlib_crypto_secret_wipe_words_bang$/ {
                cnt=(target ~ /windows/ ? "%rdx" : "%rsi")
                print "    imulq $3, %r10, " cnt
                mutated=1
            }
            in_cipher && mutation=="multiwrite-cipher-wipe" && /^    callq? _tl_stdlib_crypto_secret_stdlib_crypto_secret_wipe_words_bang$/ {
                ptr=(target ~ /windows/ ? "%rcx" : "%rdi")
                print "    xchgq " ptr ", %r10"
                mutated=1
            }
            in_cipher && mutation=="internal-rsi-cipher-wipe" && /^    callq? _tl_stdlib_crypto_secret_stdlib_crypto_secret_wipe_words_bang$/ {
                ptr=(target ~ /windows/ ? "%rcx" : "%rdi")
                print "    leaq 16(%rsp), %rsi"
                print "    call _tl_stdlib_crypto_aes_core_stdlib_crypto_aes_core_squeeze_bang"
                print "    movq %rsi, " ptr
                mutated=1
            }
            in_cipher && mutation=="csr-redef-after-wipe" && /^    callq? _tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_block_bang$/ {
                print "    movq %r10, %r15"
                mutated=1
            }
            in_cipher && mutation=="shrink-cipher-wipe" && /^    movl \$8, %(esi|edx)$/ {
                sub(/\$8,/, "$4,"); mutated=1
            }
            in_cipher && mutation=="tail-jump-window" && /^    (subq|addq) \$[0-9]+, %rsp$/ { sub(/\$[0-9]+/, "$640") }
            in_cipher && mutation=="tail-jump-window" && /^    callq? _tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_block_bang$/ {
                tail=$2; next
            }
            tail!="" && /^    ret$/ { print "    jmp " tail; tail=""; mutated=1; next }
            { print }
            END { if (!mutated) exit 1 }
        ' "$input" > "$output/input.s"
        if scripts/check-crypto-stack-scrub.sh "$output/input.s" "$output" "$NL_BOOTSTRAP_TARGET" "$opt_level" 0 production > "$output/stdout" 2> "$output/stderr" ||
            ! grep -Fq "$expected_err" "$output/stderr"; then
            echo "caller-frame static mutation was not rejected: target=$NL_BOOTSTRAP_TARGET opt=$opt_level mutation=$mutation" >&2
            exit 1
        fi
    done

    # 2. Runtime IPRA live-register preservation check across instrument_call + helper (must pass exit 42).
    #    The block scrub becomes a tail jump, so that its probe also runs.
    ipra_out="$work/opt$opt_level-cf-ipra-preserve"
    mkdir -p "$ipra_out"
    awk -v target="$NL_BOOTSTRAP_TARGET" '
        /^_tl_stdlib_crypto_aes128_gcm_stdlib_crypto_aes128_gcm_construct_key:$/ { in_gcm=1 }
        /^_tl_stdlib_crypto_aes_core_stdlib_crypto_aes_core_cipher_bang:$/ { in_cipher=1 }
        /^ *\.(size|section|seh_endproc)( |$)|^\.L_tl_seh_end_[0-9]+:$/ { in_gcm=0; in_cipher=0 }
        in_cipher && /^    callq? _tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_block_bang$/ { tail=$2; next }
        tail!="" && /^    ret$/ { print "    jmp " tail; tail=""; jumped=1; next }
        in_gcm && /^    callq? _tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_tree_bang$/ {
            print "    movabsq $0x1122334455667788, %r8"
            print "    movabsq $0x2233445566778899, %r9"
            print "    movabsq $0x33445566778899aa, %r10"
            if (target !~ /windows/) print "    movabsq $0x445566778899aabb, %r11"
            print
            print "    movq %r8, _tl_ipra_chk_r8(%rip)"
            print "    movq %r9, _tl_ipra_chk_r9(%rip)"
            print "    movq %r10, _tl_ipra_chk_r10(%rip)"
            if (target !~ /windows/) print "    movq %r11, _tl_ipra_chk_r11(%rip)"
            print "    movabsq $0x1122334455667788, %rax"
            print "    cmpq %rax, _tl_ipra_chk_r8(%rip)"
            print "    jne .Lipra_clobbered"
            print "    movabsq $0x2233445566778899, %rax"
            print "    cmpq %rax, _tl_ipra_chk_r9(%rip)"
            print "    jne .Lipra_clobbered"
            print "    movabsq $0x33445566778899aa, %rax"
            print "    cmpq %rax, _tl_ipra_chk_r10(%rip)"
            print "    jne .Lipra_clobbered"
            if (target !~ /windows/) {
                print "    movabsq $0x445566778899aabb, %rax"
                print "    cmpq %rax, _tl_ipra_chk_r11(%rip)"
                print "    jne .Lipra_clobbered"
            }
            print "    jmp .Lipra_ok"
            print ".Lipra_clobbered:"
            print "    ud2"
            print ".Lipra_ok:"
            mutated=1; next
        }
        { print }
        END {
            if (!mutated || !jumped) exit 1
            print ".data"
            print ".p2align 3"
            print "_tl_ipra_chk_r8: .quad 0"
            print "_tl_ipra_chk_r9: .quad 0"
            print "_tl_ipra_chk_r10: .quad 0"
            print "_tl_ipra_chk_r11: .quad 0"
        }
    ' "$input" > "$ipra_out/input.s"
    scripts/check-crypto-stack-scrub.sh "$ipra_out/input.s" "$ipra_out" "$NL_BOOTSTRAP_TARGET" "$opt_level" 0 production > "$ipra_out/check.out" 2> "$ipra_out/check.err"
    assemble_and_link "$COMPILER" crypto-stack-residue "$ipra_out/probe.s" "$ipra_out/probe.$NL_OBJ_EXT" "$ipra_out/probe$NL_BIN_EXT" > "$ipra_out/link.out" 2> "$ipra_out/link.err"
    status=0
    "$ipra_out/probe$NL_BIN_EXT" > "$ipra_out/stdout" 2> "$ipra_out/stderr" || status=$?
    if [ "$status" != 42 ] || [ -s "$ipra_out/stdout" ] || [ -s "$ipra_out/stderr" ]; then
        echo "caller-frame IPRA register preservation failed: target=$NL_BOOTSTRAP_TARGET opt=$opt_level exit=$status" >&2
        exit 1
    fi

    # 3. Runtime planted-key-word and unwiped-local-array rejections (MUTANT=0).
    for mutation in plant-gcm-construct-key-word plant-gcm-construct-marker plant-gcm-open-unaligned plant-cipher-key-word plant-p256-construct-key-word skip-cipher-local-wipe; do
        output="$work/opt$opt_level-cf-runtime-$mutation"
        mkdir -p "$output"
        awk -v mutation="$mutation" -v opt="$opt_level" '
            /^_tl_stdlib_crypto_aes128_gcm_stdlib_crypto_aes128_gcm_construct_key:$/ { fn="gcm_construct" }
            /^_tl_stdlib_crypto_aes128_gcm_stdlib_crypto_aes128_gcm_open:$/ { fn="gcm_open" }
            /^_tl_stdlib_crypto_aes_core_stdlib_crypto_aes_core_cipher_bang:$/ { fn="cipher" }
            /^_tl_stdlib_crypto_p256_secret_stdlib_crypto_p256_secret_construct:$/ { fn="p256_construct" }
            /^ *\.(size|section|seh_endproc)( |$)|^\.L_tl_seh_end_[0-9]+:$/ { fn="" }
            mutation=="skip-cipher-local-wipe" && fn=="cipher" && /^    callq? _tl_stdlib_crypto_secret_stdlib_crypto_secret_wipe_words_bang$/ {
                print "    jmp .Lcf_skip_wipe"
                print
                print ".Lcf_skip_wipe:"
                mutated=1
                next
            }
            fn=="gcm_construct" && (mutation=="plant-gcm-construct-key-word" || mutation=="plant-gcm-construct-marker") &&
                /^    callq? _tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_tree_bang$/ {
                off=(opt==2 ? 200 : 40)
                print "    movq " off "(%rsp), %r10"
                print "    movq %r10, _tl_caller_plant_saved(%rip)"
                if (mutation=="plant-gcm-construct-marker")
                    print "    movabsq $0x4d53435255425331, %r10"
                else
                    print "    movq _tl_stack_residue_probe_watch_words+16(%rip), %r10"
                print "    movq %r10, " off "(%rsp)"
                print
                print "    movq _tl_caller_plant_saved(%rip), %r10"
                print "    movq %r10, " off "(%rsp)"
                mutated=1; need_saved=1; next
            }
            fn=="gcm_open" && mutation=="plant-gcm-open-unaligned" &&
                /^    callq? _tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_tree_bang$/ {
                print "    movq 3(%rsp), %r10"
                print "    movq %r10, _tl_caller_plant_saved(%rip)"
                print "    movq _tl_stack_residue_probe_watch_words+16(%rip), %r10"
                print "    movq %r10, 3(%rsp)"
                print
                print "    movq _tl_caller_plant_saved(%rip), %r10"
                print "    movq %r10, 3(%rsp)"
                mutated=1; need_saved=1; next
            }
            fn=="cipher" && mutation=="plant-cipher-key-word" &&
                /^    callq? _tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_block_bang$/ {
                print "    movq 0(%rsp), %r10"
                print "    movq %r10, _tl_caller_plant_saved(%rip)"
                print "    movq _tl_stack_residue_probe_watch_words+16(%rip), %r10"
                print "    movq %r10, 0(%rsp)"
                print
                print "    movq _tl_caller_plant_saved(%rip), %r10"
                print "    movq %r10, 0(%rsp)"
                mutated=1; need_saved=1; next
            }
            fn=="p256_construct" && mutation=="plant-p256-construct-key-word" &&
                /^    callq? _tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_tree_bang$/ {
                print "    movq 16(%rsp), %r10"
                print "    movq %r10, _tl_caller_plant_saved(%rip)"
                print "    movq _tl_stack_residue_probe_watch_words+16(%rip), %r10"
                print "    movq %r10, 16(%rsp)"
                print
                print "    movq _tl_caller_plant_saved(%rip), %r10"
                print "    movq %r10, 16(%rsp)"
                mutated=1; need_saved=1; next
            }
            { print }
            END {
                if (!mutated) exit 1
                if (need_saved) {
                    print ".data"
                    print ".p2align 3"
                    print "_tl_caller_plant_saved:"
                    print "    .quad 0"
                }
            }
        ' "$input" > "$output/input.s"
        scripts/check-crypto-stack-scrub.sh "$output/input.s" "$output" "$NL_BOOTSTRAP_TARGET" "$opt_level" 0 production > "$output/check.out" 2> "$output/check.err"
        assemble_and_link "$COMPILER" crypto-stack-residue "$output/probe.s" "$output/probe.$NL_OBJ_EXT" "$output/probe$NL_BIN_EXT" > "$output/link.out" 2> "$output/link.err"
        status=0
        "$output/probe$NL_BIN_EXT" > "$output/stdout" 2> "$output/stderr" || status=$?
        if [ "$status" != 1 ] || [ -s "$output/stdout" ] || [ -s "$output/stderr" ]; then
            echo "caller-frame planted leak was not rejected: target=$NL_BOOTSTRAP_TARGET opt=$opt_level mutation=$mutation exit=$status" >&2
            exit 1
        fi
    done
}

negative_count=0
for opt in 1 2; do
    "$COMPILER" test --batch "$work/inline-files.txt" \
        --stdlib-root "$ROOT/stdlib" --opt-level "$opt"
    # Stack-residue probes inspect and rewrite emitted stdlib crypto bodies at
    # opt 1 and 2 rather than linking against libstdlib.a.
    for build in production injected; do
        set --
        if [ "$build" = injected ]; then set -- --cfg test; fi
        "$COMPILER" compile tests/fixtures/crypto-aes/stack-residue.tl \
            --stdlib-root "$ROOT/stdlib" --no-prebuilt-stdlib \
            --target "$NL_BOOTSTRAP_TARGET" "$@" \
            --opt-level "$opt" -o "$work/opt$opt-$build.s"
    done
    verify_rep_rejections "$work/opt$opt-production.s" "$opt"
    verify_caller_frame_rejections "$work/opt$opt-production.s" "$opt"
    # Keep fixture compilation serial. Independent assembly audits,
    # assembly, links and executions share the four probe slots.
    set --
    while IFS="$tab" read -r name phase expected; do
        case "$name" in ''|\#*) continue ;; esac
        case "$phase" in 0|[1-9]|1[0-7]|-[1-9]|-1[0-7]|c[1-9]|c1[0-7]|u[1-9]|u1[0-7]) ;; *) finish_probes "$@"; echo 'invalid residue mutant phase' >&2; exit 1 ;; esac
        case "$name" in *[!a-z0-9-]*) finish_probes "$@"; echo 'invalid residue mutant name' >&2; exit 1 ;; esac
        if [ "$expected" != 42 ]; then negative_count=$((negative_count + 1)); fi
        output="$work/opt$opt-$name"
        run_probe "$opt" "$name" "$phase" "$expected" > "$output.out" 2> "$output.err" &
        set -- "$@" "$!:$name"
        if [ "$#" -eq 4 ]; then
            finish_probes "$@"
            set --
        fi
    done < tests/fixtures/crypto-aes/stack-residue-mutants.tsv
    finish_probes "$@"
done
echo "crypto stack residue coverage: both native optimization levels, $negative_count pinned negative probes, and caller-frame rejections passed ($work)"
