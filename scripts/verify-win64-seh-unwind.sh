#!/usr/bin/env sh
set -eu

# verify-win64-seh-unwind.sh - Windows unwind descriptions of rbp-framed
# prologues (#7564). Needs a Windows host with clang, lld-link and
# llvm-readobj and llvm-objdump.
#
# 1. Savereg oracle. src/tests/compiler_backend_seh_savereg_fixture.tl emits
#    framed prologues through the backend's own entry and save splice. The
#    unwind rows the assembler encodes (near and far GP saves, XMM saves, a
#    probed allocation, no frame register) must equal
#    tests/fixtures/win64-seh/savereg-oracle.expected.
# 2. Virtual unwind. tests/fixtures/win64-seh/win64_seh_unwind.tl at
#    --opt-level 2 must keep seh-victim-framed as a described rbp frame and
#    seh-victim-fpo as a push prologue, and seh-victim-anchored must reach the
#    probe through a cold %rbp-anchored frame below 1 KiB (UWOP_SET_FPREG).
#    seh-victim-value and seh-victim-extern-value reach it through function
#    values.
#    Linked with driver.s.in, its probe
#    unwinds through each victim with RtlVirtualUnwind and must recover every
#    nonvolatile register the driver seeded, and the driver's %rsp and %rip.
# 3. Direct builds. Check the linked ordinary and bounds-failure return PCs
#    with RtlVirtualUnwind, without taking a failing branch. At -O2 the checked
#    functions must be the framed MIR bodies mir_route_fixture.tl emits.
# 4. Outlined runs. At -O2 sum1..sum3 of outlined.tl share one helper, which
#    lies outside every linked .pdata range. A fault inside it must unwind
#    through the caller's rows.
# 5. Merged tails. One arm of outlined.tl's `either` jumps into the other. A
#    fault in the shared end must unwind by the rows of `either`.
# 6. Late prologue. `forked` has code without a frame, then the range of its
#    calling arm. A fault in that range and ahead of it must unwind. The warm
#    switch `switched` must do the same.

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

. "$ROOT/scripts/lib-gate.sh"
. "$ROOT/scripts/lib-pe-resources.sh"

case "$(uname -s)" in
    MINGW* | MSYS* | CYGWIN*) ;;
    *) fail "win64 SEH unwind verification needs a Windows host" ;;
esac

gate_compiler
gate_compiler_absolute
gate_require_compiler

for tool in clang lld-link llvm-readobj llvm-objdump cygpath; do
    command -v "$tool" >/dev/null 2>&1 \
        || fail "win64 SEH unwind verification requires $tool"
done

FIXTURES="$ROOT/tests/fixtures/win64-seh"
WORK="$ROOT/target/win64-seh-unwind-verify"
rm -rf "$WORK"
mkdir -p "$WORK"

# Each function's name, then its frame register and unwind codes. A function
# without a symbol of its own keeps its `+0x...` offset, so it never merges
# into the rows of the symbol before it.
unwind_rows() {
    llvm-readobj --unwind "$1" | tr -d '\r' | sed -n \
        -e 's/^ *StartAddress: \(.*[^ ]\) *(0x[0-9A-Fa-f]*)$/\1/p' \
        -e 's/^ *\(FrameRegister: .*\)/\1/p' \
        -e 's/^ *\(0x[0-9A-F]*: .*\)/\1/p'
}

# The rows of function $2 in rows file $1.
function_rows() {
    awk -v name="$2" '
        /^0x/ || /^FrameRegister:/ { if (on) print; next }
        { on = ($0 == name) }
    ' "$1"
}

count_rows() {
    printf '%s\n' "$1" | grep -c "$2" || true
}

"$COMPILER" run src/tests/compiler_backend_seh_savereg_fixture.tl \
    --stdlib-root "$ROOT/stdlib" \
    --stdlib-root "$ROOT/src" \
    -- "$WORK/oracle.s"
clang --target=x86_64-pc-windows-msvc -c "$WORK/oracle.s" -o "$WORK/oracle.obj"
unwind_rows "$WORK/oracle.obj" > "$WORK/oracle.rows"
# A Windows checkout may give the expected file CRLF line endings.
tr -d '\r' < "$FIXTURES/savereg-oracle.expected" > "$WORK/oracle.expected"
diff -u "$WORK/oracle.expected" "$WORK/oracle.rows" \
    || fail "win64 SEH savereg oracle rows differ from tests/fixtures/win64-seh/savereg-oracle.expected"
"$COMPILER" assemble "$WORK/oracle.s" -o "$WORK/oracle-typelisp.obj" --target windows-x86_64
unwind_rows "$WORK/oracle-typelisp.obj" > "$WORK/oracle-typelisp.rows"
diff -u "$WORK/oracle.rows" "$WORK/oracle-typelisp.rows" \
    || fail "TypeLisp and clang disagree on savereg unwind actions"
echo "win64 SEH savereg oracle rows match"

# Closed executable emission may share instructions inside cold function
# bodies. The shared run is a leaf and its callers retain their unwind rows.
"$COMPILER" compile tests/integration/c60_cold_opt.tl \
    --target windows-x86_64 \
    --opt-level 2 \
    --stdlib-root "$ROOT/stdlib" \
    --no-prebuilt-stdlib \
    --cfg closed-executable-image \
    -o "$WORK/cold-outline.s"
grep -q '^    call \.Lmir_helper_' "$WORK/cold-outline.s" \
    || fail "closed Win64 executable did not outline cold instructions"
"$COMPILER" assemble "$WORK/cold-outline.s" -o "$WORK/cold-outline.obj" --target windows-x86_64
llvm-readobj --unwind "$WORK/cold-outline.obj" > "$WORK/cold-outline.unwind"
grep -q 'StartAddress: _tl_c60_cold_opt_cold_shared_a ' "$WORK/cold-outline.unwind" \
    || fail "outlined cold function has no Win64 unwind row"
echo "closed Win64 executable outlined cold instructions and retained unwind rows"

"$COMPILER" compile "$FIXTURES/win64_seh_unwind.tl" \
    --target windows-x86_64 \
    --opt-level 2 \
    --stdlib-root "$ROOT/stdlib" \
    --no-prebuilt-stdlib \
    -o "$WORK/fixture.s"
cp "$FIXTURES/driver.s.in" "$WORK/driver.s"
"$COMPILER" assemble "$WORK/fixture.s" -o "$WORK/fixture.obj" --target windows-x86_64
clang --target=x86_64-pc-windows-msvc -c "$WORK/driver.s" -o "$WORK/driver.obj"
unwind_rows "$WORK/fixture.obj" > "$WORK/fixture.rows"

framed=$(function_rows "$WORK/fixture.rows" 'tl_seh_victim_framed$typelisp')
fpo=$(function_rows "$WORK/fixture.rows" 'tl_seh_victim_fpo$typelisp')
printf 'seh-victim-framed:\n%s\nseh-victim-fpo:\n%s\n' "$framed" "$fpo"
[ "$(count_rows "$framed" '^FrameRegister: -$')" -eq 1 ] \
    && [ "$(count_rows "$framed" 'SET_FPREG')" -eq 0 ] \
    && [ "$(count_rows "$framed" 'PUSH_NONVOL reg=RBP$')" -eq 1 ] \
    && [ "$(count_rows "$framed" 'SAVE_NONVOL reg=')" -ge 2 ] \
    && [ "$(count_rows "$framed" 'SAVE_XMM128 reg=XMM6,')" -eq 1 ] \
    || fail "seh-victim-framed is not a described rbp frame with GP and XMM saves"
[ "$(count_rows "$fpo" '^FrameRegister: -$')" -eq 1 ] \
    && [ "$(count_rows "$fpo" 'PUSH_NONVOL reg=')" -ge 1 ] \
    && [ "$(count_rows "$fpo" 'SAVE_NONVOL')" -eq 0 ] \
    && [ "$(count_rows "$fpo" 'SET_FPREG')" -eq 0 ] \
    || fail "seh-victim-fpo is not a push prologue"
# A cold frame of 128..1023 bytes anchored at %rbp = %rsp + A.
anchored=$(function_rows "$WORK/fixture.rows" '_tl_win64_seh_unwind_seh_anchored_frame')
printf 'seh-anchored-frame:\n%s\n' "$anchored"
anchored_alloc=$(printf '%s\n' "$anchored" | sed -n 's/.*ALLOC_[A-Z]* size=\([0-9]*\)$/\1/p')
[ "$(count_rows "$anchored" '^FrameRegister: RBP ')" -eq 1 ] \
    && [ "$(count_rows "$anchored" 'SET_FPREG reg=RBP, offset=')" -eq 1 ] \
    && [ "$(count_rows "$anchored" 'PUSH_NONVOL reg=RBP$')" -eq 1 ] \
    && [ "$(count_rows "$anchored" 'ALLOC_')" -eq 1 ] \
    && [ "$anchored_alloc" -ge 128 ] && [ "$anchored_alloc" -le 1023 ] \
    || fail "seh-anchored-frame is not a described %rbp-anchored frame of 128..1023 bytes"

# Small Platform leaf entries share the driver's RSI/RDI preservation frame
# (8-byte alignment frame; the Internal body reserves no shadow space, #8438).
bridge=$(function_rows "$WORK/fixture.rows" '__tl$c_entry')
[ "$(count_rows "$bridge" 'ALLOC_SMALL size=8$')" -eq 1 ] \
    && [ "$(count_rows "$bridge" 'PUSH_NONVOL reg=RSI$')" -eq 1 ] \
    && [ "$(count_rows "$bridge" 'PUSH_NONVOL reg=RDI$')" -eq 1 ] \
    || fail "shared Platform frame does not describe RSI/RDI saves"
for entry in tl_seh_victim_framed tl_seh_victim_fpo; do
    awk -v entry="$entry" '
        $0 == entry ":" {
            found = 1
            if (getline <= 0 || $0 != "    leaq " entry "$typelisp(%rip), %r11") exit 1
            if (getline <= 0 || $0 != "    jmp __tl$c_entry") exit 1
        }
        END { if (!found) exit 1 }
    ' "$WORK/fixture.s" || fail "$entry is not a stack-neutral leaf into the shared Platform frame"
done

# The driver's default manifest (scripts/lib-pe-resources.sh).
pe_manifest_res "$WORK" || fail "cannot write the default manifest"
lld-link -NOLOGO \
    "$(cygpath -aw "$WORK/fixture.obj")" \
    "$(cygpath -aw "$WORK/manifest.res")" \
    "$(cygpath -aw "$WORK/driver.obj")" \
    "-OUT:$(cygpath -aw "$WORK/fixture.exe")" \
    -SUBSYSTEM:CONSOLE -ENTRY:_tl_start -NODEFAULTLIB kernel32.lib ntdll.lib
status=0
"$WORK/fixture.exe" < /dev/null > "$WORK/run.out" 2>&1 || status=$?
cat "$WORK/run.out"
[ "$status" -eq 0 ] \
    && grep -q '^framed mismatch=0 ' "$WORK/run.out" \
    && grep -q '^fpo mismatch=0 ' "$WORK/run.out" \
    && grep -q '^anchored mismatch=0 ' "$WORK/run.out" \
    && grep -q '^value mismatch=0 ' "$WORK/run.out" \
    && grep -q '^extern-value mismatch=0 ' "$WORK/run.out" \
    || fail "virtual unwind through the win64 SEH fixture did not recover the seeded registers (exit $status)"
echo "win64 SEH virtual unwind recovered every seeded register"

# Derive stack depth and GP save order from LLVM disassembly, following
# jae over the success epilogue. Compare the depth with LLVM's unwind
# report before asking Windows to recover the caller and register values.
guarded_calls() {
    llvm-readobj --unwind "$1" > "$1.unwind"
    llvm-objdump -d --no-show-raw-insn --no-print-imm-hex "$1" > "$1.dis"
    awk -v entries="$1.entries" '
        BEGIN {
            reg["%rbx"]=3; reg["%rbp"]=5; reg["%rsi"]=6; reg["%rdi"]=7
            for (i=12; i<=15; i++) reg["%r" i]=i
        }
        { sub(/\r$/, "") }
        NR == FNR {
            gsub(/[()]/, "")
            if ($1 == "StartAddress:") { fn=tolower($NF); start[fn]=1 }
            if ($1 == "EndAddress:") stop[tolower($NF)]=1
            if ($2 == "PUSH_NONVOL") seh[fn]+=8
            if ($2 ~ /^ALLOC_/) seh[fn]+=substr($3, 6)+0
            next
        }
        $1 ~ /^[0-9a-f]+:$/ {
            sub(/^0+/, "", $1)
            pc = "0x" substr($1, 1, length($1)-1)
            if (pc in stop) entry=""
            if (pc in start) entry=pc
            if ($2 == "callq") called[$3]=1
            addr[++n]=pc; at[pc]=n; owner[n]=entry
            op[n]=$2; arg[n]=$3; dest[n]=$4
            if ($2 == "jae" && op[n-1] == "cmpq" && arg[n-1] ~ /^\$[23],$/)
                guard[n]=(arg[n-1] == "$2,")
        }
        function require(ok, why) {
            if (!ok) { print "guarded PE", pc, why > "/dev/stderr"; exit 1 }
        }
        function check(branch, located,    i, pushes, alloc, saved, ordinary, taken, target, depth) {
            pc=addr[branch]
            entry=owner[branch]
            require(entry in called, "guard outside a called function")
            for (i=at[entry]; owner[i] == entry; i++) {
                if (i == branch) {
                    i=at[arg[i]]
                    require(i > branch && owner[i] == entry, "missing guard target")
                    taken=1
                }
                pc=addr[i]
                if (op[i] == "pushq") {
                    require(!alloc && (arg[i] in reg), "unexpected push")
                    saved=saved " " reg[arg[i]]; pushes++
                } else if (op[i] == "subq" && dest[i] == "%rsp" && arg[i] ~ /^\$[0-9]+,$/) {
                    alloc+=substr(arg[i], 2)+0
                } else if (op[i] == "callq") {
                    depth=8*pushes+alloc
                    require(depth % 16 == 8 && owner[i+1] == entry, "alignment or coverage")
                    require(depth == seh[entry], "actual " depth " vs SEH " seh[entry] " at " addr[i+1])
                    target=arg[i]
                    require(target ~ /^0x/, "expected a direct call")
                    print addr[i+1], depth, (taken && located), saved
                    if (!taken) {
                        require(!ordinary && (!add || add == target), "different ordinary calls")
                        add=target; ordinary=1
                    } else {
                        require(op[i+1] == "ud2", "missing abort trap")
                        if (located) {
                            require(ordinary, "missing idx0 call")
                            site=target; idx0++
                        } else {
                            require(alloc >= 32 && (!plain || plain == target), "plain guard home or target")
                            plain=target
                            if (ordinary) caller++; else idx++
                        }
                        print entry > entries
                        return
                    }
                } else {
                    require(op[i] !~ /^(j|pop|push|leave|enter|ret)/ && dest[i] !~ /^%[er]sp$/,
                            "unexpected control or stack change")
                }
            }
            require(0, "missing guard call")
        }
        END {
            for (b in guard) check(b, guard[b])
            require(idx0 == 1 && idx == 1 && caller == 1 && plain != site && add != plain && add != site,
                    "expected three distinct guards")
        }
    ' "$1.unwind" "$1.dis" > "$1.pcs" || fail "cannot identify guarded calls in $1"
}

# One line per function of disassembly $1: its instructions without addresses
# and branch targets. With a list $2, only the functions entered there.
bodies() {
    awk -v entries="${2:-}" '
        BEGIN { while (entries != "" && (getline line < entries) > 0) want[line]=1 }
        { sub(/\r$/, "") }
        function flush() { if (body != "" && on) print body; body="" }
        /^[0-9a-f]+ <.*>:$/ { flush(); on=(entries == ""); next }
        $1 ~ /^[0-9a-f]+:$/ {
            sub(/^0+/, "", $1)
            pc = "0x" substr($1, 1, length($1)-1)
            if (entries != "" && (pc in want)) { flush(); on=1 }
            text=$2
            if ($2 !~ /^(call|j)/) for (i=3; i<=NF; i++) text=text " " $i
            body=body text ";"
            if (entries != "" && $2 == "ud2") { flush(); on=0 }
        }
        END { flush() }
    ' "$1" | sort
}

# Executable emission reaches typed MIR, but falls back to legacy text without
# a diagnostic. At -O2 the fixture proves MIR emits these three functions, and
# each image below must contain exactly the same three bodies.
"$COMPILER" run src/tests/mir_route_fixture.tl \
    --stdlib-root "$ROOT/stdlib" \
    --stdlib-root "$ROOT/src" \
    -- "$FIXTURES/guarded.tl" 2 "$ROOT/stdlib" "$WORK/guarded-mir.obj" \
    _tl_guarded_idx0 _tl_guarded_idx _tl_guarded_caller \
    || fail "-O2 does not emit the guarded functions through MIR"
llvm-objdump -d --no-show-raw-insn --no-print-imm-hex \
    --disassemble-symbols=_tl_guarded_idx0,_tl_guarded_idx,_tl_guarded_caller \
    "$WORK/guarded-mir.obj" > "$WORK/guarded-mir.dis"
bodies "$WORK/guarded-mir.dis" > "$WORK/guarded-mir.bodies"
[ "$(grep -c 'ud2;$' "$WORK/guarded-mir.bodies")" -eq 3 ] \
    || fail "expected three MIR bodies"

# Direct executable emission reaches MIR. compile + assemble does not.
for level in 1 2; do
    for route in source prebuilt; do
        image="$WORK/guarded-$level-$route.exe"
        if [ "$route" = source ]; then
            set -- --no-prebuilt-stdlib
            cache=miss
        else
            set -- --sysroot "$(dirname -- "$COMPILER")"
            cache=hit
        fi
        "$COMPILER" build "$FIXTURES/guarded.tl" --target windows-x86_64 \
            --opt-level "$level" --stdlib-root "$ROOT/stdlib" "$@" \
            --message-format json-telemetry -o "$image" > "$image.events" \
            || { cat "$image.events" >&2; fail "guarded build failed"; }
        grep -q '"tool":"typelisp-static-pe-v1","exit_code":0' "$image.events" &&
            grep -q '"cache":"prebuilt-stdlib".*"result":"'"$cache"'"' "$image.events" \
            || fail "expected closed PE with $route stdlib"
        status=0
        "$image" || status=$?
        [ "$status" = 28 ] || fail "$image index 0 returned $status"
        status=0
        "$image" one || status=$?
        [ "$status" = 42 ] || fail "$image index 1 returned $status"
        guarded_calls "$image"
        if [ "$level" = 2 ]; then
            bodies "$image.dis" "$image.entries" > "$image.bodies"
            diff -u "$WORK/guarded-mir.bodies" "$image.bodies" \
                || fail "$image does not hold the framed -O2 MIR bodies"
        fi
        while read -r pc depth located saved; do
            echo "$image return $pc depth $depth located $located saved $saved"
            "$image" "$((pc))" "$depth" "$located" $saved \
                || fail "$image unwind at $pc failed (exit $?)"
        done < "$image.pcs"
    done
done

# The helper that sum1..sum3 of $1 share: the call after `add`, whose argument
# tells the three apart. Windows unwinds a PC in no .pdata range as a leaf's.
outlined_helper() {
    llvm-readobj --unwind "$1" > "$1.unwind"
    llvm-objdump -d --no-show-raw-insn --no-print-imm-hex "$1" > "$1.dis"
    # Addresses compare as text: lower case, one length.
    awk '
        function key(pc) {
            sub(/^0x/, "", pc); pc=tolower(pc)
            while (length(pc) < 16) pc="0" pc
            return "x" pc
        }
        function covered(pc,    i) {
            for (i=1; i<=n; i++) if (lo[i] <= pc && pc < hi[i]) return 1
            return 0
        }
        function die(why) { print "outlined PE: " why > "/dev/stderr"; bad=1; exit 1 }
        { sub(/\r$/, "") }
        NR == FNR {
            gsub(/[()]/, "")
            if ($1 == "StartAddress:") lo[++n]=key($NF)
            if ($1 == "EndAddress:") hi[n]=key($NF)
            next
        }
        $1 ~ /^[0-9a-f]+:$/ {
            pc=key(substr($1, 1, length($1)-1))
            op[pc]=$2; follows[last]=pc; last=pc
            if (sum == 3) {
                if (!covered(pc)) die("no unwind row covers the return to a sum")
                sums++; sum=0
            }
            if ($2 == "movl" && $3 ~ /^\$100[123],$/ && $4 == "%ecx") sum=1
            else if (sum && $2 == "callq") {
                if (sum == 2 && !helper) helper=$3
                if (sum == 2 && $3 != helper) die("the sums share no helper")
                sum++
            } else if (sum && $2 ~ /^ret/) die("a sum calls no helper")
        }
        END {
            if (bad) exit 1
            if (sums != 3) die("expected three sums")
            for (pc=key(helper); pc in op; pc=follows[pc]) {
                if (covered(pc)) die("a .pdata range covers the helper")
                if (op[pc] ~ /^(call|push|pop|j)/) die("the helper is no leaf")
                if (op[pc] ~ /^ret/) { print helper; exit 0 }
            }
            die("the helper does not return")
        }
    ' "$1.unwind" "$1.dis"
}

image="$WORK/outlined.exe"
"$COMPILER" build "$FIXTURES/outlined.tl" --target windows-x86_64 \
    --opt-level 2 --stdlib-root "$ROOT/stdlib" --no-prebuilt-stdlib \
    -o "$image" || fail "outlined build failed"
helper=$(outlined_helper "$image") || fail "$image shares no leaf helper"
status=0
"$image" || status=$?
[ "$status" = 116 ] || fail "$image returned $status"
status=0
"$image" fault || status=$?
[ "$status" = 42 ] || fail "$image did not unwind out of the helper at $helper (exit $status)"
echo "win64 unwind left the shared helper at $helper"

# Each arm of `either` loads its own number, then runs the shared end or jumps
# to it.
awk '
    /^[[:space:]]*[0-9a-f]+:/ {
        if (arm) { arms++; if ($2 == "jmp") jumps++ }
        arm=($2 == "movl" && $3 ~ /^\$200[12],$/ && $4 == "%ecx")
    }
    END { exit !(arms == 2 && jumps == 1) }
' "$image.dis" || fail "$image merges no tail of either"
status=0
"$image" fault tail || status=$?
[ "$status" = 42 ] || fail "$image did not unwind out of a merged tail (exit $status)"
echo "win64 unwind left the merged tail"

"$COMPILER" run src/tests/mir_route_fixture.tl \
    --stdlib-root "$ROOT/stdlib" \
    --stdlib-root "$ROOT/src" \
    -- "$FIXTURES/outlined.tl" 2 "$ROOT/stdlib" "$WORK/forked.obj" \
    _tl_outlined_forked _tl_outlined_switched \
    || fail "-O2 does not emit forked and switched through MIR"
llvm-readobj --unwind "$WORK/forked.obj" > "$WORK/forked.obj.unwind"
for fn in forked switched; do
    [ "$(grep -c "StartAddress: _tl_outlined_$fn +0x" "$WORK/forked.obj.unwind")" -eq 1 ] \
        || fail "$fn does not have a late unwind range"
done
for arm in fork switch; do
    set -- fault "$arm"
    for place in late ahead; do
        set -- "$@" "$place"
        status=0
        "$image" "$@" || status=$?
        [ "$status" = 42 ] || fail "$image did not unwind out of the $arm arm ($place, exit $status)"
    done
done
echo "win64 unwind left the late frame and the code ahead of it"

# Form (a) shrink-wrap places the saving block at the frontier. A cold frontier
# makes that block cold; cold sinking must not move it behind framed body
# blocks, which would put their calls and stack traffic ahead of the prologue
# and the .pdata range start (#11985).
"$COMPILER" compile "$FIXTURES/shrinkwrap_cold_sink.tl" \
    --target windows-x86_64 \
    --opt-level 2 \
    --stdlib-root "$ROOT/stdlib" \
    --no-prebuilt-stdlib \
    -o "$WORK/cold-sink.s" || fail "cold-sink fixture compile failed"
awk '
    /^_tl_shrinkwrap_cold_sink_f:/ { infn = 1; next }
    infn && (/^\.size _tl_shrinkwrap_cold_sink_f,/ || /^\.section / || /^\.L_tl_seh_end_/) { exit }
    infn && (/__shrinkwrap_save:/ || /^\.Lmir_seh_[0-9]+:$/) { seen = 1; next }
    infn && !seen && (/call/ || /%rsp/) { bad = 1 }
    infn && seen && /^    subq \$[0-9]+, %rsp$/ { pro = 1 }
    END { exit !(seen && !bad && pro) }
' "$WORK/cold-sink.s" \
    || fail "cold-sink fixture has framed code before its saving block"
"$COMPILER" assemble "$WORK/cold-sink.s" -o "$WORK/cold-sink.obj" \
    --target windows-x86_64 || fail "cold-sink fixture assemble failed"
llvm-readobj --unwind "$WORK/cold-sink.obj" > "$WORK/cold-sink.unwind"
[ "$(grep -c 'StartAddress: _tl_shrinkwrap_cold_sink_f +0x' "$WORK/cold-sink.unwind")" -eq 1 ] \
    || fail "cold-sink fixture range does not start at its saving block"
echo "win64 unwind keeps the shrink-wrap saving block inside the prologue range"
