#!/usr/bin/env sh
set -eu

# verify-pic-relocations.sh - object and run gate for --pic assembly/fixups.
#
# A probe checks the shape of the assembly, its fixup table and its objects.
# tests/fixtures/pic/static_arrays.tl then runs at -O0, -O1, -O2 and -Os. A
# start stub stores each fixup row's target address in its slot and calls the
# exported pic_run, in an image loaded away from its target's default base.
# Linux also runs the Windows target: it links the PE, then calls its flat
# image through the Win64 ABI from an ELF wrapper.

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

HOST_OS=linux
case "$(uname -s)" in
    Linux*) HOST_OS=linux ;;
    MINGW* | MSYS* | CYGWIN*) HOST_OS=windows ;;
    *)
        echo "PIC relocation verification is unsupported on this host" >&2
        exit 1
        ;;
esac

. "$ROOT/scripts/lib-gate.sh"
gate_compiler
gate_require_compiler

WORKDIR="$ROOT/target/pic-relocation-verify/$HOST_OS"
rm -rf "$WORKDIR"
mkdir -p "$WORKDIR"

FIXTURE="$WORKDIR/pic_probe.tl"
cat > "$FIXTURE" <<'EOF'
(import stdlib.string)

(define greeting : String "hi")
(define farewell : String "bye")
(define answer : i64 42)
(define (str-len [s : (& r str)]) : i64
  (string.string-length s))
(define (len-fn) : i64
  (+ (string.string-length greeting) (+ (string.string-length farewell) (str-len "world"))))
(define fn-value : (-> i64) len-fn)
(define (main) : i64
  (+ answer (len-fn)))
EOF

compile_pic() {
    _target=$1
    _asm=$2
    _source=$3
    _level=$4
    shift 4
    if ! "$COMPILER" compile "$_source" "$@" \
        --pic \
        --opt-level "$_level" \
        --target "$_target" \
        -o "$_asm" \
        --stdlib-root "$ROOT/stdlib" \
        --stdlib-root "$ROOT/src" \
        > "$WORKDIR/compile.$_target.stdout" \
        2> "$WORKDIR/compile.$_target.stderr"; then
        echo "PIC compile of $_source failed for $_target at -O$_level $*" >&2
        sed 's/^/  /' "$WORKDIR/compile.$_target.stdout" >&2 || true
        sed 's/^/  /' "$WORKDIR/compile.$_target.stderr" >&2 || true
        return 1
    fi
}

verify_debug_pic() {
    cmp "$1.fixups" "$2.fixups" || fail "Debug changed PIC fixups for $1"
    if [ "$HOST_OS" = windows ]; then
        llvm-readobj --sections --relocations "$3" > "$3.relocs"
    else
        objdump -h -r "$3" > "$3.relocs"
    fi
    awk -v target="$4" '
        $1 == "Section" { section = $3 }
        /^RELOCATION RECORDS FOR / { section = substr($4, 2, length($4) - 3) }
        $2 ~ /^(tl_backtrace_(map|string)_data|(\.data\.rel\.ro)?\.typelisp_backtrace|\.rdata\$TLB[ST][MZ]?)$/ { bad = 1 }
        section == ".debug_line" && $2 == "R_X86_64_64" { line = 1 }
        section == ".eh_frame" && $2 == "R_X86_64_PC32" { unwind = 1 }
        section == ".debug$S" && $2 == "IMAGE_REL_AMD64_SECREL" { line = 1 }
        section == ".debug$S" && $2 == "IMAGE_REL_AMD64_SECTION" { index_reloc = 1 }
        section == ".pdata" && $2 == "IMAGE_REL_AMD64_ADDR32NB" { unwind = 1 }
        $2 ~ /^R_X86_64_(64|32|32S)$/ && section !~ /^\.debug_(line|info|aranges|ranges|rnglists)$/ { bad = 1 }
        $2 ~ /^IMAGE_REL_AMD64_ADDR(64|32)$/ { bad = 1 }
        section ~ /^\.(data|rodata|rdata)$/ { bad = 1 }
        END { exit bad || !line || !unwind || (target == "windows" && !index_reloc) }
    ' "$3.relocs" || fail "Unexpected PIC debug relocations in $3.relocs"
}

validate_fixups() {
    _asm=$1
    _fixups=$2
    _rows="$WORKDIR/fixup.rows"

    if ! [ -s "$_fixups" ]; then
        echo "missing PIC fixup table: $_fixups" >&2
        return 1
    fi
    if grep -F " - .L_tl_pic_image_base" "$_asm" >/dev/null; then
        echo "PIC assembly still contains cross-section image-base expressions" >&2
        return 1
    fi
    if ! grep -F "    .quad 0" "$_asm" >/dev/null; then
        echo "PIC assembly did not emit neutral pointer placeholders" >&2
        return 1
    fi

    if ! awk '
        NR == 1 {
            if ($0 != "typelisp-pic-fixups v1") {
                print "invalid fixup header: " $0 > "/dev/stderr"
                bad = 1
            }
            next
        }
        {
            if (NF != 4) {
                print "malformed fixup row: " $0 > "/dev/stderr"
                bad = 1
            }
            if ($1 != "data" && $1 != "rodata") {
                print "unexpected fixup section: " $1 > "/dev/stderr"
                bad = 1
            }
            if ($2 !~ /^[0-9]+$/) {
                print "non-numeric fixup offset: " $2 > "/dev/stderr"
                bad = 1
            } else if (($2 % 8) != 0) {
                print "unaligned fixup offset: " $2 > "/dev/stderr"
                bad = 1
            }
            count += 1
        }
        END {
            if (NR == 0) {
                print "empty fixup file" > "/dev/stderr"
                bad = 1
            }
            if (count < 2) {
                print "expected multiple data/rodata fixups, got " count > "/dev/stderr"
                bad = 1
            }
            exit bad ? 1 : 0
        }
    ' "$_fixups"; then
        return 1
    fi

    tail -n +2 "$_fixups" > "$_rows"
    while IFS=' ' read -r _section _offset _site _target _extra; do
        [ -n "$_site" ] || continue
        if [ -n "${_extra:-}" ]; then
            echo "malformed fixup row has extra fields: $_section $_offset $_site $_target $_extra" >&2
            return 1
        fi
        if ! grep -Fx "$_site:" "$_asm" >/dev/null; then
            echo "fixup site label is not present in assembly: $_site" >&2
            return 1
        fi
        # A string stored inside another one is defined by .set.
        if ! grep -Fx "$_target:" "$_asm" >/dev/null &&
            ! grep -F ".set $_target, " "$_asm" >/dev/null; then
            echo "fixup target is not defined in assembly: $_target" >&2
            return 1
        fi
    done < "$_rows"
}

verify_linux_pic() {
    command -v as >/dev/null 2>&1 || {
        echo "missing assembler: as" >&2
        return 1
    }
    command -v readelf >/dev/null 2>&1 || {
        echo "missing relocation dumper: readelf" >&2
        return 1
    }

    _asm="$WORKDIR/pic_probe_linux.s"
    _obj="$WORKDIR/pic_probe_linux.o"
    _relocs="$WORKDIR/pic_probe_linux.relocs"

    compile_pic linux-x86_64 "$_asm" "$FIXTURE" 1
    validate_fixups "$_asm" "$_asm.fixups"
    if ! as "$_asm" -o "$_obj" > "$WORKDIR/as.stdout" 2> "$WORKDIR/as.stderr"; then
        echo "PIC assembly did not assemble with GNU as" >&2
        sed 's/^/  /' "$WORKDIR/as.stdout" >&2 || true
        sed 's/^/  /' "$WORKDIR/as.stderr" >&2 || true
        return 1
    fi
    readelf -r "$_obj" > "$_relocs"
    if grep -E "R_X86_64_(64|32|32S)([^A-Za-z0-9_]|$)" "$_relocs" >/dev/null; then
        echo "PIC object contains disallowed absolute ELF relocations" >&2
        sed 's/^/  /' "$_relocs" >&2 || true
        return 1
    fi
    if grep -E "Relocation section '.rela\\.(data|rodata)'" "$_relocs" >/dev/null; then
        echo "PIC object contains data/rodata relocations outside the fixup table" >&2
        sed 's/^/  /' "$_relocs" >&2 || true
        return 1
    fi
}

verify_windows_pic() {
    command -v llvm-readobj >/dev/null 2>&1 || {
        echo "missing relocation dumper: llvm-readobj" >&2
        return 1
    }

    _asm="$WORKDIR/pic_probe_windows.s"
    _obj="$WORKDIR/pic_probe_windows.obj"
    _relocs="$WORKDIR/pic_probe_windows.relocs"

    compile_pic windows-x86_64 "$_asm" "$FIXTURE" 1
    validate_fixups "$_asm" "$_asm.fixups"
    if ! "$COMPILER" assemble "$_asm" -o "$_obj" --target windows-x86_64 \
        > "$WORKDIR/assemble.stdout" 2> "$WORKDIR/assemble.stderr"; then
        echo "PIC assembly did not assemble with TypeLisp for COFF" >&2
        sed 's/^/  /' "$WORKDIR/assemble.stdout" >&2 || true
        sed 's/^/  /' "$WORKDIR/assemble.stderr" >&2 || true
        return 1
    fi
    llvm-readobj --relocations "$_obj" > "$_relocs"
    if grep -F "IMAGE_REL_AMD64_ADDR64" "$_relocs" >/dev/null; then
        echo "PIC object contains disallowed absolute COFF relocations" >&2
        sed 's/^/  /' "$_relocs" >&2 || true
        return 1
    fi
}

# pic_image_asm ASM RODATA
#   ASM between labels that mark the start of its data and rodata sections,
#   then a stub, pic_relocate, that applies ASM.fixups. The abort entries trap.
pic_image_asm() {
    printf '.data\n.Lpic_data:\n%s\n.Lpic_rodata:\n' "$2"
    cat "$1"
    printf '\n%s\n.Lpic_rodata_end:\n.text\npic_relocate:\n' "$2"
    awk 'NR > 1 {
        print "    leaq " $4 "(%rip), %rax"
        print "    movq %rax, .Lpic_" $1 "+" $2 "(%rip)"
    }' "$1.fixups"
    echo '    ret'
    for _abort in tl_oob_abort_at tl_div_abort_at tl_shift_abort_at tl_panic_at; do
        printf '.globl %s\n%s:\n    ud2\n' "$_abort" "$_abort"
    done
    printf '.globl pic_start\npic_start:\n'
}

expect_42() {
    _status=0
    "$1" || _status=$?
    if [ "$_status" -ne 42 ]; then
        echo "$1: PIC image exited $_status, expected 42" >&2
        return 1
    fi
}

run_linux_pic() {
    _asm="$WORKDIR/run_linux_O$1${2-}.s"
    _image="$WORKDIR/run_linux_O$1${2-}.image"
    compile_pic linux-x86_64 "$_asm" "$RUN_FIXTURE" "$@"
    validate_fixups "$_asm" "$_asm.fixups"
    pic_image_asm "$_asm" '.section .rodata' > "$_image.s"
    # mprotect the rodata pages writable, then relocate, call pic_run and exit.
    cat >> "$_image.s" <<'EOF'
    leaq .Lpic_rodata(%rip), %rdi
    andq $-4096, %rdi
    leaq .Lpic_rodata_end(%rip), %rsi
    subq %rdi, %rsi
    movl $3, %edx
    movl $10, %eax
    syscall
    call pic_relocate
    call pic_run
    movl %eax, %edi
    movl $60, %eax
    syscall
EOF
    as "$_image.s" -o "$_image.o"
    if [ "$#" -gt 1 ]; then
        verify_debug_pic "$_asm" "$WORKDIR/run_linux_O$1.s" "$_image.o" linux
    fi
    ld -pie --no-dynamic-linker -z text -e pic_start "$_image.o" -o "$_image"
    if readelf -rW "$_image" | grep R_X86_64_ >&2; then
        echo "PIC image needs relocations outside the fixup table" >&2
        return 1
    fi
    expect_42 "$_image"
}

run_windows_pic() {
    _asm="$WORKDIR/run_windows_O$1${2-}.s"
    _name="run_windows_O$1${2-}.image"
    _image="$WORKDIR/$_name"
    compile_pic windows-x86_64 "$_asm" "$RUN_FIXTURE" "$@"
    validate_fixups "$_asm" "$_asm.fixups"
    pic_image_asm "$_asm" '.section .rdata,"dr"' > "$_image.s"
    cat >> "$_image.s" <<'EOF'
    subq $40, %rsp
    call pic_relocate
    call pic_run
    addq $40, %rsp
    ret
EOF
    "$COMPILER" assemble "$_image.s" -o "$_image.obj" --target windows-x86_64 > /dev/null
    if [ "$#" -gt 1 ]; then
        verify_debug_pic "$_asm" "$WORKDIR/run_windows_O$1.s" "$_image.obj" windows
    fi
    if [ "$HOST_OS" = windows ]; then
        (
            cd "$WORKDIR"
            lld-link -nologo -nodefaultlib -subsystem:console -entry:pic_start \
                -base:0x200000000 -section:.rdata,rw "$_name.obj" "-out:$_name.exe"
        )
    else
        ld -m i386pep -e pic_start "$_image.obj" -o "$_image.exe"
    fi
    if [ "$HOST_OS" = windows ]; then
        llvm-readobj --coff-basereloc "$_image.exe" > "$_image.baserelocs"
    else
        objdump -p "$_image.exe" > "$_image.baserelocs"
    fi
    if grep -E 'Entry \{|Base Relocations \(' "$_image.baserelocs" >/dev/null; then
        fail "$_image.exe needs base relocations outside the fixup table"
    fi
    if [ "$HOST_OS" = windows ]; then
        expect_42 "$_image.exe"
        return
    fi
    _entry=$(objdump -f "$_image.exe" | sed -n 's/^start address //p')
    _first=$(objdump -h "$_image.exe" | awk '$2 == ".text" { print "0x" $4 }')
    objcopy -O binary "$_image.exe" "$_image.bin"
    cat > "$_image.elf.s" <<EOF
.section .image,"awx",@progbits
.balign 4096
.Limage:
    .incbin "$_image.bin"
.text
.globl _start
_start:
    subq \$32, %rsp
    call .Limage + $_entry - $_first
    movl %eax, %edi
    movl \$60, %eax
    syscall
EOF
    as "$_image.elf.s" -o "$_image.elf.o"
    ld -pie --no-dynamic-linker --no-warn-rwx-segments "$_image.elf.o" -o "$_image.elf"
    expect_42 "$_image.elf"
}

if [ "$HOST_OS" = linux ]; then
    verify_linux_pic
else
    verify_windows_pic
fi

RUN_FIXTURE="$ROOT/tests/fixtures/pic/static_arrays.tl"
for level in 0 1 2 s; do
    if [ "$HOST_OS" = linux ]; then
        run_linux_pic "$level"
        run_linux_pic "$level" --debug
    fi
    run_windows_pic "$level"
    run_windows_pic "$level" --debug
done

echo "PIC relocation verification passed for $HOST_OS"
