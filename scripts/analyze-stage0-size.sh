#!/usr/bin/env sh
set -eu

# analyze-stage0-size.sh - linked stage0 binary size and embedded stdlib report.
#
# This reports file bytes, linked section raw sizes, optional stripped/section
# delta attribution against a base binary, and compressed/expanded
# compiler-owned payload bytes.

usage() {
    while IFS= read -r _usage_line; do
        printf '%s\n' "$_usage_line"
    done <<'EOF' >&2
usage: scripts/analyze-stage0-size.sh [options] <stage0-binary>
       scripts/analyze-stage0-size.sh --self-test

Options:
  --embedded-stdlib <file>     payload build-input declaration file to count
                               (default: the embedded stdlib payload module)
  --compiler-sources <files>   other compiler source files to inventory
                               (default: all top-level src/*.tl modules)
  --compare-base <base-binary> compare against a base binary and print the
                               stage0_size_delta attribution table (measures
                               stripped copies on ELF, raw PE on Windows;
                               never modifies input binaries)
  --max-delta-bytes <N>        require --compare-base; exit non-zero if
                               candidate_stripped - base_stripped > N
  --self-test                  run self-tests for delta attribution and ratchet

Batch payload reports: scripts/analyze-stage0-size.sh --payload-batch <cases.tsv> <new-output-dir>
The section report uses llvm-readobj when available, then readelf, then objdump.
It reports only the supplied binary format; Linux and Windows binaries can be
measured independently on hosts with a compatible section reader.
EOF
}

case "$0" in
    */*)
        _script_dir=${0%/*}
        [ -n "$_script_dir" ] || _script_dir=/
        ;;
    *) _script_dir=. ;;
esac
ROOT=$(CDPATH= cd -- "$_script_dir/.." && pwd)
cd "$ROOT"
. "$ROOT/scripts/lib-stage0-declarations.sh"
. "$ROOT/scripts/lib-stage0-lzss.sh"

tab=$(printf '\t')
cr=$(printf '\r')

trim_ws() {
    _tw_result=$1
    while :; do
        case "$_tw_result" in
            ' '* | "$tab"* | "$cr"*) _tw_result=${_tw_result#?} ;;
            *) break ;;
        esac
    done
    while :; do
        case "$_tw_result" in
            *' ' | *"$tab" | *"$cr") _tw_result=${_tw_result%?} ;;
            *) break ;;
        esac
    done
    TRIM_RESULT=$_tw_result
}

file_size() {
    _fs_value=$(wc -c < "$1")
    trim_ws "$_fs_value"
    FILE_SIZE=$TRIM_RESULT
}

emit_padded_byte() {
    _epb_byte=$1
    _epb_count=$2
    _epb_chunk=$_epb_byte
    while [ "${#_epb_chunk}" -lt 64 ]; do
        _epb_chunk=$_epb_chunk$_epb_chunk
    done
    while [ "$_epb_count" -ge 64 ]; do
        printf '%s' "$_epb_chunk"
        _epb_count=$((_epb_count - 64))
    done
    while [ "$_epb_count" -gt 0 ]; do
        printf '%s' "$_epb_byte"
        _epb_count=$((_epb_count - 1))
    done
}

print_file() {
    while IFS= read -r _pf_line || [ -n "$_pf_line" ]; do
        printf '%s\n' "$_pf_line"
    done < "$1"
}

print_prefixed_file() {
    _ppf_prefix=$1
    _ppf_file=$2
    while IFS= read -r _ppf_line || [ -n "$_ppf_line" ]; do
        printf '%s%s\n' "$_ppf_prefix" "$_ppf_line"
    done < "$_ppf_file"
}

# Batch the payload portion of the report. Each manifest row gives a case ID,
# binary, embedded declaration source and compiler declaration source. Paths
# are relative to the manifest's directory and statuses are per case.
if [ "${1:-}" = --payload-batch ]; then
    [ "$#" -eq 3 ] || { usage >&2; exit 2; }
    batch_root=$(CDPATH= cd -- "$(dirname -- "$2")" && pwd)
    batch_input="$batch_root/${2##*/}"
    reports=$3
    mkdir -- "$reports"
    : > "$reports/scanner-input.tsv"
    : > "$reports/source-list.tsv"
    : > "$reports/case-list.tsv"
    while IFS="$tab" read -r id binary manifest sources extra || [ -n "$id" ]; do
        case "$id" in
            '' | *[!A-Za-z0-9_-]*) echo "invalid payload batch case: $id" >&2; exit 2 ;;
        esac
        if [ -z "$binary" ] || [ -z "$manifest" ] || [ -z "$sources" ] || [ -n "$extra" ]; then
            echo "invalid payload batch row: $id" >&2
            exit 2
        fi
        printf '%s\t%s\n' "$id" "$binary" >> "$reports/scanner-input.tsv"
        printf '%s\tmanifest\t%s\n%s\tcompiler\t%s\n' \
            "$id" "$batch_root/$manifest" "$id" "$batch_root/$sources" >> "$reports/source-list.tsv"
        printf '%s\t%s\t%s\n' "$id" "$batch_root/$manifest" "$batch_root/$sources" >> "$reports/case-list.tsv"
    done < "$batch_input"
    [ -s "$reports/case-list.tsv" ] || { echo "empty payload batch" >&2; exit 2; }
    scanner=${STAGE0_PAYLOAD_SCANNER:-}
    if [ -z "$scanner" ]; then scanner=$(stage0_payload_scanner); fi
    "$scanner" "$reports/scanner-input.tsv" batch "$batch_root" > "$reports/scanner-results.tsv"
    stage0_payload_reports "$reports/scanner-results.tsv" "$reports/source-list.tsv" \
        "$reports/case-list.tsv" "$reports"
    exit 0
fi

write_elf_fixture() {
    _wef_path=$1
    _wef_stripped_size=$2
    _wef_total_size=$3
    _wef_pad=$((_wef_total_size - 10 - ${#_wef_stripped_size}))
    {
        printf '\177ELFSIZE=%s\n' "$_wef_stripped_size"
        emit_padded_byte A "$_wef_pad"
    } > "$_wef_path"
}

write_pe_fixture() {
    _wpf_path=$1
    _wpf_total_size=$2
    _wpf_pad=$((_wpf_total_size - 5))
    {
        printf 'MZPE\n'
        emit_padded_byte P "$_wpf_pad"
    } > "$_wpf_path"
}

file_has_line() {
    _fhl_want=$2
    _fhl_found=1
    while IFS= read -r _fhl_line || [ -n "$_fhl_line" ]; do
        if [ "$_fhl_line" = "$_fhl_want" ]; then
            _fhl_found=0
            break
        fi
    done < "$1"
    return "$_fhl_found"
}

file_has_substring() {
    _fhs_want=$2
    _fhs_found=1
    while IFS= read -r _fhs_line || [ -n "$_fhs_line" ]; do
        case "$_fhs_line" in
            *"$_fhs_want"*)
                _fhs_found=0
                break
                ;;
        esac
    done < "$1"
    return "$_fhs_found"
}

expect_line() {
    if ! file_has_line "$1" "$2"; then
        echo "[analyze-stage0-size self-test] missing line: $2" >&2
        return 1
    fi
}

reject_line() {
    if file_has_line "$1" "$2"; then
        echo "[analyze-stage0-size self-test] unexpected line: $2" >&2
        return 1
    fi
}

expect_substring() {
    if ! file_has_substring "$1" "$2"; then
        echo "[analyze-stage0-size self-test] missing substring: $2" >&2
        return 1
    fi
}

reject_substring() {
    if file_has_substring "$1" "$2"; then
        echo "[analyze-stage0-size self-test] unexpected substring: $2" >&2
        return 1
    fi
}

write_generated_file() {
    while IFS= read -r _wgf_line; do
        printf '%s\n' "$_wgf_line"
    done > "$1"
}

extract_delta_sections() {
    _eds_in_delta=0
    _eds_in_section=0
    while IFS= read -r _eds_line; do
        if [ "$_eds_in_delta" -eq 0 ]; then
            if [ "$_eds_line" = "stage0_size_delta" ]; then
                _eds_in_delta=1
            fi
            continue
        fi
        if [ -z "$_eds_line" ]; then
            break
        fi
        if [ "$_eds_in_section" -eq 0 ]; then
            if [ "$_eds_line" = "section${tab}base_bytes${tab}candidate_bytes${tab}delta_bytes" ]; then
                _eds_in_section=1
            fi
            continue
        fi
        printf '%s\n' "$_eds_line"
    done < "$1"
}

extract_delta_block() {
    _edb_print=0
    while IFS= read -r _edb_line; do
        if [ "$_edb_print" -eq 0 ]; then
            if [ "$_edb_line" = "stage0_size_delta" ]; then
                printf '%s\n' "$_edb_line"
                _edb_print=1
            fi
            continue
        fi
        printf '%s\n' "$_edb_line"
        if [ -z "$_edb_line" ]; then
            break
        fi
    done < "$1"
}

run_self_test() {
    _st_root=${TMPDIR:-${TEMP:-$ROOT/target/exp/analyze-stage0-size-self-test}}
    [ -d "$_st_root" ] || mkdir -p "$_st_root"
    _st_work=$(mktemp -d "$_st_root/tl-analyze-stage0-size-selftest.XXXXXX")
    trap 'rm -rf "$_st_work"' EXIT HUP INT TERM

    [ -d "$_st_work/bin" ] || mkdir -p "$_st_work/bin"
    printf 'A' > "$_st_work/payload.txt"
    printf '(include-str-lzss payload "payload.txt")\n' > "$_st_work/manifest.tl"
    {
        printf '; line 1\n'
        printf '; line 2\n'
        printf '; line 3\n'
        printf '; line 4\n'
        printf '; line 5\n'
        printf '; line 6\n'
        printf '; line 7\n'
        printf '; line 8\n'
        printf '; line 9\n'
        printf '(define (main) : i64 0)\n'
    } > "$_st_work/compiler.tl"

    self_test_run() {
        (
            PATH="$_st_work/bin:$PATH"
            STAGE0_PAYLOAD_SCANNER="$_st_work/bin/fake-scanner"
            TMPDIR="$_st_work"
            export PATH STAGE0_PAYLOAD_SCANNER TMPDIR
            analyze_stage0_size "$@"
        )
    }

    self_test_run_real() {
        (
            STAGE0_PAYLOAD_SCANNER="$_st_work/bin/fake-scanner"
            TMPDIR="$_st_work"
            export STAGE0_PAYLOAD_SCANNER TMPDIR
            analyze_stage0_size "$@"
        )
    }

    write_generated_file "$_st_work/bin/fake-scanner" <<'ST_EOF'
#!/usr/bin/env sh
printf '1 4 10 1 1 0 0 0 0\n'
ST_EOF
    chmod +x "$_st_work/bin/fake-scanner"

    write_generated_file "$_st_work/bin/strip" <<'ST_EOF'
#!/usr/bin/env sh
set -eu
target=$1
line=
IFS= read -r line < "$target" || true
case "$line" in
    ?ELF*) ;;
    *)
        echo "strip must not be invoked on non-ELF input: $target" >&2
        exit 99
        ;;
esac
case "$line" in
    *SIZE=*) size=${line##*SIZE=} ;;
    *)
        echo "missing SIZE tag in fixture: $target" >&2
        exit 1
        ;;
esac
case "$size" in
    '' | *[!0-9]*)
        echo "missing SIZE tag in fixture: $target" >&2
        exit 1
        ;;
esac
pad=$((size - ${#line} - 1))
{
    printf '%s\n' "$line"
    _strip_chunk=AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA
    _strip_rest=$pad
    while [ "$_strip_rest" -ge 64 ]; do
        printf '%s' "$_strip_chunk"
        _strip_rest=$((_strip_rest - 64))
    done
    while [ "$_strip_rest" -gt 0 ]; do
        printf 'A'
        _strip_rest=$((_strip_rest - 1))
    done
} > "$target"
ST_EOF
    chmod +x "$_st_work/bin/strip"

    write_generated_file "$_st_work/bin/llvm-readobj" <<'ST_EOF'
#!/usr/bin/env sh
set -eu
[ "${1:-}" = "--sections" ] || exit 2
bin=$2
bytes=0
line=
while :; do
    if IFS= read -r line; then
        bytes=$((bytes + ${#line} + 1))
    else
        [ -n "$line" ] && bytes=$((bytes + ${#line}))
        break
    fi
done < "$bin"
write_generated_file() {
    while IFS= read -r _wgf_line; do
        printf '%s\n' "$_wgf_line"
    done
}
case "$bytes" in
    1000)
        write_generated_file <<'OUT'
Format: elf64-x86-64
Section {
  Name:  (0)
  Type: SHT_NULL (0x0)
  Size: 0
}
Section {
  Name: .text (1)
  Type: SHT_PROGBITS (0x1)
  Size: 600
}
Section {
  Name: .rodata (7)
  Type: SHT_PROGBITS (0x1)
  Size: 200
}
Section {
  Name: tl_abort_sites (15)
  Type: SHT_PROGBITS (0x1)
  Size: 100
}
Section {
  Name: .data (30)
  Type: SHT_PROGBITS (0x1)
  Size: 100
}
Section {
  Name: .bss (36)
  Type: SHT_NOBITS (0x8)
  Size: 64
}
OUT
        ;;
    1500)
        write_generated_file <<'OUT'
Format: elf64-x86-64
Section {
  Name: .text (1)
  Type: SHT_PROGBITS (0x1)
  Size: 600
}
Section {
  Name: .rodata (7)
  Type: SHT_PROGBITS (0x1)
  Size: 200
}
Section {
  Name: tl_abort_sites (15)
  Type: SHT_PROGBITS (0x1)
  Size: 100
}
Section {
  Name: .data (30)
  Type: SHT_PROGBITS (0x1)
  Size: 100
}
Section {
  Name: .symtab (36)
  Type: SHT_SYMTAB (0x2)
  Size: 300
}
Section {
  Name: .strtab (44)
  Type: SHT_STRTAB (0x3)
  Size: 200
}
OUT
        ;;
    1250)
        write_generated_file <<'OUT'
Format: elf64-x86-64
Section {
  Name: .text (1)
  Type: SHT_PROGBITS (0x1)
  Size: 750
}
Section {
  Name: .rodata (7)
  Type: SHT_PROGBITS (0x1)
  Size: 180
}
Section {
  Name: tl_abort_sites (15)
  Type: SHT_PROGBITS (0x1)
  Size: 220
}
Section {
  Name: .data (30)
  Type: SHT_PROGBITS (0x1)
  Size: 100
}
OUT
        ;;
    1550)
        write_generated_file <<'OUT'
Format: elf64-x86-64
Section {
  Name: .text (1)
  Type: SHT_PROGBITS (0x1)
  Size: 750
}
Section {
  Name: .rodata (7)
  Type: SHT_PROGBITS (0x1)
  Size: 180
}
Section {
  Name: tl_abort_sites (15)
  Type: SHT_PROGBITS (0x1)
  Size: 220
}
Section {
  Name: .data (30)
  Type: SHT_PROGBITS (0x1)
  Size: 100
}
Section {
  Name: .symtab (36)
  Type: SHT_SYMTAB (0x2)
  Size: 300
}
OUT
        ;;
    2000)
        write_generated_file <<'OUT'
Format: COFF-x86-64
Section {
  Name: .text (1)
  RawDataSize: 1000
  VirtualSize: 980
}
Section {
  Name: .rdata (2)
  RawDataSize: 400
  VirtualSize: 390
}
Section {
  Name: .rdata$TLAS (3)
  RawDataSize: 150
  VirtualSize: 150
}
Section {
  Name: .pdata (4)
  RawDataSize: 200
  VirtualSize: 200
}
Section {
  Name: .xdata (5)
  RawDataSize: 150
  VirtualSize: 150
}
Section {
  Name: .data (6)
  RawDataSize: 100
  VirtualSize: 100
}
OUT
        ;;
    2300)
        write_generated_file <<'OUT'
Format: COFF-x86-64
Section {
  Name: .text (1)
  RawDataSize: 1050
  VirtualSize: 1040
}
Section {
  Name: .rdata (2)
  RawDataSize: 380
  VirtualSize: 375
}
Section {
  Name: .rdata$TLAS (3)
  RawDataSize: 230
  VirtualSize: 230
}
Section {
  Name: .pdata (4)
  RawDataSize: 390
  VirtualSize: 390
}
Section {
  Name: .xdata (5)
  RawDataSize: 150
  VirtualSize: 150
}
Section {
  Name: .data (6)
  RawDataSize: 100
  VirtualSize: 100
}
OUT
        ;;
    *)
        echo "unexpected fixture byte count: $bytes" >&2
        exit 1
        ;;
esac
ST_EOF
    chmod +x "$_st_work/bin/llvm-readobj"

    write_elf_fixture "$_st_work/base.elf" 1000 1000
    write_elf_fixture "$_st_work/same-unstripped.elf" 1000 1500
    write_elf_fixture "$_st_work/grown.elf" 1250 1550
    write_pe_fixture "$_st_work/base.exe" 2000
    write_pe_fixture "$_st_work/cand.exe" 2300

    cp "$_st_work/base.elf" "$_st_work/base.elf.orig"
    cp "$_st_work/same-unstripped.elf" "$_st_work/same-unstripped.elf.orig"
    cp "$_st_work/grown.elf" "$_st_work/grown.elf.orig"
    cp "$_st_work/base.exe" "$_st_work/base.exe.orig"
    cp "$_st_work/cand.exe" "$_st_work/cand.exe.orig"

    # 1. Argument validation checks.
    if self_test_run --max-delta-bytes 0 \
            --embedded-stdlib "$_st_work/manifest.tl" --compiler-sources "$_st_work/compiler.tl" \
            "$_st_work/base.elf" > "$_st_work/no-base.out" 2>&1; then
        echo "[analyze-stage0-size self-test] --max-delta-bytes without --compare-base unexpectedly passed" >&2
        return 1
    fi
    expect_substring "$_st_work/no-base.out" '--max-delta-bytes requires --compare-base'

    if self_test_run --compare-base "$_st_work/base.elf" --max-delta-bytes 1.5 \
            --embedded-stdlib "$_st_work/manifest.tl" --compiler-sources "$_st_work/compiler.tl" \
            "$_st_work/base.elf" > "$_st_work/bad-max.out" 2>&1; then
        echo "[analyze-stage0-size self-test] non-integer --max-delta-bytes unexpectedly passed" >&2
        return 1
    fi
    expect_substring "$_st_work/bad-max.out" 'invalid --max-delta-bytes'

    if self_test_run --compare-base "$_st_work/missing.elf" \
            --embedded-stdlib "$_st_work/manifest.tl" --compiler-sources "$_st_work/compiler.tl" \
            "$_st_work/base.elf" > "$_st_work/missing-base.out" 2>&1; then
        echo "[analyze-stage0-size self-test] missing --compare-base unexpectedly passed" >&2
        return 1
    fi
    expect_substring "$_st_work/missing-base.out" 'stage0 compare-base binary not found'

    # 2. Baseline mode (no --compare-base) preserves existing stdout schema without stage0_size_delta.
    self_test_run \
        --embedded-stdlib "$_st_work/manifest.tl" --compiler-sources "$_st_work/compiler.tl" \
        "$_st_work/base.elf" > "$_st_work/plain.out"
    expect_line "$_st_work/plain.out" stage0_binary_size
    expect_line "$_st_work/plain.out" section_raw_sizes
    expect_line "$_st_work/plain.out" all_compiler_owned_payloads
    if file_has_line "$_st_work/plain.out" stage0_size_delta; then
        echo "[analyze-stage0-size self-test] unexpected stage0_size_delta without --compare-base" >&2
        return 1
    fi

    # 3. Unstripped ELF vs stripped ELF with identical stripped size:
    #    stripped_bytes delta == 0, inputs untouched, .symtab/.strtab excluded from delta table.
    self_test_run \
        --compare-base "$_st_work/base.elf" --max-delta-bytes 0 \
        --embedded-stdlib "$_st_work/manifest.tl" --compiler-sources "$_st_work/compiler.tl" \
        "$_st_work/same-unstripped.elf" > "$_st_work/same-unstripped.out"
    cmp "$_st_work/base.elf" "$_st_work/base.elf.orig"
    cmp "$_st_work/same-unstripped.elf" "$_st_work/same-unstripped.elf.orig"
    expect_line "$_st_work/same-unstripped.out" stage0_size_delta
    expect_line "$_st_work/same-unstripped.out" "base_stripped_applied${tab}yes"
    expect_line "$_st_work/same-unstripped.out" "candidate_stripped_applied${tab}yes"
    expect_line "$_st_work/same-unstripped.out" "src_tl_lines${tab}10"
    expect_line "$_st_work/same-unstripped.out" "bytes_per_src_line${tab}100.0000"
    expect_line "$_st_work/same-unstripped.out" "text_bytes_per_src_line${tab}60.0000"
    expect_line "$_st_work/same-unstripped.out" "total_bytes${tab}1000${tab}1500${tab}500"
    expect_line "$_st_work/same-unstripped.out" "stripped_bytes${tab}1000${tab}1000${tab}0"
    extract_delta_block "$_st_work/same-unstripped.out" > "$_st_work/same-delta.tsv"
    if file_has_substring "$_st_work/same-delta.tsv" .symtab; then
        echo "[analyze-stage0-size self-test] unstripped .symtab leaked into stage0_size_delta" >&2
        return 1
    fi
    expect_line "$_st_work/same-delta.tsv" ".text${tab}600${tab}600${tab}0"

    # 4. Grown ELF: verify |delta| desc sort order and --max-delta-bytes pass & fail.
    self_test_run \
        --compare-base "$_st_work/base.elf" --max-delta-bytes 250 \
        --embedded-stdlib "$_st_work/manifest.tl" --compiler-sources "$_st_work/compiler.tl" \
        "$_st_work/grown.elf" > "$_st_work/grown-pass.out"
    cmp "$_st_work/grown.elf" "$_st_work/grown.elf.orig"
    expect_line "$_st_work/grown-pass.out" "stripped_bytes${tab}1000${tab}1250${tab}250"
    expect_line "$_st_work/grown-pass.out" "bytes_per_src_line${tab}125.0000"
    expect_line "$_st_work/grown-pass.out" "text_bytes_per_src_line${tab}75.0000"
    extract_delta_sections "$_st_work/grown-pass.out" > "$_st_work/grown-sections.tsv"
    write_generated_file "$_st_work/expected-grown-sections.tsv" <<EOF
.text${tab}600${tab}750${tab}150
tl_abort_sites${tab}100${tab}220${tab}120
.rodata${tab}200${tab}180${tab}-20
.data${tab}100${tab}100${tab}0
EOF
    cmp "$_st_work/grown-sections.tsv" "$_st_work/expected-grown-sections.tsv"

    if self_test_run \
            --compare-base "$_st_work/base.elf" --max-delta-bytes 249 \
            --embedded-stdlib "$_st_work/manifest.tl" --compiler-sources "$_st_work/compiler.tl" \
            "$_st_work/grown.elf" > "$_st_work/grown-fail.out" 2> "$_st_work/grown-fail.err"; then
        echo "[analyze-stage0-size self-test] exceeding --max-delta-bytes unexpectedly passed" >&2
        return 1
    fi
    expect_substring "$_st_work/grown-fail.err" 'exceeding --max-delta-bytes 249 by 1 bytes'
    expect_substring "$_st_work/grown-fail.err" 'top offending sections:'
    expect_substring "$_st_work/grown-fail.err" ".text${tab}base=600${tab}candidate=750${tab}delta=+150"
    expect_substring "$_st_work/grown-fail.err" "tl_abort_sites${tab}base=100${tab}candidate=220${tab}delta=+120"
    if file_has_substring "$_st_work/grown-fail.err" .rodata; then
        echo "[analyze-stage0-size self-test] shrinking section .rodata listed as offending" >&2
        return 1
    fi

    # Negative --max-delta-bytes ratchet (enforcing size reduction).
    self_test_run \
        --compare-base "$_st_work/grown.elf" --max-delta-bytes -250 \
        --embedded-stdlib "$_st_work/manifest.tl" --compiler-sources "$_st_work/compiler.tl" \
        "$_st_work/base.elf" > "$_st_work/shrink-pass.out"
    expect_line "$_st_work/shrink-pass.out" "stripped_bytes${tab}1250${tab}1000${tab}-250"

    if self_test_run \
            --compare-base "$_st_work/grown.elf" --max-delta-bytes -251 \
            --embedded-stdlib "$_st_work/manifest.tl" --compiler-sources "$_st_work/compiler.tl" \
            "$_st_work/base.elf" > "$_st_work/shrink-fail.out" 2> "$_st_work/shrink-fail.err"; then
        echo "[analyze-stage0-size self-test] negative --max-delta-bytes violation unexpectedly passed" >&2
        return 1
    fi
    expect_substring "$_st_work/shrink-fail.err" 'exceeding --max-delta-bytes -251 by 1 bytes'

    # 5. Windows PE fixture: raw bytes measured, strip never invoked, PE sections attributed.
    self_test_run \
        --compare-base "$_st_work/base.exe" --max-delta-bytes 300 \
        --embedded-stdlib "$_st_work/manifest.tl" --compiler-sources "$_st_work/compiler.tl" \
        "$_st_work/cand.exe" > "$_st_work/pe.out"
    cmp "$_st_work/base.exe" "$_st_work/base.exe.orig"
    cmp "$_st_work/cand.exe" "$_st_work/cand.exe.orig"
    expect_line "$_st_work/pe.out" "base_stripped_applied${tab}no"
    expect_line "$_st_work/pe.out" "candidate_stripped_applied${tab}no"
    expect_line "$_st_work/pe.out" "total_bytes${tab}2000${tab}2300${tab}300"
    expect_line "$_st_work/pe.out" "stripped_bytes${tab}2000${tab}2300${tab}300"
    extract_delta_sections "$_st_work/pe.out" > "$_st_work/pe-sections.tsv"
    write_generated_file "$_st_work/expected-pe-sections.tsv" <<EOF
.pdata${tab}200${tab}390${tab}190
.rdata\$TLAS${tab}150${tab}230${tab}80
.text${tab}1000${tab}1050${tab}50
.rdata${tab}400${tab}380${tab}-20
.xdata${tab}150${tab}150${tab}0
.data${tab}100${tab}100${tab}0
EOF
    cmp "$_st_work/pe-sections.tsv" "$_st_work/expected-pe-sections.tsv"

    # 6. Native Linux real-ELF check when host as/ld/strip are present.
    if [ "$(uname -s)" = Linux ] && command -v as >/dev/null 2>&1 \
            && command -v ld >/dev/null 2>&1 && command -v strip >/dev/null 2>&1; then
        write_generated_file "$_st_work/real-base.s" <<'ASM'
.section .text
.globl _start
_start:
    mov $60, %rax
    xor %rdi, %rdi
    syscall
.section .rodata
base_ro:
    .space 64, 1
.section tl_abort_sites,"a",@progbits
    .space 32, 2
.section .data
base_data:
    .space 16, 3
ASM
        write_generated_file "$_st_work/real-cand.s" <<'ASM'
.section .text
.globl _start
_start:
    mov $60, %rax
    xor %rdi, %rdi
    syscall
.globl extra_symbol_one_for_unstripped_table
extra_symbol_one_for_unstripped_table:
.globl extra_symbol_two_for_unstripped_table
extra_symbol_two_for_unstripped_table:
.section .rodata
cand_ro:
    .space 64, 1
.section tl_abort_sites,"a",@progbits
    .space 32, 2
.section .data
cand_data:
    .space 16, 3
ASM
        as -o "$_st_work/real-base.o" "$_st_work/real-base.s"
        ld -s -o "$_st_work/real-base.elf" "$_st_work/real-base.o"
        as -o "$_st_work/real-cand.o" "$_st_work/real-cand.s"
        ld -o "$_st_work/real-cand.elf" "$_st_work/real-cand.o"
        cp "$_st_work/real-cand.elf" "$_st_work/real-cand.elf.orig"
        self_test_run_real \
            --compare-base "$_st_work/real-base.elf" --max-delta-bytes 0 \
            --embedded-stdlib "$_st_work/manifest.tl" --compiler-sources "$_st_work/compiler.tl" \
            "$_st_work/real-cand.elf" > "$_st_work/real.out"
        cmp "$_st_work/real-cand.elf" "$_st_work/real-cand.elf.orig"
        file_size "$_st_work/real-base.elf"
        _st_real_bytes=$FILE_SIZE
        expect_line "$_st_work/real.out" "stripped_bytes${tab}${_st_real_bytes}${tab}${_st_real_bytes}${tab}0"
        expect_substring "$_st_work/real.out" "tl_abort_sites${tab}32${tab}32${tab}0"
    fi

    echo "stage0 size analyzer self-tests passed"
}

analyze_stage0_size() {
cd "$ROOT"

# Every compiler-owned compressed stream in the binary must be accounted for
# here or the stream counts below reject the report. Source fallback modules use
# LZSS frames, each coded after (and marked `+` for) one shared source
# dictionary frame that counts as one more stream with the dictionary's raw
# bytes; the generated TLCI catalog is one TLCH v5 stream
# envelope (100-byte header, packed 4-bit code-length model, then one stream
# whose first coded block is the trained shared dictionary that every group
# uses as its preset window). The envelope's compressed bytes count the
# dictionary; its expanded bytes count only the catalog groups.
EMBEDDED_STDLIB="src/compiler_embedded_stdlib_payload.tl src/compiler_embedded_stdlib_payload_dictionary.tl src/compiler_embedded_stdlib_tlci_payload.tl"
COMPILER_SOURCES="src/*.tl"
COMPARE_BASE=
MAX_DELTA_BYTES=
BINARY=

while [ "$#" -gt 0 ]; do
    case "$1" in
        --embedded-stdlib)
            shift
            [ "$#" -gt 0 ] || {
                usage
                exit 2
            }
            EMBEDDED_STDLIB=$1
            ;;
        --compiler-sources)
            shift
            [ "$#" -gt 0 ] || { usage; exit 2; }
            COMPILER_SOURCES=$1
            ;;
        --compare-base)
            shift
            [ "$#" -gt 0 ] || { usage; exit 2; }
            COMPARE_BASE=$1
            ;;
        --max-delta-bytes)
            shift
            [ "$#" -gt 0 ] || { usage; exit 2; }
            MAX_DELTA_BYTES=$1
            ;;
        -h | --help)
            usage
            exit 0
            ;;
        -*)
            usage
            exit 2
            ;;
        *)
            if [ -n "$BINARY" ]; then
                usage
                exit 2
            fi
            BINARY=$1
            ;;
    esac
    shift
done

if [ -n "$MAX_DELTA_BYTES" ]; then
    if [ -z "$COMPARE_BASE" ]; then
        echo "stage0 size analyzer: --max-delta-bytes requires --compare-base" >&2
        exit 2
    fi
    case "$MAX_DELTA_BYTES" in
        -?*)
            _mdb_digits=${MAX_DELTA_BYTES#-}
            case "$_mdb_digits" in
                '' | *[!0-9]*)
                    echo "stage0 size analyzer: invalid --max-delta-bytes value: $MAX_DELTA_BYTES" >&2
                    exit 2
                    ;;
            esac
            ;;
        '' | *[!0-9]*)
            echo "stage0 size analyzer: invalid --max-delta-bytes value: $MAX_DELTA_BYTES" >&2
            exit 2
            ;;
    esac
fi

[ -n "$BINARY" ] || {
    usage
    exit 2
}
[ -f "$BINARY" ] || {
    echo "stage0 binary not found: $BINARY" >&2
    exit 1
}
[ -s "$BINARY" ] || {
    echo "stage0 binary is empty: $BINARY" >&2
    exit 1
}
if [ -n "$COMPARE_BASE" ]; then
    [ -f "$COMPARE_BASE" ] || {
        echo "stage0 compare-base binary not found: $COMPARE_BASE" >&2
        exit 1
    }
    [ -s "$COMPARE_BASE" ] || {
        echo "stage0 compare-base binary is empty: $COMPARE_BASE" >&2
        exit 1
    }
fi
for embedded_file in $EMBEDDED_STDLIB; do
    [ -f "$embedded_file" ] || {
        echo "embedded stdlib build-input declarations not found: $embedded_file" >&2
        exit 1
    }
done

SECTION_TOOL_CANDIDATES=
if command -v llvm-readobj >/dev/null 2>&1; then
    SECTION_TOOL_CANDIDATES="${SECTION_TOOL_CANDIDATES} llvm-readobj"
fi
if command -v readelf >/dev/null 2>&1; then
    SECTION_TOOL_CANDIDATES="${SECTION_TOOL_CANDIDATES} readelf"
fi
if command -v objdump >/dev/null 2>&1; then
    SECTION_TOOL_CANDIDATES="${SECTION_TOOL_CANDIDATES} objdump"
fi
if [ -z "$SECTION_TOOL_CANDIDATES" ]; then
    echo "no section reader found: install llvm-readobj, readelf, or objdump" >&2
    exit 1
fi

tmp_root=${TMPDIR:-${TEMP:-/tmp}}
[ -d "$tmp_root" ] || mkdir -p "$tmp_root"
tmp_dir=$(mktemp -d "$tmp_root/tl-stage0-size.XXXXXX")
trap 'rm -rf "$tmp_dir"' EXIT HUP INT TERM

strip_leading_ws() {
    _slw_value=$1
    while :; do
        case "$_slw_value" in
            ' '* | "$tab"*) _slw_value=${_slw_value#?} ;;
            *) break ;;
        esac
    done
    STRIPPED_LEADING=$_slw_value
}

value_after_colon() {
    _vac_value=${1#*:}
    trim_ws "$_vac_value"
    COLON_VALUE=$TRIM_RESULT
}

hex_to_decimal() {
    _htd_value=$1
    case "$_htd_value" in
        0[xX]*) _htd_value=${_htd_value#??} ;;
    esac
    _htd_result=0
    while [ -n "$_htd_value" ]; do
        _htd_char=${_htd_value%"${_htd_value#?}"}
        _htd_value=${_htd_value#?}
        case "$_htd_char" in
            0) _htd_digit=0 ;;
            1) _htd_digit=1 ;;
            2) _htd_digit=2 ;;
            3) _htd_digit=3 ;;
            4) _htd_digit=4 ;;
            5) _htd_digit=5 ;;
            6) _htd_digit=6 ;;
            7) _htd_digit=7 ;;
            8) _htd_digit=8 ;;
            9) _htd_digit=9 ;;
            a | A) _htd_digit=10 ;;
            b | B) _htd_digit=11 ;;
            c | C) _htd_digit=12 ;;
            d | D) _htd_digit=13 ;;
            e | E) _htd_digit=14 ;;
            f | F) _htd_digit=15 ;;
            *) _htd_digit=0 ;;
        esac
        _htd_result=$((_htd_result * 16 + _htd_digit))
    done
    HEX_DECIMAL=$_htd_result
}

decimal_value() {
    _dv_value=$1
    trim_ws "$_dv_value"
    _dv_value=$TRIM_RESULT
    case "$_dv_value" in
        0[xX]*)
            hex_to_decimal "$_dv_value"
            DECIMAL_VALUE=$HEX_DECIMAL
            return 0
            ;;
    esac
    while [ "${_dv_value#0}" != "$_dv_value" ] && [ "${#_dv_value}" -gt 1 ]; do
        _dv_value=${_dv_value#0}
    done
    case "$_dv_value" in
        '' | *[!0-9]*)
            DECIMAL_VALUE=0
            ;;
        *)
            DECIMAL_VALUE=$((_dv_value + 0))
            ;;
    esac
}

parse_llvm_readobj_sections() {
    _plr_tool=$1
    _plr_bin=$2
    _plr_out=$3
    _plr_order=0
    _plr_in_section=0
    _plr_name=
    _plr_type=
    _plr_raw=
    _plr_virtual=
    _plr_size=
    _plr_format=
    "$_plr_tool" --sections "$_plr_bin" | {
        while IFS= read -r _plr_line; do
            _plr_line=${_plr_line%"$cr"}
            strip_leading_ws "$_plr_line"
            _plr_trimmed=$STRIPPED_LEADING
            case "$_plr_line" in
                Format:*)
                    value_after_colon "$_plr_line"
                    _plr_format=$COLON_VALUE
                    continue
                    ;;
            esac
            case "$_plr_trimmed" in
                Section*)
                    _plr_rest=${_plr_trimmed#Section}
                    trim_ws "$_plr_rest"
                    if [ "$TRIM_RESULT" = "{" ]; then
                        _plr_name=
                        _plr_type=
                        _plr_raw=
                        _plr_virtual=
                        _plr_size=
                        _plr_in_section=1
                        continue
                    fi
                    ;;
            esac
            if [ "$_plr_in_section" -eq 1 ]; then
                case "$_plr_trimmed" in
                    Name:*)
                        value_after_colon "$_plr_line"
                        _plr_name=$COLON_VALUE
                        case "$_plr_name" in
                            *" ("*) _plr_name=${_plr_name%%" ("*} ;;
                        esac
                        continue
                        ;;
                    Type:*)
                        value_after_colon "$_plr_line"
                        _plr_type=$COLON_VALUE
                        case "$_plr_type" in
                            *'('*) _plr_type=${_plr_type%%'('*} ;;
                        esac
                        case "$_plr_type" in
                            *"$tab"*) _plr_type=${_plr_type%%"$tab"*} ;;
                        esac
                        case "$_plr_type" in
                            *' '*) _plr_type=${_plr_type%% *} ;;
                        esac
                        continue
                        ;;
                    RawDataSize:*)
                        value_after_colon "$_plr_line"
                        decimal_value "$COLON_VALUE"
                        _plr_raw=$DECIMAL_VALUE
                        continue
                        ;;
                    VirtualSize:*)
                        value_after_colon "$_plr_line"
                        decimal_value "$COLON_VALUE"
                        _plr_virtual=$DECIMAL_VALUE
                        continue
                        ;;
                    Size:*)
                        value_after_colon "$_plr_line"
                        decimal_value "$COLON_VALUE"
                        _plr_size=$DECIMAL_VALUE
                        continue
                        ;;
                esac
                case "$_plr_trimmed" in
                    '}'*)
                        if [ -n "$_plr_name" ]; then
                            if [ -z "$_plr_raw" ] && [ -n "$_plr_size" ]; then
                                if [ "$_plr_type" = "SHT_NOBITS" ]; then
                                    _plr_raw=0
                                else
                                    _plr_raw=$_plr_size
                                fi
                            fi
                            if [ -z "$_plr_virtual" ] && [ -n "$_plr_size" ]; then
                                _plr_virtual=$_plr_size
                            fi
                            if [ -n "$_plr_raw" ]; then
                                _plr_virtual_out=$_plr_virtual
                                [ -n "$_plr_virtual_out" ] || _plr_virtual_out=$_plr_raw
                                _plr_order=$((_plr_order + 1))
                                printf '%s\t%s\t%s\t%s\n' "$_plr_order" "$_plr_name" \
                                    "$_plr_raw" "$_plr_virtual_out" >> "$_plr_out"
                            fi
                        fi
                        _plr_in_section=0
                        continue
                        ;;
                esac
            fi
        done
        if [ -n "$_plr_format" ]; then
            printf '%s\n' "$_plr_format" > "$_plr_out.format"
        fi
    }
}

parse_readelf_sections() {
    _pr_tool=$1
    _pr_bin=$2
    _pr_out=$3
    _pr_order=0
    "$_pr_tool" -SW "$_pr_bin" | {
        while IFS= read -r _pr_line; do
            _pr_line=${_pr_line%"$cr"}
            strip_leading_ws "$_pr_line"
            _pr_trimmed=$STRIPPED_LEADING
            case "$_pr_trimmed" in
                '['*)
                    set -- $_pr_trimmed
                    if [ "${1:-}" = "[" ]; then
                        _pr_name=${3:-}
                        _pr_type=${4:-}
                        _pr_size_hex=${7:-}
                    else
                        _pr_name=${2:-}
                        _pr_type=${3:-}
                        _pr_size_hex=${6:-}
                    fi
                    if [ "$_pr_name" = "NULL" ] || [ "$_pr_name" = "Name" ] || [ "$_pr_type" = "Type" ]; then
                        continue
                    fi
                    hex_to_decimal "$_pr_size_hex"
                    _pr_size=$HEX_DECIMAL
                    _pr_raw=$_pr_size
                    if [ "$_pr_type" = "NOBITS" ]; then
                        _pr_raw=0
                    fi
                    _pr_order=$((_pr_order + 1))
                    printf '%s\t%s\t%s\t%s\n' "$_pr_order" "$_pr_name" "$_pr_raw" "$_pr_size" >> "$_pr_out"
                    ;;
            esac
        done
    }
    printf 'ELF (readelf)\n' > "$_pr_out.format"
}

parse_objdump_sections() {
    _po_tool=$1
    _po_bin=$2
    _po_out=$3
    _po_order=0
    "$_po_tool" -h "$_po_bin" | {
        while IFS= read -r _po_line; do
            _po_line=${_po_line%"$cr"}
            strip_leading_ws "$_po_line"
            _po_trimmed=$STRIPPED_LEADING
            case "$_po_trimmed" in
                [0-9]*)
                    set -- $_po_trimmed
                    case "${1:-}" in
                        '' | *[!0-9]*) continue ;;
                    esac
                    [ "$#" -ge 3 ] || continue
                    _po_order=$((_po_order + 1))
                    hex_to_decimal "${3:-}"
                    _po_size=$HEX_DECIMAL
                    printf '%s\t%s\t%s\t%s\n' "$_po_order" "${2:-}" "$_po_size" "$_po_size" >> "$_po_out"
                    ;;
            esac
        done
    }
    printf 'object file (objdump)\n' > "$_po_out.format"
}

parse_sections_with_tool() {
    _pswt_tool=$1
    _pswt_bin=$2
    _pswt_out=$3
    : > "$_pswt_out"
    : > "$_pswt_out.format"
    case "$_pswt_tool" in
        llvm-readobj) parse_llvm_readobj_sections "$_pswt_tool" "$_pswt_bin" "$_pswt_out" ;;
        readelf) parse_readelf_sections "$_pswt_tool" "$_pswt_bin" "$_pswt_out" ;;
        objdump) parse_objdump_sections "$_pswt_tool" "$_pswt_bin" "$_pswt_out" ;;
    esac
}

parse_sections_for_binary() {
    _psfb_bin=$1
    _psfb_out=$2
    _psfb_tag=$3
    PARSED_SECTION_TOOL=
    for _psfb_cand in $SECTION_TOOL_CANDIDATES; do
        _psfb_err="$tmp_dir/sections-$_psfb_tag-$_psfb_cand.err"
        if parse_sections_with_tool "$_psfb_cand" "$_psfb_bin" "$_psfb_out" 2> "$_psfb_err" \
                && [ -s "$_psfb_out" ]; then
            PARSED_SECTION_TOOL=$_psfb_cand
            return 0
        fi
    done
    echo "could not parse any sections from $_psfb_bin with available section readers" >&2
    for _psfb_cand in $SECTION_TOOL_CANDIDATES; do
        _psfb_err="$tmp_dir/sections-$_psfb_tag-$_psfb_cand.err"
        if [ -s "$_psfb_err" ]; then
            print_prefixed_file "  $_psfb_cand: " "$_psfb_err" >&2
        fi
    done
    return 1
}

is_elf_binary() {
    _ieb_bin=$1
    _ieb_magic=$(LC_ALL=C od -An -tx1 -N4 "$_ieb_bin" 2>/dev/null) || _ieb_magic=
    set -- $_ieb_magic
    _ieb_joined=
    for _ieb_byte in "$@"; do
        _ieb_joined=$_ieb_joined$_ieb_byte
    done
    [ "$_ieb_joined" = "7f454c46" ]
}

find_strip_tool() {
    if command -v strip >/dev/null 2>&1; then
        printf 'strip\n'
        return 0
    fi
    if command -v llvm-strip >/dev/null 2>&1; then
        printf 'llvm-strip\n'
        return 0
    fi
    return 1
}

prepare_measured_binary() {
    _pmb_in=$1
    _pmb_copy=$2
    if is_elf_binary "$_pmb_in"; then
        _pmb_strip=$(find_strip_tool) || {
            echo "stage0 size analyzer: ELF binary requires strip or llvm-strip: $_pmb_in" >&2
            return 1
        }
        cp -- "$_pmb_in" "$_pmb_copy"
        if [ ! -w "$_pmb_copy" ]; then
            chmod u+w -- "$_pmb_copy" 2>/dev/null || true
        fi
        if ! "$_pmb_strip" "$_pmb_copy" > /dev/null 2> "$_pmb_copy.strip.err"; then
            echo "stage0 size analyzer: could not strip a copy of $_pmb_in using $_pmb_strip" >&2
            if [ -s "$_pmb_copy.strip.err" ]; then
                print_prefixed_file '  ' "$_pmb_copy.strip.err" >&2
            fi
            return 1
        fi
        MEASURED_BINARY_PATH=$_pmb_copy
        MEASURED_STRIPPED_APPLIED=yes
    else
        MEASURED_BINARY_PATH=$_pmb_in
        MEASURED_STRIPPED_APPLIED=no
    fi
    file_size "$MEASURED_BINARY_PATH"
    MEASURED_BINARY_BYTES=$FILE_SIZE
}

count_compiler_source_lines() {
    _csl_lines=0
    for _csl_file in $COMPILER_SOURCES; do
        [ -f "$_csl_file" ] || continue
        while IFS= read -r _csl_line || [ -n "$_csl_line" ]; do
            _csl_lines=$((_csl_lines + 1))
        done < "$_csl_file"
    done
    printf '%d\n' "$_csl_lines"
}

sections_tsv="$tmp_dir/sections.tsv"
parse_sections_for_binary "$BINARY" "$sections_tsv" candidate
SECTION_TOOL=$PARSED_SECTION_TOOL

printf 'binary\tok\t' > "$tmp_dir/scanner-results.tsv"
scan_stage0_payloads "$BINARY" both >> "$tmp_dir/scanner-results.tsv"
printf 'binary\t%s\t%s\n' "$EMBEDDED_STDLIB" "$COMPILER_SOURCES" > "$tmp_dir/case-list.tsv"
{
    for source in $EMBEDDED_STDLIB; do printf 'binary\tmanifest\t%s\n' "$source"; done
    for source in $COMPILER_SOURCES; do printf 'binary\tcompiler\t%s\n' "$source"; done
} > "$tmp_dir/source-list.tsv"
stage0_payload_reports "$tmp_dir/scanner-results.tsv" "$tmp_dir/source-list.tsv" \
    "$tmp_dir/case-list.tsv" "$tmp_dir"
IFS= read -r report_status < "$tmp_dir/binary.status"
if [ "$report_status" != 0 ]; then
    print_file "$tmp_dir/binary.err" >&2
    exit 1
fi

format=unknown
if [ -s "$sections_tsv.format" ]; then
    IFS= read -r format < "$sections_tsv.format"
fi
file_size "$BINARY"
binary_bytes=$FILE_SIZE
section_raw_total=0
section_virtual_total=0
while IFS=$tab read -r _srt_order _srt_name _srt_raw _srt_virtual; do
    [ -n "$_srt_order" ] || continue
    section_raw_total=$((section_raw_total + _srt_raw))
    section_virtual_total=$((section_virtual_total + _srt_virtual))
done < "$sections_tsv"

delta_stripped_bytes=0
base_stripped_bytes=0
candidate_stripped_bytes=0

if [ -n "$COMPARE_BASE" ]; then
    file_size "$COMPARE_BASE"
    base_total_bytes=$FILE_SIZE
    prepare_measured_binary "$COMPARE_BASE" "$tmp_dir/base-measured"
    base_measured_path=$MEASURED_BINARY_PATH
    base_stripped_applied=$MEASURED_STRIPPED_APPLIED
    base_stripped_bytes=$MEASURED_BINARY_BYTES

    prepare_measured_binary "$BINARY" "$tmp_dir/candidate-measured"
    cand_measured_path=$MEASURED_BINARY_PATH
    cand_stripped_applied=$MEASURED_STRIPPED_APPLIED
    candidate_stripped_bytes=$MEASURED_BINARY_BYTES

    base_sections_tsv="$tmp_dir/base-sections.tsv"
    parse_sections_for_binary "$base_measured_path" "$base_sections_tsv" base
    base_format=unknown
    if [ -s "$base_sections_tsv.format" ]; then
        IFS= read -r base_format < "$base_sections_tsv.format"
    fi

    if [ "$cand_stripped_applied" = yes ]; then
        cand_delta_sections_tsv="$tmp_dir/cand-stripped-sections.tsv"
        parse_sections_for_binary "$cand_measured_path" "$cand_delta_sections_tsv" cand-stripped
    else
        cand_delta_sections_tsv=$sections_tsv
    fi

    delta_total_bytes=$((binary_bytes - base_total_bytes))
    delta_stripped_bytes=$((candidate_stripped_bytes - base_stripped_bytes))
    src_tl_lines=$(count_compiler_source_lines)
    candidate_text_bytes=0
    while IFS=$tab read -r _ctb_order _ctb_name _ctb_raw _ctb_virtual; do
        if [ "$_ctb_name" = ".text" ]; then
            candidate_text_bytes=$((candidate_text_bytes + _ctb_raw))
        fi
    done < "$cand_delta_sections_tsv"
    _ratio_values=$(LC_ALL=C awk -v b="$candidate_stripped_bytes" -v t="$candidate_text_bytes" -v l="$src_tl_lines" \
        'BEGIN { printf "%.4f\t%.4f\n", (l > 0 ? b / l : 0), (l > 0 ? t / l : 0) }')
    bytes_per_src_line=${_ratio_values%%"$tab"*}
    text_bytes_per_src_line=${_ratio_values#*"$tab"}

    LC_ALL=C awk -F '\t' '
        FNR == NR {
            base[$2] += $3 + 0
            seen[$2] = 1
            next
        }
        {
            cand[$2] += $3 + 0
            seen[$2] = 1
        }
        END {
            n = 0
            for (sec in seen) {
                b = base[sec] + 0
                c = cand[sec] + 0
                if (b == 0 && c == 0) continue
                d = c - b
                ad = (d < 0 ? -d : d)
                n++
                name[n] = sec
                bv[n] = b
                cv[n] = c
                dv[n] = d
                adv[n] = ad
            }
            for (i = 2; i <= n; i++) {
                s = name[i]; b = bv[i]; c = cv[i]; d = dv[i]; ad = adv[i]
                j = i - 1
                while (j > 0 && (adv[j] < ad || (adv[j] == ad && (cv[j] < c || (cv[j] == c && name[j] > s))))) {
                    name[j + 1] = name[j]; bv[j + 1] = bv[j]
                    cv[j + 1] = cv[j]; dv[j + 1] = dv[j]; adv[j + 1] = adv[j]
                    j--
                }
                name[j + 1] = s; bv[j + 1] = b; cv[j + 1] = c; dv[j + 1] = d; adv[j + 1] = ad
            }
            for (i = 1; i <= n; i++) {
                printf "%s\t%d\t%d\t%d\n", name[i], bv[i], cv[i], dv[i]
            }
        }
    ' "$base_sections_tsv" "$cand_delta_sections_tsv" > "$tmp_dir/delta-sections.tsv"
fi

echo "stage0_binary_size"
printf 'binary\t%s\n' "$BINARY"
printf 'format\t%s\n' "$format"
printf 'section_tool\t%s\n' "$SECTION_TOOL"
printf 'total_bytes\t%s\n' "$binary_bytes"
printf 'section_raw_total_bytes\t%s\n' "$section_raw_total"
printf 'section_virtual_total_bytes\t%s\n' "$section_virtual_total"

echo
echo "section_raw_sizes"
printf 'section\traw_bytes\tvirtual_bytes\n'
sort -n -t "$tab" -k1,1 "$sections_tsv" \
    | while IFS=$tab read -r _srs_order _srs_name _srs_raw _srs_virtual; do
        printf '%s\t%s\t%s\n' "$_srs_name" "$_srs_raw" "$_srs_virtual"
    done

if [ -n "$COMPARE_BASE" ]; then
    echo
    echo "stage0_size_delta"
    printf 'base_binary\t%s\n' "$COMPARE_BASE"
    printf 'candidate_binary\t%s\n' "$BINARY"
    printf 'base_format\t%s\n' "$base_format"
    printf 'candidate_format\t%s\n' "$format"
    printf 'base_stripped_applied\t%s\n' "$base_stripped_applied"
    printf 'candidate_stripped_applied\t%s\n' "$cand_stripped_applied"
    printf 'src_tl_lines\t%s\n' "$src_tl_lines"
    printf 'bytes_per_src_line\t%s\n' "$bytes_per_src_line"
    printf 'text_bytes_per_src_line\t%s\n' "$text_bytes_per_src_line"
    if [ -n "$MAX_DELTA_BYTES" ]; then
        printf 'max_delta_bytes\t%s\n' "$MAX_DELTA_BYTES"
    fi
    printf 'metric\tbase_bytes\tcandidate_bytes\tdelta_bytes\n'
    printf 'total_bytes\t%s\t%s\t%s\n' "$base_total_bytes" "$binary_bytes" "$delta_total_bytes"
    printf 'stripped_bytes\t%s\t%s\t%s\n' "$base_stripped_bytes" "$candidate_stripped_bytes" "$delta_stripped_bytes"
    printf 'section\tbase_bytes\tcandidate_bytes\tdelta_bytes\n'
    print_file "$tmp_dir/delta-sections.tsv"
fi

echo
print_file "$tmp_dir/binary.out"

if [ -n "$MAX_DELTA_BYTES" ] && [ "$delta_stripped_bytes" -gt "$MAX_DELTA_BYTES" ]; then
    excess=$((delta_stripped_bytes - MAX_DELTA_BYTES))
    echo "[stage0-size-delta] ERROR: stripped delta is ${delta_stripped_bytes} bytes (base=${base_stripped_bytes}, candidate=${candidate_stripped_bytes}), exceeding --max-delta-bytes ${MAX_DELTA_BYTES} by ${excess} bytes" >&2
    echo "[stage0-size-delta] top offending sections:" >&2
    LC_ALL=C awk -F '\t' '
        $4 + 0 > 0 {
            n++
            sec[n] = $1
            base[n] = $2 + 0
            cand[n] = $3 + 0
            delta[n] = $4 + 0
        }
        END {
            for (i = 2; i <= n; i++) {
                s = sec[i]; b = base[i]; c = cand[i]; d = delta[i]
                j = i - 1
                while (j > 0 && (delta[j] < d || (delta[j] == d && sec[j] > s))) {
                    sec[j + 1] = sec[j]; base[j + 1] = base[j]
                    cand[j + 1] = cand[j]; delta[j + 1] = delta[j]
                    j--
                }
                sec[j + 1] = s; base[j + 1] = b; cand[j + 1] = c; delta[j + 1] = d
            }
            limit = (n < 10 ? n : 10)
            if (limit == 0) {
                print "  (no growing sections; overhead outside section raw bytes)"
            } else {
                for (i = 1; i <= limit; i++) {
                    printf "  %s\tbase=%d\tcandidate=%d\tdelta=+%d\n", sec[i], base[i], cand[i], delta[i]
                }
            }
        }
    ' "$tmp_dir/delta-sections.tsv" >&2
    exit 1
fi
}

if [ "${1:-}" = --self-test ]; then
    [ "$#" -eq 1 ] || { usage; exit 2; }
    run_self_test
    exit 0
fi
analyze_stage0_size "$@"
